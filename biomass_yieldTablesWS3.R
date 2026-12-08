# modules/biomass_yieldTablesWS3/biomass_yieldTablesWS3.R
defineModule(sim, list(
  name        = "biomass_yieldTablesWS3",
  description = "Generate and cache WS3-compatible m3/ha yield curves per LandR development type",
  keywords    = c("LandR", "WS3", "yield curves", "Boudewyn"),
  authors     = person("Allen", "Larocque"),
  childModules = character(0),
  version     = list(biomass_yieldTablesWS3 = "0.3.2"),
  timeframe   = as.POSIXlt(c(NA, NA)),
  timeunit    = "year",
  citation    = list(),
  documentation = list(),
  reqdPkgs    = list("data.table", "terra", "reproducible",
                     "AllenLarocque/CBMutils@4dd967ff030291720ef5ddac96a7b0b6a9d9d906",
                     "AllenLarocque/integrationSchemas@10e542c34c326820d4dd20d374f117730c82744a (>= 0.5.0)"),
  parameters  = bindrows(
    defineParameter("maxSimAge", "integer", 300L, 50L, 500L,
                    "Maximum stand age for yield curve simulation"),
    defineParameter("siteQualityBins", "numeric", c(0.33, 0.67), 0, 1,
                    "Thresholds for low/med/high site quality bins"),
    defineParameter("boudewynJurisdiction", "character", "BC", NA, NA,
                    paste("Province or territory (Boudewyn juris_id) whose parameters convert biomass",
                          "to volume; the species lookup must have rows for it")),
    defineParameter("boudewynEcozone", "integer", NA_integer_, NA, NA,
                    paste("Ecozone whose Boudewyn parameters are used for every species and the whole",
                          "study area; NA: each species' ecozone_default in the species lookup")),
    defineParameter("minMerchAge", "integer", 15L, 0L, 100L,
                    paste("Stand age below which merchantable volume is set to 0: biomass carries no",
                          "information about merchantable volume before trees reach merchantable size",
                          "(default 15, as CBMutils' merchantability minAge)"))
  ),
  inputObjects = bindrows(
    expectsInput("cohortData",       "data.table", "LandR cohort data",         "Biomass_core"),
    expectsInput("species",          "data.table", "LandR species parameters",  "Biomass_borealDataPrep"),
    expectsInput("speciesEcoregion", "data.table", "Species x ecoregion params","Biomass_borealDataPrep"),
    expectsInput("pixelGroupMap",    "SpatRaster", "Pixel group raster",        "Biomass_borealDataPrep")
  ),
  outputObjects = bindrows(
    createsOutput("ws3YieldCurves", "list",
                  "Named list of yield curves keyed by dev type tuple string"),
    createsOutput("yieldCurves", "data.table",
                  paste("The curves of ws3YieldCurves that match the current inputs and parameters",
                        "(each curve's inputsKey equals the one computed now for its dev type), as",
                        "the shared yieldCurves table (integrationSchemas): curveID = dev type tuple",
                        "string, volume m3/ha, biomass Mg/ha, plus lowConfidence"))
  )
))

doEvent.biomass_yieldTablesWS3 <- function(sim, eventTime, eventType) {
  switch(eventType,
    init = {
      # source helper files
      ## this module's folder: the module path may hold several folders (moduleDir(), R/moduleDir.R)
      dir <- moduleDir(modulePath(sim), currentModule(sim))
      .sourceHelper <- function(f) source(file.path(dir, "R", f))
      .sourceHelper("yieldCurvesTable.R")
      .sourceHelper("curveCache.R")
      .sourceHelper("boudewynConvert.R")
      .sourceHelper("simStand.R")
      # Read the species -> Boudewyn lookup from this module's data/, and the Boudewyn Tables 3 to 7
      # from inputPath(sim), wherever R was started: cached curves' inputsKey needs both every period
      loadSpeciesLookup(file.path(dir, "data", "species_boudewyn_lookup.csv"))
      for (tbl in paste0("table", 3:7)) loadBoudewynTable(tbl, dir = inputPath(sim))

      cachePath <- file.path(outputPath(sim), "ws3YieldCurves.rds")
      sim$ws3YieldCurves <- dropObsoleteCurves(loadCurveCache(cachePath))
      sim$yieldCurves <- publishYieldCurves(sim)

      sim <- scheduleEvent(sim, start(sim), "biomass_yieldTablesWS3", "updateCurves",
                           eventPriority = 1)   # priority 1 = runs before ws3Plan (priority 2)
    },
    updateCurves = {
      sim <- .updateCurves(sim)
      sim <- scheduleEvent(sim, time(sim) + params(sim)$.globals$ws3PeriodLength,
                           "biomass_yieldTablesWS3", "updateCurves", eventPriority = 1)
    }
  )
  invisible(sim)
}

.updateCurves <- function(sim) {
  # 1. Derive species-level max ANPP ceiling as the maximum maxANPP across all
  #    ecoregions for each species (speciesEcoregion$maxANPP is ecoregion-specific).
  speciesMaxANPP <- sim$speciesEcoregion[, .(globalMaxANPP = max(maxANPP, na.rm = TRUE)),
                                          by = speciesCode]

  # 2. Bin site quality
  cd <- integrationSchemas::binSiteQuality(sim$cohortData, sim$speciesEcoregion, speciesMaxANPP,
                       bins = P(sim)$siteQualityBins)

  # 3. Extract unique dev type tuples
  devTypes <- unique(cd[, .(speciesCode, site_quality, ecoregionGroup)])
  currentKeys <- devTypes[, devTypeTupleKey(speciesCode, site_quality, ecoregionGroup),
                           by = seq_len(nrow(devTypes))]$V1

  # 4. Diff against cache: rebuild curves that are missing or were built from other inputs
  boudKeysBySpecies <- boudewynKeysForSpecies(devTypes$speciesCode, P(sim)$boudewynJurisdiction,
                                              P(sim)$boudewynEcozone)
  currentInputs <- vapply(seq_len(nrow(devTypes)), function(i) {
    sp <- as.character(devTypes$speciesCode[i])
    curveInputsKey(sp, devTypes$ecoregionGroup[i], sim$species, sim$speciesEcoregion,
                   P(sim)$maxSimAge, boudKeysBySpecies[[sp]], minMerchAge = P(sim)$minMerchAge)
  }, character(1))
  newKeys <- staleDevTypes(currentKeys, currentInputs, sim$ws3YieldCurves)
  newDevTypes <- devTypes[currentKeys %in% newKeys]

  if (nrow(newDevTypes) > 0) {
    nChanged <- sum(newKeys %in% names(sim$ws3YieldCurves))
    message("biomass_yieldTablesWS3: simulating yield curves for ",
            nrow(newDevTypes), " development type(s)",
            if (nChanged > 0) paste0(", ", nChanged, " of them cached from different inputs"))

    for (i in seq_len(nrow(newDevTypes))) {
      dt <- newDevTypes[i]
      key <- devTypeTupleKey(dt$speciesCode, dt$site_quality, dt$ecoregionGroup)

      ageB <- simulateStand(
        speciesCode      = dt$speciesCode,
        site_quality     = dt$site_quality,
        ecoregion        = dt$ecoregionGroup,
        species          = sim$species,
        speciesEcoregion = sim$speciesEcoregion,
        maxAge           = P(sim)$maxSimAge,
        modulePath       = modulePath(sim)
      )

      boudKeys <- boudKeysBySpecies[[as.character(dt$speciesCode)]]
      curve <- boudewynBiomassToVol(ageB,
        canfi_species = boudKeys$canfi_species,
        juris_id      = boudKeys$juris_id,
        ecozone       = boudKeys$ecozone,
        minMerchAge   = P(sim)$minMerchAge
      )
      curve$B_gm2 <- ageB$B_gm2[match(curve$age, ageB$age)]
      attr(curve, "inputsKey") <- currentInputs[match(key, currentKeys)]
      sim$ws3YieldCurves[[key]] <- curve   # data.frame(age, vol_m3ha, lowConfidence, B_gm2), attr inputsKey
    }

    cachePath <- file.path(outputPath(sim), "ws3YieldCurves.rds")
    saveCurveCache(sim$ws3YieldCurves, cachePath)
  } else {
    message("biomass_yieldTablesWS3: all dev type curves already cached")
  }
  sim$yieldCurves <- publishYieldCurves(sim)
  sim
}

# publishYieldCurves(): the shared yieldCurves table of the cached curves that are eligible under the
# current inputs and parameters (eligibleCurves(), R/curveCache.R), in ws3YieldCurves order. Curves
# cached under another configuration stay in ws3YieldCurves (unchanged) but are not published.
publishYieldCurves <- function(sim) {
  eligible <- eligibleCurves(sim$ws3YieldCurves, sim$species, sim$speciesEcoregion,
                             P(sim)$maxSimAge, P(sim)$boudewynJurisdiction, P(sim)$boudewynEcozone,
                             minMerchAge = P(sim)$minMerchAge)
  nOut <- length(sim$ws3YieldCurves) - length(eligible)
  if (nOut > 0)
    message("biomass_yieldTablesWS3: ", nOut, " cached curve(s) built from other inputs or ",
            "parameters are kept in ws3YieldCurves but left out of yieldCurves")
  ws3CurvesToYieldCurves(eligible, P(sim)$boudewynJurisdiction, source = yieldCurvesSource(sim))
}
