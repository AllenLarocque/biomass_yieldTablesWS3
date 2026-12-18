# modules/biomass_yieldTablesWS3/biomass_yieldTablesWS3.R
defineModule(sim, list(
  name        = "biomass_yieldTablesWS3",
  description = "Generate and cache WS3-compatible m3/ha yield curves per LandR development type",
  keywords    = c("LandR", "WS3", "yield curves", "Boudewyn", "biomass to volume"),
  authors     = person("Allen", "Larocque"),
  childModules = character(0),
  version     = list(biomass_yieldTablesWS3 = "0.4.1"),
  timeframe   = as.POSIXlt(c(NA, NA)),
  timeunit    = "year",
  citation    = list(),
  documentation = list(),
  reqdPkgs    = list("data.table", "digest", "terra", "reproducible",
                     "AllenLarocque/CBMutils@99809d2932da8738143749a65c7ac57a5df74346",
                     "AllenLarocque/biomassVolumeConversion@d4736d45cdf7cd9446ff5daca5a2db9f6ac9818e (>= 0.1.1)",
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
                    paste("Stand age below which merchantable volume is 0: biomass carries no",
                          "information about merchantable volume before trees reach merchantable size",
                          "(default 15, as CBMutils' merchantability minAge). Passed to the onset",
                          "rule of the conversion method (biomassVolumeConversion::merchVolume())")),
    defineParameter("volumeConversion", "character", "boudewynSplit", NA, NA,
                    paste("Biomass to merchantable volume conversion: a method registered in",
                          "biomassVolumeConversion (biomassVolumeConversion::merchVolumeMethods()).",
                          "'boudewynSplit' (default): AGB-keyed stemwood share (NFI Tables 6_tb, 7_tb),",
                          "merchantable share (tableMerch), inverse of Boudewyn eq. 1.",
                          "'boudewynInverse': exact inverse of the Boudewyn et al. (2007) chain, the",
                          "conversion of module versions 0.2 to 0.3. 'boudewynHybrid': 6_tb stemwood,",
                          "inverse of eq. 2-3 and 1. The input object volumeConversionMethod overrides",
                          "it. Cached curves are keyed by the method's name: after re-registering a",
                          "method (or one of its stages) under the same name with other code, use a",
                          "new name or clear the curve cache (outputPath/ws3YieldCurves.rds)")),
    defineParameter("volumeConversionCompare", "character", character(0), NA, NA,
                    paste("Further biomassVolumeConversion methods to convert every published curve",
                          "with, for comparison: they fill the output yieldCurvesCompare and do not",
                          "change yieldCurves. A method that fails for some species keys warns and",
                          "gets NA volumes there; the run continues. A failure to fetch a comparison",
                          "method's tables stops init. Naming only the conversion method publishes its",
                          "own block. Empty (default): no comparison"))
  ),
  inputObjects = bindrows(
    expectsInput("cohortData",       "data.table", "LandR cohort data",         "Biomass_core"),
    expectsInput("species",          "data.table", "LandR species parameters",  "Biomass_borealDataPrep"),
    expectsInput("speciesEcoregion", "data.table", "Species x ecoregion params","Biomass_borealDataPrep"),
    expectsInput("pixelGroupMap",    "SpatRaster", "Pixel group raster",        "Biomass_borealDataPrep"),
    expectsInput("volumeConversionMethod", "ANY",
                 paste("Optional biomass to volume conversion method: a biomassVolumeConversion",
                       "method object (merchVolumeMethod()), method list or whole-chain function",
                       "function(x, tables), resolved with biomassVolumeConversion::merchVolumeMethod().",
                       "When supplied it overrides the parameter volumeConversion (with a message).",
                       "Its tables must be ones merchVolumeTables() loads, or none. Cached curves are",
                       "keyed by a digest of the method's code (and its stage and onset names), not",
                       "of values its functions capture from their environment nor of what a",
                       "registered name points to: after changing such a captured value (e.g.",
                       "mk(1) to mk(2) from a function factory) or re-registering a stage or method",
                       "under the same name, clear the curve cache (outputPath/ws3YieldCurves.rds)",
                       "or change the id: a new method name for a registered or re-registered",
                       "method; a new name or label for an unregistered (custom) method"), NA)
  ),
  outputObjects = bindrows(
    createsOutput("ws3YieldCurves", "list",
                  "Named list of yield curves keyed by dev type tuple string"),
    createsOutput("yieldCurves", "data.table",
                  paste("The curves of ws3YieldCurves that match the current inputs and parameters",
                        "(each curve's inputsKey equals the one computed now for its dev type), as",
                        "the shared yieldCurves table (integrationSchemas): curveID = dev type tuple",
                        "string, volume m3/ha, biomass Mg/ha, conversion = the conversion method's",
                        "label (with ' (modified)' when it is not the registered method of its name",
                        "or label), plus lowConfidence")),
    createsOutput("yieldCurvesCompare", "data.table",
                  paste("Only when volumeConversionCompare is not empty: the curves of yieldCurves",
                        "converted with the conversion method and each comparison method, columns",
                        "curveID, age, method (method name; name#digest for a modified or unregistered",
                        "method), volume (m3/ha),",
                        "stem and merchStem (stemwood and merchantable stemwood, t/ha). The conversion",
                        "method's rows equal yieldCurves; a comparison method that failed for a curve",
                        "has NA there"))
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
      # Read the species -> Boudewyn keys lookup from this module's data/
      loadSpeciesLookup(file.path(dir, "data", "species_boudewyn_lookup.csv"))
      # The conversion method (parameter volumeConversion, or the input object
      # volumeConversionMethod) and the comparison methods, with their parameter tables, fetched
      # once with prepInputs() into inputPath(sim) (biomassVolumeConversion::merchVolumeTables()).
      # The conversion method's own tables give the table versions in the cached curves' inputsKey;
      # the comparison has its own load (all its methods' sets). A method without tables fetches
      # nothing.
      conv <- resolveVolumeConversion(P(sim)$volumeConversion, P(sim)$volumeConversionCompare,
                                      sim$volumeConversionMethod)
      mod$volumeMethod   <- conv$method
      mod$volumeLabel    <- conv$label
      mod$compareMethods <- conv$compare
      mod$compareOn      <- conv$compareRequested
      mod$volumeTables   <- biomassVolumeConversion::merchVolumeTables(
        methods = list(conv$method), dir = inputPath(sim))
      mod$conversionKey  <- conversionKey(conv$method, mod$volumeTables)
      if (mod$compareOn)
        mod$compareTables <- biomassVolumeConversion::merchVolumeTables(
          methods = c(list(conv$method), conv$compare), dir = inputPath(sim))
      mod$compareKeys    <- character(0)   # curveID -> inputsKey of the curves in yieldCurvesCompare

      cachePath <- file.path(outputPath(sim), "ws3YieldCurves.rds")
      sim$ws3YieldCurves <- dropObsoleteCurves(loadCurveCache(cachePath))
      sim$yieldCurves <- publishYieldCurves(sim)
      if (mod$compareOn && nrow(sim$yieldCurves) > 0) sim <- .updateCompare(sim)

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
                   P(sim)$maxSimAge, boudKeysBySpecies[[sp]], minMerchAge = P(sim)$minMerchAge,
                   conversion = mod$conversionKey)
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
        minMerchAge   = P(sim)$minMerchAge,
        method        = mod$volumeMethod,
        tables        = mod$volumeTables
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
  if (mod$compareOn) sim <- .updateCompare(sim)
  sim
}

# .updateCompare(): yieldCurvesCompare for the published curves. Curves already compared with the
# same inputsKey keep their rows; the others (new, rebuilt, or loaded from the curve cache) are
# converted with every method (compareCurves(), R/boudewynConvert.R); rows of curves no longer
# published are dropped, and so are their entries in mod$compareKeys, so a curve that is published
# again is compared again. Rows in yieldCurves curve order.
.updateCompare <- function(sim) {
  eligible <- .eligibleCurves(sim)
  ik <- vapply(eligible, function(cv) attr(cv, "inputsKey"), character(1))
  done <- mod$compareKeys[names(eligible)]
  todo <- names(eligible)[is.na(done) | done != ik]
  old <- sim$yieldCurvesCompare
  if (is.null(old)) old <- compareCurves(list(), list(), mod$volumeMethod, mod$compareMethods,
                                         mod$volumeTables, P(sim)$minMerchAge, mod$compareTables)
  if (length(todo) > 0) {
    keys <- boudewynKeysForSpecies(sub("\\|.*", "", todo), P(sim)$boudewynJurisdiction,
                                   P(sim)$boudewynEcozone)
    new <- compareCurves(eligible[todo], keys, mod$volumeMethod, mod$compareMethods,
                         mod$volumeTables, P(sim)$minMerchAge, mod$compareTables)
    old <- data.table::rbindlist(list(old[!old$curveID %in% todo], new))
    mod$compareKeys[todo] <- ik[todo]
  }
  out <- old[old$curveID %in% names(eligible)]
  mod$compareKeys <- mod$compareKeys[names(mod$compareKeys) %in% names(eligible)]
  sim$yieldCurvesCompare <- out[order(match(out$curveID, names(eligible)))]
  sim
}

# publishYieldCurves(): the shared yieldCurves table of the cached curves that are eligible under the
# current inputs and parameters (eligibleCurves(), R/curveCache.R), in ws3YieldCurves order. Curves
# cached under another configuration stay in ws3YieldCurves (unchanged) but are not published.
publishYieldCurves <- function(sim) {
  eligible <- .eligibleCurves(sim)
  nOut <- length(sim$ws3YieldCurves) - length(eligible)
  if (nOut > 0)
    message("biomass_yieldTablesWS3: ", nOut, " cached curve(s) built from other inputs or ",
            "parameters are kept in ws3YieldCurves but left out of yieldCurves")
  ws3CurvesToYieldCurves(eligible, P(sim)$boudewynJurisdiction, source = yieldCurvesSource(sim),
                         conversion = mod$volumeLabel)
}

.eligibleCurves <- function(sim) {
  eligibleCurves(sim$ws3YieldCurves, sim$species, sim$speciesEcoregion,
                 P(sim)$maxSimAge, P(sim)$boudewynJurisdiction, P(sim)$boudewynEcozone,
                 minMerchAge = P(sim)$minMerchAge, conversion = mod$conversionKey)
}
