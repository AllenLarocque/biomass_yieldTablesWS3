# boudewynBiomassToVol(): convert biomass (g/m2) trajectory to m3/ha yield curve with a
#   biomassVolumeConversion method (default boudewynSplit); resolveVolumeConversion(),
#   conversionKey(), compareCurves(): method choice, cache key part and the comparison output
# loadSpeciesLookup(), lookupBoudewynKeys(): species -> Boudewyn parameter keys

.pkgEnv <- new.env(parent = emptyenv())

loadSpeciesLookup <- function(csvPath = NULL) {
  if (!is.null(.pkgEnv$speciesLookup)) return(.pkgEnv$speciesLookup)

  if (is.null(csvPath)) {
    # Try paths in order from most to least specific
    candidates <- c(
      file.path(Sys.getenv("TESTTHAT_WD"), "modules/biomass_yieldTablesWS3/data/species_boudewyn_lookup.csv"),
      "modules/biomass_yieldTablesWS3/data/species_boudewyn_lookup.csv"
    )
    csvPath <- candidates[file.exists(candidates)][1]
  }

  if (is.na(csvPath) || !file.exists(csvPath)) {
    stop("loadSpeciesLookup: cannot find species_boudewyn_lookup.csv. ",
         "Set csvPath explicitly or run from the project root directory.")
  }

  lut <- utils::read.csv(csvPath, stringsAsFactors = FALSE)
  .pkgEnv$speciesLookup <- lut
  lut
}

lookupBoudewynKeys <- function(speciesCode, juris_id, ecozone = NULL) {
  stopifnot(length(speciesCode) == 1L, !is.na(speciesCode),
            length(juris_id) == 1L, !is.na(juris_id))
  lut <- loadSpeciesLookup()
  row <- lut[lut$speciesCode == speciesCode & lut$juris_id == juris_id, ]
  if (nrow(row) == 0) {
    stop("No Boudewyn lookup entry for species '", speciesCode,
         "' in jurisdiction '", juris_id, "'")
  }
  if (is.null(ecozone)) ecozone <- row$ecozone_default[1]
  list(
    canfi_species = row$canfi_species[1],
    juris_id      = juris_id,
    ecozone       = as.integer(ecozone)
  )
}

# boudewynKeysForSpecies(): lookupBoudewynKeys() for each species, with the module's jurisdiction
# and ecozone parameters (ecozone NA: the lookup's ecozone_default). Named by species.
boudewynKeysForSpecies <- function(speciesCodes, jurisdiction, ecozone) {
  if (length(ecozone) > 1 || (length(ecozone) == 1 && !is.na(ecozone) &&
      !(is.numeric(ecozone) && ecozone == round(ecozone)))) {
    stop("boudewynEcozone must be a single whole number or NA")
  }
  ez <- if (length(ecozone) == 0 || is.na(ecozone)) NULL else as.integer(ecozone)
  lapply(setNames(nm = unique(as.character(speciesCodes))),
         lookupBoudewynKeys, juris_id = jurisdiction, ecozone = ez)
}

# ── Boudewyn Table Loading ──────────────────────────────────────────────────

loadBoudewynTable <- function(table_name, dir = NULL) {
  # table_name: "table3" to "table7" (the volume-keyed Boudewyn tables)
  # dir: folder to look in first and to download into (the module passes inputPath(sim));
  #   NULL keeps the old search relative to the working directory and TESTTHAT_WD
  cached_key <- paste0(".boudewyn_", table_name)
  if (!is.null(.pkgEnv[[cached_key]])) return(.pkgEnv[[cached_key]])

  urls <- setNames(
    as.list(paste0("https://nfi.nfis.org/resources/biomass_models/appendix2_table", 3:7, ".csv")),
    paste0("table", 3:7))
  url <- urls[[table_name]]
  if (is.null(url)) stop("Unknown Boudewyn table: '", table_name, "'")

  fname <- paste0("boudewyn_", table_name, ".csv")

  # Search for pre-downloaded CSV in candidate locations (project root → TESTTHAT_WD root)
  # An explicit dir is the only place looked in, so the working directory cannot mix in another
  # project's tables
  dlDir <- if (is.null(dir)) "inputs" else dir
  # either name: boudewyn_<table>.csv (pre-downloaded) or the source's appendix2_<table>.csv (as
  # prepInputs saves it)
  fnames <- c(fname, basename(url))
  candidates <- if (!is.null(dir)) file.path(dir, fnames) else c(
    file.path("inputs", fnames),
    file.path(Sys.getenv("TESTTHAT_WD"), "inputs", fnames)
  )
  localPath <- candidates[file.exists(candidates)][1]

  if (is.na(localPath) || !file.exists(localPath)) {
    # Fall back: fetch through prepInputs, so reproducible's input-path mechanism applies
    # (a shared input folder is reused, a download is checksummed). prepInputs keeps the
    # file's name at the source, so a fresh fetch is saved as appendix2_<table>.csv, while
    # pre-downloaded boudewyn_<table>.csv files are still found first by the search above.
    dir.create(dlDir, showWarnings = FALSE, recursive = TRUE)
    localPath <- file.path(dlDir, basename(url))
    tryCatch(
      reproducible::prepInputs(url = url, destinationPath = dlDir,
                               targetFile = basename(url), fun = NA),
      error = function(e) stop("Failed to fetch Boudewyn ", table_name, " from NFIS: ",
                               conditionMessage(e), "\nURL: ", url)
    )
  }

  tbl <- utils::read.csv(localPath, stringsAsFactors = FALSE)
  .pkgEnv[[cached_key]] <- tbl
  tbl
}

# ── Biomass → Volume Conversion (biomassVolumeConversion) ──────────────────

# boudewynCoefficients(): the Table 3 to 7 rows of one CanFI species, jurisdiction and ecozone
# (CBMutils::boudewynParamsM3()). Part of each cached curve's inputsKey, so corrected coefficients
# rebuild the curves that used them; the conversion itself reads its tables from
# biomassVolumeConversion::merchVolumeTables() (whose paramVersion is also in the key).
boudewynCoefficients <- function(canfi_species, juris_id, ecozone) {
  tables <- setNames(lapply(paste0("table", 3:7), loadBoudewynTable), paste0("table", 3:7))
  CBMutils::boudewynParamsM3(canfi_species, juris_id, ecozone, bTables = tables)
}

# resolveVolumeConversion(): the conversion method and the comparison methods, as
# biomassVolumeConversion::merchVolumeMethod() objects.
#   volumeConversion: the parameter, one registered method name (default "boudewynSplit")
#   compare:          the volumeConversionCompare parameter, registered method names; the
#                     conversion method itself is left out, with a message
#   override:         the input object volumeConversionMethod (method object, method list, function
#                     or registered name) or NULL; when given it replaces the parameter, with a message
# Returns list(method, compare), `compare` a (possibly empty) list.
resolveVolumeConversion <- function(volumeConversion, compare = character(0), override = NULL) {
  if (!is.character(volumeConversion) || length(volumeConversion) != 1L || is.na(volumeConversion))
    stop("volumeConversion must be one registered method name (see biomassVolumeConversion::merchVolumeMethods())")
  if (!is.null(override)) {
    m <- biomassVolumeConversion::merchVolumeMethod(override)
    message("biomass_yieldTablesWS3: the input object volumeConversionMethod ('", m$name,
            "') overrides the parameter volumeConversion ('", volumeConversion, "')")
  } else {
    m <- biomassVolumeConversion::merchVolumeMethod(volumeConversion)
  }
  compare <- unique(as.character(compare))
  compare <- compare[!is.na(compare) & nzchar(compare)]
  if (m$name %in% compare)
    message("biomass_yieldTablesWS3: volumeConversionCompare names the conversion method '", m$name,
            "' itself; it is compared once")
  cmp <- lapply(compare[compare != m$name], biomassVolumeConversion::merchVolumeMethod)
  for (mm in c(list(m), cmp))
    if (!identical(mm$direction, "toVolume"))
      stop("biomass_yieldTablesWS3: method '", mm$name, "' converts ", mm$direction,
           "; the module needs a biomass to volume method (direction 'toVolume')")
  list(method = m, compare = cmp)
}

# methodParamVersion(): the paramVersion merchVolume() records for `method` with `tables`. Read from
# a one-row call whose row is below the onset (age 0), so no method code runs.
methodParamVersion <- function(method, tables) {
  x <- data.table::data.table(AGB = 0, age = 0L, canfi_species = 0L, juris_id = "", ecozone = 0L)
  biomassVolumeConversion::merchVolume(x, method, tables = tables)$paramVersion[1]
}

# conversionKey(): "<method name>|<paramVersion>", the conversion part of each cached curve's
# inputsKey (curveInputsKey(conversion =)): a curve built with another method or other tables is
# rebuilt. The name is the registered name, or the label of an unregistered method.
conversionKey <- function(method, tables) {
  paste0(method$name, "|", methodParamVersion(method, tables))
}

# boudewynBiomassToVol(): merchantable volume curve from a single-species biomass trajectory, with
# biomassVolumeConversion::merchVolume().
# Input:  ageB, data.frame(age, B_gm2), B_gm2 total aboveground biomass (g/m2; AGB t/ha = g/m2 / 100)
#         method: one method (registered name, method object or function; default "boudewynSplit")
#         tables: the tables object of biomassVolumeConversion::merchVolumeTables()
#         minMerchAge: passed to the method's onset rule (rows below it get volume 0)
# Output: data.frame(age, vol_m3ha, lowConfidence)
# The package applies the onset, the method and its checks. Missing biomass gives volume 0 with the
# package's warning and is flagged low confidence here (as in 0.3.x). One row per age of one
# species: a mixed stand would be one call per species, volumes summed.
boudewynBiomassToVol <- function(ageB, canfi_species, juris_id, ecozone, minMerchAge = 15L,
                                 method = "boudewynSplit", tables) {
  if (length(minMerchAge) != 1 || is.na(minMerchAge)) stop("minMerchAge must be a single non-missing number")
  if (is.character(method) && length(method) != 1L)
    stop("boudewynBiomassToVol: method must be a single method")
  method <- biomassVolumeConversion::merchVolumeMethod(method)
  x <- data.table::data.table(AGB = ageB$B_gm2 / 100, age = as.integer(ageB$age),
                              canfi_species = as.integer(canfi_species), juris_id = juris_id,
                              ecozone = as.integer(ecozone))
  out <- biomassVolumeConversion::merchVolume(x, method, tables = tables,
                                              minMerchAge = as.integer(minMerchAge))
  data.frame(age = ageB$age, vol_m3ha = out$vol, lowConfidence = out$lowConfidence | is.na(x$AGB))
}

# compareCurves(): every method's volume along each curve, for the yieldCurvesCompare output.
#   curves: named list of cached curves, data.frame(age, vol_m3ha, lowConfidence, B_gm2), names
#           species|site_quality|ecoregion
#   keys:   boudewynKeysForSpecies() of the curves' species (named by species)
#   method, compare: resolveVolumeConversion()'s method and comparison methods
# Returns data.table(curveID, age, method, volume, stem, merchStem): per curve, one block per method
# (the conversion method first, then `compare` in order). The conversion method's block is the
# curve itself (the same merchVolume() call on the same rows). One merchVolume() call per curve, in
# comparison mode: a comparison method that fails gives NA rows for that curve; such failures are
# gathered into one warning naming the method and its keys, and the run continues. One message per
# curve gives the largest ratio between the methods' volumes (over the ages where every method has
# a positive volume).
compareCurves <- function(curves, keys, method, compare, tables, minMerchAge) {
  methods <- c(list(method), compare)
  failed <- list()   # method -> list(keys, first error)
  parts <- lapply(names(curves), function(id) {
    cv <- curves[[id]]
    bk <- keys[[strsplit(id, "|", fixed = TRUE)[[1]][1]]]
    x <- data.table::data.table(AGB = cv$B_gm2 / 100, age = as.integer(cv$age),
                                canfi_species = as.integer(bk$canfi_species), juris_id = bk$juris_id,
                                ecozone = as.integer(bk$ecozone))
    out <- withCallingHandlers(
      biomassVolumeConversion::merchVolume(x, methods, tables = tables,
                                           minMerchAge = as.integer(minMerchAge), intermediates = TRUE),
      mvMethodFailure = function(w) {
        f <- failed[[w$method]]
        failed[[w$method]] <<- list(keys = unique(c(f$keys, w$keys)),
                                    curves = c(f$curves, id),
                                    error = if (is.null(f$error)) w$error[1] else f$error)
        invokeRestart("muffleWarning")
      })
    res <- data.table::data.table(curveID = id, age = out$age, method = out$method,
                                  volume = out$vol, stem = out$stem, merchStem = out$merchStem)
    message("biomass_yieldTablesWS3: ", id, ": ", .largestRatio(res))
    res
  })
  for (nm in names(failed)) {
    f <- failed[[nm]]
    warning(warningCondition(
      paste0("biomass_yieldTablesWS3: comparison method '", nm, "' failed for ", length(f$curves),
             " curve(s) (key(s) canfi_species/juris_id/ecozone: ", paste(f$keys, collapse = ", "),
             "); their rows in yieldCurvesCompare have NA volume. First error: ", f$error),
      method = nm, keys = f$keys, curves = f$curves, class = "ytCompareFailure"))
  }
  out <- data.table::rbindlist(parts)
  if (nrow(out) == 0L)
    out <- data.table::data.table(curveID = character(), age = integer(), method = character(),
                                  volume = numeric(), stem = numeric(), merchStem = numeric())
  out
}

# .largestRatio(): text of the largest ratio between methods in one curve's comparison rows
.largestRatio <- function(res) {
  w <- data.table::dcast(res, age ~ method, value.var = "volume")
  vols <- as.matrix(w[, unique(res$method), with = FALSE])
  vols <- vols[, colSums(!is.na(vols)) > 0, drop = FALSE]   # a method that failed for this curve
  if (ncol(vols) < 2L) return("fewer than two methods converted this curve")
  ok <- rowSums(!is.finite(vols) | vols <= 0) == 0
  if (!any(ok)) return("no age where every method has a positive volume")
  hi <- apply(vols[ok, , drop = FALSE], 1, max)
  lo <- apply(vols[ok, , drop = FALSE], 1, min)
  i <- which.max(hi / lo)
  r <- vols[ok, , drop = FALSE][i, ]
  sprintf("largest volume ratio between methods %.3f at age %d (%s %.1f / %s %.1f m3/ha)",
          hi[i] / lo[i], w$age[ok][i], names(r)[which.max(r)], max(r), names(r)[which.min(r)], min(r))
}
