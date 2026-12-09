# devTypeTupleKey(), loadCurveCache(), saveCurveCache(), diffDevTypes(), curveInputsKey(),
# staleDevTypes(): yield curve cache management

devTypeTupleKey <- function(speciesCode, site_quality, ecoregion) {
  stopifnot(
    length(speciesCode) == 1L, !is.na(speciesCode),
    length(site_quality) == 1L, !is.na(site_quality),
    length(ecoregion) == 1L, !is.na(ecoregion)
  )
  paste(speciesCode, site_quality, ecoregion, sep = "|")
}

diffDevTypes <- function(currentTuples, cachedKeys) {
  currentTuples[!currentTuples %in% cachedKeys]
}

# Version of the curve-building algorithm (simulateStand + boudewynBiomassToVol). Bump it when
# either changes, so curves cached by the old code are rebuilt.
# 2: exact inverse of the forward Boudewyn chain (CBMutils::AGBtoM3)
# 3: conversion through biomassVolumeConversion (volumeConversion; the key names the method)
.curveAlgorithmVersion <- 3L
# The CBMutils and biomassVolumeConversion versions are not part of the key: bump this version when
# re-pinning either changes curves.

# curveInputsKey(): a string of every input that shapes one development type's yield curve, stored
# on each cached curve as attr(curve, "inputsKey"). A dev type key (species|site quality|ecoregion)
# names a curve but does not fix it: the curve also depends on the species traits and the
# species x ecoregion growth parameters, which change when e.g. Biomass_speciesParameters fits them,
# on the Boudewyn coefficients, and on the conversion method and its tables.
# conversion: conversionKey() of the conversion method, "<method name>|<paramVersion>"; the key ends
#   with "|conv=<conversion>".
curveInputsKey <- function(speciesCode, ecoregion, species, speciesEcoregion, maxSimAge, boudKeys,
                           minMerchAge = 15L, conversion) {
  if (missing(conversion) || !is.character(conversion) || length(conversion) != 1L ||
      is.na(conversion) || !nzchar(conversion))
    stop("curveInputsKey: conversion must be the conversion method's key (conversionKey())")
  speciesCode <- as.character(speciesCode)
  ecoregion   <- as.character(ecoregion)
  # Masks outside data.table `[`: inside dt[i], bare names such as `speciesCode` resolve to columns
  spMask <- as.character(species$speciesCode) == speciesCode
  seMask <- as.character(speciesEcoregion$speciesCode) == speciesCode &
    as.character(speciesEcoregion$ecoregionGroup) == ecoregion
  sp <- species[spMask]
  se <- speciesEcoregion[seMask]
  if (nrow(sp) == 0L || nrow(se) == 0L) {
    stop("curveInputsKey: no species or speciesEcoregion row for ", speciesCode, " in ", ecoregion)
  }
  # Exact, locale-independent encoding (hexadecimal floating point) of each value, after the same
  # coercions simulateStand() applies, so any change to an input changes the key
  hex <- function(x) sprintf("%a", as.numeric(x[1]))
  coefs <- boudewynCoefficients(boudKeys$canfi_species, boudKeys$juris_id, boudKeys$ecozone)
  paste0("v", .curveAlgorithmVersion,
         "|longevity=", hex(as.integer(sp$longevity[1])), "|growthcurve=", hex(sp$growthcurve),
         "|mortalityshape=", hex(sp$mortalityshape),
         "|maxANPP=", hex(se$maxANPP), "|maxB=", hex(se$maxB),
         "|maxSimAge=", hex(as.integer(maxSimAge)),
         "|canfi=", boudKeys$canfi_species, "|juris=", boudKeys$juris_id, "|ecozone=", boudKeys$ecozone,
         "|minMerchAge=", hex(as.integer(minMerchAge)),
         paste0("|", names(.boudewynKeyFields), "=", vapply(names(.boudewynKeyFields), function(tn) {
           row <- coefs[[tn]]
           paste0(.boudewynKeyFields[[tn]], ":", vapply(.boudewynKeyFields[[tn]], function(f)
             if (f %in% names(row)) hex(row[[f]]) else "absent", ""), collapse = ",")
         }, ""), collapse = ""),
         "|conv=", conversion)
}

# The Boudewyn fields the conversion reads, by table, in a fixed order: the cache key encodes them by
# name, so swapped columns or edited coefficients change it, and metadata (plot counts, RMSE) does not
.boudewynKeyFields <- list(
  table3 = c("a", "b", "volm"),
  table4 = c("a", "b", "k", "cap", "volm"),
  table5 = c("a", "b", "k", "cap", "volm"),
  table6 = c("a1", "a2", "a3", "b1", "b2", "b3", "c1", "c2", "c3"),
  table7 = c("vol_min", "vol_max", "p_sw_low", "p_sb_low", "p_br_low", "p_fl_low",
             "p_sw_high", "p_sb_high", "p_br_high", "p_fl_high"))

# dropObsoleteCurves(): keep only cached curves built by the current curve algorithm version, so a
# planner that loads every cached curve never sees one built by older code
dropObsoleteCurves <- function(cache) {
  prefix <- paste0("v", .curveAlgorithmVersion, "|")
  keep <- vapply(cache, function(cv) {
    ik <- attr(cv, "inputsKey"); !is.null(ik) && startsWith(ik, prefix)
  }, logical(1))
  cache[keep]
}

# staleDevTypes(): dev type keys whose curve must be (re)built: not cached, or cached from
# different inputs (including curves cached before inputsKey existed).
# currentInputs: character vector of curveInputsKey() values, parallel to currentKeys.
staleDevTypes <- function(currentKeys, currentInputs, cache) {
  stopifnot(length(currentKeys) == length(currentInputs))
  cachedInputs <- vapply(currentKeys, function(k) {
    ik <- attr(cache[[k]], "inputsKey")
    if (is.null(ik)) NA_character_ else ik
  }, character(1), USE.NAMES = FALSE)
  currentKeys[is.na(cachedInputs) | cachedInputs != currentInputs]
}

loadCurveCache <- function(cachePath) {
  if (!file.exists(cachePath)) return(list())
  readRDS(cachePath)
}

saveCurveCache <- function(ws3YieldCurves, cachePath) {
  dir.create(dirname(cachePath), recursive = TRUE, showWarnings = FALSE)
  saveRDS(ws3YieldCurves, cachePath)
  invisible(cachePath)
}

# eligibleCurves(): the cached curves that may be published in the shared yieldCurves table: those
# whose attr(curve, "inputsKey") equals the key curveInputsKey() gives now for the curve's dev type
# (species|site_quality|ecoregion, parsed from its name) under the current species, speciesEcoregion
# and parameters. A curve cached under another configuration (jurisdiction, ecozone, maxSimAge,
# minMerchAge, conversion method or its tables, species traits, growth parameters) for a dev type
# absent from today's cohorts is left out, so a planner cannot take it as an exact match. Curves that
# cannot be keyed now (a name not in three parts, no species / speciesEcoregion / Boudewyn lookup
# row, or species or speciesEcoregion not supplied yet) are left out too. conversion: as in
# curveInputsKey(). The eligible curves keep their order in `cache`; when the
# configuration has not changed, every curve built by the current algorithm is eligible.
# The cache itself (sim$ws3YieldCurves) is not changed.
eligibleCurves <- function(cache, species, speciesEcoregion, maxSimAge, jurisdiction, ecozone,
                           minMerchAge = 15L, conversion) {
  if (length(cache) == 0L) return(cache)
  # checked here: inside keyNow() below, a key error only makes a curve ineligible
  if (missing(conversion) || !is.character(conversion) || length(conversion) != 1L ||
      is.na(conversion) || !nzchar(conversion))
    stop("eligibleCurves: conversion must be the conversion method's key (conversionKey())")
  boudewynKeysForSpecies(character(0), jurisdiction, ecozone)   # checks the ecozone parameter
  if (is.null(species) || is.null(speciesEcoregion)) return(cache[0])
  boudKeys <- list()   # by species; NULL entry: no Boudewyn lookup row in this jurisdiction
  inputsNow <- list()  # by species|ecoregion (site quality does not enter curveInputsKey)
  keyNow <- function(sp, eco) {
    id <- paste(sp, eco, sep = "|")
    if (!id %in% names(inputsNow)) {
      if (!sp %in% names(boudKeys))
        boudKeys[sp] <<- list(tryCatch(boudewynKeysForSpecies(sp, jurisdiction, ecozone)[[sp]],
                                       error = function(e) NULL))
      inputsNow[id] <<- list(if (is.null(boudKeys[[sp]])) NA_character_ else
        tryCatch(curveInputsKey(sp, eco, species, speciesEcoregion, maxSimAge, boudKeys[[sp]],
                                minMerchAge = minMerchAge, conversion = conversion),
                 error = function(e) NA_character_))
    }
    inputsNow[[id]]
  }
  keep <- vapply(names(cache), function(nm) {
    ik <- attr(cache[[nm]], "inputsKey")
    parts <- strsplit(nm, "|", fixed = TRUE)[[1]]
    if (!is.character(ik) || length(ik) != 1L || is.na(ik) || length(parts) != 3L) return(FALSE)
    now <- keyNow(parts[1], parts[3])
    !is.na(now) && identical(ik, now)
  }, logical(1), USE.NAMES = FALSE)
  cache[keep]
}
