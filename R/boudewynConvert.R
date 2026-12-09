# boudewynBiomassToVol(): convert biomass (g/m2) trajectory to m3/ha yield curve with a
#   biomassVolumeConversion method (default boudewynSplit); resolveVolumeConversion(),
#   methodId(), conversionKey(), compareCurves(): method choice and identity, cache key part and
#   the comparison output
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

# ── Biomass → Volume Conversion (biomassVolumeConversion) ──────────────────

# .isRegisteredAsIs(): is `m` (a merchVolumeMethod() object) the method registered under its name,
# unchanged?
.isRegisteredAsIs <- function(m) {
  is.character(m$name) && length(m$name) == 1L &&
    m$name %in% names(biomassVolumeConversion::merchVolumeMethods()) &&
    identical(m, biomassVolumeConversion::merchVolumeMethod(m$name))
}

# .methodDefinition(): the definition of a method as plain data, for its digest: every field, with
# each function (onset, stages, chain) deparsed without its source reference, attributes or
# environment, plus the function's "stageId" and "tables" attributes (a factory-made stage names
# its table set there). So the digest changes when the code or the stage, onset or table names
# change, and not when only the enclosing environment differs.
.methodDefinition <- function(m) {
  canon <- function(v) {
    if (is.function(v))
      return(list(code = deparse(v, control = c("keepNA", "keepInteger", "niceNames")),
                  stageId = attr(v, "stageId"), tables = attr(v, "tables")))
    if (is.list(v)) {
      if (!is.null(names(v))) v <- v[order(names(v))]
      return(lapply(v, canon))
    }
    v
  }
  fields <- c("name", "label", "direction", "onset", "stages", "chain", "tables")
  lapply(setNames(nm = fields), function(f) canon(m[[f]]))
}

# methodId(): the identity of a method in cache keys and in the comparison: its registered name
# when it is the registered method of that name, unchanged; otherwise "<name>#<first 8 hexadecimal
# digits of the digest of its definition>" (.methodDefinition()), so a modified copy of a registered
# method, two different functions with one label, or an edited function each get their own id.
methodId <- function(m) {
  if (.isRegisteredAsIs(m)) return(m$name)
  paste0(m$name, "#", substr(digest::digest(.methodDefinition(m), algo = "sha256"), 1L, 8L))
}

# conversionLabel(): the `conversion` text of yieldCurves: the method's label, with " (modified)"
# appended when the method is not the registered one of its name but carries a registered name or
# label, so the table never claims a registered method it is not.
conversionLabel <- function(m) {
  if (.isRegisteredAsIs(m)) return(m$label)
  reg <- biomassVolumeConversion::merchVolumeMethods()
  regLabels <- vapply(reg, function(r) as.character(r$label), character(1))
  if (m$name %in% names(reg) || m$label %in% regLabels) paste0(m$label, " (modified)") else m$label
}

# resolveVolumeConversion(): the conversion method and the comparison methods, as
# biomassVolumeConversion::merchVolumeMethod() objects.
#   volumeConversion: the parameter, one registered method name (default "boudewynSplit")
#   compare:          the volumeConversionCompare parameter, registered method names; a name
#                     whose method has the conversion method's id (methodId()) is compared once,
#                     with a message
#   override:         the input object volumeConversionMethod (method object, method list, function
#                     or registered name) or NULL; when given it replaces the parameter, with a message
# Returns list(method, id = methodId(method), label = conversionLabel(method), compare (a possibly
# empty list), compareRequested: TRUE when `compare` named any method, even only the conversion
# method itself, so yieldCurvesCompare is published).
resolveVolumeConversion <- function(volumeConversion, compare = character(0), override = NULL) {
  if (!is.character(volumeConversion) || length(volumeConversion) != 1L || is.na(volumeConversion))
    stop("volumeConversion must be one registered method name (see biomassVolumeConversion::merchVolumeMethods())")
  if (!is.null(override)) {
    m <- biomassVolumeConversion::merchVolumeMethod(override)
    message("biomass_yieldTablesWS3: the input object volumeConversionMethod ('", methodId(m),
            "') overrides the parameter volumeConversion ('", volumeConversion, "')")
  } else {
    m <- biomassVolumeConversion::merchVolumeMethod(volumeConversion)
  }
  id <- methodId(m)
  compare <- unique(as.character(compare))
  compare <- compare[!is.na(compare) & nzchar(compare)]
  cmp <- lapply(compare, biomassVolumeConversion::merchVolumeMethod)
  same <- vapply(cmp, methodId, character(1)) == id
  if (any(same))
    message("biomass_yieldTablesWS3: volumeConversionCompare names the conversion method '", id,
            "' itself; it is compared once")
  cmp <- cmp[!same]
  for (mm in c(list(m), cmp))
    if (!identical(mm$direction, "toVolume"))
      stop("biomass_yieldTablesWS3: method '", mm$name, "' converts ", mm$direction,
           "; the module needs a biomass to volume method (direction 'toVolume')")
  list(method = m, id = id, label = conversionLabel(m), compare = cmp,
       compareRequested = length(compare) > 0L)
}

# tablesVersion(): the parameter versions of a tables object from merchVolumeTables(), from its
# attr "paramVersion" (one entry per loaded set): the versions, sets in sorted order, joined with
# ";"; "none" when no set was loaded. No conversion or onset code runs.
tablesVersion <- function(tables) {
  pv <- attr(tables, "paramVersion")
  pv <- pv[!is.na(pv)]
  if (length(pv) == 0L) return("none")
  paste(pv[order(names(pv))], collapse = ";")
}

# conversionKey(): "<methodId>|<tablesVersion>", the conversion part of each cached curve's inputsKey
# (curveInputsKey(conversion =)). `tables` must be the conversion method's own tables
# (merchVolumeTables(methods = <that method>)), so the version covers exactly the sets it uses: a
# curve built with another method or other versions of its tables is rebuilt.
conversionKey <- function(method, tables) {
  paste0(methodId(method), "|", tablesVersion(tables))
}

# boudewynBiomassToVol(): merchantable volume curve from a single-species biomass trajectory, with
# biomassVolumeConversion::merchVolume().
# Input:  ageB, data.frame(age, B_gm2), B_gm2 total aboveground biomass (g/m2; AGB t/ha = g/m2 / 100)
#         method: one method (registered name, method object or function; default "boudewynSplit")
#         tables: the tables object of biomassVolumeConversion::merchVolumeTables()
#         minMerchAge: passed to the method's onset rule (rows below it get volume 0)
# Output: data.frame(age, vol_m3ha, lowConfidence)
# The package applies the onset, the method and its checks. Missing biomass gives volume 0 with the
# package's warning and is flagged low confidence here, at every age (0.3.x did not flag it below
# minMerchAge). One row per age of one species: a mixed stand would be one call per species,
# volumes summed.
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
#   method, compare: resolveVolumeConversion()'s method and comparison methods (`compare` may be
#           empty: then only the conversion method's block)
#   tables: the conversion method's own tables, the ones its curves were built with
#   compareTables: a tables object with the sets of the comparison methods (default `tables`)
# Returns data.table(curveID, age, method, volume, stem, merchStem): per curve, one block per method
# (the conversion method first, then `compare` in order); `method` is methodId(). The conversion
# method's block is the curve itself: the same merchVolume() call on the same rows with the same
# tables. The comparison methods run in one more merchVolume() call per curve, in comparison mode
# behind a placeholder first method (so the package's failure rule for extra methods applies to
# every one of them; the placeholder's block is dropped): a comparison method that fails for a
# curve's key gives NA rows there; such failures are gathered into one warning per method, and the
# run continues. The package's NA AGB warning is given once per curve (by the conversion method's
# call); every other warning of the comparison call, its NA-onset warning (which names the
# comparison methods) and the methods' own warnings, passes through. One message per curve gives
# the largest ratio between methods (.largestRatio()).
compareCurves <- function(curves, keys, method, compare, tables, minMerchAge, compareTables = tables) {
  main <- method
  main$name <- methodId(method)   # distinct from a registered method of the same name
  placeholder <- .comparePlaceholder(vapply(compare, function(m) m$name, character(1)))
  failed <- list()   # method -> list(keys, keyCurves, wholeCurves, error)
  parts <- lapply(names(curves), function(id) {
    cv <- curves[[id]]
    bk <- keys[[strsplit(id, "|", fixed = TRUE)[[1]][1]]]
    x <- data.table::data.table(AGB = cv$B_gm2 / 100, age = as.integer(cv$age),
                                canfi_species = as.integer(bk$canfi_species), juris_id = bk$juris_id,
                                ecozone = as.integer(bk$ecozone))
    out <- biomassVolumeConversion::merchVolume(x, main, tables = tables,
                                                minMerchAge = as.integer(minMerchAge), intermediates = TRUE)
    if (length(compare)) {
      cmp <- withCallingHandlers(
        biomassVolumeConversion::merchVolume(x, c(list(placeholder), compare),
                                             tables = compareTables,
                                             minMerchAge = as.integer(minMerchAge), intermediates = TRUE),
        warning = function(w) {
          # failures go to the mvMethodFailure handler below (this handler runs first)
          if (inherits(w, "mvMethodFailure")) return()
          # the package's NA AGB warning was already given by the conversion method's call; its
          # NA-onset warning is not muffled: it names the comparison methods, so it is no duplicate
          if (.isAGBNAWarning(w)) invokeRestart("muffleWarning")
        },
        mvMethodFailure = function(w) {
          f <- failed[[w$method]]
          if (is.null(f)) f <- list(keys = character(), keyCurves = character(),
                                    wholeCurves = character(), error = w$error[1])
          if (length(w$keys)) {
            f$keys <- unique(c(f$keys, w$keys)); f$keyCurves <- c(f$keyCurves, id)
          } else {
            f$wholeCurves <- c(f$wholeCurves, id)
          }
          failed[[w$method]] <<- f
          invokeRestart("muffleWarning")
        })
      out <- data.table::rbindlist(list(out, cmp[cmp$method != placeholder$name]), use.names = TRUE)
    }
    res <- data.table::data.table(curveID = id, age = out$age, method = out$method,
                                  volume = out$vol, stem = out$stem, merchStem = out$merchStem)
    message("biomass_yieldTablesWS3: ", id, ": ", .largestRatio(res))
    res
  })
  for (nm in names(failed)) {
    f <- failed[[nm]]
    what <- c(
      if (length(f$keyCurves))
        paste0("failed for ", length(f$keyCurves), " curve(s) (key(s) canfi_species/juris_id/ecozone: ",
               paste(f$keys, collapse = ", "), "); their rows in yieldCurvesCompare have NA volume"),
      if (length(f$wholeCurves))
        paste0("failed on the whole call for ", length(f$wholeCurves), " curve(s) (",
               paste(f$wholeCurves, collapse = ", "), ") although no single key failed; those rows ",
               "are kept as converted key by key"))
    warning(warningCondition(
      paste0("biomass_yieldTablesWS3: comparison method '", nm, "' ", paste(what, collapse = "; it "),
             ". First error: ", f$error),
      method = nm, keys = f$keys, curves = c(f$keyCurves, f$wholeCurves), class = "ytCompareFailure"))
  }
  out <- data.table::rbindlist(parts)
  if (nrow(out) == 0L)
    out <- data.table::data.table(curveID = character(), age = integer(), method = character(),
                                  volume = numeric(), stem = numeric(), merchStem = numeric())
  out
}

# .comparePlaceholder(): a first method for the comparison call that returns 0 for every row; it
# lets every comparison method run as an "extra" method of merchVolume(), whose failures warn. Its
# name is ".ytComparePlaceholder", with a numeric suffix added until it is none of `taken` (the
# comparison methods' names), so it cannot collide with them. Its onset is TRUE for every row, so
# it never appears in the package's NA-onset warning.
.comparePlaceholder <- function(taken = character()) {
  nm <- ".ytComparePlaceholder"
  i <- 1L
  while (nm %in% taken) { nm <- paste0(".ytComparePlaceholder", i); i <- i + 1L }
  f <- function(x, tables) data.table::data.table(vol = numeric(nrow(x)), lowConfidence = FALSE,
                                                  stem = numeric(nrow(x)), merchStem = numeric(nrow(x)))
  attr(f, "label") <- nm
  m <- biomassVolumeConversion::merchVolumeMethod(f)
  m$onset <- function(x, tables, minMerchAge) rep(TRUE, nrow(x))
  m
}

# The package's NA AGB input warning (merchVolume(), biomassVolumeConversion 4b22ff2 to 6221dc1:
# sprintf("%d NA value(s) in `AGB` set to 0 volume.", n)), matched as the whole message, so a
# method's own warning that merely contains the phrase is not taken for it
.isAGBNAWarning <- function(w)
  grepl("^[0-9]+ NA value\\(s\\) in `AGB` set to 0 volume\\.$", conditionMessage(w))

# .largestRatio(): text of the largest ratio between methods in one curve's comparison rows: at each
# age with at least two finite, positive volumes and a largest volume of at least 1 m3/ha, their
# max / min; the largest over those ages (near-zero volumes would give meaningless ratios).
.largestRatio <- function(res) {
  ok <- is.finite(res$volume) & res$volume > 0
  best <- NULL
  for (a in unique(res$age[ok])) {
    r <- res[ok & res$age == a]
    if (nrow(r) < 2L || max(r$volume) < 1) next
    ratio <- max(r$volume) / min(r$volume)
    if (is.null(best) || ratio > best$ratio)
      best <- list(ratio = ratio, age = a, hi = r[which.max(r$volume)], lo = r[which.min(r$volume)])
  }
  if (is.null(best)) return("no age where two methods have a positive volume and one has at least 1 m3/ha")
  sprintf("largest volume ratio between methods %.3f at age %d (%s %.1f / %s %.1f m3/ha)",
          best$ratio, as.integer(best$age), best$hi$method, best$hi$volume, best$lo$method,
          best$lo$volume)
}
