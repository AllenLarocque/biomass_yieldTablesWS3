# ws3CurvesToYieldCurves(): the module's ws3YieldCurves list as the shared yieldCurves table
# (integrationSchemas). ws3YieldCurves itself is unchanged; this is a second view of the same curves.
#
# curves: named list of data.frame(age, vol_m3ha, lowConfidence, B_gm2), as in sim$ws3YieldCurves
# juris:  Boudewyn jurisdiction code (P(sim)$boudewynJurisdiction); used in `utilisation` only for a
#         curve without an inputsKey. Each curve's own jurisdiction is the `|juris=XX|` field of its
#         inputsKey, because cached curves can have been built under another jurisdiction.
# Returns a validated yieldCurves data.table, rows in names(curves) order, then age.
# source: the `source` string of every row, yieldCurvesSource(): the module's name and running version.
# conversion: the `conversion` string of every row, the conversion method's label (e.g. "Boudewyn2007
#   split (6_tb, tableMerch, eq. 1)"); the module publishes only curves built with the current method.
# biomass: B_gm2 / 100 (g/m2 -> Mg/ha). Extra column lowConfidence is kept.

# yieldCurvesSource(): "biomass_yieldTablesWS3 <version>", the version being the module's
# defineModule() version: from the simList's module metadata when `sim` is given (the running
# module), else `version`.
yieldCurvesSource <- function(sim = NULL, version = NULL) {
  if (!is.null(sim)) version <- SpaDES.core::moduleVersion("biomass_yieldTablesWS3", sim = sim)
  if (length(version) != 1L || is.na(version) || !nzchar(as.character(version)))
    stop("yieldCurvesSource: needs the module version (sim or version)")
  paste("biomass_yieldTablesWS3", as.character(version))
}

.curveJuris <- function(curve, juris) {
  key <- attr(curve, "inputsKey")
  m <- if (is.character(key) && length(key) == 1L) regmatches(key, regexec("\\|juris=([^|]*)\\|", key))[[1]]
  if (length(m) == 2L && nzchar(m[2])) m[2] else juris
}

ws3CurvesToYieldCurves <- function(curves, juris, source, conversion) {
  stopifnot(is.character(source), length(source) == 1L, !is.na(source), nzchar(source))
  if (missing(conversion) || !is.character(conversion) || length(conversion) != 1L ||
      is.na(conversion) || !nzchar(conversion))
    stop("ws3CurvesToYieldCurves: conversion must be the conversion method's label")
  if (length(curves) == 0L) return(integrationSchemas::newYieldCurves())
  parts <- lapply(names(curves), function(key) {
    cv <- curves[[key]]
    data.table::data.table(
      curveID       = key,
      age           = as.integer(cv$age),
      volume        = as.numeric(cv$vol_m3ha),
      biomass       = as.numeric(cv$B_gm2) / 100,
      source        = source,
      volumeTotal   = NA_real_,
      native        = "biomass",
      conversion    = conversion,
      utilisation   = paste0("CanFI/", .curveJuris(cv, juris)),
      volumeBasis   = "unknown",   # Boudewyn's CanFI basis per province is not settled
      lowConfidence = as.logical(cv$lowConfidence)
    )
  })
  out <- data.table::rbindlist(parts)   # curves in names() order; each curve keeps its own age order
  integrationSchemas::validateYieldCurves(out)
  out
}
