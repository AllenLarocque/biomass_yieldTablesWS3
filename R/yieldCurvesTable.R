# ws3CurvesToYieldCurves(): the module's ws3YieldCurves list as the shared yieldCurves table
# (integrationSchemas). ws3YieldCurves itself is unchanged; this is a second view of the same curves.
#
# curves: named list of data.frame(age, vol_m3ha, lowConfidence, B_gm2), as in sim$ws3YieldCurves
# juris:  Boudewyn jurisdiction code (P(sim)$boudewynJurisdiction), recorded in `utilisation`
# Returns a validated yieldCurves data.table, rows in names(curves) order, then age.
# biomass: B_gm2 / 100 (g/m2 -> Mg/ha). Extra column lowConfidence is kept.
.yieldCurvesSource <- "biomass_yieldTablesWS3 0.3.0"

ws3CurvesToYieldCurves <- function(curves, juris) {
  if (length(curves) == 0L) return(integrationSchemas::newYieldCurves())
  parts <- lapply(names(curves), function(key) {
    cv <- curves[[key]]
    data.table::data.table(
      curveID       = key,
      age           = as.integer(cv$age),
      volume        = as.numeric(cv$vol_m3ha),
      biomass       = as.numeric(cv$B_gm2) / 100,
      source        = .yieldCurvesSource,
      volumeTotal   = NA_real_,
      native        = "biomass",
      conversion    = "Boudewyn2007 exact inverse (CBMutils::AGBtoM3)",
      utilisation   = paste0("CanFI/", juris),
      volumeBasis   = "unknown",   # Boudewyn's CanFI basis per province is not settled
      lowConfidence = as.logical(cv$lowConfidence)
    )
  })
  out <- data.table::rbindlist(parts)   # curves in names() order; each curve keeps its own age order
  integrationSchemas::validateYieldCurves(out)
  out
}
