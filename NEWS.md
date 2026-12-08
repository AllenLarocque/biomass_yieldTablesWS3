# biomass_yieldTablesWS3 0.3.2

## Bug fixes

* The `source` column of `yieldCurves` now names the running module's version
  (`"biomass_yieldTablesWS3 <version>"`, the version read from the module's `defineModule()`
  metadata through the simList, `yieldCurvesSource()`), instead of a hard-coded
  `"biomass_yieldTablesWS3 0.3.0"` (0.3.1 stamped its tables 0.3.0). No other column changes.
  `ws3CurvesToYieldCurves()` takes the string as a new argument `source`.

# biomass_yieldTablesWS3 0.3.1

## Bug fixes

* `yieldCurves` now holds only the cached curves built from the current inputs and parameters:
  each curve's `inputsKey` must equal the key `curveInputsKey()` gives now for its dev type
  (species, ecoregion and Boudewyn keys from the current `species`, `speciesEcoregion`,
  `boudewynJurisdiction`, `boudewynEcozone`, `maxSimAge` and `minMerchAge`). Before, every cached
  curve was published, so a curve cached under another configuration (e.g. a BC curve after a
  switch to AB) for a dev type absent from today's cohorts could be taken by a planner as an exact
  match. Curves that cannot be keyed now (no species or speciesEcoregion row, no Boudewyn lookup
  row) are left out. Eligible curves keep their `ws3YieldCurves` order. When the configuration has
  not changed every cached curve is eligible, so the table is the same as in 0.3.0.
  `ws3YieldCurves` is unchanged and still holds every cached curve. At init, before `species` and
  `speciesEcoregion` are supplied, `yieldCurves` is empty; the `updateCurves` event at the start
  year fills it before any planner runs.
* Needs `integrationSchemas` (>= 0.4.2, pinned to commit 0133850), whose `validateYieldCurves()`
  rejects non-finite values and empty curve IDs.

# biomass_yieldTablesWS3 0.3.0

## New

* Output `yieldCurves`: the same curves as `ws3YieldCurves` in the shared yield curves schema of
  `integrationSchemas` (`R/yieldCurvesTable.R`), validated with `validateYieldCurves()`. Biomass is
  `B_gm2 / 100` (Mg/ha); `volumeBasis` is `"unknown"` (Boudewyn's CanFI basis per province is not
  settled). `ws3YieldCurves` is unchanged.
* Needs `integrationSchemas` (>= 0.4.1, pinned to commit bae4783).

## Changes

* `binSiteQuality()` now comes from `integrationSchemas` (same signature and behaviour); the
  module's copy `R/siteQuality.R` is removed. Its tests stay here (`test-siteQuality.R`), now calling
  `integrationSchemas::binSiteQuality()`, so the bin edges remain tested against this module's data.

# biomass_yieldTablesWS3 0.2.0

## Bug fixes

* Biomass → merchantable volume is now the exact numerical inverse of the forward Boudewyn et al.
  (2007) chain (`CBMutils::AGBtoM3()`, Tables 3 to 7). Version 0.1.0 treated the Table 6_tb
  stemwood share of biomass, which covers all live trees, as stemwood of merchantable-sized trees
  and inverted Table 3, so it overstated merchantable volume: about +50 % at 100 m³/ha, +20 % at
  200 m³/ha, several-fold in young stands. Yield curves fall accordingly; cached curves are rebuilt
  (curve algorithm version 2). The expansion factors of Boudewyn's equations 2 and 3 are held at
  1 or more (`CBMutils::AGBtoM3()` default): without that limit, some species' forward biomass
  falls at high volume (paper birch, subalpine fir in BC ecozone 9), and mature LandR biomass had
  no volume.
* Tests that need the Boudewyn tables or the species lookup no longer skip silently: testthat sets
  `TESTTHAT_WD` to the test folder, which the helper now overrides (set `YTWS3_PROJECT_ROOT` for a
  clone outside a project's `modules/` folder).

## New

* Parameters `boudewynJurisdiction` (default `"BC"`) and `boudewynEcozone` (default `NA`, the
  species lookup's `ecozone_default`): previously the jurisdiction was hard-coded. Same curves at
  the defaults. A unit outside ecozone 9 (e.g. Kamloops, Montane Cordillera = 14) can now set its
  ecozone; the species lookup still has BC rows only.

* Parameter `minMerchAge` (default 15): volume is 0 below this age.
* Where biomass matches several volumes (an ambiguous range of Boudewyn's forward curve, between the
  dip's trough and peak biomass), volume blends from the smallest to the largest match with the
  position of the biomass in the range: continuous and rising in biomass, independent of the
  trajectory.
* Yield curves carry a `lowConfidence` column: ambiguous biomass, outside the Boudewyn models' data
  range (below Table 7 `vol_min`, above Table 3 `volm`), or missing biomass.
* Cached curves built by an older curve algorithm are dropped when the cache is loaded, so a planner
  never sees them.
* The cache key encodes the Boudewyn fields the conversion reads, by name: plot counts and RMSE no
  longer rebuild curves; swapped columns do.
* Missing or unreachable biomass gives volume 0, flagged, with a warning.
* Boudewyn tables are found under either name, `boudewyn_<table>.csv` or the source's
  `appendix2_<table>.csv`.

## Dependencies

* Needs `CBMutils` (AllenLarocque fork until the inverse is in PredictiveEcology/CBMutils). Its
  imports are heavy (ggplot2, sf, RSQLite, reticulate); accepted to keep the conversion in PE's
  package.
