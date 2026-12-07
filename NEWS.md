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

* Parameter `minMerchAge` (default 15): volume is 0 below this age.
* Yield curves carry a `lowConfidence` column: volume below the Table 7 `vol_min`, or one of
  several volumes with the same biomass.

## Dependencies

* Needs `CBMutils` (AllenLarocque fork until the inverse is in PredictiveEcology/CBMutils). Its
  imports are heavy (ggplot2, sf, RSQLite, reticulate); accepted to keep the conversion in PE's
  package.
