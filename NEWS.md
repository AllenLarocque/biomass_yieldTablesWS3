# biomass_yieldTablesWS3 0.4.1

* Pins biomassVolumeConversion at d4736d4 (0.1.1) instead of 6221dc1 (0.1.0), the commit yieldCurves_LandR
  pins, so the two modules ask a shared project library for the same version. 0.1.1 only adds
  `boudewynKeys()` (and a vignette section); the conversion functions are unchanged, so curves are identical.

# biomass_yieldTablesWS3 0.4.0

## New

* The biomass to merchantable volume conversion goes through the package
  `biomassVolumeConversion` (`merchVolume()`), with the method chosen by the new parameter
  `volumeConversion` (a method registered there; default `"boudewynSplit"`). The 0.2-0.3
  conversion stays available as `volumeConversion = "boudewynInverse"`. LandR biomass (g/m2) is
  passed as AGB in t/ha (g/m2 / 100); `minMerchAge` is passed to the method's onset rule, which
  replaces the module's own zeroing of young ages.
* Optional input object `volumeConversionMethod` (a method object, method list or whole-chain
  function, resolved with `biomassVolumeConversion::merchVolumeMethod()`): when supplied it
  overrides `volumeConversion`, with a message. A method without tables (e.g. a plain function)
  fetches nothing, so it runs offline.
* Method identity (`methodId()`): a registered method, unchanged, is known by its name; any other
  method (a modified copy of a registered one, a custom function, an edited function) by
  `<name>#<8 hexadecimal digits>`, a digest of its definition (stage and onset names, and the
  deparsed code of its functions, independent of their environments). This id is used in the
  cache key, in the `method` column of `yieldCurvesCompare` and to tell the conversion method
  apart from the comparison methods. The id covers code only: not values a function captures from
  its environment (`mk(1)` and `mk(2)` made by one function factory get the same id), and not what
  a registered name points to (a method or stage re-registered with `overwrite = TRUE` under the
  same name keeps its id). After such a change, clear the curve cache
  (`outputPath(sim)/ws3YieldCurves.rds`) or make the id change: for a registered or re-registered
  method, select it under a new method name; for an unregistered (custom) method, a new label also
  works, since its digest includes the label. Otherwise the curves cached under the old definition
  are reused.
* Parameter `volumeConversionCompare` (default empty) and output `yieldCurvesCompare`
  (`curveID`, `age`, `method`, `volume`, `stem`, `merchStem`): every published curve converted
  with the conversion method and each comparison method, plus one log line per curve with the
  largest ratio between methods (max / min over the finite, positive volumes at each age that has
  at least two and whose largest volume is at least 1 m3/ha). The conversion method's block is
  computed with the same tables as its curves, so it equals `yieldCurves`; the comparison methods
  get their own tables. Filled at init when `yieldCurves` is (cached curves), and at each update. Naming
  only the conversion method gives its own block. A comparison method that fails for some species
  keys warns (once per method) and gets `NA` there; the run continues. A failure to fetch a
  comparison method's tables stops init.
* The parameter tables are fetched at init with
  `biomassVolumeConversion::merchVolumeTables(dir = inputPath(sim))` (prepInputs): once for the
  conversion method (its versions go into the cache key) and, with a comparison, once for all
  compared methods. `boudewynSplit` also needs `merchantabilityParams.csv` from Google Drive (see
  that function's help on authentication). The module no longer reads NFI Tables 3 to 7 itself.
* Needs `biomassVolumeConversion` 0.1.0 (pinned to commit 6221dc1), `digest`, and `CBMutils` pinned to
  99809d2 (the commit `biomassVolumeConversion` needs; it adds functions and does not change
  `AGBtoM3()`).

## Behaviour changes

| What | Before (0.3.2) | Now (0.4.0) |
|---|---|---|
| Default conversion | Exact inverse of the Boudewyn chain (`CBMutils::AGBtoM3()`) with the blend across ambiguous ranges | `boudewynSplit`: AGB-keyed stemwood share (NFI Tables 6_tb, 7_tb), merchantable share (tableMerch), inverse of eq. 1. Volumes change. `volumeConversion = "boudewynInverse"` gives the 0.3.2 curves (relative difference below 1e-7, same `lowConfidence`), except the two cases below |
| Cached curves | Kept when the inputs match; the key held the Boudewyn Table 3-7 coefficients | The curve algorithm version is 3, so every curve cached by 0.3.x is rebuilt once. `inputsKey` no longer holds the coefficients; it ends with `\|conv=<methodId>\|<table versions>`, the versions being the conversion method's own `paramVersion` values (sets sorted, `none` without tables). A curve is rebuilt when the method changes (another method, a modified copy, an edited function; not a changed captured value or a re-registration under the same name, see above) or when a table version changes. With `biomassVolumeConversion` 0.1.0 (pinned commit 6221dc1) the version of each NFI set (`nfi_current`, `nfi_2007`) covers every file of the set, and `tableMerch`'s version its whole file (or the normalised table when given as a table), so an edit of any table file the method uses (e.g. Table 6_tb, or Tables 4 to 7 under `boudewynInverse`) rebuilds its curves |
| `yieldCurves$conversion` | `"Boudewyn2007 exact inverse (CBMutils::AGBtoM3)"` | The method's label, e.g. `"Boudewyn2007 split (6_tb, tableMerch, eq. 1)"`; unchanged text with `"boudewynInverse"`. A method that is not the registered one of its name but carries a registered name or label gets `" (modified)"` appended |
| `yieldCurvesCompare` | Absent | New output, only when `volumeConversionCompare` is not empty |
| Young ages | Zeroed by the module below `minMerchAge` | Zeroed by the method's onset rule (`age >= minMerchAge & age > 0`); same result, except at age 0 with `minMerchAge = 0`: 0.3.2 converted the biomass at age 0 (a volume above 0 when biomass is above 0), now the volume is 0. LandR trajectories start at biomass 0, so curves are unchanged |
| Missing biomass | Volume 0, `lowConfidence` `TRUE`, warning; below `minMerchAge`: volume 0, `lowConfidence` `FALSE`, no warning | Volume 0, `lowConfidence` `TRUE` and the warning of `merchVolume()` at every age, below `minMerchAge` too |

`ws3CurvesToYieldCurves()` takes a new argument `conversion`; `curveInputsKey()` and
`eligibleCurves()` take `conversion` (the method's key). `boudewynBiomassToVol()` takes `method`
and `tables`; the blend code moved to `biomassVolumeConversion` (method `boudewynInverse`).
`loadBoudewynTable()` and `boudewynCoefficients()` are removed (nothing uses them now).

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
