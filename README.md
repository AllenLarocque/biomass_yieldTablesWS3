# biomass_yieldTablesWS3

A [SpaDES](https://spades.predictiveecology.org/) module that generates and caches WS3-compatible m³/ha yield curves for each development type present in a LandR simulation. Designed to be used alongside [`biomass_ws3Harvest`](https://github.com/AllenLarocque/biomass_ws3Harvest) to couple LandR forest succession with WS3 wood supply optimization.

## Overview

Before each WS3 planning cycle, this module:

1. Scans the current `cohortData` for unique **development types** — `(speciesCode, site_quality, ecoregion)` tuples
2. Checks a persistent curve cache and identifies only **new** development types
3. Simulates each new development type using a minimal `Biomass_core`-only SpaDES run (no dispersal, no fire, no seed rain) from age 0 to `maxSimAge`
4. Converts simulated biomass (g/m²) to merchantable stem volume (m³/ha) with a method of the [`biomassVolumeConversion`](https://github.com/AllenLarocque/biomassVolumeConversion) package (default `boudewynSplit`, built on [Boudewyn et al. (2007)](https://cfs.nrcan.gc.ca/publications?id=27392))
5. Merges new curves into the cache and saves to disk

Yield curves are keyed by pipe-delimited tuple string (e.g. `"Pice_mar|med|eco1"`) and passed to `biomass_ws3Harvest` via the shared `ws3YieldCurves` sim object.

## Development Types

Development types are defined as tuples:

```
(speciesCode, site_quality, ecoregion)
```

- **`speciesCode`** — from `cohortData$speciesCode` (LandR species codes, e.g. `Pice_mar`)
- **`site_quality`** — `"low"`, `"med"`, or `"high"`, binned from the ratio `maxANPP / species$maxANPP` using `siteQualityBins` thresholds
- **`ecoregion`** — from `speciesEcoregion$ecoregionGroup`

## Biomass → Volume Conversion

The conversion is done by `biomassVolumeConversion::merchVolume()`, with the method named by the
parameter `volumeConversion` (or the input object `volumeConversionMethod`, which overrides it).
LandR biomass in g/m² is passed as AGB in t/ha (÷ 100), one species per curve. The methods and
their documentation are in that package; the built-in ones are:

| `volumeConversion` | Chain | Notes |
|---|---|---|
| `"boudewynSplit"` (default) | AGB × stemwood share of the biomass-keyed NFI Tables 6_tb/7_tb → merchantable share (`tableMerch`, LandRCBM's `merchantabilityParams.csv`) → inverse of Boudewyn eq. 1 (Table 3) | Needs `merchantabilityParams.csv` from Google Drive on first run |
| `"boudewynInverse"` | Exact inverse of the forward Boudewyn chain (eq. 1-7, Tables 3-7; `CBMutils::AGBtoM3()`), blending across ambiguous ranges | The conversion of module versions 0.2-0.3 |
| `"boudewynHybrid"` | 6_tb stemwood → inverse of eq. 2-3 → inverse of eq. 1 | For comparison |

- Below `minMerchAge` (default 15 years) volume is 0: the method's onset rule.
- The tables are fetched at init by `biomassVolumeConversion::merchVolumeTables()` into
  `inputPath(sim)` (prepInputs), only for the methods in use; a method without tables fetches
  nothing and runs offline. The conversion method's id (its registered name, or
  `<name>#<digest of its definition>` for a modified or custom method) and the versions of its own
  tables (`paramVersion`) are part of each cached curve's `inputsKey`: another method, an edited
  method or a new table version rebuilds the curves. Since `biomassVolumeConversion` 0.1.0
  (commit 6221dc1; pinned now at d4736d4, 0.1.1) the version of each NFI set (`nfi_current`,
  `nfi_2007`) covers every file
  of the set, and `tableMerch`'s version its whole file (or the normalised table), so an edit of
  any table file a method uses (e.g. one Table 6_tb coefficient) rebuilds its curves. The method id covers code only, not values a function captures
  from its environment nor what a registered name points to: after changing those, clear the
  curve cache (`ws3YieldCurves.rds` in the output path), or select a registered method under a new
  method name (an unregistered, custom method can also get a new label).
- `yieldCurves$conversion` is the method's label, with " (modified)" appended for a method that
  carries a registered name or label without being that registered method.
- `volumeConversionCompare` (default empty) names further methods: every published curve is also
  converted with them, into `yieldCurvesCompare`, with one log line per curve giving the largest
  volume ratio between the methods (max / min of the positive volumes at an age, over ages where
  the largest is at least 1 m³/ha). The conversion method's rows use the same tables as its
  curves and equal `yieldCurves`. A comparison
  method that fails for some species keys warns and gets `NA` volumes; the run continues. A
  failure to fetch a comparison method's tables stops init.
- Version 0.1.0 used the Table 6_tb stemwood share of biomass as merchantable-tree stemwood and
  inverted Table 3, which overstated merchantable volume. See `NEWS.md`.

Parameters are stratified by `canfi_species × juris_id × ecozone`. A bundled lookup table (`data/species_boudewyn_lookup.csv`) maps LandR `speciesCode` → Boudewyn keys for 11 common boreal BC species.

## SpaDES Metadata

### Input Objects

| Object | Class | Source |
|---|---|---|
| `cohortData` | `data.table` | `Biomass_core` |
| `species` | `data.table` | `Biomass_borealDataPrep` |
| `speciesEcoregion` | `data.table` | `Biomass_borealDataPrep` |
| `pixelGroupMap` | `SpatRaster` | `Biomass_borealDataPrep` |
| `volumeConversionMethod` | method object or function (optional) | user; overrides `volumeConversion` |

### Output Objects

| Object | Class | Description |
|---|---|---|
| `ws3YieldCurves` | named list | Keyed by dev type tuple string; each element is `data.frame(age, vol_m3ha, lowConfidence, B_gm2)`; `lowConfidence`: ambiguous biomass, outside the Boudewyn models' data range (below Table 7 `vol_min`, above Table 3 `volm`), or missing biomass |
| `yieldCurves` | `data.table` | The curves of `ws3YieldCurves` built from the current inputs and parameters (each curve's `inputsKey` equals the one computed now for its dev type; curves cached under another configuration, such as another jurisdiction, ecozone, `maxSimAge`, `minMerchAge`, conversion method or species traits, are left out, in `ws3YieldCurves` order) in the shared `yieldCurves` schema (`integrationSchemas`): `curveID` = the dev type tuple string, `volume` = `vol_m3ha`, `biomass` = `B_gm2 / 100` (Mg/ha), `native = "biomass"`, `conversion` = the method's label, `utilisation = "CanFI/<boudewynJurisdiction>"`, `volumeBasis = "unknown"`, plus `lowConfidence`. Set wherever `ws3YieldCurves` is; `ws3YieldCurves` is unchanged and still holds every cached curve |
| `yieldCurvesCompare` | `data.table` | Only when `volumeConversionCompare` is not empty: `curveID`, `age`, `method`, `volume` (m³/ha), `stem`, `merchStem` (t/ha) for the conversion method and each comparison method |

### Parameters

| Parameter | Default | Description |
|---|---|---|
| `ws3PeriodLength` | from `.globals` | Years between WS3 planning solves |
| `maxSimAge` | `300` | Maximum stand age simulated for yield curves |
| `siteQualityBins` | `c(0.33, 0.67)` | Thresholds for low/med/high site quality bins |
| `minMerchAge` | `15` | Stand age below which merchantable volume is 0 (the method's onset rule) |
| `volumeConversion` | `"boudewynSplit"` | `biomassVolumeConversion` method converting biomass to volume |
| `volumeConversionCompare` | `character(0)` | Further methods for `yieldCurvesCompare` |
| `boudewynJurisdiction` | `"BC"` | Province/territory of the Boudewyn parameters |
| `boudewynEcozone` | `NA` | Ecozone of the Boudewyn parameters; `NA` = the species lookup's default |

### Events

| Event | Priority | Timing |
|---|---|---|
| `init` | — | Once at sim start — load cache |
| `updateCurves` | 1 | Every `ws3PeriodLength` years (before `ws3Plan` at priority 2) |

## File Structure

```
biomass_yieldTablesWS3/
├── biomass_yieldTablesWS3.R   # SpaDES module definition + doEvent dispatcher
├── R/
│   ├── yieldCurvesTable.R     # ws3CurvesToYieldCurves(): ws3YieldCurves as the shared yieldCurves table
│   ├── curveCache.R           # loadCurveCache(), saveCurveCache(), diffDevTypes()
│   ├── simStand.R             # simulateStand(): minimal Biomass_core sim per dev type
│   └── boudewynConvert.R      # boudewynBiomassToVol(): B → m³/ha with biomassVolumeConversion; compareCurves()
└── data/
    └── species_boudewyn_lookup.csv   # speciesCode → canfi_species / juris_id / ecozone
```

## Usage

This module is meant to be used as part of the LandR–WS3 coupled system. See [`global.R`](https://github.com/AllenLarocque/WS3_LandR) for a complete setup example using `SpaDES.project::setupProject()`.

```r
modules = c(
  "PredictiveEcology/Biomass_borealDataPrep@main",
  "PredictiveEcology/Biomass_core@main",
  "AllenLarocque/biomass_yieldTablesWS3@main",
  "AllenLarocque/biomass_ws3Harvest@main"
)
```

## Dependencies

- R: `SpaDES.core`, `data.table`, `terra`, `qs2`
- Biomass_core (downloaded automatically if not present in `modulePath`)
- `biomassVolumeConversion`, `CBMutils`
- `digest`
- The methods' tables (NFI Boudewyn tables and, for `boudewynSplit`, `merchantabilityParams.csv`): downloaded automatically on first run to `inputPath(sim)` by `biomassVolumeConversion::merchVolumeTables()`

## Related Modules

- [`biomass_ws3Harvest`](https://github.com/AllenLarocque/biomass_ws3Harvest) — consumes `ws3YieldCurves`; runs the WS3 solve and applies harvest
- [`Biomass_core`](https://github.com/PredictiveEcology/Biomass_core) — used internally to simulate stand growth
- [`Biomass_borealDataPrep`](https://github.com/PredictiveEcology/Biomass_borealDataPrep) — provides species and ecoregion parameters

## References

- Boudewyn, P., Song, X., Magnussen, S., & Gillis, M. D. (2007). *Model-based, volume-to-biomass conversion for forested and vegetated land in Canada*. Natural Resources Canada, Canadian Forest Service.
- Scheller, R. M., & Mladenoff, D. J. (2004). LANDIS-II / LandR Biomass model.
- Nelson, J. (2003). *Forest-level models and challenging policy: a case study.* UBC Faculty of Forestry. (WS3)
