# helper-fixtures.R — shared mock data and setup for biomass_yieldTablesWS3 tests
#
# testthat always evaluates helper files with wd = the test directory
# (modules/biomass_yieldTablesWS3/tests/testthat/).  All source() calls below
# are relative to that directory.
#
# Usage:
#   testthat::test_local("modules/biomass_yieldTablesWS3")   # from project root
#   devtools::test()                                          # from module root

library(data.table)

# Source module helpers — ../../R/ resolves to modules/biomass_yieldTablesWS3/R/
source("../../R/curveCache.R")
source("../../R/yieldCurvesTable.R")
source("../../R/simStand.R")
source("../../R/boudewynConvert.R")

# The module's version from its defineModule() metadata, and the `source` string of its yieldCurves
ytModuleVersion <- as.character(SpaDES.core::moduleVersion("biomass_yieldTablesWS3",
                                                            path = normalizePath(file.path("..", "..", ".."))))
ytSource <- yieldCurvesSource(version = ytModuleVersion)

# TESTTHAT_WD — absolute path to the project root.
# Tests are 4 directory levels below the project root:
#   <project>/modules/biomass_yieldTablesWS3/tests/testthat/
# Used by loadSpeciesLookup() and the species lookup test to locate files in
# inputs/ and data/ relative to the project root.
# testthat (>= 3) sets TESTTHAT_WD itself, to this test directory, so it is always overwritten
# here (else every test that needs inputs/ or data/ skipped silently). The project root is
# YTWS3_PROJECT_ROOT when set (e.g. a clone outside a project's modules/ folder), else 4 levels up.
local({
  root <- Sys.getenv("YTWS3_PROJECT_ROOT")
  if (!nzchar(root)) root <- file.path(getwd(), "..", "..", "..", "..")
  Sys.setenv(TESTTHAT_WD = normalizePath(root))
})

# The conversion parts of the curve cache key and of yieldCurves, for tests that do not convert
mockConv  <- "boudewynInverse|NFI-current@00000000"            # conversionKey()
mockLabel <- "Boudewyn2007 exact inverse (CBMutils::AGBtoM3)"   # the method's label

# ── Mock data factories ──────────────────────────────────────────────────────

#' Minimal species data.table (2 species, realistic boreal parameters)
mock_species <- function() {
  data.table(
    speciesCode    = c("Pice_mar", "Pice_gla"),
    longevity      = c(200L, 250L),
    mortalityshape = c(15, 10),
    growthcurve    = c(0.25, 0.25)
  )
}

#' Minimal speciesEcoregion data.table (2 species × 2 ecoregions)
mock_speciesEcoregion <- function() {
  data.table(
    speciesCode    = c("Pice_mar", "Pice_gla", "Pice_mar", "Pice_gla"),
    ecoregionGroup = c("ECO_1",    "ECO_1",    "ECO_2",    "ECO_2"),
    maxANPP        = c(100,        120,         80,          90),
    maxB           = c(10000,      12000,       8000,        9000)
  )
}

#' Minimal cohortData (4 cohorts across 3 pixel groups, 2 ecoregions)
mock_cohortData <- function() {
  data.table(
    pixelGroup     = c(1L, 1L, 2L, 3L),
    speciesCode    = c("Pice_mar", "Pice_gla", "Pice_mar", "Pice_gla"),
    ecoregionGroup = c("ECO_1",    "ECO_1",    "ECO_2",    "ECO_1"),
    age            = c(50L,        30L,         80L,        10L),
    B              = c(5000,       3000,        8000,       500)
  )
}

# ── Skip helpers ─────────────────────────────────────────────────────────────

#' Skip if Boudewyn CSV files are absent from project inputs/
skip_if_no_boudewyn <- function() {
  wd <- Sys.getenv("TESTTHAT_WD")
  has <- function(n) any(file.exists(file.path(wd, "inputs", paste0(c("boudewyn_table", "appendix2_table"), n, ".csv"))))
  if (!all(vapply(3:7, has, logical(1)))) {
    testthat::skip(
      "Boudewyn Tables 3-7 not found in inputs/ (boudewyn_tableN.csv or appendix2_tableN.csv); a module run downloads them"
    )
  }
}

#' Skip if species_boudewyn_lookup.csv is absent from module data/
skip_if_no_lookup <- function() {
  wd   <- Sys.getenv("TESTTHAT_WD")
  path <- file.path(wd, "modules", "biomass_yieldTablesWS3", "data",
                    "species_boudewyn_lookup.csv")
  if (!file.exists(path)) {
    testthat::skip(
      "species_boudewyn_lookup.csv not found in modules/biomass_yieldTablesWS3/data/"
    )
  }
}
