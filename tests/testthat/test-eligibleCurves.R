# eligibleCurves(): which cached curves the module publishes in yieldCurves

# A cached curve as .updateCurves() stores it, with the inputsKey of its dev type under the given
# jurisdiction / ecozone / parameters
cachedCurve <- function(key, vol, juris = "BC", ecozone = NA_integer_, species = mock_species(),
                        speciesEcoregion = mock_speciesEcoregion(), maxSimAge = 300L,
                        minMerchAge = 15L, conversion = mockConv) {
  parts <- strsplit(key, "|", fixed = TRUE)[[1]]
  bk <- boudewynKeysForSpecies(parts[1], juris, ecozone)[[parts[1]]]
  d <- data.frame(age = 0:3, vol_m3ha = c(0, vol / 4, vol / 2, vol),
                  lowConfidence = FALSE, B_gm2 = c(0, 1000, 2000, 4000))
  attr(d, "inputsKey") <- curveInputsKey(parts[1], parts[3], species, speciesEcoregion, maxSimAge,
                                         bk, minMerchAge = minMerchAge, conversion = conversion)
  d
}

# The species lookup with an AB row for Pice_mar (ecozone 4, present in Boudewyn's AB tables), for
# the duration of the calling test
withABLookup <- function(env = parent.frame()) {
  lut <- loadSpeciesLookup(file.path("..", "..", "data", "species_boudewyn_lookup.csv"))
  .pkgEnv$speciesLookup <- rbind(lut, data.frame(speciesCode = "Pice_mar", canfi_species = 101L,
                                                 sw_hw = "sw", juris_id = "AB", ecozone_default = 4L))
  withr::defer(.pkgEnv$speciesLookup <- lut, envir = env)
}

eligible <- function(cache, juris = "BC", ecozone = NA_integer_, species = mock_species(),
                     speciesEcoregion = mock_speciesEcoregion(), maxSimAge = 300L, minMerchAge = 15L,
                     conversion = mockConv)
  eligibleCurves(cache, species, speciesEcoregion, maxSimAge, juris, ecozone, minMerchAge, conversion)

test_that("with an unchanged configuration every cached curve is eligible and the table is the same", {
  skip_if_no_boudewyn()
  loadSpeciesLookup(file.path("..", "..", "data", "species_boudewyn_lookup.csv"))
  cache <- list("Pice_gla|low|ECO_2"  = cachedCurve("Pice_gla|low|ECO_2", 40),
                "Pice_mar|high|ECO_1" = cachedCurve("Pice_mar|high|ECO_1", 100),
                "Pice_mar|med|ECO_1"  = cachedCurve("Pice_mar|med|ECO_1", 70),
                "Pice_mar|low|ECO_2"  = cachedCurve("Pice_mar|low|ECO_2", 30))
  expect_identical(eligible(cache), cache)
  expect_identical(ws3CurvesToYieldCurves(eligible(cache), "BC", source = ytSource, conversion = mockLabel), ws3CurvesToYieldCurves(cache, "BC", source = ytSource, conversion = mockLabel))
  expect_identical(eligible(list()), list())
})

test_that("a BC-built cached curve is not published after switching to AB (Codex final review, 3)", {
  skip_if_no_boudewyn()
  withABLookup()
  # cache from an earlier BC run, then today's AB run builds Sp|low|E1 only
  cache <- list("Pice_mar|high|ECO_1" = cachedCurve("Pice_mar|high|ECO_1", 100, juris = "BC"),
                "Pice_mar|low|ECO_1"  = cachedCurve("Pice_mar|low|ECO_1", 50, juris = "AB"))
  ab <- eligible(cache, juris = "AB")
  expect_identical(names(ab), "Pice_mar|low|ECO_1")
  yc <- ws3CurvesToYieldCurves(ab, "AB", source = ytSource, conversion = mockLabel)
  expect_false("Pice_mar|high|ECO_1" %in% yc$curveID)   # a classifier asking for it gets no exact hit
  expect_equal(max(yc$volume), 50)
  # and the other way round: back to BC, the AB curve is left out
  expect_identical(names(eligible(cache, juris = "BC")), "Pice_mar|high|ECO_1")
  # Pice_gla has no AB lookup row: its BC curve cannot be keyed under AB and is left out
  cache[["Pice_gla|med|ECO_1"]] <- cachedCurve("Pice_gla|med|ECO_1", 60, juris = "BC")
  expect_identical(names(eligible(cache, juris = "AB")), "Pice_mar|low|ECO_1")
})

test_that("curves cached under other parameters or species traits are left out, in cache order", {
  skip_if_no_boudewyn()
  loadSpeciesLookup(file.path("..", "..", "data", "species_boudewyn_lookup.csv"))
  sp2 <- mock_species(); sp2[speciesCode == "Pice_mar", growthcurve := 0.5]
  cache <- list("Pice_gla|low|ECO_2"  = cachedCurve("Pice_gla|low|ECO_2", 40),
                "Pice_mar|high|ECO_2" = cachedCurve("Pice_mar|high|ECO_2", 90, minMerchAge = 20L),
                "Pice_mar|med|ECO_1"  = cachedCurve("Pice_mar|med|ECO_1", 70),
                "Pice_gla|high|ECO_1" = cachedCurve("Pice_gla|high|ECO_1", 80, maxSimAge = 250L),
                "Pice_mar|low|ECO_1"  = cachedCurve("Pice_mar|low|ECO_1", 30, species = sp2),
                "Pice_gla|med|ECO_1"  = cachedCurve("Pice_gla|med|ECO_1", 60, ecozone = 14L),
                "Pice_mar|low|ECO_2"  = cachedCurve("Pice_mar|low|ECO_2", 20))
  expect_identical(names(eligible(cache)), c("Pice_gla|low|ECO_2", "Pice_mar|med|ECO_1", "Pice_mar|low|ECO_2"))
  # under the other parameters, the matching curves are the eligible ones
  expect_true("Pice_mar|high|ECO_2" %in% names(eligible(cache, minMerchAge = 20L)))
  expect_true("Pice_gla|high|ECO_1" %in% names(eligible(cache, maxSimAge = 250L)))
  expect_true("Pice_mar|low|ECO_1" %in% names(eligible(cache, species = sp2)))
  expect_identical(names(eligible(cache, ecozone = 14L)), "Pice_gla|med|ECO_1")
})

test_that("curves that cannot be keyed now are left out; species not yet supplied gives none", {
  skip_if_no_boudewyn()
  loadSpeciesLookup(file.path("..", "..", "data", "species_boudewyn_lookup.csv"))
  ok <- cachedCurve("Pice_mar|med|ECO_1", 70)
  noKey <- ok; attr(noKey, "inputsKey") <- NULL
  se <- mock_speciesEcoregion()
  cache <- list("Pice_mar|med|ECO_1" = ok,
                "Pice_mar|med|ECO_9" = ok,          # no speciesEcoregion row for ECO_9
                "Abie_bal|med|ECO_1" = ok,          # no species row, no lookup row
                "Pice_mar|med" = ok,                # name not in three parts
                "Pice_mar|low|ECO_1" = noKey)       # cached without inputsKey
  expect_identical(names(eligible(cache)), "Pice_mar|med|ECO_1")
  expect_length(eligible(cache, species = NULL), 0L)
  expect_length(eligible(cache, speciesEcoregion = NULL), 0L)
  expect_identical(ws3CurvesToYieldCurves(eligible(cache, species = NULL), "BC", source = ytSource, conversion = mockLabel),
                   integrationSchemas::newYieldCurves())
  expect_error(eligible(cache, ecozone = 1.5), "boudewynEcozone")
})

test_that("curves cached with another conversion method or other tables are left out", {
  skip_if_no_boudewyn()
  loadSpeciesLookup(file.path("..", "..", "data", "species_boudewyn_lookup.csv"))
  split <- "boudewynSplit|NFI-current@00000000;tableMerch@00000000"
  cache <- list("Pice_mar|med|ECO_1" = cachedCurve("Pice_mar|med|ECO_1", 70),          # mockConv
                "Pice_gla|low|ECO_2" = cachedCurve("Pice_gla|low|ECO_2", 40, conversion = split),
                "Pice_mar|low|ECO_2" = cachedCurve("Pice_mar|low|ECO_2", 20,
                                                   conversion = "boudewynInverse|NFI-current@11111111"))
  expect_identical(names(eligible(cache)), "Pice_mar|med|ECO_1")
  expect_identical(names(eligible(cache, conversion = split)), "Pice_gla|low|ECO_2")
  expect_error(eligibleCurves(cache, mock_species(), mock_speciesEcoregion(), 300L, "BC", NA_integer_, 15L),
               "conversion")
})
