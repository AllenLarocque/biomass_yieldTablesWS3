# The biomass -> volume conversion through biomassVolumeConversion (module 0.4.0): methods,
# regression against 0.3.2, cache key, comparison output and the whole module.

inverseLabel <- "Boudewyn2007 exact inverse (CBMutils::AGBtoM3)"   # 0.3.x `conversion` text
splitLabel   <- "Boudewyn2007 split (6_tb, tableMerch, eq. 1)"

convert <- function(ageB, canfi = 101L, method = "boudewynSplit", minMerchAge = 15L)
  boudewynBiomassToVol(ageB, canfi_species = canfi, juris_id = "BC", ecozone = 9L,
                       minMerchAge = minMerchAge, method = method, tables = ytFixtureTables())

# ── regression: volumeConversion = "boudewynInverse" gives the 0.3.2 curves ─────────────────────

test_that("boudewynInverse gives the 0.3.2 curves of the mock dev types (relative tolerance 1e-7)", {
  canfi <- c(Pice_mar = 101L, Pice_gla = 105L)
  for (mma in c(15L, 0L, 30L)) {
    for (nm in names(trj <- ytMockTrajectories())) {
      ageB <- trj[[nm]]
      sp <- strsplit(nm, "|", fixed = TRUE)[[1]][1]
      new <- convert(ageB, canfi[[sp]], "boudewynInverse", minMerchAge = mma)
      ref <- boudewynBiomassToVol_v032(ageB, ytParams(canfi[[sp]]), minMerchAge = mma)
      info <- paste(nm, "minMerchAge", mma)
      expect_identical(names(new), c("age", "vol_m3ha", "lowConfidence"), info = info)
      expect_identical(new$age, ref$age, info = info)
      expect_equal(new$vol_m3ha, ref$vol_m3ha, tolerance = 1e-7, info = info)
      expect_identical(new$lowConfidence, ref$lowConfidence, info = info)
      expect_identical(new$vol_m3ha == 0, ref$vol_m3ha == 0, info = info)
    }
  }
})

test_that("the regression covers an ambiguous range (white spruce near 60 t/ha) and the onset", {
  B <- seq(58, 64, by = 0.25)
  ageB <- data.frame(age = c(5L, 14L, seq_along(B[-(1:2)]) + 39L), B_gm2 = B * 100)
  new <- convert(ageB, 105L, "boudewynInverse")
  ref <- boudewynBiomassToVol_v032(ageB, ytParams(105L))
  expect_true(any(CBMutils::AGBtoM3(B, ytParams(105L))$ambiguous))
  expect_equal(new$vol_m3ha, ref$vol_m3ha, tolerance = 1e-7)
  expect_identical(new$lowConfidence, ref$lowConfidence)
  expect_identical(new$vol_m3ha[1:2], c(0, 0))     # below minMerchAge: the package's onset rule
})

test_that("missing biomass still gives volume 0, flagged low confidence, with a warning", {
  ageB <- data.frame(age = 40:44, B_gm2 = c(5900, 6050, NA, 6150, 6300))
  expect_warning(new <- convert(ageB, 105L, "boudewynInverse"), "NA")
  ref <- suppressWarnings(boudewynBiomassToVol_v032(ageB, ytParams(105L)))
  expect_identical(new$vol_m3ha[3], 0)
  expect_identical(new$lowConfidence, ref$lowConfidence)
  expect_equal(new$vol_m3ha, ref$vol_m3ha, tolerance = 1e-7)
})

# ── default method ──────────────────────────────────────────────────────────────────────────────

test_that("the default method is boudewynSplit, on AGB in t/ha (g/m2 / 100)", {
  expect_identical(formals(boudewynBiomassToVol)$method, "boudewynSplit")
  ageB <- ytMockTrajectories()[["Pice_gla|ECO_1"]]
  def <- boudewynBiomassToVol(ageB, 105L, "BC", 9L, tables = ytFixtureTables())
  x <- data.table(AGB = ageB$B_gm2 / 100, age = as.integer(ageB$age), canfi_species = 105L,
                  juris_id = "BC", ecozone = 9L)
  pkg <- biomassVolumeConversion::merchVolume(x, "boudewynSplit", tables = ytFixtureTables())
  expect_identical(def$vol_m3ha, pkg$vol)
  expect_identical(def$lowConfidence, pkg$lowConfidence)
  inv <- convert(ageB, 105L, "boudewynInverse")
  expect_false(isTRUE(all.equal(def$vol_m3ha, inv$vol_m3ha)))   # split values, not the inverse
  expect_true(all(def$vol_m3ha[ageB$age < 15] == 0))
})

test_that("boudewynBiomassToVol takes one method and validates minMerchAge", {
  ageB <- data.frame(age = 40:41, B_gm2 = c(5000, 6000))
  expect_error(convert(ageB, method = c("boudewynSplit", "boudewynInverse")), "single")
  expect_error(convert(ageB, minMerchAge = NA), "minMerchAge")
  expect_error(convert(ageB, method = "noSuchMethod"), "noSuchMethod")
})

# ── method resolution ───────────────────────────────────────────────────────────────────────────

test_that("resolveVolumeConversion: the parameter, the overriding input object, the comparison list", {
  r <- resolveVolumeConversion("boudewynSplit")
  expect_s3_class(r$method, "mvMethod")
  expect_identical(r$method$name, "boudewynSplit")
  expect_identical(r$compare, list())
  r <- resolveVolumeConversion("boudewynInverse", c("boudewynSplit", "boudewynHybrid"))
  expect_identical(vapply(r$compare, `[[`, "", "name"), c("boudewynSplit", "boudewynHybrid"))
  # the conversion method itself is left out of the comparison list, with a message
  expect_message(r <- resolveVolumeConversion("boudewynSplit", c("boudewynSplit", "boudewynHybrid")),
                 "boudewynSplit")
  expect_identical(vapply(r$compare, `[[`, "", "name"), "boudewynHybrid")
  # an input object (method object or function) overrides the parameter, with a message
  expect_message(r <- resolveVolumeConversion("boudewynSplit", override = "boudewynInverse"),
                 "overrides")
  expect_identical(r$method$name, "boudewynInverse")
  f <- function(x, tables) data.table(vol = x$AGB, lowConfidence = FALSE, stem = x$AGB, merchStem = x$AGB)
  attr(f, "label") <- "toy"
  expect_message(r <- resolveVolumeConversion("boudewynSplit", override = f), "overrides")
  expect_identical(r$method$name, "toy")
  expect_message(r <- resolveVolumeConversion("boudewynSplit",
                   override = biomassVolumeConversion::merchVolumeMethod("boudewynHybrid")), "overrides")
  expect_identical(r$method$name, "boudewynHybrid")
  expect_error(resolveVolumeConversion("noSuchMethod"), "noSuchMethod")
  expect_error(resolveVolumeConversion(c("boudewynSplit", "boudewynInverse")), "volumeConversion")
  expect_error(resolveVolumeConversion("boudewynForward"), "toVolume")
})

# ── cache key ───────────────────────────────────────────────────────────────────────────────────

test_that("conversionKey is the method name and its parameter version", {
  tb <- ytFixtureTables()
  pv <- attr(tb, "paramVersion")
  ks <- conversionKey(biomassVolumeConversion::merchVolumeMethod("boudewynSplit"), tb)
  expect_identical(ks, paste0("boudewynSplit|", pv[["nfi_current"]], ";", pv[["tableMerch"]]))
  ki <- conversionKey(biomassVolumeConversion::merchVolumeMethod("boudewynInverse"), tb)
  expect_identical(ki, paste0("boudewynInverse|", pv[["nfi_current"]]))
})

test_that("curveInputsKey ends with |conv=<method>|<paramVersion>, so a changed method or table rebuilds", {
  skip_if_no_boudewyn()
  bk <- list(canfi_species = 101L, juris_id = "BC", ecozone = 9L)
  key <- function(conv) curveInputsKey("Pice_mar", "ECO_1", mock_species(), mock_speciesEcoregion(),
                                       300L, bk, conversion = conv)
  kS <- key("boudewynSplit|NFI-current@aaaaaaaa;tableMerch@bbbbbbbb")
  expect_match(kS, "|conv=boudewynSplit|NFI-current@aaaaaaaa;tableMerch@bbbbbbbb", fixed = TRUE)
  expect_true(startsWith(kS, paste0("v", .curveAlgorithmVersion, "|")))
  kI <- key("boudewynInverse|NFI-current@aaaaaaaa")
  kS2 <- key("boudewynSplit|NFI-current@aaaaaaaa;tableMerch@cccccccc")
  cache <- list("Pice_mar|med|ECO_1" = structure(data.frame(age = 0, vol_m3ha = 0), inputsKey = kS))
  expect_identical(staleDevTypes("Pice_mar|med|ECO_1", kS, cache), character(0))
  expect_identical(staleDevTypes("Pice_mar|med|ECO_1", kI, cache), "Pice_mar|med|ECO_1")
  expect_identical(staleDevTypes("Pice_mar|med|ECO_1", kS2, cache), "Pice_mar|med|ECO_1")
  expect_error(curveInputsKey("Pice_mar", "ECO_1", mock_species(), mock_speciesEcoregion(), 300L, bk),
               "conversion")
})

test_that("the curve algorithm version is bumped, so curves cached by 0.3.x are dropped", {
  expect_identical(.curveAlgorithmVersion, 3L)
  old <- structure(data.frame(age = 0, vol_m3ha = 0), inputsKey = "v2|longevity=0x1p+7")
  expect_length(dropObsoleteCurves(list(a = old)), 0L)
})

# ── yieldCurves conversion text ─────────────────────────────────────────────────────────────────

test_that("ws3CurvesToYieldCurves writes the method's label in `conversion`", {
  cv <- list("Pice_mar|med|ECO_1" = data.frame(age = 0:2, vol_m3ha = c(0, 1, 2),
                                               lowConfidence = FALSE, B_gm2 = c(0, 100, 200)))
  x <- ws3CurvesToYieldCurves(cv, "BC", source = ytSource, conversion = splitLabel)
  expect_identical(unique(x$conversion), splitLabel)
  expect_error(ws3CurvesToYieldCurves(cv, "BC", source = ytSource), "conversion")
})

# ── comparison ──────────────────────────────────────────────────────────────────────────────────

ytCurve <- function(ageB, canfi, method = "boudewynSplit") {
  cv <- convert(ageB, canfi, method)
  cv$B_gm2 <- ageB$B_gm2
  cv
}

test_that("compareCurves: one block per method, the conversion method's rows equal the curve", {
  trj <- ytMockTrajectories(150L)
  curves <- list("Pice_mar|med|ECO_1" = ytCurve(trj[["Pice_mar|ECO_1"]], 101L),
                 "Pice_gla|med|ECO_2" = ytCurve(trj[["Pice_gla|ECO_2"]], 105L))
  keys <- boudewynKeysForSpecies(c("Pice_mar", "Pice_gla"), "BC", NA_integer_)
  r <- resolveVolumeConversion("boudewynSplit", c("boudewynInverse", "boudewynHybrid"))
  msgs <- testthat::capture_messages(
    cmp <- compareCurves(curves, keys, r$method, r$compare, ytFixtureTables(), 15L))
  expect_s3_class(cmp, "data.table")
  expect_identical(names(cmp), c("curveID", "age", "method", "volume", "stem", "merchStem"))
  expect_identical(unique(cmp$method), c("boudewynSplit", "boudewynInverse", "boudewynHybrid"))
  expect_identical(unique(cmp$curveID), names(curves))
  expect_equal(nrow(cmp), 3L * sum(vapply(curves, nrow, 1L)))
  for (k in names(curves)) {
    own <- cmp[curveID == k & method == "boudewynSplit"]
    expect_identical(own$volume, curves[[k]]$vol_m3ha)
    expect_identical(own$age, as.integer(curves[[k]]$age))
    inv <- cmp[curveID == k & method == "boudewynInverse"]
    expect_equal(inv$volume, convert(data.frame(age = curves[[k]]$age, B_gm2 = curves[[k]]$B_gm2),
                                     keys[[sub("\\|.*", "", k)]]$canfi_species, "boudewynInverse")$vol_m3ha,
                 tolerance = 1e-7)
  }
  # one log line per curve
  expect_length(grep("largest volume ratio between methods", msgs), length(curves))
  expect_length(grep("Pice_mar|med|ECO_1", msgs, fixed = TRUE), 1L)
})

test_that("an extra method that fails for some keys warns; its rows get NA and the others convert (Review Focus 4)", {
  tb <- ytLocalTables(dir = ytFixtureDir(c(`merchantabilityParams.csv` = ",BC,9,101,")))
  trj <- ytMockTrajectories(100L)
  curves <- list("Pice_mar|med|ECO_1" = ytCurve(trj[["Pice_mar|ECO_1"]], 101L, "boudewynInverse"),
                 "Pice_gla|med|ECO_1" = ytCurve(trj[["Pice_gla|ECO_1"]], 105L, "boudewynInverse"))
  keys <- boudewynKeysForSpecies(c("Pice_mar", "Pice_gla"), "BC", NA_integer_)
  r <- resolveVolumeConversion("boudewynInverse", "boudewynSplit")
  w <- testthat::capture_warnings(suppressMessages(
    cmp <- compareCurves(curves, keys, r$method, r$compare, tb, 15L)))
  expect_length(grep("boudewynSplit", w), 1L)
  expect_match(w[grep("boudewynSplit", w)], "101/BC/9")
  bad <- cmp[curveID == "Pice_mar|med|ECO_1" & method == "boudewynSplit"]
  expect_true(all(is.na(bad$volume)))
  ok <- cmp[curveID == "Pice_gla|med|ECO_1" & method == "boudewynSplit"]
  expect_false(anyNA(ok$volume))
  expect_identical(cmp[method == "boudewynInverse" & curveID == "Pice_mar|med|ECO_1"]$volume,
                   curves[["Pice_mar|med|ECO_1"]]$vol_m3ha)
})

# ── the whole module ────────────────────────────────────────────────────────────────────────────

test_that("module default: boudewynSplit, conversion = its label, no yieldCurvesCompare", {
  sim <- runYT()
  yc <- sim$yieldCurves
  expect_gt(nrow(yc), 0L)
  expect_identical(unique(yc$conversion), splitLabel)
  expect_identical(SpaDES.core::P(sim, module = "biomass_yieldTablesWS3")$volumeConversion, "boudewynSplit")
  expect_null(sim$yieldCurvesCompare)
  expect_true(all(grepl("|conv=boudewynSplit|NFI-current@", vapply(sim$ws3YieldCurves, attr, "", "inputsKey"),
                        fixed = TRUE)))
})

test_that("module: boudewynInverse gives the 0.3.2 curves and text; a changed method rebuilds cached curves", {
  inDir <- ytFixtureDir(); outDir <- tempfile("ytOut")
  sim1 <- runYT(list(volumeConversion = "boudewynInverse"), inputPath = inDir, outputPath = outDir)
  yc <- sim1$yieldCurves
  expect_identical(unique(yc$conversion), inverseLabel)
  canfi <- c(Pice_mar = 101L, Pice_gla = 105L)
  for (k in unique(yc$curveID)) {
    sp <- sub("\\|.*", "", k)
    cv <- sim1$ws3YieldCurves[[k]]
    ref <- boudewynBiomassToVol_v032(data.frame(age = cv$age, B_gm2 = cv$B_gm2), ytParams(canfi[[sp]]))
    expect_equal(yc[curveID == k]$volume, ref$vol_m3ha, tolerance = 1e-7, info = k)
    expect_identical(yc[curveID == k]$lowConfidence, ref$lowConfidence, info = k)
  }
  # same output folder (curve cache), default method: every cached curve is rebuilt
  msgs <- testthat::capture_messages(sim2 <- runYT(inputPath = inDir, outputPath = outDir))
  expect_true(any(grepl(sprintf("%d of them cached from different inputs", length(unique(yc$curveID))), msgs)))
  expect_identical(unique(sim2$yieldCurves$conversion), splitLabel)
  expect_false(isTRUE(all.equal(sim2$yieldCurves$volume, yc$volume)))
  # unchanged configuration: nothing rebuilt
  msgs <- testthat::capture_messages(runYT(inputPath = inDir, outputPath = outDir))
  expect_true(any(grepl("all dev type curves already cached", msgs)))
})

test_that("module: volumeConversionCompare creates yieldCurvesCompare with three methods", {
  sim <- runYT(list(volumeConversionCompare = c("boudewynInverse", "boudewynHybrid")))
  cmp <- sim$yieldCurvesCompare
  expect_s3_class(cmp, "data.table")
  expect_identical(names(cmp), c("curveID", "age", "method", "volume", "stem", "merchStem"))
  expect_identical(unique(cmp$method), c("boudewynSplit", "boudewynInverse", "boudewynHybrid"))
  expect_setequal(unique(cmp$curveID), unique(sim$yieldCurves$curveID))
  own <- cmp[method == "boudewynSplit"]
  m <- merge(own, sim$yieldCurves[, .(curveID, age, ycVolume = volume)], by = c("curveID", "age"))
  expect_identical(nrow(m), nrow(sim$yieldCurves))
  expect_identical(m$volume, m$ycVolume)
})

test_that("module: an extra method failing for some keys warns and the run continues (Review Focus 4)", {
  inDir <- ytFixtureDir(c(`merchantabilityParams.csv` = ",BC,9,101,"))
  w <- testthat::capture_warnings(sim <- runYT(list(volumeConversion = "boudewynInverse",
                                                    volumeConversionCompare = "boudewynSplit"),
                                               inputPath = inDir))
  expect_true(any(grepl("boudewynSplit", w)))
  expect_setequal(unique(sim$yieldCurves$curveID), names(sim$ws3YieldCurves))
  cmp <- sim$yieldCurvesCompare
  expect_true(all(is.na(cmp[method == "boudewynSplit" & startsWith(curveID, "Pice_mar")]$volume)))
  expect_false(anyNA(cmp[method == "boudewynSplit" & startsWith(curveID, "Pice_gla")]$volume))
})

test_that("module: the volumeConversionMethod input object overrides the parameter, with a message", {
  msgs <- testthat::capture_messages(
    sim <- runYT(objects = list(volumeConversionMethod =
                                  biomassVolumeConversion::merchVolumeMethod("boudewynInverse"))))
  expect_true(any(grepl("overrides", msgs)))
  expect_identical(unique(sim$yieldCurves$conversion), inverseLabel)
})
