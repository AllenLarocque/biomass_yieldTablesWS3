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

test_that("known differences from 0.3.2 (NEWS): missing biomass below onset; age 0 with minMerchAge 0", {
  # missing biomass below minMerchAge: flagged now, not in 0.3.2; volume 0 in both
  ageB <- data.frame(age = c(5L, 40L), B_gm2 = c(NA, 6000))
  new <- suppressWarnings(convert(ageB, 105L, "boudewynInverse"))
  ref <- suppressWarnings(boudewynBiomassToVol_v032(ageB, ytParams(105L)))
  expect_identical(new$vol_m3ha[1], 0)
  expect_identical(c(new$lowConfidence[1], ref$lowConfidence[1]), c(TRUE, FALSE))
  # age 0 with biomass and minMerchAge = 0: the onset rule (age > 0) gives 0; 0.3.2 gave a volume
  ageB <- data.frame(age = 0L, B_gm2 = 3000)
  expect_identical(convert(ageB, 105L, "boudewynInverse", minMerchAge = 0L)$vol_m3ha, 0)
  expect_gt(boudewynBiomassToVol_v032(ageB, ytParams(105L), minMerchAge = 0L)$vol_m3ha, 0)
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
  expect_identical(r$id, "boudewynSplit")
  expect_identical(r$label, splitLabel)
  expect_identical(r$compare, list())
  expect_false(r$compareRequested)
  r <- resolveVolumeConversion("boudewynInverse", c("boudewynSplit", "boudewynHybrid"))
  expect_identical(vapply(r$compare, `[[`, "", "name"), c("boudewynSplit", "boudewynHybrid"))
  expect_true(r$compareRequested)
  # the conversion method itself is compared once, with a message
  expect_message(r <- resolveVolumeConversion("boudewynSplit", c("boudewynSplit", "boudewynHybrid")),
                 "boudewynSplit")
  expect_identical(vapply(r$compare, `[[`, "", "name"), "boudewynHybrid")
  # naming only the conversion method still asks for the comparison output
  expect_message(r <- resolveVolumeConversion("boudewynSplit", "boudewynSplit"), "compared once")
  expect_identical(r$compare, list())
  expect_true(r$compareRequested)
  # an input object (method object or function) overrides the parameter, with a message
  expect_message(r <- resolveVolumeConversion("boudewynSplit", override = "boudewynInverse"),
                 "overrides")
  expect_identical(r$id, "boudewynInverse")
  expect_identical(r$label, inverseLabel)
  f <- function(x, tables) data.table(vol = x$AGB, lowConfidence = FALSE, stem = x$AGB, merchStem = x$AGB)
  attr(f, "label") <- "toy"
  expect_message(r <- resolveVolumeConversion("boudewynSplit", override = f), "overrides")
  expect_identical(r$method$name, "toy")
  expect_match(r$id, "^toy#[0-9a-f]{8}$")
  expect_identical(r$label, "toy")
  expect_message(r <- resolveVolumeConversion("boudewynSplit",
                   override = biomassVolumeConversion::merchVolumeMethod("boudewynHybrid")), "overrides")
  expect_identical(r$id, "boudewynHybrid")
  expect_error(resolveVolumeConversion("noSuchMethod"), "noSuchMethod")
  expect_error(resolveVolumeConversion(c("boudewynSplit", "boudewynInverse")), "volumeConversion")
  expect_error(resolveVolumeConversion("boudewynForward"), "toVolume")
})

# A modified copy of the registered split: another merch stage, same name and label
modifiedSplit <- function() {
  m <- biomassVolumeConversion::merchVolumeMethod("boudewynSplit")
  m$stages$merch <- "eq23Inverse"
  m
}

test_that("methodId: the registered name for a registered method, name#digest otherwise", {
  expect_identical(methodId(biomassVolumeConversion::merchVolumeMethod("boudewynSplit")), "boudewynSplit")
  idM <- methodId(modifiedSplit())
  expect_match(idM, "^boudewynSplit#[0-9a-f]{8}$")
  expect_identical(methodId(modifiedSplit()), idM)                 # stable
  # two different unlabelled functions
  f1 <- function(x, tables) data.table(vol = x$AGB, lowConfidence = FALSE, stem = x$AGB, merchStem = x$AGB)
  f2 <- function(x, tables) data.table(vol = 2 * x$AGB, lowConfidence = FALSE, stem = x$AGB, merchStem = x$AGB)
  m1 <- biomassVolumeConversion::merchVolumeMethod(f1)
  m2 <- biomassVolumeConversion::merchVolumeMethod(f2)
  expect_identical(c(m1$name, m2$name), c("custom", "custom"))
  expect_false(methodId(m1) == methodId(m2))
  # two functions with one label
  attr(f1, "label") <- "mine"; attr(f2, "label") <- "mine"
  expect_false(methodId(biomassVolumeConversion::merchVolumeMethod(f1)) ==
                 methodId(biomassVolumeConversion::merchVolumeMethod(f2)))
  # the same code in another environment: the same id
  f1b <- f1; environment(f1b) <- new.env()
  expect_identical(methodId(biomassVolumeConversion::merchVolumeMethod(f1b)),
                   methodId(biomassVolumeConversion::merchVolumeMethod(f1)))
  # onset and chain are part of the definition
  m <- biomassVolumeConversion::merchVolumeMethod("boudewynSplit")
  m$onset <- function(x, tables, minMerchAge) x$age >= minMerchAge
  expect_false(methodId(m) %in% c("boudewynSplit", idM))
})

test_that("a modified copy of a registered method: its own id and label, the registered one stays in the comparison", {
  expect_message(r <- resolveVolumeConversion("boudewynSplit", c("boudewynSplit", "boudewynHybrid"),
                                              override = modifiedSplit()), "overrides")
  expect_identical(vapply(r$compare, `[[`, "", "name"), c("boudewynSplit", "boudewynHybrid"))
  expect_identical(r$label, paste(splitLabel, "(modified)"))
  # a custom function that borrows a registered label is not that method either
  f <- function(x, tables) data.table(vol = x$AGB, lowConfidence = FALSE, stem = x$AGB, merchStem = x$AGB)
  attr(f, "label") <- splitLabel
  expect_identical(conversionLabel(biomassVolumeConversion::merchVolumeMethod(f)), paste(splitLabel, "(modified)"))
  # the comparison keeps both: the modified copy under its id
  trj <- ytMockTrajectories(60L)
  cv <- convert(trj[["Pice_gla|ECO_1"]], 105L, r$method); cv$B_gm2 <- trj[["Pice_gla|ECO_1"]]$B_gm2
  cmp <- suppressMessages(compareCurves(list("Pice_gla|med|ECO_1" = cv),
                                        boudewynKeysForSpecies("Pice_gla", "BC", NA_integer_),
                                        r$method, r$compare, ytFixtureTables(), 15L))
  expect_identical(unique(cmp$method), c(r$id, "boudewynSplit", "boudewynHybrid"))
  expect_identical(cmp[method == r$id]$volume, cv$vol_m3ha)
})

# ── cache key ───────────────────────────────────────────────────────────────────────────────────

test_that("conversionKey: the method id and its own tables' versions, sets sorted; no method code runs", {
  d <- ytFixtureDir()
  own <- function(name) ytLocalTables(list(biomassVolumeConversion::merchVolumeMethod(name)), dir = d)
  tS <- own("boudewynSplit"); pv <- attr(tS, "paramVersion")
  expect_setequal(names(pv), c("nfi_current", "tableMerch"))
  expect_identical(conversionKey(biomassVolumeConversion::merchVolumeMethod("boudewynSplit"), tS),
                   paste0("boudewynSplit|", pv[["nfi_current"]], ";", pv[["tableMerch"]]))
  tI <- own("boudewynInverse")
  expect_identical(conversionKey(biomassVolumeConversion::merchVolumeMethod("boudewynInverse"), tI),
                   paste0("boudewynInverse|", attr(tI, "paramVersion")[["nfi_current"]]))
  # sets in sorted order, whatever the attribute's order
  tb <- structure(list(), paramVersion = c(tableMerch = "tableMerch@b", nfi_current = "NFI-current@a"))
  expect_identical(tablesVersion(tb), "NFI-current@a;tableMerch@b")
  expect_identical(tablesVersion(structure(list(), paramVersion = setNames(character(), character()))), "none")
  # a method whose onset and chain would fail if called: the key is still built
  boom <- function(x, tables) stop("chain called")
  attr(boom, "label") <- "boom"
  m <- biomassVolumeConversion::merchVolumeMethod(boom)
  m$onset <- function(x, tables, minMerchAge) stop("onset called")
  expect_match(conversionKey(m, ytLocalTables(list(m), dir = d)), "^boom#[0-9a-f]{8}\\|none$")
})

test_that("curveInputsKey ends with |conv=<method>|<paramVersion>, so a changed method or table rebuilds", {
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
  # the 0.3.x Boudewyn coefficient fields are gone: no table is read to build the key
  expect_false(grepl("|table3=", kS, fixed = TRUE))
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

# ── fix round 1 ─────────────────────────────────────────────────────────────────────────────────

# SpaDES warns when a function is put in the simList (here: the volumeConversionMethod input
# object); that warning only is muffled
quietFn <- function(expr) withCallingHandlers(expr, warning = function(w)
  if (grepl("has been added to the simList", conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning"))

test_that(".largestRatio: the largest max/min over the ages with two positive volumes, the largest >= 1 m3/ha", {
  res <- data.table(curveID = "a", age = rep(c(40L, 41L, 42L), each = 3L), method = rep(c("A", "B", "C"), 3L),
                    volume = c(20, 2, 0, 6, 4, 3, 0.9, 0.001, 0))
  expect_match(.largestRatio(res), "10.000 at age 40 (A 20.0 / B 2.0", fixed = TRUE)   # age 42 (900x) left out
  res$volume[1] <- 1; res$volume[2] <- 0.5
  expect_match(.largestRatio(res), "2.000 at age 40", fixed = TRUE)                     # exactly 1 m3/ha counts
  res$volume <- c(NA, 2, 0, 0, 4, 0, 0.9, 0.5, 0)
  expect_match(.largestRatio(res), "no age where two methods")
})

test_that("a whole-call failure without failing keys says so in the warning", {
  trj <- ytMockTrajectories(40L)
  cv <- ytCurve(trj[["Pice_gla|ECO_1"]], 105L)   # before the mock
  real <- biomassVolumeConversion::merchVolume
  testthat::local_mocked_bindings(merchVolume = function(x, method, ...) {
    out <- real(x, method, ...)
    if (is.list(method) && !inherits(method, "mvMethod"))   # the comparison call only
      warning(warningCondition("whole call failed", method = "boudewynHybrid", keys = character(),
                               error = "whole call failed", class = "mvMethodFailure"))
    out
  }, .package = "biomassVolumeConversion")
  r <- resolveVolumeConversion("boudewynSplit", "boudewynHybrid")
  w <- testthat::capture_warnings(suppressMessages(compareCurves(
    list("Pice_gla|med|ECO_1" = cv), boudewynKeysForSpecies("Pice_gla", "BC", NA_integer_),
    r$method, r$compare, ytFixtureTables(), 15L)))
  expect_length(w, 1L)
  expect_match(w, "failed on the whole call for 1 curve(s) (Pice_gla|med|ECO_1) although no single key failed",
               fixed = TRUE)
  expect_false(grepl("key(s) canfi_species", w, fixed = TRUE))
})

test_that("module: naming only the conversion method publishes yieldCurvesCompare with its block", {
  sim <- suppressMessages(runYT(list(volumeConversionCompare = "boudewynSplit")))
  cmp <- sim$yieldCurvesCompare
  expect_s3_class(cmp, "data.table")
  expect_identical(unique(cmp$method), "boudewynSplit")
  expect_identical(nrow(cmp), nrow(sim$yieldCurves))
})

test_that("module: yieldCurvesCompare is filled at init when yieldCurves comes from the curve cache", {
  inDir <- ytFixtureDir(); outDir <- tempfile("ytOut")
  suppressMessages(runYT(inputPath = inDir, outputPath = outDir))     # fills the curve cache
  withr::local_options(spades.useRequire = FALSE, spades.moduleCodeChecks = FALSE,
                       reproducible.inputPaths = NULL)
  testthat::local_mocked_bindings(merchVolumeTables = ytLocalTables, .package = "biomassVolumeConversion")
  sim <- suppressMessages(SpaDES.core::simInit(
    times = list(start = 1, end = 1), modules = "biomass_yieldTablesWS3",
    params = list(.globals = list(ws3PeriodLength = 10L),
                  biomass_yieldTablesWS3 = list(volumeConversionCompare = "boudewynInverse")),
    objects = list(cohortData = mock_cohortData(), species = mock_species(),
                   speciesEcoregion = mock_speciesEcoregion()),
    paths = list(modulePath = normalizePath(file.path("..", "..", "..")), inputPath = inDir,
                 outputPath = outDir, cachePath = tempfile("ytCache"))))
  sim <- suppressMessages(SpaDES.core::spades(sim, events = list(biomass_yieldTablesWS3 = "init"),
                                              debug = FALSE))   # init only, no updateCurves
  expect_true("updateCurves" %in% SpaDES.core::events(sim)$eventType)   # still scheduled, not run
  expect_gt(nrow(sim$yieldCurves), 0L)
  expect_setequal(unique(sim$yieldCurvesCompare$curveID), unique(sim$yieldCurves$curveID))
  expect_identical(unique(sim$yieldCurvesCompare$method), c("boudewynSplit", "boudewynInverse"))
})

test_that("module: a curve that goes ineligible and comes back keeps its comparison rows (Codex I5)", {
  sim <- suppressMessages(runYT(list(volumeConversionCompare = "boudewynInverse")))
  gla <- grep("^Pice_gla", unique(sim$yieldCurves$curveID), value = TRUE)
  expect_length(gla, 1L)
  se0 <- data.table::copy(sim$speciesEcoregion)
  # year 11: no Pice_gla cohorts and other Pice_gla growth parameters: its cached curve is not eligible
  sim <- suppressMessages(continueYT(sim, 11, function(s) {
    s$cohortData <- s$cohortData[speciesCode != "Pice_gla"]
    se <- data.table::copy(s$speciesEcoregion); se[speciesCode == "Pice_gla", maxB := maxB + 1]
    s$speciesEcoregion <- se
    s
  }))
  expect_false(gla %in% sim$yieldCurves$curveID)
  expect_false(gla %in% sim$yieldCurvesCompare$curveID)
  expect_true(gla %in% names(sim$ws3YieldCurves))
  # year 21: the parameters are back: the cached curve is eligible again, with its comparison rows
  sim <- suppressMessages(continueYT(sim, 21, function(s) { s$speciesEcoregion <- se0; s }))
  expect_true(gla %in% sim$yieldCurves$curveID)
  expect_identical(unique(sim$yieldCurvesCompare[curveID == gla]$method), c("boudewynSplit", "boudewynInverse"))
  expect_identical(sim$yieldCurvesCompare[curveID == gla & method == "boudewynSplit"]$volume,
                   sim$yieldCurves[curveID == gla]$volume)
})

test_that("module: an edited custom function rebuilds the cached curves in the same output folder", {
  mk <- function(k) {
    f <- eval(bquote(function(x, tables)
      data.table::data.table(vol = .(k) * x$AGB, lowConfidence = FALSE, stem = x$AGB, merchStem = x$AGB)))
    attr(f, "label") <- "mine"
    f
  }
  inDir <- ytFixtureDir(); outDir <- tempfile("ytOut")
  sim1 <- quietFn(suppressMessages(runYT(objects = list(volumeConversionMethod = mk(1)),
                                         inputPath = inDir, outputPath = outDir)))
  n <- length(unique(sim1$yieldCurves$curveID))
  msgs <- testthat::capture_messages(sim2 <- quietFn(runYT(objects = list(volumeConversionMethod = mk(2)),
                                                           inputPath = inDir, outputPath = outDir)))
  expect_true(any(grepl(sprintf("%d of them cached from different inputs", n), msgs)))
  expect_equal(sim2$yieldCurves$volume, 2 * sim1$yieldCurves$volume)
  expect_identical(unique(sim2$yieldCurves$conversion), "mine")
})

test_that("module: a table-free override runs offline, with an empty input folder and no fetch", {
  f <- function(x, tables) data.table::data.table(vol = 0.5 * x$AGB, lowConfidence = FALSE,
                                                  stem = x$AGB, merchStem = 0.6 * x$AGB)
  attr(f, "label") <- "half"
  inDir <- tempfile("ytEmptyIn"); dir.create(inDir)
  sim <- quietFn(suppressMessages(runYT(objects = list(volumeConversionMethod = f), inputPath = inDir,
                                        mockTables = FALSE)))
  expect_gt(nrow(sim$yieldCurves), 0L)
  expect_identical(unique(sim$yieldCurves$conversion), "half")
  expect_true(all(grepl("\\|conv=half#[0-9a-f]{8}\\|none$", vapply(sim$ws3YieldCurves, attr, "", "inputsKey"))))
  expect_length(list.files(inDir, recursive = TRUE), 0L)
})

# ── fix round 2 ─────────────────────────────────────────────────────────────────────────────────

test_that("module: the main block of yieldCurvesCompare uses the curve's own tables (Codex re-review)", {
  # a table-free method whose volume depends on the tables it receives: x2 when tableMerch is there
  f <- function(x, tables) {
    k <- if (is.null(tables$tableMerch)) 1 else 2
    data.table::data.table(vol = k * x$AGB, lowConfidence = FALSE, stem = k * x$AGB, merchStem = k * 0.5 * x$AGB)
  }
  attr(f, "label") <- "tableSensitive"
  sim <- quietFn(suppressMessages(runYT(list(volumeConversionCompare = "boudewynSplit"),
                                        objects = list(volumeConversionMethod = f))))
  cmp <- sim$yieldCurvesCompare
  id <- unique(cmp$method)[1]
  expect_match(id, "^tableSensitive#")
  expect_identical(unique(cmp$method), c(id, "boudewynSplit"))
  own <- merge(cmp[method == id], sim$yieldCurves[, .(curveID, age, ycVolume = volume, biomass)],
               by = c("curveID", "age"))
  expect_identical(nrow(own), nrow(sim$yieldCurves))
  expect_identical(own$volume, own$ycVolume)
  expect_true(any(own$volume > 0))
  # intermediates from the same call: stem = AGB (factor 1), merchStem = AGB / 2 where volume > 0
  pos <- own$volume > 0
  expect_equal(own$stem[pos], own$biomass[pos])
  expect_equal(own$merchStem[pos], own$biomass[pos] / 2)
})

test_that("documented: method identity is code only (captured values and registry contents are not in it)", {
  mk <- function(k) { f <- function(x, tables) data.table::data.table(vol = k * x$AGB, lowConfidence = FALSE,
                                                                      stem = x$AGB, merchStem = x$AGB)
                      attr(f, "label") <- "mine"; f }
  expect_identical(methodId(biomassVolumeConversion::merchVolumeMethod(mk(1))),
                   methodId(biomassVolumeConversion::merchVolumeMethod(mk(2))))
  # a method re-registered under the same name keeps the bare name as id
  on.exit(asNamespace("biomassVolumeConversion")$unregisterMerchVolumeMember("method", "ytTmp"))
  biomassVolumeConversion::registerMerchVolumeMethod("ytTmp", list(chain = mk(1), label = "tmp"))
  id1 <- methodId(biomassVolumeConversion::merchVolumeMethod("ytTmp"))
  biomassVolumeConversion::registerMerchVolumeMethod("ytTmp", list(chain = function(x, tables)
    data.table::data.table(vol = 3 * x$AGB, lowConfidence = FALSE, stem = x$AGB, merchStem = x$AGB),
    label = "tmp"), overwrite = TRUE)
  expect_identical(id1, "ytTmp")
  expect_identical(methodId(biomassVolumeConversion::merchVolumeMethod("ytTmp")), "ytTmp")
})

# ── fix round 3 ─────────────────────────────────────────────────────────────────────────────────

test_that("a registered comparison method named like the default placeholder is kept, no collision", {
  on.exit(asNamespace("biomassVolumeConversion")$unregisterMerchVolumeMember("method", ".ytComparePlaceholder"))
  biomassVolumeConversion::registerMerchVolumeMethod(".ytComparePlaceholder", list(
    chain = function(x, tables) data.table::data.table(vol = 0.25 * x$AGB, lowConfidence = FALSE,
                                                       stem = x$AGB, merchStem = x$AGB),
    label = "named like the placeholder"))
  expect_identical(.comparePlaceholder(".ytComparePlaceholder")$name, ".ytComparePlaceholder1")
  trj <- ytMockTrajectories(60L)
  cv <- ytCurve(trj[["Pice_gla|ECO_1"]], 105L)
  r <- resolveVolumeConversion("boudewynSplit", c(".ytComparePlaceholder", "boudewynHybrid"))
  cmp <- suppressMessages(compareCurves(list("Pice_gla|med|ECO_1" = cv),
                                        boudewynKeysForSpecies("Pice_gla", "BC", NA_integer_),
                                        r$method, r$compare, ytFixtureTables(), 15L))
  expect_identical(unique(cmp$method), c("boudewynSplit", ".ytComparePlaceholder", "boudewynHybrid"))
  own <- cmp[method == ".ytComparePlaceholder"]
  expect_equal(own$volume, ifelse(own$age >= 15 & own$age > 0, 0.25 * cv$B_gm2 / 100, 0))
  expect_false(any(grepl("^\\.ytComparePlaceholder[0-9]", cmp$method)))
})

test_that("an input warning (NA AGB) is given once per curve, comparison failures still warn", {
  trj <- ytMockTrajectories(60L)
  cv <- ytCurve(trj[["Pice_gla|ECO_1"]], 105L)
  cv$B_gm2[40] <- NA
  r <- resolveVolumeConversion("boudewynSplit", c("boudewynInverse", "boudewynHybrid"))
  w <- testthat::capture_warnings(suppressMessages(compareCurves(
    list("Pice_gla|med|ECO_1" = cv), boudewynKeysForSpecies("Pice_gla", "BC", NA_integer_),
    r$method, r$compare, ytFixtureTables(), 15L)))
  expect_length(grep("NA value(s) in `AGB`", w, fixed = TRUE), 1L)
  # a failing comparison method still warns (tableMerch without BC/9/105)
  tb <- ytLocalTables(dir = ytFixtureDir(c(`merchantabilityParams.csv` = ",BC,9,105,")))
  r2 <- resolveVolumeConversion("boudewynInverse", "boudewynSplit")
  cv2 <- ytCurve(trj[["Pice_gla|ECO_1"]], 105L, "boudewynInverse"); cv2$B_gm2[40] <- NA
  w2 <- testthat::capture_warnings(suppressMessages(compareCurves(
    list("Pice_gla|med|ECO_1" = cv2), boudewynKeysForSpecies("Pice_gla", "BC", NA_integer_),
    r2$method, r2$compare, tb, 15L)))
  expect_length(grep("NA value(s) in `AGB`", w2, fixed = TRUE), 1L)
  expect_length(grep("comparison method 'boudewynSplit'", w2, fixed = TRUE), 1L)
})

# ── fix round 4 ─────────────────────────────────────────────────────────────────────────────────

# a comparison method from a function, with a label (no registration)
ytCmpMethod <- function(f, label) {
  attr(f, "label") <- label
  biomassVolumeConversion::merchVolumeMethod(f)
}

test_that("a comparison method whose error names `AGB` NA values still gives the ytCompareFailure warning", {
  trj <- ytMockTrajectories(60L)
  cv <- ytCurve(trj[["Pice_gla|ECO_1"]], 105L)
  bad <- ytCmpMethod(function(x, tables) stop("2 NA value(s) in `AGB` set to 0 volume."), "errsLikeAGB")
  main <- biomassVolumeConversion::merchVolumeMethod("boudewynSplit")
  w <- testthat::capture_warnings(cmp <- suppressMessages(compareCurves(
    list("Pice_gla|med|ECO_1" = cv), boudewynKeysForSpecies("Pice_gla", "BC", NA_integer_),
    main, list(bad), ytFixtureTables(), 15L)))
  expect_length(grep("comparison method 'errsLikeAGB'", w, fixed = TRUE), 1L)
  expect_true(all(is.na(cmp[method == "errsLikeAGB"]$volume)))
})

test_that("a comparison method's own warning that names `AGB` NA values is passed through", {
  trj <- ytMockTrajectories(60L)
  cv <- ytCurve(trj[["Pice_gla|ECO_1"]], 105L)
  noisy <- ytCmpMethod(function(x, tables) {
    warning("my method: NA value(s) in `AGB` were seen upstream")
    data.table::data.table(vol = x$AGB, lowConfidence = FALSE, stem = x$AGB, merchStem = x$AGB)
  }, "noisy")
  main <- biomassVolumeConversion::merchVolumeMethod("boudewynSplit")
  w <- testthat::capture_warnings(suppressMessages(compareCurves(
    list("Pice_gla|med|ECO_1" = cv), boudewynKeysForSpecies("Pice_gla", "BC", NA_integer_),
    main, list(noisy), ytFixtureTables(), 15L)))
  expect_length(grep("my method: NA value(s) in `AGB` were seen upstream", w, fixed = TRUE), 1L)
})

test_that("the main method's NA-onset warning and a comparison method's own NA onset give both warnings", {
  trj <- ytMockTrajectories(60L)
  cv <- ytCurve(trj[["Pice_gla|ECO_1"]], 105L)
  naOnset <- function(x, tables, minMerchAge) ifelse(x$age == 40L, NA, x$age >= minMerchAge)
  main <- biomassVolumeConversion::merchVolumeMethod("boudewynSplit")
  main$onset <- naOnset
  other <- ytCmpMethod(function(x, tables)
    data.table::data.table(vol = x$AGB, lowConfidence = FALSE, stem = x$AGB, merchStem = x$AGB), "otherOnset")
  other$onset <- naOnset
  w <- testthat::capture_warnings(suppressMessages(compareCurves(
    list("Pice_gla|med|ECO_1" = cv), boudewynKeysForSpecies("Pice_gla", "BC", NA_integer_),
    main, list(other), ytFixtureTables(), 15L)))
  onsetW <- grep("The onset rule gave NA", w, fixed = TRUE, value = TRUE)
  expect_length(onsetW, 2L)
  expect_length(grep(paste0("'", methodId(main), "'"), onsetW, fixed = TRUE), 1L)   # the main call's
  expect_length(grep("'otherOnset'", onsetW, fixed = TRUE), 1L)                     # the comparison call's
})

# ── pin round (biomassVolumeConversion 6221dc1: paramVersion covers every file of a set) ─────────

test_that("module: one edited Table 6_tb coefficient changes the key's version and rebuilds under boudewynSplit", {
  inDir <- ytFixtureDir(); outDir <- tempfile("ytOut")
  sim1 <- suppressMessages(runYT(inputPath = inDir, outputPath = outDir))
  key1 <- attr(sim1$ws3YieldCurves[[1]], "inputsKey")
  n <- length(sim1$ws3YieldCurves)
  # one coefficient (a1) of Pice_gla BC/9 in Table 6_tb, in the same input folder
  f6 <- file.path(inDir, "appendix2_table6_tb.csv")
  lines <- readLines(f6)
  i <- grep("^BC,9,105,PICE,GLA,,", lines)
  expect_length(i, 1L)
  lines[i] <- sub("^BC,9,105,PICE,GLA,,-1.636758,", "BC,9,105,PICE,GLA,,-1.536758,", lines[i])
  writeLines(lines, f6)
  msgs <- testthat::capture_messages(sim2 <- runYT(inputPath = inDir, outputPath = outDir))
  key2 <- attr(sim2$ws3YieldCurves[[names(sim1$ws3YieldCurves)[1]]], "inputsKey")
  pv <- function(k) sub(".*\\|conv=boudewynSplit\\|", "", k)
  expect_false(identical(pv(key1), pv(key2)))
  expect_match(pv(key2), "^NFI-current@[0-9a-f]{8};tableMerch@[0-9a-f]{8}$")
  expect_identical(sub(";.*", "", pv(key1)) == sub(";.*", "", pv(key2)), FALSE)   # the NFI set's version
  expect_identical(sub(".*;", "", pv(key1)), sub(".*;", "", pv(key2)))           # tableMerch unchanged
  expect_true(any(grepl(sprintf("%d of them cached from different inputs", n), msgs)))
  gla <- grep("^Pice_gla", unique(sim2$yieldCurves$curveID), value = TRUE)
  expect_false(isTRUE(all.equal(sim1$yieldCurves[curveID %in% gla]$volume,
                                sim2$yieldCurves[curveID %in% gla]$volume)))
})
