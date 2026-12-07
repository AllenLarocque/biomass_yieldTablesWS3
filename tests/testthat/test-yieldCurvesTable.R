fixtureCurves <- function() {
  list(
    "Pice_mar|med|ECO_1" = data.frame(age = 0:4, vol_m3ha = c(0, 0, 10, 30.5, 60),
                                      lowConfidence = c(FALSE, FALSE, TRUE, FALSE, FALSE),
                                      B_gm2 = c(0, 500, 3000, 8000, 12000)),
    "Abie_bal|low|ECO_2" = data.frame(age = 0:2, vol_m3ha = c(0, 5, 20),
                                      lowConfidence = c(FALSE, TRUE, FALSE),
                                      B_gm2 = c(0, 800, NA))
  )
}

test_that("ws3CurvesToYieldCurves gives a valid yieldCurves table", {
  x <- ws3CurvesToYieldCurves(fixtureCurves(), "BC")
  expect_no_error(integrationSchemas::validateYieldCurves(x))
  expect_equal(nrow(x), 8L)
  expect_true(is.integer(x$age))
  expect_equal(unique(x$utilisation), "CanFI/BC")
  expect_equal(unique(x$native), "biomass")
  expect_equal(unique(x$volumeBasis), "unknown")
  expect_equal(unique(x$source), "biomass_yieldTablesWS3 0.3.0")
  expect_true(all(is.na(x$volumeTotal)))
  expect_true("lowConfidence" %in% names(x))
})

test_that("splitting the table by curveID gives back names and vol_m3ha", {
  cv <- fixtureCurves()
  x <- ws3CurvesToYieldCurves(cv, "AB")
  ids <- unique(x$curveID)
  expect_identical(ids, names(cv))
  for (k in ids) {
    expect_identical(x$volume[x$curveID == k], cv[[k]]$vol_m3ha)
    expect_identical(x$age[x$curveID == k], as.integer(cv[[k]]$age))
  }
})

test_that("biomass is B_gm2 / 100 (Mg/ha), NA kept", {
  cv <- fixtureCurves()
  x <- ws3CurvesToYieldCurves(cv, "BC")
  expect_equal(x$biomass, c(cv[[1]]$B_gm2, cv[[2]]$B_gm2) / 100)
})

test_that("an empty list gives newYieldCurves()", {
  expect_identical(ws3CurvesToYieldCurves(list(), "BC"), integrationSchemas::newYieldCurves())
})

test_that("utilisation uses each curve's own jurisdiction from its inputsKey", {
  cv <- fixtureCurves()
  attr(cv[[1]], "inputsKey") <- "v2|longevity=0x1p+7|canfi=1|juris=BC|ecozone=9|minMerchAge=0xfp+0"
  x <- ws3CurvesToYieldCurves(cv, "AB")
  expect_equal(unique(x$utilisation[x$curveID == names(cv)[1]]), "CanFI/BC")
  expect_equal(unique(x$utilisation[x$curveID == names(cv)[2]]), "CanFI/AB")  # no inputsKey: fallback
})
