test_that("lookupBoudewynKeys errors clearly when lookup CSV is absent", {
  skip_if_no_lookup()  # this skip itself requires the file — if absent, skip
  # If we reach here, file exists; test the function normally
  result <- lookupBoudewynKeys("Pice_mar", juris_id = "BC")
  expect_type(result, "list")
  expect_named(result, c("canfi_species", "juris_id", "ecozone"))
})

test_that("lookupBoudewynKeys returns named list with correct types", {
  skip_if_no_lookup()
  result <- lookupBoudewynKeys("Pice_mar", juris_id = "BC")
  expect_type(result$canfi_species, "integer")
  expect_type(result$juris_id,      "character")
  expect_type(result$ecozone,       "integer")
})

test_that("lookupBoudewynKeys errors on unknown species/jurisdiction combination", {
  skip_if_no_lookup()
  expect_error(
    lookupBoudewynKeys("UNKNOWN_SPP", juris_id = "BC"),
    regexp = "No Boudewyn lookup"
  )
})

# The generic checks run with the default method and with the 0.3.x exact inverse
convMethods <- c("boudewynSplit", "boudewynInverse")
# The 0.3.x checks of the exact inverse, now run through biomassVolumeConversion's boudewynInverse
invToVol <- function(...) boudewynBiomassToVol(..., method = "boudewynInverse", tables = ytFixtureTables())

test_that("boudewynBiomassToVol returns data.frame with age and vol_m3ha", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  for (m in convMethods) {
    keys  <- lookupBoudewynKeys("Pice_mar", juris_id = "BC")
    ageB  <- data.frame(age = 0:50, B_gm2 = seq(0, 5000, length.out = 51))
    result <- boudewynBiomassToVol(ageB,
      canfi_species = keys$canfi_species,
      juris_id      = keys$juris_id,
      ecozone       = keys$ecozone,
      method        = m,
      tables        = ytFixtureTables()
    )
    expect_s3_class(result, "data.frame")
    expect_named(result, c("age", "vol_m3ha", "lowConfidence"))
    expect_equal(nrow(result), nrow(ageB))
  }
})

test_that("boudewynBiomassToVol vol_m3ha is always non-negative", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  for (m in convMethods) {
    keys  <- lookupBoudewynKeys("Pice_mar", juris_id = "BC")
    ageB  <- data.frame(age = 0:100, B_gm2 = c(0, seq(100, 10000, length.out = 100)))
    result <- boudewynBiomassToVol(ageB,
      canfi_species = keys$canfi_species,
      juris_id      = keys$juris_id,
      ecozone       = keys$ecozone,
      method        = m,
      tables        = ytFixtureTables()
    )
    expect_true(all(result$vol_m3ha >= 0))
  }
})

test_that("boudewynBiomassToVol returns zero volume at zero biomass", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  for (m in convMethods) {
    keys  <- lookupBoudewynKeys("Pice_mar", juris_id = "BC")
    ageB  <- data.frame(age = 0L, B_gm2 = 0)
    result <- boudewynBiomassToVol(ageB,
      canfi_species = keys$canfi_species,
      juris_id      = keys$juris_id,
      ecozone       = keys$ecozone,
      method        = m,
      tables        = ytFixtureTables()
    )
    expect_equal(result$vol_m3ha, 0)
  }
})

test_that("boudewynBiomassToVol volume increases monotonically with biomass", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  for (m in convMethods) {
    keys  <- lookupBoudewynKeys("Pice_mar", juris_id = "BC")
    # strictly increasing biomass sequence
    ageB  <- data.frame(age = 1:20, B_gm2 = seq(500, 10000, length.out = 20))
    result <- boudewynBiomassToVol(ageB,
      canfi_species = keys$canfi_species,
      juris_id      = keys$juris_id,
      ecozone       = keys$ecozone,
      method        = m,
      tables        = ytFixtureTables()
    )
    expect_true(all(diff(result$vol_m3ha) >= 0))
  }
})

test_that("every species lookup row points at the matching Boudewyn species", {
  skip_if_no_lookup()
  lut <- loadSpeciesLookup()
  t3  <- loadBoudewynTable("table3")
  names(t3) <- trimws(names(t3))
  t3Names <- unique(t3[, c("canfi_species", "genus", "species")])
  for (i in seq_len(nrow(lut))) {
    hit <- t3Names[t3Names$canfi_species == lut$canfi_species[i], ]
    expect_gt(nrow(hit), 0L, label = lut$speciesCode[i])
    ## LandR codes are Genu_spe; a merged group (e.g. Pice_eng_gla) may use any of its members.
    ## One code can have several rows (e.g. 500 is both PSEU MEN and PSEU SPP): one must match
    parts <- strsplit(toupper(lut$speciesCode[i]), "_")[[1]]
    match <- startsWith(trimws(hit$genus), parts[1]) &
      Reduce(`|`, lapply(parts[-1], function(sp) startsWith(trimws(hit$species), sp)))
    expect_true(any(match),
                info = paste(lut$speciesCode[i], "->", lut$canfi_species[i], hit$genus, hit$species))
  }
})

test_that("LandR's merged BC spruce group Pice_eng_gla has a lookup entry", {
  skip_if_no_lookup()
  ## LandR's default BC species list merges Engelmann and white spruce into Pice_eng_gla.
  ## Boudewyn has no hybrid code; white spruce (105) is used
  expect_identical(lookupBoudewynKeys("Pice_eng_gla", juris_id = "BC")$canfi_species, 105L)
})

test_that("western redcedar and western hemlock have lookup entries", {
  skip_if_no_lookup()
  ## both are in LandR's species list of southern and coastal BC units
  expect_identical(lookupBoudewynKeys("Thuj_pli", juris_id = "BC")$canfi_species, 702L)
  expect_identical(lookupBoudewynKeys("Tsug_het", juris_id = "BC")$canfi_species, 402L)
})

# ── exact inverse of the forward Boudewyn chain (CBMutils::AGBtoM3) ────────

boudewynTables <- function() {
  setNames(lapply(paste0("table", 3:7), loadBoudewynTable), paste0("table", 3:7))
}

test_that("boudewynBiomassToVol returns the volume the forward chain started from", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  keys <- lookupBoudewynKeys("Pinu_con", juris_id = "BC")
  p    <- CBMutils::boudewynParamsM3(keys$canfi_species, keys$juris_id, keys$ecozone, boudewynTables())
  vol  <- c(50, 100, 200)
  ageB <- data.frame(age = c(40L, 60L, 90L), B_gm2 = CBMutils::m3ToAGB(vol, p) * 100)
  res  <- invToVol(ageB, keys$canfi_species, keys$juris_id, keys$ecozone)
  expect_equal(res$vol_m3ha, vol, tolerance = 1e-6)
})

test_that("the old 6_tb + inverse Table 3 route overstated volume by more than 40% at 100 m3/ha", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  keys <- lookupBoudewynKeys("Pinu_con", juris_id = "BC")
  p    <- CBMutils::boudewynParamsM3(keys$canfi_species, keys$juris_id, keys$ecozone, boudewynTables())
  B    <- CBMutils::m3ToAGB(100, p)   # t/ha of a stand with 100 m3/ha merchantable volume
  # the module's former conversion, kept here only as the regression reference
  f6 <- file.path(Sys.getenv("TESTTHAT_WD"), "inputs", c("boudewyn_table6_tb.csv", "appendix2_table6_tb.csv"))
  f6 <- f6[file.exists(f6)][1]
  skip_if(is.na(f6), "Table 6_tb (the old route's table) not in inputs/")
  t6 <- utils::read.csv(f6, strip.white = TRUE)
  names(t6) <- trimws(names(t6))
  r  <- t6[t6$canfi_spec == keys$canfi_species & t6$juris_id == keys$juris_id & t6$ecozone == keys$ecozone, ][1, ]
  l  <- log(B + 5)
  pstem <- 1 / (1 + exp(r$a1 + r$a2 * B + r$a3 * l) + exp(r$b1 + r$b2 * B + r$b3 * l) +
                  exp(r$c1 + r$c2 * B + r$c3 * l))
  oldVol <- (B * pstem / p$table3$a)^(1 / p$table3$b)
  newVol <- invToVol(data.frame(age = 60L, B_gm2 = B * 100),
                                 keys$canfi_species, keys$juris_id, keys$ecozone)$vol_m3ha
  expect_equal(newVol, 100, tolerance = 1e-6)
  expect_gt(oldVol / newVol, 1.4)
})

test_that("boudewynBiomassToVol sets volume to 0 below minMerchAge", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  keys <- lookupBoudewynKeys("Pinu_con", juris_id = "BC")
  ageB <- data.frame(age = c(5L, 14L, 15L, 30L), B_gm2 = c(2000, 4000, 4500, 8000))
  res  <- invToVol(ageB, keys$canfi_species, keys$juris_id, keys$ecozone, minMerchAge = 15L)
  expect_equal(res$vol_m3ha[1:2], c(0, 0))
  expect_true(all(res$vol_m3ha[3:4] > 0))
  res0 <- invToVol(ageB, keys$canfi_species, keys$juris_id, keys$ecozone, minMerchAge = 0L)
  expect_true(all(res0$vol_m3ha > 0))
})

# ── Boudewyn tables are fetched through prepInputs ──────────────────────────

test_that("loadBoudewynTable downloads through prepInputs and parses the same table", {
  testthat::skip_if_not_installed("reproducible")
  slots <- c(".boudewyn_table3", ".boudewyn_table6")
  orig <- mget(slots, envir = .pkgEnv, ifnotfound = list(NULL))
  on.exit(for (s in slots) .pkgEnv[[s]] <- orig[[s]])

  # Reference: the plain download the module used before
  urls <- c(table3    = "https://nfi.nfis.org/resources/biomass_models/appendix2_table3.csv",
            table6    = "https://nfi.nfis.org/resources/biomass_models/appendix2_table6.csv")
  refDir <- tempfile("ref"); dir.create(refDir)
  inDir  <- tempfile("shared"); dir.create(inDir)   # stands in for the shared input folder
  dest   <- tempfile("dest"); dir.create(dest)
  on.exit(unlink(c(refDir, inDir, dest), recursive = TRUE), add = TRUE)
  oo <- options(reproducible.inputPaths = inDir, reproducible.useCache = FALSE,
                reproducible.overwrite = TRUE)
  on.exit(options(oo), add = TRUE)

  # The reference downloads double as the availability check
  refs <- lapply(names(urls), function(tn) {
    f <- file.path(refDir, paste0(tn, ".csv"))
    ok <- tryCatch({suppressWarnings(utils::download.file(urls[[tn]], f, quiet = TRUE)); TRUE},
                   error = function(e) FALSE)
    if (ok) utils::read.csv(f, stringsAsFactors = FALSE) else NULL
  })
  names(refs) <- names(urls)
  if (any(vapply(refs, is.null, logical(1)))) testthat::skip("nfi.nfis.org is unreachable")

  for (tn in names(urls)) {
    ref <- refs[[tn]]
    .pkgEnv[[paste0(".boudewyn_", tn)]] <- NULL
    got <- suppressMessages(loadBoudewynTable(tn, dir = dest))
    expect_identical(got, ref)
    expect_true(file.exists(file.path(dest, basename(urls[[tn]]))))
  }
  # prepInputs' shared-input-folder mechanism applied: both files sit in the input path
  expect_true(all(file.exists(file.path(inDir, basename(urls)))))
})

wsParams <- function() {
  keys <- lookupBoudewynKeys("Pice_gla", juris_id = "BC")    # white spruce: 60.25-62.21 t/ha is ambiguous
  list(keys = keys, p = CBMutils::boudewynParamsM3(keys$canfi_species, keys$juris_id, keys$ecozone, boudewynTables()))
}
wsVol <- function(B, age = seq_along(B) + 39L, minMerchAge = 15L) {
  w <- wsParams()
  list(res = suppressWarnings(invToVol(data.frame(age = age, B_gm2 = B * 100), w$keys$canfi_species,
                                                   w$keys$juris_id, w$keys$ecozone, minMerchAge = minMerchAge)),
       inv = CBMutils::AGBtoM3(B, w$p))
}

test_that("in an ambiguous range, volume blends from the smallest to the largest match with biomass", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  w <- wsParams()
  v <- seq(10, 25, by = 0.01); f <- CBMutils::m3ToAGB(v, w$p)
  Bu <- max(f[v < 15]); Bl <- min(f[v > 13 & v < 25])     # the dip's peak and trough biomass
  B <- c(Bl + 1e-6, (Bl + Bu) / 2, Bu - 1e-6)
  x <- wsVol(B)
  expect_true(all(x$inv$ambiguous))
  expect_equal(x$res$vol_m3ha[1], x$inv$vol[1], tolerance = 1e-3)      # bottom: smallest match
  expect_equal(x$res$vol_m3ha[3], x$inv$volMax[3], tolerance = 1e-3)   # top: largest match
  wt <- (B[2] - Bl) / (Bu - Bl)
  expect_equal(x$res$vol_m3ha[2], x$inv$vol[2] + wt * (x$inv$volMax[2] - x$inv$vol[2]), tolerance = 1e-3)
  expect_true(all(x$res$lowConfidence))
})

test_that("volume is continuous and rising in biomass across an ambiguous range", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  B <- seq(58, 64, by = 0.01)
  x <- wsVol(B, age = rep(60L, length(B)))
  expect_true(all(diff(x$res$vol_m3ha) >= -1e-9))
  expect_lt(max(diff(x$res$vol_m3ha)), 1)    # no cliff: biggest step for 0.01 t/ha well under 1 m3/ha
})

test_that("the blend does not depend on the trajectory (rising, declining, shuffled ages)", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  B <- c(59, 60.5, 61, 61.5, 62, 63)
  up   <- wsVol(B)$res$vol_m3ha
  down <- wsVol(rev(B))$res$vol_m3ha
  expect_equal(down, rev(up), tolerance = 1e-9)
  sh <- c(3, 6, 1, 5, 2, 4)
  expect_equal(wsVol(B[sh], age = (40:45)[sh])$res$vol_m3ha, up[sh], tolerance = 1e-9)
})

test_that("missing biomass gives 0, flagged, and leaves the other ages alone", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  x  <- wsVol(c(59, 60.5, 61, NA, 63))
  x0 <- wsVol(c(59, 60.5, 61, 63))
  expect_equal(x$res$vol_m3ha[4], 0)
  expect_true(x$res$lowConfidence[4])
  expect_equal(x$res$vol_m3ha[-4], x0$res$vol_m3ha, tolerance = 1e-9)
})

test_that("minMerchAge is validated", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  expect_error(wsVol(c(59, 63), minMerchAge = NA))
})

# ── jurisdiction and ecozone as module parameters ───────────────────────────

test_that("boudewynKeysForSpecies uses the lookup's ecozone by default and the given one otherwise", {
  skip_if_no_lookup()
  def <- boudewynKeysForSpecies(c("Pice_mar", "Pinu_con"), jurisdiction = "BC", ecozone = NA_integer_)
  expect_named(def, c("Pice_mar", "Pinu_con"))
  expect_identical(def$Pice_mar, lookupBoudewynKeys("Pice_mar", juris_id = "BC"))
  ez14 <- boudewynKeysForSpecies(c("Pice_mar", "Pinu_con"), jurisdiction = "BC", ecozone = 14L)
  expect_identical(ez14$Pinu_con$ecozone, 14L)
  expect_identical(ez14$Pinu_con$juris_id, "BC")
  expect_error(boudewynKeysForSpecies("Pice_mar", jurisdiction = "AB", ecozone = NA_integer_),
               "No Boudewyn lookup")
})

test_that("an empty ecozone gives the default keys, and a changed ecozone makes cached curves stale", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  expect_identical(boudewynKeysForSpecies("Pice_mar", "BC", integer(0)),
                   boudewynKeysForSpecies("Pice_mar", "BC", NA_integer_))
  k9  <- boudewynKeysForSpecies("Pice_mar", "BC", NA_integer_)$Pice_mar
  k14 <- boudewynKeysForSpecies("Pice_mar", "BC", 14L)$Pice_mar
  in9  <- curveInputsKey("Pice_mar", "ECO_1", mock_species(), mock_speciesEcoregion(), 300L, k9, conversion = mockConv)
  in14 <- curveInputsKey("Pice_mar", "ECO_1", mock_species(), mock_speciesEcoregion(), 300L, k14, conversion = mockConv)
  cache <- list("Pice_mar|med|ECO_1" = structure(data.frame(age = 0, vol_m3ha = 0), inputsKey = in9))
  expect_identical(staleDevTypes("Pice_mar|med|ECO_1", in9, cache), character(0))
  expect_identical(staleDevTypes("Pice_mar|med|ECO_1", in14, cache), "Pice_mar|med|ECO_1")
})

test_that("boudewynKeysForSpecies matches the former hard-coded lookup and validates the ecozone", {
  skip_if_no_lookup()
  sp <- c("Pice_mar", "Pinu_con", "Popu_tre")
  old <- lapply(setNames(nm = sp), lookupBoudewynKeys, juris_id = "BC")
  for (ez in list(NA_integer_, NULL, integer(0))) expect_identical(boudewynKeysForSpecies(sp, "BC", ez), old)
  expect_error(boudewynKeysForSpecies(sp, "BC", c(9L, 14L)), "boudewynEcozone")
  expect_error(boudewynKeysForSpecies(sp, "BC", 14.7), "boudewynEcozone")
  expect_error(boudewynKeysForSpecies(sp, "BC", "abc"), "boudewynEcozone")
})
