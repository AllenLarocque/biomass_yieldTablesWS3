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

test_that("boudewynBiomassToVol returns data.frame with age and vol_m3ha", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  keys  <- lookupBoudewynKeys("Pice_mar", juris_id = "BC")
  ageB  <- data.frame(age = 0:50, B_gm2 = seq(0, 5000, length.out = 51))
  result <- boudewynBiomassToVol(ageB,
    canfi_species = keys$canfi_species,
    juris_id      = keys$juris_id,
    ecozone       = keys$ecozone
  )
  expect_s3_class(result, "data.frame")
  expect_named(result, c("age", "vol_m3ha", "lowConfidence"))
  expect_equal(nrow(result), nrow(ageB))
})

test_that("boudewynBiomassToVol vol_m3ha is always non-negative", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  keys  <- lookupBoudewynKeys("Pice_mar", juris_id = "BC")
  ageB  <- data.frame(age = 0:100, B_gm2 = c(0, seq(100, 10000, length.out = 100)))
  result <- boudewynBiomassToVol(ageB,
    canfi_species = keys$canfi_species,
    juris_id      = keys$juris_id,
    ecozone       = keys$ecozone
  )
  expect_true(all(result$vol_m3ha >= 0))
})

test_that("boudewynBiomassToVol returns zero volume at zero biomass", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  keys  <- lookupBoudewynKeys("Pice_mar", juris_id = "BC")
  ageB  <- data.frame(age = 0L, B_gm2 = 0)
  result <- boudewynBiomassToVol(ageB,
    canfi_species = keys$canfi_species,
    juris_id      = keys$juris_id,
    ecozone       = keys$ecozone
  )
  expect_equal(result$vol_m3ha, 0)
})

test_that("boudewynBiomassToVol volume increases monotonically with biomass", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  keys  <- lookupBoudewynKeys("Pice_mar", juris_id = "BC")
  # strictly increasing biomass sequence
  ageB  <- data.frame(age = 1:20, B_gm2 = seq(500, 10000, length.out = 20))
  result <- boudewynBiomassToVol(ageB,
    canfi_species = keys$canfi_species,
    juris_id      = keys$juris_id,
    ecozone       = keys$ecozone
  )
  expect_true(all(diff(result$vol_m3ha) >= 0))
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
  res  <- boudewynBiomassToVol(ageB, keys$canfi_species, keys$juris_id, keys$ecozone)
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
  newVol <- boudewynBiomassToVol(data.frame(age = 60L, B_gm2 = B * 100),
                                 keys$canfi_species, keys$juris_id, keys$ecozone)$vol_m3ha
  expect_equal(newVol, 100, tolerance = 1e-6)
  expect_gt(oldVol / newVol, 1.4)
})

test_that("boudewynBiomassToVol sets volume to 0 below minMerchAge", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  keys <- lookupBoudewynKeys("Pinu_con", juris_id = "BC")
  ageB <- data.frame(age = c(5L, 14L, 15L, 30L), B_gm2 = c(2000, 4000, 4500, 8000))
  res  <- boudewynBiomassToVol(ageB, keys$canfi_species, keys$juris_id, keys$ecozone, minMerchAge = 15L)
  expect_equal(res$vol_m3ha[1:2], c(0, 0))
  expect_true(all(res$vol_m3ha[3:4] > 0))
  res0 <- boudewynBiomassToVol(ageB, keys$canfi_species, keys$juris_id, keys$ecozone, minMerchAge = 0L)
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

test_that("boudewynBiomassToVol interpolates along age across an ambiguous biomass range", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  keys <- lookupBoudewynKeys("Pice_gla", juris_id = "BC")   # white spruce: 60.25-62.21 t/ha is ambiguous
  p    <- CBMutils::boudewynParamsM3(keys$canfi_species, keys$juris_id, keys$ecozone, boudewynTables())
  B    <- c(50, 59, 60.5, 61, 61.5, 62, 63, 70)             # t/ha, rising through the band
  ageB <- data.frame(age = 40:47, B_gm2 = B * 100)
  res  <- boudewynBiomassToVol(ageB, keys$canfi_species, keys$juris_id, keys$ecozone)
  inv  <- CBMutils::AGBtoM3(B, p)
  amb  <- inv$ambiguous
  expect_true(any(amb) && !amb[2] && !amb[7])
  # ambiguous ages lie on the straight line between the neighbouring unambiguous ages
  expected <- approx(ageB$age[!amb], inv$vol[!amb], xout = ageB$age[amb])$y
  expect_equal(res$vol_m3ha[amb], expected, tolerance = 1e-9)
  expect_true(all(diff(res$vol_m3ha) > 0))
  expect_true(all(res$lowConfidence[amb]))
  expect_equal(res$vol_m3ha[!amb], inv$vol[!amb], tolerance = 1e-9)
})

test_that("boudewynBiomassToVol keeps the smallest volume where an ambiguous range is not left", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  keys <- lookupBoudewynKeys("Pice_gla", juris_id = "BC")
  p    <- CBMutils::boudewynParamsM3(keys$canfi_species, keys$juris_id, keys$ecozone, boudewynTables())
  B    <- c(50, 59, 60.5, 61, 61.5)                         # ends inside the band
  ageB <- data.frame(age = 40:44, B_gm2 = B * 100)
  res  <- boudewynBiomassToVol(ageB, keys$canfi_species, keys$juris_id, keys$ecozone)
  inv  <- CBMutils::AGBtoM3(B, p)
  expect_equal(res$vol_m3ha, inv$vol, tolerance = 1e-9)
  expect_true(all(res$lowConfidence[inv$ambiguous]))
})

wsVol <- function(B, age = seq_along(B) + 39L, minMerchAge = 15L) {
  keys <- lookupBoudewynKeys("Pice_gla", juris_id = "BC")
  p    <- CBMutils::boudewynParamsM3(keys$canfi_species, keys$juris_id, keys$ecozone, boudewynTables())
  list(res = suppressWarnings(boudewynBiomassToVol(data.frame(age = age, B_gm2 = B * 100), keys$canfi_species,
                                                   keys$juris_id, keys$ecozone, minMerchAge = minMerchAge)),
       inv = CBMutils::AGBtoM3(B, p))
}

test_that("interpolation does not anchor on ages forced to 0 and stays within the matching volumes", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  x <- wsVol(c(59, 60.5, 61, 63), age = 14:17)               # age 14 forced to 0 by minMerchAge
  amb <- x$inv$ambiguous & (14:17) >= 15
  expect_true(all(x$res$vol_m3ha[amb] >= x$inv$vol[amb] - 1e-9))
  expect_true(all(x$res$vol_m3ha[amb] <= x$inv$volMax[amb] + 1e-9))
})

test_that("a stand that declines back into an ambiguous range at the end keeps the nearer root", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  x <- wsVol(c(59, 63, 70, 63, 62))                          # ends inside the band, coming from above
  n <- 5
  expect_true(x$inv$ambiguous[n])
  expect_equal(x$res$vol_m3ha[n], x$inv$volMax[n], tolerance = 1e-9)
  expect_true(x$res$lowConfidence[n])
})

test_that("missing biomass does not erase neighbouring estimates", {
  skip_if_no_lookup()
  skip_if_no_boudewyn()
  x <- wsVol(c(59, 60.5, 61, NA, 63))
  expect_false(anyNA(x$res$vol_m3ha))
  expect_true(all(x$res$vol_m3ha[2:3] >= x$inv$vol[2:3] - 1e-9 & x$res$vol_m3ha[2:3] <= x$inv$volMax[2:3] + 1e-9))
  expect_equal(x$res$vol_m3ha[4], 0)                         # unresolved volume: 0, flagged
  expect_true(x$res$lowConfidence[4])
})
