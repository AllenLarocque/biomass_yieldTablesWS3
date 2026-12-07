# boudewynBiomassToVol(): convert biomass (g/m2) trajectory to m3/ha yield curve (exact inverse of
#   the Boudewyn et al. 2007 volume-to-biomass chain, CBMutils::AGBtoM3())
# loadSpeciesLookup(), lookupBoudewynKeys(): species -> Boudewyn parameter keys

.pkgEnv <- new.env(parent = emptyenv())

loadSpeciesLookup <- function(csvPath = NULL) {
  if (!is.null(.pkgEnv$speciesLookup)) return(.pkgEnv$speciesLookup)

  if (is.null(csvPath)) {
    # Try paths in order from most to least specific
    candidates <- c(
      file.path(Sys.getenv("TESTTHAT_WD"), "modules/biomass_yieldTablesWS3/data/species_boudewyn_lookup.csv"),
      "modules/biomass_yieldTablesWS3/data/species_boudewyn_lookup.csv"
    )
    csvPath <- candidates[file.exists(candidates)][1]
  }

  if (is.na(csvPath) || !file.exists(csvPath)) {
    stop("loadSpeciesLookup: cannot find species_boudewyn_lookup.csv. ",
         "Set csvPath explicitly or run from the project root directory.")
  }

  lut <- utils::read.csv(csvPath, stringsAsFactors = FALSE)
  .pkgEnv$speciesLookup <- lut
  lut
}

lookupBoudewynKeys <- function(speciesCode, juris_id, ecozone = NULL) {
  stopifnot(length(speciesCode) == 1L, !is.na(speciesCode),
            length(juris_id) == 1L, !is.na(juris_id))
  lut <- loadSpeciesLookup()
  row <- lut[lut$speciesCode == speciesCode & lut$juris_id == juris_id, ]
  if (nrow(row) == 0) {
    stop("No Boudewyn lookup entry for species '", speciesCode,
         "' in jurisdiction '", juris_id, "'")
  }
  if (is.null(ecozone)) ecozone <- row$ecozone_default[1]
  list(
    canfi_species = row$canfi_species[1],
    juris_id      = juris_id,
    ecozone       = as.integer(ecozone)
  )
}

# boudewynKeysForSpecies(): lookupBoudewynKeys() for each species, with the module's jurisdiction
# and ecozone parameters (ecozone NA: the lookup's ecozone_default). Named by species.
boudewynKeysForSpecies <- function(speciesCodes, jurisdiction, ecozone) {
  if (length(ecozone) > 1 || (length(ecozone) == 1 && !is.na(ecozone) &&
      !(is.numeric(ecozone) && ecozone == round(ecozone)))) {
    stop("boudewynEcozone must be a single whole number or NA")
  }
  ez <- if (length(ecozone) == 0 || is.na(ecozone)) NULL else as.integer(ecozone)
  lapply(setNames(nm = unique(as.character(speciesCodes))),
         lookupBoudewynKeys, juris_id = jurisdiction, ecozone = ez)
}

# ── Boudewyn Table Loading ──────────────────────────────────────────────────

loadBoudewynTable <- function(table_name, dir = NULL) {
  # table_name: "table3" to "table7" (the volume-keyed Boudewyn tables)
  # dir: folder to look in first and to download into (the module passes inputPath(sim));
  #   NULL keeps the old search relative to the working directory and TESTTHAT_WD
  cached_key <- paste0(".boudewyn_", table_name)
  if (!is.null(.pkgEnv[[cached_key]])) return(.pkgEnv[[cached_key]])

  urls <- setNames(
    as.list(paste0("https://nfi.nfis.org/resources/biomass_models/appendix2_table", 3:7, ".csv")),
    paste0("table", 3:7))
  url <- urls[[table_name]]
  if (is.null(url)) stop("Unknown Boudewyn table: '", table_name, "'")

  fname <- paste0("boudewyn_", table_name, ".csv")

  # Search for pre-downloaded CSV in candidate locations (project root → TESTTHAT_WD root)
  # An explicit dir is the only place looked in, so the working directory cannot mix in another
  # project's tables
  dlDir <- if (is.null(dir)) "inputs" else dir
  # either name: boudewyn_<table>.csv (pre-downloaded) or the source's appendix2_<table>.csv (as
  # prepInputs saves it)
  fnames <- c(fname, basename(url))
  candidates <- if (!is.null(dir)) file.path(dir, fnames) else c(
    file.path("inputs", fnames),
    file.path(Sys.getenv("TESTTHAT_WD"), "inputs", fnames)
  )
  localPath <- candidates[file.exists(candidates)][1]

  if (is.na(localPath) || !file.exists(localPath)) {
    # Fall back: fetch through prepInputs, so reproducible's input-path mechanism applies
    # (a shared input folder is reused, a download is checksummed). prepInputs keeps the
    # file's name at the source, so a fresh fetch is saved as appendix2_<table>.csv, while
    # pre-downloaded boudewyn_<table>.csv files are still found first by the search above.
    dir.create(dlDir, showWarnings = FALSE, recursive = TRUE)
    localPath <- file.path(dlDir, basename(url))
    tryCatch(
      reproducible::prepInputs(url = url, destinationPath = dlDir,
                               targetFile = basename(url), fun = NA),
      error = function(e) stop("Failed to fetch Boudewyn ", table_name, " from NFIS: ",
                               conditionMessage(e), "\nURL: ", url)
    )
  }

  tbl <- utils::read.csv(localPath, stringsAsFactors = FALSE)
  .pkgEnv[[cached_key]] <- tbl
  tbl
}

# ── Biomass → Volume Conversion ─────────────────────────────────────────────

# boudewynCoefficients(): the Table 3 to 7 rows boudewynBiomassToVol() uses for one CanFI species,
# jurisdiction and ecozone (CBMutils::boudewynParamsM3()). Also part of each cached curve's
# inputsKey, so corrected coefficients rebuild the curves that used them.
boudewynCoefficients <- function(canfi_species, juris_id, ecozone) {
  tables <- setNames(lapply(paste0("table", 3:7), loadBoudewynTable), paste0("table", 3:7))
  CBMutils::boudewynParamsM3(canfi_species, juris_id, ecozone, bTables = tables)
}

# boudewynBiomassToVol(): merchantable volume curve from a single-species biomass trajectory.
# Input:  ageB, data.frame(age, B_gm2), B_gm2 total above ground biomass (g/m2)
# Output: data.frame(age, vol_m3ha, lowConfidence)
# The volume is the exact numerical inverse of the forward Boudewyn chain (eq. 1-7, Tables 3-7;
# CBMutils::AGBtoM3()). Where the forward curve dips, one biomass matches several volumes (an
# ambiguous range, between the dip's trough biomass Bl and peak biomass Bu). Biomass cannot pick
# one, so the volume blends from the smallest match (at Bl) to the largest (at Bu) with the
# position of the biomass in the range: vol + (volMax - vol) * (B - Bl) / (Bu - Bl). This is
# continuous and rising in biomass and does not depend on the trajectory. Below minMerchAge the
# volume is 0: biomass says nothing about merchantable volume before trees reach merchantable size.
# Missing or unreachable biomass gives volume 0, with a warning.
# lowConfidence: ambiguous, outside the Boudewyn models' data range (Table 7 vol_min, Table 3
# volm), or missing biomass.
boudewynBiomassToVol <- function(ageB, canfi_species, juris_id, ecozone, minMerchAge = 15L) {
  if (length(minMerchAge) != 1 || is.na(minMerchAge)) stop("minMerchAge must be a single non-missing number")
  minMerchAge <- as.integer(minMerchAge)
  params <- boudewynCoefficients(canfi_species, juris_id, ecozone)
  B <- ageB$B_gm2 / 100                                 # g/m2 -> t/ha
  inv <- CBMutils::AGBtoM3(B, params)
  vol <- inv$vol
  amb <- which(inv$ambiguous %in% TRUE)
  if (length(amb) > 0) {
    # trough and peak biomass of the dip between each point's smallest and largest match
    edges <- vapply(amb, function(i) {
      v <- seq(inv$vol[i], inv$volMax[i], length.out = 401)
      f <- CBMutils::m3ToAGB(v, params)
      lo <- optimize(function(x) CBMutils::m3ToAGB(x, params), range(v[max(1, which.min(f) - 1):min(401, which.min(f) + 1)]))$objective
      hi <- optimize(function(x) CBMutils::m3ToAGB(x, params), range(v[max(1, which.max(f) - 1):min(401, which.max(f) + 1)]), maximum = TRUE)$objective
      c(min(lo, f), max(hi, f))
    }, numeric(2))
    w <- (B[amb] - edges[1, ]) / (edges[2, ] - edges[1, ])
    vol[amb] <- inv$vol[amb] + pmin(pmax(w, 0), 1) * (inv$volMax[amb] - inv$vol[amb])
  }
  young <- ageB$age < minMerchAge
  vol[young] <- 0
  unresolved <- is.na(vol)
  if (any(unresolved)) {
    warning("boudewynBiomassToVol: ", sum(unresolved), " age(s) with missing or unreachable biomass; ",
            "volume set to 0 and flagged low confidence")
    vol[unresolved] <- 0
  }
  data.frame(age = ageB$age, vol_m3ha = pmax(0, vol),
             lowConfidence = (inv$lowConfidence & !young & vol > 0) %in% TRUE | unresolved)
}
