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
# CBMutils::AGBtoM3()). Where biomass matches several volumes (an ambiguous range of the forward
# curve), biomass alone cannot decide: the volume is interpolated along age between the
# neighbouring unambiguous ages (an age forced to 0 by minMerchAge, or with missing biomass, is not
# an anchor); with an anchor on one side only, that anchor's volume is carried; with none, the
# smallest matching volume is kept. Every estimate stays between the smallest and largest volume
# that match its biomass. Missing or unreachable biomass gives volume 0, flagged. Below minMerchAge the volume is 0: biomass says nothing about
# merchantable volume before trees reach merchantable size.
# lowConfidence: ambiguous, or outside the data range of the Boudewyn models (Table 7 vol_min,
# Table 3 volm).
boudewynBiomassToVol <- function(ageB, canfi_species, juris_id, ecozone, minMerchAge = 15L) {
  params <- boudewynCoefficients(canfi_species, juris_id, ecozone)
  inv <- CBMutils::AGBtoM3(ageB$B_gm2 / 100, params)   # g/m2 -> t/ha
  young <- ageB$age < minMerchAge
  vol <- inv$vol
  vol[young] <- 0
  amb <- (inv$ambiguous & !young) %in% TRUE
  anchor <- !young & !amb & is.finite(vol)            # unambiguous volumes that may anchor
  if (any(amb)) {
    ord <- order(ageB$age)
    a <- ageB$age[ord]; v <- vol[ord]; m <- amb[ord]; an <- anchor[ord]
    lo0 <- inv$vol[ord]; hi0 <- inv$volMax[ord]
    runs <- rle(m); ends <- cumsum(runs$lengths); starts <- ends - runs$lengths + 1L
    for (r in which(runs$values)) {
      idx <- starts[r]:ends[r]
      L <- starts[r] - 1L; R <- ends[r] + 1L
      hasL <- L >= 1L && an[L]; hasR <- R <= length(a) && an[R]
      est <- if (hasL && hasR) v[L] + (v[R] - v[L]) * (a[idx] - a[L]) / (a[R] - a[L])
             else if (hasL) rep(v[L], length(idx)) else if (hasR) rep(v[R], length(idx))
             else lo0[idx]
      # keep each estimate between the smallest and largest volume matching its biomass
      v[idx] <- pmin(pmax(est, lo0[idx]), hi0[idx])
    }
    vol[ord] <- v
  }
  unresolved <- is.na(vol)
  if (any(unresolved)) {
    warning("boudewynBiomassToVol: ", sum(unresolved), " age(s) with missing or unreachable biomass; ",
            "volume set to 0 and flagged low confidence")
    vol[unresolved] <- 0
  }
  data.frame(age = ageB$age, vol_m3ha = pmax(0, vol),
             lowConfidence = (inv$lowConfidence & !young & vol > 0) %in% TRUE | unresolved)
}
