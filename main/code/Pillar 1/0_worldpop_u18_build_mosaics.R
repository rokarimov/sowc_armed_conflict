# Project: SOWC 2026
# Goal: Build global 30 arc-second mosaics of the WorldPop under-18 population
#       (total, male, female), 2015-2025
# Author: Rouslan Karimov
# AI assistance: Claude Code
# Organization: UNICEF
# Created: 8 December 2026


# Inputs, downloaded beforehand:
# - WorldPop Global2 R2025A v1, "Individual countries (under the age of 18)", 100 m
#   (https://hub.worldpop.org/geodata/listing?id=143). One zip per country-year in
#   data/Worldpop/under18/<year>/, each holding total (T), male (M) and female (F)
#   rasters on a 3 arc-second grid. T equals M + F to within 1e-5 per cell, so T is
#   built here as M + F, except where a sex layer is empty (Zimbabwe 2019: the M layer
#   has no data). A sex layer counts as empty if its total is 0 or below half the other
#   sex's total. For such a country T comes from the zip's own T layer, the empty sex is
#   left out of that sex's mosaic and is NA in the country totals.
# - Russia, Fiji and Greenland have the under-18 product for 2024 only. For their other
#   years we use the age-sex structures of the same release (bands 0, 1-4, 5-9, 10-14 and
#   15-19; https://hub.worldpop.org/rest/data/age_structures/G2_CN_Age_R25A_100m) in
#   data/Worldpop/under18/bands/<year>/:
#     under-18 = (bands 0 to 10-14 + k * band 15-19) * c
#   k is the WPP share of ages 15-17 in ages 15-19 (by country, sex and year) and c
#   scales the result so that 2024 matches WorldPop's own 2024 under-18 total.
#
# Output grid: -180 to 180, -90 to 90, 1/120 degree (43200 x 21600 cells), EPSG:4326.
# Each 30" cell is the sum of the 10 x 10 WorldPop cells inside it. Cells on a border
# can hold people from two countries; their values are added. A cell is NA only if 
# no country has data there.
#
# Stage 1 builds T, M and F mosaics from the under-18 files (the slow part, kept per
# year so a re-run skips finished years). Stage 2 adds Russia, Fiji and Greenland
# and writes the final T, M and F files.

library(here)
library(terra)
library(tidyverse)
library(wpp2024)
library(countrycode)
library(parallel)

terraOptions(progress = 0)


# Parameters ====
years      <- 2015:2025
fill_iso   <- c("RUS", "FJI", "GRL")   # under-18 product exists for 2024 only
fill_years <- setdiff(years, 2024)
bands      <- c("00", "01", "05", "10", "15")

in_dir   <- here("data", "Worldpop", "under18")
band_dir <- file.path(in_dir, "bands")
out_dir  <- file.path(in_dir, "mosaic_30s")
tmp_dir  <- file.path(tempdir(), "wp_u18")   # extracted rasters, on local disk
stage1_dir <- file.path(out_dir, "stage1_no_RUS_FJI_GRL")   # deleted once all checks pass
if (!dir.exists(stage1_dir)) dir.create(stage1_dir, recursive = TRUE)
if (!dir.exists(tmp_dir)) dir.create(tmp_dir, recursive = TRUE)

n_workers <- 4
blk_deg   <- 2   # work in 2-degree blocks of the 30" grid
blk_cells <- blk_deg * 120   # 240 x 240 cells at 30"


# Block sums ====
# The country rasters are mostly empty: wide ones (USA, New Zealand, Kiribati, Russia,
# Fiji) cross the antimeridian and span all 360 degrees of longitude. Aggregating them
# whole takes hours. Instead we read the compressed size of each 512 x 512 TIFF tile
# from the file header. All-NA tiles compress to the same few sizes; each such size is
# confirmed by reading one tile of that size. Only 2-degree blocks that touch a tile
# with data are aggregated. This reproduces the totals of a full aggregation exactly
# (checked on China and Kiribati, and on a sample of countries below).

ReadUInt <- function(x, size, endian) {
  if (size == 2) {
    return(readBin(x, "integer", n = length(x) / 2, size = 2, signed = FALSE, endian = endian))
  }
  v <- as.numeric(readBin(x, "integer", n = length(x) / 4, size = 4, endian = endian))
  v[v < 0] <- v[v < 0] + 2^32
  if (size == 4) return(v)
  m <- matrix(v, nrow = 2)
  if (endian == "little") m[1, ] + m[2, ] * 2^32 else m[2, ] + m[1, ] * 2^32
}

# Returns a named list of blk_cells x blk_cells matrices (30" sums), one per block with
# data, named "<block row>_<block col>" counting from the north-west corner.
BlockSums <- function(path) {
  r <- rast(path)
  # WorldPop stores the cell size as 0.00083333333; reset it to exactly 1/1200 degree
  stopifnot(abs(xmin(r) * 1200 - round(xmin(r) * 1200)) < 0.01,
            abs(ymax(r) * 1200 - round(ymax(r) * 1200)) < 0.01)
  x0 <- round(xmin(r) * 1200) / 1200
  y1 <- round(ymax(r) * 1200) / 1200
  ext(r) <- c(x0, x0 + ncol(r) / 1200, y1 - nrow(r) / 1200, y1)

  # TIFF header (classic or BigTIFF): first image directory, then the tags
  # 322 TileWidth, 323 TileLength and 325 TileByteCounts
  con <- file(path, "rb")
  hdr <- readBin(con, "raw", 16)
  endian <- if (hdr[1] == as.raw(0x49)) "little" else "big"
  big <- ReadUInt(hdr[3:4], 2, endian) == 43
  seek(con, if (big) ReadUInt(hdr[9:16], 8, endian) else ReadUInt(hdr[5:8], 4, endian))
  n_ent <- if (big) ReadUInt(readBin(con, "raw", 8), 8, endian) else ReadUInt(readBin(con, "raw", 2), 2, endian)
  ent_len <- if (big) 20 else 12
  ents <- readBin(con, "raw", n_ent * ent_len)
  tag_vals <- list()
  for (i in seq_len(n_ent)) {
    e <- ents[(i - 1) * ent_len + seq_len(ent_len)]
    tag <- as.character(ReadUInt(e[1:2], 2, endian))
    if (!(tag %in% c("322", "323", "325"))) next
    size <- c(`3` = 2, `4` = 4, `16` = 8)[[as.character(ReadUInt(e[3:4], 2, endian))]]
    cnt  <- if (big) ReadUInt(e[5:12], 8, endian) else ReadUInt(e[5:8], 4, endian)
    val  <- if (big) e[13:20] else e[9:12]
    raw  <- if (cnt * size <= length(val)) {
      val[seq_len(cnt * size)]   # value stored in the entry itself
    } else {
      seek(con, ReadUInt(val, length(val), endian))
      readBin(con, "raw", cnt * size)
    }
    tag_vals[[tag]] <- ReadUInt(raw, size, endian)
  }
  close(con)
  if (is.null(tag_vals[["322"]])) {
    # Not tiled: treat the whole raster as one tile with data
    tag_vals <- list(`322` = ncol(r), `323` = nrow(r), `325` = 1)
  }
  tile_w <- tag_vals[["322"]]; tile_h <- tag_vals[["323"]]; tile_bytes <- tag_vals[["325"]]
  n_tx    <- ceiling(ncol(r) / tile_w)
  tile_tx <- (seq_along(tile_bytes) - 1) %% n_tx
  tile_ty <- (seq_along(tile_bytes) - 1) %/% n_tx

  # Sizes shared by several tiles are candidates for all-NA tiles; confirm each by
  # reading one tile of that size
  shared <- as.numeric(names(which(table(tile_bytes) >= 2)))
  readStart(r)
  empty_sizes <- shared[vapply(shared, \(s) {
    k <- which(tile_bytes == s)[1]
    row0 <- tile_ty[k] * tile_h + 1
    col0 <- tile_tx[k] * tile_w + 1
    v <- readValues(r, row = row0, nrows = min(tile_h, nrow(r) - row0 + 1),
                    col = col0, ncols = min(tile_w, ncol(r) - col0 + 1))
    all(is.na(v))
  }, logical(1))]
  readStop(r)
  data_tiles <- which(!(tile_bytes %in% empty_sizes))
  if (length(data_tiles) == 0) return(list())

  # 2-degree blocks touched by a tile with data
  gx0 <- round((x0 + 180) * 1200)
  gy0 <- round((90 - y1) * 1200)
  cells_per_blk <- blk_deg * 1200
  blocks <- unique(do.call(rbind, lapply(data_tiles, \(k) {
    c0 <- tile_tx[k] * tile_w; c1 <- min(c0 + tile_w, ncol(r)) - 1
    r0 <- tile_ty[k] * tile_h; r1 <- min(r0 + tile_h, nrow(r)) - 1
    expand.grid(br = ((gy0 + r0) %/% cells_per_blk):((gy0 + r1) %/% cells_per_blk),
                bc = ((gx0 + c0) %/% cells_per_blk):((gx0 + c1) %/% cells_per_blk))
  })))

  out <- list()
  for (i in seq_len(nrow(blocks))) {
    br <- blocks$br[i]; bc <- blocks$bc[i]
    e <- ext(-180 + bc * blk_deg, -180 + (bc + 1) * blk_deg,
             90 - (br + 1) * blk_deg, 90 - br * blk_deg)
    piece <- extend(crop(r, e, snap = "near"), e)
    m <- as.matrix(aggregate(piece, fact = 10, fun = "sum", na.rm = TRUE), wide = TRUE)
    if (any(!is.na(m))) out[[paste(br, bc, sep = "_")]] <- m
  }
  out
}

# Adds the blocks in b, multiplied by w, to the blocks in acc (NA + x = x)
AddBlocks <- function(acc, b, w = 1) {
  for (key in names(b)) {
    m <- b[[key]] * w
    if (is.null(acc[[key]])) {
      acc[[key]] <- m
    } else {
      a <- acc[[key]]
      has <- !is.na(m)
      a[has & is.na(a)] <- 0
      a[has] <- a[has] + m[has]
      acc[[key]] <- a
    }
  }
  acc
}



template <- rast(ncols = 43200, nrows = 21600, xmin = -180, xmax = 180,
                 ymin = -90, ymax = 90, crs = "EPSG:4326")
gdal_opts <- c("COMPRESS=DEFLATE", "PREDICTOR=3", "TILED=YES", "BIGTIFF=IF_SAFER")


# Stage 1: T, M and F mosaics from the under-18 files, by year ====
# Russia, Fiji and Greenland are not in these for years other than 2024; stage 2 adds
# them. Each year's result is kept in stage1_dir, so a re-run skips finished years.
country_totals <- list()

for (y in years) {
  totals_path <- file.path(stage1_dir, sprintf("country_totals_%d.csv", y))
  if (file.exists(totals_path) &&   # written last, so the year is complete
      file.exists(file.path(stage1_dir, sprintf("stage1_T_%d.tif", y)))) {
    country_totals[[as.character(y)]] <- read_csv(totals_path, show_col_types = FALSE)
    next
  }
  t0 <- Sys.time()
  zips <- list.files(file.path(in_dir, y), pattern = "\\.zip$", full.names = TRUE)
  stopifnot(length(zips) == if (y == 2024) 242 else 239)
  zip_iso <- toupper(substr(basename(zips), 1, 3))

  # Each task saves the blocks of one country to local disk and returns only its
  # totals. Returning the blocks themselves holds every country in memory at once
  # (twice over), which runs a 32 GB machine out of memory.
  blk_paths <- file.path(tmp_dir, sprintf("blocks_%s_%d.rds", zip_iso, y))
  res <- mclapply(seq_along(zips), \(i) {
    out <- list()
    for (sex in c("M", "F", "T")) {
      f <- sprintf("%s_%s_Under_18_%d_CN_100m_R2025A_v1.tif", tolower(zip_iso[i]), sex, y)
      ex <- file.path(tmp_dir, paste(zip_iso[i], y, sex, sep = "_"))
      unzip(zips[i], files = f, exdir = ex)
      out[[sex]] <- BlockSums(file.path(ex, f))
      unlink(ex, recursive = TRUE)
      if (sex == "F") {
        # T layer needed only if a sex layer is empty
        s_m <- sum(unlist(out$M), na.rm = TRUE)
        s_f <- sum(unlist(out$F), na.rm = TRUE)
        empty <- c(M = !(s_m > 0) || s_m < 0.5 * s_f, F = !(s_f > 0) || s_f < 0.5 * s_m)
        if (!any(empty)) break
      }
    }
    out[names(empty)[empty]] <- list(list())   # left out of that sex's mosaic
    saveRDS(out, blk_paths[i], compress = FALSE)
    c(M = if (empty[["M"]]) NA else s_m,
      F = if (empty[["F"]]) NA else s_f,
      T = if (any(empty)) sum(unlist(out$T), na.rm = TRUE) else s_m + s_f)
  }, mc.cores = n_workers, mc.preschedule = FALSE)
  failed <- vapply(res, inherits, logical(1), "try-error")
  if (any(failed)) stop("Failed for ", paste(zip_iso[failed], collapse = ", "), " in ", y, ": ", res[failed][[1]])

  totals <- tibble(
    year = y, iso3 = zip_iso,
    M = vapply(res, \(x) x[["M"]], numeric(1)),
    F = vapply(res, \(x) x[["F"]], numeric(1)),
    T = vapply(res, \(x) x[["T"]], numeric(1))
  ) |>
    mutate(source = case_when(is.na(M) ~ "WorldPop under-18, T layer (M empty)",
                              is.na(F) ~ "WorldPop under-18, T layer (F empty)",
                              .default = "WorldPop under-18"), .after = iso3)
  flagged <- filter(totals, is.na(M) | is.na(F))
  for (i in seq_len(nrow(flagged))) {
    message(flagged$iso3[i], " ", y, ": ", if (is.na(flagged$M[i])) "M" else "F",
            " layer empty; T taken from the T layer (", round(flagged$T[i]), ")")
  }

  # One mosaic at a time, adding the countries one at a time. T is M + F, or the T
  # layer for a country with an empty sex layer.
  for (sex in c("M", "F", "T")) {
    mos <- list()
    for (i in seq_along(zips)) {
      b <- readRDS(blk_paths[i])
      if (sex != "T") {
        mos <- AddBlocks(mos, b[[sex]])
      } else if (length(b$T) > 0) {
        mos <- AddBlocks(mos, b$T)
      } else {
        mos <- AddBlocks(AddBlocks(mos, b$M), b$F)
      }
    }
    rm(b)

    # Write the GeoTIFF one 2-degree row of blocks at a time
    out <- rast(template)
    writeStart(out, file.path(stage1_dir, sprintf("stage1_%s_%d.tif", sex, y)),
               overwrite = TRUE, datatype = "FLT4S", gdal = gdal_opts)
    keys <- names(mos)
    key_br <- as.integer(sub("_.*", "", keys))
    key_bc <- as.integer(sub(".*_", "", keys))
    # 180 degrees of latitude = 90 rows of 2-degree blocks
    for (br in 0:(180 / blk_deg - 1)) {
      strip <- matrix(NA_real_, blk_cells, 43200)
      for (j in which(key_br == br)) {
        strip[, key_bc[j] * blk_cells + seq_len(blk_cells)] <- mos[[keys[j]]]
      }
      writeValues(out, as.vector(t(strip)), start = br * blk_cells + 1, nrows = blk_cells)
    }
    writeStop(out)
    rm(mos); gc()
  }
  unlink(blk_paths)
  rm(res)

  write_csv(totals, totals_path)
  country_totals[[as.character(y)]] <- totals
  message("Stage 1: ", y, " done in ", round(as.numeric(Sys.time() - t0, units = "mins")), " min")
}


# Russia, Fiji, Greenland: WPP shares and 2024 calibration ====
data(popAge1dt)
data(popprojAge1dt)
wpp <- bind_rows(popAge1dt,
                 popprojAge1dt |> filter(year == 2024) |> mutate(year = as.integer(year))) |>
  select(any_of(names(popAge1dt)))

# Share of ages 15-17 in the 15-19 band. Year-y rasters use WPP year y-1, because
# wpp2024 package years are one year behind published WPP years.
k_tab <- wpp |>
  filter(country_code %in% countrycode(fill_iso, "iso3c", "un"),
         year %in% (years - 1), age %in% 15:19) |>
  summarise(M = sum(popM[age <= 17]) / sum(popM),
            F = sum(popF[age <= 17]) / sum(popF),
            .by = c(country_code, year)) |>
  mutate(iso3 = countrycode(country_code, "un", "iso3c"), target_year = year + 1) |>
  pivot_longer(c(M, F), names_to = "sex", values_to = "k") |>
  select(iso3, target_year, sex, k)
stopifnot(nrow(k_tab) == length(fill_iso) * length(years) * 2)

BandPath <- function(iso, sex, band, y) {
  file.path(band_dir, y, sprintf("%s_%s_%s_%d_CN_100m_R2025A_v1.tif",
                                 tolower(iso), tolower(sex), band, y))
}
missing_bands <- expand_grid(iso = fill_iso, sex = c("M", "F"), band = bands, y = years) |>
  mutate(path = BandPath(iso, sex, band, y)) |>
  filter(!file.exists(path))
if (nrow(missing_bands) > 0) stop(nrow(missing_bands), " band files missing, e.g. ", missing_bands$path[1])

# Under-18 blocks from the bands, before calibration
BandU18 <- function(iso, sex, y) {
  k <- k_tab$k[k_tab$iso3 == iso & k_tab$target_year == y & k_tab$sex == sex]
  acc <- list()
  for (band in bands) {
    acc <- AddBlocks(acc, BlockSums(BandPath(iso, sex, band, y)), w = if (band == "15") k else 1)
  }
  acc
}

calib <- expand_grid(iso3 = fill_iso, sex = c("M", "F"))
calib$c <- unlist(mclapply(seq_len(nrow(calib)), \(i) {
  iso <- calib$iso3[i]; sex <- calib$sex[i]
  z <- file.path(in_dir, 2024, sprintf("%s_under_age_18_2024_CN_100m_R2025A_v1.zip", tolower(iso)))
  f <- sprintf("%s_%s_Under_18_2024_CN_100m_R2025A_v1.tif", tolower(iso), sex)
  ex <- file.path(tmp_dir, paste("calib", iso, sex, sep = "_"))
  unzip(z, files = f, exdir = ex)
  wp_total   <- sum(unlist(BlockSums(file.path(ex, f))), na.rm = TRUE)
  band_total <- sum(unlist(BandU18(iso, sex, 2024)), na.rm = TRUE)
  unlink(ex, recursive = TRUE)
  wp_total / band_total
}, mc.cores = n_workers))
print(calib)


# Stage 2: add Russia, Fiji and Greenland; write T, M and F ====
checks <- list()

for (y in years) {
  t0 <- Sys.time()

  # Russia, Fiji and Greenland blocks from the bands (years other than 2024)
  fill <- list(M = list(), F = list())
  if (y %in% fill_years) {
    fill_tasks <- expand_grid(iso3 = fill_iso, sex = c("M", "F"))
    fb <- mclapply(seq_len(nrow(fill_tasks)), \(i) {
      iso <- fill_tasks$iso3[i]; sex <- fill_tasks$sex[i]
      AddBlocks(list(), BandU18(iso, sex, y), w = calib$c[calib$iso3 == iso & calib$sex == sex])
    }, mc.cores = n_workers, mc.preschedule = FALSE)
    failed <- vapply(fb, inherits, logical(1), "try-error")
    if (any(failed)) stop("Band step failed in ", y, ": ", fb[failed][[1]])
    for (i in seq_along(fb)) {
      fill[[fill_tasks$sex[i]]] <- AddBlocks(fill[[fill_tasks$sex[i]]], fb[[i]])
    }
    country_totals[[as.character(y)]] <- bind_rows(
      country_totals[[as.character(y)]],
      fill_tasks |>
        mutate(total = vapply(fb, \(b) sum(unlist(b), na.rm = TRUE), numeric(1))) |>
        pivot_wider(names_from = sex, values_from = total) |>
        mutate(year = y, source = "bands, WPP split, calibrated to 2024", T = M + F)
    )
    rm(fb); gc()
  }
  country_totals[[as.character(y)]] <- country_totals[[as.character(y)]] |>
    select(year, iso3, source, M, F, T)

  # Read the stage 1 mosaics one 2-degree row of blocks at a time, add the bands
  # blocks (M and F to T), and write T, M and F
  ins <- list()
  for (sex in c("T", "M", "F")) {
    ins[[sex]] <- rast(file.path(stage1_dir, sprintf("stage1_%s_%d.tif", sex, y)))
    readStart(ins[[sex]])
  }
  outs <- list()
  for (sex in c("T", "M", "F")) {
    outs[[sex]] <- rast(template)
    writeStart(outs[[sex]], file.path(out_dir, sprintf("wp_u18_%s_%d_30s.tif", sex, y)),
               overwrite = TRUE, datatype = "FLT4S", gdal = gdal_opts)
  }
  for (br in 0:(180 / blk_deg - 1)) {
    for (sex in c("T", "M", "F")) {
      strip <- matrix(readValues(ins[[sex]], row = br * blk_cells + 1, nrows = blk_cells),
                      nrow = blk_cells, byrow = TRUE)
      for (fill_sex in if (sex == "T") c("M", "F") else sex) {
        keys <- names(fill[[fill_sex]])
        for (key in keys[as.integer(sub("_.*", "", keys)) == br]) {
          cols <- as.integer(sub(".*_", "", key)) * blk_cells + seq_len(blk_cells)
          cur <- strip[, cols]
          add <- fill[[fill_sex]][[key]]
          has <- !is.na(add)
          cur[has & is.na(cur)] <- 0   # NA + x = x
          cur[has] <- cur[has] + add[has]
          strip[, cols] <- cur
        }
      }
      writeValues(outs[[sex]], as.vector(t(strip)), start = br * blk_cells + 1, nrows = blk_cells)
    }
  }
  for (sex in c("T", "M", "F")) {
    readStop(ins[[sex]])
    writeStop(outs[[sex]])
  }
  rm(fill, strip); gc()

  for (sex in c("T", "M", "F")) {
    checks[[paste(y, sex)]] <- tibble(
      year = y, sex = sex,
      sum_of_countries = sum(country_totals[[as.character(y)]][[sex]], na.rm = TRUE),
      mosaic_total = global(rast(file.path(out_dir, sprintf("wp_u18_%s_%d_30s.tif", sex, y))),
                            "sum", na.rm = TRUE)[[1]]
    )
  }
  message("Stage 2: ", y, " done in ", round(as.numeric(Sys.time() - t0, units = "mins")), " min")
}

country_totals <- bind_rows(country_totals)
checks <- bind_rows(checks) |> mutate(rel_diff = mosaic_total / sum_of_countries - 1)
write_csv(country_totals, file.path(out_dir, "wp_u18_country_totals.csv"))
write_csv(checks, file.path(out_dir, "wp_u18_mosaic_checks.csv"))
write_csv(calib |> left_join(k_tab |> filter(target_year == 2024), by = c("iso3", "sex")),
          file.path(out_dir, "wp_u18_fill_calibration.csv"))
print(checks, n = Inf)
stopifnot(all(abs(checks$rel_diff) < 1e-5))


# Check: block sums against full-raster totals for a sample of countries ====
# Small countries plus Kiribati, whose raster spans all longitudes
for (iso in c("AND", "LUX", "BHR", "KIR", "MLT")) {
  z <- file.path(in_dir, 2015, sprintf("%s_under_age_18_2015_CN_100m_R2025A_v1.zip", tolower(iso)))
  f <- sprintf("%s_T_Under_18_2015_CN_100m_R2025A_v1.tif", tolower(iso))
  unzip(z, files = f, exdir = tmp_dir)
  full <- global(rast(file.path(tmp_dir, f)), "sum", na.rm = TRUE)[[1]]
  unlink(file.path(tmp_dir, f))
  blk <- country_totals$T[country_totals$iso3 == iso & country_totals$year == 2015]
  message(iso, " 2015: full raster ", round(full, 1), ", block sums ", round(blk, 1))
  stopifnot(abs(blk / full - 1) < 1e-5)
}

# All checks passed: drop the stage 1 files
unlink(stage1_dir, recursive = TRUE)
