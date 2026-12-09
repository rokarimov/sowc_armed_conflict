# Project: SOWC 2026
# Goal: Count children (ages 0-17) in conflict zones, 2015-2025, from WorldPop
#       under-18 rasters. Use PRIO's method of duplicating events in pre-cession
#       countries and assigning them also to the post-cession new state to account
#       for new state formation, cross-border spillover and contested territories.
# Author: Rouslan Karimov
# Organization: UNICEF
# Created: 4 June 2026

# Load libraries
library(here)
library(terra)
library(tidyverse)
library(scales)
library(sf)
library(ggrepel)
library(furrr)
library(showtext)  # For NotoSans
font_add_google("Noto Sans")
showtext_auto()

# Parameters ====
years      <- 2015:2025

# UNICEF color palette
unicefcol <- c('#00AEEF', '#9ADBE8', '#0047BB', '#004C45', '#FFB500', '#FF8200', '#961A49', '#E2231A')


# Load data ====

# Per-event 50 km buffers, clipped to present-day borders (built in
# 0_ged_prep.R). One row per clipped buffer, in EPSG:4326,
# carrying country, iso3, year and the event's battle-death count (best).
conflict_buffers_clipped <- readRDS(
  here("data_derived", "conflict_buffers_clipped.RDS"))

# UNICEF-approved geographic names
area <- readxl::read_xlsx(here("data", "areas.xlsx"))

# WorldPop Global2 R2025A under-18 (ages 0-17) population, 30 arc-second global
# mosaics built in 0_worldpop_u18_build_mosaics.R. Cell values are children.
u18_dir   <- here("data", "Worldpop", "under18")
u18_files <- file.path(u18_dir, sprintf("wp_u18_T_%d_30s.tif", years))
names(u18_files) <- as.character(years)

# Children (ages 0-17) per country and year, summed from the same WorldPop country
# rasters as the mosaics. WorldPop codes Kosovo as XKX; the buffers use KOS.
childpop_tbl <- read_csv(file.path(u18_dir, "wp_u18_country_totals.csv"),
                         show_col_types = FALSE) |>
  mutate(iso3 = if_else(iso3 == "XKX", "KOS", iso3)) |>
  select(year, iso3, childpop = T)

# Per-year urbanicity (DUG L1) rasters, named by year. Years with no match
# (pre-2015) fall back to a single undisaggregated total.
urb_dir   <- here("data_derived", "degurba")
urb_files <- list.files(urb_dir, pattern = "\\.tif$", full.names = TRUE)
names(urb_files) <- str_match(basename(urb_files), "_(\\d{4})\\.tif$")[, 2]


# Per-year buffer slices, so each worker receives only its year's geometry instead
# of the full (large) buffer set broadcast as a global.
bufs_by_year <- split(conflict_buffers_clipped, conflict_buffers_clipped$year)


# Function to process single year ====
ProcessYear <- function(y, bufs_y) {
  message("Processing year: ", y)

  # Under-18 raster for this year
  u18 <- rast(u18_files[[as.character(y)]])

  # Year-matched urbanicity raster, or NULL when none exists for this year
  urb <- if (as.character(y) %in% names(urb_files)) {
    rast(urb_files[[as.character(y)]])
  } else NULL

  # Children (ages 0-17) per country for this year
  childpop_y <- childpop_tbl |>
    filter(year == y) |>
    select(iso3, childpop)

  if (is.null(bufs_y) || nrow(bufs_y) == 0) return(NULL)

  # Per country: use the same clipped buffers for both the child count and the
  # mapping geometry. For countries that split, pre-split events were copied onto their
  # successors in 0_ged_prep.R and coded to the successor's modern ISO3, so each was
  # clipped to its own modern polygon and the children split geographically.
  # Grouped by iso3 alone, so originals and copies for one country form a single
  # group and overlapping population is counted once.
  ProcessCountry <- function(sub) {
    bufs <- sub[!st_is_empty(sub), ]
    if (nrow(bufs) == 0) return(NULL)

    # Dissolve buffers into one polygon, used for the mapping output and as the
    # boundary for the urbanicity area split. Keep only the polygonal part:
    # dissolving overlapping discs can leave a stray zero-width LINESTRING that
    # would double-count the country.
    geom <- st_union(st_geometry(bufs))
    geom <- st_combine(st_collection_extract(geom, "POLYGON"))

    children_in_conflict <- 0
    urb_tbl <- NULL
    u18_c   <- crop(u18, ext(vect(bufs)))
    if (ncell(u18_c) > 0) {
      score    <- rasterize(vect(bufs), u18_c, field = "numdeaths", fun = "sum", background = 0)
      cover    <- classify(score, cbind(1, Inf, 1), right = FALSE, others = NA)
      u18_conf <- mask(u18_c, cover)
      s        <- global(u18_conf, "sum", na.rm = TRUE)[[1]]
      if (length(s) == 1 && !is.na(s)) children_in_conflict <- s

      # Split by urbanicity: children from the raster zonal; area from a vector
      # intersection of the buffer with class polygons (areas sum to buffer area).
      if (!is.null(urb)) {
        urb_c <- urb |>
          crop(project(ext(u18_c), from = crs(u18_c), to = crs(urb))) |>
          project(u18_c, method = "near")

        zs <- zonal(u18_conf, urb_c, fun = "sum", na.rm = TRUE)
        names(zs) <- c("urbanicity", "children_in_conflict")
        zs <- zs[!is.na(zs$urbanicity) & zs$children_in_conflict > 0, , drop = FALSE]
        if (nrow(zs) > 0) {
          # Mask to the conflict zone before polygonizing: polygonizing the full
          # bounding box (e.g. all of India) is very slow and is clipped away
          # below anyway. touches = TRUE keeps edge cells, so areas are unchanged.
          urb_poly <- mask(urb_c, vect(geom), touches = TRUE) |>
            as.polygons(dissolve = TRUE) |>
            st_as_sf() |>
            st_transform("+proj=moll") |>
            st_make_valid()
          names(urb_poly)[1]  <- "urbanicity"
          urb_poly$urbanicity <- as.character(urb_poly$urbanicity)

          # Intersect in projected CRS (GEOS) so the overlay never reaches s2.
          geom_moll <- st_make_valid(st_transform(st_sf(geometry = geom), "+proj=moll"))
          urb_poly  <- st_intersection(urb_poly, geom_moll)

          # Calculate area for each urbanicity category
          urb_poly$area <- st_area(urb_poly)

          urb_tbl <- urb_poly |>
            st_drop_geometry() |>
            inner_join(tibble(urbanicity           = as.character(zs$urbanicity),
                              children_in_conflict = zs$children_in_conflict),
                       by = "urbanicity") |>
            mutate(country    = sub$country[1],
                   iso3       = sub$iso3[1],
                   year       = y,
                   urbanicity = factor(urbanicity,
                     levels = c("Rural", "Urban cluster/town", "Urban centre/city")))
        }
      }
    }

    total <- st_sf(
      country              = sub$country[1],
      iso3                 = sub$iso3[1],
      year                 = y,
      children_in_conflict = children_in_conflict,
      geometry             = geom
    )

    list(total = total, urb = urb_tbl)
  }

  out <- bufs_y |>
    group_split(iso3) |>
    map(ProcessCountry) |>
    compact()
  if (length(out) == 0) return(NULL)

  # Country totals (one row per country, with dissolved conflict-zone geometry).
  totals <- do.call(rbind, map(out, "total")) |>
    left_join(childpop_y, by = "iso3") |>
    mutate(share_at_risk = children_in_conflict / childpop)

  # Urbanicity breakdown (one row per country-class with conflict-zone area;
  # geometry dropped in-loop; NULL pre-2015).
  urb_list <- map(out, "urb") |> compact()
  urb <- if (length(urb_list) > 0) {
    list_rbind(urb_list) |>
      left_join(childpop_y, by = "iso3") |>
      mutate(share_at_risk = children_in_conflict / childpop)
  } else NULL

  list(totals = totals, urb = urb)
}

# Run for all years ====

# Counts by country-year (parallelized for speed)
plan(multisession, workers = 6)   # raise/lower to taste; each worker holds a raster

system.time(
results <- future_map2(
  years, bufs_by_year[as.character(years)], ProcessYear,
  .options = furrr_options(
    packages = c("terra", "sf", "dplyr", "purrr"),
    seed = TRUE,
    # One future per year, so the heavy years are spread across workers rather
    # than chunked onto the last one
    scheduling = Inf
  )
) |>
  Filter(Negate(is.null), x = _)
)

plan(sequential)   # release the workers

confl_num_countries <- map(results, "totals") |> do.call(rbind, args = _)

# Per-class conflict zones (one row per country-year-urbanicity, with area)
urb_list      <- map(results, "urb") |> compact()
confl_num_urb <- if (length(urb_list) > 0) list_rbind(urb_list) else NULL


# World child population (ages 0-17) by year
childpop_glob <- childpop_tbl |>
  summarise(childpop = sum(childpop), .by = year)

confl_num_global <- confl_num_countries |>
  st_drop_geometry() |>
  summarize(
    children_confl = sum(children_in_conflict, na.rm = TRUE),
    .by = year
    ) |>
  left_join(childpop_glob, by = "year") |>
  mutate(share_at_risk = children_confl / childpop)

# Global totals by year and urbanicity (years with DEGURBA coverage only)
confl_num_urb_global <- confl_num_urb |>
  summarize(
    children_confl_urb = sum(children_in_conflict, na.rm = TRUE),
    .by = c(year, urbanicity)) |>
  left_join(select(confl_num_global, year, children_confl), by = "year") |>
  mutate(share_degurb = children_confl_urb / children_confl)


# Save to disk
save(
  confl_num_countries, confl_num_global,
  confl_num_urb, confl_num_urb_global,
  file = here("data_derived", "num_children_in_confl.RData")
  )


# Load from disk ====
load(here("data_derived", "num_children_in_confl.RData"))
# UNICEF-approved geographic names
area <- readxl::read_xlsx(here("data", "areas.xlsx"))


# Visualize ====

# Global number of children at risk
ggplot(confl_num_global) +
  geom_line(aes(x = year, y = children_confl), colour = "blue", linewidth = 1) +
  geom_text_repel(
    aes(x = year,
        y = children_confl,
        label = round(children_confl / 1e+6, 0),
        vjust = -1,
        family = "Noto Sans"
        )) +
  labs(y = "Number of children (millions)") +
  scale_y_continuous(
    limits = c(0, 600000000),
    breaks = seq(0, 600000000, by = 100000000),
    labels = seq(0, 600, by = 100)) +
  scale_x_continuous(breaks = 2015:2025) +
  theme_bw() +
  theme(axis.title.x = element_blank(),
        text = element_text(size = 14))

# Global share of children at risk
ggplot(confl_num_global) +
  geom_line(aes(x = year, y = share_at_risk), colour = "red", linewidth = 1) +
  geom_text_repel(
    aes(x = year,
        y = share_at_risk,
        label = label_percent(accuracy = 0.1)(share_at_risk),
        vjust = -1,
        family = "Noto Sans"
    )) +
  labs(y = "Percent children at risk") +
  scale_y_continuous(
    limits = c(0, 0.25),
    labels = label_percent()) +
  scale_x_continuous(breaks = 2015:2025) +
  theme_bw() +
  theme(axis.title.x = element_blank(),
        text = element_text(size = 14))


# Children at risk by SDG region
df_reg <- confl_num_countries |>
  st_drop_geometry() |>
  left_join(select(area, iso3, sdgregcode), by = "iso3") |>
  summarise(children_in_conflict = as.numeric(sum(children_in_conflict, na.rm = TRUE)),
            .by = c(sdgregcode, year)) |>
  complete(sdgregcode, year, fill = list(children_in_conflict = 0))  # Provide missing years for Oceania, with 0 kids exposed


df_reg |>
  mutate(label = ifelse(year == max(year), sdgregcode, NA_character_)) |>
  ggplot(aes(x = year, y = children_in_conflict, colour = sdgregcode)) +
  geom_line(linewidth = 1) +
  scale_colour_manual("Region", values = unicefcol[c(1, 4, 2, 5, 6, 8, 7, 3)], guide = "none") +
  geom_text_repel(
    aes(x = year,
        y = case_when(year == 2015 ~ children_in_conflict,
                      .default = NA),
        hjust = 0,
        label = round(children_in_conflict / 1e+6, 0),
        family = "Noto Sans"
    )) +
  geom_text_repel(
    aes(x = year,
        y = case_when(year == 2025 ~ children_in_conflict,
                      .default = NA),
        hjust = 1,
        label = round(children_in_conflict / 1e+6, 0),
        family = "Noto Sans"
    )) +
  geom_text_repel(aes(label = label), 
                  min.segment.length = Inf,
                  hjust = 0, nudge_x = 0.5, family = "Noto Sans", segment.size = 0) +
  scale_y_continuous(labels = \(x) x / 1e+6) +
  scale_x_continuous(
    limits = c(2015, 2028),
    breaks = 2015:2025) +
  labs(y = "Number of children (millions)") +
  theme_bw() +
  theme(axis.title.x = element_blank(),
        text = element_text(family = "Noto Sans", size = 14))


# Children in conflict by urbanicity (DEGURBA years) ====
confl_num_urb_global |>
  mutate(cumnum = cumsum(children_confl_urb), .by = year) |>
  ggplot(aes(x = year, y = children_confl_urb, fill = fct_rev(urbanicity))) +
  geom_area() +
  geom_text_repel(
    aes(x = year,
        y = case_when(year == 2015 ~ cumnum,
                      .default = NA),
        hjust = 0,
        label = round(cumnum / 1e+6, 0),
        family = "Noto Sans"
    )) +
  geom_text_repel(
    aes(x = year,
        y = case_when(year == 2025 ~ cumnum,
                      .default = NA),
        hjust = 1,
        label = round(cumnum / 1e+6, 0),
        family = "Noto Sans"
    )) +
  labs(y = "Number of children (millions)") +
  scale_y_continuous(labels = \(x) x / 1e+6) +
  scale_x_continuous(breaks = 2015:2025) +
  scale_fill_manual("Type of location", values = unicefcol[c(1, 5, 7)]) +
  theme_bw() +
  theme(axis.title.x = element_blank(),
        text = element_text(family = "Noto Sans", size = 14))

ggsave(here("outputs", "urban.eps"), width = 3000, height = 1500, units = "px")

confl_num_urb_global |>
  mutate(cumnum = cumsum(children_confl_urb), .by = year) |> 
  ggplot(aes(x = year, y = share_degurb, fill = fct_rev(urbanicity))) +
  geom_bar(position = "fill", stat = "identity") +
  geom_text(
    aes(label = paste0(round(share_degurb * 100, 0), "%"), family = "Noto Sans"),
    colour = "white",
    position = position_stack(vjust = 0.5)
    ) +
  scale_y_continuous(labels = label_percent()) +
  scale_fill_manual("Type of location", values = unicefcol[c(1, 5, 7)]) +
  labs(y = "Percentage of children at risk") +
  theme_bw() +
  theme(axis.title.x = element_blank(),
        text = element_text(family = "Noto Sans", size = 14))

