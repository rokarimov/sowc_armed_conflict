# Project: SOWC 2026
# Goal: Validate the WorldPop under-18 country totals (wp_u18_country_totals.csv,
#       written by 0_worldpop_u18_build_mosaics.R) against WPP 2024, ages 0-17,
#       2015-2025
# Author: Rouslan Karimov
# AI assistance: Claude Code
# Organization: UNICEF
# Created: 8 December 2026

library(here)
library(tidyverse)
library(wpp2024)
library(countrycode)


# Parameters ====
years   <- 2015:2025
big_pop <- 1e5    # countries with more than this many children are checked strictly
tol     <- 0.02   # country-year ratios more than 2% from 1 are listed
jump    <- 0.05   # year-on-year change in a country's ratio of more than 5% is flagged

mosaic_dir <- here("data", "Worldpop", "under18", "mosaic_30s")


# Load data ====
wp <- read_csv(file.path(mosaic_dir, "wp_u18_country_totals.csv"), show_col_types = FALSE) |>
  select(year, iso3, source, M, F, T)

# WPP 2024 ages 0-17 by sex, in persons (popAge1dt is in thousands). Estimates end in
# 2023, so 2024 comes from the projections.
data(popAge1dt)
data(popprojAge1dt)
wpp <- bind_rows(popAge1dt,
                 popprojAge1dt |> filter(year == 2024) |> mutate(year = as.integer(year))) |>
  select(any_of(names(popAge1dt))) |>
  filter(country_code < 900, age < 18, year %in% (min(years) - 1):max(years)) |>
  summarise(wpp_M = 1000 * sum(popM), wpp_F = 1000 * sum(popF),
            .by = c(country_code, year)) |>
  mutate(wpp_T = wpp_M + wpp_F,
         # WorldPop codes Kosovo as XKX
         iso3 = countrycode(country_code, "un", "iso3c", warn = FALSE,
                            custom_match = c("412" = "XKX"))) |>
  filter(!is.na(iso3)) |>
  select(-country_code)


# Coverage ====
cat("WorldPop countries per year:\n")
print(count(wp, year))

cat("\nWorldPop codes with no WPP country:\n")
print(setdiff(unique(wp$iso3), wpp$iso3))

cat("\nWPP countries with more than", big_pop, "children and no WorldPop total:\n")
print(setdiff(unique(wpp$iso3[wpp$wpp_T > big_pop]), wp$iso3))


# Year alignment: WorldPop year y against WPP package year y - 1 and y ====
# The project's convention is y - 1 (wpp2024 package years run one year behind).
alignment <- map(c(1, 0), \(lag) {
  wp |>
    inner_join(wpp |> filter(year %in% (years - lag)) |> mutate(year = year + lag),
               by = c("iso3", "year")) |>
    summarise(wpp_lag = lag,
              median_abs_dev = median(abs(T / wpp_T - 1)),
              world_ratio = sum(T) / sum(wpp_T))
}) |>
  list_rbind()

cat("\nYear alignment (smaller median_abs_dev is the better match):\n")
print(alignment)
best_lag <- alignment$wpp_lag[which.min(alignment$median_abs_dev)]
cat("Using WPP year y -", best_lag, "\n")


# Country ratios ====
validation <- wp |>
  inner_join(wpp |> filter(year %in% (years - best_lag)) |> mutate(year = year + best_lag),
             by = c("iso3", "year")) |>
  mutate(ratio_T = T / wpp_T,
         ratio_M = M / wpp_M,
         ratio_F = F / wpp_F) |>
  arrange(iso3, year) |>
  mutate(jump_T = ratio_T / lag(ratio_T) - 1, .by = iso3)

cat("\nWorld totals by year (millions):\n")
print(validation |>
        summarise(worldpop = sum(T) / 1e6, wpp = sum(wpp_T) / 1e6,
                  ratio = sum(T) / sum(wpp_T), .by = year),
      n = Inf)

cat("\nCountry ratios, all country-years:\n")
print(summary(select(validation, ratio_T, ratio_M, ratio_F)))

cat("\nCountry-years more than", 100 * tol, "% off on total, male or female:\n")
print(validation |>
        filter(abs(ratio_T - 1) > tol | abs(ratio_M - 1) > tol | abs(ratio_F - 1) > tol) |>
        summarise(years_off = n(), first = min(year), last = max(year),
                  min_ratio_T = min(ratio_T), max_ratio_T = max(ratio_T),
                  min_ratio_M = min(ratio_M), min_ratio_F = min(ratio_F),
                  max_wpp_T = max(wpp_T),
                  .by = iso3) |>
        arrange(desc(max_wpp_T)),
      n = Inf, width = Inf)

cat("\nYear-on-year jumps in the total ratio of more than", 100 * jump, "%:\n")
print(validation |>
        filter(abs(jump_T) > jump) |>
        select(iso3, year, T, wpp_T, ratio_T, jump_T, ratio_M, ratio_F),
      n = Inf, width = Inf)


# Checks ====
world <- validation |> summarise(ratio = sum(T) / sum(wpp_T), .by = year)
# A bad layer shows up as a jump in the ratio, or as the male and female ratios
# moving apart (one sex layer short); a stable offset in both sexes is not flagged
problems <- validation |>
  filter(wpp_T > big_pop,
         abs(jump_T) > jump | abs(ratio_M / ratio_F - 1) > 0.10) |>
  select(iso3, year, ratio_T, ratio_M, ratio_F, jump_T)

cat("\nCountries with more than", big_pop, "children and a jump, or male and female ratios more than 10% apart:\n")
print(problems, n = Inf, width = Inf)

write_csv(validation, file.path(mosaic_dir, "wp_u18_wpp_validation.csv"))

stopifnot(all(abs(world$ratio - 1) < 0.005))
stopifnot(nrow(problems) == 0)
