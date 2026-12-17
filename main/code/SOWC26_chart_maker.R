# Project: SOWC 2026
# Goal: Chart data file for the designer, Chapters 1 and 2: one Excel sheet per
#       chart, holding the chart's data table and the chart itself.
#       Figure numbers and titles follow the charts  for Chapters 1 and 2.
# Organisation: UNICEF
# Created: 15 December 2026
#
# The grave-violation charts  are copied unchanged from
# SOWC26_make_charts.R; only their object names follow the new figure numbers.
#
# Output: outputs/SOWC 2026 Charts Data.xlsx
################################################################################

# Load libraries
library(here)
library(tidyverse)
library(scales)
library(readxl)
library(openxlsx)
library(ggthemes)
library(ggrepel)
library(showtext)  # For NotoSans
font_add_google("Noto Sans")
showtext_auto()


# UNICEF official color palette
unicefcol <- c('#00AEEF', '#9ADBE8', '#0047BB', '#004C45', '#FFB500', '#FF8200', '#961A49', '#E2231A')

# UNICEF official country names
area <- read_xlsx(here("data", "areas.xlsx"))

# Load data
datafile <- here("outputs", "CONFIDENTIAL MRM Dataset.xlsx")


################################################################################
# CHAPTER 1 ====

# Data on children in conflict zones ----
library(sf)
library(rnaturalearth)

load(here("data_derived", "num_children_in_confl.RData"))   # confl_num_countries, confl_num_global, confl_num_urb_global


# Figure 1.1 ====
# An estimated 194 million more children lived in conflict zones in 2025 than in 2015

# Figure 1.1a ----
# Title: An estimated 194 million more children lived in conflict zones in 2025 than in 2015
#        Number of the world's children in conflict zones
# Data:  data_derived/num_children_in_confl.RData
# Code:  2_calc_country_totals.R ("Global number of children at risk")
out1.1a <- confl_num_global |> 
  select(year, children_confl)

p1.1a <- ggplot(confl_num_global) +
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

print(p1.1a)


# Figure 1.1b ----
# Title: An estimated 194 million more children lived in conflict zones in 2025 than in 2015
#        Percentage of world's children in conflict zones
# Data:  data_derived/num_children_in_confl.RData
# Code:  2_calc_country_totals.R ("Global share of children at risk")
out1.1b <- confl_num_global |> 
  select(year, share_at_risk)

p1.1b <- ggplot(confl_num_global) +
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

print(p1.1b)


# Figure 1.2 ====
# Conflict events and square kilometres consumed, 2015 and 2025

# Area of conflict zones (3_confict_areas.R)
confl_num_countries <- st_make_valid(confl_num_countries)
confl_num_countries$area <- st_area(confl_num_countries$geometry)

df_area <- confl_num_countries |>
  st_drop_geometry() |>
  summarise(conflict_area = as.numeric(sum(area)) / 1000000, .by = year)   # km²

# Number of conflict events (2_chart_ged_event_count.R)
ged <- readRDS(here("data_derived", "GED_cleaned.RDS")) |>
  filter(!is_copy)   # count each event once, not once per country it is assigned to

df_events <- ged |> summarise(numevents = n(), .by = c(year))

# By country: conflict events, conflict zone area and children in conflict zones
# (UNICEF official country names from areas.xlsx)
df_countries <- confl_num_countries |>
  st_drop_geometry() |>
  mutate(conflict_area = as.numeric(area) / 1000000) |>   # km²
  select(iso3, year, conflict_area, children_in_conflict) |>
  left_join(ged |> summarise(numevents = n(), .by = c(iso3, year)), by = c("iso3", "year")) |>
  left_join(area |> select(iso3, country), by = "iso3") |>
  select(year, country, iso3, numevents, conflict_area, children_in_conflict) |>
  arrange(year, desc(conflict_area))

# Get world map (3_confict_areas.R)
world <- ne_countries(scale = "medium", returnclass = "sf") |> filter(name != "Antarctica")


# Figure 1.2a ----
# Title: Conflict events and square kilometres consumed, 2015 and 2025
#        2015: Nearly 19,000 conflict events took up 5.8 million square kilometres
# Data:  data_derived/num_children_in_confl.RData
#        data_derived/GED_cleaned.RDS
# Code:  3_confict_areas.R ("Mapping conflict over time", with year 2015)
out1.2a <- df_events |> 
  filter(year == 2015) |> 
  left_join(df_area, by = "year")

out1.2a_countries <- df_countries |> 
  filter(year == 2015)

p1.2a <- ggplot() +
  geom_sf(data = world, fill = "beige") +
  geom_sf(data = confl_num_countries |> filter(year == 2015), fill = "brown") +
  theme_void()

print(p1.2a)


# Figure 1.2b ----
# Title: Conflict events and square kilometres consumed, 2015 and 2025
#        2025: Nearly 30,000 events invaded 9.2 million square kilometres
# Data:  data_derived/num_children_in_confl.RData
#        data_derived/GED_cleaned.RDS
# Code:  3_confict_areas.R ("Mapping conflict over time")
out1.2b <- df_events |> 
  filter(year == 2025) |> 
  left_join(df_area, by = "year")

out1.2b_countries <- df_countries |> 
  filter(year == 2025)

p1.2b <- ggplot() +
  geom_sf(data = world, fill = "beige") +
  geom_sf(data = confl_num_countries |> filter(year == 2025), fill = "brown") +
  theme_void()

print(p1.2b)


# Figure 1.3 ----
# Title: Children at risk by regions as defined for the Sustainable Development Goals (SDG), 2015–2025
# Data:  data_derived/num_children_in_confl.RData
#        data/areas.xlsx
# Code:  2_calc_country_totals.R ("Children at risk by SDG region")
df_reg <- confl_num_countries |>
  st_drop_geometry() |>
  left_join(select(area, iso3, sdgregcode), by = "iso3") |>
  summarise(children_in_conflict = as.numeric(sum(children_in_conflict, na.rm = TRUE)),
            .by = c(sdgregcode, year)) |>
  complete(sdgregcode, year, fill = list(children_in_conflict = 0))  # Provide missing years for Oceania, with 0 kids exposed

out1.3 <- df_reg |> 
  arrange(year) |> 
  pivot_wider(names_from = sdgregcode, values_from = children_in_conflict)

p1.3 <- df_reg |>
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

print(p1.3)


# Figure 1.4 ----
# Title: The number of verified grave violations against children in conflict spiked in 2024
# Data:  outputs/CONFIDENTIAL MRM Dataset.xlsx, sheet "1.1 Total GV 2005-2025"
# Code:  SOWC26_make_charts.R (Figure 1.1)
out1.4 <- read_xlsx(datafile, sheet = "1.1 Total GV 2005-2025", range = "B2:C22")

df1.4 <- out1.4 |> 
  rename(year = 1, totalgv = 2)

p1.4 <- df1.4 |> 
  ggplot(aes(x = year, y = totalgv)) + 
  geom_line(linewidth = 1, colour = unicefcol[8]) + 
  geom_text(
    aes(x = year, y = totalgv,
        label = case_when(year %in% c(2006, 2015, 2025) ~ totalgv,
                          .default = NA)
    )) +
  scale_x_continuous(breaks = breaks_width(1)) +
  scale_y_continuous(breaks = breaks_width(5000)) + 
  ylab("Total violations") +
  theme_hc(base_family = "Noto Sans") + 
  theme(axis.title.x = element_blank())

print(p1.4)

# Figure 1.5 ====
# Verified grave violations of killing and maiming, recruitment and use by armed
# groups, abduction and sexual violence, 2006-2025

# Figure 1.5a ----
# Title: Verified grave violations of killing and maiming, recruitment and use by armed groups, abduction and sexual violence, 2006–2025
#        Killing and maiming
# Data:  outputs/CONFIDENTIAL MRM Dataset.xlsx, sheet "3.2 K and M 2005-2025"
# Code:  SOWC26_make_charts.R (Figure 1.2)
out1.5a <- read_xlsx(datafile, sheet = "3.2 K and M 2005-2025", range = "D33:H53")

df1.5a <- out1.5a |> 
  pivot_longer(cols = 2:5, names_to = "group", values_to = "value") |> 
  rename(year = 1)

p1.5a <- df1.5a |> 
  ggplot(aes(x = year)) +
  geom_line(data = df1.5a |> filter(group == "Total KM"),
            aes(y = value),
            linewidth = 1,
            colour = unicefcol[8]) + 
  geom_point(
    data = df1.5a |> filter(group == "Total KM",
                            year %in% c(2006, 2009, 2014, 2016, 2020, 2025)),
    aes(y = value),
    size = 3,
    colour = unicefcol[8]
  ) +
  geom_area(data = df1.5a |> filter(group != "Total KM"),
            aes(y = value, fill = group), alpha = 0.3) + 
  # Labels for totals top line
  geom_text(
    data = df1.5a |> filter(group == "Total KM"),
    aes(y = value,
        label = case_when(year %in% c(2006, 2009, 2014, 2016, 2020, 2025) ~ value,
                          .default = NA)),
    vjust = -1,
    colour = unicefcol[8]) +
  # Labels for stacked areas, located at band midpoint
  geom_text_repel(
    data = df1.5a |> filter(group != "Total KM"),
    aes(y = value, group = group,
        label = case_when(year %in% c(2014, 2016, 2020, 2025) ~ value,
                          .default = NA),
        colour = group),
    position = position_stack(vjust = 0.5),
    point.size = NA,
    direction = "y",
    min.segment.length = Inf,
    seed = 1) +
  scale_fill_discrete(palette = unicefcol[c(2, 4, 6)]) +
  scale_colour_discrete(
    palette = c("darkblue", "darkgreen", "darkred"),
    guide = "none"
  ) +
  scale_x_continuous(breaks = breaks_width(1)) +
  scale_y_continuous(
    limits = c(0, 15000),
    breaks = breaks_width(2500)
  ) + 
  labs(fill = "Sex:", y = "Killing and Maiming Cases") +
  theme_hc(base_family = "Noto Sans") + 
  theme(axis.title.x = element_blank())

print(p1.5a)

# Figure 1.5b ----
# Title: Verified grave violations of killing and maiming, recruitment and use by armed groups, abduction and sexual violence, 2006–2025
#        Recruitment and use by armed groups
# Data:  outputs/CONFIDENTIAL MRM Dataset.xlsx, sheet "4.2 RU 2005-2025 sex disaggr."
# Code:  SOWC26_make_charts.R (Figure 2.1)
out1.5b <- read_xlsx(datafile, sheet = "4.2 RU 2005-2025 sex disaggr.", range = "E3:I23")

df1.5b <- out1.5b |> 
  pivot_longer(cols = 2:5, names_to = "group", values_to = "value") |> 
  rename(year = 1)

# Years to label: first, turning points and last
yrs_tot1.5b   <- c(2006, 2007, 2010, 2017, 2021, 2025)  # total line
yrs_stack1.5b <- c(2010, 2017, 2021, 2025)              # bands by sex

p1.5b <- df1.5b |> 
  ggplot(aes(x = year)) +
  geom_line(data = df1.5b |> filter(str_detect(group, "Total")),
            aes(y = value),
            linewidth = 1,
            colour = unicefcol[8]) + 
  geom_point(
    data = df1.5b |> filter(str_detect(group, "Total"),
                            year %in% yrs_tot1.5b),
    aes(y = value),
    size = 3,
    colour = unicefcol[8]
  ) +
  geom_area(data = df1.5b |> filter(!str_detect(group, "Total")),
            aes(y = value, fill = group), alpha = 0.3) + 
  # Labels for totals top line
  geom_text(
    data = df1.5b |> filter(str_detect(group, "Total")),
    aes(y = value,
        label = case_when(year %in% yrs_tot1.5b ~ value,
                          .default = NA)),
    vjust = -1,
    colour = unicefcol[8]) +
  # Labels for stacked areas, located at band midpoint
  geom_text_repel(
    data = df1.5b |> filter(!str_detect(group, "Total")),
    aes(y = value, group = group,
        label = case_when(year %in% yrs_stack1.5b ~ value,
                          .default = NA),
        colour = group),
    position = position_stack(vjust = 0.5),
    point.size = NA,
    direction = "y",
    min.segment.length = Inf,
    seed = 1) +
  scale_fill_discrete(palette = unicefcol[c(2, 4, 6)]) +
  scale_colour_discrete(
    palette = c("darkblue", "darkgreen", "darkred"),
    guide = "none"
  ) +
  scale_x_continuous(breaks = breaks_width(1)) +
  scale_y_continuous(
    limits = c(0, 12500),
    breaks = breaks_width(2500)
  ) + 
  labs(fill = "Sex:", y = "Recruitment and Use Cases") +
  theme_hc(base_family = "Noto Sans") + 
  theme(axis.title.x = element_blank())

print(p1.5b)

# Figure 1.5c ----
# Title: Verified grave violations of killing and maiming, recruitment and use by armed groups, abduction and sexual violence, 2006–2025
#        Abduction
# Data:  outputs/CONFIDENTIAL MRM Dataset.xlsx, sheet "6.2 ABD 2005-2025 sex disaggr."
# Code:  SOWC26_make_charts.R (Figure 4.1)
out1.5c <- read_xlsx(datafile, sheet = "6.2 ABD 2005-2025 sex disaggr.", range = "E5:I25")

df1.5c <- out1.5c |> 
  pivot_longer(cols = 2:5, names_to = "group", values_to = "value") |> 
  rename(year = 1)

# Years to label: first, turning points and last
yrs_tot1.5c   <- c(2006, 2007, 2014, 2016, 2020, 2025)  # total line
yrs_stack1.5c <- c(2014, 2016, 2020, 2025)              # bands by sex

p1.5c <- df1.5c |> 
  ggplot(aes(x = year)) +
  geom_line(data = df1.5c |> filter(str_detect(group, "Total")),
            aes(y = value),
            linewidth = 1,
            colour = unicefcol[8]) + 
  geom_point(
    data = df1.5c |> filter(str_detect(group, "Total"),
                            year %in% yrs_tot1.5c),
    aes(y = value),
    size = 3,
    colour = unicefcol[8]
  ) +
  geom_area(data = df1.5c |> filter(!str_detect(group, "Total")),
            aes(y = value, fill = group), alpha = 0.3) + 
  # Labels for totals top line
  geom_text(
    data = df1.5c |> filter(str_detect(group, "Total")),
    aes(y = value,
        label = case_when(year %in% yrs_tot1.5c ~ value,
                          .default = NA)),
    vjust = -1,
    colour = unicefcol[8]) +
  # Labels for stacked areas, located at band midpoint
  geom_text_repel(
    data = df1.5c |> filter(!str_detect(group, "Total")),
    aes(y = value, group = group,
        label = case_when(year %in% yrs_stack1.5c ~ value,
                          .default = NA),
        colour = group),
    position = position_stack(vjust = 0.5),
    point.size = NA,
    direction = "y",
    min.segment.length = Inf,
    seed = 1) +
  scale_fill_discrete(palette = unicefcol[c(2, 4, 6)]) +
  scale_colour_discrete(
    palette = c("darkblue", "darkgreen", "darkred"),
    guide = "none"
  ) +
  scale_x_continuous(breaks = breaks_width(1)) +
  scale_y_continuous(
    limits = c(0, 6000),
    breaks = breaks_width(1000)
  ) + 
  labs(fill = "Sex:", y = "Abduction Cases") +
  theme_hc(base_family = "Noto Sans") + 
  theme(axis.title.x = element_blank())

print(p1.5c)

# Figure 1.5d ----
# Title: Verified grave violations of killing and maiming, recruitment and use by armed groups, abduction and sexual violence, 2006–2025
#        Sexual violence
# Data:  outputs/CONFIDENTIAL MRM Dataset.xlsx, sheet "5.2 SV 2005-2025 sex disaggr."
# Code:  SOWC26_make_charts.R (Figure 3.1)
out1.5d <- read_xlsx(datafile, sheet = "5.2 SV 2005-2025 sex disaggr.", range = "E5:I25")

df1.5d <- out1.5d |> 
  pivot_longer(cols = 2:5, names_to = "group", values_to = "value") |> 
  rename(year = 1)

# Years to label: first, turning points and last
yrs_tot1.5d   <- c(2006, 2008, 2013, 2020, 2024, 2025)  # total line
yrs_stack1.5d <- c(2013, 2020, 2024, 2025)              # bands by sex

p1.5d <- df1.5d |> 
  ggplot(aes(x = year)) +
  geom_line(data = df1.5d |> filter(str_detect(group, "Total")),
            aes(y = value),
            linewidth = 1,
            colour = unicefcol[8]) + 
  geom_point(
    data = df1.5d |> filter(str_detect(group, "Total"),
                            year %in% yrs_tot1.5d),
    aes(y = value),
    size = 3,
    colour = unicefcol[8]
  ) +
  geom_area(data = df1.5d |> filter(!str_detect(group, "Total")),
            aes(y = value, fill = group), alpha = 0.3) + 
  # Labels for totals top line
  geom_text(
    data = df1.5d |> filter(str_detect(group, "Total")),
    aes(y = value,
        label = case_when(year %in% yrs_tot1.5d ~ value,
                          .default = NA)),
    vjust = -1,
    colour = unicefcol[8]) +
  # Labels for stacked areas, located at band midpoint
  geom_text_repel(
    data = df1.5d |> filter(!str_detect(group, "Total")),
    aes(y = value, group = group,
        label = case_when(year %in% yrs_stack1.5d ~ value,
                          .default = NA),
        colour = group),
    position = position_stack(vjust = 0.5),
    point.size = NA,
    direction = "y",
    min.segment.length = Inf,
    seed = 1) +
  scale_fill_discrete(palette = unicefcol[c(2, 4, 6)]) +
  scale_colour_discrete(
    palette = c("darkblue", "darkgreen", "darkred"),
    guide = "none"
  ) +
  scale_x_continuous(breaks = breaks_width(1)) +
  scale_y_continuous(
    limits = c(0, 4500),
    breaks = breaks_width(1000)
  ) + 
  labs(fill = "Sex:", y = "Sexual Violence Cases") +
  theme_hc(base_family = "Noto Sans") + 
  theme(axis.title.x = element_blank())

print(p1.5d)

# Figure 1.6 ====
# Verified grave violations against children in conflict by perpetrator, 2006-2025


# One colour per perpetrator, same in all charts 
pal_perp <- c("State actors"     = unicefcol[1],
              "Non-State actors" = unicefcol[2],
              "Joint State-NSAG" = unicefcol[3],
              "Unattributed"     = unicefcol[4],
              "Others"           = unicefcol[5],
              "Unspecified"      = unicefcol[6])

# Categories with stronger colour in all charts
strong_perp <- c("State actors", "Non-State actors")


# Figure 1.6a ----
# Title: Verified grave violations against children in conflict by perpetrator, 2006–2025
#        All violations
# Data:  outputs/CONFIDENTIAL MRM Dataset.xlsx, sheet "1.2 GV 2005-2025 Perpetrators"
# Code:  SOWC26_make_charts.R (Figure 7.1)
out1.6a <- read_xlsx(datafile, sheet = "1.2 GV 2005-2025 Perpetrators", range = "B3:I23")

df1.6a <- out1.6a |> 
  pivot_longer(cols = 2:8, names_to = "group", values_to = "value") |> 
  rename(year = 1) |> 
  mutate(group = str_trim(group),               # remove trailing spaces
         group = if_else(str_detect(group, "TOTAL"), "Total", group),  # "TOTAL 6 VIOLATIONS" -> "Total"
         value = replace_na(value, 0))          # empty cells = 0, so the area is not cut off

# Perpetrator categories, in Excel order
cats1.6a <- df1.6a |> filter(!str_detect(group, "Total")) |> distinct(group) |> pull(group)

# Category to highlight 
top1.6a <- "State actors"
stopifnot(top1.6a %in% cats1.6a)                

df1.6a <- df1.6a |> 
  mutate(highlight = if_else(group %in% strong_perp, "top", "other"),
         group = factor(group, levels = c(cats1.6a, setdiff(unique(group), cats1.6a))))

# Same colour per perpetrator in all charts
pal1.6a <- pal_perp

# Years to label: first, turning points and last
yrs_tot1.6a   <- c(2006, 2008, 2010, 2014, 2021, 2025)  # total line
yrs_stack1.6a <- c(2010, 2014, 2021, 2025)              # highlighted band

p1.6a <- df1.6a |> 
  ggplot(aes(x = year)) +
  geom_line(data = df1.6a |> filter(str_detect(group, "Total")),
            aes(y = value),
            linewidth = 1,
            colour = unicefcol[8]) + 
  geom_point(
    data = df1.6a |> filter(str_detect(group, "Total"),
                            year %in% yrs_tot1.6a),
    aes(y = value),
    size = 3,
    colour = unicefcol[8]
  ) +
  # Stacked areas in Excel order, bottom to top
  geom_area(data = df1.6a |> filter(!str_detect(group, "Total")),
            aes(y = value, fill = group, alpha = highlight),
            position = position_stack(reverse = TRUE)) + 
  # Labels for totals top line
  geom_text(
    data = df1.6a |> filter(str_detect(group, "Total")),
    aes(y = value,
        label = case_when(year %in% yrs_tot1.6a ~ value,
                          .default = NA)),
    vjust = -1,
    colour = unicefcol[8]) +
  # Labels only for the highlighted band, at band midpoint
  geom_text_repel(
    data = df1.6a |> filter(!str_detect(group, "Total")),
    aes(y = value, group = group,
        label = case_when(group == top1.6a & year %in% yrs_stack1.6a ~ value,
                          .default = NA)),
    colour = "grey10",
    position = position_stack(vjust = 0.5, reverse = TRUE),
    point.size = NA,
    direction = "y",
    min.segment.length = Inf,
    seed = 1) +
  scale_fill_manual(values = pal1.6a) +
  scale_alpha_manual(values = c(top = 0.9, other = 0.25), guide = "none") +
  # Legend shows the same transparency as the areas
  guides(fill = guide_legend(
    override.aes = list(alpha = if_else(cats1.6a %in% strong_perp, 0.9, 0.25))
  )) +
  scale_x_continuous(breaks = breaks_width(1)) +
  scale_y_continuous(
    limits = c(0, 50000),
    breaks = breaks_width(10000)
  ) + 
  labs(fill = "Perpetrator:", y = "Total violations") +
  theme_hc(base_family = "Noto Sans") + 
  theme(axis.title.x = element_blank())

print(p1.6a)

# Figure 1.6b ----
# Title: Verified grave violations against children in conflict by perpetrator, 2006–2025
#        Killing and maiming
# Data:  outputs/CONFIDENTIAL MRM Dataset.xlsx, sheet "3.3 KM 2005-2025 by perpetrator"
# Code:  SOWC26_make_charts.R (Figure 1.3)
out1.6b <- read_xlsx(datafile, sheet = "3.3 KM 2005-2025 by perpetrator", range = "E3:L23")

df1.6b <- out1.6b |> 
  pivot_longer(cols = 2:8, names_to = "group", values_to = "value") |> 
  rename(year = 1) |> 
  mutate(group = str_trim(group),               # remove trailing spaces ("Unattributed ")
         value = replace_na(value, 0))          # empty cells = 0, so the area is not cut off

# Perpetrator categories, in Excel order
cats1.6b <- df1.6b |> filter(!str_detect(group, "Total")) |> distinct(group) |> pull(group)

# Category to highlight 
top1.6b <- "State actors"
stopifnot(top1.6b %in% cats1.6b)                  # stops if the name does not match

df1.6b <- df1.6b |> 
  mutate(highlight = if_else(group %in% strong_perp, "top", "other"),
         group = factor(group, levels = c(cats1.6b, setdiff(unique(group), cats1.6b))))

# Same colour per perpetrator in all charts
pal1.6b <- pal_perp

# Years to label 
yrs_tot1.6b   <- c(2006, 2009, 2014, 2016, 2020, 2025)  # total line
yrs_stack1.6b <- c(2014, 2016, 2020, 2025)              # highlighted band

p1.6b <- df1.6b |> 
  ggplot(aes(x = year)) +
  geom_line(data = df1.6b |> filter(str_detect(group, "Total")),
            aes(y = value),
            linewidth = 1,
            colour = unicefcol[8]) + 
  geom_point(
    data = df1.6b |> filter(str_detect(group, "Total"),
                            year %in% yrs_tot1.6b),
    aes(y = value),
    size = 3,
    colour = unicefcol[8]
  ) +
  # Stacked areas in Excel order, bottom to top
  geom_area(data = df1.6b |> filter(!str_detect(group, "Total")),
            aes(y = value, fill = group, alpha = highlight),
            position = position_stack(reverse = TRUE)) + 
  # Labels for totals top line
  geom_text(
    data = df1.6b |> filter(str_detect(group, "Total")),
    aes(y = value,
        label = case_when(year %in% yrs_tot1.6b ~ value,
                          .default = NA)),
    vjust = -1,
    colour = unicefcol[8]) +
  # Labels only for the highlighted band, at band midpoint
  geom_text_repel(
    data = df1.6b |> filter(!str_detect(group, "Total")),
    aes(y = value, group = group,
        label = case_when(group == top1.6b & year %in% yrs_stack1.6b ~ value,
                          .default = NA)),
    colour = "grey10",
    position = position_stack(vjust = 0.5, reverse = TRUE),
    point.size = NA,
    direction = "y",
    min.segment.length = Inf,
    seed = 1) +
  scale_fill_manual(values = pal1.6b) +
  scale_alpha_manual(values = c(top = 0.9, other = 0.25), guide = "none") +
  # Legend shows the same transparency as the areas
  guides(fill = guide_legend(
    override.aes = list(alpha = if_else(cats1.6b %in% strong_perp, 0.9, 0.25))
  )) +
  scale_x_continuous(breaks = breaks_width(1)) +
  scale_y_continuous(
    limits = c(0, 15000),
    breaks = breaks_width(2500)
  ) + 
  labs(fill = "Perpetrator:", y = "Killing and Maiming Cases") +
  theme_hc(base_family = "Noto Sans") + 
  theme(axis.title.x = element_blank())

print(p1.6b)

# Figure 1.6c ----
# Title: Verified grave violations against children in conflict by perpetrator, 2006–2025
#        Recruitment and use of children by armed groups
# Data:  outputs/CONFIDENTIAL MRM Dataset.xlsx, sheet "4.3 RU 2005-2025 by perpetrator"
# Code:  SOWC26_make_charts.R (Figure 2.2)
out1.6c <- read_xlsx(datafile, sheet = "4.3 RU 2005-2025 by perpetrator", range = "E4:L24")

df1.6c <- out1.6c |> 
  pivot_longer(cols = 2:8, names_to = "group", values_to = "value") |> 
  rename(year = 1) |> 
  mutate(group = str_trim(group),               # remove trailing spaces
         value = replace_na(value, 0))          # empty cells = 0, so the area is not cut off

# Perpetrator categories, in Excel order
cats1.6c <- df1.6c |> filter(!str_detect(group, "Total")) |> distinct(group) |> pull(group)

# Category to highlight 
top1.6c <- "Non-State actors"
stopifnot(top1.6c %in% cats1.6c)                  # stops if the name does not match

df1.6c <- df1.6c |> 
  mutate(highlight = if_else(group %in% strong_perp, "top", "other"),
         group = factor(group, levels = c(cats1.6c, setdiff(unique(group), cats1.6c))))

# Same colour per perpetrator in all charts
pal1.6c <- pal_perp

# Years to label 
yrs_tot1.6c   <- c(2006, 2007, 2010, 2017, 2021, 2025)  # total line
yrs_stack1.6c <- c(2010, 2017, 2021, 2025)           # highlighted band

p1.6c <- df1.6c |> 
  ggplot(aes(x = year)) +
  geom_line(data = df1.6c |> filter(str_detect(group, "Total")),
            aes(y = value),
            linewidth = 1,
            colour = unicefcol[8]) + 
  geom_point(
    data = df1.6c |> filter(str_detect(group, "Total"),
                            year %in% yrs_tot1.6c),
    aes(y = value),
    size = 3,
    colour = unicefcol[8]
  ) +
  # Stacked areas in Excel order, bottom to top
  geom_area(data = df1.6c |> filter(!str_detect(group, "Total")),
            aes(y = value, fill = group, alpha = highlight),
            position = position_stack(reverse = TRUE)) + 
  # Labels for totals top line
  geom_text(
    data = df1.6c |> filter(str_detect(group, "Total")),
    aes(y = value,
        label = case_when(year %in% yrs_tot1.6c ~ value,
                          .default = NA)),
    vjust = -1,
    colour = unicefcol[8]) +
  # Labels only for the highlighted band, at band midpoint
  geom_text_repel(
    data = df1.6c |> filter(!str_detect(group, "Total")),
    aes(y = value, group = group,
        label = case_when(group == top1.6c & year %in% yrs_stack1.6c ~ value,
                          .default = NA)),
    colour = "grey10",
    position = position_stack(vjust = 0.5, reverse = TRUE),
    point.size = NA,
    direction = "y",
    min.segment.length = Inf,
    seed = 1) +
  scale_fill_manual(values = pal1.6c) +
  scale_alpha_manual(values = c(top = 0.9, other = 0.25), guide = "none") +
  # Legend shows the same transparency as the areas
  guides(fill = guide_legend(
    override.aes = list(alpha = if_else(cats1.6c %in% strong_perp, 0.9, 0.25))
  )) +
  scale_x_continuous(breaks = breaks_width(1)) +
  scale_y_continuous(
    limits = c(0, 12500),
    breaks = breaks_width(2500)
  ) + 
  labs(fill = "Perpetrator:", y = "Recruitment and Use Cases") +
  theme_hc(base_family = "Noto Sans") + 
  theme(axis.title.x = element_blank())

print(p1.6c)

# Figure 1.6d ----
# Title: Verified grave violations against children in conflict by perpetrator, 2006–2025
#        Abduction
# Data:  outputs/CONFIDENTIAL MRM Dataset.xlsx, sheet "6.3 ABD 2005-2025 by perpetrato"
# Code:  SOWC26_make_charts.R (Figure 4.2)
out1.6d <- read_xlsx(datafile, sheet = "6.3 ABD 2005-2025 by perpetrato", range = "E4:L24")

df1.6d <- out1.6d |> 
  pivot_longer(cols = 2:8, names_to = "group", values_to = "value") |> 
  rename(year = 1) |> 
  mutate(group = str_trim(group),               # remove trailing spaces
         value = replace_na(value, 0))          # empty cells = 0, so the area is not cut off

# Perpetrator categories, in Excel order
cats1.6d <- df1.6d |> filter(!str_detect(group, "Total")) |> distinct(group) |> pull(group)

# Category to highlight
top1.6d <- "Non-State actors"
stopifnot(top1.6d %in% cats1.6d)                  

df1.6d <- df1.6d |> 
  mutate(highlight = if_else(group %in% strong_perp, "top", "other"),
         group = factor(group, levels = c(cats1.6d, setdiff(unique(group), cats1.6d))))

# Same colour per perpetrator in all charts
pal1.6d <- pal_perp

# Years to label 
yrs_tot1.6d   <- c(2006, 2007, 2014, 2016, 2020, 2025)  # total line
yrs_stack1.6d <- c(2014, 2016, 2020, 2025)              # highlighted band

p1.6d <- df1.6d |> 
  ggplot(aes(x = year)) +
  geom_line(data = df1.6d |> filter(str_detect(group, "Total")),
            aes(y = value),
            linewidth = 1,
            colour = unicefcol[8]) + 
  geom_point(
    data = df1.6d |> filter(str_detect(group, "Total"),
                            year %in% yrs_tot1.6d),
    aes(y = value),
    size = 3,
    colour = unicefcol[8]
  ) +
  # Stacked areas in Excel order, bottom to top
  geom_area(data = df1.6d |> filter(!str_detect(group, "Total")),
            aes(y = value, fill = group, alpha = highlight),
            position = position_stack(reverse = TRUE)) + 
  # Labels for totals top line
  geom_text(
    data = df1.6d |> filter(str_detect(group, "Total")),
    aes(y = value,
        label = case_when(year %in% yrs_tot1.6d ~ value,
                          .default = NA)),
    vjust = -1,
    colour = unicefcol[8]) +
  # Labels only for the highlighted band, at band midpoint
  geom_text_repel(
    data = df1.6d |> filter(!str_detect(group, "Total")),
    aes(y = value, group = group,
        label = case_when(group == top1.6d & year %in% yrs_stack1.6d ~ value,
                          .default = NA)),
    colour = "grey10",
    position = position_stack(vjust = 0.5, reverse = TRUE),
    point.size = NA,
    direction = "y",
    min.segment.length = Inf,
    seed = 1) +
  scale_fill_manual(values = pal1.6d) +
  scale_alpha_manual(values = c(top = 0.9, other = 0.25), guide = "none") +
  # Legend shows the same transparency as the areas
  guides(fill = guide_legend(
    override.aes = list(alpha = if_else(cats1.6d %in% strong_perp, 0.9, 0.25))
  )) +
  scale_x_continuous(breaks = breaks_width(1)) +
  scale_y_continuous(
    limits = c(0, 6000),
    breaks = breaks_width(1000)
  ) + 
  labs(fill = "Perpetrator:", y = "Abduction Cases") +
  theme_hc(base_family = "Noto Sans") + 
  theme(axis.title.x = element_blank())

print(p1.6d)

# Figure 1.6e ----
# Title: Verified grave violations against children in conflict by perpetrator, 2006–2025
#        Sexual violence against children
# Data:  outputs/CONFIDENTIAL MRM Dataset.xlsx, sheet "5.3 SV 2005-2025 by perpetrator"
# Code:  SOWC26_make_charts.R (Figure 3.2)
out1.6e <- read_xlsx(datafile, sheet = "5.3 SV 2005-2025 by perpetrator", range = "E4:L24")

df1.6e <- out1.6e |> 
  pivot_longer(cols = 2:8, names_to = "group", values_to = "value") |> 
  rename(year = 1) |> 
  mutate(group = str_trim(group),               # remove trailing spaces
         value = replace_na(value, 0))          # empty cells = 0, so the area is not cut off

# Perpetrator categories, in Excel order
cats1.6e <- df1.6e |> filter(!str_detect(group, "Total")) |> distinct(group) |> pull(group)

# Category to highlight 
top1.6e <- "Non-State actors"
stopifnot(top1.6e %in% cats1.6e)                  

df1.6e <- df1.6e |> 
  mutate(highlight = if_else(group %in% strong_perp, "top", "other"),
         group = factor(group, levels = c(cats1.6e, setdiff(unique(group), cats1.6e))))

# Same colour per perpetrator in all charts
pal1.6e <- pal_perp

# Years to label 
yrs_tot1.6e   <- c(2006, 2008, 2013, 2020, 2024, 2025)  # total line
yrs_stack1.6e <- c(2013, 2020, 2024, 2025)              # highlighted band

p1.6e <- df1.6e |> 
  ggplot(aes(x = year)) +
  geom_line(data = df1.6e |> filter(str_detect(group, "Total")),
            aes(y = value),
            linewidth = 1,
            colour = unicefcol[8]) + 
  geom_point(
    data = df1.6e |> filter(str_detect(group, "Total"),
                            year %in% yrs_tot1.6e),
    aes(y = value),
    size = 3,
    colour = unicefcol[8]
  ) +
  # Stacked areas in Excel order, bottom to top
  geom_area(data = df1.6e |> filter(!str_detect(group, "Total")),
            aes(y = value, fill = group, alpha = highlight),
            position = position_stack(reverse = TRUE)) + 
  # Labels for totals top line
  geom_text(
    data = df1.6e |> filter(str_detect(group, "Total")),
    aes(y = value,
        label = case_when(year %in% yrs_tot1.6e ~ value,
                          .default = NA)),
    vjust = -1,
    colour = unicefcol[8]) +
  # Labels only for the highlighted band, at band midpoint
  geom_text_repel(
    data = df1.6e |> filter(!str_detect(group, "Total")),
    aes(y = value, group = group,
        label = case_when(group == top1.6e & year %in% yrs_stack1.6e ~ value,
                          .default = NA)),
    colour = "grey10",
    position = position_stack(vjust = 0.5, reverse = TRUE),
    point.size = NA,
    direction = "y",
    min.segment.length = Inf,
    seed = 1) +
  scale_fill_manual(values = pal1.6e) +
  scale_alpha_manual(values = c(top = 0.9, other = 0.25), guide = "none") +
  # Legend shows the same transparency as the areas
  guides(fill = guide_legend(
    override.aes = list(alpha = if_else(cats1.6e %in% strong_perp, 0.9, 0.25))
  )) +
  scale_x_continuous(breaks = breaks_width(1)) +
  scale_y_continuous(
    limits = c(0, 4500),
    breaks = breaks_width(1000)
  ) + 
  labs(fill = "Perpetrator:", y = "Sexual Violence Cases") +
  theme_hc(base_family = "Noto Sans") + 
  theme(axis.title.x = element_blank())

print(p1.6e)

# Figure 1.6f ----
# Title: Verified grave violations against children in conflict by perpetrator, 2006–2025
#        Attacks on schools and hospitals
# Data:  outputs/CONFIDENTIAL MRM Dataset.xlsx, sheet "7.2 ASH 2005-2025 by perpetrat"
# Code:  SOWC26_make_charts.R (Figure 5.1)
out1.6f <- read_xlsx(datafile, sheet = "7.2 ASH 2005-2025 by perpetrat", range = "E4:L24")

df1.6f <- out1.6f |> 
  pivot_longer(cols = 2:8, names_to = "group", values_to = "value") |> 
  rename(year = 1) |> 
  mutate(group = str_trim(group),               # remove trailing spaces
         value = replace_na(value, 0))          # empty cells = 0, so the area is not cut off

# Perpetrator categories, in Excel order
cats1.6f <- df1.6f |> filter(!str_detect(group, "Total")) |> distinct(group) |> pull(group)

# Category to highlight 
top1.6f <- "State actors"
stopifnot(top1.6f %in% cats1.6f)                  

df1.6f <- df1.6f |> 
  mutate(highlight = if_else(group %in% strong_perp, "top", "other"),
         group = factor(group, levels = c(cats1.6f, setdiff(unique(group), cats1.6f))))

# Same colour per perpetrator in all charts
pal1.6f <- pal_perp

# Years to label: first, turning points and last
yrs_tot1.6f   <- c(2006, 2011, 2015, 2020, 2022, 2025)  # total line
yrs_stack1.6f <- c(2015, 2020, 2022, 2025)              # highlighted band

p1.6f <- df1.6f |> 
  ggplot(aes(x = year)) +
  geom_line(data = df1.6f |> filter(str_detect(group, "Total")),
            aes(y = value),
            linewidth = 1,
            colour = unicefcol[8]) + 
  geom_point(
    data = df1.6f |> filter(str_detect(group, "Total"),
                            year %in% yrs_tot1.6f),
    aes(y = value),
    size = 3,
    colour = unicefcol[8]
  ) +
  # Stacked areas in Excel order, bottom to top
  geom_area(data = df1.6f |> filter(!str_detect(group, "Total")),
            aes(y = value, fill = group, alpha = highlight),
            position = position_stack(reverse = TRUE)) + 
  # Labels for totals top line
  geom_text(
    data = df1.6f |> filter(str_detect(group, "Total")),
    aes(y = value,
        label = case_when(year %in% yrs_tot1.6f ~ value,
                          .default = NA)),
    vjust = -1,
    colour = unicefcol[8]) +
  # Labels only for the highlighted band, at band midpoint
  geom_text_repel(
    data = df1.6f |> filter(!str_detect(group, "Total")),
    aes(y = value, group = group,
        label = case_when(group == top1.6f & year %in% yrs_stack1.6f ~ value,
                          .default = NA)),
    colour = "grey10",
    position = position_stack(vjust = 0.5, reverse = TRUE),
    point.size = NA,
    direction = "y",
    min.segment.length = Inf,
    seed = 1) +
  scale_fill_manual(values = pal1.6f) +
  scale_alpha_manual(values = c(top = 0.9, other = 0.25), guide = "none") +
  # Legend shows the same transparency as the areas
  guides(fill = guide_legend(
    override.aes = list(alpha = if_else(cats1.6f %in% strong_perp, 0.9, 0.25))
  )) +
  scale_x_continuous(breaks = breaks_width(1)) +
  scale_y_continuous(
    limits = c(0, 3000),
    breaks = breaks_width(500)
  ) + 
  labs(fill = "Perpetrator:", y = "Attacks on Schools and Hospitals") +
  theme_hc(base_family = "Noto Sans") + 
  theme(axis.title.x = element_blank())

print(p1.6f)

# Figure 1.6g ----
# Title: Verified grave violations against children in conflict by perpetrator, 2006–2025
#        Denial of humanitarian aid
# Data:  outputs/CONFIDENTIAL MRM Dataset.xlsx, sheet "8.2 DHA 2005-2025 by perpetrat"
# Code:  SOWC26_make_charts.R (Figure 6.1)
out1.6g <- read_xlsx(datafile, sheet = "8.2 DHA 2005-2025 by perpetrat", range = "E4:L24")

df1.6g <- out1.6g |> 
  pivot_longer(cols = 2:8, names_to = "group", values_to = "value") |> 
  rename(year = 1) |> 
  mutate(group = str_trim(group),               # remove trailing spaces
         value = replace_na(value, 0))          # empty cells = 0, so the area is not cut off

# Perpetrator categories, in Excel order
cats1.6g <- df1.6g |> filter(!str_detect(group, "Total")) |> distinct(group) |> pull(group)

# Category to highlight 
top1.6g <- "State actors"
stopifnot(top1.6g %in% cats1.6g)                 

df1.6g <- df1.6g |> 
  mutate(highlight = if_else(group %in% strong_perp, "top", "other"),
         group = factor(group, levels = c(cats1.6g, setdiff(unique(group), cats1.6g))))

# Same colour per perpetrator in all charts
pal1.6g <- pal_perp

# Years to label: first, turning points and last
yrs_tot1.6g   <- c(2006, 2008, 2017, 2019, 2022, 2025)  # total line
yrs_stack1.6g <- c(2017, 2019, 2022, 2025)              # highlighted band

p1.6g <- df1.6g |> 
  ggplot(aes(x = year)) +
  geom_line(data = df1.6g |> filter(str_detect(group, "Total")),
            aes(y = value),
            linewidth = 1,
            colour = unicefcol[8]) + 
  geom_point(
    data = df1.6g |> filter(str_detect(group, "Total"),
                            year %in% yrs_tot1.6g),
    aes(y = value),
    size = 3,
    colour = unicefcol[8]
  ) +
  # Stacked areas in Excel order, bottom to top
  geom_area(data = df1.6g |> filter(!str_detect(group, "Total")),
            aes(y = value, fill = group, alpha = highlight),
            position = position_stack(reverse = TRUE)) + 
  # Labels for totals top line
  geom_text(
    data = df1.6g |> filter(str_detect(group, "Total")),
    aes(y = value,
        label = case_when(year %in% yrs_tot1.6g ~ value,
                          .default = NA)),
    vjust = -1,
    colour = unicefcol[8]) +
  # Labels only for the highlighted band, at band midpoint
  geom_text_repel(
    data = df1.6g |> filter(!str_detect(group, "Total")),
    aes(y = value, group = group,
        label = case_when(group == top1.6g & year %in% yrs_stack1.6g ~ value,
                          .default = NA)),
    colour = "grey10",
    position = position_stack(vjust = 0.5, reverse = TRUE),
    point.size = NA,
    direction = "y",
    min.segment.length = Inf,
    seed = 1) +
  scale_fill_manual(values = pal1.6g) +
  scale_alpha_manual(values = c(top = 0.9, other = 0.25), guide = "none") +
  # Legend shows the same transparency as the areas
  guides(fill = guide_legend(
    override.aes = list(alpha = if_else(cats1.6g %in% strong_perp, 0.9, 0.25))
  )) +
  scale_x_continuous(breaks = breaks_width(1)) +
  scale_y_continuous(
    limits = c(0, 10000),
    breaks = breaks_width(2500)
  ) + 
  labs(fill = "Perpetrator:", y = "Denial of Humanitarian Access") +
  theme_hc(base_family = "Noto Sans") + 
  theme(axis.title.x = element_blank())

print(p1.6g)


################################################################################
# CHAPTER 2 ====

# Figure 2.1 ----
# Title: The largest percentage of children in conflict zones live in cities
#        Children in conflict zones by city, town and rural, 2015–2025
# Data:  data_derived/num_children_in_confl.RData
# Code:  2_calc_country_totals.R ("Children in conflict by urbanicity")
out2.1 <- confl_num_urb_global |> 
  select(year, urbanicity, children_confl_urb, share_degurb)

p2.1 <- confl_num_urb_global |>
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

print(p2.1)


# Figure 2.2 ----
# Title: Proportion of children killed or injured that was caused by explosive weapons
# Data:  UNICEF, Explosive Weapons and Child Casualties in Conflict: Five key facts,
#        September 2026, p. 2 (values typed in from the chart labels)
# Code:  new chart, no earlier code
out2.2 <- tibble(
  year  = 2021:2025,
  share = c(53.68, 56.65, 68.32, 69.19, 72.19)   # % of child casualties caused by explosive weapons
)

p2.2 <- out2.2 |> 
  ggplot(aes(x = year, y = share)) +
  geom_line(linewidth = 1, colour = unicefcol[1]) +
  geom_point(size = 3, colour = unicefcol[1]) +
  geom_text(aes(label = paste0(format(share, nsmall = 2), "%")),
            vjust = -1,
            family = "Noto Sans") +
  scale_y_continuous(
    limits = c(50, 75),
    breaks = breaks_width(5),
    labels = \(x) paste0(x, "%")) +
  labs(y = "Share of child casualties") +
  theme_hc(base_family = "Noto Sans") + 
  theme(axis.title.x = element_blank())

print(p2.2)


# Figure 2.3 ----
# Title: Evolution in categories of explosive weapons that led to United Nations verified incidents of killing and maiming
# Data:  pending: underlying table of UNICEF, Explosive Weapons and Child Casualties
#        in Conflict: Five key facts, September 2026, p. 2
# Code:  pending

################################################################################
# Output to Excel ----
wb <- createWorkbook()

# Chapter 1
addWorksheet(wb, sheetName = "Fig 1.1a")
addWorksheet(wb, sheetName = "Fig 1.1b")
addWorksheet(wb, sheetName = "Fig 1.2a")
addWorksheet(wb, sheetName = "Fig 1.2b")
addWorksheet(wb, sheetName = "Fig 1.3")
addWorksheet(wb, sheetName = "Fig 1.4")
addWorksheet(wb, sheetName = "Fig 1.5a")
addWorksheet(wb, sheetName = "Fig 1.5b")
addWorksheet(wb, sheetName = "Fig 1.5c")
addWorksheet(wb, sheetName = "Fig 1.5d")
addWorksheet(wb, sheetName = "Fig 1.6a")
addWorksheet(wb, sheetName = "Fig 1.6b")
addWorksheet(wb, sheetName = "Fig 1.6c")
addWorksheet(wb, sheetName = "Fig 1.6d")
addWorksheet(wb, sheetName = "Fig 1.6e")
addWorksheet(wb, sheetName = "Fig 1.6f")
addWorksheet(wb, sheetName = "Fig 1.6g")

# Chapter 2
addWorksheet(wb, sheetName = "Fig 2.1")
addWorksheet(wb, sheetName = "Fig 2.2")
addWorksheet(wb, sheetName = "Fig 2.3")

# Titles: figure title in row 1, chart title in row 2
writeData(wb, sheet = "Fig 1.1a", "Figure 1.1: An estimated 194 million more children lived in conflict zones in 2025 than in 2015", startRow = 1)
writeData(wb, sheet = "Fig 1.1a", "Number of the world’s children in conflict zones", startRow = 2)
writeData(wb, sheet = "Fig 1.1b", "Figure 1.1: An estimated 194 million more children lived in conflict zones in 2025 than in 2015", startRow = 1)
writeData(wb, sheet = "Fig 1.1b", "Percentage of world’s children in conflict zones", startRow = 2)
writeData(wb, sheet = "Fig 1.2a", "Figure 1.2: Conflict events and square kilometres consumed, 2015 and 2025", startRow = 1)
writeData(wb, sheet = "Fig 1.2a", "2015: Nearly 19,000 conflict events took up 5.8 million square kilometres", startRow = 2)
writeData(wb, sheet = "Fig 1.2b", "Figure 1.2: Conflict events and square kilometres consumed, 2015 and 2025", startRow = 1)
writeData(wb, sheet = "Fig 1.2b", "2025: Nearly 30,000 events invaded 9.2 million square kilometres", startRow = 2)
writeData(wb, sheet = "Fig 1.3", "Figure 1.3: Children at risk by regions as defined for the Sustainable Development Goals (SDG), 2015–2025", startRow = 1)
writeData(wb, sheet = "Fig 1.4", "Figure 1.4: The number of verified grave violations against children in conflict spiked in 2024", startRow = 1)
writeData(wb, sheet = "Fig 1.5a", "Figure 1.5: Verified grave violations of killing and maiming, recruitment and use by armed groups, abduction and sexual violence, 2006 – 2025", startRow = 1)
writeData(wb, sheet = "Fig 1.5a", "Killing and maiming", startRow = 2)
writeData(wb, sheet = "Fig 1.5b", "Figure 1.5: Verified grave violations of killing and maiming, recruitment and use by armed groups, abduction and sexual violence, 2006 – 2025", startRow = 1)
writeData(wb, sheet = "Fig 1.5b", "Recruitment and use by armed groups", startRow = 2)
writeData(wb, sheet = "Fig 1.5c", "Figure 1.5: Verified grave violations of killing and maiming, recruitment and use by armed groups, abduction and sexual violence, 2006 – 2025", startRow = 1)
writeData(wb, sheet = "Fig 1.5c", "Abduction", startRow = 2)
writeData(wb, sheet = "Fig 1.5d", "Figure 1.5: Verified grave violations of killing and maiming, recruitment and use by armed groups, abduction and sexual violence, 2006 – 2025", startRow = 1)
writeData(wb, sheet = "Fig 1.5d", "Sexual violence", startRow = 2)
writeData(wb, sheet = "Fig 1.6a", "Figure 1.6: Verified grave violations against children in conflict by perpetrator, 2006–2025", startRow = 1)
writeData(wb, sheet = "Fig 1.6a", "All violations", startRow = 2)
writeData(wb, sheet = "Fig 1.6b", "Figure 1.6: Verified grave violations against children in conflict by perpetrator, 2006–2025", startRow = 1)
writeData(wb, sheet = "Fig 1.6b", "Killing and maiming", startRow = 2)
writeData(wb, sheet = "Fig 1.6c", "Figure 1.6: Verified grave violations against children in conflict by perpetrator, 2006–2025", startRow = 1)
writeData(wb, sheet = "Fig 1.6c", "Recruitment and use of children by armed groups", startRow = 2)
writeData(wb, sheet = "Fig 1.6d", "Figure 1.6: Verified grave violations against children in conflict by perpetrator, 2006–2025", startRow = 1)
writeData(wb, sheet = "Fig 1.6d", "Abduction", startRow = 2)
writeData(wb, sheet = "Fig 1.6e", "Figure 1.6: Verified grave violations against children in conflict by perpetrator, 2006–2025", startRow = 1)
writeData(wb, sheet = "Fig 1.6e", "Sexual violence against children", startRow = 2)
writeData(wb, sheet = "Fig 1.6f", "Figure 1.6: Verified grave violations against children in conflict by perpetrator, 2006–2025", startRow = 1)
writeData(wb, sheet = "Fig 1.6f", "Attacks on schools and hospitals", startRow = 2)
writeData(wb, sheet = "Fig 1.6g", "Figure 1.6: Verified grave violations against children in conflict by perpetrator, 2006–2025", startRow = 1)
writeData(wb, sheet = "Fig 1.6g", "Denial of humanitarian aid", startRow = 2)
writeData(wb, sheet = "Fig 2.1", "Figure 2.1: The largest percentage of children in conflict zones live in cities", startRow = 1)
writeData(wb, sheet = "Fig 2.1", "Children in conflict zones by city, town and rural, 2015–2025", startRow = 2)
writeData(wb, sheet = "Fig 2.2", "Figure 2.2: Proportion of children killed or injured that was caused by explosive weapons", startRow = 1)
writeData(wb, sheet = "Fig 2.3", "Figure 2.3: Evolution in categories of explosive weapons that led to United Nations verified incidents of killing and maiming", startRow = 1)

# Data
writeData(wb, sheet = "Fig 1.1a", out1.1a, startRow = 3)
writeData(wb, sheet = "Fig 1.1b", out1.1b, startRow = 3)
writeData(wb, sheet = "Fig 1.2a", out1.2a, startRow = 3)
writeData(wb, sheet = "Fig 1.2a", "By country", startRow = 6)
writeData(wb, sheet = "Fig 1.2a", out1.2a_countries, startRow = 7)
writeData(wb, sheet = "Fig 1.2b", out1.2b, startRow = 3)
writeData(wb, sheet = "Fig 1.2b", "By country", startRow = 6)
writeData(wb, sheet = "Fig 1.2b", out1.2b_countries, startRow = 7)
writeData(wb, sheet = "Fig 1.3", out1.3, startRow = 3)
writeData(wb, sheet = "Fig 1.4", out1.4, startRow = 3)
writeData(wb, sheet = "Fig 1.5a", out1.5a, startRow = 3)
writeData(wb, sheet = "Fig 1.5b", out1.5b, startRow = 3)
writeData(wb, sheet = "Fig 1.5c", out1.5c, startRow = 3)
writeData(wb, sheet = "Fig 1.5d", out1.5d, startRow = 3)
writeData(wb, sheet = "Fig 1.6a", out1.6a, startRow = 3)
writeData(wb, sheet = "Fig 1.6b", out1.6b, startRow = 3)
writeData(wb, sheet = "Fig 1.6c", out1.6c, startRow = 3)
writeData(wb, sheet = "Fig 1.6d", out1.6d, startRow = 3)
writeData(wb, sheet = "Fig 1.6e", out1.6e, startRow = 3)
writeData(wb, sheet = "Fig 1.6f", out1.6f, startRow = 3)
writeData(wb, sheet = "Fig 1.6g", out1.6g, startRow = 3)
writeData(wb, sheet = "Fig 2.1", out2.1, startRow = 3)
writeData(wb, sheet = "Fig 2.2", out2.2, startRow = 3)
writeData(wb, sheet = "Fig 2.3", "Chart pending", startRow = 3)

# Charts. print() draws each chart before insertPlot() copies it into the sheet.
print(p1.1a); insertPlot(wb, sheet = "Fig 1.1a", startRow = 3, startCol = 4, width = 10, height = 5)
print(p1.1b); insertPlot(wb, sheet = "Fig 1.1b", startRow = 3, startCol = 4, width = 10, height = 5)
print(p1.2a); insertPlot(wb, sheet = "Fig 1.2a", startRow = 3, startCol = 8, width = 10, height = 5)
print(p1.2b); insertPlot(wb, sheet = "Fig 1.2b", startRow = 3, startCol = 8, width = 10, height = 5)
print(p1.3); insertPlot(wb, sheet = "Fig 1.3", startRow = 3, startCol = 11, width = 10, height = 5)
print(p1.4); insertPlot(wb, sheet = "Fig 1.4", startRow = 3, startCol = 6, width = 10, height = 5)
print(p1.5a); insertPlot(wb, sheet = "Fig 1.5a", startRow = 3, startCol = 6, width = 10, height = 5)
print(p1.5b); insertPlot(wb, sheet = "Fig 1.5b", startRow = 3, startCol = 7, width = 10, height = 5)
print(p1.5c); insertPlot(wb, sheet = "Fig 1.5c", startRow = 3, startCol = 7, width = 10, height = 5)
print(p1.5d); insertPlot(wb, sheet = "Fig 1.5d", startRow = 3, startCol = 7, width = 10, height = 5)
print(p1.6a); insertPlot(wb, sheet = "Fig 1.6a", startRow = 3, startCol = 10, width = 10, height = 5)
print(p1.6b); insertPlot(wb, sheet = "Fig 1.6b", startRow = 3, startCol = 10, width = 10, height = 5)
print(p1.6c); insertPlot(wb, sheet = "Fig 1.6c", startRow = 3, startCol = 10, width = 10, height = 5)
print(p1.6d); insertPlot(wb, sheet = "Fig 1.6d", startRow = 3, startCol = 10, width = 10, height = 5)
print(p1.6e); insertPlot(wb, sheet = "Fig 1.6e", startRow = 3, startCol = 10, width = 10, height = 5)
print(p1.6f); insertPlot(wb, sheet = "Fig 1.6f", startRow = 3, startCol = 10, width = 10, height = 5)
print(p1.6g); insertPlot(wb, sheet = "Fig 1.6g", startRow = 3, startCol = 10, width = 10, height = 5)
print(p2.1); insertPlot(wb, sheet = "Fig 2.1", startRow = 3, startCol = 6, width = 10, height = 5)
print(p2.2); insertPlot(wb, sheet = "Fig 2.2", startRow = 3, startCol = 4, width = 10, height = 5)


saveWorkbook(wb, here("outputs", "SOWC 2026 Charts Data.xlsx"), overwrite = TRUE)


# Fin