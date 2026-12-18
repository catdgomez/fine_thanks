# Builds the tidy data files the Fine, Thanks app reads.
# Rules:
#   - every variable uses its dataset's all-ages total (age range is kept in the variable name)
#   - education: observed values only, blanks dropped (not imputed)
#   - safety: country-level rows only
#   - regional aggregates (OECD, EU25, G20) removed, years 2010-2023
#
# Run from the fine_thanks folder:  Rscript prep_data.R

library(tidyverse)

# folder holding the raw OECD files; set OECD_RAW_DATA in .Renviron if it isn't raw_data/
raw <- Sys.getenv("OECD_RAW_DATA", "raw_data")
# years to keep
years <- 2010:2023

# ---- education: share of adults aged 25-64 at each level
# filter() keeps the totals for both sexes; recode() swaps OECD codes for readable names
edu <- read_csv(file.path(raw, "educational_attainment.csv"), show_col_types = FALSE) %>%
  filter(AGE == "Y25T64", SEX == "_T", STATISTICAL_OPERATION == "OBS", !is.na(OBS_VALUE)) %>%
  transmute(iso3 = REF_AREA, country = `Reference area`, year = TIME_PERIOD,
            var = recode(ATTAINMENT_LEV,
                         ISCED11A_0T2 = "edu_below_upper_sec_25_64",
                         ISCED11A_3_4 = "edu_upper_sec_25_64",
                         ISCED11A_5T8 = "edu_tertiary_25_64"),
            value = OBS_VALUE)

# ---- health: share of people aged 15+ who rate their health good, fair or bad
phs <- read_csv(file.path(raw, "perceived_health_status.csv"), show_col_types = FALSE) %>%
  filter(AGE == "Y_GE15", SEX == "_T") %>%
  transmute(iso3 = REF_AREA, country = `Reference area`, year = TIME_PERIOD,
            var = recode(HEALTH_STATUS, G = "health_good_15plus",
                         F = "health_fair_15plus", B = "health_bad_15plus"),
            value = OBS_VALUE)

# ---- safety: homicides, transport deaths and vehicle thefts, whole countries only (not regions)
safety <- read_csv(file.path(raw, "safety_regions.csv"), show_col_types = FALSE) %>%
  filter(TERRITORIAL_LEVEL == "CTRY") %>%
  transmute(iso3 = REF_AREA, country = `Reference area`, year = TIME_PERIOD,
            var = recode(MEASURE,
                         HOMIC = "safety_homicides_per100k",
                         MORT_ICDV_CRUDE_RATIO = "safety_transport_deaths_per100k",
                         VEH_THEFT = "safety_vehicle_theft_per100k"),
            value = OBS_VALUE)

# ---- life satisfaction and social connection: totals for all ages, sexes and education levels
social <- read_csv(file.path(raw, "social_connection_wellbeing.csv"), show_col_types = FALSE) %>%
  filter(AGE == "_T", SEX == "_T", EDUCATION_LEV == "_T") %>%
  transmute(iso3 = REF_AREA, country = `Reference area`, year = TIME_PERIOD,
            var = recode(MEASURE,
                         `11_1`     = "life_satisfaction",
                         `11_1_DEP` = "life_satisfaction_below5_pct",
                         `7_1`      = "social_support_pct",
                         `7_1_DEP`  = "lack_social_support_pct",
                         `7_2`      = "social_time_hrs_wk",
                         `7_3`      = "satisfaction_relationships",
                         `7_3_DEP`  = "satisfaction_relationships_below5_pct",
                         `7_4`      = "feeling_lonely_pct"),
            value = OBS_VALUE)

# ---- stack all four sources: one row per country, year and measure
long <- bind_rows(edu, phs, safety, social) %>%
  # keep the chosen years and drop groups of countries
  filter(year %in% years, !iso3 %in% c("OECD", "EU25", "G20")) %>%
  # shorten China's official name
  mutate(country = recode(country, "China (People’s Republic of)" = "China"))

# safety check: stop if any country, year and measure appears more than once
stopifnot(nrow(count(long, iso3, year, var) %>% filter(n > 1)) == 0)

# ---- yearly table: one row per country per year, one column per measure
yearly <- long %>%
  pivot_wider(names_from = var, values_from = value) %>%
  arrange(country, year)

# ---- period table: one row per country per period
period <- long %>%
  # sort each year into its period
  mutate(period = cut(year, breaks = c(2009, 2014, 2019, 2023),
                      labels = c("2010-2014", "2015-2019", "2020-2023"))) %>%
  group_by(iso3, country, period, var) %>%
  # average whatever years exist; every year counts equally
  summarise(value = mean(value), .groups = "drop") %>%
  pivot_wider(names_from = var, values_from = value) %>%
  arrange(country, period)

# which country-years each source covers (for the missing-data heatmap)
coverage <- long %>%
  mutate(source = case_when(
    var == "life_satisfaction"   ~ "Life satisfaction",
    str_starts(var, "edu_")      ~ "Education",
    str_starts(var, "health_")   ~ "Health",
    str_starts(var, "safety_")   ~ "Safety",
    TRUE                         ~ "Social connection")) %>%
  distinct(country, year, source)

# ---- save the three files the app reads
dir.create("data", showWarnings = FALSE)
write_csv(yearly, "data/yearly.csv")
write_csv(period, "data/period.csv")
write_csv(coverage, "data/coverage.csv")

# print the row counts as a quick check
message("yearly: ", nrow(yearly), " rows | period: ", nrow(period), " rows | coverage: ", nrow(coverage), " rows")
