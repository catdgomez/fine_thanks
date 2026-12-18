# ---- packages: shiny runs the app, bslib styles it, tidyverse handles the data,
# plotly draws the interactive charts, DT shows the searchable table
library(shiny)
library(bslib)
library(tidyverse)
library(plotly)
library(DT)

# Data is built by prep_data.R from the raw OECD files
# yearly = one row per country per year; period = one row per country per period;
# coverage = which country-years each source has data for
yearly   <- read_csv("data/yearly.csv", show_col_types = FALSE)
period   <- read_csv("data/period.csv", show_col_types = FALSE)
coverage <- read_csv("data/coverage.csv", show_col_types = FALSE)

# ---- the three time periods that scores are averaged into
periods       <- c("2010-2014", "2015-2019", "2020-2023")
latest_period <- "2020-2023"

# ---- which years are behind each life-satisfaction score, in words
# One year of data:          "2018 only"
# Every year in the period:  "average of 5 years"
# Some years missing:        "average of 3 years: 2021, 2022, 2023"
years_in_period <- c("2010-2014" = 5, "2015-2019" = 5, "2020-2023" = 4)

score_years <- yearly %>%
  # keep only the years that have a score
  filter(!is.na(life_satisfaction)) %>%
  # find each year's period: 2010 starts the first, 2015 the second, 2020 the third
  mutate(period = periods[findInterval(year, c(2010, 2015, 2020))]) %>%
  arrange(year) %>%
  # for each country and period, count the years and list them
  group_by(iso3, period) %>%
  summarise(n = n(), yrs = paste(year, collapse = ", "), .groups = "drop") %>%
  # turn the count into words
  mutate(score_basis = case_when(
    n == 1                       ~ paste(yrs, "only"),
    n == years_in_period[period] ~ sprintf("average of %d years", n),
    TRUE                         ~ sprintf("average of %d years: %s", n, yrs)))

# attach the wording to the period data, so charts can show it next to the score
period <- period %>%
  left_join(score_years %>% select(iso3, period, score_basis), by = c("iso3", "period"))

# ---- finding a country on the Scoreboard map
# one row per country in the world: where its middle is and how far to zoom in (built by prep_map.R)
country_centers <- read_csv("data/country_centers.csv", show_col_types = FALSE, na = "")

# search choices: people see the name, the app gets the 3-letter code
map_choices <- setNames(country_centers$iso3, country_centers$label)

# where the map should point: at one country, or at the whole world if no country is given
# width and height are the size of the map window on the visitor's screen, in pixels
map_view <- function(iso = "", width = 950, height = 700) {
  # Plotly only draws inside a box of longitudes and latitudes, so give that box the window's shape.
  # (A whole Robinson world map is 1.97 times as wide as it is tall.)
  shape    <- width / height
  lon_span <- min(360, 360 * shape / 1.97)
  lat_span <- min(180, 180 * 1.97 / shape)
  # this zoom makes the whole world exactly as wide as the window
  world_zoom <- lon_span / 360

  found <- country_centers %>% filter(iso3 == iso)
  if (nrow(found) == 0) {
    # whole world, laid out the way European maps show it: Europe and Africa in the middle.
    # Centring on 11 degrees east puts the map's edges in the Bering Strait, so Russia isn't split.
    lon <- 11; lat <- 12; zoom <- world_zoom
  } else {
    # one country; 1.6 makes it larger, to suit the tall window
    lon <- found$lon; lat <- found$lat; zoom <- found$zoom * world_zoom * 1.6
  }
  list(lon = lon, lat = lat, zoom = zoom,
       lon_range = lon + c(-1, 1) * lon_span / 2, lat_range = c(-1, 1) * lat_span / 2)
}

# ---- colours (validated reference palette: categorical slots 1-4, blue sequential ramp)
theme_cols <- c(Connection = "#257de0", Health = "#f47230", Education = "#00b894", Safety = "#f2a600")
# categorical slots in validated order, for the Year by Year country lines (max 8 countries)
series_cols <- c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")
col_main      <- "#257de0"   # selected country
col_compare   <- "#f47230"   # comparison country
col_muted     <- "#c2c2c2"   # everyone else
ink           <- "#191919"
ink_2         <- "#666666"
grid_col      <- "#e7e7e7"
seq_blues     <- c("#cce3fd", "#84b9f3", "#338ced", "#1b64be", "#0e3d7e")

# ---- the factors that might explain life satisfaction
factors <- tribble(
  ~var,                               ~label,                                   ~short,                    ~theme,       ~unit,
  "social_support_pct",               "Have someone to count on (%)",           "Someone to count on",     "Connection", "%",
  "feeling_lonely_pct",               "Feel lonely most of the time (%)",       "Often lonely",            "Connection", "%",
  "satisfaction_relationships",       "Satisfaction with relationships (0-10)", "Happy with relationships","Connection", "/10",
  "health_good_15plus",               "Good or very good health, 15+ (%)",      "Good health",             "Health",     "%",
  "health_bad_15plus",                "Bad or very bad health, 15+ (%)",        "Bad health",              "Health",     "%",
  "edu_tertiary_25_64",               "University degree, ages 25-64 (%)",      "University degree",       "Education",  "%",
  "edu_below_upper_sec_25_64",        "No high-school diploma, ages 25-64 (%)", "No high-school diploma",  "Education",  "%",
  "safety_homicides_per100k",         "Homicides per 100k people",              "Homicides",               "Safety",     " per 100k",
  "safety_vehicle_theft_per100k",     "Vehicle thefts per 100k people",         "Vehicle thefts",          "Safety",     " per 100k",
  "safety_transport_deaths_per100k",  "Transport deaths per 100k people",       "Transport deaths",        "Safety",     " per 100k"
) %>% mutate(theme = factor(theme, levels = names(theme_cols)))

# dropdown choices: people see the label, the app gets the column name
factor_choices <- setNames(factors$var, factors$label)
# look up a factor's full label from its column name
label_of <- function(v) factors$label[match(v, factors$var)]
# write a value with its unit, such as "42.0%", or "no data" if it's missing
fmt_val  <- function(x, v) {
  u <- factors$unit[match(v, factors$var)]
  ifelse(is.na(x), "no data", paste0(sprintf("%.1f", x), u))
}

# Colombia and Mexico have by far the highest homicide rates and some of the highest life
# satisfaction, so they can flip results on their own. The Why tab can leave them out.
outlier_iso   <- c("COL", "MEX")
outlier_names <- "Colombia and Mexico"
outlier_countries <- c("Colombia", "Mexico")

# "Europe only" switch: EU members, the UK, EFTA (Norway, Iceland, Switzerland), plus Serbia, Türkiye and Russia.
# Türkiye is a judgment call (mostly in Asia, but grouped with Europe in OECD comparisons). Israel is left out.
europe_iso <- c("AUT", "BEL", "BGR", "CHE", "CYP", "CZE", "DEU", "DNK", "ESP", "EST", "FIN", "FRA", "GBR",
                "GRC", "HRV", "HUN", "IRL", "ISL", "ITA", "LTU", "LUX", "LVA", "MLT", "NLD", "NOR", "POL",
                "PRT", "ROU", "RUS", "SRB", "SVK", "SVN", "SWE", "TUR")
# lookup table: 3-letter country code to country name
iso_to_country <- distinct(yearly, iso3, country)

# every country with at least one life-satisfaction score, A to Z (fills the country dropdowns)
countries_ls <- period %>% filter(!is.na(life_satisfaction)) %>% distinct(country) %>% pull() %>% sort()

# one row per country: the average of its periods (avoids counting a country 3 times)
country_avg <- period %>%
  group_by(iso3, country) %>%
  # average each measure over the periods that have data
  summarise(across(c(life_satisfaction, all_of(factors$var)), ~ mean(.x, na.rm = TRUE)), .groups = "drop") %>%
  # averaging nothing gives NaN, so turn those back into plain missing values
  mutate(across(where(is.numeric), ~ ifelse(is.nan(.x), NA, .x)))

# correlation of every factor with life satisfaction
# gives one row per factor: r, its 95% confidence interval (lo to hi), and n = number of data points
corr_table <- function(df) {
  map_dfr(factors$var, function(v) {
    # use only the rows that have both measures
    ok <- complete.cases(df$life_satisfaction, df[[v]])
    n  <- sum(ok)
    # too few points to trust, so leave the result blank
    if (n < 8) return(tibble(var = v, r = NA_real_, lo = NA_real_, hi = NA_real_, n = n))
    # work out the correlation and its confidence interval
    ct <- cor.test(df$life_satisfaction[ok], df[[v]][ok])
    tibble(var = v, r = unname(ct$estimate), lo = ct$conf.int[1], hi = ct$conf.int[2], n = n)
  }) %>% left_join(factors, by = "var")
}

# ---- game: country-periods with a score and enough clues to make a fair guess
# clue_vars = the six facts shown about each mystery country
clue_vars <- c("social_support_pct", "feeling_lonely_pct", "satisfaction_relationships",
               "health_good_15plus", "edu_tertiary_25_64", "safety_homicides_per100k")
# game_pool = country-periods with a score and at least 4 of the 6 clues
game_pool <- period %>%
  filter(!is.na(life_satisfaction)) %>%
  filter(rowSums(!is.na(across(all_of(clue_vars)))) >= 4)
# the average of each clue across all countries
clue_avgs <- period %>% summarise(across(all_of(clue_vars), ~ mean(.x, na.rm = TRUE)))

# ---- shared plotly styling
# look shared by every chart: font, clear background, white hover box, no toolbar
plotly_base <- function(p, ...) {
  p %>%
    layout(font = list(family = "system-ui, -apple-system, 'Segoe UI', sans-serif", color = ink, size = 13),
           paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
           hoverlabel = list(bgcolor = "white", bordercolor = grid_col, font = list(color = ink)),
           ...) %>%
    config(displayModeBar = FALSE)
}
# look shared by every axis; give it a title and any extra settings
axis_style <- function(title = "", ...) {
  list(title = list(text = title, font = list(color = ink_2, size = 12)),
       gridcolor = grid_col, zeroline = FALSE, linecolor = "#c2c2c2",
       tickfont = list(color = ink_2), ...)
}

# ---- overall look of the app: colours and font
app_theme <- bs_theme(
  version = 5, bg = "#ffffff", fg = ink, primary = col_main, secondary = "#3d4a5c",
  base_font = font_collection("system-ui", "-apple-system", "Segoe UI", "sans-serif"),
  "navbar-bg" = "#ffffff"
)
