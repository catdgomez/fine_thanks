# Builds data/country_centers.csv, which tells the Scoreboard map where each country is
# and how far to zoom in on it. Only needs running again if the country list should change.
#
# Country shapes come from Natural Earth (public domain): https://www.naturalearthdata.com/
#
# Run from the fine_thanks folder:  Rscript prep_map.R

library(tidyverse)
library(jsonlite)

# ---- download the country shapes to a temporary file
url <- "https://raw.githubusercontent.com/nvkelso/natural-earth-vector/v5.1.2/geojson/ne_50m_admin_0_countries.geojson"
shapes_file <- tempfile(fileext = ".geojson")
download.file(url, shapes_file, mode = "wb", quiet = TRUE)
shapes <- fromJSON(shapes_file, simplifyVector = FALSE)$features

# ---- measure one piece of land: its edges and its rough area
measure_piece <- function(piece) {
  # the first ring is the outline (any others are holes, such as lakes)
  lon <- map_dbl(piece[[1]], ~ as.numeric(.x[[1]]))
  lat <- map_dbl(piece[[1]], ~ as.numeric(.x[[2]]))
  # area from the outline, shrunk towards the poles, where degrees of longitude get narrower
  nxt  <- c(2:length(lon), 1)
  area <- abs(sum(lon * lat[nxt] - lon[nxt] * lat)) / 2 * cos(mean(lat) * pi / 180)
  tibble(west = min(lon), east = max(lon), south = min(lat), north = max(lat), area = area)
}

# ---- find the middle and size of each country
measure_country <- function(f) {
  p <- f$properties
  pieces <- if (f$geometry$type == "Polygon") list(f$geometry$coordinates) else f$geometry$coordinates
  main <- map_dfr(pieces, measure_piece) %>%
    # keep the main land only, so France isn't centred between Europe and South America
    filter(area >= 0.25 * max(area))
  # Fiji sits across the 180 degree line: shift its western pieces so they join up
  if (max(main$east) - min(main$west) > 300)
    main <- main %>% mutate(across(c(west, east), ~ if_else(west < 0, .x + 360, .x)))
  tibble(iso3 = p$ISO_A3_EH, code = p$ADM0_A3, map_name = p$NAME_LONG,
         area = sum(main$area), west = min(main$west), east = max(main$east), south = min(main$south), north = max(main$north))
}

countries <- map_dfr(shapes, measure_country) %>%
  # Kosovo has no official 3-letter code; other places without one are left out, and so is Antarctica
  mutate(iso3 = if_else(code == "KOS", "XKX", iso3)) %>%
  filter(iso3 != "-99", iso3 != "ATA") %>%
  # some small outlying islands share their parent country's code, so keep the largest entry for each
  group_by(iso3) %>% slice_max(area, n = 1, with_ties = FALSE) %>% ungroup()

# safety check: stop if any country appears twice
stopifnot(!anyDuplicated(countries$iso3))

# ---- use the app's own country names where it has them
app_names <- read_csv("data/yearly.csv", show_col_types = FALSE) %>% distinct(iso3, country)

centers <- countries %>%
  left_join(app_names, by = "iso3") %>%
  mutate(
    # use the everyday names for the two Koreas, since that's what people will type
    map_name = case_when(iso3 == "KOR" ~ "South Korea", iso3 == "PRK" ~ "North Korea", TRUE ~ map_name),
    # if the two names differ, show both, so a search for either one works: "Korea (South Korea)"
    country   = coalesce(country, map_name),
    same_name = str_detect(map_name, fixed(country)) & country != "Korea",
    label     = if_else(same_name, country, paste0(country, " (", map_name, ")")),
    lon = (west + east) / 2,
    lat = (south + north) / 2,
    # zoom so the country fills about a third of the map, within sensible limits
    zoom = 0.35 * pmin(360 / ((east - west) * cos(lat * pi / 180)), 136 / (north - south)),
    zoom = pmin(pmax(zoom, 1.5), 40)) %>%
  transmute(iso3, country, label, lon = round(lon, 2), lat = round(lat, 2), zoom = round(zoom, 2)) %>%
  arrange(label)

write_csv(centers, "data/country_centers.csv")
message("country_centers: ", nrow(centers), " rows")
