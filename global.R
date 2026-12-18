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
  "health_good_15plus",               "Good or very good health, ages 15 and over (%)",      "Good health",             "Health",     "%",
  "health_bad_15plus",                "Bad or very bad health, ages 15 and over (%)",        "Bad health",              "Health",     "%",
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

# ---- spread out the country labels on the Year by Year chart so they don't overlap
# y = where each line ends, gap = smallest space allowed between labels, low/high = edges of the chart
spread_labels <- function(y, gap, low, high) {
  n <- length(y)
  if (n < 2) return(y)
  # work from the bottom label to the top one
  ord <- order(y); pos <- y[ord]
  # whenever two neighbours are too close, move each of them half of the way apart
  for (pass in 1:200) for (i in seq_len(n - 1)) {
    short <- gap - (pos[i + 1] - pos[i])
    if (short > 0) { pos[i] <- pos[i] - short / 2; pos[i + 1] <- pos[i + 1] + short / 2 }
  }
  # keep them all inside the chart: first off the bottom edge, then off the top edge
  pos[1] <- max(pos[1], low)
  for (i in 2:n) pos[i] <- max(pos[i], pos[i - 1] + gap)
  pos[n] <- min(pos[n], high)
  for (i in (n - 1):1) pos[i] <- min(pos[i], pos[i + 1] - gap)
  # put them back in the original order
  pos[order(ord)]
}

# ---- On the Move animation, in JavaScript because it runs in the visitor's browser
# It does three things:
#   1. Play shows the periods in order, waits on the last one, then starts again, until Pause is pressed
#   2. a line follows the selected country's dot, stays while it travels, and fades during the pause at the end
#      (the dot on the time period slider gets a matching line)
#   3. if the measure or country changes while it's playing, the new chart carries on playing
# opts (set in server.R) holds the country, its colour, the period names and all the timings, in milliseconds
move_script <- r"(
function(el, x, opts) {
  // ---- clear up after the previous chart, so two animations never run at once
  if (el._move) el._move.stop();
  var wasPlaying = el._move ? el._move.playing : false;
  var me = el._move = { playing: false, timer: null, drawing: null, resetting: false, fadeFrom: null };

  // ---- a see-through layer on top of the chart, to draw the line on
  var box = el.querySelector('.svg-container');
  if (!box) return;
  var old = box.querySelector('.move-trail');
  if (old) old.remove();
  var layer = document.createElement('canvas');
  layer.className = 'move-trail';
  layer.style.cssText = 'position:absolute;top:0;left:0;pointer-events:none;';
  box.appendChild(layer);
  var pen = layer.getContext('2d');

  // match the layer to the chart's size, and keep it sharp on high-resolution screens
  function fitLayer() {
    var w = box.clientWidth, h = box.clientHeight, sharp = window.devicePixelRatio || 1;
    if (layer._w !== w || layer._h !== h) {
      layer._w = w; layer._h = h;
      layer.width = w * sharp; layer.height = h * sharp;
      layer.style.width = w + 'px'; layer.style.height = h + 'px';
    }
    pen.setTransform(sharp, 0, 0, sharp, 0, 0);
  }

  // the middle of something on the chart, measured from the chart's top left corner
  function middleOf(thing) {
    var d = thing.getBoundingClientRect(), b = box.getBoundingClientRect();
    return { x: d.left + d.width / 2 - b.left, y: d.top + d.height / 2 - b.top };
  }
  // where the followed country's dot is right now (null if it isn't on the chart)
  function findDot() {
    if (!opts.follow) return null;
    var dots = el.querySelectorAll('.scatterlayer .point');
    for (var i = 0; i < dots.length; i++) {
      if (dots[i].__data__ && dots[i].__data__.id === opts.follow) return middleOf(dots[i]);
    }
    return null;
  }
  // where the dot on the time period slider is right now
  function findSliderDot() {
    var dot = el.querySelector('.slider-grip-rect');
    return dot ? middleOf(dot) : null;
  }

  // the two lines, drawn the same way: one behind the country's dot, one behind the slider's dot
  // (path = the places the dot has been, gap = the dot was missing for a while)
  var lines = [{ find: findDot, path: [], gap: false }, { find: findSliderDot, path: [], gap: false }];
  function emptyLines() { lines.forEach(function(line) { line.path.length = 0; }); }

  // ---- draw one line; strength goes from 1 (solid) to 0 (gone)
  function drawLine(line, strength) {
    var dot = line.find(), path = line.path;
    if (!dot) {
      // no data for this period: leave a gap in the line
      line.gap = true;
    } else {
      // remember where the dot has been, if it has moved
      var last = path[path.length - 1];
      if (!last || line.gap || Math.hypot(dot.x - last.x, dot.y - last.y) > 0.5)
        path.push({ x: dot.x, y: dot.y, newStart: !last || line.gap });
      line.gap = false;
    }
    pen.globalAlpha = 0.6 * strength;
    pen.strokeStyle = opts.colour;
    pen.lineWidth = 4;
    pen.lineJoin = 'round';
    pen.beginPath();
    path.forEach(function(p) { if (p.newStart) pen.moveTo(p.x, p.y); else pen.lineTo(p.x, p.y); });
    pen.stroke();
    pen.globalAlpha = 1;
    // rub out the part that would cover the dot itself
    if (dot) {
      pen.globalCompositeOperation = 'destination-out';
      pen.beginPath(); pen.arc(dot.x, dot.y, 13, 0, 2 * Math.PI); pen.fill();
      pen.globalCompositeOperation = 'source-over';
    }
  }

  // ---- redraw both lines, over and over, while the dots move and while the lines fade
  function drawTrail() {
    var now = performance.now();
    fitLayer();
    pen.clearRect(0, 0, layer._w, layer._h);
    // full strength until the fade starts, then down to nothing
    var strength = me.fadeFrom === null ? 1 : Math.min(1, 1 - (now - me.fadeFrom) / opts.fade);
    if (me.resetting || strength <= 0) emptyLines();   // going back to the start, or finished fading
    else lines.forEach(function(line) { drawLine(line, strength); });
    // stop once nothing is moving or fading (the lines stay on screen if it was paused partway)
    me.drawing = (me.playing || now < me.drawUntil) ? requestAnimationFrame(drawTrail) : null;
  }
  // the lines are drawn at fixed spots on the screen, so remove them if the window changes size
  function wipeTrail() { emptyLines(); pen.clearRect(0, 0, layer._w || 0, layer._h || 0); }
  window.addEventListener('resize', wipeTrail);
  // i is the period the dot is heading for: the line fades only after it arrives at the last one
  function startTrail(i) {
    me.fadeFrom = i === opts.periods.length - 1 ? performance.now() + opts.move : null;
    me.drawUntil = performance.now() + opts.move + opts.fade + 200;
    if (!me.drawing) me.drawing = requestAnimationFrame(drawTrail);
  }

  // how long the slider's dot takes to move, so it keeps pace with the countries
  function sliderSpeed(ms) {
    // Plotly reads this from the settings attached to the slider on the page
    var slider = el.querySelector('.slider-group');
    if (slider && slider.__data__) slider.__data__.transition = { duration: ms, easing: 'cubic-in-out' };
  }

  // ---- show one period; 'jump' goes straight there instead of gliding
  function show(i, jump) {
    // no lines from the moment of the reset until the dots set off again
    me.resetting = jump;
    me.at = i;
    sliderSpeed(jump ? 0 : opts.move);
    startTrail(i);
    Plotly.animate(el, [opts.periods[i]], {
      mode: 'immediate',
      frame: { duration: jump ? 0 : opts.move, redraw: false },
      transition: { duration: jump ? 0 : opts.move, easing: 'cubic-in-out' }
    });
  }

  // ---- play: glide from period to period, wait on the last one, then start again
  function next() {
    if (!me.playing) return;
    // don't run while another tab of the app is open; look again shortly
    if (el.offsetParent === null) { me.timer = setTimeout(next, 500); return; }
    var lastOne = opts.periods.length - 1;
    if (me.at >= lastOne) {
      show(0, true);
      me.timer = setTimeout(next, opts.wait);
    } else {
      show(me.at + 1, false);
      me.timer = setTimeout(next, opts.move + (me.at === lastOne ? opts.lastWait : opts.wait));
    }
  }
  me.play  = function() { if (!me.playing && opts.periods.length > 1) { me.playing = true; next(); } };
  me.pause = function() { me.playing = false; clearTimeout(me.timer); };
  // stop everything: used when the chart is replaced
  me.stop  = function() { clearTimeout(me.timer); if (me.drawing) cancelAnimationFrame(me.drawing);
    window.removeEventListener('resize', wipeTrail); me.stopped = true; };
  me.at = 0;

  // ---- connect the buttons and the slider
  // (each chart adds its own listeners, and replaced charts ignore theirs)
  el.on('plotly_buttonclicked', function(e) {
    if (me.stopped) return;
    if (e.button.label === 'Play') me.play(); else me.pause();
  });
  // moving the slider by hand pauses, so the animation doesn't fight the visitor
  el.on('plotly_sliderstart', function() { if (!me.stopped) me.pause(); });
  el.on('plotly_sliderchange', function(e) {
    if (me.stopped || me.playing) return;
    me.at = Math.max(0, opts.periods.indexOf(e.step.label));
    // moving by hand starts fresh lines from where the dots are now
    emptyLines();
    me.resetting = false;
    startTrail(me.at);
  });

  // swap Plotly's own Play button for a Play and Pause pair; 'skip' means the code above does the work
  if (!el.layout.updatemenus || !el.layout.updatemenus.length) return;
  Plotly.relayout(el, {
    'updatemenus[0].buttons': [{ label: 'Play', method: 'skip' }, { label: 'Pause', method: 'skip' }],
    'updatemenus[0].direction': 'down',
    'updatemenus[0].showactive': false
  }).then(function() { if (wasPlaying && !me.stopped) me.play(); });
}
)"

# ---- overall look of the app: colours and font
app_theme <- bs_theme(
  version = 5, bg = "#ffffff", fg = ink, primary = col_main, secondary = "#3d4a5c",
  base_font = font_collection("system-ui", "-apple-system", "Segoe UI", "sans-serif"),
  "navbar-bg" = "#ffffff"
)
