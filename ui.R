# The page layout: what people see. Each nav_panel() is one tab.
# server.R fills in the charts and text, matched by name: plotlyOutput("map") shows output$map.
page_navbar(
  id = "nav",
  title = tags$span(tags$strong("Fine, Thanks"),
                    tags$span(class = "tagline", "How satisfied are we, really, and why?")),
  theme = app_theme,
  window_title = "Fine, Thanks",
  fillable = FALSE,
  # custom styling (CSS), plus the banner that appears while a country filter is on
  header = tagList(tags$head(tags$style(HTML("
    body { background: #f9f9f9; }
    .tagline { color: #666; font-size: .9rem; margin-left: .6rem; font-weight: 400; }
    .hero-num { font-size: 4.5rem; font-weight: 700; line-height: 1; }
    .hero-num small { font-size: 1.6rem; color: #666; font-weight: 400; }
    .hero-sub { color: #666; margin-top: .4rem; }
    .clue { border: 1px solid rgba(11,11,11,.1); border-radius: 12px; padding: .9rem 1rem; background: #fff; height: 100%; }
    .clue .clue-label { color: #666; font-size: .85rem; }
    .clue .clue-val { font-size: 1.6rem; font-weight: 700; }
    .clue .clue-avg { color: #666; font-size: .8rem; }
    .reveal { font-size: 1.15rem; }
    .muted { color: #666; }
    .card { border-radius: 14px; }
    h6 { font-weight: 700; margin-top: 1rem; }
    .theme-dot { display:inline-block; width:10px; height:10px; border-radius:50%; margin-right:6px; }
    .map-tools { display: flex; flex-wrap: wrap; align-items: flex-end; gap: .5rem 1rem; }
    .map-tools .shiny-input-container { margin-bottom: 0; }
    .map-buttons { display: flex; gap: .4rem; }
    /* On the Move: a solid dot on the time period line, the same blue as the country being followed */
    #move_plot .slider-grip-rect { fill: #257de0 !important; stroke: #257de0 !important; stroke-width: 4px !important; }
    /* the map fills its card, and the controls float on top of it */
    .map-window { position: relative; }
    .map-overlay { position: absolute; top: 16px; left: 16px; right: 110px; z-index: 5; pointer-events: none; }
    /* only the controls catch the mouse, so the map can still be dragged in the gaps between them */
    .map-tools > * { pointer-events: auto; }
    /* white backing, so the controls and text stay readable over dark countries */
    .map-buttons .btn:not(:hover) { background: #fff; }
    #map_find-label, .map-note { background: rgba(255,255,255,.88); box-shadow: 0 0 0 4px rgba(255,255,255,.88); border-radius: 2px; }
    .map-note { display: inline-block; margin-top: 16px; }
  ")),
  # zooms the map in or out from wherever it is now (never smaller than the whole world)
  # the whole world's zoom depends on the window's shape; it's the share of 360 degrees the window covers
  tags$script(HTML("
    function mapZoom(times) {
      var map = document.getElementById('map');
      if (!map || !map._fullLayout || !map._fullLayout.geo) return;
      var geo = map._fullLayout.geo, now = geo.projection.scale;
      var wholeWorld = (geo.lonaxis.range[1] - geo.lonaxis.range[0]) / 360;
      Plotly.relayout(map, {'geo.projection.scale': Math.min(150, Math.max(wholeWorld, now * times))});
    }
  "))), uiOutput("drop_banner")),

  # ---------------------------------------------------------------- 1. Scoreboard
  nav_panel(
    "Scoreboard", icon = icon("ranking-star"),
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      # four headline boxes across the top
      uiOutput("vb_avg"), uiOutput("vb_top"), uiOutput("vb_bottom"), uiOutput("vb_n")
    ),
    # period picker: changes the boxes, the map and the ranking
    radioButtons("sb_period", NULL, choices = periods, selected = latest_period, inline = TRUE),
    layout_columns(
      col_widths = c(8, 4),
      # left: the map (always the whole world, with Europe in the middle)
      card(card_header("Life satisfaction on the map",
                       tags$small(class = "muted", " (click a country to see its card)")),
           card_body(
             padding = 0,
             div(class = "map-window",
                 # the map itself, filling the whole card
                 plotlyOutput("map", height = "700px"),
                 # everything in here floats on top of the map
                 div(class = "map-overlay",
                     div(class = "map-tools",
                         # search box: picking a country zooms the map to it
                         selectizeInput("map_find", "Find a country on the map:",
                                        choices = c("Type to search..." = "", map_choices), width = "300px",
                                        options = list(placeholder = "Type to search...", allowEmptyOption = TRUE)),
                         # zoom buttons: the first two run mapZoom(), defined at the top of this file
                         div(class = "map-buttons",
                             tags$button(type = "button", class = "btn btn-outline-secondary", onclick = "mapZoom(1.6)",
                                         `aria-label` = "Zoom in", title = "Zoom in", icon("plus")),
                             tags$button(type = "button", class = "btn btn-outline-secondary", onclick = "mapZoom(1 / 1.6)",
                                         `aria-label` = "Zoom out", title = "Zoom out", icon("minus")),
                             actionButton("map_reset", "Whole world", class = "btn-outline-secondary"))),
                     # says what was found, including when a country has no score
                     uiOutput("map_note")))),
           card_footer(tags$small(class = "muted", "You can also scroll to zoom and drag to move the map."))),
      # right: every country in order
      card(card_header("The ranking"), plotlyOutput("rank", height = "700px"))
    )
  ),

  # ---------------------------------------------------------------- 2. The Why
  nav_panel(
    "The Why", icon = icon("magnifying-glass-chart"),
    layout_columns(
      col_widths = c(5, 7),
      card(
        # left: how strongly each factor is linked to life satisfaction
        card_header("What moves with life satisfaction?"),
        radioButtons("why_unit", NULL, inline = TRUE,
                     choices = c("Each country once (its average)" = "avg",
                                 "Every country and period" = "all")),
        # these two switches filter the countries on every tab
        input_switch("why_drop", "Leave out Colombia and Mexico", value = FALSE),
        input_switch("why_europe", "Europe only", value = FALSE),
        tags$small(class = "muted", style = "margin-top:-.5rem;display:block;",
                   "Both switches apply to every tab."),
        plotlyOutput("corr_plot", height = "440px"),
        tags$small(class = "muted",
          "Correlation r, with 95% confidence interval. Right of zero: countries with more of this tend to be more satisfied. ",
          "Click a row to see the countries behind it. Correlation is not causation.")
      ),
      card(
        # right: the countries behind the chosen factor
        card_header(uiOutput("why_title", inline = TRUE)),
        layout_columns(
          col_widths = c(7, 5),
          selectInput("why_var", "Factor:", choices = factor_choices, selected = "social_support_pct", width = "100%"),
          selectizeInput("why_find", "Find a country:", choices = c("Type to search..." = "", countries_ls),
                         width = "100%", options = list(placeholder = "Type to search...", allowEmptyOption = TRUE))
        ),
        uiOutput("why_find_note"),
        plotlyOutput("why_scatter", height = "460px")
      )
    ),
    # summary in words, under both charts
    uiOutput("why_takeaway")
  ),

  # ---------------------------------------------------------------- 3. On the Move
  nav_panel(
    "On the Move", icon = icon("person-running"),
    card(
      card_header("Press play: how countries moved between periods"),
      layout_columns(
        col_widths = c(6, 6),
        # pick the measure along the bottom, and a country to follow
        selectInput("move_x", "Across the bottom:", choices = factor_choices,
                    selected = "health_good_15plus", width = "100%"),
        # server.R narrows this list to countries with data for the chosen measure
        div(selectInput("move_highlight", "Follow a country:", choices = c("None", countries_ls),
                        selected = "None", width = "100%"),
            # explains why a country is missing from the list, or has just dropped off it
            uiOutput("move_why"))
      ),
      uiOutput("move_note"),
      # the animated bubble chart
      plotlyOutput("move_plot", height = "560px"),
      tags$small(class = "muted",
        "Each bubble is a country, averaged over the period. Countries appear only in periods where both measures exist.")
    )
  ),

  # ---------------------------------------------------------------- 3b. Year by Year
  nav_panel(
    "Year by Year", icon = icon("calendar-days"),
    layout_columns(
      col_widths = c(4, 8),
      # pick a measure and up to 8 countries
      selectInput("yy_var", "Measure:", choices = c("Life satisfaction (0-10)" = "life_satisfaction", factor_choices),
                  width = "100%"),
      selectizeInput("yy_countries", "Countries (up to 8):", choices = sort(unique(yearly$country)),
                     selected = c("Canada", "Denmark", "Switzerland", "United Kingdom"), multiple = TRUE,
                     options = list(maxItems = 8, plugins = list("remove_button")), width = "100%")
    ),
    card(
      # line chart: one line per country
      card_header(uiOutput("yy_title", inline = TRUE)),
      plotlyOutput("yy_lines", height = "440px"),
      tags$small(class = "muted",
        "Dots are real values. A solid line joins back-to-back years; a dashed line crosses years with no data. ",
        "Missing years are left blank, never filled in. Thin grey lines only connect each name to the country's last value.")
    ),
    card(
      # two-year comparison: who rose and who fell
      card_header("Head to head: compare two years"),
      layout_columns(
        col_widths = c(3, 3, 6),
        # server.R fills in the years, with a country count for each
        selectInput("yy_a", "Year A:", choices = NULL, width = "100%"),
        selectInput("yy_b", "Year B:", choices = NULL, width = "100%"),
        uiOutput("yy_summary")
      ),
      plotlyOutput("yy_dumbbell", height = "620px"),
      tags$small(class = "muted", "Each arrow runs from Year A to Year B; the white dot in the arrowhead marks the exact Year B value. Up means a higher number, which is not always better. Only countries with data in both years are shown, sorted by how much they changed.")
    )
  ),

  # ---------------------------------------------------------------- 4. Country Card
  nav_panel(
    "Country Card", icon = icon("id-card"),
    layout_columns(
      col_widths = c(4, 4, 4),
      # pick a country, one to compare it with, and a period
      selectInput("cc_country", "Country:", choices = countries_ls, selected = "Denmark", width = "100%"),
      selectInput("cc_compare", "Compare with:", choices = c("Nobody" = "", countries_ls), width = "100%"),
      radioButtons("cc_period", "Period:", choices = periods, selected = latest_period, inline = TRUE)
    ),
    layout_columns(
      col_widths = c(4, 8),
      # left: the score, its rank and its trend
      card(card_body(uiOutput("cc_hero")), card_header("Life satisfaction over time"),
           plotlyOutput("cc_trend", height = "230px")),
      # right: where the country falls on every factor
      card(card_header("Where it ranks on each factor",
                       tags$small(class = "muted", " (ranked against every country with data; further right = more of it)")),
           plotlyOutput("cc_strip", height = "520px"))
    )
  ),

  # ---------------------------------------------------------------- 5. Guess the Score
  nav_panel(
    "Guess the Score", icon = icon("dice"),
    layout_columns(
      col_widths = c(8, 4),
      card(
        card_header(uiOutput("game_header", inline = TRUE)),
        tags$p(class = "muted", "A mystery country. Here's what we know about it. How satisfied with life are its people, out of 10?"),
        # the clue boxes
        uiOutput("game_clues"),
        tags$br(),
        # the player's guess, and the buttons to lock it in or move on
        sliderInput("guess", "Your guess:", min = 0, max = 10, value = 5, step = 0.1, width = "100%"),
        div(actionButton("lock", "Lock it in", class = "btn-primary"),
            actionButton("next_round", "Next mystery country", class = "btn-outline-secondary")),
        tags$br(),
        # the answer, shown only after locking in
        uiOutput("game_reveal")
      ),
      # running score
      card(card_header("Your score"), uiOutput("game_score"),
           tags$small(class = "muted", "100 points for a perfect guess, losing 40 for every point you're off."))
    )
  ),

  # ---------------------------------------------------------------- 6. About
  nav_panel(
    "About the Data", icon = icon("circle-info"),
    layout_columns(
      col_widths = c(5, 7),
      card(
        # left: sources, method and cautions
        card_header("Where this comes from"),
        tags$p("Fine, Thanks asks one question: ", tags$strong("how satisfied with life are people in each country, and what goes along with it?")),
        tags$p("Everything comes from the ", tags$a(href = "https://data-explorer.oecd.org/", "OECD Data Explorer", target = "_blank", .noWS = "after"),
               ": life satisfaction and social connections (OECD How's Life?), perceived health status, adults' educational attainment and regional safety statistics."),
        tags$h6("How the data was combined"),
        tags$ul(
          tags$li("One row per country per year, then averaged into three periods: 2010-2014, 2015-2019 and 2020-2023."),
          tags$li("A period score uses whatever years a country has, so it can rest on one survey or on every year. Hover over a country on the Scoreboard to see which. On The Why tab, 'Each country once' averages a country's period scores, so each period with data counts equally, however many years are behind it."),
          tags$li("The datasets split ages differently, so each measure uses its own all-ages total: education covers ages 25-64, health covers 15+, and the social measures cover the whole adult population."),
          tags$li("Missing values are left missing, not filled in. A country only appears in a chart when it has the data that chart needs.")
        ),
        tags$h6("Things to keep in mind"),
        tags$ul(
          tags$li("Life satisfaction is the sparsest measure. Most countries have it only in survey years (2013, 2018, 2021-2023)."),
          tags$li("'Someone to count on' comes from the Gallup World Poll, which pools about three years at a time, so neighbouring years repeat the same value."),
          tags$li("Survey wording and age cut-offs differ a little between countries (for example, Mexico surveys people 18+, and Korea surveyed 19-69 year olds until 2019)."),
          tags$li("These are country averages. They describe countries, not individual people, and correlations don't prove one thing causes another.")
        )
      ),
      # right: heatmap of which data exists
      card(card_header("What data exists, by country and year"),
           plotOutput("coverage_plot", height = "760px"))
    ),
    # searchable table of the period data
    card(card_header("The full table (one row per country per period)"), DTOutput("table"))
  )
)
