# The app's logic. input$... is what the user picked; output$... is what they see.
# reactive() recalculates when something it uses changes; observeEvent() does something when an event happens.
function(input, output, session) {

  # ================================================================ Country filters, app-wide
  # The two switches live on The Why tab ("Leave out Colombia and Mexico", "Europe only"),
  # but every tab reads its data through these, so they apply everywhere. They can be combined.
  drop_on   <- reactive(isTRUE(input$why_drop))
  europe_on <- reactive(isTRUE(input$why_europe))
  # codes of every country the switches are leaving out right now
  excluded  <- reactive(unique(c(character(0),
                                 if (drop_on()) outlier_iso,
                                 if (europe_on()) setdiff(iso_to_country$iso3, europe_iso))))
  # the same countries, by name
  excluded_names <- reactive(iso_to_country$country[iso_to_country$iso3 %in% excluded()])

  # filtered data for every tab: P = by period, Y = by year, COV = data coverage, G = game countries
  P   <- reactive(period    %>% filter(!iso3 %in% excluded()))
  Y   <- reactive(yearly    %>% filter(!iso3 %in% excluded()))
  COV <- reactive(coverage  %>% filter(!country %in% excluded_names()))
  G   <- reactive(game_pool %>% filter(!iso3 %in% excluded()))
  # average of each clue, using only the countries still included
  clue_avg <- reactive(P() %>% summarise(across(all_of(clue_vars), ~ mean(.x, na.rm = TRUE))))

  # yellow banner saying which filter is on (nothing shows when both are off)
  output$drop_banner <- renderUI({
    msgs <- c(if (europe_on()) "Only European countries are included",
              if (drop_on() && !europe_on()) "Colombia and Mexico are left out")
    if (!length(msgs)) return(NULL)
    div(class = "alert alert-warning py-2 px-3 mb-3", role = "status",
        icon("filter"), tags$strong(paste0(" ", paste(msgs, collapse = "; "), ", on every tab.")),
        " Change this with the switches on The Why tab.")
  })

  # keep country pickers in step with the filters
  observeEvent(excluded(), {
    # keep() removes left-out countries from a list
    keep <- function(x) setdiff(x, excluded_names())
    ls_ctry <- keep(countries_ls); all_ctry <- keep(sort(unique(yearly$country)))
    # pick() keeps the current choice if it's still available, otherwise uses the fallback
    pick <- function(cur, choices, fallback) if (isTRUE(cur %in% choices)) cur else fallback
    updateSelectInput(session, "cc_country", choices = ls_ctry, selected = pick(input$cc_country, ls_ctry, "Denmark"))
    updateSelectInput(session, "cc_compare", choices = c("Nobody" = "", ls_ctry), selected = pick(input$cc_compare, ls_ctry, ""))
    updateSelectizeInput(session, "why_find", choices = c("Type to search..." = "", ls_ctry),
                         selected = pick(input$why_find, ls_ctry, ""))
    updateSelectizeInput(session, "yy_countries", choices = all_ctry,
                         selected = intersect(input$yy_countries, all_ctry))
  }, ignoreInit = TRUE, ignoreNULL = FALSE)

  # ================================================================ 1. Scoreboard
  # countries with a score in the chosen period, highest first
  sb_data <- reactive({
    P() %>% filter(period == input$sb_period, !is.na(life_satisfaction)) %>%
      arrange(desc(life_satisfaction))
  })

  # the four headline boxes: average, highest, lowest, and number of countries
  output$vb_avg <- renderUI({
    d <- sb_data()
    value_box("Average score", sprintf("%.1f / 10", mean(d$life_satisfaction)),
              showcase = icon("scale-balanced"), p(class = "muted", "across countries, ", input$sb_period))
  })
  output$vb_top <- renderUI({
    d <- sb_data()
    value_box("Most satisfied", d$country[1], showcase = icon("face-laugh-beam"),
              p(sprintf("%.1f out of 10", d$life_satisfaction[1])))
  })
  output$vb_bottom <- renderUI({
    d <- sb_data()
    value_box("Least satisfied", d$country[nrow(d)], showcase = icon("face-frown-open"),
              p(sprintf("%.1f out of 10", d$life_satisfaction[nrow(d)])))
  })
  output$vb_n <- renderUI({
    value_box("Countries scored", nrow(sb_data()), showcase = icon("earth-americas"),
              p(class = "muted", "with a life-satisfaction score this period"))
  })

  # where the map should point, worked out for the size of the map window on this visitor's screen
  view_for <- function(iso) {
    w <- session$clientData$output_map_width; h <- session$clientData$output_map_height
    # if the size isn't known yet, use map_view()'s usual size
    if (!isTRUE(w > 0) || !isTRUE(h > 0)) return(map_view(iso))
    map_view(iso, w, h)
  }

  # the map: darker blue means more satisfied
  output$map <- renderPlotly({
    d <- sb_data()
    # start from the searched country, if there is one, so changing the period keeps it in view
    # (isolate: a new search moves the existing map, below, instead of redrawing it)
    found <- isolate(input$map_find) %||% ""
    view  <- view_for(found)
    plot_geo(d, source = "map") %>%
      add_trace(type = "choropleth", locations = ~iso3, z = ~life_satisfaction, key = ~country,
                colorscale = list(c(0, seq_blues[1]), c(.25, seq_blues[2]), c(.5, seq_blues[3]),
                                  c(.75, seq_blues[4]), c(1, seq_blues[5])),
                zmin = 4.5, zmax = 8.5,
                marker = list(line = list(color = "white", width = 0.5)),
                text = ~sprintf("<b>%s</b><br>%.1f out of 10<br>(%s)", country, life_satisfaction, score_basis),
                hoverinfo = "text",
                # the colour key sits on top of the map, in its top right corner
                colorbar = list(title = list(text = "Score<br>out of 10"), thickness = 12,
                                lenmode = "pixels", len = 310, x = 0.99, xanchor = "right",
                                y = 0.98, yanchor = "top", bgcolor = "rgba(255,255,255,0.88)")) %>%
      # dark outline around the searched country (see-through, so its colour still shows)
      add_trace(type = "choropleth", locations = list(found), z = list(1), inherit = FALSE,
                colorscale = list(c(0, "rgba(0,0,0,0)"), c(1, "rgba(0,0,0,0)")), showscale = FALSE,
                marker = list(line = list(color = ink, width = 2.5)), hoverinfo = "skip") %>%
      # "robinson" is a rounded world-map style common in atlases.
      # map_view() in global.R decides where the map points.
      layout(geo = list(
               projection = list(type = "robinson", rotation = list(lon = view$lon), scale = view$zoom),
               center = list(lon = view$lon, lat = view$lat),
               # these ranges give the drawing area the same shape as the window, so the map fills it
               lonaxis = list(range = view$lon_range), lataxis = list(range = view$lat_range),
               # detailed country shapes, so borders look right when zoomed in
               resolution = 50,
               # plain grey land with white borders, so the scored countries stand out
               showframe = FALSE, showcoastlines = FALSE, showland = TRUE, landcolor = "#efefef",
               showcountries = TRUE, countrycolor = "white", bgcolor = "rgba(0,0,0,0)"),
             margin = list(l = 0, r = 0, t = 0, b = 0)) %>%
      plotly_base() %>%
      event_register("plotly_click")
  })

  # move the map to a country (or back to the whole world) and outline it, without redrawing everything
  point_map_at <- function(iso) {
    view <- view_for(iso)
    plotlyProxy("map", session) %>%
      # trace 1 is the outline (plotly counts from 0, and trace 0 is the coloured countries)
      plotlyProxyInvoke("restyle", list(locations = list(list(iso))), list(1)) %>%
      plotlyProxyInvoke("relayout", list(
        geo.projection.rotation.lon = view$lon, geo.projection.scale = view$zoom,
        geo.center.lon = view$lon, geo.center.lat = view$lat,
        geo.lonaxis.range = view$lon_range, geo.lataxis.range = view$lat_range))
  }
  # searching for a country zooms to it; clearing the search shows the whole world
  observeEvent(input$map_find, point_map_at(input$map_find), ignoreInit = TRUE)
  # the "Whole world" button clears the search and zooms back out
  observeEvent(input$map_reset, {
    updateSelectizeInput(session, "map_find", selected = "")
    point_map_at("")
  })

  # one line about the searched country: its score, or why it has none
  output$map_note <- renderUI({
    iso <- input$map_find %||% ""
    if (!nzchar(iso)) return(NULL)
    name <- country_centers$country[country_centers$iso3 == iso]
    me   <- sb_data() %>% filter(iso3 == iso)
    div(class = "map-note", role = "status", tags$strong(name, .noWS = "after"),
        if (nrow(me)) sprintf(": %.1f out of 10 (%s)", me$life_satisfaction, me$score_basis)
        else if (iso %in% excluded()) ": left out by the switches on The Why tab"
        else sprintf(": no life-satisfaction score for %s", input$sb_period))
  })

  # the ranking: one dot per country, most satisfied at the top
  output$rank <- renderPlotly({
    d <- sb_data() %>% mutate(country = fct_reorder(country, life_satisfaction))
    plot_ly(d, x = ~life_satisfaction, y = ~country, key = ~country, source = "rank",
            type = "scatter", mode = "markers",
            marker = list(size = 10, color = col_main, line = list(color = "white", width = 2)),
            text = ~sprintf("<b>%s</b>: %.1f out of 10<br>(%s)", country, life_satisfaction, score_basis),
            hoverinfo = "text") %>%
      plotly_base(xaxis = axis_style("Life satisfaction (0-10)", range = c(4.3, 8.8)),
                  yaxis = axis_style("", tickfont = list(size = 11, color = ink_2), dtick = 1),
                  margin = list(l = 10, r = 10, t = 5, b = 40)) %>%
      event_register("plotly_click")
  })

  # clicking a country on the map or ranking opens its Country Card for the same period
  go_to_country <- function(ev) {
    if (is.null(ev) || is.null(ev$key)) return()
    ctry <- unlist(ev$key)[1]
    if (ctry %in% countries_ls) {
      updateSelectInput(session, "cc_country", selected = ctry)
      updateRadioButtons(session, "cc_period", selected = input$sb_period)
      nav_select("nav", "Country Card")
    }
  }
  # suppressWarnings: plotly warns until the plot has drawn once, which is harmless
  click <- function(src) suppressWarnings(event_data("plotly_click", source = src))
  observeEvent(click("map"),  go_to_country(click("map")))
  observeEvent(click("rank"), go_to_country(click("rank")))

  # ================================================================ 2. The Why
  # why_all = everything the Europe switch allows; why_data also applies the Colombia/Mexico switch.
  # (Comparing the two shows what Colombia and Mexico change; with Europe only on, they're already out.)
  why_all   <- reactive({
    base <- if (input$why_unit == "avg") country_avg else period
    if (europe_on()) base %>% filter(iso3 %in% europe_iso) else base
  })
  show_ghosts <- reactive(drop_on() && !europe_on())
  why_data  <- reactive({
    if (isTRUE(input$why_drop)) why_all() %>% filter(!iso3 %in% outlier_iso) else why_all()
  })
  # correlations: corrs follows the switches; corrs_all includes Colombia and Mexico; corrs_without never does
  corrs     <- reactive({ corr_table(why_data()) %>% filter(!is.na(r)) %>% arrange(r) })
  corrs_all <- reactive({ corr_table(why_all()) %>% filter(!is.na(r)) })
  corrs_without <- reactive({ corr_table(why_all() %>% filter(!iso3 %in% outlier_iso)) %>% filter(!is.na(r)) })

  # chart of each factor's correlation with life satisfaction
  output$corr_plot <- renderPlotly({
    d <- corrs() %>% mutate(short = factor(short, levels = short))
    p <- plot_ly(source = "corr")
    if (show_ghosts()) {
      # hollow markers: where each factor sat before Colombia and Mexico were removed
      ghost <- corrs_all() %>% filter(short %in% levels(d$short)) %>%
        mutate(short = factor(short, levels = levels(d$short)))
      p <- p %>% add_trace(
        data = ghost, x = ~r, y = ~short, customdata = ~var, type = "scatter", mode = "markers",
        name = paste("With", outlier_names),
        marker = list(size = 12, color = "rgba(0,0,0,0)", line = list(color = ink_2, width = 2)),
        text = ~sprintf("<b>%s</b><br>With %s: r = %.2f", label, outlier_names, r), hoverinfo = "text")
    }
    # one colour per theme; the line through each dot is its 95% confidence interval
    for (th in levels(factors$theme)) {
      dd <- d %>% filter(theme == th)
      if (nrow(dd) == 0) next
      p <- p %>% add_trace(
        data = dd, x = ~r, y = ~short, customdata = ~var, type = "scatter", mode = "markers", name = th,
        marker = list(size = 12, color = theme_cols[[th]], line = list(color = "white", width = 2)),
        error_x = list(type = "data", symmetric = FALSE, array = ~hi - r, arrayminus = ~r - lo,
                       color = theme_cols[[th]], thickness = 2, width = 0),
        text = ~sprintf("<b>%s</b><br>r = %.2f (95%% CI %.2f to %.2f)<br>%d data points", label, r, lo, hi, n),
        hoverinfo = "text")
    }
    p %>%
      plotly_base(xaxis = axis_style("Correlation with life satisfaction (r)", range = c(-1, 1),
                                     zeroline = TRUE, zerolinecolor = "#999999", zerolinewidth = 1),
                  yaxis = axis_style("", categoryorder = "array", categoryarray = levels(d$short)),
                  legend = list(orientation = "h", y = -0.2, x = 0, yanchor = "top"),
                  margin = list(l = 10, r = 10, t = 10, b = 40)) %>%
      event_register("plotly_click")
  })

  # clicking a factor shows the countries behind it
  observeEvent(click("corr"), {
    v <- unlist(click("corr")$customdata)[1]
    if (!is.null(v)) updateSelectInput(session, "why_var", selected = v)
  })

  # heading for the scatter chart, with the correlation
  output$why_title <- renderUI({
    r <- corrs() %>% filter(var == input$why_var)
    txt <- if (nrow(r)) sprintf(" (r = %.2f, %d data points)", r$r, r$n) else " (too little data)"
    if (nrow(r) && show_ghosts()) {
      r_all <- corrs_all() %>% filter(var == input$why_var)
      txt <- sprintf(" (r = %.2f without %s; %.2f with them)", r$r, outlier_names, r_all$r)
    }
    tagList(tags$strong(label_of(input$why_var)), tags$span(class = "muted", txt))
  })

  # explain when the searched country can't be shown on the current scatter
  output$why_find_note <- renderUI({
    found <- input$why_find
    if (!nzchar(found %||% "")) return(NULL)
    if (europe_on() && found %in% excluded_names())
      return(tags$small(class = "muted", found, " is hidden because \"Europe only\" is on."))
    if (drop_on() && found %in% outlier_countries)
      return(tags$small(class = "muted", found, " is hidden because \"Leave out Colombia and Mexico\" is on."))
    v <- input$why_var
    has <- why_data() %>% filter(country == found, !is.na(life_satisfaction), !is.na(.data[[v]]))
    if (nrow(has) == 0)
      tags$small(class = "muted", found, " has no data for ", tolower(label_of(v)), " and life satisfaction together.")
  })

  # scatter chart: the chosen factor against life satisfaction
  output$why_scatter <- renderPlotly({
    v <- input$why_var
    d <- why_data() %>% filter(!is.na(life_satisfaction), !is.na(.data[[v]])) %>%
      mutate(x = .data[[v]],
             who = if (input$why_unit == "avg") country else paste0(country, ", ", period))
    th <- as.character(factors$theme[factors$var == v])
    hover_txt <- function(dd) sprintf("<b>%s</b><br>%s: %s<br>Life satisfaction: %.1f",
                                      dd$who, label_of(v), fmt_val(dd$x, v), dd$life_satisfaction)

    # separate the searched country (hit) from everyone else (rest)
    found  <- input$why_find
    is_hit <- nzchar(found %||% "") & d$country == found
    rest   <- d[!is_hit, ]
    hit    <- d[is_hit, ]

    p <- plot_ly(rest, x = ~x, y = ~life_satisfaction, type = "scatter", mode = "markers", name = "Countries",
                 marker = list(size = 10, color = theme_cols[[th]],
                               opacity = if (nrow(hit)) 0.45 else 0.85,   # fade the rest while one is found
                               line = list(color = "white", width = 2)),
                 text = hover_txt(rest), hoverinfo = "text")
    # dotted trend line, only when there are enough points
    if (nrow(d) >= 8) {
      fit <- lm(life_satisfaction ~ x, data = d)
      xs  <- seq(min(d$x), max(d$x), length.out = 50)
      p <- p %>% add_lines(x = xs, y = predict(fit, data.frame(x = xs)), name = "Trend",
                           line = list(color = ink_2, width = 2, dash = "dot"), hoverinfo = "skip",
                           inherit = FALSE)
    }
    # the searched country: larger, dark, ringed, drawn last so it sits on top
    if (nrow(hit)) {
      p <- p %>% add_trace(data = hit, x = ~x, y = ~life_satisfaction, type = "scatter", mode = "markers",
                           name = found, inherit = FALSE,
                           marker = list(size = 18, color = ink, line = list(color = "white", width = 3)),
                           text = hover_txt(hit), hoverinfo = "text")
    }

    # Labels are annotations, not hover text, so they stay on screen while you hover other points.
    # Colombia and Mexico are always named while they're included, so their pull is visible.
    note <- function(dd, bold) map(seq_len(nrow(dd)), function(i) list(
      x = dd$x[i], y = dd$life_satisfaction[i],
      text = if (bold) paste0("<b>", dd$who[i], "</b>") else dd$who[i],
      showarrow = TRUE, arrowhead = 0, arrowcolor = if (bold) ink else ink_2, arrowwidth = if (bold) 1.5 else 1,
      ax = -34, ay = if (bold) -30 else -22,
      bgcolor = if (bold) "rgba(255,255,255,0.92)" else NULL,
      bordercolor = if (bold) ink else NULL, borderpad = if (bold) 4 else 0,
      font = list(size = if (bold) 13 else 11, color = ink)))
    labels <- c(note(rest %>% filter(iso3 %in% outlier_iso), FALSE), note(hit, TRUE))

    p %>% plotly_base(xaxis = axis_style(label_of(v)), yaxis = axis_style("Life satisfaction (0-10)"),
                      showlegend = FALSE, annotations = labels,
                      margin = list(l = 50, r = 10, t = 10, b = 50))
  })

  # the summary in words under the charts
  output$why_takeaway <- renderUI({
    d <- corrs()
    # the strongest factor in each theme
    top_by_theme <- d %>% group_by(theme) %>% slice_max(abs(r), n = 1) %>% ungroup() %>% arrange(desc(abs(r)))
    bullets <- map(seq_len(nrow(top_by_theme)), function(i) {
      t <- top_by_theme[i, ]
      tags$li(tags$span(class = "theme-dot", style = paste0("background:", theme_cols[[as.character(t$theme)]])),
              tags$strong(as.character(t$theme), .noWS = "after"), sprintf(": %s (r = %.2f)", t$short, t$r))
    })

    # How much Colombia and Mexico move each result (always shown, whichever way the switch is set)
    shifts <- corrs_all() %>% select(short, var, r_with = r) %>%
      inner_join(corrs_without() %>% select(var, r_without = r), by = "var") %>%
      mutate(shift = r_without - r_with) %>%
      filter(abs(shift) >= 0.1) %>% arrange(desc(abs(shift)))
    # factors whose link changes direction without Colombia and Mexico
    flipped <- shifts %>% filter(sign(r_with) != sign(r_without))
    shift_note <- if (nrow(shifts)) tagList(
      tags$p(tags$strong(sprintf("What %s change:", outlier_names)),
             " these two have by far the highest homicide rates and some of the highest life satisfaction, so they pull on several results. ",
             if (nrow(flipped)) sprintf("Leaving them out flips the direction of %s.", paste(tolower(flipped$short), collapse = " and "))),
      tags$ul(map(seq_len(nrow(shifts)), function(i) tags$li(
        tags$strong(shifts$short[i], .noWS = "after"),
        sprintf(": r = %.2f with them, %.2f without", shifts$r_with[i], shifts$r_without[i]))))
    )

    card(card_body(
      tags$p(tags$strong(if (europe_on()) "The strongest link in each theme (European countries only):" else if (drop_on())
        sprintf("The strongest link in each theme (without %s):", outlier_names) else
        "The strongest link in each theme:")),
      tags$ul(bullets),
      shift_note,
      tags$small(class = "muted", "Wide intervals mean few countries have both measures, so treat those with care.")
    ))
  })

  # ================================================================ 3. On the Move
  # "Follow a country" lists only countries that appear in the chart: those with both life satisfaction
  # and the chosen measure in at least one period (updated when the measure or the filters change)
  move_countries <- reactive({
    v <- req(input$move_x)
    P() %>% filter(!is.na(life_satisfaction), !is.na(.data[[v]])) %>%
      distinct(country) %>% pull() %>% sort()
  })
  # the followed country that just dropped off the list, if any, so we can explain what happened to it
  move_dropped <- reactiveVal(NULL)

  observeEvent(list(input$move_x, excluded()), {
    has_data <- move_countries()
    cur <- input$move_highlight %||% "None"
    if (cur != "None" && !cur %in% has_data) {
      # the followed country has just lost its place: remember its name
      move_dropped(cur)
    } else if (isTRUE(move_dropped() %in% has_data)) {
      # it's back on the list, so there's nothing left to explain
      move_dropped(NULL)
    }
    # keep following the same country if it's still in the list
    updateSelectInput(session, "move_highlight", choices = c("None", has_data),
                      selected = if (cur %in% has_data) cur else "None")
  })
  # picking another country clears the message about the old one
  observeEvent(input$move_highlight, if (input$move_highlight %in% move_countries()) move_dropped(NULL))

  # explanation under the dropdown: why a country isn't listed, or why it has just gone
  output$move_why <- renderUI({
    listed  <- move_countries()
    measure <- label_of(input$move_x)
    everyone <- sort(unique(yearly$country))
    # sort the missing countries by reason
    switched_off <- intersect(everyone, excluded_names())
    no_score     <- setdiff(everyone, c(countries_ls, switched_off))
    no_measure   <- setdiff(countries_ls, c(listed, switched_off))

    # message about the country that was being followed
    gone <- move_dropped()
    gone_note <- if (!is.null(gone)) div(
      class = "alert alert-warning py-2 px-3 mb-2", role = "status",
      tags$strong(gone), " is no longer listed because ",
      if (gone %in% switched_off) "it's left out by the switches on The Why tab."
      else tagList("it has no data for ", tags$strong(measure), " in a period when it also has a life-satisfaction score."))

    # one bullet per reason, skipping reasons that don't apply to any country
    reason <- function(why, who) if (length(who))
      tags$li(tags$strong(why, .noWS = "after"), ": ", paste(who, collapse = ", "))

    tagList(
      gone_note,
      tags$small(class = "muted", "Only countries with both this measure and a life-satisfaction score in the same period are listed."),
      tags$details(
        class = "small",
        tags$summary("Why isn't my country listed?"),
        tags$ul(class = "mb-1",
          reason(paste0("No data for \"", measure, "\" alongside a life-satisfaction score"), no_measure),
          reason("No life-satisfaction score in any period", no_score),
          reason("Left out by the switches on The Why tab", switched_off)),
        "Any other country isn't in the OECD data this app uses.")
    )
  })

  # animated bubble chart: one frame per period
  output$move_plot <- renderPlotly({
    v  <- input$move_x
    hl <- input$move_highlight
    # One trace for every country (plotly only animates traces present in the first frame),
    # with the followed country coloured and enlarged inside it and drawn last so it sits on top.
    d <- P() %>% filter(!is.na(life_satisfaction), !is.na(.data[[v]])) %>%
      mutate(x = .data[[v]], period = factor(period, levels = periods),
             followed = country == hl,
             col  = if_else(followed, col_main, col_muted),
             size = if_else(followed, 24, 15)) %>%
      arrange(period, followed)
    # fix the axis range, with a little room at each end, so it doesn't jump between frames
    xr <- range(d$x); pad <- diff(xr) * 0.06
    plot_ly(d, x = ~x, y = ~life_satisfaction, frame = ~period, ids = ~country,
            type = "scatter", mode = "markers",
            marker = list(size = ~size, color = ~col, opacity = 0.9, line = list(color = "white", width = 2)),
            text = ~sprintf("<b>%s</b> (%s)<br>%s: %s<br>Life satisfaction: %.1f",
                            country, period, label_of(v), fmt_val(x, v), life_satisfaction),
            hoverinfo = "text") %>%
      animation_opts(frame = 1400, transition = 900, redraw = FALSE, easing = "cubic-in-out") %>%
      # the left padding keeps the first label clear of the Play and Pause buttons
      animation_slider(currentvalue = list(prefix = "Period: ", font = list(color = ink)), len = 0.9,
                       pad = list(t = 40, l = 45)) %>%
      animation_button(label = "Play") %>%
      plotly_base(xaxis = axis_style(label_of(v), range = c(xr[1] - pad, xr[2] + pad)),
                  yaxis = axis_style("Life satisfaction (0-10)", range = c(4.3, 8.8)),
                  showlegend = FALSE,
                  margin = list(l = 50, r = 30, t = 10, b = 50)) %>%
      # add the fading line, the repeat and the Pause button (move_script is in global.R)
      htmlwidgets::onRender(move_script, data = list(
        follow   = if (hl == "None") "" else hl,       # the country the line follows
        colour   = col_main,
        periods  = as.list(as.character(unique(d$period))),
        move     = 900,                                # time to glide from one period to the next
        wait     = 500,                                # pause on each period
        lastWait = 3000,                               # pause on the last period before starting again
        fade     = 2800))                              # the line fades during that last pause, and is gone just before it ends
  })

  # says which periods the followed country appears in
  output$move_note <- renderUI({
    hl <- input$move_highlight
    if (hl == "None") return(tags$small(class = "muted", "Pick a country to follow it in blue."))
    have <- P() %>% filter(country == hl, !is.na(life_satisfaction), !is.na(.data[[input$move_x]])) %>% pull(period)
    if (length(have) == 0) {
      tags$small(class = "muted", tags$strong(hl), " has no data for this pairing. Try another measure.")
    } else {
      tags$small(tags$span(class = "theme-dot", style = paste0("background:", col_main)),
                 tags$strong(hl, .noWS = "after"), ": shown in ", paste(have, collapse = ", "))
    }
  })

  # ================================================================ 3b. Year by Year
  # label and number format for the chosen measure
  yy_label <- function(v) if (v == "life_satisfaction") "Life satisfaction (0-10)" else label_of(v)
  yy_fmt   <- function(x, v) if (v == "life_satisfaction") sprintf("%.2f / 10", x) else fmt_val(x, v)

  # Each country keeps its colour while it stays selected (colour follows the country, not its position)
  yy_slots <- reactiveVal(setNames(integer(0), character(0)))
  observeEvent(input$yy_countries, {
    cur  <- yy_slots()
    keep <- cur[names(cur) %in% input$yy_countries]
    for (ctry in setdiff(input$yy_countries, names(keep))) {
      keep[ctry] <- setdiff(seq_along(series_cols), keep)[1]
    }
    yy_slots(keep)
  }, ignoreNULL = FALSE)

  # year choices show how many countries have data, so it's clear which years compare fairly
  # (recounted when the measure or the country filters change)
  yy_last_var <- NULL
  observeEvent(list(input$yy_var, excluded()), {
    # req() waits here until a measure has been chosen
    v <- req(input$yy_var)
    # remember the measure, so we can tell a new measure from a filter change
    same_var <- identical(v, yy_last_var)
    yy_last_var <<- v
    counts <- Y() %>% filter(!is.na(.data[[v]])) %>% count(year)
    ch <- setNames(counts$year, sprintf("%d (%d countries)", counts$year, counts$n))
    good <- counts$year[counts$n >= 10]
    if (length(good) < 2) good <- counts$year
    # a filter change keeps the years already picked; a new measure starts from its widest fair pair
    pick <- function(cur, fallback) if (same_var && isTRUE(cur %in% counts$year)) cur else fallback
    updateSelectInput(session, "yy_a", choices = ch, selected = pick(input$yy_a, min(good)))
    updateSelectInput(session, "yy_b", choices = ch, selected = pick(input$yy_b, max(good)))
  })

  # chart heading, naming any chosen country that has no data
  output$yy_title <- renderUI({
    v <- input$yy_var
    n_years <- Y() %>% filter(country %in% input$yy_countries, !is.na(.data[[v]])) %>%
      count(country)
    tagList(tags$strong(yy_label(v)), tags$span(class = "muted", " by year"),
            if (nrow(n_years) < length(input$yy_countries))
              tags$span(class = "muted", sprintf(" (no data for: %s)",
                        paste(setdiff(input$yy_countries, n_years$country), collapse = ", "))))
  })

  # the line chart
  output$yy_lines <- renderPlotly({
    req(length(input$yy_countries) > 0)
    v <- input$yy_var
    slots <- yy_slots()
    d <- Y() %>% filter(country %in% input$yy_countries, !is.na(.data[[v]])) %>%
      transmute(country, year, value = .data[[v]]) %>% arrange(country, year)
    validate(need(nrow(d) > 0, "None of these countries have data for this measure."))

    p <- plot_ly()
    for (ctry in intersect(input$yy_countries, unique(d$country))) {
      dc  <- d %>% filter(country == ctry)
      col <- series_cols[slots[[ctry]]]
      # split the line into back-to-back pairs (solid) and pairs that jump a gap (dashed)
      solid_x <- solid_y <- dash_x <- dash_y <- c()
      if (nrow(dc) > 1) for (i in seq_len(nrow(dc) - 1)) {
        xs <- c(dc$year[i], dc$year[i + 1], NA); ys <- c(dc$value[i], dc$value[i + 1], NA)
        if (dc$year[i + 1] - dc$year[i] == 1) { solid_x <- c(solid_x, xs); solid_y <- c(solid_y, ys) }
        else { dash_x <- c(dash_x, xs); dash_y <- c(dash_y, ys) }
      }
      if (length(solid_x)) p <- p %>% add_trace(x = solid_x, y = solid_y, type = "scatter", mode = "lines",
        line = list(color = col, width = 2), legendgroup = ctry, showlegend = FALSE, hoverinfo = "skip", connectgaps = FALSE)
      if (length(dash_x)) p <- p %>% add_trace(x = dash_x, y = dash_y, type = "scatter", mode = "lines",
        line = list(color = col, width = 2, dash = "dash"), opacity = 0.6, legendgroup = ctry, showlegend = FALSE,
        hoverinfo = "skip", connectgaps = FALSE)
      p <- p %>% add_trace(data = dc, x = ~year, y = ~value, type = "scatter", mode = "markers", name = ctry,
        legendgroup = ctry, marker = list(size = 9, color = col, line = list(color = "white", width = 2)),
        text = ~sprintf("<b>%s</b> %d<br>%s", country, year, yy_fmt(value, v)), hoverinfo = "text")
    }

    # ---- country names at the ends of the lines (these replace the legend)
    # the last real value of each country, which is where its line ends
    ends <- d %>% group_by(country) %>% slice_max(year, n = 1) %>% ungroup()
    # set the height of the chart by hand, so we know how much room a label needs
    yr   <- range(d$value)
    pad  <- if (diff(yr) > 0) diff(yr) * 0.08 else max(abs(yr[1]) * 0.05, 0.5)
    yr   <- yr + c(-pad, pad)
    # the chart is about 400 pixels tall and a label needs about 28 of them
    gap  <- diff(yr) * 28 / 400
    ends$label_y <- spread_labels(ends$value, gap, yr[1] + gap / 2, yr[2] - gap / 2)
    # each label is a box outlined in the line's colour, joined to the end of the line
    labels <- map(seq_len(nrow(ends)), function(i) {
      col <- series_cols[slots[[ends$country[i]]]]
      list(text = paste0("<b>", ends$country[i], "</b>"), font = list(size = 12, color = ink),
           # x, y = the end of the line; ax, ay = where the label sits, to the right of the chart
           x = ends$year[i], y = ends$value[i], xref = "x", yref = "y",
           ax = 2023.75, ay = ends$label_y[i], axref = "x", ayref = "y", xanchor = "left",
           # the connector is thin and grey, so it can't be mistaken for data
           showarrow = TRUE, arrowhead = 0, arrowwidth = 1, arrowcolor = "#999999", standoff = 6,
           bgcolor = "white", bordercolor = col, borderwidth = 2, borderpad = 3)
    })

    p %>% plotly_base(xaxis = axis_style("", range = c(2009.5, 2023.5), dtick = 1),
                      yaxis = axis_style(yy_label(v), range = yr),
                      showlegend = FALSE, annotations = labels,
                      # the wide right margin leaves room for the country names
                      hovermode = "closest", margin = list(l = 60, r = 140, t = 10, b = 30))
  })

  # countries with data in both years; A and B are the two values, change = B minus A
  yy_pair <- reactive({
    req(input$yy_a, input$yy_b)
    v <- input$yy_var; a <- as.numeric(input$yy_a); b <- as.numeric(input$yy_b)
    validate(need(a != b, "Pick two different years."))
    d <- Y() %>% filter(year %in% c(a, b), !is.na(.data[[v]]))
    # right after the measure changes, the old years may have no data: wait for the year menus to update
    req(all(c(a, b) %in% d$year))
    d %>% select(country, year, value = all_of(v)) %>%
      pivot_wider(names_from = year, values_from = value, names_prefix = "y") %>%
      rename(A = !!paste0("y", a), B = !!paste0("y", b)) %>%
      filter(!is.na(A), !is.na(B)) %>%
      mutate(change = B - A)
  })

  # summary in words: how many rose, plus the biggest rise and fall
  output$yy_summary <- renderUI({
    d <- yy_pair(); v <- input$yy_var
    if (input$yy_a == input$yy_b) return(tags$p(class = "muted", "Pick two different years."))
    if (nrow(d) == 0) return(tags$p(class = "muted", "No country has data in both of these years."))
    up <- d %>% slice_max(change, n = 1, with_ties = FALSE); dn <- d %>% slice_min(change, n = 1, with_ties = FALSE)
    tags$p(sprintf("%d of %d countries went up from %s to %s. ", sum(d$change > 0), nrow(d), input$yy_a, input$yy_b),
           tags$br(),
           tags$strong("Biggest rise: "), sprintf("%s (%+.2f). ", up$country, up$change),
           tags$strong("Biggest fall: "), sprintf("%s (%+.2f).", dn$country, dn$change))
  })

  # one row per country: an arrow from year A (hollow dot) to year B (arrowhead)
  output$yy_dumbbell <- renderPlotly({
    d <- yy_pair(); v <- input$yy_var
    validate(need(input$yy_a != input$yy_b, "Pick two different years."),
             need(nrow(d) > 0, "No country has data in both of these years."))
    d <- d %>% arrange(change)

    # the three things a country can do: its legend text, colour and marker shape
    # (a triangle is centred on the value, so its point runs slightly ahead of it)
    moves <- list(
      list(rows = d %>% filter(change > 0),  name = "went up",   col = col_main,    symbol = "triangle-right"),
      list(rows = d %>% filter(change < 0),  name = "went down", col = col_compare, symbol = "triangle-left"),
      list(rows = d %>% filter(change == 0), name = "no change", col = ink_2,       symbol = "circle"))
    # leave out any direction that no country took
    moves <- keep(moves, function(m) nrow(m$rows) > 0)

    p <- plot_ly()
    # the arrow shafts go first, so the dots and arrowheads are drawn on top
    for (m in moves) {
      p <- p %>% add_segments(data = m$rows, x = ~A, xend = ~B, y = ~country, yend = ~country, showlegend = FALSE,
                              line = list(color = m$col, width = 2.5), hoverinfo = "skip")
    }
    # where each country started
    p <- p %>% add_trace(data = d, x = ~A, y = ~country, type = "scatter", mode = "markers", name = input$yy_a,
                         marker = list(size = 9, color = "white", line = list(color = ink_2, width = 2)),
                         text = ~sprintf("<b>%s</b> %s: %s", country, input$yy_a, yy_fmt(A, v)), hoverinfo = "text")
    # where each country ended up
    for (m in moves) {
      p <- p %>% add_trace(data = m$rows, x = ~B, y = ~country, type = "scatter", mode = "markers",
                           name = paste0(input$yy_b, ", ", m$name),
                           marker = list(size = 15, color = m$col, symbol = m$symbol,
                                         line = list(color = "white", width = 1)),
                           text = ~sprintf("<b>%s</b> %s: %s<br>change: %+.2f", country, input$yy_b, yy_fmt(B, v), change),
                           hoverinfo = "text")
    }
    # a small white dot in the middle of each arrowhead marks the exact value
    p <- p %>% add_trace(data = d, x = ~B, y = ~country, type = "scatter", mode = "markers", name = "exact value",
                         marker = list(size = 3, color = "white"), showlegend = FALSE, hoverinfo = "skip")
    p %>% plotly_base(xaxis = axis_style(yy_label(v)),
                      # biggest fall at the bottom, biggest rise at the top
                      yaxis = axis_style("", dtick = 1, tickfont = list(size = 11, color = ink_2),
                                         categoryorder = "array", categoryarray = d$country),
                      # clicking the legend does nothing, so an arrowhead can't vanish and leave its line behind
                      legend = list(orientation = "h", y = 1.04, x = 0, itemclick = FALSE, itemdoubleclick = FALSE),
                      margin = list(l = 10, r = 10, t = 30, b = 40))
  })

  # ================================================================ 4. Country Card
  # the big score, its rank, the years behind it, and the comparison country
  output$cc_hero <- renderUI({
    d <- P() %>% filter(period == input$cc_period, !is.na(life_satisfaction)) %>%
      mutate(rank = min_rank(desc(life_satisfaction)))
    me <- d %>% filter(country == input$cc_country)
    if (nrow(me) == 0) {
      return(tagList(tags$h4(input$cc_country),
                     tags$p(class = "muted", "No life-satisfaction score for ", input$cc_period, ". Try another period.")))
    }
    # comparison line, only when a second country is picked
    vs <- NULL
    if (nzchar(input$cc_compare)) {
      other <- d %>% filter(country == input$cc_compare)
      vs <- if (nrow(other)) {
        diff <- me$life_satisfaction - other$life_satisfaction
        tags$p(tags$span(class = "theme-dot", style = paste0("background:", col_compare)),
               sprintf("%s: %.1f (#%d; %s). ", input$cc_compare, other$life_satisfaction, other$rank, other$score_basis),
               if (abs(diff) < 0.05) "Dead heat!" else sprintf("%s is %.1f points %s.", input$cc_country, abs(diff),
                                                               if (diff > 0) "happier" else "less happy"))
      } else tags$p(class = "muted", input$cc_compare, " has no score for this period.")
    }
    tagList(
      tags$h4(tags$span(class = "theme-dot", style = paste0("background:", col_main)), input$cc_country),
      div(class = "hero-num", sprintf("%.1f", me$life_satisfaction), tags$small("/ 10")),
      div(class = "hero-sub", sprintf("#%d of %d countries in %s", me$rank, nrow(d), input$cc_period)),
      tags$small(class = "muted", sprintf("Score based on: %s", me$score_basis)),
      tags$br(), vs
    )
  })

  # small line chart of the score over the years
  output$cc_trend <- renderPlotly({
    who <- c(input$cc_country, if (nzchar(input$cc_compare)) input$cc_compare)
    d <- Y() %>% filter(country %in% who, !is.na(life_satisfaction)) %>%
      mutate(country = factor(country, levels = who))
    plot_ly(d, x = ~year, y = ~life_satisfaction, color = ~country,
            colors = setNames(c(col_main, col_compare)[seq_along(who)], who),
            type = "scatter", mode = "lines+markers",
            line = list(width = 2), marker = list(size = 8, line = list(color = "white", width = 2)),
            text = ~sprintf("<b>%s</b> %d: %.2f", country, year, life_satisfaction), hoverinfo = "text") %>%
      plotly_base(xaxis = axis_style("", range = c(2009.5, 2023.5), dtick = 2),
                  yaxis = axis_style("", range = c(4.3, 8.8)),
                  showlegend = length(who) > 1, legend = list(orientation = "h", y = -0.2),
                  margin = list(l = 30, r = 10, t = 10, b = 30))
  })

  # where the chosen countries fall on every factor (only they are drawn,
  # but their positions are still worked out against every country with data)
  output$cc_strip <- renderPlotly({
    who <- c(input$cc_country, if (nzchar(input$cc_compare)) input$cc_compare)
    d <- P() %>% filter(period == input$cc_period) %>%
      select(country, all_of(factors$var)) %>%
      pivot_longer(-country, names_to = "var", values_to = "value") %>%
      filter(!is.na(value)) %>%
      # turn each value into a percentile, so different units can share one axis
      group_by(var) %>% mutate(pct = 100 * percent_rank(value)) %>% ungroup() %>%
      left_join(factors, by = "var") %>%
      mutate(short = factor(short, levels = rev(factors$short)),
             hover = sprintf("<b>%s</b><br>%s: %s<br>more than %.0f%% of countries", country, label, fmt_val(value, var), pct))

    # one set of dots per chosen country
    p <- plot_ly()
    for (i in seq_along(who)) {
      dd <- d %>% filter(country == who[i])
      if (nrow(dd) == 0) next
      p <- p %>% add_trace(data = dd, x = ~pct, y = ~short, type = "scatter", mode = "markers", name = who[i],
                           marker = list(size = 16, color = c(col_main, col_compare)[i],
                                         line = list(color = "white", width = 2)),
                           text = ~hover, hoverinfo = "text")
    }
    # factors each chosen country has no data for, listed under the chart
    no_data <- map(who, function(w) {
      missing <- setdiff(factors$short, d$short[d$country == w])
      if (length(missing)) paste0("No ", input$cc_period, " data for ", w, ": ", paste(missing, collapse = ", "))
    }) %>% compact() %>% unlist()
    p %>% plotly_base(
      xaxis = axis_style("Percentile among countries (0 = least, 100 = most)", range = c(-4, 104)),
      # the fixed range keeps a row for every factor, even one with no dots
      yaxis = axis_style("", categoryorder = "array", categoryarray = levels(d$short),
                         range = c(-0.5, nlevels(d$short) - 0.5)),
      showlegend = TRUE, legend = list(orientation = "h", y = 1.06, x = 0),
      margin = list(l = 10, r = 10, t = 30, b = 90),
      annotations = if (length(no_data)) list(list(
        text = paste(no_data, collapse = "<br>"), align = "left",
        x = 0, y = 0, yshift = -48, yanchor = "top", xref = "paper", yref = "paper", showarrow = FALSE, xanchor = "left",
        font = list(size = 11, color = ink_2))) else list())
  })

  # ================================================================ 5. Guess the Score
  # what the game remembers: shuffled order, current round, locked or not, guess, and score so far
  game <- reactiveValues(order = sample(nrow(game_pool)), i = 1, locked = FALSE,
                         guess = NULL, total = 0, rounds = 0, errors = numeric(0))
  # the current mystery country
  mystery <- reactive(G()[game$order[game$i], ])

  # the switch changes the pool of mystery countries, so deal a fresh shuffle (score is kept)
  observeEvent(excluded(), {
    game$order <- sample(nrow(G())); game$i <- 1; game$locked <- FALSE
    updateSliderInput(session, "guess", value = 5)
  }, ignoreInit = TRUE, ignoreNULL = FALSE)

  # round number
  output$game_header <- renderUI(tags$strong(sprintf("Mystery country #%d", game$rounds + !game$locked)))

  # one box per clue, saying whether it's above or below average
  output$game_clues <- renderUI({
    m <- mystery()
    boxes <- map(clue_vars, function(v) {
      val <- m[[v]]; avg <- clue_avg()[[v]]
      div(class = "clue",
          div(class = "clue-label", label_of(v)),
          div(class = "clue-val", fmt_val(val, v)),
          div(class = "clue-avg", if (is.na(val)) "not measured here" else
            sprintf("%s the average (%s)", if (val >= avg) "above" else "below", fmt_val(avg, v))))
    })
    do.call(layout_columns, c(list(col_widths = c(4, 4, 4)), boxes))
  })

  # lock in: measure how far off the guess is and add the points
  observeEvent(input$lock, {
    if (game$locked) return()
    err <- abs(input$guess - mystery()$life_satisfaction)
    game$locked <- TRUE
    game$guess  <- input$guess   # remembered, so moving the slider afterwards can't change the result
    game$rounds <- game$rounds + 1
    game$errors <- c(game$errors, err)
    game$total  <- game$total + max(0, round(100 - 40 * err))
  })

  # next round: move to the next country, reshuffling after the last one
  observeEvent(input$next_round, {
    game$i <- game$i + 1
    if (game$i > length(game$order)) { game$order <- sample(nrow(G())); game$i <- 1 }
    game$locked <- FALSE
    updateSliderInput(session, "guess", value = 5)
  })

  # the answer and points, shown only after locking in
  output$game_reveal <- renderUI({
    if (!game$locked) return(NULL)
    m <- mystery(); err <- tail(game$errors, 1); pts <- max(0, round(100 - 40 * err))
    verdict <- if (err < 0.3) "Bullseye!" else if (err < 0.8) "So close." else if (err < 1.5) "Not bad." else "Way off, but now you know!"
    div(class = "alert alert-light reveal", role = "status",
        tags$strong(verdict), sprintf(" It was %s (%s), scoring ", m$country, m$period),
        tags$strong(sprintf("%.1f", m$life_satisfaction)),
        sprintf(" out of 10. You guessed %.1f, so you were %.1f off: +%d points.", game$guess, err, pts))
  })

  # running total and average miss
  output$game_score <- renderUI({
    if (game$rounds == 0) return(tags$p(class = "muted", "Make your first guess."))
    tagList(
      div(class = "hero-num", game$total),
      div(class = "hero-sub", sprintf("points after %d round%s", game$rounds, if (game$rounds == 1) "" else "s")),
      tags$br(),
      tags$p(sprintf("On average you're %.1f points away from the real score.", mean(game$errors)))
    )
  })

  # ================================================================ 6. About
  # heatmap: blue = has data, grey = missing; countries with the most data at the top
  output$coverage_plot <- renderPlot({
    cov <- COV() %>% mutate(present = 1L) %>%
      # add the missing combinations, so gaps show up as grey
      complete(country, year = 2010:2023, source, fill = list(present = 0L)) %>%
      group_by(country) %>% mutate(total = sum(present)) %>% ungroup() %>%
      mutate(country = fct_reorder(country, total),
             source = factor(source, levels = c("Education", "Safety", "Health", "Social connection", "Life satisfaction")))
    ggplot(cov, aes(year, country, fill = factor(present))) +
      geom_tile(color = "white", linewidth = 0.4) +
      facet_wrap(~ source, nrow = 1) +
      scale_fill_manual(values = c(`0` = "#efefef", `1` = col_main), labels = c("Missing", "Has data"), name = NULL) +
      scale_x_continuous(breaks = c(2010, 2016, 2022)) +
      labs(x = NULL, y = NULL) +
      theme_minimal(base_size = 11) +
      theme(panel.grid = element_blank(), legend.position = "top",
            strip.text = element_text(face = "bold", color = ink),
            axis.text = element_text(color = ink_2))
  })

  # searchable table, one row per country per period
  output$table <- renderDT({
    d <- P() %>% select(Country = country, Period = period, `Life satisfaction` = life_satisfaction,
                           all_of(setNames(factors$var, factors$label)))
    datatable(d, rownames = FALSE, filter = "top",
              options = list(pageLength = 10, scrollX = TRUE)) %>%
      formatRound(columns = 3:ncol(d), digits = 1)
  })
}
