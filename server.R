# ============================================================
# SERVER: ONE BLOCK PER PAGE
# ============================================================
# bindCache(): the data never changes while the app runs, so a chart for the same inputs is
# computed once and then served from the cache, to every user.

season_axis <- function(from, to) {
  step <- if (to - from > 10) 4 else if (to - from > 4) 2 else 1
  scale_x_continuous(breaks = seq(from, to, by = step), labels = season_label)
}

server <- function(input, output, session) {

  # ==========================================================
  # MAP ----
  # ==========================================================

  mp_matches <- reactive({
    req(input$mp_league, input$mp_seasons)
    data <- matches |>
      filter(
        season_start >= first(input$mp_seasons),
        season_start <= last(input$mp_seasons)
      )
    if (input$mp_league != "all") data <- filter(data, league == input$mp_league)
    data
  })

  mp_cities <- reactive(city_goals(mp_matches())) |>
    bindCache(input$mp_league, input$mp_seasons)

  mp_place <- reactive({
    if (input$mp_league == "all") "All seven leagues" else str_glue("{input$mp_league} ({league_countries[[input$mp_league]]})")
  })

  output$mp_title <- renderText({
    str_glue("{mp_place()}, {season_range_label(input$mp_seasons)}: goals by city")
  })

  output$mp_vb_goals <- renderText(fmt_num(sum(mp_cities()$goals), 0))
  output$mp_vb_cities <- renderText(fmt_num(nrow(mp_cities()), 0))
  output$mp_vb_top <- renderText({
    cities <- mp_cities()
    if (nrow(cities) == 0) return("–")
    slice_max(cities, goals, n = 1, with_ties = FALSE)$city
  })

  output$mp_map <- renderPlotly({
    cities <- mp_cities()
    need_rows(cities)

    bounds <- map_bounds(cities$lat, cities$lon)

    # Circle area grows with the value: the diameter with its square root
    size_value <- cities[[input$mp_size]]
    if (input$mp_size == "goals") {
      sizes <- 7 + 38 * sqrt(size_value / max(size_value))
    } else {
      spread <- max(diff(range(size_value)), 0.01)
      sizes <- 7 + 30 * (size_value - min(size_value)) / spread
    }

    cities <- cities |>
      mutate(
        size = sizes,
        text = str_glue(
          "<b>{city}</b><br>{clubs}<br>",
          "{fmt_num(goals, 0)} goals in {fmt_num(matches, 0)} home matches<br>",
          "= {fmt_num(goals_per_match)} goals per match"
        )
      ) |>
      # big circles first, so small ones stay on top and can be hovered
      arrange(desc(size))

    map <- plot_ly()

    # Density haze: a grid of small soft squares, coloured by the goal density (see goal_density())
    if (input$mp_density) {
      haze <- goal_density(cities, bounds)
      map <- map |>
        add_trace(
          type = "scattergeo",
          mode = "markers",
          lat = haze$lat, lon = haze$lon,
          hoverinfo = "skip",
          marker = list(
            symbol = "square",
            size = 9,
            color = haze$density,
            cmin = 0, cmax = 1,
            colorscale = list(
              c(0, "rgba(253, 224, 197, 0.15)"),
              c(0.3, "rgba(253, 190, 120, 0.45)"),
              c(0.65, "rgba(240, 130, 50, 0.65)"),
              c(1, "rgba(190, 60, 10, 0.8)")
            ),
            line = list(width = 0),
            showscale = FALSE
          )
        )
    }

    map |>
      add_trace(
        type = "scattergeo",
        mode = "markers",
        lat = cities$lat, lon = cities$lon,
        text = cities$text,
        hoverinfo = "text",
        marker = list(
          size = cities$size,
          color = cities$goals_per_match,
          colorscale = list(c(0, "#cfe1f7"), c(0.5, "#5b9be6"), c(1, "#0d366b")),
          opacity = 0.85,
          line = list(color = "white", width = 0.6),
          colorbar = list(title = list(text = "Goals<br>per match"), thickness = 12, len = 0.5, x = 1, xanchor = "right")
        )
      ) |>
      layout(
        # plotly's own world geometry (land, borders, coasts): no map service, no API key
        geo = list(
          resolution = 50,
          projection = list(type = "mercator"),
          lataxis = list(range = bounds$lat),
          lonaxis = list(range = bounds$lon),
          showland = TRUE, landcolor = "#f4f3ef",
          showocean = TRUE, oceancolor = "#e8f1fb",
          showlakes = TRUE, lakecolor = "#e8f1fb",
          showcountries = TRUE, countrycolor = "#9b9a94", countrywidth = 0.8,
          showcoastlines = TRUE, coastlinecolor = "#9b9a94",
          showframe = FALSE,
          bgcolor = "rgba(0,0,0,0)"
        ),
        margin = list(l = 0, r = 0, t = 0, b = 0),
        showlegend = FALSE,
        hoverlabel = list(bgcolor = "white", font = list(color = ink))
      ) |>
      config(scrollZoom = TRUE, displayModeBar = FALSE)
  }) |>
    bindCache(input$mp_league, input$mp_seasons, input$mp_size, input$mp_density)

  output$mp_table <- renderTable(
    {
      cities <- mp_cities()
      need_rows(cities)

      cities |>
        slice_max(goals, n = 12, with_ties = FALSE) |>
        transmute(
          City = city,
          Clubs = clubs,
          Goals = fmt_num(goals, 0),
          `Per match` = fmt_num(goals_per_match)
        )
    },
    striped = TRUE, hover = TRUE, width = "100%", align = "llrr"
  )


  # ==========================================================
  # LEAGUES ----
  # ==========================================================

  lg_data <- reactive({
    validate(need(length(input$lg_leagues) > 0, "Tick at least one league on the left."))
    matches |>
      filter(
        league %in% input$lg_leagues,
        season_start >= first(input$lg_seasons),
        season_start <= last(input$lg_seasons)
      )
  })

  lg_totals <- reactive({
    lg_data() |>
      summarize_matches()
  })

  # One value per league and season for the chosen measure
  lg_seasons <- reactive({
    lg_data() |>
      group_by(league, season_start) |>
      summarize_matches() |>
      select(league, season_start, matches, value = all_of(input$lg_measure)) |>
      filter(!is.na(value))
  }) |>
    bindCache(input$lg_leagues, input$lg_seasons, input$lg_measure)

  output$lg_vb_matches <- renderText(fmt_num(lg_totals()$matches, 0))
  output$lg_vb_goals <- renderText(fmt_num(sum(lg_data()$goals), 0))
  output$lg_vb_gpm <- renderText(fmt_num(lg_totals()$goals_per_match))
  output$lg_vb_home <- renderText(str_c(fmt_num(lg_totals()$home_win, 1), " %"))

  output$lg_title <- renderText({
    str_glue("{measure_label(input$lg_measure)}, season by season")
  })

  output$lg_bar_title <- renderText({
    str_glue("{measure_label(input$lg_measure)}: average, {season_range_label(input$lg_seasons)}")
  })

  output$lg_trend_plot <- renderPlotly({
    data <- lg_seasons()
    need_rows(data, "No data for this measure in the selected leagues and seasons.")

    measure <- input$lg_measure
    data <- data |>
      mutate(
        sentence = map_chr(value, \(v) describe_measure(v, measure)),
        text = str_glue(
          "<b>{league}</b>, season {season_label(season_start)}",
          "{if_else(season_start == current_season, ' (running)', '')}<br>",
          "{sentence}<br>({fmt_num(matches, 0)} matches)"
        )
      )

    plot <- ggplot(data, aes(x = season_start, y = value, color = league, group = league, text = text)) +
      geom_line(linewidth = 0.7) +
      geom_point(size = 1.6) +
      scale_color_manual(values = league_colors) +
      season_axis(first(input$lg_seasons), last(input$lg_seasons)) +
      labs(x = NULL, y = NULL, color = NULL) +
      theme_app()

    if (is_percent_measure(measure)) {
      plot <- plot + scale_y_continuous(labels = label_number(suffix = " %"))
    }

    if (input$lg_trend) {
      plot <- plot +
        geom_smooth(
          aes(x = season_start, y = value, color = league, group = league),
          inherit.aes = FALSE,
          method = "lm", formula = y ~ x, se = FALSE, linetype = "dashed", linewidth = 0.5
        )
    }

    result <- to_plotly(plot)

    show_ghost <- input$lg_ghost && between(2020, first(input$lg_seasons), last(input$lg_seasons))
    if (show_ghost) result <- shade_seasons(result, 2019.5, 2020.5)

    result
  }) |>
    bindCache(input$lg_leagues, input$lg_seasons, input$lg_measure, input$lg_trend, input$lg_ghost)

  output$lg_bar <- renderPlotly({
    measure <- input$lg_measure
    data <- lg_data() |>
      group_by(league) |>
      summarize_matches() |>
      select(league, value = all_of(measure)) |>
      filter(!is.na(value))
    need_rows(data, "No data for this measure.")

    plot <- data |>
      mutate(
        league_ordered = fct_reorder(league, value),
        label = map_chr(value, \(v) fmt_measure(v, measure)),
        sentence = map_chr(value, \(v) describe_measure(v, measure)),
        text = str_glue("<b>{league}</b>, {season_range_label(input$lg_seasons)}<br>{sentence}")
      ) |>
      ggplot(aes(x = value, y = league_ordered, fill = league, text = text)) +
      geom_col(width = 0.7) +
      geom_text(aes(label = label), hjust = -0.15, size = 3.3, color = ink) +
      scale_fill_manual(values = league_colors, guide = "none") +
      scale_x_continuous(expand = expansion(mult = c(0, 0.25))) +
      labs(x = NULL, y = NULL) +
      theme_app() +
      theme(panel.grid.major.y = element_blank())

    to_plotly(plot, legend = FALSE)
  }) |>
    bindCache(input$lg_leagues, input$lg_seasons, input$lg_measure)

  output$lg_table <- renderTable(
    {
      data <- lg_seasons()
      need_rows(data, "No data for this measure.")
      measure <- input$lg_measure

      data |>
        group_by(League = league) |>
        summarize(
          Average = fmt_measure(mean(value), measure),
          Lowest = str_c(fmt_measure(min(value), measure), " in ", season_label(season_start[which.min(value)])),
          Highest = str_c(fmt_measure(max(value), measure), " in ", season_label(season_start[which.max(value)])),
          slope = if (n() >= 3) coef(lm(value ~ season_start))[[2]] * 10 else NA_real_
        ) |>
        mutate(
          `Change per 10 years` = if_else(
            is.na(slope), "–",
            number(slope, accuracy = 0.01, style_positive = "plus", suffix = if (is_percent_measure(measure)) " %-pts" else "")
          )
        ) |>
        select(-slope) |>
        arrange(League)
    },
    striped = TRUE, hover = TRUE, width = "100%", align = "lrrrr"
  )


  # ==========================================================
  # TEAMS ----
  # ==========================================================

  tm_games <- reactive({
    req(input$tm_team)
    team_games |>
      filter(
        team == input$tm_team,
        season_start >= first(input$tm_seasons),
        season_start <= last(input$tm_seasons)
      )
  })

  tm_games_venue <- reactive({
    if (input$tm_venue == "All") tm_games() else filter(tm_games(), venue == input$tm_venue)
  })

  output$tm_vb_seasons <- renderText(n_distinct(tm_games()$season_start))
  output$tm_vb_ppm <- renderText({
    if (nrow(tm_games_venue()) == 0) return("–")
    fmt_num(mean(tm_games_venue()$points))
  })
  output$tm_vb_win <- renderText({
    if (nrow(tm_games_venue()) == 0) return("–")
    str_c(fmt_num(100 * mean(tm_games_venue()$outcome == "W"), 1), " %")
  })
  output$tm_vb_goals <- renderText({
    if (nrow(tm_games_venue()) == 0) return("–")
    str_c(fmt_num(mean(tm_games_venue()$gf)), " : ", fmt_num(mean(tm_games_venue()$ga)))
  })

  tm_tables <- reactive({
    req(input$tm_team)
    final_tables |>
      filter(
        team == input$tm_team,
        season_start >= first(input$tm_seasons),
        season_start <= last(input$tm_seasons)
      )
  })

  output$tm_position <- renderPlotly({
    data <- tm_tables()
    need_rows(data, "This team has no seasons in the selected range.")

    # In Germany the 2. Bundesliga continues below the Bundesliga: 19 = 1st of the 2. Bundesliga
    second_tier <- any(data$tier == 2)
    top_size <- 18

    plot_data <- data |>
      mutate(
        rank = if_else(tier == 2, Pos + top_size, Pos),
        text = str_glue(
          "<b>{season}</b>{if_else(season_start == current_season, ' (running)', '')}<br>",
          "{league}: rank {Pos}, {Pts} points"
        )
      ) |>
      complete(season_start = first(input$tm_seasons):last(input$tm_seasons))

    rank_labels <- function(x) {
      if_else(x > top_size, str_c("2.BL ", x - top_size), if (second_tier) str_c("BL ", x) else as.character(x))
    }

    points <- filter(plot_data, !is.na(league))

    plot <- plot_data |>
      ggplot(aes(x = season_start, y = rank)) +
      geom_line(aes(group = 1), color = "#c3c2b7", linewidth = 0.6, na.rm = TRUE) +
      geom_point(data = points, aes(color = league, text = text), size = 3) |>
        suppressWarnings() +
      scale_color_manual(values = league_colors) +
      scale_y_reverse(
        breaks = if (second_tier) c(1, 10, 19, 28, 36) else c(1, 5, 10, 15, 20),
        labels = rank_labels
      ) +
      season_axis(first(input$tm_seasons), last(input$tm_seasons)) +
      labs(x = NULL, y = "Rank", color = NULL) +
      theme_app()

    if (second_tier) {
      plot <- plot + geom_hline(yintercept = top_size + 0.5, linetype = "dashed", color = ink_muted)
    }

    to_plotly(plot)
  })

  output$tm_goals <- renderPlotly({
    data <- tm_games_venue()
    need_rows(data)

    plot <- data |>
      group_by(season_start) |>
      summarize(Scored = mean(gf), Conceded = mean(ga), games = n()) |>
      # seasons outside these seven leagues become NA, so the lines break instead of bridging the gap
      complete(season_start = first(input$tm_seasons):last(input$tm_seasons)) |>
      pivot_longer(c(Scored, Conceded), names_to = "type", values_to = "goals") |>
      mutate(
        type = factor(type, levels = c("Scored", "Conceded")),
        text = str_glue("<b>{season_label(season_start)}</b><br>{type}: {fmt_num(goals)} goals per match ({games} matches)")
      ) |>
      ggplot(aes(x = season_start, y = goals, color = type, group = type, text = text)) +
      geom_line(linewidth = 0.7) +
      geom_point(size = 2) +
      scale_color_manual(values = c(Scored = "#2a78d6", Conceded = "#eb6834")) +
      season_axis(first(input$tm_seasons), last(input$tm_seasons)) +
      expand_limits(y = 0) +
      labs(x = NULL, y = "Goals per match", color = NULL) +
      theme_app()

    to_plotly(plot)
  })

  # Opponent list follows the team: most frequent opponent first
  observe({
    req(input$tm_team)
    opponents <- team_games |>
      filter(team == input$tm_team) |>
      count(opponent, sort = TRUE) |>
      pull(opponent)

    updateSelectizeInput(session, "tm_opponent", choices = sort(opponents), selected = opponents[1], server = TRUE)
  }) |>
    bindEvent(input$tm_team)

  tm_h2h <- reactive({
    req(input$tm_opponent)
    tm_games_venue() |>
      filter(opponent == input$tm_opponent)
  })

  output$tm_h2h_title <- renderText({
    req(input$tm_team, input$tm_opponent)
    str_glue("{input$tm_team} against {input$tm_opponent}")
  })

  output$tm_h2h_summary <- renderUI({
    data <- tm_h2h()
    need_rows(data, "No matches between these clubs in the selected seasons.")

    stat <- function(value, label, class) {
      div(class = str_c("h2h-stat ", class), div(class = "h2h-value", value), div(class = "h2h-label", label))
    }

    div(
      class = "h2h-row",
      stat(sum(data$outcome == "W"), "Won", "h2h-w"),
      stat(sum(data$outcome == "D"), "Drawn", "h2h-d"),
      stat(sum(data$outcome == "L"), "Lost", "h2h-l"),
      stat(str_c(sum(data$gf), ":", sum(data$ga)), "Goals (for : against)", "")
    )
  })

  output$tm_h2h_table <- renderTable(
    {
      data <- tm_h2h()
      req(nrow(data) > 0)

      data |>
        arrange(desc(date)) |>
        slice_head(n = 8) |>
        transmute(
          Date = format(date, "%d.%m.%Y"),
          Where = if_else(venue == "Home", "at home", "away"),
          Score = str_c(gf, ":", ga),
          Result = form_badges(outcome)
        )
    },
    striped = TRUE, width = "100%", align = "llcc", sanitize.text.function = identity
  )

  output$tm_seasons_table <- renderTable(
    {
      data <- tm_tables()
      need_rows(data, "This team has no seasons in the selected range.")

      data |>
        arrange(desc(season_start)) |>
        mutate(
          Season = if_else(season_start == current_season, str_c(season, " *"), season),
          League = as.character(league),
          GD = fmt_signed(GD)
        ) |>
        select(Season, League, all_of(table_names))
    },
    striped = TRUE, hover = TRUE, width = "100%", align = "llrrrrrrrrr", digits = 0
  )


  # ==========================================================
  # STANDINGS ----
  # ==========================================================

  st_games <- reactive({
    req(input$st_league, input$st_season)
    team_games |>
      filter(league == input$st_league, season_start == as.integer(input$st_season))
  })

  # New league or season: reset the matchday slider and the highlighted teams
  observe({
    games <- st_games()
    req(nrow(games) > 0)

    last_matchday <- max(games$matchday)
    top_three <- standings(games) |>
      slice_head(n = 3) |>
      pull(team)

    updateSliderInput(session, "st_matchday", max = last_matchday, value = last_matchday)
    updateSelectizeInput(session, "st_highlight", choices = sort(unique(games$team)), selected = top_three)
  }) |>
    bindEvent(input$st_league, input$st_season)

  st_table_data <- reactive({
    st_games() |>
      filter(matchday <= input$st_matchday) |>
      standings()
  })

  output$st_title <- renderText({
    req(input$st_season)
    str_glue(
      "{input$st_league} {season_label(as.integer(input$st_season))}: ",
      "table after matchday {input$st_matchday}"
    )
  })

  output$st_table <- renderTable(
    {
      data <- st_table_data()
      need_rows(data, "No matches for this league and season.")

      dots <- set_names(highlight_colors[seq_along(input$st_highlight)], input$st_highlight)

      data |>
        mutate(
          team = if_else(
            team %in% names(dots),
            str_glue('<span class="dot" style="background:{dots[team]}"></span><strong>{team}</strong>'),
            team
          ),
          GD = fmt_signed(GD),
          `Last 5` = form_badges(form)
        ) |>
        select(Rank = Pos, Team = team, all_of(table_names[-1]), `Last 5`)
    },
    striped = TRUE, hover = TRUE, width = "100%", align = "rlrrrrrrrrl",
    digits = 0, sanitize.text.function = identity
  )

  output$st_race <- renderPlotly({
    games <- st_games()
    need_rows(games, "No matches for this league and season.")

    race <- games |>
      arrange(team, matchday) |>
      group_by(team) |>
      mutate(cum_points = cumsum(points)) |>
      ungroup()

    max_matchday <- max(race$matchday)
    max_points <- max(race$cum_points)
    result_words <- c(W = "won (+3)", D = "drew (+1)", L = "lost (+0)")

    shown <- race |>
      filter(matchday <= input$st_matchday) |>
      mutate(
        highlighted = team %in% input$st_highlight,
        text = str_glue(
          "<b>{team}</b><br>Matchday {matchday}: {result_words[outcome]} {gf}:{ga} against {opponent}<br>",
          "{cum_points} points in total"
        )
      )

    plot <- ggplot(shown, aes(x = matchday, y = cum_points, group = team, text = text)) +
      geom_line(data = filter(shown, !highlighted), color = other_teams_color, linewidth = 0.5)

    if (length(input$st_highlight) > 0) {
      plot <- plot +
        geom_line(data = filter(shown, highlighted), aes(color = team), linewidth = 1.1) +
        scale_color_manual(values = set_names(highlight_colors[seq_along(input$st_highlight)], input$st_highlight))
    }

    plot <- plot +
      scale_x_continuous(
        limits = c(1, max_matchday),
        breaks = unique(c(1, seq(5, max_matchday, by = 5), max_matchday))
      ) +
      scale_y_continuous(limits = c(0, max_points)) +
      labs(x = "Matchday", y = "Points so far", color = NULL) +
      theme_app()

    to_plotly(plot)
  })


  # ==========================================================
  # MATCHES ----
  # ==========================================================

  mt_data <- reactive({
    validate(
      need(length(input$mt_leagues) > 0, "Tick at least one league on the left."),
      need(!anyNA(input$mt_dates), "Choose a start and an end date."),
      need(input$mt_dates[1] <= input$mt_dates[2], "The start date must be before the end date.")
    )

    data <- matches |>
      filter(
        league %in% input$mt_leagues,
        date >= input$mt_dates[1],
        date <= input$mt_dates[2],
        goals >= first(input$mt_goals),
        goals <= last(input$mt_goals)
      )

    if (isTruthy(input$mt_team)) {
      data <- filter(data, home_team == input$mt_team | away_team == input$mt_team)
    }

    result_code <- c("Home win" = "H", "Draw" = "D", "Away win" = "A")
    if (input$mt_result != "Any") {
      data <- filter(data, result == result_code[[input$mt_result]])
    }

    data
  })

  output$mt_vb_matches <- renderText(fmt_num(nrow(mt_data()), 0))
  output$mt_vb_gpm <- renderText({
    if (nrow(mt_data()) == 0) return("–")
    fmt_num(mean(mt_data()$goals))
  })
  output$mt_vb_home <- renderText({
    if (nrow(mt_data()) == 0) return("–")
    str_c(fmt_num(100 * mean(mt_data()$result == "H"), 1), " %")
  })
  output$mt_vb_nil <- renderText({
    if (nrow(mt_data()) == 0) return("–")
    str_c(fmt_num(100 * mean(mt_data()$goals == 0), 1), " %")
  })

  mt_score_counts <- reactive({
    cap <- 5
    mt_data() |>
      mutate(home = pmin(home_goals, cap), away = pmin(away_goals, cap)) |>
      count(home, away) |>
      complete(home = 0:cap, away = 0:cap, fill = list(n = 0)) |>
      mutate(
        share = n / sum(n),
        score = str_c(if_else(home == cap, "5+", as.character(home)), ":", if_else(away == cap, "5+", as.character(away)))
      )
  })

  output$mt_scores <- renderPlotly({
    need_rows(mt_data())
    cap <- 5

    scores <- mt_score_counts() |>
      mutate(
        label = if_else(n == 0, score, str_c(score, "\n", number(100 * share, accuracy = 0.1), " %")),
        text = str_glue(
          "<b>Final score {score}</b><br>home team {home}{if_else(home == cap, ' or more', '')} goals, ",
          "away team {away}{if_else(away == cap, ' or more', '')}<br>",
          "{fmt_num(n, 0)} matches ({fmt_pct(share)})"
        )
      )

    plot <- scores |>
      ggplot(aes(x = away, y = home, fill = share, text = text)) +
      geom_tile(color = "white", linewidth = 0.8) +
      geom_text(aes(label = label, color = share > max(share) * 0.55), size = 2.9, lineheight = 0.9) +
      scale_fill_gradient(low = "#eef4fc", high = "#104281", guide = "none") +
      scale_color_manual(values = c(`TRUE` = "white", `FALSE` = ink), guide = "none") +
      scale_x_continuous(breaks = 0:cap, labels = c(0:(cap - 1), str_c(cap, "+")), expand = c(0, 0), position = "top") +
      scale_y_reverse(breaks = 0:cap, labels = c(0:(cap - 1), str_c(cap, "+")), expand = c(0, 0)) +
      labs(x = "Goals by the away team →", y = "Goals by the home team →") +
      theme_app() +
      theme(panel.grid = element_blank())

    to_plotly(plot, legend = FALSE)
  })

  output$mt_poisson <- renderPlotly({
    data <- mt_data()
    need_rows(data)

    cap <- 8
    lambda <- mean(data$goals)

    distribution <- data |>
      mutate(goals = pmin(goals, cap)) |>
      count(goals) |>
      complete(goals = 0:cap, fill = list(n = 0)) |>
      mutate(
        observed = n / sum(n),
        poisson = if_else(goals == cap, 1 - ppois(cap - 1, lambda), dpois(goals, lambda)),
        text = str_glue(
          "<b>{goals}{if_else(goals == cap, ' or more', '')} goals</b><br>",
          "Happened in {fmt_pct(observed)} of the matches<br>",
          "Pure chance would give {fmt_pct(poisson)} (average {fmt_num(lambda)} goals)"
        )
      )

    plot <- distribution |>
      ggplot(aes(x = goals, text = text)) +
      geom_col(aes(y = observed, fill = "What happened"), width = 0.75) +
      geom_line(aes(y = poisson, group = 1, color = "Pure chance (Poisson)"), linewidth = 0.6) +
      geom_point(aes(y = poisson, color = "Pure chance (Poisson)"), size = 2.4) +
      scale_fill_manual(values = c("What happened" = "#86b6ef")) +
      scale_color_manual(values = c("Pure chance (Poisson)" = "#0d366b")) +
      scale_x_continuous(breaks = 0:cap, labels = c(0:(cap - 1), str_c(cap, "+"))) +
      scale_y_continuous(labels = label_percent(), expand = expansion(mult = c(0, 0.05))) +
      labs(x = "Goals in the match (both teams)", y = "Share of matches", fill = NULL, color = NULL) +
      theme_app()

    to_plotly(plot)
  })

  mt_sorted <- reactive({
    data <- mt_data() |>
      mutate(
        margin = 1 / odds_home + 1 / odds_draw + 1 / odds_away,
        winner_chance = case_when(
          result == "H" ~ (1 / odds_home) / margin,
          result == "A" ~ (1 / odds_away) / margin
        )
      )

    switch(
      input$mt_sort,
      date = arrange(data, desc(date)),
      goals = arrange(data, desc(goals), desc(date)),
      upset = data |>
        filter(!is.na(winner_chance)) |>
        arrange(winner_chance)
    )
  })

  output$mt_table_title <- renderText({
    shown <- min(input$mt_rows, nrow(mt_sorted()))
    str_glue("Showing {shown} of {fmt_num(nrow(mt_data()), 0)} matches")
  })

  output$mt_table <- renderTable(
    {
      data <- mt_sorted()
      need_rows(data)

      odds_or_dash <- function(x) if_else(is.na(x), "–", fmt_num(x))

      data |>
        slice_head(n = input$mt_rows) |>
        transmute(
          Date = format(date, "%d.%m.%Y"),
          League = as.character(league),
          `Home team` = home_team,
          Score = str_c(home_goals, ":", away_goals),
          `Away team` = away_team,
          `Half-time` = if_else(is.na(goals_ht), "–", str_c(home_goals_ht, ":", away_goals_ht)),
          `Odds home win` = odds_or_dash(odds_home),
          `Odds draw` = odds_or_dash(odds_draw),
          `Odds away win` = odds_or_dash(odds_away),
          `Winner's chance` = case_when(
            result == "D" ~ "draw",
            is.na(winner_chance) ~ "–",
            .default = fmt_pct(winner_chance, 0)
          )
        )
    },
    striped = TRUE, hover = TRUE, width = "100%", align = "llrcllrrrr"
  )

  output$mt_download <- downloadHandler(
    filename = function() str_glue("matches_{Sys.Date()}.csv"),
    content = function(file) write_csv(mt_data(), file)
  )


  # ==========================================================
  # BETTING LAB ----
  # ==========================================================

  bt_matches <- reactive({
    validate(need(length(input$bt_leagues) > 0, "Tick at least one league on the left."))
    matches |>
      filter(
        league %in% input$bt_leagues,
        season_start >= first(input$bt_seasons),
        season_start <= last(input$bt_seasons),
        !is.na(odds_home), !is.na(odds_draw), !is.na(odds_away)
      )
  })

  bt_bets <- reactive({
    bt_matches() |>
      mutate(
        bet = case_when(
          input$bt_strategy == "home" ~ "H",
          input$bt_strategy == "draw" ~ "D",
          input$bt_strategy == "away" ~ "A",
          input$bt_strategy == "fav" & odds_home <= odds_draw & odds_home <= odds_away ~ "H",
          input$bt_strategy == "fav" & odds_away <= odds_draw ~ "A",
          input$bt_strategy == "fav" ~ "D",
          odds_home >= odds_draw & odds_home >= odds_away ~ "H",
          odds_away >= odds_draw ~ "A",
          .default = "D"
        ),
        odds = case_when(bet == "H" ~ odds_home, bet == "D" ~ odds_draw, .default = odds_away),
        won = result == bet,
        profit = input$bt_stake * if_else(won, odds - 1, -1)
      ) |>
      filter(odds >= first(input$bt_odds), odds <= last(input$bt_odds))
  }) |>
    bindCache(input$bt_leagues, input$bt_seasons, input$bt_strategy, input$bt_stake, input$bt_odds)

  output$bt_vb_bets <- renderText(fmt_num(nrow(bt_bets()), 0))
  output$bt_vb_won <- renderText({
    if (nrow(bt_bets()) == 0) return("–")
    str_c(fmt_num(100 * mean(bt_bets()$won), 1), " %")
  })
  output$bt_vb_roi <- renderText({
    if (nrow(bt_bets()) == 0) return("–")
    number(100 * sum(bt_bets()$profit) / (input$bt_stake * nrow(bt_bets())), accuracy = 0.1, style_positive = "plus", suffix = " %")
  })
  output$bt_vb_net <- renderText({
    if (nrow(bt_bets()) == 0) return("–")
    number(sum(bt_bets()$profit), accuracy = 1, big.mark = ",", style_positive = "plus", suffix = " EUR")
  })

  output$bt_cumulative <- renderPlotly({
    bets <- bt_bets()
    need_rows(bets, "No bets match these settings. Widen the odds range or add leagues.")

    # Month by month keeps the chart light: about 250 points per league instead of thousands
    monthly <- bets |>
      mutate(month = floor_date(date, "month")) |>
      group_by(league, month) |>
      summarize(profit = sum(profit), bets = n(), .groups = "drop") |>
      arrange(league, month) |>
      group_by(league) |>
      mutate(cum_profit = cumsum(profit), cum_bets = cumsum(bets)) |>
      ungroup() |>
      mutate(
        text = str_glue(
          "<b>{league}</b>, {format(month, '%b %Y')}<br>",
          "{fmt_signed(cum_profit)} EUR after {fmt_num(cum_bets, 0)} bets"
        )
      )

    plot <- monthly |>
      ggplot(aes(x = month, y = cum_profit, color = league, group = league, text = text)) +
      geom_hline(yintercept = 0, color = "#c3c2b7") +
      geom_line(linewidth = 0.7) +
      scale_color_manual(values = league_colors) +
      scale_y_continuous(labels = label_number(big.mark = ",", suffix = " EUR")) +
      labs(x = NULL, y = "Profit so far", color = NULL) +
      theme_app()

    to_plotly(plot)
  }) |>
    bindCache(input$bt_leagues, input$bt_seasons, input$bt_strategy, input$bt_stake, input$bt_odds)
}
