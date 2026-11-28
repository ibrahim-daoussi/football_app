# ============================================================
# SMOKE TEST: EVERY PAGE RENDERS WITHOUT ERRORS
# ============================================================
# Run from the project root: shiny::runTests("football_app")
# testServer() runs the real server function with simulated inputs (no browser needed);
# reading output$... renders that output, so an error anywhere fails the test.

app_dir <- normalizePath(if (file.exists("../global.R")) ".." else ".")

shiny::testServer(shiny::shinyAppDir(app_dir), {
  check <- function(...) stopifnot(...)

  # Map: one league and all leagues, both size options
  session$setInputs(mp_league = "Bundesliga", mp_seasons = c(2006, 2025), mp_size = "goals", mp_density = TRUE)
  check(nrow(mp_cities()) > 10, all(mp_cities()$goals > 0))
  output$mp_map
  output$mp_table
  session$setInputs(mp_league = "all", mp_size = "goals_per_match", mp_density = FALSE)
  check(n_distinct(mp_cities()$city) > 100)
  output$mp_map

  # Leagues: a goal measure and a percentage measure
  session$setInputs(
    lg_measure = "goals_per_match", lg_leagues = c("Bundesliga", "Serie A"),
    lg_seasons = c(2010, 2020), lg_trend = TRUE, lg_ghost = TRUE
  )
  output$lg_trend_plot
  output$lg_bar
  output$lg_table
  session$setInputs(lg_measure = "home_win")
  check(grepl("%", output$lg_vb_home))
  output$lg_table

  # Teams: a club that played in both German divisions, plus head-to-head
  session$setInputs(tm_team = "Karlsruhe", tm_seasons = c(2006, 2026), tm_venue = "All", tm_opponent = "Stuttgart")
  check(nrow(tm_tables()) > 10)
  output$tm_position
  output$tm_goals
  output$tm_seasons_table
  output$tm_h2h_summary

  # Standings: table after a matchday and the points race
  session$setInputs(st_league = "Premier League", st_season = "2015", st_matchday = 38, st_highlight = c("Leicester", "Arsenal"))
  check(st_table_data()$team[1] == "Leicester", st_table_data()$Pts[1] == 81)
  output$st_table
  output$st_race

  # Matches: filters, both charts, the table sorted by surprises
  session$setInputs(
    mt_leagues = c("Bundesliga"), mt_dates = as.Date(c("2020-01-01", "2024-12-31")), mt_team = "",
    mt_goals = c(0, 12), mt_result = "Any", mt_sort = "upset", mt_rows = 20
  )
  check(nrow(mt_data()) > 1000)
  output$mt_scores
  output$mt_poisson
  output$mt_table
  # a reversed date range gives a friendly message, not a crash
  session$setInputs(mt_dates = as.Date(c("2024-12-31", "2020-01-01")))
  check(inherits(tryCatch(mt_data(), error = identity), "shiny.silent.error") ||
          inherits(tryCatch(mt_data(), error = identity), "validation"))

  # Betting lab: favourite strategy over all leagues
  session$setInputs(
    bt_strategy = "fav", bt_odds = c(1, 15), bt_stake = 10, bt_leagues = league_levels,
    bt_seasons = c(2006, 2026)
  )
  check(nrow(bt_bets()) > 40000, mean(bt_bets()$won) > 0.4)
  output$bt_cumulative
  output$bt_vb_net

  cat("All pages rendered without errors.\n")
})
