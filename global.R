# ============================================================
# GLOBAL: PACKAGES, DATA, HELPERS (runs once when the app starts)
# ============================================================
# Run from the project root: shiny::runApp("football_app")
# library() instead of pacman::p_load(): a deployed app must not install packages at run time,
# and deployment tools (rsconnect) find the dependencies from these library() calls.

library(tidyverse)
library(scales)
library(shiny)
library(bslib)
library(bsicons)
library(plotly)

# Users see a generic message instead of internal error details
options(shiny.sanitize.errors = TRUE)

# Results of bindCache() are shared by all users of one app process (the data never changes
# while the app runs, so identical inputs always give identical outputs)
shinyOptions(cache = cachem::cache_mem(max_size = 200 * 1024^2))


# ============================================================
# 1. DATA ----
# ============================================================

league_levels <- c(
  "Bundesliga", "Premier League", "LaLiga", "Serie A",
  "Ligue 1", "Eredivisie", "2. Bundesliga"
)

league_countries <- c(
  "Bundesliga" = "Germany",
  "Premier League" = "England",
  "LaLiga" = "Spain",
  "Serie A" = "Italy",
  "Ligue 1" = "France",
  "Eredivisie" = "Netherlands",
  "2. Bundesliga" = "Germany"
)

matches <- read_csv("data/matches.csv", show_col_types = FALSE) |>
  mutate(league = factor(league, levels = league_levels))

# Home city of every club (data-raw/locations.R): matches are played at the home team's ground
team_locations <- read_csv("data/team_locations.csv", show_col_types = FALSE)

first_season <- min(matches$season_start)
current_season <- max(matches$season_start)
last_update <- max(matches$date)

season_label <- function(start_year) {
  str_c(start_year, "/", str_sub(start_year + 1, 3, 4))
}

season_range_label <- function(seasons) {
  from <- first(seasons)
  to <- last(seasons)
  if (from == to) season_label(from) else str_c(season_label(from), " to ", season_label(to))
}

# One row per team and match: the basis for tables, team pages and head-to-head.
# bind_rows() stacks the home view and the away view (UNION ALL).
team_games <- bind_rows(
  matches |>
    transmute(
      league, tier, season_start, season, date,
      team = home_team, opponent = away_team, venue = "Home",
      gf = home_goals, ga = away_goals
    ),
  matches |>
    transmute(
      league, tier, season_start, season, date,
      team = away_team, opponent = home_team, venue = "Away",
      gf = away_goals, ga = home_goals
    )
) |>
  mutate(
    outcome = case_when(gf > ga ~ "W", gf == ga ~ "D", .default = "L"),
    points = case_when(outcome == "W" ~ 3, outcome == "D" ~ 1, .default = 0)
  ) |>
  arrange(league, season_start, team, date) |>
  group_by(league, season_start, team) |>
  mutate(matchday = row_number()) |>
  ungroup()


# ============================================================
# 2. STANDINGS ----
# ============================================================
# Points, then goal difference, then goals scored (head-to-head rules differ per league
# and are ignored here, so a few ties may be ordered differently than officially).
# `by`: extra grouping columns, so one call builds the tables of all seasons at once.

standings <- function(games, by = character()) {
  games |>
    group_by(across(all_of(c(by, "team")))) |>
    summarize(
      P = n(),
      W = sum(outcome == "W"),
      D = sum(outcome == "D"),
      L = sum(outcome == "L"),
      GF = sum(gf),
      GA = sum(ga),
      Pts = sum(points),
      form = str_flatten(tail(outcome, 5)),
      .groups = "drop"
    ) |>
    mutate(GD = GF - GA, .before = Pts) |>
    arrange(across(all_of(by)), desc(Pts), desc(GD), desc(GF), team) |>
    mutate(Pos = row_number(), .by = all_of(by), .before = 1)
}

# Final table of every league and season: one grouped summarize instead of one call per season
final_tables <- standings(team_games, by = c("league", "tier", "season_start", "season"))

# Column names for people who don't follow football
table_names <- c(
  "Rank" = "Pos",
  "Played" = "P",
  "Won" = "W",
  "Drawn" = "D",
  "Lost" = "L",
  "Scored" = "GF",
  "Conceded" = "GA",
  "Goal diff." = "GD",
  "Points" = "Pts"
)


# ============================================================
# 3. MEASURES FOR THE LEAGUE PAGE ----
# ============================================================

measure_choices <- list(
  "Goals" = c(
    "Goals per match" = "goals_per_match",
    "Home team goals per match" = "home_goals",
    "Away team goals per match" = "away_goals",
    "Matches with 3 or more goals (%)" = "over_2_5",
    "Matches ending 0:0 (%)" = "nil_nil",
    "Goals scored after half-time (%)" = "second_half"
  ),
  "Results" = c(
    "Home team wins (%)" = "home_win",
    "Draws (%)" = "draw",
    "Away team wins (%)" = "away_win",
    "Home advantage (extra goals per match)" = "home_advantage"
  ),
  "Match statistics" = c(
    "Shots per match" = "shots",
    "Shots on target per match" = "shots_target",
    "Corners per match" = "corners",
    "Fouls per match" = "fouls",
    "Yellow cards per match" = "yellow",
    "Red cards per match" = "red"
  )
)

measure_label <- function(measure) {
  measure_choices |>
    unname() |>
    unlist() |>
    keep(\(m) m == measure) |>
    names()
}

# What one number of each measure means, in words: used in hover texts and notes
measure_units <- c(
  goals_per_match = "goals per match (both teams together)",
  home_goals = "goals by the home team per match",
  away_goals = "goals by the away team per match",
  over_2_5 = "% of matches had 3 or more goals",
  nil_nil = "% of matches ended 0:0",
  second_half = "% of the goals were scored after half-time",
  home_win = "% of matches were won by the home team",
  draw = "% of matches ended in a draw",
  away_win = "% of matches were won by the away team",
  home_advantage = "goals more for the home team per match, on average",
  shots = "shots per match (both teams)",
  shots_target = "shots on target per match (both teams)",
  corners = "corners per match (both teams)",
  fouls = "fouls per match (both teams)",
  yellow = "yellow cards per match (both teams)",
  red = "red cards per match (both teams)"
)

is_percent_measure <- function(measure) {
  measure %in% c("over_2_5", "nil_nil", "second_half", "home_win", "draw", "away_win")
}

# A value with its unit: "3.05" or "45.1 %"
fmt_measure <- function(value, measure) {
  if (is_percent_measure(measure)) str_c(fmt_num(value, 1), " %") else fmt_num(value)
}

# A value as a sentence: "3.05 goals per match (both teams together)" / "45.1 % of matches were ..."
describe_measure <- function(value, measure) {
  if (is_percent_measure(measure)) {
    str_c(fmt_num(value, 1), " ", measure_units[[measure]])
  } else {
    str_c(fmt_num(value), " ", measure_units[[measure]])
  }
}

# Summaries for any subset of matches; NA-columns (old seasons without match stats) are skipped
summarize_matches <- function(data) {
  data |>
    summarize(
      matches = n(),
      goals_per_match = mean(goals),
      home_goals = mean(home_goals),
      away_goals = mean(away_goals),
      over_2_5 = 100 * mean(goals > 2.5),
      nil_nil = 100 * mean(goals == 0),
      second_half = 100 * sum(goals - goals_ht, na.rm = TRUE) / sum(goals[!is.na(goals_ht)]),
      home_win = 100 * mean(result == "H"),
      draw = 100 * mean(result == "D"),
      away_win = 100 * mean(result == "A"),
      home_advantage = mean(home_goals - away_goals),
      shots = mean(home_shots + away_shots, na.rm = TRUE),
      shots_target = mean(home_shots_target + away_shots_target, na.rm = TRUE),
      corners = mean(home_corners + away_corners, na.rm = TRUE),
      fouls = mean(home_fouls + away_fouls, na.rm = TRUE),
      yellow = mean(home_yellow + away_yellow, na.rm = TRUE),
      red = mean(home_red + away_red, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(across(where(is.double), \(x) if_else(is.nan(x), NA_real_, x)))
}


# ============================================================
# 4. MAP ----
# ============================================================
# Goals per home city: every match is played at the home team's ground, so all its goals
# (home and away team) count for that city.

city_goals <- function(data) {
  data |>
    left_join(team_locations, by = c("home_team" = "team")) |>
    filter(!is.na(lat)) |>
    group_by(city, lat, lon) |>
    summarize(
      matches = n(),
      goals = sum(goals),
      clubs = str_flatten_comma(sort(unique(home_team))),
      .groups = "drop"
    ) |>
    mutate(goals_per_match = goals / matches)
}

# Map frame: the cities' bounding box plus a margin, so the country around them shows too
map_bounds <- function(lat, lon) {
  pad_lat <- max(diff(range(lat)) * 0.12, 0.8)
  pad_lon <- max(diff(range(lon)) * 0.12, 1.2)
  list(
    lat = range(lat) + c(-pad_lat, pad_lat),
    lon = range(lon) + c(-pad_lon, pad_lon)
  )
}

# Goal density on a grid: every city spreads its goals as a smooth bump (a Gaussian kernel,
# weighted by goals), so places with many goals close together light up. Computed here, so the
# map needs no external map service (plotly draws land, borders and coasts itself).
goal_density <- function(cities, bounds, cells = 90) {
  lat_span <- diff(bounds$lat)
  lon_span <- diff(bounds$lon)
  bandwidth <- 0.035 * max(lat_span, lon_span)
  shrink <- cos(mean(bounds$lat) * pi / 180)  # one degree of longitude is shorter than one of latitude

  grid <- expand_grid(
    lat = seq(bounds$lat[1], bounds$lat[2], length.out = cells),
    lon = seq(bounds$lon[1], bounds$lon[2], length.out = cells)
  )

  dist2 <- outer(grid$lat, cities$lat, "-")^2 + (shrink * outer(grid$lon, cities$lon, "-"))^2
  grid$density <- as.vector(exp(-dist2 / (2 * bandwidth^2)) %*% cities$goals)

  grid |>
    mutate(density = density / max(density)) |>
    filter(density > 0.03)
}


# ============================================================
# 5. COLOURS, THEME, FORMATS ----
# ============================================================
# Categorical colours in a fixed order, checked for colour-blind separation.
# A league keeps its colour on every page, whatever is filtered.

league_colors <- c(
  "Bundesliga" = "#2a78d6",
  "Premier League" = "#eb6834",
  "LaLiga" = "#1baf7a",
  "Serie A" = "#eda100",
  "Ligue 1" = "#e87ba4",
  "Eredivisie" = "#008300",
  "2. Bundesliga" = "#6250d6"
)

# Up to three highlighted teams (the first three slots stay distinguishable everywhere)
highlight_colors <- c("#2a78d6", "#eb6834", "#1baf7a")
other_teams_color <- "#d6d5ce"


ink <- "#0b0b0b"
ink_muted <- "#898781"
grid_color <- "#e1e0d9"

# The unmodified Bootstrap 5 theme: bslib ships it precompiled. A customised bs_theme() is
# recompiled with Sass on every page request (seconds of CPU on Windows), which can starve the
# running sessions when several people open the app at once. Colours and font are set in
# www/styles.css instead, the navbar colour with navbar_options() in ui.R.
app_theme <- bs_theme(version = 5)

theme_app <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      text = element_text(color = ink),
      axis.text = element_text(color = ink_muted),
      panel.grid.major = element_line(color = grid_color, linewidth = 0.3),
      panel.grid.minor = element_blank(),
      legend.position = "top",
      strip.text = element_text(face = "bold", hjust = 0)
    )
}

# ggplot -> plotly with the same clean settings everywhere
to_plotly <- function(plot, tooltip = "text", legend = TRUE) {
  # suppressWarnings: ggplotly() complains about harmless leftovers (e.g. "mode" on bar traces)
  suppressWarnings(ggplotly(plot, tooltip = tooltip)) |>
    layout(
      showlegend = legend,
      legend = list(orientation = "h", x = 0, xanchor = "left", y = 1.02, yanchor = "bottom", title = list(text = "")),
      margin = list(l = 10, r = 10, t = 10, b = 10),
      hoverlabel = list(bgcolor = "white", font = list(color = ink))
    ) |>
    # no floating toolbar: it would cover the legend; drag to zoom, double-click to reset still work
    config(displayModeBar = FALSE) |>
    plotly_build() |>
    suppressWarnings() |>
    drop_bar_mode()
}

# Two ggplotly() quirks, fixed after building:
# bar traces get a "mode" they do not have (plotly warns on every render), and with both fill and
# colour legends, names come out as "(Observed,1)" instead of "Observed"
drop_bar_mode <- function(built) {
  built$x$data <- map(built$x$data, \(trace) {
    if (identical(trace$type, "bar")) trace$mode <- NULL
    if (!is.null(trace$name)) trace$name <- str_replace(trace$name, "^\\((.*),\\d+\\)$", "\\1")
    trace
  })
  built
}

# Grey band behind a season range, drawn by plotly itself (ggplot's infinite rectangles break in plotly)
# (layout(shapes = ...) gets lost when merged with ggplotly's own layout, so it is set after building)
shade_seasons <- function(plotly_object, from, to) {
  built <- plotly_build(plotly_object)
  built$x$layout$shapes <- c(
    built$x$layout$shapes,
    list(list(
      type = "rect", xref = "x", yref = "paper",
      x0 = from, x1 = to, y0 = 0, y1 = 1,
      fillcolor = grid_color, opacity = 0.6, line = list(width = 0), layer = "below"
    ))
  )
  built
}

fmt_num <- function(x, digits = 2) {
  number(x, accuracy = 10^-digits, big.mark = ",")
}

fmt_pct <- function(x, digits = 1) {
  percent(x, accuracy = 10^-digits)
}

fmt_signed <- function(x, digits = 0) {
  number(x, accuracy = 10^-digits, big.mark = ",", style_positive = "plus")
}

# Last five results as small coloured badges (letter + colour, never colour alone)
form_badges <- function(form) {
  titles <- c(W = "won", D = "drawn", L = "lost")
  map_chr(form, \(f) {
    str_split_1(f, "") |>
      map_chr(\(r) str_glue('<span class="form form-{r}" title="{titles[[r]]}">{r}</span>')) |>
      str_flatten()
  })
}

# Friendly message instead of an error when a filter leaves nothing to show
need_rows <- function(data, message = "No matches for this selection. Try widening the filters.") {
  validate(need(nrow(data) > 0, message))
}
