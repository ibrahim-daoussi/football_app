# ============================================================
# PREPARE: 147 RAW FILES -> football_app/data/matches.csv
# ============================================================
# DuckDB reads every file in one query, dplyr cleans up.
# Run from the project root (Advanced_R_2026/): source("football_app/data-raw/prepare.R")

if (!require(pacman)) install.packages("pacman")
p_load(tidyverse, duckdb, dbplyr)

# union_by_name: columns change over the years (new bookmakers, kick-off time since 2019).
# delim/header/strict_mode/null_padding: N1_2007.csv has rows with 3 extra empty fields,
# which otherwise makes DuckDB guess the wrong delimiter and silently drop the season.
con <- dbConnect(duckdb())

raw <- tbl(con, sql("
  SELECT *
  FROM read_csv(
    'football_app/data-raw/raw/*.csv',
    delim = ',',
    header = true,
    strict_mode = false,
    null_padding = true,
    union_by_name = true,
    filename = true,
    all_varchar = true
  )
"))

fd_names <- c(
  date = "Date",
  home_team = "HomeTeam",
  away_team = "AwayTeam",
  home_goals = "FTHG",
  away_goals = "FTAG",
  result = "FTR",
  home_goals_ht = "HTHG",
  away_goals_ht = "HTAG",
  home_shots = "HS",
  away_shots = "AS",
  home_shots_target = "HST",
  away_shots_target = "AST",
  home_fouls = "HF",
  away_fouls = "AF",
  home_corners = "HC",
  away_corners = "AC",
  home_yellow = "HY",
  away_yellow = "AY",
  home_red = "HR",
  away_red = "AR",
  odds_home = "B365H",
  odds_draw = "B365D",
  odds_away = "B365A"
)

matches_raw <- raw |>
  select(filename, all_of(fd_names)) |>
  filter(!is.na(home_team), home_team != "", !is.na(home_goals)) |>
  collect()

dbDisconnect(con)

leagues <- tribble(
  ~code, ~league,          ~country,      ~tier,
  "E0",  "Premier League", "England",     1,
  "D1",  "Bundesliga",     "Germany",     1,
  "D2",  "2. Bundesliga",  "Germany",     2,
  "SP1", "LaLiga",         "Spain",       1,
  "I1",  "Serie A",        "Italy",       1,
  "F1",  "Ligue 1",        "France",      1,
  "N1",  "Eredivisie",     "Netherlands", 1
)

# The same club under two spellings in different seasons: one name per club
team_fixes <- c(
  "Roda" = "Roda JC",
  "Sparta" = "Sparta Rotterdam"
)

# str_squish(): a few raw rows have stray spaces ("Roda ")
fix_team <- function(team) {
  team <- str_squish(team)
  coalesce(unname(team_fixes[team]), team)
}

matches <- matches_raw |>
  mutate(
    home_team = fix_team(home_team),
    away_team = fix_team(away_team),
    code = str_extract(basename(filename), "^[A-Z0-9]+"),
    season_start = as.integer(str_extract(filename, "\\d{4}(?=\\.csv)")),
    season = str_c(season_start, "/", str_sub(season_start + 1, 3, 4)),
    date = dmy(date),
    across(c(home_goals, away_goals, home_goals_ht:away_red), as.integer),
    across(starts_with("odds_"), as.numeric),
    .before = 1
  ) |>
  select(-filename) |>
  left_join(leagues, by = "code") |>
  relocate(league, country, tier, .after = code) |>
  mutate(
    goals = home_goals + away_goals,
    goals_ht = home_goals_ht + away_goals_ht,
    .after = away_goals
  ) |>
  arrange(code, date, home_team)

# Checks: every file contributed, no missing dates or scores
stopifnot(
  !anyNA(matches$date),
  !anyNA(matches$goals),
  nrow(distinct(matches, code, season)) == length(list.files("football_app/data-raw/raw"))
)

matches |>
  count(league, season) |>
  count(league, n, name = "seasons") |>
  print(n = 30)

matches |>
  write_csv("football_app/data/matches.csv")
