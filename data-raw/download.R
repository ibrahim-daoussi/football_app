# ============================================================
# DOWNLOAD: MATCH RESULTS FROM FOOTBALL-DATA.CO.UK
# ============================================================
# 7 leagues x 21 seasons (2006/07 to the running 2026/27) = 147 CSV files.
# Completed seasons are downloaded once; the running season is always refreshed.
# Run from the project root (Advanced_R_2026/): source("football_app/data-raw/download.R")

if (!require(pacman)) install.packages("pacman")
p_load(tidyverse)

raw_dir <- "football_app/data-raw/raw"
current_season <- 2026

leagues <- c("E0", "D1", "D2", "SP1", "I1", "F1", "N1")
seasons <- 2006:current_season

# 2006/07 -> "0607"
season_code <- function(start_year) {
  str_c(str_sub(start_year, 3, 4), str_sub(start_year + 1, 3, 4))
}

downloads <- expand_grid(league = leagues, season = seasons) |>
  mutate(
    url = str_glue("https://www.football-data.co.uk/mmz4281/{season_code(season)}/{league}.csv"),
    file = str_glue("{raw_dir}/{league}_{season}.csv")
  )

fetch <- function(url, file) {
  download.file(url, file, mode = "wb", quiet = TRUE)
  Sys.sleep(0.2)
}

dir.create(raw_dir, showWarnings = FALSE, recursive = TRUE)

downloads |>
  filter(!file.exists(file) | season == current_season) |>
  select(url, file) |>
  pwalk(fetch)

list.files(raw_dir) |>
  length()
