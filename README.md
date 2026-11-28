# Torfabrik: European football explorer

*Torfabrik* is German for "goal factory". A Shiny app to explore about 49,000 matches from seven
European leagues, 2006/07 to the running season, written so that people who don't follow
football can read it too. Data: [Football-Data.co.uk](https://www.football-data.co.uk/data.php),
city coordinates: © [OpenStreetMap](https://www.openstreetmap.org/copyright) contributors.

## Pages

| Page | Question | Inputs |
|---|---|---|
| Start | What is this, what does each page answer, what do the words mean? | |
| Map | Where in each country were the goals scored? | select, range slider, radio buttons, checkbox |
| Leagues | Compare 16 measures (goals, results, cards, shots, ...) across leagues and seasons | select, checkbox group, range slider, checkboxes |
| Teams | Any club's league positions, goals, season records and record against a rival | searchable club list, selectize (updated by club), range slider, radio buttons |
| Standings | Rebuild any table after any matchday, watch the points race | select, animated slider (play button), multi-select |
| Matches | Filter all matches, most common final scores, goals vs. a chance model, download | checkbox group, date range, selectize, sliders, radio buttons, download button |
| Betting lab | Would a simple betting rule have made money? | radio buttons, sliders, checkbox group |
| Sources | Data, definitions, how it is built | |

## Run

From the project root (`Advanced_R_2026/`) in R:

```r
shiny::runApp("football_app")
```

Packages: `tidyverse`, `scales`, `shiny` (≥ 1.8.1), `bslib`, `bsicons`, `plotly`, `cachem`.
The data-raw scripts also need `duckdb`, `dbplyr` and `jsonlite`.

## Refresh the data

```r
source("football_app/data-raw/download.R")   # downloads the running season again
source("football_app/data-raw/prepare.R")    # rebuilds data/matches.csv
source("football_app/data-raw/locations.R")  # adds coordinates for new clubs (cached)
```

`locations.R` stops with a clear message if a club has no home city yet: add a line to the
`clubs` table in that script (club, city, country code) and run it again.

## Test

```r
shiny::runTests("football_app")
```

`tests/server-smoke.R` drives every page with simulated inputs (`shiny::testServer()`) and
checks a few known facts (e.g. Leicester won the 2015/16 Premier League with 81 points).

## Deploy

`renv.lock` lists the exact package versions the app needs (data-raw/ and tests/ are left out
via `.renvignore`). Refresh it after updating packages:
`renv::snapshot(project = "football_app", type = "implicit", prompt = FALSE)`.

Posit Connect Cloud from Positron/VS Code: Posit Publisher extension → new deployment →
entrypoint `server.R` → include only `global.R`, `ui.R`, `server.R`, `renv.lock`, `data/`, `www/`.

Everything the app reads lives inside `football_app/`, so the folder can be deployed as is:

```r
rsconnect::deployApp("football_app")   # Posit Connect Cloud or shinyapps.io
```

Production settings already in `global.R`: packages are loaded with `library()` (no installs at
run time), error details are hidden from users (`shiny.sanitize.errors`), and the heavier charts
are cached across users with `bindCache()`. The map uses plotly's built-in country geometry
(no map service, no API key); the browser loads it once from plotly's CDN.

## Files

```
football_app/
├── global.R        packages, data, team view, final tables, measures, map helpers, colours
├── ui.R            page_navbar with one page per question (bslib)
├── server.R        reactive() pipelines and outputs, one block per page
├── www/styles.css  layout, explanation notes, value boxes, tables
├── data/
│   ├── matches.csv          one row per match
│   └── team_locations.csv   home city and coordinates of every club
├── data-raw/       download.R, prepare.R, locations.R (raw CSVs in data-raw/raw/, not needed to run the app)
└── tests/          server-smoke.R
```
