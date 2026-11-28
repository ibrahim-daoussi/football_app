# ============================================================
# UI: ONE NAVBAR PAGE PER QUESTION
# ============================================================

all_teams <- sort(unique(team_games$team))

season_choices <- set_names(
  rev(first_season:current_season),
  if_else(
    rev(first_season:current_season) == current_season,
    str_c(season_label(rev(first_season:current_season)), " (running)"),
    season_label(rev(first_season:current_season))
  )
)

vb <- function(title, output_id, icon) {
  value_box(
    title = title,
    value = textOutput(output_id, inline = TRUE),
    showcase = bs_icon(icon),
    showcase_layout = "left center",
    class = "vb"
  )
}

vb_row <- function(...) {
  layout_column_wrap(width = "220px", fill = FALSE, class = "mb-3", ...)
}

side <- function(...) {
  sidebar(width = 300, open = "desktop", ...)
}

season_slider <- function(id, value = c(first_season, current_season)) {
  sliderInput(
    id, "Seasons (start year)",
    min = first_season, max = current_season,
    value = value, step = 1, sep = ""
  )
}


# ---- Start ----
start_page <- div(
  class = "start-page",
  div(
    class = "hero",
    tags$h1("Torfabrik", tags$small(" German for “goal factory”")),
    tags$p(
      class = "lead",
      str_glue(
        "{fmt_num(nrow(matches), 0)} football matches from seven European leagues, ",
        "{season_label(first_season)} to today. Where do the goals fall, which teams win, ",
        "and can betting odds predict a result?"
      )
    )
  ),
  layout_column_wrap(
    width = "340px",
    fill = FALSE,
    card(
      card_header(bs_icon("compass"), " What each page answers"),
      tags$dl(
        class = "page-list",
        tags$dt(bs_icon("geo-alt"), " Map"), tags$dd("Where in each country were the goals scored?"),
        tags$dt(bs_icon("graph-up"), " Leagues"), tags$dd("Which league has the most goals, home wins or red cards, and how has that changed?"),
        tags$dt(bs_icon("shield"), " Teams"), tags$dd("How has one club done over the years, and against a chosen rival?"),
        tags$dt(bs_icon("list-ol"), " Standings"), tags$dd("What did the league table look like after any matchday?"),
        tags$dt(bs_icon("search"), " Matches"), tags$dd("Find single matches; which final scores are the most common?"),
        tags$dt(bs_icon("coin"), " Betting lab"), tags$dd("Would a simple betting rule have made money?")
      )
    ),
    card(
      card_header(bs_icon("book"), " Words you will meet"),
      tags$dl(
        class = "glossary",
        tags$dt("Goal difference"), tags$dd("Goals scored minus goals conceded. Decides between teams with equal points."),
        tags$dt("Home advantage"), tags$dd("How many more goals the home team scores than the visitors, on average."),
        tags$dt("Form"), tags$dd("The last five results: W = won, D = drawn, L = lost."),
        tags$dt("Odds"), tags$dd("What a bookmaker pays per euro bet. Odds of 2.50: bet 10 EUR, get 25 EUR back if you are right."),
        tags$dt("Favourite / underdog"), tags$dd("The result the bookmaker thinks most likely (lowest odds) / least likely (highest odds)."),
        tags$dt("Upset"), tags$dd("A win by the team that was given little chance before the match.")
      )
    )
  ),
  tags$p(
    class = "start-leagues",
    "The seven leagues: ",
    map2(names(league_countries), league_countries, \(league, country) {
      tags$span(class = "league-chip", style = str_glue("border-color:{league_colors[[league]]}"), league, tags$small(str_c(" ", country)))
    })
  )
)


# ---- Map ----
map_page <- layout_sidebar(
  fillable = FALSE,
  sidebar = side(
    selectInput(
      "mp_league", "League",
      choices = c("All seven leagues" = "all", set_names(league_levels, str_c(league_levels, " (", league_countries, ")")))
    ),
    season_slider("mp_seasons"),
    radioButtons(
      "mp_size", "Circle size shows",
      choices = c("All goals scored there" = "goals", "Goals per match there" = "goals_per_match")
    ),
    checkboxInput("mp_density", "Show the goal density", value = TRUE)
  ),
  vb_row(
    vb("Goals on the map", "mp_vb_goals", "bullseye"),
    vb("Cities", "mp_vb_cities", "geo-alt"),
    vb("City with the most goals", "mp_vb_top", "trophy")
  ),
  layout_columns(
    col_widths = breakpoints(sm = 12, xl = c(8, 4)),
    card(
      full_screen = TRUE,
      card_header(textOutput("mp_title", inline = TRUE)),
      plotlyOutput("mp_map", height = "600px")
    ),
    card(
      card_header("Cities with the most goals"),
      div(class = "table-wrap wrap-text", tableOutput("mp_table"))
    )
  )
)


# ---- Leagues ----
leagues_page <- layout_sidebar(
  fillable = FALSE,
  sidebar = side(
    selectInput("lg_measure", "What to compare", choices = measure_choices),
    checkboxGroupInput(
      "lg_leagues", "Leagues",
      choices = league_levels,
      selected = league_levels[1:5]
    ),
    season_slider("lg_seasons", c(first_season, current_season - 1)),
    checkboxInput("lg_trend", "Add a straight trend line per league", value = FALSE),
    checkboxInput("lg_ghost", "Mark the COVID season 2020/21 (empty stadiums)", value = TRUE)
  ),
  vb_row(
    vb("Matches", "lg_vb_matches", "calendar-event"),
    vb("Goals", "lg_vb_goals", "bullseye"),
    vb("Goals per match", "lg_vb_gpm", "speedometer2"),
    vb("Home team won", "lg_vb_home", "house-door")
  ),
  card(
    full_screen = TRUE,
    card_header(textOutput("lg_title", inline = TRUE)),
    plotlyOutput("lg_trend_plot", height = "420px")
  ),
  layout_columns(
    col_widths = breakpoints(sm = 12, lg = c(5, 7)),
    card(
      full_screen = TRUE,
      card_header(textOutput("lg_bar_title", inline = TRUE)),
      plotlyOutput("lg_bar", height = "320px")
    ),
    card(
      card_header("Summary per league"),
      div(class = "table-wrap", tableOutput("lg_table"))
    )
  )
)


# ---- Teams ----
teams_page <- layout_sidebar(
  fillable = FALSE,
  sidebar = side(
    selectizeInput("tm_team", "Club", choices = all_teams, selected = "Karlsruhe", options = list(placeholder = "Type a club name")),
    season_slider("tm_seasons"),
    radioButtons(
      "tm_venue", "Count which matches",
      choices = c("All" = "All", "Home only" = "Home", "Away only" = "Away"), inline = TRUE
    ),
    hr(),
    selectizeInput("tm_opponent", "Compare with an opponent", choices = NULL)
  ),
  vb_row(
    vb("Seasons", "tm_vb_seasons", "calendar3"),
    vb("Points per match", "tm_vb_ppm", "star"),
    vb("Matches won", "tm_vb_win", "trophy"),
    vb("Goals per match (for : against)", "tm_vb_goals", "bullseye")
  ),
  card(
    full_screen = TRUE,
    card_header("Final league position per season"),
    plotlyOutput("tm_position", height = "340px")
  ),
  layout_columns(
    col_widths = breakpoints(sm = 12, lg = c(7, 5)),
    card(
      full_screen = TRUE,
      card_header("Goals scored and conceded per match"),
      plotlyOutput("tm_goals", height = "320px")
    ),
    card(
      card_header(textOutput("tm_h2h_title", inline = TRUE)),
      div(class = "h2h-summary", uiOutput("tm_h2h_summary")),
      div(class = "table-wrap", tableOutput("tm_h2h_table"))
    )
  ),
  card(
    card_header("Season by season"),
    div(class = "table-wrap", tableOutput("tm_seasons_table")),
    helpText("* season still running")
  )
)


# ---- Standings ----
standings_page <- layout_sidebar(
  fillable = FALSE,
  sidebar = side(
    selectInput("st_league", "League", choices = league_levels),
    selectInput("st_season", "Season", choices = season_choices),
    sliderInput(
      "st_matchday", "Table after matchday",
      min = 1, max = 34, value = 34, step = 1,
      animate = animationOptions(interval = 700)
    ),
    selectizeInput(
      "st_highlight", "Highlight teams (up to 3)",
      choices = NULL, multiple = TRUE,
      options = list(maxItems = 3, plugins = list("remove_button"))
    )
  ),
  layout_columns(
    col_widths = breakpoints(sm = 12, xxl = c(6, 6)),
    card(
      card_header(textOutput("st_title", inline = TRUE)),
      div(class = "table-wrap", tableOutput("st_table"))
    ),
    card(
      full_screen = TRUE,
      card_header("Points race"),
      plotlyOutput("st_race", height = "560px")
    )
  )
)


# ---- Matches ----
matches_page <- layout_sidebar(
  fillable = FALSE,
  sidebar = side(
    checkboxGroupInput("mt_leagues", "Leagues", choices = league_levels, selected = league_levels),
    dateRangeInput(
      "mt_dates", "Dates",
      start = as.Date(str_c(current_season - 1, "-07-01")), end = last_update,
      min = min(matches$date), max = last_update,
      format = "dd.mm.yyyy", weekstart = 1
    ),
    selectizeInput(
      "mt_team", "Team",
      choices = c("Any team" = "", all_teams),
      options = list(placeholder = "Any team")
    ),
    sliderInput("mt_goals", "Goals in the match", min = 0, max = max(matches$goals), value = c(0, max(matches$goals)), step = 1),
    radioButtons("mt_result", "Result", choices = c("Any", "Home win", "Draw", "Away win"), inline = TRUE),
    selectInput(
      "mt_sort", "Sort the table by",
      choices = c("Newest first" = "date", "Most goals" = "goals", "Biggest surprises" = "upset")
    ),
    sliderInput("mt_rows", "Rows in the table", min = 10, max = 100, value = 20, step = 10),
    downloadButton("mt_download", "Download as CSV", class = "btn-outline-primary w-100")
  ),
  vb_row(
    vb("Matches", "mt_vb_matches", "calendar-event"),
    vb("Goals per match", "mt_vb_gpm", "speedometer2"),
    vb("Home team won", "mt_vb_home", "house-door"),
    vb("Ended 0:0", "mt_vb_nil", "slash-circle")
  ),
  layout_columns(
    col_widths = breakpoints(sm = 12, lg = c(6, 6)),
    card(
      full_screen = TRUE,
      card_header("Which final scores are the most common?"),
      plotlyOutput("mt_scores", height = "380px")
    ),
    card(
      full_screen = TRUE,
      card_header("How many goals does a match have?"),
      plotlyOutput("mt_poisson", height = "380px")
    )
  ),
  card(
    card_header(textOutput("mt_table_title", inline = TRUE)),
    div(class = "table-wrap", tableOutput("mt_table"))
  )
)


# ---- Betting lab ----
betting_page <- layout_sidebar(
  fillable = FALSE,
  sidebar = side(
    radioButtons(
      "bt_strategy", "In every match, bet on",
      choices = c(
        "The favourite (lowest odds)" = "fav",
        "The underdog (highest odds)" = "dog",
        "The home team" = "home",
        "A draw" = "draw",
        "The away team" = "away"
      )
    ),
    sliderInput("bt_odds", "Only bet if the odds are between", min = 1, max = 15, value = c(1, 15), step = 0.1, ticks = FALSE),
    sliderInput("bt_stake", "Money per bet (EUR)", min = 1, max = 100, value = 10, step = 1),
    checkboxGroupInput("bt_leagues", "Leagues", choices = league_levels, selected = league_levels),
    season_slider("bt_seasons")
  ),
  vb_row(
    vb("Bets placed", "bt_vb_bets", "receipt"),
    vb("Bets won", "bt_vb_won", "check2-circle"),
    vb("Return on money bet", "bt_vb_roi", "percent"),
    vb("Net result", "bt_vb_net", "cash-stack")
  ),
  card(
    full_screen = TRUE,
    card_header("Money won or lost over time"),
    plotlyOutput("bt_cumulative", height = "460px")
  )
)


# ---- Sources ----
sources_page <- layout_columns(
  col_widths = breakpoints(sm = 12, lg = c(6, 6)),
  class = "sources mt-3",
  card(
    card_header(bs_icon("database"), " Data"),
    tags$ul(
      tags$li(
        tags$a("Football-Data.co.uk", href = "https://www.football-data.co.uk/data.php", target = "_blank", rel = "noopener", .noWS = "after"),
        ": results, half-time scores, match statistics and Bet365 odds, one CSV per league and season."
      ),
      tags$li(
        "City coordinates: ",
        tags$a("OpenStreetMap", href = "https://www.openstreetmap.org/copyright", target = "_blank", rel = "noopener"),
        " contributors (Nominatim geocoder), ODbL. Country borders: Natural Earth, drawn by plotly."
      ),
      tags$li(str_glue(
        "{fmt_num(nrow(matches), 0)} matches, 7 leagues, seasons {season_label(first_season)} ",
        "to {season_label(current_season)} (running, until {format(last_update, '%d %b %Y')})."
      )),
      tags$li("Match statistics (shots, corners, cards) are missing for the oldest seasons of the 2. Bundesliga and the Eredivisie."),
      tags$li("2019/20: Ligue 1 and Eredivisie were stopped early because of COVID-19.")
    )
  ),
  card(
    card_header(bs_icon("gear"), " How it is built"),
    tags$ul(
      tags$li(tags$code("data-raw/download.R", .noWS = "after"), ": expand_grid() + pwalk() download all 147 files."),
      tags$li(tags$code("data-raw/prepare.R", .noWS = "after"), ": DuckDB reads all files in one query (union_by_name), dplyr cleans and unifies club names."),
      tags$li(tags$code("data-raw/locations.R", .noWS = "after"), ": home city of every club, geocoded once with OpenStreetMap."),
      tags$li(tags$code("global.R", .noWS = "after"), ": loads the data once, builds the team view and all final tables."),
      tags$li(tags$code("ui.R"), " / ", tags$code("server.R", .noWS = "after"), ": bslib layout, reactive() pipelines, cached plotly charts.")
    )
  ),
  card(
    card_header(bs_icon("rulers"), " Definitions"),
    tags$dl(
      tags$dt("League table"),
      tags$dd("3 points per win, 1 per draw; ties broken by goal difference, then goals scored. Some leagues use head-to-head results first, so a few ties may differ from the official table."),
      tags$dt("Home advantage"),
      tags$dd("Average of home team goals minus away team goals."),
      tags$dt("Chance implied by the odds"),
      tags$dd("1 / odds, rescaled so the three results add up to 100 % (this removes the bookmaker's margin)."),
      tags$dt("Favourite / underdog"),
      tags$dd("The result with the lowest / highest odds."),
      tags$dt("Biggest surprise"),
      tags$dd("The winner had the lowest chance according to the odds before kick-off."),
      tags$dt("Goals on the map"),
      tags$dd("All goals of a match count for the city of the home team's stadium.")
    )
  ),
  card(
    card_header(bs_icon("box-seam"), " Built with"),
    tags$p(
      "R, tidyverse, DuckDB, shiny, bslib, bsicons, plotly, scales. ",
      "Course: Advanced R for Data Analysis and Reporting, KIT 2026."
    ),
    tags$pre(
      class = "small",
      'source("football_app/data-raw/download.R")\nsource("football_app/data-raw/prepare.R")\nsource("football_app/data-raw/locations.R")\nshiny::runApp("football_app")'
    )
  )
)


# ---- Page ----
ui <- page_navbar(
  title = tags$span(bs_icon("dribbble"), " Torfabrik", tags$span(class = "brand-sub", "European football explorer")),
  window_title = "Torfabrik: European football explorer",
  lang = "en",
  theme = app_theme,
  navbar_options = navbar_options(bg = "#0d366b", theme = "dark"),
  fillable = FALSE,
  header = tagList(
    tags$head(
      # ?v= changes whenever the file changes, so browsers never keep an outdated stylesheet
      tags$link(rel = "stylesheet", href = str_c("styles.css?v=", as.integer(file.mtime("www/styles.css")))),
      tags$meta(name = "description", content = "Explore 20 years of European football: goals, maps, tables, teams and betting odds.")
    ),
    useBusyIndicators(spinners = TRUE, pulse = TRUE)
  ),
  nav_panel("Start", icon = bs_icon("house"), start_page),
  nav_panel("Map", icon = bs_icon("geo-alt"), map_page),
  nav_panel("Leagues", icon = bs_icon("graph-up"), leagues_page),
  nav_panel("Teams", icon = bs_icon("shield"), teams_page),
  nav_panel("Standings", icon = bs_icon("list-ol"), standings_page),
  nav_panel("Matches", icon = bs_icon("search"), matches_page),
  nav_panel("Betting lab", icon = bs_icon("coin"), betting_page),
  nav_spacer(),
  nav_item(tags$span(class = "navbar-text small update-note", str_glue("Data until {format(last_update, '%d %b %Y')}"))),
  nav_panel("Sources", icon = bs_icon("journal-text"), sources_page)
)
