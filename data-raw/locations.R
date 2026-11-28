# ============================================================
# LOCATIONS: HOME CITY OF EVERY CLUB -> football_app/data/team_locations.csv
# ============================================================
# Football-Data.co.uk has no coordinates. Every club gets the city it plays its home matches
# in (written by hand below), and OpenStreetMap's Nominatim geocoder turns the cities into
# latitude/longitude. Matches are played at the home team's ground, so this is where the goals fell.
# Run from the project root (Advanced_R_2026/) after prepare.R:
#   source("football_app/data-raw/locations.R")
# Nominatim allows one request per second: ~200 cities take about four minutes.

if (!require(pacman)) install.packages("pacman")
p_load(tidyverse, jsonlite)

# team (as in matches.csv), home city, ISO country code for the geocoder
clubs <- tribble(
  ~team,                   ~city,                     ~cc,
  # England and Wales
  "Arsenal",               "London",                  "gb",
  "Aston Villa",           "Birmingham",              "gb",
  "Birmingham",            "Birmingham",              "gb",
  "Blackburn",             "Blackburn",               "gb",
  "Blackpool",             "Blackpool",               "gb",
  "Bolton",                "Bolton",                  "gb",
  "Bournemouth",           "Bournemouth",             "gb",
  "Brentford",             "London",                  "gb",
  "Brighton",              "Brighton",                "gb",
  "Burnley",               "Burnley",                 "gb",
  "Cardiff",               "Cardiff",                 "gb",
  "Charlton",              "London",                  "gb",
  "Chelsea",               "London",                  "gb",
  "Coventry",              "Coventry",                "gb",
  "Crystal Palace",        "London",                  "gb",
  "Derby",                 "Derby",                   "gb",
  "Everton",               "Liverpool",               "gb",
  "Fulham",                "London",                  "gb",
  "Huddersfield",          "Huddersfield",            "gb",
  "Hull",                  "Kingston upon Hull",      "gb",
  "Ipswich",               "Ipswich",                 "gb",
  "Leeds",                 "Leeds",                   "gb",
  "Leicester",             "Leicester",               "gb",
  "Liverpool",             "Liverpool",               "gb",
  "Luton",                 "Luton",                   "gb",
  "Man City",              "Manchester",              "gb",
  "Man United",            "Manchester",              "gb",
  "Middlesbrough",         "Middlesbrough",           "gb",
  "Newcastle",             "Newcastle upon Tyne",     "gb",
  "Norwich",               "Norwich",                 "gb",
  "Nott'm Forest",         "Nottingham",              "gb",
  "Portsmouth",            "Portsmouth",              "gb",
  "QPR",                   "London",                  "gb",
  "Reading",               "Reading",                 "gb",
  "Sheffield United",      "Sheffield",               "gb",
  "Southampton",           "Southampton",             "gb",
  "Stoke",                 "Stoke-on-Trent",          "gb",
  "Sunderland",            "Sunderland",              "gb",
  "Swansea",               "Swansea",                 "gb",
  "Tottenham",             "London",                  "gb",
  "Watford",               "Watford",                 "gb",
  "West Brom",             "West Bromwich",           "gb",
  "West Ham",              "London",                  "gb",
  "Wigan",                 "Wigan",                   "gb",
  "Wolves",                "Wolverhampton",           "gb",
  # France and Monaco
  "Ajaccio",               "Ajaccio",                 "fr",
  "Ajaccio GFCO",          "Ajaccio",                 "fr",
  "Amiens",                "Amiens",                  "fr",
  "Angers",                "Angers",                  "fr",
  "Arles",                 "Avignon",                 "fr",
  "Auxerre",               "Auxerre",                 "fr",
  "Bastia",                "Bastia",                  "fr",
  "Bordeaux",              "Bordeaux",                "fr",
  "Boulogne",              "Boulogne-sur-Mer",        "fr",
  "Brest",                 "Brest",                   "fr",
  "Caen",                  "Caen",                    "fr",
  "Clermont",              "Clermont-Ferrand",        "fr",
  "Dijon",                 "Dijon",                   "fr",
  "Evian Thonon Gaillard", "Annecy",                  "fr",
  "Grenoble",              "Grenoble",                "fr",
  "Guingamp",              "Guingamp",                "fr",
  "Le Havre",              "Le Havre",                "fr",
  "Le Mans",               "Le Mans",                 "fr",
  "Lens",                  "Lens",                    "fr",
  "Lille",                 "Lille",                   "fr",
  "Lorient",               "Lorient",                 "fr",
  "Lyon",                  "Lyon",                    "fr",
  "Marseille",             "Marseille",               "fr",
  "Metz",                  "Metz",                    "fr",
  "Monaco",                "Monaco",                  "mc",
  "Montpellier",           "Montpellier",             "fr",
  "Nancy",                 "Nancy",                   "fr",
  "Nantes",                "Nantes",                  "fr",
  "Nice",                  "Nice",                    "fr",
  "Nimes",                 "Nîmes",                   "fr",
  "Paris FC",              "Paris",                   "fr",
  "Paris SG",              "Paris",                   "fr",
  "Reims",                 "Reims",                   "fr",
  "Rennes",                "Rennes",                  "fr",
  "Sedan",                 "Sedan",                   "fr",
  "Sochaux",               "Montbéliard",             "fr",
  "St Etienne",            "Saint-Étienne",           "fr",
  "Strasbourg",            "Strasbourg",              "fr",
  "Toulouse",              "Toulouse",                "fr",
  "Troyes",                "Troyes",                  "fr",
  "Valenciennes",          "Valenciennes",            "fr",
  # Germany
  "Aachen",                "Aachen",                  "de",
  "Aalen",                 "Aalen",                   "de",
  "Ahlen",                 "Ahlen",                   "de",
  "Augsburg",              "Augsburg",                "de",
  "Bayern Munich",         "München",                 "de",
  "Bielefeld",             "Bielefeld",               "de",
  "Bochum",                "Bochum",                  "de",
  "Braunschweig",          "Braunschweig",            "de",
  "Burghausen",            "Burghausen",              "de",
  "Cottbus",               "Cottbus",                 "de",
  "CZ Jena",               "Jena",                    "de",
  "Darmstadt",             "Darmstadt",               "de",
  "Dortmund",              "Dortmund",                "de",
  "Dresden",               "Dresden",                 "de",
  "Duisburg",              "Duisburg",                "de",
  "Ein Frankfurt",         "Frankfurt am Main",       "de",
  "Elversberg",            "Spiesen-Elversberg",      "de",
  "Erzgebirge Aue",        "Aue-Bad Schlema",         "de",
  "Essen",                 "Essen",                   "de",
  "FC Koln",               "Köln",                    "de",
  "Fortuna Dusseldorf",    "Düsseldorf",              "de",
  "Frankfurt FSV",         "Frankfurt am Main",       "de",
  "Freiburg",              "Freiburg im Breisgau",    "de",
  "Greuther Furth",        "Fürth",                   "de",
  "Hamburg",               "Hamburg",                 "de",
  "Hannover",              "Hannover",                "de",
  "Hansa Rostock",         "Rostock",                 "de",
  "Heidenheim",            "Heidenheim an der Brenz", "de",
  "Hertha",                "Berlin",                  "de",
  "Hoffenheim",            "Sinsheim",                "de",
  "Holstein Kiel",         "Kiel",                    "de",
  "Ingolstadt",            "Ingolstadt",              "de",
  "Kaiserslautern",        "Kaiserslautern",          "de",
  "Karlsruhe",             "Karlsruhe",               "de",
  "Koblenz",               "Koblenz",                 "de",
  "Leverkusen",            "Leverkusen",              "de",
  "M'gladbach",            "Mönchengladbach",         "de",
  "Magdeburg",             "Magdeburg",               "de",
  "Mainz",                 "Mainz",                   "de",
  "Munich 1860",           "München",                 "de",
  "Nurnberg",              "Nürnberg",                "de",
  "Oberhausen",            "Oberhausen",              "de",
  "Offenbach",             "Offenbach am Main",       "de",
  "Osnabruck",             "Osnabrück",               "de",
  "Paderborn",             "Paderborn",               "de",
  "Preußen Münster",       "Münster",                 "de",
  "RB Leipzig",            "Leipzig",                 "de",
  "Regensburg",            "Regensburg",              "de",
  "Sandhausen",            "Sandhausen",              "de",
  "Schalke 04",            "Gelsenkirchen",           "de",
  "St Pauli",              "Hamburg",                 "de",
  "Stuttgart",             "Stuttgart",               "de",
  "Ulm",                   "Ulm",                     "de",
  "Union Berlin",          "Berlin",                  "de",
  "Unterhaching",          "Unterhaching",            "de",
  "Wehen",                 "Wiesbaden",               "de",
  "Werder Bremen",         "Bremen",                  "de",
  "Wolfsburg",             "Wolfsburg",               "de",
  "Wurzburger Kickers",    "Würzburg",                "de",
  # Italy
  "Ascoli",                "Ascoli Piceno",           "it",
  "Atalanta",              "Bergamo",                 "it",
  "Bari",                  "Bari",                    "it",
  "Benevento",             "Benevento",               "it",
  "Bologna",               "Bologna",                 "it",
  "Brescia",               "Brescia",                 "it",
  "Cagliari",              "Cagliari",                "it",
  "Carpi",                 "Carpi",                   "it",
  "Catania",               "Catania",                 "it",
  "Cesena",                "Cesena",                  "it",
  "Chievo",                "Verona",                  "it",
  "Como",                  "Como",                    "it",
  "Cremonese",             "Cremona",                 "it",
  "Crotone",               "Crotone",                 "it",
  "Empoli",                "Empoli",                  "it",
  "Fiorentina",            "Firenze",                 "it",
  "Frosinone",             "Frosinone",               "it",
  "Genoa",                 "Genova",                  "it",
  "Inter",                 "Milano",                  "it",
  "Juventus",              "Torino",                  "it",
  "Lazio",                 "Roma",                    "it",
  "Lecce",                 "Lecce",                   "it",
  "Livorno",               "Livorno",                 "it",
  "Messina",               "Messina",                 "it",
  "Milan",                 "Milano",                  "it",
  "Monza",                 "Monza",                   "it",
  "Napoli",                "Napoli",                  "it",
  "Novara",                "Novara",                  "it",
  "Palermo",               "Palermo",                 "it",
  "Parma",                 "Parma",                   "it",
  "Pescara",               "Pescara",                 "it",
  "Pisa",                  "Pisa",                    "it",
  "Reggina",               "Reggio Calabria",         "it",
  "Roma",                  "Roma",                    "it",
  "Salernitana",           "Salerno",                 "it",
  "Sampdoria",             "Genova",                  "it",
  "Sassuolo",              "Reggio Emilia",           "it",
  "Siena",                 "Siena",                   "it",
  "Spal",                  "Ferrara",                 "it",
  "Spezia",                "La Spezia",               "it",
  "Torino",                "Torino",                  "it",
  "Udinese",               "Udine",                   "it",
  "Venezia",               "Venezia",                 "it",
  "Verona",                "Verona",                  "it",
  # Netherlands
  "Ajax",                  "Amsterdam",               "nl",
  "Almere City",           "Almere",                  "nl",
  "AZ Alkmaar",            "Alkmaar",                 "nl",
  "Cambuur",               "Leeuwarden",              "nl",
  "Den Haag",              "Den Haag",                "nl",
  "Dordrecht",             "Dordrecht",               "nl",
  "Excelsior",             "Rotterdam",               "nl",
  "FC Emmen",              "Emmen",                   "nl",
  "Feyenoord",             "Rotterdam",               "nl",
  "For Sittard",           "Sittard",                 "nl",
  "Go Ahead Eagles",       "Deventer",                "nl",
  "Graafschap",            "Doetinchem",              "nl",
  "Groningen",             "Groningen",               "nl",
  "Heerenveen",            "Heerenveen",              "nl",
  "Heracles",              "Almelo",                  "nl",
  "NAC Breda",             "Breda",                   "nl",
  "Nijmegen",              "Nijmegen",                "nl",
  "PSV Eindhoven",         "Eindhoven",               "nl",
  "Roda JC",               "Kerkrade",                "nl",
  "Sparta Rotterdam",      "Rotterdam",               "nl",
  "Telstar",               "Velsen",                  "nl",
  "Twente",                "Enschede",                "nl",
  "Utrecht",               "Utrecht",                 "nl",
  "Vitesse",               "Arnhem",                  "nl",
  "Volendam",              "Volendam",                "nl",
  "VVV Venlo",             "Venlo",                   "nl",
  "Waalwijk",              "Waalwijk",                "nl",
  "Willem II",             "Tilburg",                 "nl",
  "Zwolle",                "Zwolle",                  "nl",
  # Spain
  "Alaves",                "Vitoria-Gasteiz",         "es",
  "Almeria",               "Almería",                 "es",
  "Ath Bilbao",            "Bilbao",                  "es",
  "Ath Madrid",            "Madrid",                  "es",
  "Barcelona",             "Barcelona",               "es",
  "Betis",                 "Sevilla",                 "es",
  "Cadiz",                 "Cádiz",                   "es",
  "Celta",                 "Vigo",                    "es",
  "Cordoba",               "Córdoba",                 "es",
  "Eibar",                 "Eibar",                   "es",
  "Elche",                 "Elche",                   "es",
  "Espanol",               "Cornellà de Llobregat",   "es",
  "Getafe",                "Getafe",                  "es",
  "Gimnastic",             "Tarragona",               "es",
  "Girona",                "Girona",                  "es",
  "Granada",               "Granada",                 "es",
  "Hercules",              "Alicante",                "es",
  "Huesca",                "Huesca",                  "es",
  "La Coruna",             "A Coruña",                "es",
  "Las Palmas",            "Las Palmas de Gran Canaria", "es",
  "Leganes",               "Leganés",                 "es",
  "Levante",               "Valencia",                "es",
  "Malaga",                "Málaga",                  "es",
  "Mallorca",              "Palma",                   "es",
  "Murcia",                "Murcia",                  "es",
  "Numancia",              "Soria",                   "es",
  "Osasuna",               "Pamplona",                "es",
  "Oviedo",                "Oviedo",                  "es",
  "Real Madrid",           "Madrid",                  "es",
  "Recreativo",            "Huelva",                  "es",
  "Santander",             "Santander",               "es",
  "Sevilla",               "Sevilla",                 "es",
  "Sociedad",              "San Sebastián",           "es",
  "Sp Gijon",              "Gijón",                   "es",
  "Tenerife",              "Santa Cruz de Tenerife",  "es",
  "Valencia",              "Valencia",                "es",
  "Valladolid",            "Valladolid",              "es",
  "Vallecano",             "Madrid",                  "es",
  "Villarreal",            "Villarreal",              "es",
  "Xerez",                 "Jerez de la Frontera",    "es",
  "Zaragoza",              "Zaragoza",                "es"
)

# Every home team in the data needs a city, and no club is listed twice
matches <- read_csv("football_app/data/matches.csv", show_col_types = FALSE)

missing <- matches |>
  distinct(team = home_team) |>
  anti_join(clubs, by = "team")
if (nrow(missing) > 0) stop("No city for: ", str_flatten_comma(missing$team))
stopifnot(!anyDuplicated(clubs$team))

# One request per city, cached: re-running only asks for cities not yet in the file
cache_file <- "football_app/data-raw/geocode_cache.csv"
cache <- if (file.exists(cache_file)) {
  read_csv(cache_file, show_col_types = FALSE)
} else {
  tibble(city = character(), cc = character(), lat = double(), lon = double())
}

options(HTTPUserAgent = "football-explorer-course-app/1.0 (R)")

geocode_city <- function(city, cc) {
  url <- str_glue(
    "https://nominatim.openstreetmap.org/search?format=json&limit=1",
    "&city={URLencode(city, reserved = TRUE)}&countrycodes={cc}"
  )
  hit <- fromJSON(url)
  Sys.sleep(1.1)
  if (length(hit) == 0) {
    # a few places (e.g. Monaco, Volendam) are not "cities" in OpenStreetMap: free-text search
    hit <- fromJSON(str_glue(
      "https://nominatim.openstreetmap.org/search?format=json&limit=1",
      "&q={URLencode(city, reserved = TRUE)}&countrycodes={cc}"
    ))
    Sys.sleep(1.1)
  }
  if (length(hit) == 0) return(tibble(lat = NA_real_, lon = NA_real_))
  tibble(lat = as.numeric(hit$lat[1]), lon = as.numeric(hit$lon[1]))
}

new_cities <- clubs |>
  distinct(city, cc) |>
  anti_join(cache, by = c("city", "cc"))

if (nrow(new_cities) > 0) {
  message("Geocoding ", nrow(new_cities), " cities ...")
  cache <- new_cities |>
    mutate(coords = map2(city, cc, geocode_city)) |>
    unnest(coords) |>
    bind_rows(cache)
  write_csv(cache, cache_file)
}

team_locations <- clubs |>
  left_join(cache, by = c("city", "cc"))

# Sanity check: every point inside a box around Western Europe
stopifnot(
  !anyNA(team_locations$lat),
  all(between(team_locations$lat, 27, 60)),
  all(between(team_locations$lon, -18, 20))
)

team_locations |>
  select(team, city, lat, lon) |>
  write_csv("football_app/data/team_locations.csv")
