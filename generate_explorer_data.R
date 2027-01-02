####################################################################################
#  Script-file:   generate_explorer_data.R
#  Project:       CricketStatsHub
#  Author:        Cooper Denny
#
#  Purpose:       Write the data behind the stats explorer on cooperdenny.github.io:
#                 one JSON file per format, holding every innings batted and bowled,
#                 plus index.json listing the formats and how complete each one is.
#
#  Usage:         Rscript generate_explorer_data.R [output folder] [format ...]
#                 Rscript generate_explorer_data.R explorer_data tests-men odis-men
#
#  Men's Tests before Cricsheet begins come from explorer_history.R.
#
#  The browser does all the filtering, so the files carry innings, not averages.
#  Columns are stored as arrays (not one object per row) to keep the files small:
#    players  [name, full name, batting hand, bowling type]      teams  name
#    grounds  [name, index into countries]                       countries  name
#    matches  date (yyyymmdd), a and b (team), g (ground),
#             w (result: 0 a won, 1 b won, 2 drawn, 3 tied, 4 no result), e (tournament, see below)
#    batting  m (match, as the step from the row above), i (innings), s (0 = player in team a, 1 = b),
#             p (player), r runs, b balls (-1 where the scorecard doesn't say), f fours, x sixes, o out (1/0), n batting position
#    bowling  m, i, s, p, b balls, r runs, w wickets
####################################################################################

source("fetch_cricket_data.R")
source("explorer_places.R")
source("explorer_history.R")
library(jsonlite)

# Names with accents only match between files when both are read as UTF-8
if (!l10n_info()$`UTF-8`) Sys.setlocale("LC_CTYPE", "C.UTF-8")

formats <- tribble(
  ~id,           ~label,               ~competition, ~gender,  ~missing_section,
  "tests-men",   "Men's Tests",        "tests",      "male",   "Test Matches",
  "odis-men",    "Men's ODIs",         "odis",       "male",   "Odi Matches",
  "t20is-men",   "Men's T20Is",        "t20s",       "male",   "T20i Matches",
  "bbl",         "Big Bash",           "bbl",        "male",   "Big bash league Matches",
  "ipl",         "IPL",                "ipl",        "male",   "Indian premier league Matches",
  "tests-women", "Women's Tests",      "tests",      "female", "Test Matches",
  "odis-women",  "Women's ODIs",       "odis",       "female", "Odi Matches",
  "t20is-women", "Women's T20Is",      "t20s",       "female", "T20i Matches",
  "wbbl",        "Women's Big Bash",   "wbb",        "female", "Women's big bash league Matches"
)

# What a reader should know about each format's coverage, beyond its dates and Cricsheet's count of missing matches.
# Cricsheet withholds Afghanistan's men's matches: https://cricsheet.org/article/explanation-for-withholding-of-afghanistani-matches/
coverage_notes <- c(
  "tests-men" = "Afghanistan’s Tests since 2024 are missing. Older scorecards often leave out balls faced, so a strike rate needs them for nine innings in ten.",
  "odis-men" = "Anyone who played before then is missing their earlier matches, and Afghanistan’s are left out.",
  "t20is-men" = "Afghanistan’s matches are left out.",
  "tests-women" = "Anyone who played before then is missing their earlier matches.",
  "odis-women" = "Anyone who played before then is missing their earlier matches.",
  "t20is-women" = "Anyone who played before then is missing their earlier matches.",
  "wbbl" = "The first two seasons are partial."
)

# The same tournament goes by different names from year to year. Qualifiers are not World Cups.
tournaments <- c(
  "ICC Cricket World Cup" = 1, "ICC World Cup" = 1, "World Cup" = 1, "ICC Men's T20 World Cup" = 1,
  "ICC World Twenty20" = 1, "World T20" = 1, "ICC Women's World Cup" = 1, "ICC Women's T20 World Cup" = 1,
  "Women's World T20" = 1, "ICC Women's World Twenty20" = 1, "ICC Champions Trophy" = 2
)

# "Right-arm medium-fast" and "Right arm Medium fast" are the same thing; the first style listed is the main one.
# Returns one of six types, or NA where the source gives only an arm.
bowling_type <- function(style) {
  s <- tolower(str_replace_all(str_remove(style, ",.*$"), "-", " "))
  case_when(
    str_detect(s, "legbreak")                              ~ "Leg spin",
    str_detect(s, "offbreak")                              ~ "Off spin",
    str_detect(s, "orthodox")                              ~ "Left-arm orthodox",
    str_detect(s, "wrist spin")                            ~ "Left-arm wrist spin",
    str_detect(s, "^left arm") & str_detect(s, "fast|medium")  ~ "Left-arm pace",
    str_detect(s, "^right arm") & str_detect(s, "fast|medium") ~ "Right-arm pace"
  )
}

batting_hand <- function(style) {
  case_when(str_detect(style, "^Right.?hand") ~ "Right", str_detect(style, "^Left.?hand") ~ "Left")
}

# "DB Sharma", Deepti Bhagwan Sharma, becomes "Deepti Sharma". Only when the initials and surname agree, and never with
# three initials or more or for Sri Lankans, whose first name on paper is often a family name.
first_and_last <- function(name, full, country) {
  initials <- str_extract(name, "^[A-Z]{1,2}(?= )")
  surname  <- str_remove(name, "^[A-Z]{1,2} ")
  given    <- str_sub(full, 1, -(nchar(surname) + 2))
  agrees   <- str_ends(full, fixed(paste0(" ", surname))) & nchar(word(given, 1)) > 2 &
    str_remove_all(given, "(?<=\\b\\w)\\w+| ") == initials
  if_else(coalesce(agrees & country != "Sri Lanka", FALSE), paste(word(given, 1), surname), NA_character_)
}

# 0-based position of each value in a lookup, which is how the JSON refers to players, teams and grounds
index0 <- function(x, table) {
  i <- match(x, table) - 1L
  stopifnot("a value is missing from its lookup" = !anyNA(i))
  i
}

# Cricsheet's own list of matches it is missing from the period it covers: a tibble of section, gender, date
fetch_missing_matches <- function() {
  lines <- readLines("https://cricsheet.org/missing/", warn = FALSE, encoding = "UTF-8") |>
    str_remove_all("<[^>]*>") |>
    str_trim()
  tibble(line = lines[lines != ""]) |>
    mutate(
      section = if_else(str_detect(line, " Matches$"), line, NA_character_),
      gender  = case_when(line == "Female matches" ~ "female", line == "Male matches" ~ "male"),
      date    = str_extract(line, "^\\d{4}-\\d{2}-\\d{2}$")
    ) |>
    fill(section, gender) |>
    filter(!is.na(date)) |>
    select(section, gender, date)
}

# The ground's display name and host country for each match; stops on a place explorer_places.R doesn't know
locate_matches <- function(matches) {
  cities <- enframe(city_countries, name = "country", value = "city") |> unnest(city)
  located <- matches |>
    left_join(cities, by = "city") |>
    mutate(country = coalesce(unname(ground_countries[venue]), country), # some matches have no city
           ground  = coalesce(unname(ground_names[venue]), venue))

  unknown <- filter(located, is.na(country)) |> distinct(city, venue)
  if (nrow(unknown) > 0) {
    print(unknown, n = Inf)
    stop("Add these places to explorer_places.R")
  }
  located
}

build_format <- function(competition, gender) {
  bbb <- fetch_cricket_data(competition, "bbb", gender)
  if (!competition %in% multi_day_codes) bbb <- filter(bbb, innings <= 2)
  info <- read_cricsheet_info(competition, gender)

  matches <- info |>
    filter(key %in% c("date", "event", "venue", "city", "winner", "eliminator", "outcome")) |>
    distinct(file_id, key, .keep_all = TRUE) |>
    select(match_id = file_id, key, value) |>
    pivot_wider(names_from = key, values_from = value)
  for (col in c("event", "city", "winner", "eliminator", "outcome")) {
    if (!col %in% names(matches)) matches[[col]] <- NA_character_
  }
  teams <- info |>
    filter(key == "team") |>
    summarise(a = first(value), b = nth(value, 2), .by = file_id)

  matches <- matches |>
    inner_join(teams, by = c("match_id" = "file_id")) |>
    filter(match_id %in% as.character(bbb$match_id)) |>
    mutate(winner = coalesce(winner, eliminator),
           result = case_when(winner == a ~ 0L, winner == b ~ 1L, outcome == "draw" ~ 2L,
                              outcome == "tie" ~ 3L, outcome == "no result" ~ 4L),
           day = as.integer(str_remove_all(date, "/"))) |>
    locate_matches() |>
    arrange(day, match_id)
  stopifnot("every match has a result" = !anyNA(matches$result))

  # A player's id comes from the match's own registry: two players can share a name, and one can change theirs
  registry <- info |>
    filter(key == "registry") |>
    distinct(match_id = file_id, name = value2, id = value3)

  # Order of first appearance at the crease; the striker of the first ball takes guard first
  positions <- bbb |>
    mutate(ball_no = row_number()) |>
    select(match_id, innings, ball_no, striker, non_striker) |>
    pivot_longer(c(striker, non_striker), names_to = "end", values_to = "name") |>
    distinct(match_id, innings, name) |>
    mutate(position = row_number(), .by = c(match_id, innings))

  # A few T20I registries leave a player out: use their id from other matches if the name has just one, else the name
  by_name <- distinct(registry, name, other = id) |> filter(n() == 1, .by = name)
  with_id <- function(rows) {
    mutate(rows, match_id = as.character(match_id)) |>
      left_join(registry, by = c("match_id", "name")) |>
      left_join(by_name, by = "name") |>
      mutate(id = coalesce(id, other, paste0("name:", name)))
  }
  batting <- summarise_batting(bbb) |>
    rename(name = batter, team = batting_team) |>
    left_join(positions, by = c("match_id", "innings", "name")) |>
    with_id()
  bowling <- summarise_bowling(bbb) |>
    rename(name = bowler, team = bowling_team) |>
    with_id()

  if (competition == "tests" && gender == "male") {
    history <- read_test_history(matches)
    matches <- bind_rows(matches, history$matches) |> arrange(day, match_id)
    batting <- bind_rows(batting, history$batting)
    bowling <- bind_rows(bowling, history$bowling)
  }
  place <- transmute(matches, match_id, match = row_number() - 1L, a, day)
  batting <- left_join(batting, place, by = "match_id") |>
    mutate(side = if_else(team == a, 0L, 1L), balls_faced = coalesce(balls_faced, -1L)) |>
    arrange(match, innings, position)
  bowling <- left_join(bowling, place, by = "match_id") |>
    mutate(side = if_else(team == a, 0L, 1L)) |>
    arrange(match, innings, desc(wickets), runs_conceded)
  stopifnot("every player has an id" = !anyNA(c(batting$id, bowling$id)))

  meta <- cricketdata::player_meta |>
    distinct(cricsheet_id, .keep_all = TRUE) |>
    transmute(id = cricsheet_id, full = str_squish(full_name), from = coalesce(country, ""),
              hand = batting_hand(batting_style), type = bowling_type(bowling_style))
  players <- bind_rows(select(batting, id, name, day), select(bowling, id, name, day)) |>
    slice_max(day, n = 1, by = id, with_ties = FALSE) |> # the name they play under now
    left_join(meta, by = "id") |>
    left_join(common_names, by = "id") |>
    mutate(name = coalesce(common, first_and_last(name, full, from), name)) |>
    arrange(name, id)

  team_names <- sort(unique(c(matches$a, matches$b)))
  countries  <- sort(unique(matches$country))
  grounds    <- distinct(matches, ground, country) |> arrange(ground)
  twice <- grounds$ground[duplicated(grounds$ground)]
  if (length(twice) > 0) stop("In two countries: ", str_flatten_comma(twice))
  step <- function(m) m - lag(m, default = 0L)
  blank <- function(x) coalesce(x, "")

  list(
    players   = pmap(players, \(name, full, hand, type, ...) c(name, blank(full), blank(hand), blank(type))),
    teams     = team_names,
    countries = countries,
    grounds   = map2(grounds$ground, index0(grounds$country, countries), list),
    matches   = list(date = matches$day, a = index0(matches$a, team_names), b = index0(matches$b, team_names),
                     g = index0(matches$ground, grounds$ground), w = matches$result,
                     e = as.integer(coalesce(unname(tournaments[matches$event]), 0))),
    batting   = with(batting, list(m = step(match), i = innings, s = side, p = index0(id, players$id), r = runs,
                     b = balls_faced, f = fours, x = sixes, o = as.integer(!not_out), n = position)),
    bowling   = with(bowling, list(m = step(match), i = innings, s = side, p = index0(id, players$id), b = balls,
                     r = runs_conceded, w = wickets))
  )
}

args    <- commandArgs(trailingOnly = TRUE)
out_dir <- if (length(args) > 0) args[1] else "explorer_data"
wanted  <- if (length(args) > 1) args[-1] else formats$id
stopifnot("unknown format" = wanted %in% formats$id)
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

missing_matches <- fetch_missing_matches()
common_names    <- read_common_names()
index_path <- file.path(out_dir, "index.json")
index <- if (file.exists(index_path)) read_json(index_path)$formats else list()
names(index) <- map_chr(index, "id")

for (f in transpose(filter(formats, id %in% wanted))) {
  data <- build_format(f$competition, f$gender)
  write_json(data, file.path(out_dir, paste0(f$id, ".json")), auto_unbox = TRUE)

  first   <- min(data$matches$date)
  tracked <- any(missing_matches$section == f$missing_section) # some formats aren't on the list at all
  gaps  <- missing_matches |>
    filter(section == f$missing_section, gender == f$gender, as.integer(str_remove_all(date, "-")) >= first)
  # History fills every gap on the list for men's Tests; what's left is Afghanistan since it ends
  if (f$id == "tests-men") gaps <- gaps[0, ]
  index[[f$id]] <- list(
    id = f$id, label = f$label, matches = length(data$matches$date), from = first, to = max(data$matches$date),
    missing = if (tracked) nrow(gaps) else -1L, # -1: Cricsheet doesn't say
    lastMissing = if (nrow(gaps) > 0) as.integer(str_sub(max(gaps$date), 1, 4)) else 0L,
    note = coalesce(unname(coverage_notes[f$id]), "")
  )
  message(sprintf("%-12s %5d matches, %6d batting and %6d bowling innings, %5d players, %d missing",
                  f$id, length(data$matches$date), length(data$batting$m), length(data$bowling$m), length(data$players), nrow(gaps)))
}

write_json(list(updated = format(Sys.Date()), formats = unname(index[intersect(formats$id, names(index))])),
           index_path, auto_unbox = TRUE)
