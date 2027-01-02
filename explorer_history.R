# Test matches from before Cricsheet begins, for generate_explorer_data.R.
#
# Source: scorecards of every men's Test from 1877 to December 2023, in Cricinfo's own match and player ids,
# uploaded to Hugging Face by bhuvaneshprasad with no stated licence. cricketdata::fetch_cricinfo() returns the
# same innings, but Cricinfo blocks it from some machines. The version is pinned so the figures can't shift.
#
# Checked January 2027 against Cricsheet, ball by ball, on the 786 Tests in both: 28,640 of 28,641 batting innings
# agree on runs and dismissal. It leaves out 12th batters (concussion substitutes), so Cricsheet wins where it
# has the match. Older scorecards often have no balls faced: those are NA here, never 0.

history_url <- paste0("https://huggingface.co/datasets/bhuvaneshprasad/test-cricket-dataset-1877-2014/resolve/",
                      "d63e838c0d537afb843bd7e96f628bb175846696/")

# Players the source gives an id but no name. Each was identified from cricket_batting in the CRAN package weird,
# by being the only man with that country, debut year, innings, runs and highest score. Two needed one more fact:
# Dixon and Tuckett made their only appearances in the same match without scoring, and only Dixon took wickets.
history_names <- c(
  "174" = "LH Gay", "186" = "FJ Cook", "188" = "RA Gleeson", "192" = "CFW Hime", "305" = "RA Young", "344" = "JW McLaren",
  "366" = "CD Dixon", "367" = "LR Tuckett", "414" = "N Reid", "572" = "J Arnold", "609" = "HH Alexander", "631" = "MJ Gopalan",
  "635" = "Yuvraj of Patiala", "641" = "HI Ebeling", "696" = "JH Parks", "713" = "GE Bond", "786" = "JB Plimsoll",
  "829" = "GM Emmett", "847" = "MA Hanley", "849" = "MR Rege", "969" = "AHP Scott", "1031" = "VN Swamy", "1041" = "AT Roberts",
  "1048" = "AI Taylor", "1093" = "KN Slater", "1191" = "Javed Akhtar", "1256" = "KE Palmer", "1276" = "PJ Allan",
  "1371" = "KH Eastwood", "1373" = "HK Jayantilal", "1388" = "AB Howard", "1493" = "Imtiaz Ali", "1705" = "MD Wettimuny",
  "1707" = "RPW Guneratne", "1787" = "CDUS Weerasinghe", "1992" = "IBA Allen", "5668" = "MJ Nicholson", "10464" = "GR Breese",
  "70970" = "Munir Ahmad", "90229" = "Abdul Wasi", "95035" = "Abdul Malik"
)

# Grounds under old names, or that need their city: source name = name to show. Anything else takes the name
# Cricsheet uses for the same ground, learned from the matches both sources have.
history_grounds <- c(
  "Exhibition Ground" = "Exhibition Ground, Brisbane", "Bundaberg Rum Stadium" = "Cazalys Stadium, Cairns",
  "Chittagong Stadium" = "MA Aziz Stadium, Chattogram", "Dacca Stadium" = "Bangabandhu National Stadium, Dhaka",
  "Bramall Lane" = "Bramall Lane, Sheffield", "Gujarat Stadium" = "Narendra Modi Stadium, Ahmedabad",
  "Karnataka State Cricket Association Stadium" = "M Chinnaswamy Stadium, Bengaluru", "Sector 16 Stadium" = "Sector 16 Stadium, Chandigarh",
  "Corporation Stadium" = "Corporation Stadium, Chennai", "Madras Cricket Club Ground" = "MA Chidambaram Stadium",
  "Barabati Stadium" = "Barabati Stadium, Cuttack", "Rajiv Gandhi International Cricket Stadium" = "Rajiv Gandhi Stadium, Dehradun",
  "Fateh Maidan" = "Lal Bahadur Shastri Stadium, Hyderabad", "Lal Bahadur Shastri Stadium" = "Lal Bahadur Shastri Stadium, Hyderabad",
  "Sawai Mansingh Stadium" = "Sawai Mansingh Stadium, Jaipur", "Burlton Park" = "Burlton Park, Jalandhar",
  "Bharat Ratna Shri Atal Bihari Vajpayee Ekana Cricket Stadium" = "Bharat Ratna Shri Atal Bihari Vajpayee Ekana Cricket Stadium, Lucknow",
  "KD Singh Babu Stadium" = "KD Singh Babu Stadium, Lucknow", "University Ground" = "University Ground, Lucknow",
  "Lord's, Durban" = "Lord's, Durban", "Gymkhana Ground" = "Gymkhana Ground, Mumbai", "Lancaster Park" = "Lancaster Park, Christchurch", "Carisbrook" = "Carisbrook, Dunedin",
  "Trust Bank Park" = "Seddon Park, Hamilton", "Westpac Park" = "Seddon Park, Hamilton", "WestpacTrust Park" = "Seddon Park, Hamilton",
  "Dring Stadium" = "Dring Stadium, Bahawalpur", "Municipal Stadium" = "Municipal Stadium, Gujranwala", "Niaz Stadium" = "Niaz Stadium, Hyderabad, Sind",
  "Defence Cricket Stadium" = "Defence Cricket Stadium, Karachi", "Bagh-e-Jinnah" = "Bagh-e-Jinnah, Lahore", "Lahore Stadium" = "Gaddafi Stadium, Lahore",
  "Ibn-e-Qasim Bagh Stadium" = "Ibn-e-Qasim Bagh Stadium, Multan", "Arbab Niaz Stadium" = "Arbab Niaz Stadium, Peshawar",
  "Services Ground" = "Services Ground, Peshawar", "Pindi Club Ground" = "Pindi Club Ground, Rawalpindi", "Sheikhupura Stadium" = "Sheikhupura Stadium",
  "Jinnah Stadium" = "Jinnah Stadium, Sialkot", "Goodyear Park" = "Mangaung Oval, Bloemfontein", "Centurion Park" = "SuperSport Park, Centurion",
  "Buffalo Park" = "Buffalo Park, East London", "Crusaders Ground" = "St George's Park, Gqeberha", "Ellis Park" = "Ellis Park, Johannesburg",
  "Old Wanderers" = "Old Wanderers, Johannesburg", "North West Cricket Stadium" = "JB Marks Oval, Potchefstroom",
  "Colombo Cricket Club Ground" = "Colombo Cricket Club Ground", "Khettarama Stadium" = "R Premadasa Stadium, Colombo",
  "Tyronne Fernando Stadium" = "Tyronne Fernando Stadium, Moratuwa", "Zayed Cricket Stadium" = "Sheikh Zayed Stadium, Abu Dhabi",
  "Sharjah Cricket Association Stadium" = "Sharjah Cricket Stadium", "Bourda" = "Bourda, Georgetown",
  "Queen's Park (New)" = "National Cricket Stadium, St George's, Grenada", "Bulawayo Athletic Club" = "Bulawayo Athletic Club"
)

read_history_file <- function(file) {
  read_csv(paste0(history_url, file), col_types = cols(.default = "c"), progress = FALSE)
}

# Cricinfo's id for a player's page is the one cricketdata's player table carries, which leads to the Cricsheet id
history_people <- function() {
  read_history_file("players_info.csv") |>
    left_join(distinct(cricketdata::player_meta, cricinfo_id, .keep_all = TRUE) |>
                transmute(player_object_id = as.character(cricinfo_id), cricsheet_id), by = "player_object_id") |>
    transmute(player_id, id = coalesce(cricsheet_id, paste0("history:", player_id)), name = player_name)
}

# Players' names as Cricinfo prints them, for every format: id, common
read_common_names <- function() {
  history_people() |> distinct(id, .keep_all = TRUE) |> select(id, common = name)
}

# The Tests Cricsheet doesn't have, in the same shape build_format() makes from Cricsheet: a list of
# matches, batting and bowling. `cricsheet` is build_format()'s own matches table.
read_test_history <- function(cricsheet) {
  games   <- read_history_file("test_Matches_Data.csv") |>
    mutate(`Match Venue (Stadium)` = if_else(`Match Venue (Stadium)` == "Lord's" & `Match Venue (City)` == "Durban",
                                             "Lord's, Durban", `Match Venue (Stadium)`)) # four Tests, 1910 to 1921
  batting <- read_history_file("test_Batting_Card.csv")
  bowling <- read_history_file("test_Bowling_Card.csv")
  stopifnot("every Test number is here once" = setequal(as.integer(games$`TEST Match No`), seq_len(nrow(games))))

  ids <- bind_rows(history_people(), tibble(player_id = names(history_names), id = paste0("history:", names(history_names)),
                                            name = unname(history_names)))

  grounds <- games |>
    inner_join(select(cricsheet, match_id, ground), by = c("Match ID" = "match_id")) |>
    count(stadium = `Match Venue (Stadium)`, ground) |>
    slice_max(n, n = 1, by = stadium, with_ties = FALSE)
  matches <- games |>
    transmute(match_id = `Match ID`, day = as.integer(str_remove_all(`Match Start Date`, "-")),
              a = `Team1 Name`, b = `Team2 Name`, stadium = `Match Venue (Stadium)`,
              country = recode(`Match Venue (Country)`, "England" = "England & Wales"),
              result = case_when(`Match Winner` == a ~ 0L, `Match Winner` == b ~ 1L,
                                 `Match Result Text` == "Match drawn" ~ 2L, `Match Result Text` == "Match tied" ~ 3L)) |>
    left_join(grounds, by = "stadium") |>
    mutate(ground = coalesce(ground, unname(history_grounds[stadium])), event = NA_character_) |>
    filter(!match_id %in% cricsheet$match_id)
  if (anyNA(matches$ground)) stop("Add to history_grounds: ", str_flatten_comma(unique(matches$stadium[is.na(matches$ground)])))

  number <- function(x) as.integer(as.numeric(x))
  batting <- batting |>
    filter(`Match ID` %in% matches$match_id) |>
    mutate(position = row_number(), .by = c(`Match ID`, innings)) |> # the card is in batting order
    filter(wicketType != "DNB") |>
    transmute(match_id = `Match ID`, innings = number(innings), team, player_id = batsman, position, runs = number(runs),
              balls_faced = number(balls), fours = coalesce(number(fours), 0L), sixes = coalesce(number(sixes), 0L), not_out = isOut != "True")
  bowling <- bowling |>
    filter(`Match ID` %in% matches$match_id) |>
    transmute(match_id = `Match ID`, innings = number(innings), team, player_id = as.character(number(`bowler id`)),
              balls = number(balls), runs_conceded = number(conceded), wickets = number(wickets))
  named <- \(rows) left_join(rows, ids, by = "player_id") |> select(-player_id)
  list(matches = matches, batting = named(batting), bowling = named(bowling))
}
