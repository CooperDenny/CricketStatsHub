# CricketStatsHub

R-based library for fetching clean cricket data from international and domestic competitions on demand.

## Structure

```
CricketStatsHub/
├── fetch_cricket_data.R   # Core function — source this to use the library
├── update_cricket_data.R  # Example usage of fetch_cricket_data()
├── generate_bbl_dashboard_data.R  # Writes bbl_dashboard_data.json (latest BBL season, or the one named)
├── generate_explorer_data.R  # Writes one JSON of innings per format for the records finder on cooperdenny.github.io
├── explorer_places.R      # Country of every ground, and renamed grounds (used by generate_explorer_data.R)
├── explorer_history.R     # Men's Tests Cricsheet doesn't have, back to 1877 (used by generate_explorer_data.R)
└── bbl_dashboard.html     # Static dashboard that loads the JSON (serve over HTTP)
```

## Usage

Source `fetch_cricket_data.R` and call `fetch_cricket_data()`:

```r
source("fetch_cricket_data.R")

# Returns a clean tibble — no files written to disk
bbl_batting <- fetch_cricket_data("bbl", type = "batting")
wbbl_batting <- fetch_cricket_data("wbb", type = "batting")  # gender defaults to "female"
ipl_bowling <- fetch_cricket_data("ipl", type = "bowling")
t20_matches <- fetch_cricket_data("t20s", type = "match", gender = "male")
```

Run `cricsheet_codes` to see all available competition codes.

## Function: fetch_cricket_data()

```r
fetch_cricket_data(competition, type = c("bbb", "batting", "bowling", "match"), gender = c("male", "female"))
```

| type | Returns |
|------|---------|
| `"bbb"` | Ball-by-ball data (one row per delivery) |
| `"batting"` | Batting stats aggregated per batter per innings |
| `"bowling"` | Bowling stats aggregated per bowler per innings |
| `"match"` | Match metadata (teams, venue, date, umpires) |

**Batting columns:** `batter`, `runs`, `balls_faced`, `fours`, `sixes`, `not_out`, `strike_rate`

**Bowling columns:** `bowler`, `balls`, `overs`, `runs_conceded`, `wickets`, `economy`, `wides_bowled`, `no_balls_bowled`

## Data source

`cricketdata` R package, which pulls from Cricsheet (ball-by-ball data). Batting and bowling stats are derived by aggregating ball-by-ball data.

`generate_explorer_data.R` also uses a Hugging Face dataset of ESPNcricinfo scorecards for men's Tests Cricsheet doesn't have. It has no stated licence. Only the records finder uses it; `fetch_cricket_data()` never does. A new ground stops the script until `explorer_places.R` gives its country.

## Competition codes

Pass these as the `competition` argument. For M/F competitions, also set `gender`.

### International

| Code | Competition | Gender |
|------|-------------|--------|
| `tests` | Test matches | M/F |
| `odis` | One-day internationals | M/F |
| `t20s` | T20 internationals | M/F |
| `mdms` | Multi-day matches | M/F |
| `odms` | One-day matches | M/F |
| `it20s` | Non-official T20 internationals | M/F |

### Men's domestic & franchise

| Code | Competition |
|------|-------------|
| `bbl` | Big Bash League |
| `blz` | T20 Blaze |
| `bpl` | Bangladesh Premier League |
| `bwt` | Bob Willis Trophy |
| `cch` | County Championship |
| `cpl` | Caribbean Premier League |
| `ctc` | CSA T20 Challenge |
| `hnd` | The Hundred |
| `ilt` | International League T20 |
| `ipo` | Cricket Ireland Inter-Provincial Limited Over Cup |
| `ipl` | Indian Premier League |
| `ipt` | Cricket Ireland Inter-Provincial Twenty20 Trophy |
| `lpl` | Lanka Premier League |
| `mcl` | Major Clubs Limited Over Tournament |
| `mct` | Major Clubs T20 Tournament |
| `mlc` | Major League Cricket |
| `mlt` | Major League Tournament |
| `msl` | Mzansi Super League |
| `npl` | Nepal Premier League |
| `ntb` | T20 Blast |
| `odc` | One-Day Cup (Australia) |
| `pks` | Plunket Shield |
| `psl` | Pakistan Super League |
| `rlc` | Royal London One-Day Cup |
| `sat` | SA20 |
| `sft` | Super 50 |
| `sma` | Syed Mushtaq Ali Trophy |
| `ssh` | Sheffield Shield |
| `ssm` | Super Smash |

### Women's domestic & franchise

| Code | Competition |
|------|-------------|
| `cec` | Charlotte Edwards Cup |
| `frb` | FairBreak Invitational Tournament |
| `hnd` | The Hundred (use `gender = "female"`) |
| `rhf` | Rachael Heyhoe Flint Trophy |
| `wbb` | Women's Big Bash League |
| `wcl` | Women's Caribbean Premier League |
| `wod` | ECB Women's One-Day Cup |
| `wpl` | Women's Premier League |
| `wsl` | Women's Cricket Super League |
| `wtb` | Women's T20 Blast |
| `wtc` | Women's T20 Challenge |

## Packages

`tidyverse`, `cricketdata`

## Notes

- Cricsheet encodes "nothing" as `""`, not `NA`, in character columns (`player_dismissed`, `wicket_type`, `non_boundary`). Test with `has_value()`, never `!is.na()` alone: that mistake once counted every delivery as a wicket. Wides/no-balls are `NA` when absent. An all-empty column can be read as logical, so coerce before `bind_rows()`.
- Bowler wickets are a whitelist (`bowler_wicket_types`): bowled, caught, caught and bowled, lbw, stumped, hit wicket.
- Batting dismissals are taken from `player_dismissed` and `other_player_dismissed` (either end), so non-striker run outs count; retired hurt / retired not out are not out.
- Super overs (innings 3+ outside `multi_day_codes`) are excluded from batting/bowling.
- Women-only codes (`women_only_codes`) default to `gender = "female"`; Cricsheet publishes them only as `_female`.
- Byes and leg byes are not charged to the bowler in `runs_conceded`.
- In `summarise()`, a later expression sees already-summarised columns: compute per-innings maxima (highest score, best figures) before the totals.
- Verification: every innings' batting runs + extras equals the team total, and batters out equals dismissals. Re-run that reconciliation after touching the aggregation.
- `type = "match"` uses `fetch_cricsheet_matches()`, which parses the `*_info.csv` files itself: `cricketdata::fetch_cricsheet("match")` (0.3.0) fails because Cricsheet now writes an `info,match_id` row that collides with the id cricketdata derives from the file name. Info rows are ragged (3-5 fields), so read them with `read.csv(fill = TRUE)`. A tie decided by super over has no `winner` row; the winner is in `eliminator`, so `winner = coalesce(winner, eliminator)`. Rain results carry `method` (e.g. "D/L"). The dashboard generator still falls back to the previous JSON's results if the download fails.
- `bbl_dashboard.html` has no build step and no chart library: tables and SVG scatter plots are drawn by the script in the page. It matches cooperdenny.github.io (ink, paper, grey, one navy; Barlow), so keep new colours out. Data goes into the page as text (`el()`), never as HTML.
- The dashboard's leaderboards leave out players with fewer than 3 innings, so never sum them for a season total: use `totals` in the JSON, which the generator takes before that filter.
- Some matches may be missing (Cricsheet coverage gaps)
