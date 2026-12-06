# bigtenperf: Big Ten Football Offensive Performance and Success

bigtenperf helps answer two questions about Big Ten football: which offensive
strengths go with winning, and did that change once schools began sharing
revenue directly with athletes in 2025? It imports PFF (Pro Football Focus)
grade data, turns games into team seasons with measures of success, compares
offensive grades before (2014 to 2024) and during (2025 onward) the
revenue-sharing era, and models how each grade relates to winning.

It was built for the MSDS 457 Sports Management Analytics final project at
Northwestern University. It is meant for analysts with licensed access to PFF
college grades. Without PFF access, you can still run every function on the
synthetic sample files and use the real roster dataset.

## Installation

```r
install.packages("remotes")
remotes::install_github("JaxHill21/MSDS-457-Final-Project-Package", build_vignettes = TRUE)
```

## Quick start

These examples run on the synthetic sample files that ship with the package,
so they work without PFF data. The sample grades and scores are simulated.

```r
library(bigtenperf)
sample_dir <- system.file("extdata", package = "bigtenperf")

# 1. Import team-game grades and keep each season's Big Ten members
games <- get_pff_season(2021:2026, level = "team", data_dir = sample_dir)

# 2. Summarize team seasons: record, win %, point differential, rolling success
seasons <- define_success(games, window = 3)

# 3. Compare offensive grades before and during revenue sharing
eras <- compare_eras(seasons, seasons = 2021:2025)
eras
plot(eras)

# 4. Estimate which grades go with winning
model_success(subset(seasons, season <= 2025))
```

The vignette walks through four use cases in detail:

```r
vignette("getting-started", package = "bigtenperf")
```

## Functions

| Function | What it does |
|---|---|
| `get_pff_season()` | Reads player-game or team-game grades for chosen seasons, keeps that season's Big Ten members (Oregon, UCLA, USC and Washington from 2024) and labels the revenue-sharing era. |
| `clean_pff_offense()` | Keeps offensive rows and standardizes the grade, snap and ID fields. |
| `define_success()` | Rolls team games up to team seasons with wins, losses, win %, point differential, average grades and a rolling multi-season win %. |
| `compare_eras()` | Compares each grade's average before and during the era with a Welch t-test; `plot()` draws the differences. |
| `model_success()` | Regresses win % (or another outcome) on standardized grades, with an era term, and returns estimates with confidence intervals. |

## Dataset

`big_ten_roster_profiles` summarizes the football roster posted on each Big Ten
school's athletics site, one row per school per season for 2014 to 2026 (231
rows, 11 variables). It covers roster size, average height and weight,
class-year makeup, in-state share and the share of players listing a previous
school. See `?big_ten_roster_profiles` for definitions and caveats, and
[data-raw/big_ten_roster_profiles.R](https://github.com/JaxHill21/MSDS-457-Final-Project-Package/blob/main/data-raw/big_ten_roster_profiles.R)
for how it was built.

```r
library(bigtenperf)
str(big_ten_roster_profiles)
```

## Using your own PFF data

The package does not connect to PFF. It reads CSV extracts that you export
under your own PFF license. Put them in one folder and pass that folder as
`data_dir`:

| File | Required columns |
|---|---|
| `big_ten_team_game_grades.csv` | `season`, `school_id`, `team`, `game_id`, `offense`; `points_for` and `points_against` for `define_success()`; grade columns `pass`, `pass_route`, `pass_block`, `run`, `run_block` |
| `big_ten_player_game_grades.csv` | `season`, `school_id`, `unit`, `player_id`, `offense`; `overall_snaps` to filter by snaps |

Fill in `school_id` (such as `"ohio_state"`) only for Big Ten schools and leave
it blank for opponents: a row counts as Big Ten when `school_id` is filled in.
Seasons from 2014 to 2026 are supported. A season that is not in the file
returns no rows.

```r
games <- get_pff_season(2014:2026, level = "team", data_dir = "path/to/pff")
```

If your extract includes a season still in progress, compare it with completed
seasons with care.
`compare_eras()` and `model_success()` describe associations, not causes.

## Data use and license

The MIT license covers the package code only. PFF data are subject to PFF's
terms and must not be redistributed, which is why the package ships synthetic
sample files instead (see
[data-raw/sample_team_games.R](https://github.com/JaxHill21/MSDS-457-Final-Project-Package/blob/main/data-raw/sample_team_games.R)).
The roster summaries come from the schools' public athletics websites and
contain no player-level information. The revenue-sharing era follows the NCAA
benefits-pool rule, adopted June 6, 2025, and effective July 1, 2025
([NCAA Division I Manual](https://web3.ncaa.org/lsdbi/reports/getReport/90008)).

## Development

```r
devtools::document()
devtools::test()
devtools::check()
```
