#' bigtenperf: Big Ten football offensive performance and success
#'
#' Tools for asking which offensive strengths go with winning in Big Ten
#' football, and whether that changed once schools began sharing revenue
#' directly with athletes in 2025.
#'
#' @section Workflow:
#' 1. [get_pff_season()] imports PFF (Pro Football Focus) player-game or
#'    team-game grades, keeps each season's Big Ten members and labels the
#'    revenue-sharing era.
#' 2. [clean_pff_offense()] keeps offensive rows and standardizes the grade
#'    and snap fields.
#' 3. [define_success()] rolls team games up to team seasons with win
#'    percentage, point differential and a rolling measure of sustained
#'    success.
#' 4. [compare_eras()] compares each grade before and during the
#'    revenue-sharing era, and `plot()` draws the differences.
#' 5. [model_success()] estimates how each grade relates to winning.
#'
#' The included dataset [big_ten_roster_profiles] summarizes every Big Ten
#' roster from 2014 to 2026.
#'
#' @section Data:
#' PFF grades are licensed and are not included. The functions read CSV
#' extracts you export under your own PFF license; see [get_pff_season()] for
#' the files and columns they need. The package ships synthetic files with the
#' same layout in `system.file("extdata", package = "bigtenperf")`. Their
#' values are simulated (see `data-raw/sample_team_games.R` in the GitHub
#' repository) and are not real grades or results. The MIT license covers the
#' package code only, not PFF data.
#'
#' `vignette("getting-started", package = "bigtenperf")` walks through the
#' full workflow.
#' @keywords internal
"_PACKAGE"
