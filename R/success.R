grade_columns <- c("offense", "pass", "pass_route", "pass_block", "run", "run_block")

#' Summarize team seasons and measure success
#'
#' Rolls team-game rows up to one row per school and season. Each row has the
#' season record, win percentage, average point differential and the average
#' of each offensive grade, plus a multi-season measure of sustained success:
#' the school's average win percentage over the last `window` seasons.
#'
#' Games without a final score (for example, games not yet played) are left
#' out of the record and the grade averages, with a message saying how many
#' were dropped. A tie counts as half a win.
#'
#' @param team_games Team-game data, such as the output of
#'   [get_pff_season()] with `level = "team"`. Must contain `school_id`,
#'   `season`, `points_for` and `points_against`. Any of the grade columns
#'   `offense`, `pass`, `pass_route`, `pass_block`, `run` and `run_block`
#'   that are present are averaged.
#' @param window Number of seasons, including the current one, used for the
#'   rolling win percentage. A school needs a game in every season of the
#'   window, or the rolling value is `NA`.
#' @param success_threshold Rolling win percentage, from 0 to 1, at or above
#'   which a season is flagged as sustained success.
#'
#' @returns A data frame with one row per `school_id` and `season`, sorted by
#'   school and season, with columns `games`, `wins`, `losses`, `win_pct`,
#'   `point_diff` (average margin per game), the average of each grade column
#'   found, `revenue_sharing_era`, `rolling_win_pct` and `sustained_success`.
#' @seealso [compare_eras()] and [model_success()], which take this output.
#' @family analysis functions
#' @examples
#' sample_dir <- system.file("extdata", package = "bigtenperf")
#' games <- get_pff_season(2021:2026, level = "team", data_dir = sample_dir)
#' seasons <- define_success(games, window = 3)
#' head(seasons[, c("school_id", "season", "win_pct", "rolling_win_pct",
#'                  "sustained_success")])
#' @export
define_success <- function(team_games, window = 3, success_threshold = 0.6) {
  if (!is.data.frame(team_games)) {
    stop("`team_games` must be a data frame.", call. = FALSE)
  }
  required <- c("school_id", "season", "points_for", "points_against")
  missing <- setdiff(required, names(team_games))
  if (length(missing) > 0) {
    stop(
      sprintf("`team_games` is missing required column(s): %s.", paste(missing, collapse = ", ")),
      call. = FALSE
    )
  }
  if (!is.numeric(window) || length(window) != 1L || is.na(window) ||
      window < 1 || window != round(window)) {
    stop("`window` must be one whole number of seasons, 1 or more.", call. = FALSE)
  }
  if (!is.numeric(success_threshold) || length(success_threshold) != 1L ||
      is.na(success_threshold) || success_threshold < 0 || success_threshold > 1) {
    stop("`success_threshold` must be one number from 0 to 1.", call. = FALSE)
  }

  data <- team_games
  data$season <- suppressWarnings(as.integer(as.character(data$season)))
  data$points_for <- suppressWarnings(as.numeric(as.character(data$points_for)))
  data$points_against <- suppressWarnings(as.numeric(as.character(data$points_against)))
  data <- data[!is.na(data$school_id) & nzchar(as.character(data$school_id)) &
                 !is.na(data$season), , drop = FALSE]

  unscored <- is.na(data$points_for) | is.na(data$points_against)
  if (any(unscored)) {
    message(sprintf("Dropped %d game row(s) without a final score.", sum(unscored)))
    data <- data[!unscored, , drop = FALSE]
  }
  if (nrow(data) == 0L) {
    stop("`team_games` has no scored games for Big Ten schools.", call. = FALSE)
  }

  grades <- intersect(grade_columns, names(data))
  for (column in grades) {
    data[[column]] <- suppressWarnings(as.numeric(as.character(data[[column]])))
  }
  data$win_value <- ifelse(
    data$points_for > data$points_against, 1,
    ifelse(data$points_for == data$points_against, 0.5, 0)
  )
  data$margin <- data$points_for - data$points_against

  groups <- split(data, list(data$school_id, data$season), drop = TRUE)
  seasons <- do.call(rbind, lapply(groups, function(g) {
    row <- data.frame(
      school_id = as.character(g$school_id[1]),
      season = g$season[1],
      games = nrow(g),
      wins = sum(g$win_value == 1),
      losses = sum(g$win_value == 0),
      win_pct = mean(g$win_value),
      point_diff = mean(g$margin),
      stringsAsFactors = FALSE
    )
    for (column in grades) {
      row[[column]] <- if (all(is.na(g[[column]]))) NA_real_ else mean(g[[column]], na.rm = TRUE)
    }
    row
  }))
  seasons <- seasons[order(seasons$school_id, seasons$season), , drop = FALSE]
  seasons$revenue_sharing_era <- ifelse(
    seasons$season >= 2025L, "direct_sharing", "pre_direct_sharing"
  )

  # Mean win percentage over the window, only when every season in it is present
  seasons$rolling_win_pct <- NA_real_
  for (i in seq_len(nrow(seasons))) {
    wanted <- seq(seasons$season[i] - window + 1L, seasons$season[i])
    in_window <- seasons$school_id == seasons$school_id[i] & seasons$season %in% wanted
    if (sum(in_window) == window) {
      seasons$rolling_win_pct[i] <- mean(seasons$win_pct[in_window])
    }
  }
  seasons$sustained_success <- seasons$rolling_win_pct >= success_threshold

  rownames(seasons) <- NULL
  seasons
}

#' Compare offensive grades before and during the revenue-sharing era
#'
#' For each grade, compares the average team-season value before direct
#' revenue sharing (2014 to 2024) with the average during it (2025 onward),
#' using a two-sample Welch t-test. The result describes a difference between
#' eras; it does not show that revenue sharing caused it.
#'
#' @param team_seasons Team-season data, such as the output of
#'   [define_success()]. Must contain `season` or `revenue_sharing_era`, and
#'   the grade columns being compared.
#' @param grades Grade columns to compare. Defaults to every standard grade
#'   column present.
#' @param seasons Optional seasons to keep before comparing, for example
#'   `2014:2025` to leave out a season still in progress.
#' @param conf_level Confidence level for the interval of each difference.
#'
#' @returns A data frame of class `era_comparison` with one row per grade and
#'   columns `grade`, `n_pre`, `n_during`, `mean_pre`, `mean_during`,
#'   `difference` (during minus pre), `conf_low`, `conf_high` and `p_value`.
#'   Use `plot()` on it to draw each difference with its interval.
#' @seealso [define_success()], [model_success()]
#' @family analysis functions
#' @examples
#' sample_dir <- system.file("extdata", package = "bigtenperf")
#' games <- get_pff_season(2021:2026, level = "team", data_dir = sample_dir)
#' seasons <- define_success(games)
#' eras <- compare_eras(seasons, seasons = 2021:2025)
#' eras
#' plot(eras)
#' @export
compare_eras <- function(team_seasons, grades = NULL, seasons = NULL, conf_level = 0.95) {
  if (!is.data.frame(team_seasons)) {
    stop("`team_seasons` must be a data frame.", call. = FALSE)
  }
  if (!is.numeric(conf_level) || length(conf_level) != 1L || is.na(conf_level) ||
      conf_level <= 0 || conf_level >= 1) {
    stop("`conf_level` must be one number between 0 and 1.", call. = FALSE)
  }
  data <- team_seasons
  if (!is.null(seasons)) {
    if (!"season" %in% names(data)) {
      stop("`seasons` was given but `team_seasons` has no `season` column.", call. = FALSE)
    }
    data <- data[data$season %in% seasons, , drop = FALSE]
  }
  if (!"revenue_sharing_era" %in% names(data)) {
    if (!"season" %in% names(data)) {
      stop("`team_seasons` needs a `season` or `revenue_sharing_era` column.", call. = FALSE)
    }
    data$revenue_sharing_era <- ifelse(data$season >= 2025, "direct_sharing", "pre_direct_sharing")
  }
  grades <- check_grades(data, grades, "team_seasons")

  pre <- data$revenue_sharing_era == "pre_direct_sharing"
  during <- data$revenue_sharing_era == "direct_sharing"
  if (sum(pre) < 2 || sum(during) < 2) {
    stop("Each era needs at least two team seasons to compare.", call. = FALSE)
  }

  rows <- lapply(grades, function(column) {
    x_pre <- data[[column]][pre]
    x_during <- data[[column]][during]
    x_pre <- x_pre[!is.na(x_pre)]
    x_during <- x_during[!is.na(x_during)]
    result <- data.frame(
      grade = column,
      n_pre = length(x_pre),
      n_during = length(x_during),
      mean_pre = if (length(x_pre)) mean(x_pre) else NA_real_,
      mean_during = if (length(x_during)) mean(x_during) else NA_real_,
      difference = NA_real_, conf_low = NA_real_, conf_high = NA_real_, p_value = NA_real_,
      stringsAsFactors = FALSE
    )
    result$difference <- result$mean_during - result$mean_pre
    if (length(x_pre) >= 2 && length(x_during) >= 2) {
      test <- stats::t.test(x_during, x_pre, conf.level = conf_level)
      result$conf_low <- test$conf.int[1]
      result$conf_high <- test$conf.int[2]
      result$p_value <- test$p.value
    }
    result
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  attr(out, "conf_level") <- conf_level
  class(out) <- c("era_comparison", "data.frame")
  out
}

#' @rdname compare_eras
#' @param x An `era_comparison` object returned by `compare_eras()`.
#' @param ... Further arguments passed to [graphics::plot()].
#' @export
plot.era_comparison <- function(x, ...) {
  x <- x[order(x$difference), , drop = FALSE]
  y <- seq_len(nrow(x))
  limits <- range(c(0, x$conf_low, x$conf_high, x$difference), na.rm = TRUE)
  old <- graphics::par(mar = c(4.5, 8, 3, 1))
  on.exit(graphics::par(old))
  graphics::plot(
    x$difference, y, xlim = limits, yaxt = "n", pch = 19,
    xlab = "Difference in average grade (during minus before)", ylab = "",
    main = "Offensive grades: revenue-sharing era vs. before", ...
  )
  graphics::abline(v = 0, lty = 2, col = "grey50")
  graphics::segments(x$conf_low, y, x$conf_high, y)
  graphics::axis(2, at = y, labels = x$grade, las = 1)
  invisible(x)
}

#' @rdname compare_eras
#' @export
print.era_comparison <- function(x, ...) {
  level <- 100 * attr(x, "conf_level")
  cat(sprintf("Offensive grades by era (Welch t-test, %g%% intervals)\n", level))
  cat(sprintf("Team seasons: %s before, %s during\n",
              paste(unique(x$n_pre), collapse = "/"),
              paste(unique(x$n_during), collapse = "/")))
  # A compact view; the object itself keeps every column
  table <- data.frame(
    grade = x$grade,
    before = round(x$mean_pre, 1),
    during = round(x$mean_during, 1),
    difference = round(x$difference, 1),
    interval = sprintf("[%.1f, %.1f]", x$conf_low, x$conf_high),
    p_value = format_p(x$p_value)
  )
  names(table)[5] <- sprintf("%g%% CI", level)
  print(table, row.names = FALSE)
  invisible(x)
}

#' Model team success from offensive grades
#'
#' Fits a linear regression of a success measure, by default season win
#' percentage, on offensive grades, with an optional term for the
#' revenue-sharing era. Grades are standardized by default, so each estimate
#' is the change in the outcome for a one standard deviation higher grade,
#' which makes the grades comparable. Estimates describe associations, not
#' causal effects: PFF grades also reflect how games went.
#'
#' @param team_seasons Team-season data, such as the output of
#'   [define_success()].
#' @param grades Grade columns to use as predictors. Defaults to the four
#'   component grades `pass`, `pass_route`, `run` and `pass_block` when
#'   present. The overall `offense` grade is left out by default because it
#'   combines the others.
#' @param outcome Name of the numeric outcome column, such as `"win_pct"` or
#'   `"point_diff"`.
#' @param era If `TRUE`, add an indicator for the direct revenue-sharing era
#'   (2025 onward). Requires team seasons from both eras.
#' @param standardize If `TRUE`, center and scale each grade before fitting.
#' @param conf_level Confidence level for the coefficient intervals.
#'
#' @returns An object of class `success_model`: a list with `coefficients` (a
#'   data frame with `term`, `estimate`, `std_error`, `conf_low`, `conf_high`
#'   and `p_value`), `r_squared`, `n`, `outcome`, and the fitted `lm` object as
#'   `model`.
#' @seealso [define_success()], [compare_eras()]
#' @family analysis functions
#' @examples
#' sample_dir <- system.file("extdata", package = "bigtenperf")
#' games <- get_pff_season(2021:2026, level = "team", data_dir = sample_dir)
#' seasons <- define_success(games)
#' fit <- model_success(seasons[seasons$season <= 2025, ])
#' fit
#' fit$coefficients
#' @export
model_success <- function(team_seasons, grades = NULL, outcome = "win_pct", era = TRUE,
                          standardize = TRUE, conf_level = 0.95) {
  if (!is.data.frame(team_seasons)) {
    stop("`team_seasons` must be a data frame.", call. = FALSE)
  }
  if (!is.character(outcome) || length(outcome) != 1L || !outcome %in% names(team_seasons)) {
    stop("`outcome` must name one column of `team_seasons`.", call. = FALSE)
  }
  if (!is.numeric(team_seasons[[outcome]])) {
    stop(sprintf("Outcome column `%s` must be numeric.", outcome), call. = FALSE)
  }
  for (flag in c("era", "standardize")) {
    value <- get(flag)
    if (!is.logical(value) || length(value) != 1L || is.na(value)) {
      stop(sprintf("`%s` must be TRUE or FALSE.", flag), call. = FALSE)
    }
  }
  if (!is.numeric(conf_level) || length(conf_level) != 1L || is.na(conf_level) ||
      conf_level <= 0 || conf_level >= 1) {
    stop("`conf_level` must be one number between 0 and 1.", call. = FALSE)
  }
  if (is.null(grades)) {
    grades <- intersect(c("pass", "pass_route", "run", "pass_block"), names(team_seasons))
  }
  grades <- check_grades(team_seasons, grades, "team_seasons")

  data <- team_seasons[, c(outcome, grades, intersect(c("season", "revenue_sharing_era"), names(team_seasons))), drop = FALSE]
  data <- data[stats::complete.cases(data[, c(outcome, grades)]), , drop = FALSE]
  if (standardize) {
    for (column in grades) {
      spread <- stats::sd(data[[column]])
      if (is.na(spread) || spread == 0) {
        stop(sprintf("Grade `%s` does not vary, so it cannot be standardized.", column), call. = FALSE)
      }
      data[[column]] <- (data[[column]] - mean(data[[column]])) / spread
    }
  }
  terms <- grades
  if (era) {
    if (!"revenue_sharing_era" %in% names(data)) {
      if (!"season" %in% names(data)) {
        stop("`era = TRUE` needs a `season` or `revenue_sharing_era` column.", call. = FALSE)
      }
      data$revenue_sharing_era <- ifelse(data$season >= 2025, "direct_sharing", "pre_direct_sharing")
    }
    data$direct_sharing_era <- as.numeric(data$revenue_sharing_era == "direct_sharing")
    if (length(unique(data$direct_sharing_era)) < 2) {
      stop("`era = TRUE` needs team seasons from both eras; set `era = FALSE` otherwise.", call. = FALSE)
    }
    terms <- c(terms, "direct_sharing_era")
  }
  if (nrow(data) <= length(terms) + 1) {
    stop(
      sprintf("Need more than %d complete team seasons to fit %d predictor(s).",
              length(terms) + 1, length(terms)),
      call. = FALSE
    )
  }

  formula <- stats::reformulate(terms, response = outcome)
  fit <- stats::lm(formula, data = data)
  summary_table <- summary(fit)$coefficients
  intervals <- stats::confint(fit, level = conf_level)
  coefficients <- data.frame(
    term = rownames(summary_table),
    estimate = summary_table[, "Estimate"],
    std_error = summary_table[, "Std. Error"],
    conf_low = intervals[, 1],
    conf_high = intervals[, 2],
    p_value = summary_table[, "Pr(>|t|)"],
    stringsAsFactors = FALSE
  )
  rownames(coefficients) <- NULL

  structure(
    list(
      coefficients = coefficients,
      r_squared = summary(fit)$r.squared,
      n = nrow(data),
      outcome = outcome,
      standardized = standardize,
      model = fit
    ),
    class = "success_model"
  )
}

#' @rdname model_success
#' @param x A `success_model` object returned by `model_success()`.
#' @param ... Not used.
#' @export
print.success_model <- function(x, ...) {
  cat(sprintf("Linear model of %s on %d team seasons (R-squared %.2f)\n",
              x$outcome, x$n, x$r_squared))
  if (x$standardized) cat("Grades are standardized: estimates are per 1 SD higher grade.\n")
  table <- x$coefficients
  numbers <- c("estimate", "std_error", "conf_low", "conf_high")
  table[numbers] <- lapply(table[numbers], round, 3)
  table$p_value <- format_p(table$p_value)
  print(table, row.names = FALSE)
  invisible(x)
}

# Three-decimal p-values, with very small values shown as "<0.001"
format_p <- function(p) {
  ifelse(is.na(p), NA_character_, ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
}

# Check that requested grade columns exist and are numeric
check_grades <- function(data, grades, arg_name) {
  if (is.null(grades)) {
    grades <- intersect(grade_columns, names(data))
  }
  if (!is.character(grades) || length(grades) == 0L) {
    stop("`grades` must name one or more grade columns.", call. = FALSE)
  }
  missing <- setdiff(grades, names(data))
  if (length(missing) > 0) {
    stop(
      sprintf("`%s` has no column(s) named: %s.", arg_name, paste(missing, collapse = ", ")),
      call. = FALSE
    )
  }
  not_numeric <- grades[!vapply(data[grades], is.numeric, logical(1))]
  if (length(not_numeric) > 0) {
    stop(sprintf("Grade column(s) must be numeric: %s.", paste(not_numeric, collapse = ", ")), call. = FALSE)
  }
  grades
}
