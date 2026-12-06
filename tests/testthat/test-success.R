sample_dir <- system.file("extdata", package = "bigtenperf")
sample_games <- suppressMessages(
  get_pff_season(2021:2026, level = "team", data_dir = sample_dir)
)

# A small hand-built schedule with known results
toy_games <- data.frame(
  school_id = c(rep("alpha", 6), rep("beta", 6)),
  season = rep(c(2023, 2023, 2024, 2024, 2025, 2025), 2),
  points_for = c(30, 20, 10, 14, 28, 21, 7, 21, 35, 24, 10, 17),
  points_against = c(10, 20, 24, 21, 14, 10, 14, 10, 3, 17, 13, 24),
  pass = c(70, 66, 60, 62, 74, 72, 55, 63, 75, 71, 58, 60),
  run = c(68, 64, 61, 63, 70, 69, 60, 66, 72, 70, 59, 61)
)

# define_success ------------------------------------------------------------

test_that("define_success summarizes each school season", {
  seasons <- define_success(toy_games, window = 2)
  alpha_2023 <- seasons[seasons$school_id == "alpha" & seasons$season == 2023, ]

  expect_equal(nrow(seasons), 6)
  expect_equal(alpha_2023$games, 2)
  expect_equal(alpha_2023$wins, 1)
  expect_equal(alpha_2023$losses, 0)
  expect_equal(alpha_2023$win_pct, 0.75)  # one win and one tie
  expect_equal(alpha_2023$point_diff, 10)
  expect_equal(alpha_2023$pass, 68)
  expect_equal(seasons$revenue_sharing_era[seasons$season == 2025],
               rep("direct_sharing", 2))
})

test_that("define_success computes the rolling win percentage", {
  seasons <- define_success(toy_games, window = 2, success_threshold = 0.5)
  alpha <- seasons[seasons$school_id == "alpha", ]

  expect_true(is.na(alpha$rolling_win_pct[1]))
  expect_equal(alpha$rolling_win_pct[2], mean(c(0.75, 0)))
  expect_equal(alpha$rolling_win_pct[3], mean(c(0, 1)))
  expect_equal(alpha$sustained_success, c(NA, FALSE, TRUE))
})

test_that("define_success needs every season in the window", {
  gap <- toy_games[toy_games$season != 2024, ]
  seasons <- define_success(gap, window = 2)

  expect_true(all(is.na(seasons$rolling_win_pct)))
})

test_that("define_success drops unscored games with a message", {
  expect_message(seasons <- define_success(sample_games), "without a final score")
  expect_equal(sum(seasons$games), sum(!is.na(sample_games$points_for)))
})

test_that("define_success works with window = 1 and ignores blank school_id", {
  games <- rbind(toy_games, transform(toy_games[1, ], school_id = ""))
  seasons <- define_success(games, window = 1)

  expect_equal(seasons$rolling_win_pct, seasons$win_pct)
  expect_false("" %in% seasons$school_id)
})

test_that("define_success validates its inputs", {
  expect_error(define_success(list()), "data frame")
  expect_error(define_success(toy_games[, -3]), "points_for")
  expect_error(define_success(toy_games, window = 0), "whole number")
  expect_error(define_success(toy_games, window = 2.5), "whole number")
  expect_error(define_success(toy_games, success_threshold = 1.5), "from 0 to 1")
  expect_error(
    suppressMessages(define_success(transform(toy_games, points_for = NA))),
    "no scored games"
  )
})

# compare_eras --------------------------------------------------------------

test_that("compare_eras compares grade averages between eras", {
  seasons <- define_success(toy_games, window = 1)
  eras <- compare_eras(seasons, grades = c("pass", "run"))
  pre <- seasons$season < 2025

  expect_s3_class(eras, "era_comparison")
  expect_equal(eras$grade, c("pass", "run"))
  expect_equal(eras$mean_pre[1], mean(seasons$pass[pre]))
  expect_equal(eras$mean_during[1], mean(seasons$pass[!pre]))
  expect_equal(eras$difference, eras$mean_during - eras$mean_pre)
  expect_true(all(eras$conf_low <= eras$difference & eras$difference <= eras$conf_high))
})

test_that("compare_eras uses every grade present by default and filters seasons", {
  seasons <- suppressMessages(define_success(sample_games))
  eras <- compare_eras(seasons, seasons = 2021:2025)

  expect_equal(eras$grade, c("offense", "pass", "pass_route", "pass_block", "run", "run_block"))
  expect_equal(unique(eras$n_during), sum(seasons$season == 2025))
  expect_output(print(eras), "Welch t-test")
})

test_that("compare_eras derives the era from season when needed", {
  seasons <- define_success(toy_games, window = 1)
  seasons$revenue_sharing_era <- NULL

  expect_equal(compare_eras(seasons, grades = "pass")$n_during, 2)
})

test_that("compare_eras plot runs and returns the data invisibly", {
  seasons <- define_success(toy_games, window = 1)
  eras <- compare_eras(seasons, grades = c("pass", "run"))
  path <- tempfile(fileext = ".pdf")
  grDevices::pdf(path)
  on.exit(grDevices::dev.off())

  expect_invisible(plot(eras))
})

test_that("compare_eras validates its inputs", {
  seasons <- define_success(toy_games, window = 1)

  expect_error(compare_eras("seasons"), "data frame")
  expect_error(compare_eras(seasons, grades = "speed"), "no column")
  expect_error(compare_eras(transform(seasons, pass = "high"), grades = "pass"), "numeric")
  expect_error(compare_eras(seasons, conf_level = 95), "between 0 and 1")
  expect_error(compare_eras(seasons, seasons = 2023:2024), "at least two")
  expect_error(compare_eras(data.frame(pass = 1:4)), "`season` or `revenue_sharing_era`")
})

# model_success -------------------------------------------------------------

test_that("model_success fits win percentage on standardized grades", {
  seasons <- suppressMessages(define_success(sample_games))
  seasons <- seasons[seasons$season <= 2025, ]
  fit <- model_success(seasons)

  expect_s3_class(fit, "success_model")
  expect_s3_class(fit$model, "lm")
  expect_equal(
    fit$coefficients$term,
    c("(Intercept)", "pass", "pass_route", "run", "pass_block", "direct_sharing_era")
  )
  expect_equal(fit$n, nrow(seasons))
  expect_true(fit$r_squared > 0 && fit$r_squared < 1)
  expect_output(print(fit), "per 1 SD")
})

test_that("model_success options change the model", {
  seasons <- suppressMessages(define_success(sample_games))
  raw <- model_success(seasons, grades = "pass", outcome = "point_diff",
                       era = FALSE, standardize = FALSE)
  direct <- stats::lm(point_diff ~ pass, data = seasons)

  expect_equal(raw$coefficients$estimate, unname(stats::coef(direct)))
  expect_equal(raw$outcome, "point_diff")
})

test_that("model_success validates its inputs", {
  seasons <- define_success(toy_games, window = 1)

  expect_error(model_success(1:5), "data frame")
  expect_error(model_success(seasons, outcome = "titles"), "name one column")
  expect_error(model_success(seasons, outcome = "school_id"), "must be numeric")
  expect_error(model_success(seasons, grades = "speed"), "no column")
  expect_error(model_success(seasons, era = "yes"), "TRUE or FALSE")
  expect_error(model_success(seasons, conf_level = 0), "between 0 and 1")
  expect_error(model_success(transform(seasons, pass = 70), grades = "pass", era = FALSE),
               "does not vary")
  expect_error(model_success(seasons[seasons$season < 2025, ], grades = "pass"), "both eras")
  expect_error(model_success(seasons[1:3, ], grades = c("pass", "run"), era = FALSE),
               "Need more than")
})
