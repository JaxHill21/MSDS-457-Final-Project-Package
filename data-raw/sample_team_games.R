## Build the synthetic team-game sample in inst/extdata
##
## The real PFF team-game grades cannot be redistributed, so the package ships
## a made-up file with the same layout for examples, tests and the vignette.
## Values are simulated: each school-season gets a latent strength that carries
## over between seasons, grades and scores are drawn from it, and passing
## grades shift up slightly from 2025 so the era comparison has a pattern to
## find. None of the numbers are real PFF grades or real results.

set.seed(457)

big_ten <- data.frame(
  school_id = c("michigan", "ohio_state", "penn_state", "iowa", "wisconsin",
                "indiana", "purdue", "northwestern", "oregon", "washington"),
  team = c("MICHIGAN", "OHIO STATE", "PENN STATE", "IOWA", "WISCONSIN",
           "INDIANA", "PURDUE", "NORTHWESTERN", "OREGON", "WASHINGTON"),
  franchise_id = c(222, 260, 266, 192, 349, 190, 273, 256, 264, 340),
  base_strength = c(1.2, 1.4, 0.9, 0.3, 0.2, 0.0, -0.8, -0.6, 1.0, 0.5)
)
opponents <- data.frame(
  school_id = "",
  team = c("EAST CAROLINA", "BOWLING GREEN", "AKRON", "NEW MEXICO STATE"),
  franchise_id = c(158, 130, 100, 245),
  base_strength = c(-1.0, -1.3, -1.6, -1.4)
)
teams <- rbind(big_ten, opponents)
seasons <- 2021:2026
weeks_in_season <- c(rep(12, 5), 8)  # 2026 is in progress: weeks 1 to 8

# Strength persists between seasons with some year-to-year change
strength <- matrix(NA_real_, nrow(teams), length(seasons))
strength[, 1] <- teams$base_strength + rnorm(nrow(teams), 0, 0.3)
for (j in seq_along(seasons)[-1]) {
  strength[, j] <- 0.7 * strength[, j - 1] + 0.3 * teams$base_strength +
    rnorm(nrow(teams), 0, 0.35)
}

grade <- function(center, slope, s, noise, shift = 0) {
  round(pmin(pmax(center + slope * s + shift + rnorm(length(s), 0, noise), 30), 95), 1)
}

rows <- list()
game_number <- 0
for (j in seq_along(seasons)) {
  season <- seasons[j]
  direct_sharing <- season >= 2025
  for (week in seq_len(weeks_in_season[j])) {
    # Each week pairs every school once. In weeks 1 to 3, four schools host
    # a non-conference opponent (listed first, so they are the home team)
    pool <- if (week <= 3) {
      picked <- sample(seq_len(nrow(big_ten)), 4)
      rest <- sample(setdiff(seq_len(nrow(big_ten)), picked))
      c(rbind(picked, nrow(big_ten) + sample(1:4)), rest)
    } else {
      sample(seq_len(nrow(big_ten)))
    }
    pairs <- matrix(pool, ncol = 2, byrow = TRUE)
    for (k in seq_len(nrow(pairs))) {
      game_number <- game_number + 1
      a <- pairs[k, 1]
      b <- pairs[k, 2]
      s <- strength[c(a, b), j]
      margin <- round(9 * (s[1] - s[2]) + 3 + rnorm(1, 0, 10))  # team a at home
      if (margin == 0) margin <- sample(c(-3, 3), 1)
      total <- max(round(rnorm(1, 52, 9)), abs(margin) + 10)
      pts_a <- round((total + margin) / 2)
      pts_b <- pts_a - margin
      for (side in 1:2) {
        me <- c(a, b)[side]
        them <- c(a, b)[3 - side]
        perf <- s[side] - 0.4 * s[3 - side]
        rows[[length(rows) + 1]] <- data.frame(
          game_id = sprintf("g%04d", game_number),
          season = season,
          week = week,
          team = teams$team[me],
          franchise_id = teams$franchise_id[me],
          school_id = teams$school_id[me],
          offense = NA_real_,
          pass = grade(64, 6, perf, 7, if (direct_sharing) 2.5 else 0),
          pass_route = grade(65, 5, perf, 5, if (direct_sharing) 2 else 0),
          pass_block = grade(65, 4, perf, 8, if (direct_sharing) 1.5 else 0),
          run = grade(68, 4, perf, 5),
          run_block = grade(64, 4, perf, 6, if (direct_sharing) -1.5 else 0),
          home_away = if (side == 1) "home" else "away",
          opponent = teams$team[them],
          points_for = if (side == 1) pts_a else pts_b,
          points_against = if (side == 1) pts_b else pts_a
        )
      }
    }
  }
}
team_games <- do.call(rbind, rows)

# Overall offense grade summarizes the components
team_games$offense <- round(
  0.35 * team_games$pass + 0.2 * team_games$pass_route +
    0.15 * team_games$pass_block + 0.15 * team_games$run +
    0.15 * team_games$run_block + rnorm(nrow(team_games), 0, 2),
  1
)

# One unplayed game (no score yet) to exercise missing-score handling
team_games[team_games$game_id == max(team_games$game_id),
           c("points_for", "points_against")] <- NA

utils::write.csv(
  team_games,
  file.path("inst", "extdata", "big_ten_team_game_grades.csv"),
  row.names = FALSE,
  na = ""
)
