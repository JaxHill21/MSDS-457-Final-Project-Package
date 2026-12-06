# Package walkthrough for the final presentation
#
# Run one section at a time in RStudio (select the lines and press
# Ctrl/Cmd + Enter). Everything uses the package's own data, so it runs
# without PFF access.

library(bigtenperf)
sample_dir <- system.file("extdata", package = "bigtenperf")

# Use case 1: How have Big Ten rosters changed? ------------------------------
dim(big_ten_roster_profiles)
members <- subset(big_ten_roster_profiles, big_ten_member)
by_season <- aggregate(cbind(roster_size, pct_in_state) ~ season,
                       data = members, FUN = mean)
round(by_season, 3)
plot(by_season$season, by_season$roster_size, type = "b", pch = 19,
     xlab = "Season", ylab = "Average roster size",
     main = "Average Big Ten roster size by season")
abline(v = 2024.5, lty = 2, col = "grey50")

# Use case 2: Which programs sustain success? --------------------------------
games <- get_pff_season(2021:2026, level = "team", data_dir = sample_dir)
table(games$season)
seasons <- define_success(games, window = 3, success_threshold = 0.6)
recent <- subset(seasons, season == 2025)
print(recent[order(-recent$rolling_win_pct),
             c("school_id", "wins", "losses", "win_pct",
               "rolling_win_pct", "sustained_success")],
      row.names = FALSE, digits = 2)

# Use case 3: Did offensive grades change in the new era? --------------------
eras <- compare_eras(seasons, seasons = 2021:2025)
eras
plot(eras)
plot(compare_eras(seasons, grades = c("pass", "pass_route", "pass_block"),
                  seasons = 2023:2025))

# Use case 4: Which grades go with winning? ----------------------------------
model_success(subset(seasons, season <= 2025))

# Input validation in action -------------------------------------------------
try(define_success(games, window = 2.5))
try(compare_eras(subset(seasons, season < 2025)))
