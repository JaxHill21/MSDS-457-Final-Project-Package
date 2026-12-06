# Final project results on the licensed PFF data
#
# Reproduces the numbers and figure reported in the Technical Documentation.
# Reads data/raw/pff/big_ten_team_game_grades.csv, which is kept out of the
# repository under PFF's terms. Run from the package root.

devtools::load_all(".", quiet = TRUE)

out_dir <- file.path("analysis", "figures")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

games <- get_pff_season(2014:2026, level = "team")
seasons <- define_success(games, window = 3, success_threshold = 0.6)

# The 2026 regular season is complete (through week 13), so the comparisons
# and models use every season. Its conference championship game has no score
# in the data and is dropped, and 2026 bowl games have not been played.
completed <- seasons
eras <- compare_eras(completed)
win_model <- model_success(completed)
margin_model <- model_success(completed, outcome = "point_diff")

print(eras)
print(win_model)
print(margin_model)

png(file.path(out_dir, "final_era_comparison.png"), width = 7, height = 3.3,
    units = "in", res = 300)
plot(eras)
dev.off()
