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

# 2026 is in progress, so the comparisons and models stop at 2025
completed <- subset(seasons, season <= 2025)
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
