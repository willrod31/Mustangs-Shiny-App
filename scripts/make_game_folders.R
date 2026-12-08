# Creates reports/games/<game_id>/coaches/ for every game in data/schedule.csv.
# Never deletes anything. Run from the app folder: Rscript scripts/make_game_folders.R

for (f in list.files("R", full.names = TRUE, pattern = "\\.R$")) source(f)

s <- load_schedule()
if (nrow(s) == 0) stop("No games found in ", SCHEDULE_FILE)
make_game_folders(s)
print(data.frame(date = format(s$date), game = s$matchup, folder = file.path(GAMES_DIR, s$game_id)),
      row.names = FALSE)
