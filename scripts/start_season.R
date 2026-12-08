# Removes the demo data so the real season can start. Run from the app folder:
#   source("scripts/start_season.R")
#
# Same as Add & manage > Season setup > Clear demo data. It removes only what
# scripts/make_demo_data.R made (listed in data/demo_manifest.csv): demo logins,
# demo games and their folders, demo TrackMan files, demo box scores, demo
# library items and the demo teams, rosters and league schedule. The owner
# login is never removed. Anything you added yourself stays.

for (f in list.files("R", full.names = TRUE, pattern = "\\.R$")) source(f)

if (!interactive()) stop("Run this inside R with source(\"scripts/start_season.R\") so it can ask first.")
if (!file.exists(DEMO_MANIFEST)) {
  message("No demo data found (data/demo_manifest.csv is missing). Nothing to clear.")
} else {
  answer <- readline("This removes all demo data. Type CLEAR to continue: ")
  if (!identical(trimws(answer), "CLEAR")) {
    message("Stopped. Nothing was removed.")
  } else {
    res <- clear_demo_data()
    print(res)
    message("Demo data cleared. Next: Add & manage > Season setup, and work down the checklist.")
  }
}
