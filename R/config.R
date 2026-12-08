# Settings for the Mustangs Report Hub. Every path is relative to the app folder
# so the app runs the same on a laptop and on shinyapps.io.

APP_TITLE <- "Mustangs Report Hub"

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# How our team appears in TrackMan's PitcherTeam / BatterTeam columns.
# It is a vector because home and road files sometimes use different codes.
# This is only the fallback: once data/teams.csv has our row (is_us = TRUE) with
# trackman_codes, our_team_codes() in R/setup.R uses that instead. Always call
# our_team_codes() in app code, not TEAM_CODES.
# CHECK A REAL TRACKMAN FILE and update this before the season.
TEAM_CODES <- c("MAR_MUS")

# Players see the whole team's box scores and Stats page when TRUE (like the
# league website). FALSE limits a player to his own row and game log.
# TrackMan analytics (Pitching and Hitting) are always player-only.
PLAYERS_SEE_TEAM_STATS <- TRUE

# Folders and files
TRACKMAN_DIR  <- "data/trackman"
SCHEDULE_FILE <- "data/schedule.csv"
USERS_FILE    <- "data/users.csv"
GAMES_DIR     <- "reports/games"
REPORTS_DIR   <- "reports/files"
REPORTS_IDX   <- "reports/index.csv"
TEAMS_FILE    <- "data/teams.csv"
ROSTERS_FILE  <- "data/rosters.csv"
LEAGUE_FILE   <- "data/league_schedule.csv"
BOX_DIR       <- "data/box"
DEMO_MANIFEST <- "data/demo_manifest.csv"   # what make_demo_data.R created

# The owner login (the app creator, permanent admin). Only the sodium hash is
# stored here, never the password.
OWNER <- list(
  username = "willrod31",
  name     = "Will Rodriguez",
  hash     = '$7$C6..../....Pgqe4Ugaf4Dmtk3kkgjBpj0iT5L70mk5TuEa9W6EQX3$DB2CMmxztg9IjoJWvmjaAgxj4/tEPWFcFnIRe3QPfV/'
)

# Scouting library categories
REPORT_CATEGORIES <- c("Advance scouting", "Opponent hitters", "Opponent pitchers",
                       "Postgame (written)", "Player development", "Other")

# Game report types, in the order they appear on a game page
REPORT_TYPES <- c("Box score", "Pitcher report", "Hitter report", "Umpire report", "Other")

# Strike zone in feet, catcher view
ZONE <- list(x = c(-0.83, 0.83), z = c(1.5, 3.5))

# Team colors, taken from the logo. Use BRAND$... instead of typing hex codes.
BRAND <- list(
  navy   = "#1F255E",   # mane
  black  = "#231F20",   # outlines
  silver = "#ABACB0",   # horseshoe
  steel  = "#5E6061",   # horseshoe shadow
  light  = "#F2F2F4",   # light silver page background
  white  = "#FFFFFF",
  border = "#D9DADD",   # card and input borders
  rule   = "#E5E5E5",   # thin divider lines
  danger = "#C62828"    # error text
)

# "31,37,94" for CSS rgba(). lighten > 0 mixes in that share of white, < 0 that share of black.
rgb_triplet <- function(hex, lighten = 0) {
  v <- grDevices::col2rgb(hex)[, 1]
  v <- if (lighten >= 0) v + (255 - v) * lighten else v * (1 + lighten)
  paste(round(v), collapse = ",")
}

# Chart category colors (like the pitch-type colors below, these are data colors, not team colors)
RESULT_COLORS <- c(Out = "#8E8E8E", Single = "#5DADE2", Double = "#1F8A70", Triple = "#F4A259",
                   HomeRun = "#D7263D", Other = "#C9B79C")
OUTCOME_COLORS <- c("Whiff" = "#D7263D", "In play" = BRAND$navy, "Foul" = "#F4A259",
                    "Called strike" = "#8E8E8E", "Ball" = "#5DADE2")

# Standard pitch-type colors (kept as the colors people are used to reading)
PITCH_COLORS <- c(
  Fastball = "#D22D49", FourSeamFastBall = "#D22D49",
  Sinker = "#FE9D00", TwoSeamFastBall = "#FE9D00",
  Cutter = "#933F2C",
  Slider = "#EEE716",
  Sweeper = "#DDB33A",
  Curveball = "#00D1ED",
  ChangeUp = "#1DBE3A", Changeup = "#1DBE3A",
  Splitter = "#3BACAC",
  Knuckleball = "#867A08",
  Other = "#9C8975", Undefined = "#9C8975"
)

FASTBALLS <- c("Fastball", "FourSeamFastBall", "Sinker", "TwoSeamFastBall", "OneSeamFastBall")

options(shiny.maxRequestSize = 50 * 1024^2)
