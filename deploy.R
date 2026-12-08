# Publishes the app to shinyapps.io.
#
# One-time setup on this laptop: log in at shinyapps.io, open Account > Tokens,
# click "Show" and paste the command it gives you into R. It looks like:
#   rsconnect::setAccountInfo(name = "<account>", token = "<token>", secret = "<secret>")
#
# Then, after each game: source("deploy.R")

rsconnect::deployApp(
  appDir = ".",
  appName = "mustangs-report-hub",
  appFiles = c("app.R", "R", "data", "reports", "www"),
  forceUpdate = TRUE
)
