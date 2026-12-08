# Fake games, schedule, teams, rosters, box scores, reports and demo logins for
# testing. All names are fictional.
# Run from the app folder: Rscript scripts/make_demo_data.R
# Safe to run again: it overwrites its own demo files and leaves real files alone.
# Everything it creates is listed in data/demo_manifest.csv, which is what
# Add & manage > Season setup > Clear demo data (or scripts/start_season.R) removes.

for (f in list.files("R", full.names = TRUE, pattern = "\\.R$")) source(f)
set.seed(2027)

OUR <- "MAR_MUS"   # the demo TrackMan code for our team (also written to teams.csv below)

# ---- Players ----
# Arsenal columns: type, usage, velo, spin, ivb, hb (hb from a right-hander's view)
arsenal <- function(...) {
  a <- do.call(rbind, lapply(list(...), function(x) {
    data.frame(type = x[[1]], use = x[[2]], velo = x[[3]], spin = x[[4]], ivb = x[[5]], hb = x[[6]])
  }))
  a$use <- as.numeric(a$use); a$velo <- as.numeric(a$velo); a$spin <- as.numeric(a$spin)
  a$ivb <- as.numeric(a$ivb); a$hb <- as.numeric(a$hb)
  a
}

pitchers <- list(
  "Eli Carver"  = list(hand = "Right", team = OUR, rel_h = 5.9, rel_s = 1.8, ext = 6.3,
                       ars = arsenal(list("Fastball", .55, 91, 2300, 17, 9),
                                     list("Slider", .30, 82, 2500, 2, -6),
                                     list("ChangeUp", .15, 83, 1700, 8, 14))),
  "Owen Pratt"  = list(hand = "Right", team = OUR, rel_h = 5.6, rel_s = 2.2, ext = 6.0,
                       ars = arsenal(list("Sinker", .50, 89, 2150, 8, 15),
                                     list("Curveball", .25, 76, 2600, -12, -8),
                                     list("Cutter", .25, 86, 2400, 9, -2))),
  "Luke Danner" = list(hand = "Left", team = OUR, rel_h = 6.1, rel_s = 2.0, ext = 6.4,
                       ars = arsenal(list("Fastball", .55, 88, 2250, 16, 10),
                                     list("Curveball", .25, 74, 2550, -10, -7),
                                     list("ChangeUp", .20, 80, 1650, 7, 13))),
  "Kirk Lansing" = list(hand = "Right", team = "OPP_ONE", rel_h = 5.8, rel_s = 1.9, ext = 6.1,
                        ars = arsenal(list("Fastball", .60, 90, 2250, 16, 8),
                                      list("Slider", .40, 81, 2450, 1, -5))),
  "Rob Tate"     = list(hand = "Left", team = "OPP_ONE", rel_h = 5.7, rel_s = 2.1, ext = 6.0,
                        ars = arsenal(list("Sinker", .60, 87, 2100, 7, 14),
                                      list("ChangeUp", .40, 79, 1600, 6, 13))),
  "Hal Ewing"    = list(hand = "Left", team = "OPP_TWO", rel_h = 6.0, rel_s = 1.7, ext = 6.2,
                        ars = arsenal(list("Fastball", .60, 89, 2200, 15, 9),
                                      list("Curveball", .40, 75, 2500, -11, -6))),
  "Vic Moreno"   = list(hand = "Right", team = "OPP_TWO", rel_h = 5.5, rel_s = 2.3, ext = 5.9,
                        ars = arsenal(list("Sinker", .55, 90, 2150, 9, 15),
                                      list("Slider", .45, 83, 2550, 3, -7)))
)

our_lineup <- data.frame(
  name = c("Jace Hollis", "Drew Mabry", "Cole Ashby", "Nate Brennan", "Tyler Voss",
           "Sam Okafor", "Ben Rourke", "Max Pell", "Gavin Shaw"),
  side = c("Left", "Right", "Right", "Left", "Right", "Right", "Left", "Right", "Right"))

opp_lineup <- function(team) {
  data.frame(name = paste(sub("OPP_", "", team), c("Abbot", "Birch", "Cline", "Dorsey", "Ennis",
                                                    "Fulton", "Grady", "Hume", "Irwin")),
             side = c("Right", "Left", "Right", "Right", "Left", "Right", "Right", "Left", "Right"))
}

# ---- Pitch simulation ----
sim_pitch <- function(p, pinfo) {
  a <- pinfo$ars
  k <- sample(nrow(a), 1, prob = a$use)
  sgn <- if (pinfo$hand == "Left") -1 else 1
  list(type = a$type[k],
       velo = rnorm(1, a$velo[k], 1.1), spin = rnorm(1, a$spin[k], 60),
       ivb = rnorm(1, a$ivb[k], 1.6), hb = sgn * rnorm(1, a$hb[k], 1.6),
       rel_h = rnorm(1, pinfo$rel_h, 0.08), rel_s = sgn * rnorm(1, pinfo$rel_s, 0.08),
       ext = rnorm(1, pinfo$ext, 0.1),
       side = rnorm(1, 0, 0.75), height = rnorm(1, 2.45, 0.7))
}

batted_ball <- function() {
  ev <- min(max(rnorm(1, 86, 10), 45), 112)
  la <- min(max(rnorm(1, 12, 24), -60), 80)
  hard <- ev >= 95 && la >= 8 && la <= 35
  if (hard && la >= 22 && ev >= 100 && runif(1) < 0.5) {
    res <- "HomeRun"
  } else if (runif(1) < (if (hard) 0.6 else 0.24)) {
    res <- sample(c("Single", "Double", "Triple"), 1, prob = c(.72, .24, .04))
  } else {
    res <- "Out"
  }
  dist <- if (la <= 5) runif(1, 20, 120) else
    max(40, (ev * 1.4667)^2 * sin(2 * la * pi / 180) / 32.2 * 0.55)
  hit_type <- if (la < 10) "GroundBall" else if (la <= 25) "LineDrive" else if (la <= 50) "FlyBall" else "Popup"
  runs <- if (res == "HomeRun") sample(1:2, 1) else if (res %in% c("Single", "Double") && runif(1) < 0.25) 1 else 0
  list(ev = ev, la = la, res = res, dist = dist, bearing = runif(1, -45, 45),
       hit_type = hit_type, outs = as.integer(res == "Out"), runs = runs)
}

sim_game <- function(date, home, away, our_staff, opp_staff, opp) {
  rows <- list()
  pitch_no <- 0
  lineups <- list(our = our_lineup, opp = opp_lineup(opp))
  next_bat <- c(our = 1, opp = 1)
  for (inning in 1:9) {
    for (half in c("Top", "Bottom")) {
      batting_home <- half == "Bottom"
      we_bat <- (batting_home && home == OUR) || (!batting_home && away == OUR)
      side <- if (we_bat) "opp" else "our"   # who is pitching
      staff <- if (side == "our") our_staff else opp_staff
      pitcher <- staff$name[inning >= staff$from & inning <= staff$to][1]
      pinfo <- pitchers[[pitcher]]
      bat_key <- if (we_bat) "our" else "opp"
      outs <- 0
      pa_inn <- 0
      while (outs < 3) {
        lu <- lineups[[bat_key]]
        b <- lu[next_bat[[bat_key]], ]
        next_bat[[bat_key]] <- next_bat[[bat_key]] %% 9 + 1
        pa_inn <- pa_inn + 1
        balls <- 0; strikes <- 0; pitch_of_pa <- 0
        repeat {
          pitch_no <- pitch_no + 1
          pitch_of_pa <- pitch_of_pa + 1
          p <- sim_pitch(pitcher, pinfo)
          in_zone <- abs(p$side) <= 0.83 && p$height >= 1.5 && p$height <= 3.5
          swing <- runif(1) < (if (in_zone) 0.66 else 0.27)
          korbb <- "Undefined"; bb <- NULL; call <- NULL; end <- FALSE
          if (!swing) {
            if (!in_zone && runif(1) < 0.01) {
              call <- "HitByPitch"; end <- TRUE
            } else if (in_zone) {
              call <- "StrikeCalled"
            } else {
              call <- "BallCalled"
            }
          } else if (runif(1) < (if (in_zone) 0.17 else 0.38)) {
            call <- "StrikeSwinging"
          } else if (runif(1) < 0.45) {
            call <- sample(c("FoulBall", "FoulBallNotFieldable"), 1)
          } else {
            call <- "InPlay"; bb <- batted_ball(); end <- TRUE
          }
          row <- list(
            PitchNo = pitch_no, Date = format(date), Time = "", PAofInning = pa_inn,
            PitchofPA = pitch_of_pa, Pitcher = pitcher, PitcherThrows = pinfo$hand,
            PitcherTeam = pinfo$team, Batter = b$name, BatterSide = b$side,
            BatterTeam = if (we_bat) OUR else opp, Inning = inning, `Top/Bottom` = half,
            Outs = outs, Balls = balls, Strikes = strikes, TaggedPitchType = p$type,
            AutoPitchType = p$type, PitchCall = call, KorBB = "Undefined",
            HitType = "Undefined", PlayResult = "Undefined", OutsOnPlay = 0, RunsScored = 0,
            RelSpeed = round(p$velo, 1), SpinRate = round(p$spin), RelHeight = round(p$rel_h, 2),
            RelSide = round(p$rel_s, 2), Extension = round(p$ext, 2),
            InducedVertBreak = round(p$ivb, 1), HorzBreak = round(p$hb, 1),
            PlateLocHeight = round(p$height, 2), PlateLocSide = round(p$side, 2),
            ExitSpeed = NA, Angle = NA, Distance = NA, Bearing = NA,
            HomeTeam = home, AwayTeam = away, Stadium = paste(home, "Park"), Level = "Summer",
            League = "Demo League")
          if (call %in% c("StrikeCalled", "StrikeSwinging")) {
            strikes <- strikes + 1
          } else if (grepl("^Foul", call)) {
            if (strikes < 2) strikes <- strikes + 1
          } else if (call == "BallCalled") {
            balls <- balls + 1
          }
          if (strikes == 3) { row$KorBB <- "Strikeout"; outs <- outs + 1; end <- TRUE }
          if (balls == 4) { row$KorBB <- "Walk"; end <- TRUE }
          if (!is.null(bb)) {
            row$ExitSpeed <- round(bb$ev, 1); row$Angle <- round(bb$la, 1)
            row$Distance <- round(bb$dist); row$Bearing <- round(bb$bearing, 1)
            row$PlayResult <- bb$res; row$HitType <- bb$hit_type
            row$OutsOnPlay <- bb$outs; row$RunsScored <- bb$runs
            outs <- outs + bb$outs
          }
          rows[[length(rows) + 1]] <- row
          if (end || outs >= 3) break
        }
      }
    }
  }
  do.call(rbind, lapply(rows, function(r) as.data.frame(r, check.names = FALSE)))
}

staff <- function(names, from, to) data.frame(name = names, from = from, to = to)

g1 <- sim_game(as.Date("2027-06-04"), home = OUR, away = "OPP_ONE",
               our_staff = staff(c("Eli Carver", "Owen Pratt", "Luke Danner"), c(1, 6, 8), c(5, 7, 9)),
               opp_staff = staff(c("Kirk Lansing", "Rob Tate"), c(1, 6), c(5, 9)), opp = "OPP_ONE")
g2 <- sim_game(as.Date("2027-06-06"), home = "OPP_TWO", away = OUR,
               our_staff = staff(c("Owen Pratt", "Luke Danner", "Eli Carver"), c(1, 6, 8), c(5, 7, 9)),
               opp_staff = staff(c("Hal Ewing", "Vic Moreno"), c(1, 6), c(5, 9)), opp = "OPP_TWO")

dir.create(TRACKMAN_DIR, recursive = TRUE, showWarnings = FALSE)
readr::write_csv(g1, file.path(TRACKMAN_DIR, "demo_20270604.csv"), na = "")
readr::write_csv(g2, file.path(TRACKMAN_DIR, "demo_20270606.csv"), na = "")
message("TrackMan: ", nrow(g1), " + ", nrow(g2), " pitches")

# ---- Schedule ----
dates <- seq(as.Date("2027-06-04"), as.Date("2027-08-08"), by = 2)
opps <- rep(paste0("OPP_", c("ONE", "TWO", "THREE", "FOUR", "FIVE")), length.out = length(dates))
ha <- rep(c("Home", "Away"), length.out = length(dates))
sched <- data.frame(date = format(dates), time = "7:05 PM", opponent = opps, home_away = ha,
                    location = ifelse(ha == "Home", "Hooker Field", paste(opps, "Park")),
                    result = c("W 6-3", "L 2-4", "W 5-4", rep("", length(dates) - 3)))
dir.create("data", showWarnings = FALSE)
# Start the demo game folders clean (only the demo games' folders are touched).
old_m <- load_demo_manifest()
for (g in unique(c(old_m$value[old_m$kind == "game"], make_game_ids(sched$date, sched$opponent)))) {
  unlink(file.path(GAMES_DIR, g), recursive = TRUE)
  delete_box(g)
}
readr::write_csv(sched, SCHEDULE_FILE, na = "")
s <- load_schedule()
save_schedule(s)
make_game_folders(s)
if (file.exists(DEMO_MANIFEST)) file.remove(DEMO_MANIFEST)
add_to_demo_manifest("game", s$game_id)
add_to_demo_manifest("trackman", c("demo_20270604.csv", "demo_20270606.csv"))

# ---- Demo report PDFs ----
demo_pdf <- function(path, title, lines = character()) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  grDevices::pdf(path, width = 8.5, height = 11)
  graphics::plot.new()
  graphics::text(0.5, 0.92, title, cex = 2, font = 2, col = BRAND$navy)
  graphics::text(0.5, 0.86, "DEMO REPORT (fictional data)", cex = 1.1, col = BRAND$steel)
  if (length(lines) > 0) graphics::text(0.05, 0.78 - 0.04 * seq_along(lines), lines, adj = 0, cex = 1)
  grDevices::dev.off()
  invisible(path)
}

for (g in s$game_id[1:2]) {
  gd <- file.path(GAMES_DIR, g)
  label <- s$matchup[s$game_id == g]
  # clear old demo files of these names (any extension) so reruns start clean
  for (d in c(gd, file.path(gd, "coaches"))) {
    old <- list.files(d, pattern = "^(box_score|pitcher_report|hitter_report|umpire_report)\\.",
                      full.names = TRUE)
    if (length(old) > 0) file.remove(old)
  }
  demo_pdf(file.path(gd, "box_score.pdf"), paste("Box score", label))
  demo_pdf(file.path(gd, "coaches", "pitcher_report.pdf"), paste("Pitcher report", label))
  demo_pdf(file.path(gd, "coaches", "hitter_report.pdf"), paste("Hitter report", label))
  demo_pdf(file.path(gd, "coaches", "umpire_report.pdf"), paste("Umpire report", label))
  demo_pdf(file.path(gd, "coaches", "staff_notes.pdf"), paste("Staff notes", label),
           "Coaches only.")
  demo_pdf(file.path(gd, "players", "jace_hollis", "hitter_report.pdf"),
           paste("Jace Hollis hitter report", label))
  demo_pdf(file.path(gd, "players", "eli_carver", "pitcher_report.pdf"),
           paste("Eli Carver pitcher report", label))
}

# ---- Scouting library ----
idx <- load_index()
demo_old <- idx[idx$uploaded_by == "demo", , drop = FALSE]
for (fn in demo_old$file) {
  p <- file.path(REPORTS_DIR, fn)
  if (file.exists(p)) file.remove(p)
}
idx <- idx[idx$uploaded_by != "demo", , drop = FALSE]
lib <- data.frame(
  id = c("demo001", "demo002", "demo003"),
  title = c("OPP_THREE advance report", "Bullpen usage plan", "Jace Hollis development plan"),
  category = c("Advance scouting", "Other", "Player development"),
  opponent = c("OPP_THREE", "", ""),
  player = c("", "", "Jace Hollis"),
  date = c("2027-06-07", "2027-06-05", "2027-06-05"),
  visibility = c("Team", "Coaches", "Team"),
  file = c("demo001_opp_three_advance.pdf", "demo002_bullpen_plan.pdf", "demo003_hollis_dev_plan.pdf"),
  notes = c("Lineup tendencies and their top arms.", "Coaches only.", "Summer goals and drills."),
  uploaded_by = "demo",
  uploaded_at = c("2027-06-07 10:00:00", "2027-06-05 09:00:00", "2027-06-05 09:30:00"))
for (i in seq_len(nrow(lib))) demo_pdf(file.path(REPORTS_DIR, lib$file[i]), lib$title[i])
save_index(rbind(idx, lib))

# ---- Demo logins (the owner login is kept) ----
demo_users <- data.frame(
  username = c("admin", "coach", "player", "pitcher"),
  name = c("Demo Admin", "Demo Coach", "Jace Hollis", "Eli Carver"),
  role = c("admin", "coach", "player", "player"),
  pw = c("admin123", "coach123", "player123", "pitcher123"),
  tm_name = c("Demo Admin", "Demo Coach", "Jace Hollis", "Eli Carver"))
u <- load_users()
u <- u[!tolower(u$username) %in% demo_users$username, , drop = FALSE]
u <- rbind(u, data.frame(username = demo_users$username, name = demo_users$name,
                         role = demo_users$role,
                         hash = vapply(demo_users$pw, sodium::password_store, character(1),
                                       USE.NAMES = FALSE),
                         tm_name = demo_users$tm_name))
save_users(u)
ensure_owner()
add_to_demo_manifest("login", demo_users$username)
add_to_demo_manifest("library", lib$id)

# ---- Teams, rosters and the league schedule ----
demo_teams <- data.frame(
  team_id = c("MAR", "OPPONE", "OPPTWO", "OPPTHREE", "OPPFOUR", "OPPFIVE"),
  name = c("Martinsville Mustangs", paste("Opponent", c("One", "Two", "Three", "Four", "Five"))),
  short_name = c("Martinsville", "OPP_ONE", "OPP_TWO", "OPP_THREE", "OPP_FOUR", "OPP_FIVE"),
  trackman_codes = c(OUR, "OPP_ONE", "OPP_TWO", "OPP_THREE", "OPP_FOUR", "OPP_FIVE"),
  division = c("North", "North", "North", "South", "South", "South"),
  is_us = c("TRUE", rep("FALSE", 5)))
old_t <- load_teams()
save_teams(rbind(save_ready_teams(old_t[!toupper(old_t$team_id) %in% demo_teams$team_id, , drop = FALSE]),
                 demo_teams))
add_to_demo_manifest("team", demo_teams$team_id)

our_roster_demo <- data.frame(
  team_id = "MAR",
  name = c("Jace Hollis", "Drew Mabry", "Cole Ashby", "Nate Brennan", "Tyler Voss", "Sam Okafor",
           "Ben Rourke", "Max Pell", "Gavin Shaw", "Eli Carver", "Owen Pratt", "Luke Danner"),
  number = c("12", "4", "21", "7", "15", "9", "22", "2", "30", "18", "33", "41"),
  position = c("CF", "SS", "1B", "LF", "3B", "RF", "C", "2B", "UT", "P", "P", "P"),
  bats = c("L", "R", "R", "L", "R", "R", "L", "R", "R", "R", "R", "L"),
  throws = c("R", "R", "R", "L", "R", "R", "R", "R", "R", "R", "R", "L"),
  school = c("Hanover College", "Elon University", "Radford University", "Liberty University",
             "James Madison University", "Old Dominion University", "VMI", "William & Mary",
             "Longwood University", "UNC Greensboro", "High Point University", "Campbell University"),
  class_year = c("Jr", "So", "Sr", "Jr", "So", "Fr", "Jr", "So", "Sr", "Jr", "So", "Fr"),
  status = "Active")
our_roster_demo$tm_name <- our_roster_demo$name   # demo TrackMan writes "First Last"
opp_roster <- function(team_id, code, pitchers, throws) {
  hitters <- opp_lineup(code)$name[1:8]
  data.frame(team_id = team_id, name = c(pitchers, hitters), tm_name = c(pitchers, hitters),
             number = as.character(c(11, 27, 1, 3, 5, 6, 8, 10, 14, 16)),
             position = c("P", "P", "C", "1B", "2B", "SS", "3B", "LF", "CF", "RF"),
             bats = c("R", "L", "R", "L", "R", "R", "L", "R", "R", "L"),
             throws = c(throws, rep("R", 8)), school = "", class_year = "", status = "Active")
}
rost <- rbind(
  our_roster_demo[, ROSTER_COLS],
  opp_roster("OPPONE", "OPP_ONE", c("Kirk Lansing", "Rob Tate"), c("R", "L")),
  opp_roster("OPPTWO", "OPP_TWO", c("Hal Ewing", "Vic Moreno"), c("L", "R")),
  opp_roster("OPPTHREE", "OPP_THREE", c("THREE Starter", "THREE Closer"), c("R", "R")),
  opp_roster("OPPFOUR", "OPP_FOUR", c("FOUR Starter", "FOUR Closer"), c("L", "R")),
  opp_roster("OPPFIVE", "OPP_FIVE", c("FIVE Starter", "FIVE Closer"), c("R", "L")))
old_r <- load_rosters()
save_rosters(rbind(old_r[!toupper(old_r$team_id) %in% demo_teams$team_id, , drop = FALSE], rost))

id_of <- setNames(demo_teams$team_id, demo_teams$short_name)
lg_ours <- data.frame(date = s$date, time = s$time,
                      home_team = ifelse(s$home_away == "Home", "MAR", id_of[s$opponent]),
                      away_team = ifelse(s$home_away == "Home", id_of[s$opponent], "MAR"),
                      location = s$location, home_score = "", away_score = "")
# a few games between opponents on our off days
off <- seq(as.Date("2027-06-05"), as.Date("2027-07-31"), by = 6)
pairs <- list(c("OPPONE", "OPPTWO"), c("OPPTHREE", "OPPFOUR"), c("OPPFIVE", "OPPONE"), c("OPPTWO", "OPPTHREE"))
lg_other <- do.call(rbind, lapply(seq_along(off), function(i) {
  pr <- pairs[[(i - 1) %% length(pairs) + 1]]
  data.frame(date = off[i], time = "7:00 PM", home_team = pr[1], away_team = pr[2],
             location = paste(demo_teams$short_name[demo_teams$team_id == pr[1]], "Park"),
             home_score = if (i == 1) "5" else "", away_score = if (i == 1) "2" else "")
}))
old_l <- load_league()
old_l <- old_l[!(toupper(old_l$home_team) %in% demo_teams$team_id & toupper(old_l$away_team) %in% demo_teams$team_id), , drop = FALSE]
save_league(rbind(old_l, lg_ours, lg_other))
for (i in which(s$result != "")) sync_league_score(s$date[i], s$opponent[i], s$home_away[i], s$result[i])

# ---- Box scores for the first two games (the third is left without one) ----
bat_line <- function(order, player, pos, AB, R, H, `2B` = 0, `3B` = 0, HR = 0, RBI = 0, BB = 0, K = 0,
                     HBP = 0, SB = 0, CS = 0, SF = 0, SH = 0) {
  data.frame(order = order, player = player, pos = pos, AB = AB, R = R, H = H, `2B` = `2B`, `3B` = `3B`,
             HR = HR, RBI = RBI, BB = BB, K = K, HBP = HBP, SB = SB, CS = CS, SF = SF, SH = SH,
             check.names = FALSE)
}
pit_line <- function(player, IP, H, R, ER, BB, K, HR, HBP, BF, pitches, strikes, decision = "") {
  data.frame(player = player, IP = IP, H = H, R = R, ER = ER, BB = BB, K = K, HR = HR, HBP = HBP,
             BF = BF, pitches = pitches, strikes = strikes, decision = decision)
}
line_of <- function(away, home, a, h, aH, aE, hH, hE) {
  l <- empty_line(away, home)
  l[1, paste0("inn", 1:9)] <- a
  l[2, paste0("inn", 1:9)] <- h
  l$H <- c(aH, hH)
  l$E <- c(aE, hE)
  l
}
# Game 1: home vs OPP_ONE, W 6-3. Pratt allows an unearned run; Danner saves it.
g1 <- list(
  line = line_of("OPP_ONE", "Martinsville", c(0, 1, 0, 0, 0, 1, 1, 0, 0), c(2, 0, 0, 1, 0, 3, 0, 0, ""),
                 7, 1, 9, 0),
  bat = rbind(bat_line("1", "Jace Hollis", "CF", 4, 2, 2, `2B` = 1, BB = 1, SB = 1),
              bat_line("2", "Drew Mabry", "SS", 4, 1, 1, RBI = 1, K = 1),
              bat_line("3", "Cole Ashby", "1B", 4, 1, 2, HR = 1, RBI = 3, K = 1),
              bat_line("4", "Nate Brennan", "LF", 3, 1, 1, `2B` = 1, RBI = 1, BB = 1),
              bat_line("5", "Tyler Voss", "3B", 4, 0, 1, RBI = 1, K = 2),
              bat_line("6", "Sam Okafor", "RF", 4, 1, 1, K = 1, SB = 1),
              bat_line("7", "Ben Rourke", "C", 3, 0, 0, K = 1, HBP = 1),
              bat_line("8", "Max Pell", "2B", 3, 0, 1, SH = 1),
              bat_line("9", "Gavin Shaw", "DH", 4, 0, 0, K = 2)),
  pit = rbind(pit_line("Eli Carver", "5.0", 4, 1, 1, 1, 6, 0, 0, 20, 78, 50, "W"),
              pit_line("Owen Pratt", "2.0", 2, 2, 1, 1, 2, 0, 0, 9, 33, 20),
              pit_line("Luke Danner", "2.0", 1, 0, 0, 0, 3, 0, 0, 7, 26, 18, "SV")))
# Game 2: at OPP_TWO, L 2-4 (they don't bat in the 9th, so we pitch 8 innings).
g2 <- list(
  line = line_of("Martinsville", "OPP_TWO", c(0, 0, 1, 0, 0, 0, 1, 0, 0), c(1, 0, 0, 2, 0, 0, 1, 0, ""),
                 6, 2, 8, 0),
  bat = rbind(bat_line("1", "Jace Hollis", "CF", 4, 1, 2, SB = 1),
              bat_line("2", "Drew Mabry", "SS", 4, 0, 1, K = 1),
              bat_line("3", "Cole Ashby", "1B", 4, 1, 1, HR = 1, RBI = 1, K = 1),
              bat_line("4", "Nate Brennan", "LF", 3, 0, 1, RBI = 1, BB = 1),
              bat_line("5", "Tyler Voss", "3B", 4, 0, 0, K = 2),
              bat_line("6", "Sam Okafor", "RF", 4, 0, 1, `2B` = 1, K = 1),
              bat_line("7", "Ben Rourke", "C", 3, 0, 0, BB = 1, K = 1),
              bat_line("8", "Max Pell", "2B", 3, 0, 0, K = 1),
              bat_line("9", "Gavin Shaw", "DH", 3, 0, 0, K = 2)),
  pit = rbind(pit_line("Owen Pratt", "5.0", 5, 3, 3, 2, 4, 1, 0, 23, 88, 54, "L"),
              pit_line("Luke Danner", "2.0", 2, 1, 1, 0, 2, 0, 0, 8, 29, 19),
              pit_line("Eli Carver", "1.0", 1, 0, 0, 0, 1, 0, 0, 4, 14, 10)))
dir.create(BOX_DIR, showWarnings = FALSE, recursive = TRUE)
for (k in 1:2) {
  b <- if (k == 1) g1 else g2
  g <- s[k, ]
  b$line <- as.data.frame(lapply(b$line, as.character))
  b$line <- b$line[, c("team", paste0("inn", 1:9), "R", "H", "E")]
  chk <- box_checks(b$line, b$bat, b$pit, g$home_away == "Home")
  if (any(!chk$ok & chk$level == "fail")) stop("Demo box score fails a check: ", paste(chk$check[!chk$ok], collapse = "; "))
  fin <- save_box(g$game_id, b, g$home_away == "Home", "demo")
  apply_box_result(g$game_id, fin$result)
  add_to_demo_manifest("box", basename(c(box_path(g$game_id, "line"), box_path(g$game_id, "batting"),
                                         box_path(g$game_id, "pitching"), box_path(g$game_id, "info"))))
}

message("Demo data ready. Logins: admin/admin123, coach/coach123, player/player123, pitcher/pitcher123")
