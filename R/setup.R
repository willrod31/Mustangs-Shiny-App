# Preseason setup: teams, rosters and the league schedule (all plain CSV in data/),
# plus building our schedule, logins from the roster and clearing demo data.

TEAM_COLS   <- c("team_id", "name", "short_name", "trackman_codes", "division", "is_us")
ROSTER_COLS <- c("team_id", "name", "tm_name", "number", "position", "bats", "throws",
                 "school", "class_year", "status")
LEAGUE_COLS <- c("date", "time", "home_team", "away_team", "location", "home_score", "away_score")

read_chr_csv <- function(path, cols) {
  if (!file.exists(path)) {
    return(as.data.frame(setNames(replicate(length(cols), character(), simplify = FALSE), cols)))
  }
  d <- tryCatch(readr::read_csv(path, col_types = readr::cols(.default = "c"), na = character(),
                                progress = FALSE, show_col_types = FALSE),
                error = function(e) NULL)
  if (is.null(d)) d <- data.frame()
  d <- as.data.frame(d)
  for (col in cols) if (!col %in% names(d)) d[[col]] <- rep("", nrow(d))
  d[is.na(d)] <- ""
  for (col in cols) d[[col]] <- trimws(as.character(d[[col]]))
  d[, cols, drop = FALSE]
}

write_chr_csv <- function(d, path, cols) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  for (col in cols) if (!col %in% names(d)) d[[col]] <- rep("", nrow(d))
  readr::write_csv(d[, cols, drop = FALSE], path, na = "")
}

as_flag <- function(x) toupper(trimws(as.character(x))) %in% c("TRUE", "T", "YES", "Y", "1")

load_teams <- function(path = TEAMS_FILE) {
  t <- read_chr_csv(path, TEAM_COLS)
  t$is_us <- as_flag(t$is_us)
  t
}
save_teams <- function(t, path = TEAMS_FILE) {
  t$is_us <- ifelse(as_flag(t$is_us), "TRUE", "FALSE")
  write_chr_csv(t, path, TEAM_COLS)
}
load_rosters <- function(path = ROSTERS_FILE) {
  r <- read_chr_csv(path, ROSTER_COLS)
  r$tm_name <- ifelse(r$tm_name == "", r$name, r$tm_name)
  r$status <- ifelse(r$status == "", "Active", r$status)
  r
}
save_rosters <- function(r, path = ROSTERS_FILE) write_chr_csv(r, path, ROSTER_COLS)
load_league <- function(path = LEAGUE_FILE) {
  l <- read_chr_csv(path, LEAGUE_COLS)
  l$date <- parse_tm_date(l$date)
  l[!is.na(l$date), , drop = FALSE]
}
save_league <- function(l, path = LEAGUE_FILE) {
  l <- l[order(as.Date(l$date)), , drop = FALSE]
  l$date <- format(as.Date(l$date), "%Y-%m-%d")
  write_chr_csv(l, path, LEAGUE_COLS)
}

split_codes <- function(x) {
  x <- unlist(strsplit(as.character(x), ";", fixed = TRUE))
  x <- trimws(x)
  x[x != ""]
}

# Our TrackMan team codes: from teams.csv (is_us row) when set, else TEAM_CODES.
# Cached on the file's modification time, because it is called for every pitch filter.
.codes_cache <- new.env()
our_team_codes <- function(path = TEAMS_FILE) {
  stamp <- if (file.exists(path)) as.character(file.info(path)$mtime) else "none"
  if (identical(.codes_cache$stamp, stamp) && identical(.codes_cache$path, path)) {
    return(.codes_cache$codes)
  }
  codes <- TEAM_CODES
  if (file.exists(path)) {
    t <- load_teams(path)
    us <- t[t$is_us, , drop = FALSE]
    if (nrow(us) >= 1) {
      cc <- split_codes(us$trackman_codes[1])
      if (length(cc) > 0) codes <- cc
    }
  }
  .codes_cache$stamp <- stamp
  .codes_cache$path <- path
  .codes_cache$codes <- codes
  codes
}

our_team_row <- function(teams = load_teams()) {
  us <- teams[teams$is_us, , drop = FALSE]
  if (nrow(us) == 0) return(NULL)
  us[1, , drop = FALSE]
}
our_short_name <- function(teams = load_teams()) {
  us <- our_team_row(teams)
  if (is.null(us) || us$short_name == "") "Mustangs" else us$short_name
}

# A schedule opponent (short_name, team_id or name) to its teams.csv row.
team_for_opponent <- function(opp, teams = load_teams()) {
  if (nrow(teams) == 0) return(NULL)
  key <- tolower(trimws(opp))
  hit <- which(tolower(teams$short_name) == key | tolower(teams$team_id) == key |
                 tolower(teams$name) == key)
  if (length(hit) == 0) {
    k2 <- gsub("[^a-z0-9]", "", key)
    hit <- which(gsub("[^a-z0-9]", "", tolower(teams$short_name)) == k2 |
                   gsub("[^a-z0-9]", "", tolower(teams$team_id)) == k2)
  }
  if (length(hit) == 0) return(NULL)
  teams[hit[1], , drop = FALSE]
}

# ---- Validation (row numbers are the CSV's data rows, starting at 1) ----

missing_cols_msg <- function(d, need) {
  miss <- setdiff(need, names(d))
  if (length(miss) > 0) paste("Missing columns:", paste(miss, collapse = ", ")) else character()
}

validate_teams <- function(d) {
  p <- missing_cols_msg(d, c("team_id", "name", "short_name"))
  if (length(p) > 0) return(p)
  for (col in TEAM_COLS) if (!col %in% names(d)) d[[col]] <- ""
  id <- trimws(d$team_id)
  for (i in seq_len(nrow(d))) {
    if (id[i] == "") p <- c(p, sprintf("Row %d: team_id is blank", i))
    else if (!grepl("^[A-Za-z0-9]+$", id[i])) p <- c(p, sprintf("Row %d: team_id '%s' must be letters and numbers only", i, id[i]))
    if (trimws(d$name[i]) == "") p <- c(p, sprintf("Row %d: name is blank", i))
    if (trimws(d$short_name[i]) == "") p <- c(p, sprintf("Row %d: short_name is blank", i))
  }
  dup <- unique(id[duplicated(toupper(id)) & id != ""])
  for (x in dup) p <- c(p, sprintf("Rows %s: duplicate team_id '%s'",
                                   paste(which(toupper(id) == toupper(x)), collapse = ", "), x))
  us <- which(as_flag(d$is_us))
  if (length(us) > 1) p <- c(p, sprintf("Rows %s: more than one team has is_us = TRUE", paste(us, collapse = ", ")))
  if (length(us) == 0) p <- c(p, "No row has is_us = TRUE (mark our team)")
  p
}

validate_rosters <- function(d, teams) {
  p <- missing_cols_msg(d, c("team_id", "name"))
  if (length(p) > 0) return(p)
  for (col in ROSTER_COLS) if (!col %in% names(d)) d[[col]] <- ""
  ids <- toupper(teams$team_id)
  for (i in seq_len(nrow(d))) {
    if (!toupper(trimws(d$team_id[i])) %in% ids) {
      p <- c(p, sprintf("Row %d: unknown team_id '%s' (add the team first)", i, d$team_id[i]))
    }
    if (trimws(d$name[i]) == "") p <- c(p, sprintf("Row %d: name is blank", i))
    b <- toupper(trimws(d$bats[i]))
    if (!b %in% c("", "R", "L", "S")) p <- c(p, sprintf("Row %d: bats must be R, L or S (got '%s')", i, d$bats[i]))
    t <- toupper(trimws(d$throws[i]))
    if (!t %in% c("", "R", "L")) p <- c(p, sprintf("Row %d: throws must be R or L (got '%s')", i, d$throws[i]))
    s <- trimws(d$status[i])
    if (!s %in% c("", "Active", "Inactive")) p <- c(p, sprintf("Row %d: status must be Active or Inactive (got '%s')", i, s))
  }
  p
}

validate_league <- function(d, teams) {
  p <- missing_cols_msg(d, c("date", "home_team", "away_team"))
  if (length(p) > 0) return(p)
  for (col in LEAGUE_COLS) if (!col %in% names(d)) d[[col]] <- ""
  ids <- toupper(teams$team_id)
  dt <- parse_tm_date(d$date)
  for (i in seq_len(nrow(d))) {
    if (is.na(dt[i])) p <- c(p, sprintf("Row %d: bad date '%s' (use YYYY-MM-DD)", i, d$date[i]))
    for (col in c("home_team", "away_team")) {
      if (!toupper(trimws(d[[col]][i])) %in% ids) {
        p <- c(p, sprintf("Row %d: unknown %s '%s'", i, col, d[[col]][i]))
      }
    }
    if (toupper(trimws(d$home_team[i])) == toupper(trimws(d$away_team[i]))) {
      p <- c(p, sprintf("Row %d: a team can't play itself", i))
    }
    for (col in c("home_score", "away_score")) {
      v <- trimws(d[[col]][i])
      if (v != "" && !grepl("^[0-9]+$", v)) p <- c(p, sprintf("Row %d: %s must be a whole number", i, col))
    }
  }
  p
}

# Normalize an imported file into the stored columns.
clean_import <- function(d, cols) {
  d <- as.data.frame(d)
  for (col in cols) if (!col %in% names(d)) d[[col]] <- ""
  d[is.na(d)] <- ""
  for (col in cols) d[[col]] <- trimws(as.character(d[[col]]))
  d[, cols, drop = FALSE]
}

# "Jace Hollis" -> "Hollis, Jace" (TrackMan's usual spelling).
last_first <- function(name) {
  name <- trimws(name)
  parts <- strsplit(name, "\\s+")
  vapply(parts, function(w) {
    if (length(w) < 2) return(paste(w, collapse = " "))
    paste0(w[length(w)], ", ", paste(w[-length(w)], collapse = " "))
  }, character(1))
}

template_csv <- function(kind) {
  switch(kind,
    teams = data.frame(team_id = "MAR", name = "Martinsville Mustangs", short_name = "Martinsville",
                       trackman_codes = "MAR_MUS", division = "North", is_us = "TRUE"),
    rosters = data.frame(team_id = "MAR", name = "Jace Hollis", tm_name = "Hollis, Jace",
                         number = "12", position = "OF", bats = "L", throws = "R",
                         school = "Hanover College", class_year = "Jr", status = "Active"),
    league = data.frame(date = "2027-06-04", time = "7:05 PM", home_team = "MAR",
                        away_team = "WIL", location = "Hooker Field", home_score = "",
                        away_score = ""))
}

# ---- Building our schedule from the league schedule ----

# Our league games as schedule rows, plus what would change. Keeps existing
# game_ids and results; only adds new games and updates time and location.
plan_our_schedule <- function(league = load_league(), teams = load_teams(),
                              sched = load_schedule()) {
  us <- our_team_row(teams)
  if (is.null(us)) stop("Mark our team (is_us = TRUE) in Teams first.")
  uid <- toupper(us$team_id)
  ours <- league[toupper(league$home_team) == uid | toupper(league$away_team) == uid, , drop = FALSE]
  ours <- ours[order(ours$date), , drop = FALSE]
  if (nrow(ours) == 0) {
    return(list(schedule = sched, new = 0, updated = 0, removed = 0))
  }
  home <- toupper(ours$home_team) == uid
  opp_id <- ifelse(home, ours$away_team, ours$home_team)
  opp <- vapply(opp_id, function(x) {
    r <- teams[toupper(teams$team_id) == toupper(x), , drop = FALSE]
    if (nrow(r) == 0 || r$short_name[1] == "") x else r$short_name[1]
  }, character(1), USE.NAMES = FALSE)
  cand <- data.frame(date = ours$date, time = ours$time, opponent = opp,
                     home_away = ifelse(home, "Home", "Away"), location = ours$location)
  key_of <- function(date, opp) {
    k <- paste(format(as.Date(date)), tolower(gsub("[^A-Za-z0-9]", "", opp)))
    paste(k, stats::ave(seq_along(k), k, FUN = seq_along))
  }
  cand$key <- key_of(cand$date, cand$opponent)
  s <- sched[, SCHEDULE_COLS, drop = FALSE]
  s_key <- if (nrow(s) > 0) key_of(s$date, s$opponent) else character()
  n_new <- 0
  n_upd <- 0
  for (i in seq_len(nrow(cand))) {
    j <- match(cand$key[i], s_key)
    if (is.na(j)) {
      row <- data.frame(game_id = "", date = as.Date(cand$date[i]), time = cand$time[i],
                        opponent = cand$opponent[i], home_away = cand$home_away[i],
                        location = cand$location[i], result = "")
      s <- rbind(s, row)
      s_key <- c(s_key, cand$key[i])
      n_new <- n_new + 1
    } else if (!identical(s$time[j], cand$time[i]) || !identical(s$location[j], cand$location[i])) {
      s$time[j] <- cand$time[i]
      s$location[j] <- cand$location[i]
      n_upd <- n_upd + 1
    }
  }
  # New games get ids with the usual rule, skipping any id already taken.
  s <- s[order(as.Date(s$date)), , drop = FALSE]
  blank <- which(s$game_id == "")
  if (length(blank) > 0) {
    auto <- make_game_ids(s$date, s$opponent)
    taken <- s$game_id[s$game_id != ""]
    for (b in blank) {
      gid <- auto[b]
      base <- sub("_G[0-9]+$", "", gid)
      n <- 2
      while (gid %in% taken) {
        gid <- paste0(base, "_G", n)
        n <- n + 1
      }
      s$game_id[b] <- gid
      taken <- c(taken, gid)
    }
  }
  list(schedule = s, new = n_new, updated = n_upd, removed = 0)
}

# "W 6-3" / "L 2-4" (our score first). Returns c(us, them) or NULL.
parse_result <- function(result) {
  m <- regmatches(result, regexec("^\\s*([WLT])\\s*,?\\s*(\\d+)\\s*-\\s*(\\d+)", toupper(result %||% "")))[[1]]
  if (length(m) != 4) return(NULL)
  c(us = as.integer(m[3]), them = as.integer(m[4]))
}

# Writes a game's score into the league schedule (if that game is in it).
sync_league_score <- function(game_date, opponent, home_away, result,
                              teams = load_teams(), path = LEAGUE_FILE) {
  if (!file.exists(path)) return(invisible(FALSE))
  sc <- parse_result(result)
  us <- our_team_row(teams)
  opp <- team_for_opponent(opponent, teams)
  if (is.null(us) || is.null(opp)) return(invisible(FALSE))
  l <- load_league(path)
  home_id <- if (home_away == "Home") us$team_id else opp$team_id
  away_id <- if (home_away == "Home") opp$team_id else us$team_id
  hit <- which(l$date == as.Date(game_date) & toupper(l$home_team) == toupper(home_id) &
                 toupper(l$away_team) == toupper(away_id))
  if (length(hit) == 0) return(invisible(FALSE))
  i <- hit[1]
  if (is.null(sc)) {
    l$home_score[i] <- ""
    l$away_score[i] <- ""
  } else if (home_away == "Home") {
    l$home_score[i] <- sc[["us"]]
    l$away_score[i] <- sc[["them"]]
  } else {
    l$home_score[i] <- sc[["them"]]
    l$away_score[i] <- sc[["us"]]
  }
  save_league(l, path)
  invisible(TRUE)
}

# ---- Names ----

# Our active roster, ours first. Used by every player picker.
our_roster <- function(rosters = load_rosters(), teams = load_teams(), active_only = TRUE) {
  us <- our_team_row(teams)
  if (is.null(us)) return(rosters[0, , drop = FALSE])
  r <- rosters[toupper(rosters$team_id) == toupper(us$team_id), , drop = FALSE]
  if (active_only) r <- r[r$status != "Inactive", , drop = FALSE]
  r
}

# Picker choices: our active roster's tm_names first, then other names found in TrackMan.
player_choices <- function(extra = character(), rosters = load_rosters(), teams = load_teams()) {
  r <- our_roster(rosters, teams)
  first <- r$tm_name[r$tm_name != ""]
  rest <- sort(setdiff(unique(extra[!is.na(extra) & extra != ""]), first))
  unique(c(first, rest))
}

# tm_name -> display label "#12 Jace Hollis" (falls back to the TrackMan name).
display_names <- function(tm_names, rosters = load_rosters(), teams = load_teams()) {
  r <- our_roster(rosters, teams, active_only = FALSE)
  i <- match(tm_names, r$tm_name)
  out <- tm_names
  ok <- !is.na(i)
  out[ok] <- ifelse(r$number[i[ok]] != "", paste0("#", r$number[i[ok]], " ", r$name[i[ok]]), r$name[i[ok]])
  out
}

# tm_name -> roster name (box scores use roster names).
roster_name_for <- function(tm_names, rosters = load_rosters(), teams = load_teams()) {
  r <- our_roster(rosters, teams, active_only = FALSE)
  i <- match(tm_names, r$tm_name)
  ifelse(is.na(i), tm_names, r$name[i])
}

# Names and team codes in a TrackMan file that don't match the roster / teams.
trackman_unknowns <- function(path, rosters = load_rosters(), teams = load_teams()) {
  d <- tryCatch(readr::read_csv(path, col_types = readr::cols(.default = "c"), progress = FALSE,
                                show_col_types = FALSE), error = function(e) NULL)
  out <- list(names = character(), codes = character())
  if (is.null(d) || nrow(d) == 0) return(out)
  codes <- our_team_codes()
  r <- our_roster(rosters, teams, active_only = FALSE)
  if (nrow(r) > 0) {
    nm <- unique(c(d$Pitcher[d$PitcherTeam %in% codes], d$Batter[d$BatterTeam %in% codes]))
    nm <- nm[!is.na(nm) & nm != ""]
    out$names <- sort(setdiff(nm, r$tm_name))
  }
  if (nrow(teams) > 0) {
    known <- unique(unlist(lapply(teams$trackman_codes, split_codes)))
    seen <- unique(c(d$PitcherTeam, d$BatterTeam))
    seen <- seen[!is.na(seen) & seen != ""]
    out$codes <- sort(setdiff(seen, known))
  }
  out
}

# ---- Logins from the roster ----

make_username <- function(name, taken) {
  w <- strsplit(tolower(trimws(name)), "\\s+")[[1]]
  w <- gsub("[^a-z]", "", w)
  w <- w[w != ""]
  base <- if (length(w) >= 2) paste0(substr(w[1], 1, 1), w[length(w)]) else paste0(w, collapse = "")
  if (base == "") base <- "player"
  un <- base
  n <- 2
  while (tolower(un) %in% tolower(taken)) {
    un <- paste0(base, n)
    n <- n + 1
  }
  un
}

# 8 characters, letters and digits without look-alikes (0/O, 1/l/I).
temp_password <- function(n = 8) {
  chars <- strsplit("abcdefghjkmnpqrstuvwxyzABCDEFGHJKLMNPQRSTUVWXYZ23456789", "")[[1]]
  idx <- as.integer(sodium::random(n)) %% length(chars) + 1
  paste(chars[idx], collapse = "")
}

roster_without_login <- function(users = load_users(), rosters = load_rosters(), teams = load_teams()) {
  r <- our_roster(rosters, teams)
  r[!tolower(r$tm_name) %in% tolower(users$tm_name[users$role == "player"]), , drop = FALSE]
}

# ---- Setup checklist ----

setup_status <- function() {
  teams <- load_teams()
  rosters <- load_rosters()
  us <- our_team_row(teams)
  opp_ids <- toupper(teams$team_id[!teams$is_us])
  have_r <- unique(toupper(rosters$team_id))
  users <- load_users()
  c("Add teams" = nrow(teams) >= 2 && !is.null(us),
    "Add our roster" = !is.null(us) && toupper(us$team_id) %in% have_r,
    "Add opponent rosters" = length(opp_ids) > 0 && all(opp_ids %in% have_r),
    "Import league schedule" = nrow(load_league()) > 0,
    "Build our schedule" = nrow(load_schedule()) > 0,
    "Create logins" = any(users$role == "player"),
    "Set TrackMan codes for every team" = nrow(teams) > 0 && all(teams$trackman_codes != ""),
    "Clear demo data" = nrow(load_demo_manifest()) == 0)
}

show_setup_checklist <- function() {
  !file.exists(TEAMS_FILE) || nrow(load_teams()) == 0 || nrow(load_schedule()) == 0 ||
    nrow(load_demo_manifest()) > 0
}

# ---- Demo data ----
# make_demo_data.R lists everything it creates in data/demo_manifest.csv, so
# clearing removes exactly that and nothing else.

load_demo_manifest <- function(path = DEMO_MANIFEST) read_chr_csv(path, c("kind", "value"))

add_to_demo_manifest <- function(kind, values, path = DEMO_MANIFEST) {
  m <- load_demo_manifest(path)
  m <- rbind(m, data.frame(kind = kind, value = as.character(values)))
  m <- m[!duplicated(m), , drop = FALSE]
  write_chr_csv(m, path, c("kind", "value"))
}

clear_demo_data <- function() {
  m <- load_demo_manifest()
  vals <- function(k) m$value[m$kind == k]
  done <- c()
  # TrackMan files
  tmf <- unique(c(file.path(TRACKMAN_DIR, vals("trackman")),
                  list.files(TRACKMAN_DIR, pattern = "^demo_.*\\.csv$", full.names = TRUE)))
  tmf <- tmf[file.exists(tmf)]
  if (length(tmf) > 0) file.remove(tmf)
  done["TrackMan files"] <- length(tmf)
  # Game folders, box scores and schedule rows
  games <- vals("game")
  n_dirs <- 0
  for (g in games) {
    d <- file.path(GAMES_DIR, basename(g))
    if (nzchar(g) && dir.exists(d)) {
      unlink(d, recursive = TRUE)
      n_dirs <- n_dirs + 1
    }
  }
  done["Game folders"] <- n_dirs
  boxf <- file.path(BOX_DIR, basename(vals("box")))
  boxf <- boxf[file.exists(boxf)]
  if (length(boxf) > 0) file.remove(boxf)
  done["Box score files"] <- length(boxf)
  s <- load_schedule()
  keep <- !s$game_id %in% games
  done["Schedule games"] <- sum(!keep)
  if (any(!keep)) {
    if (all(!keep)) file.remove(SCHEDULE_FILE) else save_schedule(s[keep, , drop = FALSE])
  }
  # Library rows and files
  idx <- load_index()
  lib <- idx$id %in% vals("library") | idx$uploaded_by == "demo"
  for (fn in idx$file[lib]) {
    p <- file.path(REPORTS_DIR, basename(fn))
    if (file.exists(p)) file.remove(p)
  }
  if (any(lib)) save_index(idx[!lib, , drop = FALSE])
  done["Library reports"] <- sum(lib)
  # Logins (never the owner)
  u <- load_users()
  drop_u <- tolower(u$username) %in% tolower(vals("login")) & !is_owner_name(u$username)
  if (any(drop_u)) save_users(u[!drop_u, , drop = FALSE])
  done["Logins"] <- sum(drop_u)
  # Teams, rosters, league schedule
  tids <- toupper(vals("team"))
  r <- load_rosters()
  dr <- toupper(r$team_id) %in% tids
  if (any(dr)) {
    if (all(dr)) file.remove(ROSTERS_FILE) else save_rosters(r[!dr, , drop = FALSE])
  }
  done["Roster rows"] <- sum(dr)
  l <- load_league()
  dl <- toupper(l$home_team) %in% tids & toupper(l$away_team) %in% tids
  if (any(dl)) {
    if (all(dl)) file.remove(LEAGUE_FILE) else save_league(l[!dl, , drop = FALSE])
  }
  done["League games"] <- sum(dl)
  t <- load_teams()
  dt <- toupper(t$team_id) %in% tids
  if (any(dt)) {
    if (all(dt)) file.remove(TEAMS_FILE) else save_teams(t[!dt, , drop = FALSE])
  }
  done["Teams"] <- sum(dt)
  if (file.exists(DEMO_MANIFEST)) file.remove(DEMO_MANIFEST)
  done
}
