# Box scores I enter after each game: storage, checks, TrackMan prefill, the
# game-page view and the "Box scores" sub-tab of Add & manage.
#
# data/box/<game_id>_line.csv      line score, two rows (away, home)
# data/box/<game_id>_batting.csv   our hitters in batting order
# data/box/<game_id>_pitching.csv  our pitchers in order of appearance (IP stored as outs)
# data/box/<game_id>_info.csv      final_us, final_them, innings, notes, entered_by, entered_at
#
# These are the one source for season results, W-L and ERA.

BAT_STATS <- c("AB", "R", "H", "2B", "3B", "HR", "RBI", "BB", "K", "HBP", "SB", "CS", "SF", "SH")
BAT_COLS  <- c("order", "player", "pos", BAT_STATS)
PIT_STATS <- c("H", "R", "ER", "BB", "K", "HR", "HBP", "BF", "pitches", "strikes")
PIT_COLS  <- c("player", "IP", PIT_STATS, "decision")
INFO_COLS <- c("final_us", "final_them", "innings", "notes", "entered_by", "entered_at")
DECISIONS <- c("", "W", "L", "SV", "H", "BS")

box_path <- function(game_id, part) file.path(BOX_DIR, paste0(game_id, "_", part, ".csv"))
has_box <- function(game_id) file.exists(box_path(game_id, "info"))

box_stamp <- function() {
  f <- list.files(BOX_DIR, full.names = TRUE)
  if (length(f) == 0) return("none")
  paste(f, file.info(f)$mtime, collapse = "|")
}

# "5.2" -> 17 outs. Blank -> NA. A bad value (5.3, abc) -> NA with attr bad.
ip_to_outs <- function(x) {
  x <- trimws(as.character(x))
  out <- rep(NA_integer_, length(x))
  ok <- grepl("^[0-9]+(\\.[0-2])?$", x)
  whole <- suppressWarnings(as.integer(sub("\\..*$", "", x[ok])))
  part <- ifelse(grepl("\\.", x[ok]), suppressWarnings(as.integer(sub("^.*\\.", "", x[ok]))), 0L)
  out[ok] <- whole * 3L + part
  out
}
outs_to_ip <- function(outs) ifelse(is.na(outs), "", paste0(outs %/% 3, ".", outs %% 3))

num_or_na <- function(x) suppressWarnings(as.numeric(trimws(as.character(x))))

inning_cols <- function(line) grep("^inn[0-9]+$", names(line), value = TRUE)

empty_line <- function(away, home, n = 9) {
  l <- data.frame(team = c(away, home))
  for (i in seq_len(n)) l[[paste0("inn", i)]] <- ""
  l$R <- ""
  l$H <- ""
  l$E <- ""
  l
}
empty_bat <- function() {
  b <- data.frame(order = character(), player = character(), pos = character())
  for (s in BAT_STATS) b[[s]] <- numeric()
  b
}
empty_pit <- function() {
  p <- data.frame(player = character(), IP = character())
  for (s in PIT_STATS) p[[s]] <- numeric()
  p$decision <- character()
  p
}

# Runs per line-score row from its innings (non-numbers like "X" count as 0).
line_runs <- function(line) {
  ic <- inning_cols(line)
  vapply(seq_len(nrow(line)), function(i) {
    v <- num_or_na(unlist(line[i, ic]))
    sum(v, na.rm = TRUE)
  }, numeric(1))
}

# Read a box score. NULL when none is saved.
load_box <- function(game_id) {
  if (!has_box(game_id)) return(NULL)
  rd <- function(part) {
    p <- box_path(game_id, part)
    if (!file.exists(p)) return(data.frame())
    as.data.frame(readr::read_csv(p, col_types = readr::cols(.default = "c"), na = character(),
                                  progress = FALSE, show_col_types = FALSE))
  }
  line <- rd("line")
  if (nrow(line) == 0) line <- empty_line("Away", "Home")
  line[is.na(line)] <- ""
  bat <- rd("batting")
  b <- empty_bat()
  if (nrow(bat) > 0) {
    for (col in BAT_COLS) if (!col %in% names(bat)) bat[[col]] <- ""
    b <- data.frame(order = bat$order, player = bat$player, pos = bat$pos)
    for (s in BAT_STATS) b[[s]] <- num_or_na(bat[[s]])
  }
  pit <- rd("pitching")
  p <- empty_pit()
  if (nrow(pit) > 0) {
    for (col in c("player", "outs", PIT_STATS, "decision")) if (!col %in% names(pit)) pit[[col]] <- ""
    p <- data.frame(player = pit$player, IP = outs_to_ip(suppressWarnings(as.integer(pit$outs))))
    for (s in PIT_STATS) p[[s]] <- num_or_na(pit[[s]])
    p$decision <- pit$decision
  }
  info <- rd("info")
  for (col in INFO_COLS) if (!col %in% names(info)) info[[col]] <- if (nrow(info) == 0) character() else ""
  list(line = line, bat = b, pit = p, info = info)
}

# Final score and result text from a line score.
box_final <- function(line, we_home) {
  r <- line_runs(line)
  us <- if (we_home) r[2] else r[1]
  them <- if (we_home) r[1] else r[2]
  res <- if (us > them) "W" else if (us < them) "L" else "T"
  list(us = us, them = them, result = paste0(res, " ", us, "-", them))
}

save_box <- function(game_id, box, we_home, entered_by, notes = "") {
  dir.create(BOX_DIR, showWarnings = FALSE, recursive = TRUE)
  line <- box$line
  line$R <- line_runs(line)
  readr::write_csv(line, box_path(game_id, "line"), na = "")
  b <- box$bat
  readr::write_csv(b[, BAT_COLS, drop = FALSE], box_path(game_id, "batting"), na = "")
  p <- box$pit
  pout <- data.frame(player = p$player, outs = ip_to_outs(p$IP))
  for (s in PIT_STATS) pout[[s]] <- p[[s]]
  pout$decision <- p$decision
  readr::write_csv(pout, box_path(game_id, "pitching"), na = "")
  fin <- box_final(line, we_home)
  ic <- inning_cols(line)
  played <- sum(vapply(ic, function(cc) any(trimws(line[[cc]]) != ""), logical(1)))
  info <- data.frame(final_us = fin$us, final_them = fin$them, innings = played, notes = notes,
                     entered_by = entered_by, entered_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  readr::write_csv(info, box_path(game_id, "info"), na = "")
  fin
}

delete_box <- function(game_id) {
  f <- vapply(c("line", "batting", "pitching", "info"), function(p) box_path(game_id, p), character(1))
  f <- f[file.exists(f)]
  if (length(f) > 0) file.remove(f)
  invisible(f)
}

# Writes the result into schedule.csv and the league schedule.
apply_box_result <- function(game_id, result) {
  s <- load_schedule()
  i <- which(s$game_id == game_id)
  if (length(i) == 0) return(invisible(FALSE))
  s$result[i] <- result
  save_schedule(s)
  sync_league_score(s$date[i], s$opponent[i], s$home_away[i], result)
  invisible(TRUE)
}

# ---- Checks before saving ----
# level: "fail" blocks saving, "warn" doesn't.
box_checks <- function(line, bat, pit, we_home) {
  out <- list()
  add <- function(text, ok, level = "fail") {
    out[[length(out) + 1]] <<- data.frame(check = text, ok = isTRUE(ok), level = level)
  }
  s0 <- function(x) sum(x, na.rm = TRUE)
  runs <- line_runs(line)
  typed_r <- num_or_na(line$R)
  for (i in 1:2) {
    nm <- if (i == 1) "Away" else "Home"
    add(sprintf("%s line-score R equals its inning total (%d)", nm, runs[i]),
        is.na(typed_r[i]) || typed_r[i] == runs[i])
  }
  us_r <- if (we_home) runs[2] else runs[1]
  them_r <- if (we_home) runs[1] else runs[2]
  add(sprintf("Our batters' R add up to our runs (%d of %d)", s0(bat$R), us_r), s0(bat$R) == us_r)
  add(sprintf("Our pitchers' R add up to their runs (%d of %d)", s0(pit$R), them_r), s0(pit$R) == them_r)
  bad_er <- pit$player[!is.na(pit$ER) & !is.na(pit$R) & pit$ER > pit$R]
  bad_er <- c(bad_er, pit$player[!is.na(pit$ER) & is.na(pit$R) & pit$ER > 0])
  add(if (length(bad_er) == 0) "ER is no more than R for every pitcher"
      else paste("ER is more than R for:", paste(bad_er, collapse = ", ")), length(bad_er) == 0)
  xb <- rowSums(cbind(bat$`2B`, bat$`3B`, bat$HR), na.rm = TRUE)
  h <- ifelse(is.na(bat$H), 0, bat$H)
  ab <- ifelse(is.na(bat$AB), 0, bat$AB)
  bad_h <- bat$player[h > ab | xb > h]
  add(if (length(bad_h) == 0) "H is no more than AB, and 2B + 3B + HR no more than H, for every batter"
      else paste("Check H, AB and extra-base hits for:", paste(bad_h, collapse = ", ")), length(bad_h) == 0)
  our_row <- if (we_home) 2 else 1
  line_h <- num_or_na(line$H[our_row])
  add(sprintf("Our batters' H add up to our line-score H (%d of %s)", s0(bat$H),
              ifelse(is.na(line_h), "blank", line_h)),
      !is.na(line_h) && s0(bat$H) == line_h)
  dec <- toupper(trimws(pit$decision))
  nw <- sum(dec == "W")
  nl <- sum(dec == "L")
  nsv <- sum(dec == "SV")
  dec_ok <- nw <= 1 && nl <= 1 && !(nw == 1 && nl == 1)
  if (us_r > them_r) dec_ok <- dec_ok && nw == 1 && nl == 0
  if (us_r < them_r) dec_ok <- dec_ok && nl == 1 && nw == 0 && nsv == 0
  if (us_r == them_r) dec_ok <- dec_ok && nsv == 0
  dec_ok <- dec_ok && nsv <= 1
  add(if (us_r > them_r) "Decisions: we won, so exactly one W (SV allowed), no L"
      else if (us_r < them_r) "Decisions: we lost, so exactly one L, no W or SV"
      else "Decisions: at most one W or L, no SV", dec_ok)
  # Warning: our pitchers' outs vs the innings we pitched
  opp_row <- if (we_home) 1 else 2
  ic <- inning_cols(line)
  pitched <- sum(vapply(ic, function(cc) trimws(line[[cc]][opp_row]) != "", logical(1)))
  outs <- s0(ip_to_outs(pit$IP))
  add(sprintf("Our pitchers' IP (%s) matches the %d innings we pitched (warning only: rain-shortened and walk-off games end early)",
              outs_to_ip(outs), pitched), outs == 3 * pitched, "warn")
  do.call(rbind, out)
}

# ---- Prefill from TrackMan ----
# Fills only empty (NA or blank) cells. Returns list(box, filled = number of cells).
prefill_box <- function(box, d, we_home, codes = our_team_codes()) {
  filled <- 0
  if (is.null(d) || nrow(d) == 0) return(list(box = box, filled = 0))
  d <- add_flags(order_pitches(d))
  fill <- function(cur, new) {
    if (is.null(new) || is.na(new)) return(cur)
    if (is.na(cur) || identical(trimws(as.character(cur)), "")) {
      filled <<- filled + 1
      return(new)
    }
    cur
  }
  # Batters
  hb <- d[d$BatterTeam %in% codes, , drop = FALSE]
  if (nrow(hb) > 0) {
    hb$sac <- hb$bip & hb$PlayResult %in% "Sacrifice"
    who <- unique(hb$Batter)
    bat <- box$bat
    for (nm in who) {
      x <- hb[hb$Batter == nm, , drop = FALSE]
      pname <- roster_name_for(nm)
      v <- c(AB = sum(x$pa_end) - sum(x$is_bb) - sum(x$is_hbp) - sum(x$sac),
             H = sum(x$hit), `2B` = sum(x$bip & x$PlayResult %in% "Double"),
             `3B` = sum(x$bip & x$PlayResult %in% "Triple"),
             HR = sum(x$bip & x$PlayResult %in% "HomeRun"),
             BB = sum(x$is_bb), K = sum(x$is_k), HBP = sum(x$is_hbp))
      i <- match(tolower(pname), tolower(bat$player))
      if (is.na(i)) {
        row <- empty_bat()[NA_integer_, , drop = FALSE]
        row$order <- as.character(nrow(bat) + 1)
        row$player <- pname
        row$pos <- ""
        bat <- rbind(bat, row)
        i <- nrow(bat)
      }
      for (s in names(v)) bat[[s]][i] <- fill(bat[[s]][i], v[[s]])
    }
    box$bat <- bat
  }
  # Pitchers
  pp <- d[d$PitcherTeam %in% codes, , drop = FALSE]
  if (nrow(pp) > 0) {
    pp$outs_bip <- ifelse(!is.na(pp$OutsOnPlay), pp$OutsOnPlay,
                          as.numeric(pp$bip & pp$PlayResult %in% c("Out", "Sacrifice", "FieldersChoice")))
    pp$outs_pitch <- pp$outs_bip + as.numeric(pp$is_k & pp$outs_bip == 0)
    pit <- box$pit
    for (nm in unique(pp$Pitcher)) {
      x <- pp[pp$Pitcher == nm, , drop = FALSE]
      pname <- roster_name_for(nm)
      i <- match(tolower(pname), tolower(pit$player))
      if (is.na(i)) {
        row <- empty_pit()[NA_integer_, , drop = FALSE]
        row$player <- pname
        row$IP <- ""
        row$decision <- ""
        pit <- rbind(pit, row)
        i <- nrow(pit)
      }
      pit$IP[i] <- fill(pit$IP[i], outs_to_ip(sum(x$outs_pitch)))
      v <- c(H = sum(x$hit), BB = sum(x$is_bb), K = sum(x$is_k),
             HR = sum(x$bip & x$PlayResult %in% "HomeRun"), HBP = sum(x$is_hbp),
             BF = sum(x$pa_end), pitches = nrow(x), strikes = sum(x$strike))
      for (s in names(v)) pit[[s]][i] <- fill(pit[[s]][i], v[[s]])
    }
    box$pit <- pit
  }
  # Line score: runs per inning and team hits
  line <- box$line
  rs <- ifelse(is.na(d$RunsScored), 0, d$RunsScored)
  for (side in 1:2) {
    we_bat <- (side == 2) == we_home
    rows <- if (we_bat) d$BatterTeam %in% codes else !d$BatterTeam %in% codes
    if (!any(rows)) next
    inns <- sort(unique(d$Inning[rows]))
    for (inn in inns) {
      col <- paste0("inn", inn)
      if (!col %in% names(line)) {
        line[[col]] <- ""
        line <- line[, c("team", sort_inning_cols(c(inning_cols(line))), "R", "H", "E")]
      }
      line[[col]][side] <- fill(line[[col]][side], as.character(sum(rs[rows & d$Inning == inn])))
    }
    line$H[side] <- fill(line$H[side], as.character(sum(d$hit[rows])))
  }
  line$R <- as.character(line_runs(line))
  box$line <- line
  list(box = box, filled = filled)
}

sort_inning_cols <- function(cols) cols[order(as.integer(sub("inn", "", cols)))]

# TrackMan rows for a schedule game: same date; with several files that day,
# prefer one with the opponent's TrackMan codes, else use the game number.
tm_rows_for_game <- function(d, g, teams = load_teams()) {
  if (is.null(d) || nrow(d) == 0) return(NULL)
  x <- d[!is.na(d$GameDate) & d$GameDate == g$date, , drop = FALSE]
  if (nrow(x) == 0) return(NULL)
  keys <- sort(unique(x$GameKey))
  if (length(keys) > 1) {
    opp <- team_for_opponent(g$opponent, teams)
    if (!is.null(opp)) {
      cc <- split_codes(opp$trackman_codes)
      k2 <- unique(x$GameKey[x$HomeTeam %in% cc | x$AwayTeam %in% cc])
      if (length(k2) >= 1) keys <- sort(k2)
    }
  }
  key <- keys[min(g$game_num, length(keys))]
  x[x$GameKey == key, , drop = FALSE]
}

# ---- Season box data ----

# Every saved box score joined to the schedule: list(games, bat, pit).
all_box_data <- function(sched = load_schedule()) {
  ids <- sched$game_id[vapply(sched$game_id, has_box, logical(1))]
  games <- list()
  bats <- list()
  pits <- list()
  for (gid in ids) {
    b <- load_box(gid)
    g <- sched[sched$game_id == gid, , drop = FALSE][1, ]
    we_home <- g$home_away == "Home"
    fin <- box_final(b$line, we_home)
    res <- substr(fin$result, 1, 1)
    games[[gid]] <- data.frame(game_id = gid, date = g$date, opponent = g$opponent,
                               home_away = g$home_away, matchup = g$matchup,
                               us = fin$us, them = fin$them, res = res)
    if (nrow(b$bat) > 0) {
      x <- b$bat
      x$game_id <- gid
      x$date <- g$date
      x$opponent <- g$opponent
      x$home_away <- g$home_away
      x$matchup <- g$matchup
      x$res <- res
      x$score <- paste0(res, " ", fin$us, "-", fin$them)
      bats[[gid]] <- x
    }
    if (nrow(b$pit) > 0) {
      x <- b$pit
      x$outs <- ip_to_outs(x$IP)
      x$app <- seq_len(nrow(x))
      x$game_id <- gid
      x$date <- g$date
      x$opponent <- g$opponent
      x$home_away <- g$home_away
      x$matchup <- g$matchup
      x$res <- res
      x$score <- paste0(res, " ", fin$us, "-", fin$them)
      pits[[gid]] <- x
    }
  }
  bind <- function(l, empty) if (length(l) == 0) empty else do.call(rbind, unname(l))
  list(
    games = bind(games, data.frame(game_id = character(), date = as.Date(character()),
                                   opponent = character(), home_away = character(),
                                   matchup = character(), us = numeric(), them = numeric(),
                                   res = character())),
    bat = bind(bats, cbind(empty_bat(), data.frame(game_id = character(), date = as.Date(character()),
                                                   opponent = character(), home_away = character(),
                                                   matchup = character(), res = character(),
                                                   score = character()))),
    pit = bind(pits, cbind(empty_pit(), data.frame(outs = integer(), app = integer(),
                                                   game_id = character(), date = as.Date(character()),
                                                   opponent = character(), home_away = character(),
                                                   matchup = character(), res = character(),
                                                   score = character()))))
}

# ---- Game page view ----

last_name <- function(x) vapply(strsplit(trimws(x), "\\s+"), function(w) w[length(w)], character(1))

# total = TRUE marks the last row as a totals row (bold).
html_table <- function(df, class = "table table-sm box-table mb-0", total = FALSE) {
  n <- nrow(df)
  tags$div(class = "table-responsive",
    tags$table(class = class,
      tags$thead(tags$tr(lapply(names(df), tags$th))),
      tags$tbody(lapply(seq_len(n), function(i) {
        tags$tr(class = if (total && i == n) "total-row",
                lapply(df[i, , drop = TRUE], function(v) tags$td(ifelse(is.na(v), "", as.character(v)))))
      }))))
}

# Notes line: 2B, 3B, HR with names; SB, CS, HBP; W/L/SV with records after this game.
box_notes <- function(b, gid, season) {
  bat <- b$bat
  part <- function(label, col) {
    v <- bat[[col]]
    who <- bat$player[!is.na(v) & v > 0]
    n <- v[!is.na(v) & v > 0]
    if (length(who) == 0) return(NULL)
    paste0(label, ": ", paste(ifelse(n > 1, paste0(last_name(who), " ", n), last_name(who)), collapse = ", "))
  }
  notes <- c(part("2B", "2B"), part("3B", "3B"), part("HR", "HR"), part("SB", "SB"),
             part("CS", "CS"), part("HBP", "HBP"))
  pit <- b$pit
  g <- season$games
  this <- g[g$game_id == gid, , drop = FALSE]
  upto <- if (nrow(this) == 1) {
    g$game_id[g$date < this$date | (g$date == this$date & g$game_id <= gid)]
  } else gid
  sp <- season$pit[season$pit$game_id %in% upto, , drop = FALSE]
  dec <- toupper(trimws(pit$decision))
  for (d in c("W", "L", "SV")) {
    who <- pit$player[dec == d]
    for (w in who) {
      mine <- toupper(trimws(sp$decision[sp$player == w]))
      rec <- if (d == "SV") sum(mine == "SV") else paste0(sum(mine == "W"), "-", sum(mine == "L"))
      notes <- c(notes, paste0(d, ": ", last_name(w), " (", rec, ")"))
    }
  }
  if (length(b$info$notes) == 1 && nzchar(b$info$notes)) notes <- c(notes, b$info$notes)
  paste(notes, collapse = ". ")
}

# only: limit the batting and pitching lines to these player names.
box_view <- function(gid, season, only = NULL) {
  b <- load_box(gid)
  if (is.null(b)) return(p(class = "text-muted mb-0", "Box score not entered yet."))
  if (!is.null(only)) {
    b$bat <- b$bat[tolower(b$bat$player) %in% tolower(only), , drop = FALSE]
    b$pit <- b$pit[tolower(b$pit$player) %in% tolower(only), , drop = FALSE]
  }
  line <- b$line
  line$R <- line_runs(line)
  names(line)[names(line) == "team"] <- " "
  names(line) <- sub("^inn", "", names(line))
  bat <- b$bat
  names(bat) <- c("#", "Player", "Pos", BAT_STATS)
  tot_b <- as.list(c("", "Totals", "", colSums(b$bat[, BAT_STATS], na.rm = TRUE)))
  bat <- rbind(bat, setNames(tot_b, names(bat)))
  pit <- b$pit
  pit$decision <- ifelse(pit$decision == "", "", paste0("(", pit$decision, ")"))
  pit <- pit[, c("player", "decision", "IP", PIT_STATS)]
  names(pit) <- c("Pitcher", "", "IP", "H", "R", "ER", "BB", "K", "HR", "HBP", "BF", "P", "S")
  notes <- box_notes(b, gid, season)
  tagList(
    tags$h6(class = "fw-bold mt-1", "Line score"), html_table(line),
    tags$h6(class = "fw-bold mt-3", "Our batting"), html_table(bat, total = TRUE),
    tags$h6(class = "fw-bold mt-3", "Our pitching"), html_table(pit),
    if (nzchar(notes)) p(class = "small mt-3 mb-0", notes)
  )
}

# ---- Entry: Add & manage > Box scores ----

box_entry_panel <- function() {
  nav_panel(
    "Box scores",
    layout_columns(
      col_widths = breakpoints(sm = 12, lg = c(7, 5)),
      div(selectInput("b_game", "Game", choices = NULL, width = "100%")),
      uiOutput("b_missing")
    ),
    tags$h6(class = "fw-bold mt-2", "Line score"),
    p(class = "small-note", "Double-click a cell to type. R adds up the innings. Fill in H and E."),
    DTOutput("b_line", height = "auto"),
    actionButton("b_add_inn", "Add extra inning", icon = icon("plus"), class = "btn-outline-primary btn-sm mt-2"),
    tags$h6(class = "fw-bold mt-4", "Our batting"),
    div(class = "d-flex flex-wrap gap-2 align-items-end",
        div(style = "min-width:220px", selectizeInput("b_bat_pick", "Player", choices = NULL,
            options = list(create = TRUE, placeholder = "Pick or type a name"))),
        div(style = "width:90px", textInput("b_bat_order", "Order", placeholder = "1 or 3a")),
        div(style = "width:90px", textInput("b_bat_pos", "Pos", placeholder = "SS")),
        actionButton("b_bat_add", "Add batter", icon = icon("plus"), class = "btn-primary mb-3"),
        actionButton("b_copy_lineup", "Copy last game's lineup", icon = icon("copy"),
                     class = "btn-outline-primary mb-3")),
    DTOutput("b_bat", height = "auto"),
    div(class = "d-flex flex-wrap gap-2 mt-2",
        actionButton("b_bat_up", "Up", icon = icon("arrow-up"), class = "btn-outline-secondary btn-sm"),
        actionButton("b_bat_down", "Down", icon = icon("arrow-down"), class = "btn-outline-secondary btn-sm"),
        actionButton("b_bat_rm", "Remove selected", icon = icon("trash"), class = "btn-outline-danger btn-sm")),
    tags$h6(class = "fw-bold mt-4", "Our pitching"),
    p(class = "small-note", "In order of appearance (the first is the starter). Type IP like 5.2. Decision: W, L, SV, H or BS."),
    div(class = "d-flex flex-wrap gap-2 align-items-end",
        div(style = "min-width:220px", selectizeInput("b_pit_pick", "Pitcher", choices = NULL,
            options = list(create = TRUE, placeholder = "Pick or type a name"))),
        actionButton("b_pit_add", "Add pitcher", icon = icon("plus"), class = "btn-primary mb-3")),
    DTOutput("b_pit", height = "auto"),
    div(class = "d-flex flex-wrap gap-2 mt-2",
        actionButton("b_pit_up", "Up", icon = icon("arrow-up"), class = "btn-outline-secondary btn-sm"),
        actionButton("b_pit_down", "Down", icon = icon("arrow-down"), class = "btn-outline-secondary btn-sm"),
        actionButton("b_pit_rm", "Remove selected", icon = icon("trash"), class = "btn-outline-danger btn-sm")),
    textInput("b_notes", "Notes (optional)", placeholder = "e.g. Rain-shortened, 7 innings", width = "100%"),
    uiOutput("b_prefill_ui"),
    tags$h6(class = "fw-bold mt-3", "Checks"),
    uiOutput("b_checks"),
    div(class = "d-flex flex-wrap gap-2 mt-2",
        actionButton("b_save", "Save box score", icon = icon("floppy-disk"), class = "btn-primary"),
        actionButton("b_delete", "Delete box score", icon = icon("trash"), class = "btn-outline-danger")),
    tags$hr(),
    tags$h6(class = "fw-bold", "Bulk import (optional)"),
    p(class = "small-note", "Download a template, fill it in a spreadsheet, then upload it. It loads into the grid above, where the same checks run before you save."),
    layout_columns(
      col_widths = breakpoints(sm = 12, md = c(4, 4, 4)),
      div(downloadButton("b_tpl_line", "Line score template", class = "btn-outline-secondary btn-sm mb-2"),
          fileInput("b_imp_line", NULL, accept = ".csv")),
      div(downloadButton("b_tpl_bat", "Batting template", class = "btn-outline-secondary btn-sm mb-2"),
          fileInput("b_imp_bat", NULL, accept = ".csv")),
      div(downloadButton("b_tpl_pit", "Pitching template", class = "btn-outline-secondary btn-sm mb-2"),
          fileInput("b_imp_pit", NULL, accept = ".csv"))
    )
  )
}

box_entry_server <- function(input, output, session, user, schedule, sched_bump, box_bump, tm_raw) {
  staff <- reactive(is_staff(user()))
  grid <- reactiveValues(line = NULL, bat = empty_bat(), pit = empty_pit(), prefilled = FALSE,
                         bat_sel = NULL, pit_sel = NULL)

  played_games <- reactive({
    s <- schedule()
    s[s$result != "" | s$date < Sys.Date(), , drop = FALSE]
  })
  missing_box <- reactive({
    box_bump()
    p <- played_games()
    p[!vapply(p$game_id, has_box, logical(1)), , drop = FALSE]
  })

  observe({
    req(staff())
    s <- schedule()
    ch <- setNames(s$game_id, paste(format(s$date, "%b %d"), s$matchup))
    cur <- isolate(input$b_game)
    if (is.null(cur) || !cur %in% s$game_id) {
      m <- isolate(missing_box())
      cur <- if (nrow(m) > 0) utils::tail(m$game_id, 1) else {
        p <- isolate(played_games())
        if (nrow(p) > 0) utils::tail(p$game_id, 1) else s$game_id[1]
      }
    }
    updateSelectInput(session, "b_game", choices = ch, selected = cur)
  })

  output$b_missing <- renderUI({
    req(staff())
    m <- missing_box()
    if (nrow(m) == 0) return(p(class = "small-note mt-4", icon("check"), " Every played game has a box score."))
    div(class = "small-note mt-1",
        tags$strong(sprintf("%d played game%s missing a box score: ", nrow(m), if (nrow(m) == 1) "" else "s")),
        paste(paste(format(m$date, "%b %d"), m$matchup), collapse = ", "))
  })

  cur_game <- reactive({
    s <- schedule()
    req(input$b_game %in% s$game_id)
    s[s$game_id == input$b_game, , drop = FALSE][1, ]
  })
  we_home <- reactive(cur_game()$home_away == "Home")

  # Load the grid when the game changes.
  observeEvent(input$b_game, {
    req(staff())
    g <- cur_game()
    b <- load_box(g$game_id)
    us <- our_short_name()
    away <- if (g$home_away == "Home") g$opponent else us
    home <- if (g$home_away == "Home") us else g$opponent
    if (is.null(b)) {
      grid$line <- empty_line(away, home)
      grid$bat <- empty_bat()
      grid$pit <- empty_pit()
      updateTextInput(session, "b_notes", value = "")
    } else {
      grid$line <- b$line
      grid$bat <- b$bat
      grid$pit <- b$pit
      updateTextInput(session, "b_notes", value = if (length(b$info$notes) == 1) b$info$notes else "")
    }
    grid$prefilled <- FALSE
  })

  # Roster pickers
  observe({
    req(staff())
    r <- our_roster()
    hitters <- r$name
    pitchers <- r$name[grepl("P", toupper(r$position))]
    if (length(pitchers) == 0) pitchers <- r$name
    updateSelectizeInput(session, "b_bat_pick", choices = hitters, server = FALSE,
                         options = list(create = TRUE))
    updateSelectizeInput(session, "b_pit_pick", choices = pitchers, server = FALSE,
                         options = list(create = TRUE))
  })

  # ---- Line score grid ----
  output$b_line <- renderDT({
    req(staff(), grid$line)
    l <- grid$line
    l$R <- line_runs(l)
    shown <- l
    names(shown) <- c("Team", sub("^inn", "", inning_cols(l)), "R", "H", "E")
    ncol_l <- ncol(shown)
    datatable(shown, rownames = FALSE, selection = "none",
              editable = list(target = "cell", disable = list(columns = c(0, ncol_l - 3))),
              options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE))
  })
  observeEvent(input$b_line_cell_edit, {
    req(staff())
    e <- input$b_line_cell_edit
    l <- grid$line
    col <- names(l)[e$col + 1]
    req(e$row %in% 1:2, col != "team", col != "R")
    v <- trimws(as.character(e$value))
    if (v != "" && !grepl("^[0-9]+$", v) && toupper(v) != "X") {
      showNotification("Type a whole number (or X for an unplayed half-inning).", type = "warning")
      v <- ""
    }
    l[[col]][e$row] <- toupper(v)
    l$R <- as.character(line_runs(l))
    grid$line <- l
  })
  observeEvent(input$b_add_inn, {
    req(staff())
    l <- grid$line
    n <- length(inning_cols(l)) + 1
    l[[paste0("inn", n)]] <- ""
    grid$line <- l[, c("team", sort_inning_cols(inning_cols(l)), "R", "H", "E")]
  })

  # ---- Batting grid ----
  bat_shown <- function(b) {
    names(b) <- c("Order", "Player", "Pos", BAT_STATS)
    b
  }
  output$b_bat <- renderDT({
    req(staff())
    b <- grid$bat
    datatable(bat_shown(b), rownames = FALSE,
              selection = list(mode = "single", selected = isolate(grid$bat_sel)),
              editable = list(target = "cell"),
              options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE,
                             language = list(emptyTable = "No batters yet. Add them above or copy last game's lineup.")))
  })
  observeEvent(input$b_bat_rows_selected, grid$bat_sel <- input$b_bat_rows_selected, ignoreNULL = FALSE)
  observeEvent(input$b_bat_cell_edit, {
    req(staff())
    e <- input$b_bat_cell_edit
    b <- grid$bat
    req(e$row >= 1, e$row <= nrow(b))
    col <- BAT_COLS[e$col + 1]
    v <- trimws(as.character(e$value))
    if (col %in% BAT_STATS) {
      if (v != "" && !grepl("^[0-9]+$", v)) {
        showNotification("Type a whole number.", type = "warning")
        return()
      }
      b[[col]][e$row] <- if (v == "") NA_real_ else as.numeric(v)
    } else {
      b[[col]][e$row] <- v
      if (col == "player" && v != "" && !tolower(v) %in% tolower(our_roster()$name)) {
        showNotification(paste0("'", v, "' isn't on our roster. Saved anyway; check the spelling."),
                         type = "warning")
      }
    }
    grid$bat <- b
  })
  observeEvent(input$b_bat_add, {
    req(staff())
    nm <- trimws(input$b_bat_pick %||% "")
    if (nm == "") return(showNotification("Pick a player.", type = "warning"))
    b <- grid$bat
    row <- empty_bat()[NA_integer_, , drop = FALSE]
    ord <- trimws(input$b_bat_order %||% "")
    row$order <- if (ord == "") as.character(nrow(b) + 1) else ord
    row$player <- nm
    row$pos <- toupper(trimws(input$b_bat_pos %||% ""))
    grid$bat <- rbind(b, row)
    if (!tolower(nm) %in% tolower(our_roster()$name)) {
      showNotification(paste0("'", nm, "' isn't on our roster. Added anyway."), type = "warning")
    }
    updateTextInput(session, "b_bat_order", value = "")
    updateTextInput(session, "b_bat_pos", value = "")
  })
  move_row <- function(df, i, dir) {
    j <- i + dir
    if (length(i) != 1 || j < 1 || j > nrow(df)) return(list(df = df, sel = i))
    o <- seq_len(nrow(df))
    o[c(i, j)] <- o[c(j, i)]
    list(df = df[o, , drop = FALSE], sel = j)
  }
  observeEvent(input$b_bat_up, {
    req(staff())
    m <- move_row(grid$bat, grid$bat_sel, -1)
    grid$bat_sel <- m$sel
    grid$bat <- m$df
  })
  observeEvent(input$b_bat_down, {
    req(staff())
    m <- move_row(grid$bat, grid$bat_sel, 1)
    grid$bat_sel <- m$sel
    grid$bat <- m$df
  })
  observeEvent(input$b_bat_rm, {
    req(staff())
    i <- grid$bat_sel
    if (length(i) != 1) return(showNotification("Select a batter first.", type = "warning"))
    grid$bat_sel <- NULL
    grid$bat <- grid$bat[-i, , drop = FALSE]
  })
  observeEvent(input$b_copy_lineup, {
    req(staff())
    g <- cur_game()
    s <- schedule()
    prev <- s[s$date < g$date | (s$date == g$date & s$game_num < g$game_num), , drop = FALSE]
    prev <- prev[vapply(prev$game_id, has_box, logical(1)), , drop = FALSE]
    if (nrow(prev) == 0) return(showNotification("No earlier box score to copy from.", type = "warning"))
    b <- load_box(utils::tail(prev$game_id, 1))$bat
    if (nrow(b) == 0) return(showNotification("Last game's box score has no batters.", type = "warning"))
    for (st in BAT_STATS) b[[st]] <- NA_real_
    grid$bat <- b
    grid$bat_sel <- NULL
    showNotification(paste("Copied the lineup from", format(utils::tail(prev$date, 1), "%b %d")), type = "message")
  })

  # ---- Pitching grid ----
  output$b_pit <- renderDT({
    req(staff())
    p <- grid$pit
    names(p) <- c("Pitcher", "IP", "H", "R", "ER", "BB", "K", "HR", "HBP", "BF", "Pitches", "Strikes", "Decision")
    datatable(p, rownames = FALSE,
              selection = list(mode = "single", selected = isolate(grid$pit_sel)),
              editable = list(target = "cell"),
              options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE,
                             language = list(emptyTable = "No pitchers yet.")))
  })
  observeEvent(input$b_pit_rows_selected, grid$pit_sel <- input$b_pit_rows_selected, ignoreNULL = FALSE)
  observeEvent(input$b_pit_cell_edit, {
    req(staff())
    e <- input$b_pit_cell_edit
    p <- grid$pit
    req(e$row >= 1, e$row <= nrow(p))
    col <- PIT_COLS[e$col + 1]
    v <- trimws(as.character(e$value))
    if (col == "IP") {
      if (v != "" && is.na(ip_to_outs(v))) {
        showNotification("Type IP like 5, 5.1 or 5.2.", type = "warning")
        return()
      }
      p$IP[e$row] <- v
    } else if (col == "decision") {
      v <- toupper(v)
      if (!v %in% DECISIONS) {
        showNotification("Decision is blank, W, L, SV, H or BS.", type = "warning")
        return()
      }
      p$decision[e$row] <- v
    } else if (col == "player") {
      p$player[e$row] <- v
    } else {
      if (v != "" && !grepl("^[0-9]+$", v)) {
        showNotification("Type a whole number.", type = "warning")
        return()
      }
      p[[col]][e$row] <- if (v == "") NA_real_ else as.numeric(v)
    }
    grid$pit <- p
  })
  observeEvent(input$b_pit_add, {
    req(staff())
    nm <- trimws(input$b_pit_pick %||% "")
    if (nm == "") return(showNotification("Pick a pitcher.", type = "warning"))
    row <- empty_pit()[NA_integer_, , drop = FALSE]
    row$player <- nm
    row$IP <- ""
    row$decision <- ""
    grid$pit <- rbind(grid$pit, row)
  })
  observeEvent(input$b_pit_up, {
    req(staff())
    m <- move_row(grid$pit, grid$pit_sel, -1)
    grid$pit_sel <- m$sel
    grid$pit <- m$df
  })
  observeEvent(input$b_pit_down, {
    req(staff())
    m <- move_row(grid$pit, grid$pit_sel, 1)
    grid$pit_sel <- m$sel
    grid$pit <- m$df
  })
  observeEvent(input$b_pit_rm, {
    req(staff())
    i <- grid$pit_sel
    if (length(i) != 1) return(showNotification("Select a pitcher first.", type = "warning"))
    grid$pit_sel <- NULL
    grid$pit <- grid$pit[-i, , drop = FALSE]
  })

  # ---- Prefill from TrackMan ----
  game_tm <- reactive({
    tm_rows_for_game(tm_raw(), cur_game())
  })
  output$b_prefill_ui <- renderUI({
    req(staff())
    d <- game_tm()
    tagList(
      if (!is.null(d) && nrow(d) > 0)
        actionButton("b_prefill", "Prefill from TrackMan", icon = icon("wand-magic-sparkles"),
                     class = "btn-outline-primary btn-sm mt-2"),
      if (isTRUE(grid$prefilled))
        div(class = "alert alert-warning py-2 mt-2 mb-0",
            "Prefilled from TrackMan, check against the official box score.")
    )
  })
  observeEvent(input$b_prefill, {
    req(staff())
    d <- game_tm()
    req(d)
    res <- prefill_box(list(line = grid$line, bat = grid$bat, pit = grid$pit), d, we_home())
    grid$line <- res$box$line
    grid$bat <- res$box$bat
    grid$pit <- res$box$pit
    grid$prefilled <- TRUE
    showNotification(sprintf("Filled %d empty cells from TrackMan.", res$filled), type = "message")
  })

  # ---- Checks, save, delete ----
  checks <- reactive({
    req(staff(), grid$line)
    box_checks(grid$line, grid$bat, grid$pit, we_home())
  })
  output$b_checks <- renderUI({
    ch <- checks()
    tags$ul(class = "list-unstyled mb-0 box-checks",
      lapply(seq_len(nrow(ch)), function(i) {
        cls <- if (ch$ok[i]) "text-success" else if (ch$level[i] == "warn") "text-warning" else "text-danger"
        ic <- if (ch$ok[i]) "circle-check" else if (ch$level[i] == "warn") "triangle-exclamation" else "circle-xmark"
        tags$li(class = cls, icon(ic), " ", ch$check[i])
      }))
  })

  observeEvent(input$b_save, {
    req(staff())
    g <- cur_game()
    ch <- checks()
    bad <- ch[!ch$ok & ch$level == "fail", , drop = FALSE]
    if (nrow(bad) > 0) {
      return(showNotification(paste("Fix the red checks first:", paste(bad$check, collapse = "; ")),
                              type = "error", duration = 10))
    }
    b <- list(line = grid$line, bat = grid$bat, pit = grid$pit)
    b$bat$player <- trimws(b$bat$player)
    b$pit$player <- trimws(b$pit$player)
    if (any(b$bat$player == "") || any(b$pit$player == "")) {
      return(showNotification("Every row needs a player name.", type = "error"))
    }
    fin <- save_box(g$game_id, b, we_home(), user()$username, trimws(input$b_notes %||% ""))
    apply_box_result(g$game_id, fin$result)
    grid$prefilled <- FALSE
    box_bump(box_bump() + 1)
    sched_bump(sched_bump() + 1)
    showNotification(paste("Box score saved:", g$matchup, fin$result), type = "message")
  })

  observeEvent(input$b_delete, {
    req(staff())
    g <- cur_game()
    if (!has_box(g$game_id)) return(showNotification("This game has no saved box score.", type = "warning"))
    showModal(confirm_modal(paste0("Delete the box score for ", format(g$date, "%b %d"), " ", g$matchup,
                                   "? The schedule result is cleared too."), "b_delete_ok"))
  })
  observeEvent(input$b_delete_ok, {
    req(staff())
    g <- cur_game()
    delete_box(g$game_id)
    apply_box_result(g$game_id, "")
    removeModal()
    box_bump(box_bump() + 1)
    sched_bump(sched_bump() + 1)
    showNotification("Box score deleted.", type = "message")
  })

  # ---- Bulk import ----
  output$b_tpl_line <- downloadHandler(
    filename = function() "box_line_template.csv",
    content = function(file) {
      req(staff())
      l <- empty_line("Away team", "Home team")
      l[1, c("inn1", "inn2", "inn3")] <- c("0", "1", "0")
      l$R <- ""
      readr::write_csv(l, file, na = "")
    })
  output$b_tpl_bat <- downloadHandler(
    filename = function() "box_batting_template.csv",
    content = function(file) {
      req(staff())
      t <- data.frame(order = "1", player = "Jace Hollis", pos = "CF", AB = 4, R = 1, H = 2, `2B` = 1,
                      `3B` = 0, HR = 0, RBI = 1, BB = 0, K = 1, HBP = 0, SB = 1, CS = 0, SF = 0, SH = 0,
                      check.names = FALSE)
      readr::write_csv(t, file, na = "")
    })
  output$b_tpl_pit <- downloadHandler(
    filename = function() "box_pitching_template.csv",
    content = function(file) {
      req(staff())
      t <- data.frame(player = "Eli Carver", IP = "6.0", H = 5, R = 2, ER = 1, BB = 1, K = 7, HR = 0,
                      HBP = 0, BF = 25, pitches = 92, strikes = 60, decision = "W")
      readr::write_csv(t, file, na = "")
    })

  read_upload <- function(f) {
    tryCatch(as.data.frame(readr::read_csv(f$datapath[1], col_types = readr::cols(.default = "c"),
                                           na = character(), progress = FALSE, show_col_types = FALSE)),
             error = function(e) NULL)
  }
  observeEvent(input$b_imp_line, {
    req(staff())
    d <- read_upload(input$b_imp_line)
    if (is.null(d) || nrow(d) != 2 || !"team" %in% names(d) || length(inning_cols(d)) == 0) {
      return(showNotification("Line score CSV needs 2 rows (away, home) and columns team, inn1, inn2, ... H, E.",
                              type = "error", duration = 10))
    }
    for (col in c("R", "H", "E")) if (!col %in% names(d)) d[[col]] <- ""
    ic <- sort_inning_cols(inning_cols(d))
    bad <- unlist(lapply(ic, function(cc) which(!grepl("^([0-9]+|X|x)?$", trimws(d[[cc]])))))
    if (length(bad) > 0) return(showNotification("Innings must be whole numbers (or X).", type = "error"))
    grid$line <- d[, c("team", ic, "R", "H", "E")]
    showNotification("Line score loaded. Check it, then save.", type = "message")
  })
  observeEvent(input$b_imp_bat, {
    req(staff())
    d <- read_upload(input$b_imp_bat)
    miss <- if (is.null(d)) "the file" else setdiff(c("player", BAT_STATS), names(d))
    if (length(miss) > 0) {
      return(showNotification(paste("Batting CSV is missing:", paste(miss, collapse = ", ")), type = "error",
                              duration = 10))
    }
    if (!"order" %in% names(d)) d$order <- as.character(seq_len(nrow(d)))
    if (!"pos" %in% names(d)) d$pos <- ""
    b <- data.frame(order = d$order, player = trimws(d$player), pos = d$pos)
    bad <- character()
    for (s in BAT_STATS) {
      v <- trimws(d[[s]])
      if (any(v != "" & !grepl("^[0-9]+$", v))) bad <- c(bad, s)
      b[[s]] <- num_or_na(v)
    }
    if (length(bad) > 0) return(showNotification(paste("Not whole numbers in:", paste(bad, collapse = ", ")),
                                                 type = "error"))
    grid$bat <- b
    unknown <- setdiff(b$player, our_roster()$name)
    if (length(unknown) > 0) showNotification(paste("Not on the roster:", paste(unknown, collapse = ", ")),
                                              type = "warning", duration = 10)
    showNotification("Batting loaded. Check it, then save.", type = "message")
  })
  observeEvent(input$b_imp_pit, {
    req(staff())
    d <- read_upload(input$b_imp_pit)
    miss <- if (is.null(d)) "the file" else setdiff(c("player", "IP", PIT_STATS), names(d))
    if (length(miss) > 0) {
      return(showNotification(paste("Pitching CSV is missing:", paste(miss, collapse = ", ")), type = "error",
                              duration = 10))
    }
    if (!"decision" %in% names(d)) d$decision <- ""
    if (any(trimws(d$IP) != "" & is.na(ip_to_outs(d$IP)))) {
      return(showNotification("IP must look like 5, 5.1 or 5.2.", type = "error"))
    }
    if (any(!toupper(trimws(d$decision)) %in% DECISIONS)) {
      return(showNotification("Decision must be blank, W, L, SV, H or BS.", type = "error"))
    }
    p <- data.frame(player = trimws(d$player), IP = trimws(d$IP))
    for (s in PIT_STATS) p[[s]] <- num_or_na(d[[s]])
    p$decision <- toupper(trimws(d$decision))
    grid$pit <- p
    showNotification("Pitching loaded. Check it, then save.", type = "message")
  })
}
