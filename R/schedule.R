# Schedule loading and per-game report folders.
#
# reports/games/<game_id>/                  whole team sees it (box scores)
# reports/games/<game_id>/coaches/          coaches and admin only
# reports/games/<game_id>/players/<slug>/   that one player, plus coaches and admin

SCHEDULE_COLS <- c("game_id", "date", "time", "opponent", "home_away", "location", "result")

player_slug <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("[^a-z0-9]+", "_", x)
  gsub("^_+|_+$", "", x)
}

slug_to_name <- function(slug) {
  words <- strsplit(slug, "_", fixed = TRUE)[[1]]
  words <- words[words != ""]
  paste(paste0(toupper(substring(words, 1, 1)), substring(words, 2)), collapse = " ")
}

# game_id = YYYY-MM-DD_Opponent (non-alphanumerics stripped). A second game on
# the same date gets _G2, a third _G3. python/report_paths.py must match this.
make_game_ids <- function(date, opponent) {
  date <- format(as.Date(date), "%Y-%m-%d")
  base <- paste0(date, "_", gsub("[^A-Za-z0-9]+", "", opponent))
  n <- stats::ave(seq_along(date), date, FUN = seq_along)
  ifelse(n > 1, paste0(base, "_G", n), base)
}

normalize_home_away <- function(x) {
  x <- tolower(trimws(as.character(x)))
  ifelse(grepl("^(a|@|away|road)", x), "Away", "Home")
}

empty_schedule <- function() {
  data.frame(game_id = character(), date = as.Date(character()), time = character(),
             opponent = character(), home_away = character(), location = character(),
             result = character(), matchup = character(), game_num = integer())
}

load_schedule <- function(path = SCHEDULE_FILE) {
  if (!file.exists(path)) return(empty_schedule())
  s <- readr::read_csv(path, col_types = readr::cols(.default = "c"), na = character(),
                       progress = FALSE)
  s <- as.data.frame(s)
  if (nrow(s) == 0) return(empty_schedule())
  for (col in SCHEDULE_COLS) if (!col %in% names(s)) s[[col]] <- ""
  s[is.na(s)] <- ""
  s$date <- parse_tm_date(s$date)
  s <- s[!is.na(s$date), , drop = FALSE]
  s <- s[order(s$date, seq_len(nrow(s))), , drop = FALSE]
  s$home_away <- normalize_home_away(s$home_away)
  auto_id <- make_game_ids(s$date, s$opponent)
  s$game_id <- ifelse(trimws(s$game_id) == "", auto_id, trimws(s$game_id))
  s$game_num <- stats::ave(seq_len(nrow(s)), format(s$date), FUN = seq_along)
  s$matchup <- ifelse(s$home_away == "Home", paste("vs", s$opponent), paste("@", s$opponent))
  s$result <- trimws(s$result)
  rownames(s) <- NULL
  s[, c(SCHEDULE_COLS, "matchup", "game_num")]
}

save_schedule <- function(s, path = SCHEDULE_FILE) {
  s <- s[order(as.Date(s$date)), , drop = FALSE]
  s$date <- format(as.Date(s$date), "%Y-%m-%d")
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  readr::write_csv(s[, SCHEDULE_COLS], path, na = "")
}

game_dir <- function(game_id) file.path(GAMES_DIR, game_id)

# The file name decides the report type. Box first, so box_score_hitters.pdf is a
# box score; then ump, pitch, hit or bat.
classify_report <- function(name) {
  n <- tolower(basename(name))
  ifelse(grepl("box", n), "Box score",
  ifelse(grepl("ump", n), "Umpire report",
  ifelse(grepl("pitch", n), "Pitcher report",
  ifelse(grepl("hit|bat", n), "Hitter report", "Other"))))
}

list_plain_files <- function(dir) {
  if (!dir.exists(dir)) return(character())
  f <- list.files(dir, full.names = TRUE, no.. = TRUE)
  f <- f[!dir.exists(f)]
  f[!startsWith(basename(f), ".")]
}

empty_files <- function() {
  data.frame(path = character(), name = character(), type = character(),
             who = character(), coaches = logical())
}

# Files in one game folder that this user may see. Filtering happens here, on
# the server, so the page never receives a file the user can't see.
game_files <- function(game_id, user) {
  if (is.null(user) || is.null(game_id) || !nzchar(game_id)) return(empty_files())
  root <- game_dir(game_id)
  if (!dir.exists(root)) return(empty_files())
  parts <- list()
  add <- function(paths, who) {
    if (length(paths) > 0) {
      parts[[length(parts) + 1]] <<- data.frame(path = paths, name = basename(paths), who = who)
    }
  }
  add(list_plain_files(root), "Everyone")
  if (is_staff(user)) {
    add(list_plain_files(file.path(root, "coaches")), "Coaches only")
    pdirs <- list.dirs(file.path(root, "players"), recursive = FALSE)
    for (pd in pdirs) add(list_plain_files(pd), slug_to_name(basename(pd)))
  } else if (nzchar(user$slug %||% "")) {
    add(list_plain_files(file.path(root, "players", user$slug)), "Just you")
  }
  if (length(parts) == 0) return(empty_files())
  out <- do.call(rbind, parts)
  out$type <- classify_report(out$name)
  out$coaches <- out$who != "Everyone"
  out <- out[order(match(out$type, REPORT_TYPES), out$who != "Everyone", out$who, out$name), ,
             drop = FALSE]
  rownames(out) <- NULL
  out[, c("path", "name", "type", "who", "coaches")]
}

# Short label per game, like "Box, Pitch, Hit, Ump, +1".
report_status <- function(game_ids, user) {
  short <- c("Box score" = "Box", "Pitcher report" = "Pitch", "Hitter report" = "Hit",
             "Umpire report" = "Ump")
  vapply(game_ids, function(g) {
    f <- game_files(g, user)
    if (nrow(f) == 0) return("")
    known <- short[intersect(names(short), f$type)]
    other <- sum(f$type == "Other")
    paste(c(known, if (other > 0) paste0("+", other)), collapse = ", ")
  }, character(1), USE.NAMES = FALSE)
}

make_game_folders <- function(s) {
  for (g in s$game_id) dir.create(file.path(GAMES_DIR, g, "coaches"), recursive = TRUE,
                                  showWarnings = FALSE)
  invisible(file.path(GAMES_DIR, s$game_id))
}
