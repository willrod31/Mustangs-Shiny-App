# TrackMan loading, the game list, the scouting library index and file helpers.

TM_NUMERIC <- c("RelSpeed", "SpinRate", "InducedVertBreak", "HorzBreak", "RelHeight",
                "RelSide", "Extension", "PlateLocHeight", "PlateLocSide", "ExitSpeed",
                "Angle", "Distance", "Bearing", "Inning", "Balls", "Strikes", "PitchNo",
                "OutsOnPlay", "RunsScored")

TM_REQUIRED <- c("Date", "Pitcher", "PitcherTeam", "Batter", "BatterTeam", "PitchCall",
                 "RelSpeed", "PlateLocSide", "PlateLocHeight")

# Columns the app reads; any that a file lacks are added as NA.
TM_CHAR <- c("Date", "Pitcher", "PitcherTeam", "PitcherThrows", "Batter", "BatterTeam",
             "BatterSide", "HomeTeam", "AwayTeam", "TaggedPitchType", "AutoPitchType",
             "PitchCall", "KorBB", "PlayResult", "HitType", "TaggedHitType")

parse_tm_date <- function(x) {
  x <- trimws(as.character(x))
  out <- as.Date(x, format = "%Y-%m-%d")
  for (fmt in c("%m/%d/%Y", "%m/%d/%y")) {
    miss <- is.na(out) & !is.na(x)
    if (!any(miss)) break
    # %m/%d/%Y would read "6/4/27" as year 27, so only accept 4-digit years for it
    if (fmt == "%m/%d/%Y") miss <- miss & grepl("/\\d{4}$", x)
    out[miss] <- as.Date(x[miss], format = fmt)
  }
  out
}

trackman_files <- function(dir = TRACKMAN_DIR) {
  list.files(dir, pattern = "\\.csv$", full.names = TRUE, ignore.case = TRUE)
}

trackman_stamp <- function(dir = TRACKMAN_DIR) {
  f <- trackman_files(dir)
  if (length(f) == 0) return("none")
  paste(f, file.info(f)$mtime, file.info(f)$size, collapse = "|")
}

read_trackman_file <- function(f) {
  d <- tryCatch(
    readr::read_csv(f, col_types = readr::cols(.default = "c"), progress = FALSE,
                    show_col_types = FALSE),
    error = function(e) NULL)
  if (is.null(d) || nrow(d) == 0) return(NULL)
  d <- as.data.frame(d)
  for (col in c(TM_CHAR, TM_NUMERIC)) if (!col %in% names(d)) d[[col]] <- NA_character_
  d$SourceFile <- basename(f)
  d
}

load_trackman <- function(dir = TRACKMAN_DIR) {
  files <- trackman_files(dir)
  if (length(files) == 0) return(NULL)
  parts <- lapply(files, read_trackman_file)
  parts <- parts[!vapply(parts, is.null, logical(1))]
  if (length(parts) == 0) return(NULL)
  keep <- unique(c(TM_CHAR, TM_NUMERIC, "SourceFile"))
  d <- dplyr::bind_rows(lapply(parts, function(p) p[, keep]))
  for (col in TM_NUMERIC) d[[col]] <- suppressWarnings(as.numeric(d[[col]]))
  d$GameDate <- parse_tm_date(d$Date)
  d$GameKey <- paste(format(d$GameDate, "%Y-%m-%d"), d$AwayTeam, "at", d$HomeTeam,
                     sub("\\.csv$", "", d$SourceFile, ignore.case = TRUE))
  bad <- is.na(d$TaggedPitchType) | trimws(d$TaggedPitchType) %in% c("", "Undefined")
  d$PitchType <- ifelse(bad, d$AutoPitchType, d$TaggedPitchType)
  d$PitchType[is.na(d$PitchType) | trimws(d$PitchType) == ""] <- "Undefined"
  d$Opp <- ifelse(d$HomeTeam %in% our_team_codes(), paste("vs", d$AwayTeam), paste("@", d$HomeTeam))
  d
}

# One row per game, newest first.
game_list <- function(d) {
  if (is.null(d) || nrow(d) == 0) {
    return(data.frame(GameKey = character(), date = as.Date(character()), home = character(),
                      away = character(), opponent = character(), label = character()))
  }
  d |>
    dplyr::distinct(GameKey, GameDate, HomeTeam, AwayTeam, SourceFile) |>
    dplyr::mutate(
      home = HomeTeam, away = AwayTeam, date = GameDate,
      is_home = HomeTeam %in% our_team_codes(),
      opponent = ifelse(is_home, AwayTeam, HomeTeam),
      label = paste0(format(GameDate, "%b %d"), "  ", ifelse(is_home, "vs ", "@ "), opponent)
    ) |>
    dplyr::arrange(dplyr::desc(date), SourceFile) |>
    dplyr::select(GameKey, date, home, away, opponent, label) |>
    as.data.frame()
}

# ---- Scouting library index ----

INDEX_COLS <- c("id", "title", "category", "opponent", "player", "date", "visibility",
                "file", "notes", "uploaded_by", "uploaded_at")

load_index <- function(path = REPORTS_IDX) {
  if (!file.exists(path)) {
    out <- as.data.frame(setNames(replicate(length(INDEX_COLS), character(), simplify = FALSE),
                                  INDEX_COLS))
    return(out)
  }
  idx <- readr::read_csv(path, col_types = readr::cols(.default = "c"), na = character(),
                         progress = FALSE)
  idx <- as.data.frame(idx)
  for (col in INDEX_COLS) if (!col %in% names(idx)) idx[[col]] <- ""
  idx[, INDEX_COLS]
}

save_index <- function(idx, path = REPORTS_IDX) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  readr::write_csv(idx[, INDEX_COLS], path, na = "")
}

# Library rows this user may see. Staff see all. Players see Team rows with no
# player named, or naming them.
visible_reports <- function(idx, user) {
  if (is.null(user) || nrow(idx) == 0) return(idx[0, , drop = FALSE])
  if (is_staff(user)) return(idx)
  pl <- trimws(idx$player)
  mine <- pl == "" | player_slug(pl) == user$slug |
    tolower(pl) == tolower(trimws(user$name))
  idx[idx$visibility == "Team" & mine, , drop = FALSE]
}

sanitize_name <- function(x) {
  x <- basename(x)
  x <- gsub("[^A-Za-z0-9._-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^[_.]+", "", x)
  if (x == "") "file" else x
}

new_id <- function() format(Sys.time(), "%Y%m%d%H%M%OS3") |> gsub(pattern = "\\.", replacement = "")

mime_for <- function(path) {
  ext <- tolower(tools::file_ext(path))
  switch(ext,
    pdf  = "application/pdf",
    png  = "image/png",
    jpg  = "image/jpeg",
    jpeg = "image/jpeg",
    html = "text/html",
    htm  = "text/html",
    txt  = "text/plain",
    csv  = "text/csv",
    xlsx = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
    docx = "application/vnd.openxmlformats-officedocument.wordprocessingml.document",
    "application/octet-stream")
}

preview_kind <- function(path) {
  ext <- tolower(tools::file_ext(path))
  if (ext %in% c("pdf", "html", "htm", "txt")) "iframe"
  else if (ext %in% c("png", "jpg", "jpeg")) "img"
  else "none"
}

# Escape text placed inside hand-built HTML (base R, so no extra package).
html_escape <- function(x) {
  x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  gsub("'", "&#39;", x, fixed = TRUE)
}
