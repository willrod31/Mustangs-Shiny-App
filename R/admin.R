# Roles and the helpers behind the "Add & manage" tab.

is_staff <- function(u) !is.null(u) && isTRUE(u$role %in% c("coach", "admin"))
is_admin <- function(u) !is.null(u) && isTRUE(u$role == "admin")

# TRUE when running on the hosting site rather than a laptop.
on_server <- function() Sys.getenv("R_CONFIG_ACTIVE") %in% c("shinyapps", "rsconnect")

TYPE_FILE_STEM <- c("Box score" = "box_score", "Pitcher report" = "pitcher_report",
                    "Hitter report" = "hitter_report", "Umpire report" = "umpire_report")

# Folder for an audience: "team", "coaches", or a player's name.
# Built in steps (file.path(dir, if (x) "coaches") gives character(0) when x is FALSE).
audience_dir <- function(game_id, audience) {
  dir <- game_dir(game_id)
  if (identical(audience, "coaches")) {
    dir <- file.path(dir, "coaches")
  } else if (!identical(audience, "team")) {
    dir <- file.path(dir, "players", player_slug(audience))
  }
  dir
}

remove_type <- function(dir, type) {
  f <- list_plain_files(dir)
  old <- f[classify_report(basename(f)) == type]
  if (length(old) > 0) file.remove(old)
  invisible(old)
}

# Name for an "Other" file that won't be mistaken for another report type.
other_file_name <- function(orig_name) {
  nm <- sanitize_name(orig_name)
  if (classify_report(nm) != "Other") {
    nm <- paste0("file_", gsub("box|ump|pitch|hit|bat", "x", nm, ignore.case = TRUE))
  }
  nm
}

post_game_file <- function(game_id, type, audience, src_path, orig_name) {
  stopifnot(type %in% REPORT_TYPES)
  dir <- audience_dir(game_id, audience)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  if (type == "Other") {
    dest <- file.path(dir, other_file_name(orig_name))
  } else {
    ext <- tolower(tools::file_ext(orig_name))
    if (ext == "") ext <- "pdf"
    if (audience %in% c("team", "coaches")) {
      # one team-wide copy: clear this type from both the root and coaches/
      remove_type(game_dir(game_id), type)
      remove_type(file.path(game_dir(game_id), "coaches"), type)
    } else {
      remove_type(dir, type)
    }
    dest <- file.path(dir, paste0(TYPE_FILE_STEM[[type]], ".", ext))
  }
  ok <- file.copy(src_path, dest, overwrite = TRUE)
  if (!ok) stop("Could not save the file.")
  dest
}

# Checks a TrackMan CSV header. Returns the missing required columns.
trackman_missing_cols <- function(path) {
  hdr <- tryCatch(names(readr::read_csv(path, n_max = 0, col_types = readr::cols(.default = "c"),
                                        progress = FALSE)),
                  error = function(e) character())
  setdiff(TM_REQUIRED, hdr)
}

valid_username <- function(x) grepl("^[A-Za-z0-9._-]+$", x)
