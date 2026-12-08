# Add or remove logins. Run from the app folder:
#   source("scripts/add_user.R")
#   add_user("jhollis", "Jace Hollis", "player", "a-strong-password", tm_name = "Hollis, Jace")
#   add_roster("roster.csv")   # columns: username,name,role,password (tm_name optional)
#   remove_user("jhollis")
#
# Roles: admin, coach, player. Passwords are stored only as sodium hashes.
# The owner login (willrod31) is created automatically when the app starts, so
# it never needs a line here. Never commit roster.csv or data/users.csv.

for (f in list.files("R", full.names = TRUE, pattern = "\\.R$")) source(f)

add_user <- function(username, name, role = c("player", "coach", "admin"), password, tm_name = name) {
  role <- match.arg(role)
  stopifnot(valid_username(username), nchar(password) >= 6)
  if (is_owner_name(username)) stop("The owner login is managed in the app (Add & manage > Logins).")
  if (is.na(tm_name) || trimws(tm_name) == "") tm_name <- name
  u <- load_users()
  u <- u[tolower(u$username) != tolower(username), , drop = FALSE]
  u <- rbind(u, data.frame(username = username, name = name, role = role,
                           hash = sodium::password_store(password), tm_name = tm_name))
  save_users(u)
  message("Saved login: ", username, " (", role, ")")
  invisible(TRUE)
}

add_roster <- function(csv_path) {
  r <- readr::read_csv(csv_path, col_types = readr::cols(.default = "c"), na = character())
  if (!"tm_name" %in% names(r)) r$tm_name <- r$name
  for (i in seq_len(nrow(r))) {
    add_user(r$username[i], r$name[i], r$role[i], r$password[i], tm_name = r$tm_name[i])
  }
  invisible(nrow(r))
}

remove_user <- function(username) {
  if (is_owner_name(username)) stop("The owner login can't be removed.")
  u <- load_users()
  save_users(u[tolower(u$username) != tolower(username), , drop = FALSE])
  message("Removed login: ", username)
  invisible(TRUE)
}
