# Login helpers and the login screen.

USER_COLS <- c("username", "name", "role", "hash", "tm_name")

load_users <- function(path = USERS_FILE) {
  if (!file.exists(path)) {
    return(data.frame(username = character(), name = character(), role = character(),
                      hash = character(), tm_name = character()))
  }
  u <- readr::read_csv(path, col_types = readr::cols(.default = "c"), na = character(),
                       progress = FALSE)
  u <- as.data.frame(u)
  for (col in USER_COLS) if (!col %in% names(u)) u[[col]] <- ""
  u$tm_name <- ifelse(is.na(u$tm_name) | trimws(u$tm_name) == "", u$name, u$tm_name)
  u[, USER_COLS]
}

save_users <- function(u, path = USERS_FILE) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  readr::write_csv(u[, USER_COLS], path, na = "")
}

is_owner_name <- function(username) {
  tolower(trimws(username %||% "")) == tolower(OWNER$username)
}

# Make sure the owner login exists (fresh laptop, or the hosting site).
ensure_owner <- function(path = USERS_FILE) {
  u <- load_users(path)
  if (!any(is_owner_name(u$username))) {
    u <- rbind(u, data.frame(username = OWNER$username, name = OWNER$name, role = "admin",
                             hash = OWNER$hash, tm_name = OWNER$name))
    save_users(u, path)
  }
  invisible(TRUE)
}

check_login <- function(username, password, path = USERS_FILE) {
  username <- trimws(username %||% "")
  if (username == "" || is.null(password) || password == "") return(NULL)
  u <- load_users(path)
  row <- u[tolower(u$username) == tolower(username), , drop = FALSE]
  if (nrow(row) == 0) return(NULL)
  row <- row[1, ]
  ok <- tryCatch(sodium::password_verify(row$hash, password), error = function(e) FALSE)
  if (!isTRUE(ok)) return(NULL)
  role <- if (is_owner_name(row$username)) "admin" else row$role
  list(username = row$username, name = row$name, role = role,
       tm_name = row$tm_name, slug = player_slug(row$tm_name))
}

login_ui <- function() {
  div(
    id = "login-overlay",
    div(
      class = "login-card",
      tags$img(src = "logo.png", alt = "Mustangs logo", class = "login-logo"),
      tags$h4(class = "login-title", APP_TITLE),
      textInput("login_user", "Username", width = "100%"),
      passwordInput("login_pass", "Password", width = "100%"),
      actionButton("login_btn", "Sign in", class = "btn-primary w-100"),
      uiOutput("login_error")
    ),
    tags$script(HTML(
      "$(document).on('keyup', '#login_pass', function(e) {
         if (e.key === 'Enter') {
           Shiny.setInputValue('login_user', $('#login_user').val());
           Shiny.setInputValue('login_pass', $('#login_pass').val());
           setTimeout(function() { $('#login_btn').click(); }, 50);
         }
       });"
    ))
  )
}
