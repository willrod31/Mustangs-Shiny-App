# Mustangs Report Hub: a private report site for the Martinsville Mustangs.
# Run locally with shiny::runApp(). Deploy with source("deploy.R").

library(shiny)
library(bslib)
library(dplyr)
library(ggplot2)
library(DT)
library(readr)
library(sodium)

for (f in list.files("R", full.names = TRUE, pattern = "\\.R$")) source(f, local = TRUE)

ensure_owner()

# ---- Styles (team colors come from BRAND in R/config.R) ----
# Built with sprintf(), so every literal percent sign is written %%.
APP_CSS <- sprintf("
:root { --navy: %s; --black: %s; --silver: %s; --steel: %s; --light: %s;
  --border: %s; --rule: %s; --danger: %s; --navy-rgb: %s; --navy-lite-rgb: %s; --navy-dark-rgb: %s; }
body { background: var(--light); }

/* Top bar */
.navbar { border-bottom: 4px solid var(--silver); }
.brand-badge { background: #fff; border-radius: 8px; padding: 2px 6px; display: inline-flex;
  align-items: center; margin-right: .55rem; }
.brand-badge img { height: 34px; width: auto; }
.brand-name { color: #fff; font-weight: 700; }
.navbar .navbar-nav > .nav-item > .nav-link,
.navbar .navbar-nav > li > a.nav-link { color: rgba(255,255,255,.85) !important; }
.navbar .navbar-nav > .nav-item > .nav-link:hover,
.navbar .navbar-nav > .nav-item > .nav-link.active,
.navbar .navbar-nav > .nav-item.show > .nav-link,
.navbar .navbar-nav > .nav-item > .nav-link.show { color: #fff !important; box-shadow: inset 0 -3px 0 var(--silver); }
.navbar .dropdown-menu a, .navbar .dropdown-menu .dropdown-item { color: var(--black) !important; box-shadow: none !important; }
.navbar .dropdown-menu .dropdown-item.active, .navbar .dropdown-menu .dropdown-item:active { background: var(--navy); color: #fff !important; }
.account-badge { display: block; padding: .35rem 1rem; font-weight: 700; color: var(--navy); white-space: nowrap; }
/* phone menu button: white on navy (bslib 0.6 uses the Bootstrap 3 style toggle) */
.navbar-toggle, .navbar-toggler { border: 1px solid rgba(255,255,255,.45) !important; background: transparent !important;
  border-radius: 6px; padding: 9px 10px; margin-left: auto; flex: 0 0 auto; align-self: center; height: auto; }
.navbar-toggle { display: inline-flex; flex-direction: column; justify-content: center; gap: 4px; }
.navbar-toggle .icon-bar { display: block; width: 22px !important; height: 2px !important; border-radius: 1px; background-color: #fff !important; }
.navbar-toggler-icon { filter: invert(1); }
@media (max-width: 991.98px) {
  .navbar-header { display: flex; align-items: center; width: 100%%; min-width: 0; }
  .navbar-header .navbar-brand { min-width: 0; overflow: hidden; margin-right: .5rem; }
  .navbar-header .brand-name { white-space: nowrap; overflow: hidden; text-overflow: ellipsis; font-size: 1.05rem; }
}
@media (min-width: 992px) {
  .navbar .navbar-nav .nav-link { padding-left: .55rem !important; padding-right: .55rem !important; font-size: .93rem; }
}
@media (min-width: 992px) and (max-width: 1399.98px) { .brand-name { display: none; } }

/* Login */
#login-overlay { position: fixed; inset: 0; z-index: 2000; display: flex; align-items: center;
  justify-content: center; padding: 1rem;
  background: radial-gradient(circle at 50%% 30%%, rgba(var(--navy-lite-rgb),.85) 0, rgba(var(--navy-rgb),.85) 55%%, rgba(var(--navy-dark-rgb),.88) 100%%),
              url('field.jpg') center / cover no-repeat, var(--navy); }
.login-card { background: #fff; border-radius: 12px; padding: 1.75rem; width: 100%%; max-width: 380px;
  border-top: 6px solid var(--silver); box-shadow: 0 10px 40px rgba(0,0,0,.35); }
.login-logo { display: block; width: 170px; max-width: 60%%; margin: 0 auto .75rem; }
.login-title { color: var(--navy); font-weight: 700; text-align: center; margin-bottom: 1rem; }
.login-error { color: var(--danger); margin-top: .75rem; text-align: center; }

/* Home banner */
.home-banner { position: relative; height: 220px; border-radius: 12px; overflow: hidden; margin: 1rem 0;
  background: url('field.jpg') center / cover no-repeat; color: #fff; }
.home-banner::before { content: ''; position: absolute; inset: 0; background: rgba(var(--navy-rgb),.6); }
.home-banner .inner { position: relative; height: 100%%; display: flex; align-items: center; gap: 1rem; padding: 1.25rem; }
.home-banner .brand-badge img { height: 64px; }
.home-banner h3 { font-weight: 700; margin: 0; color: #fff; }
.home-banner .sub { opacity: .95; }
@media (max-width: 767.98px) { .home-banner { height: 140px; } .home-banner .brand-badge img { height: 40px; }
  .home-banner .inner { padding: .75rem; gap: .75rem; }
  .home-banner h3 { font-size: 1.15rem; } .home-banner .sub { font-size: .8rem; line-height: 1.25; }
  .home-banner .sub.small { display: none; } }

/* Cards, tables, tabs */
.card-header { background: #fff; color: var(--navy); font-weight: 700; border-bottom: 2px solid var(--silver); }
table.dataTable thead th { color: var(--navy); }
table.dataTable tbody tr.selected > * { box-shadow: inset 0 0 0 9999px rgba(var(--navy-rgb),.85) !important; color: #fff !important; }
table.dataTable tbody tr.selected a { color: #fff !important; }
.datatables.html-widget { height: auto !important; }
.datatables.html-fill-item, .shiny-plot-output.html-fill-item { flex: 0 0 auto !important; }
.nav-pills .nav-link.active { background: var(--navy); }
.nav-pills .nav-link { color: var(--navy); }
.nav-underline .nav-link.active, .card-header-tabs .nav-link.active { color: var(--navy) !important; border-bottom-color: var(--navy) !important; font-weight: 700; }
.who-badge { background: var(--steel); }
.game-head h3, .team-title { color: var(--navy); font-weight: 700; margin-bottom: .25rem; }
.game-result { font-size: 2rem; font-weight: 800; color: var(--navy); }
.file-row { border-bottom: 1px solid var(--rule); padding: .75rem 0; }
.file-row:last-child { border-bottom: 0; }
.preview-frame { width: 100%%; height: 75vh; border: 1px solid #ddd; border-radius: 6px; }
.preview-img { max-width: 100%%; border: 1px solid #ddd; border-radius: 6px; }
.small-note { color: #666; font-size: .85rem; }
.legend-dot { display: inline-block; width: .8rem; height: .8rem; border-radius: 50%%; margin-right: .3rem; vertical-align: -1px; }
.box-table { white-space: nowrap; font-size: .9rem; }
.box-table th { color: var(--navy); }
.box-table tbody tr.total-row td { font-weight: 700; }
.rec-val { font-size: 1.5rem; font-weight: 800; color: var(--navy); line-height: 1.1; }
.rec-lbl { font-size: .75rem; color: var(--steel); text-transform: uppercase; letter-spacing: .03em; }
.opening-day { font-size: 1.15rem; font-weight: 700; color: var(--navy); }
.box-checks li { margin-bottom: .2rem; }
.shiny-input-container.locked { pointer-events: none; opacity: .6; }
table.dataTable tfoot th { color: var(--navy); border-top: 2px solid var(--silver); }
", BRAND$navy, BRAND$black, BRAND$silver, BRAND$steel, BRAND$light,
   BRAND$border, BRAND$rule, BRAND$danger, rgb_triplet(BRAND$navy), rgb_triplet(BRAND$navy, 0.07), rgb_triplet(BRAND$navy, -0.4))

APP_JS <- "
Shiny.addCustomMessageHandler('scroll_to_game', function(msg) {
  if (window.innerWidth < 768) {
    setTimeout(function() {
      var el = document.getElementById('game-page');
      if (el) el.scrollIntoView({behavior: 'smooth', block: 'start'});
    }, 400);
  }
});
Shiny.addCustomMessageHandler('set_disabled', function(msg) {
  setTimeout(function() {
    [].concat(msg.ids || []).forEach(function(id) {
      var el = document.getElementById(id);
      if (!el) return;
      $(el).closest('.shiny-input-container').toggleClass('locked', !!msg.disabled);
      if (el.selectize) { msg.disabled ? el.selectize.disable() : el.selectize.enable(); return; }
      $(el).find('input,select,button').addBack('input,select,button').prop('disabled', msg.disabled);
    });
  }, 300);
});
Shiny.addCustomMessageHandler('scroll_sched_row', function(msg) {
  setTimeout(function() {
    var row = $('#sched_table tbody tr').eq(msg.row);
    var body = row.closest('.dataTables_scrollBody');
    if (row.length && body.length) body.scrollTop(row.position().top + body.scrollTop() - 30);
  }, 500);
});
"

theme <- bs_theme(
  version = 5,
  primary = BRAND$navy, secondary = BRAND$steel, dark = BRAND$black,
  bg = BRAND$white, fg = BRAND$black, "border-color" = BRAND$border,
  base_font = font_collection("system-ui", "-apple-system", "Segoe UI", "sans-serif"),
  heading_font = font_collection("system-ui", "-apple-system", "Segoe UI", "sans-serif"))

N_GAME_FILES <- 12   # download slots on a game page

dt_card <- function(title, ...) card(fill = FALSE, card_header(title), ...)

brand_title <- tags$span(class = "d-inline-flex align-items-center",
                         tags$span(class = "brand-badge", tags$img(src = "logo.png", alt = "Mustangs")),
                         tags$span(class = "brand-name", APP_TITLE))

# ---- UI ----
ui <- page_navbar(
  id = "nav",
  title = brand_title,
  window_title = APP_TITLE,
  theme = theme,
  bg = BRAND$navy,
  inverse = TRUE,
  fillable = FALSE,
  header = tagList(
    tags$head(
      tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      tags$meta(name = "theme-color", content = BRAND$navy),
      tags$link(rel = "icon", type = "image/png", href = "favicon.png"),
      tags$link(rel = "apple-touch-icon", href = "logo.png"),
      tags$style(HTML(APP_CSS)),
      tags$script(HTML(APP_JS))
    ),
    conditionalPanel("!output.logged_in", login_ui())
  ),

  nav_panel("Home", value = "home", icon = icon("house"), uiOutput("home_ui")),

  nav_panel(
    "Schedule", value = "schedule", icon = icon("calendar-days"),
    layout_columns(
      col_widths = breakpoints(sm = 12, md = c(5, 7)),
      card(
        fill = FALSE,
        card_header("Season schedule"),
        radioButtons("sched_view", NULL, inline = TRUE,
                     choices = c("Games with reports" = "reports", "Full schedule" = "full")),
        DTOutput("sched_table", height = "auto")
      ),
      div(id = "game-page", uiOutput("game_page"))
    )
  ),

  stats_ui(),
  teams_ui(),
  nav_menu("Analytics", value = "analytics", icon = icon("chart-line"),
           pitching_ui(), hitting_ui()),

  nav_panel(
    "Scouting library", value = "library", icon = icon("folder-open"),
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        open = "desktop",
        selectInput("lib_cat", "Category", choices = c("All", REPORT_CATEGORIES)),
        selectInput("lib_opp", "Opponent", choices = "All"),
        textInput("lib_search", "Search", placeholder = "Title, player, notes...")
      ),
      uiOutput("lib_main"),
      uiOutput("lib_preview")
    )
  ),

  nav_spacer(),
  nav_menu(
    title = "Account", value = "account", icon = icon("circle-user"), align = "right",
    nav_item(uiOutput("user_badge")),
    nav_item(actionLink("logout", "Sign out", icon = icon("right-from-bracket"), class = "dropdown-item"))
  )
)

# ---- Server ----
server <- function(input, output, session) {

  # ---- Login ----
  user <- reactiveVal(NULL)
  login_msg <- reactiveVal(NULL)

  observeEvent(input$login_btn, {
    u <- check_login(input$login_user, input$login_pass)
    if (is.null(u)) {
      login_msg("Wrong username or password.")
    } else {
      login_msg(NULL)
      user(u)
    }
  })
  output$login_error <- renderUI({
    req(login_msg())
    div(class = "login-error", login_msg())
  })
  output$logged_in <- reactive(!is.null(user()))
  outputOptions(output, "logged_in", suspendWhenHidden = FALSE)

  observeEvent(input$logout, session$reload())

  output$user_badge <- renderUI({
    u <- req(user())
    tags$span(class = "account-badge", paste0(u$name, " (", u$role, ")"))
  })
  outputOptions(output, "user_badge", suspendWhenHidden = FALSE)

  # ---- Shared data ----
  tm_raw <- reactivePoll(10000, session, trackman_stamp, load_trackman)
  tm_stamp <- reactivePoll(10000, session, trackman_stamp, trackman_stamp)

  # Every pitch this user may see. Players get only their own pitches.
  tm <- reactive({
    u <- req(user())
    d <- tm_raw()
    if (is.null(d) || nrow(d) == 0) return(NULL)
    if (!is_staff(u)) {
      codes <- our_team_codes()
      d <- d[(d$Pitcher %in% u$tm_name & d$PitcherTeam %in% codes) |
               (d$Batter %in% u$tm_name & d$BatterTeam %in% codes), , drop = FALSE]
      if (nrow(d) == 0) return(NULL)
    }
    d
  })
  tm_games <- reactive(game_list(tm()))

  file_mtime <- function(p) if (file.exists(p)) as.character(file.info(p)$mtime) else "none"

  sched_bump <- reactiveVal(0)
  sched_stamp <- reactivePoll(5000, session, function() file_mtime(SCHEDULE_FILE),
                              function() file_mtime(SCHEDULE_FILE))
  schedule <- reactive({
    req(user())
    sched_bump()
    sched_stamp()
    load_schedule()
  })

  setup_bump <- reactiveVal(0)
  setup_stamp <- reactivePoll(5000, session,
                              function() paste(vapply(c(TEAMS_FILE, ROSTERS_FILE, LEAGUE_FILE), file_mtime, ""), collapse = "|"),
                              function() Sys.time())
  teams_data <- reactive({
    req(user())
    setup_bump()
    setup_stamp()
    load_teams()
  })
  league_data <- reactive({
    req(user())
    setup_bump()
    setup_stamp()
    load_league()
  })

  box_bump <- reactiveVal(0)
  box_stamp_r <- reactivePoll(5000, session, box_stamp, box_stamp)
  season_box <- reactive({
    req(user())
    box_bump()
    box_stamp_r()
    setup_stamp()
    s <- schedule()
    out <- all_box_data(s)
    out$schedule <- s
    out
  })

  files_bump <- reactiveVal(0)
  files_stamp <- reactivePoll(5000, session, function() {
    f <- list.files(GAMES_DIR, recursive = TRUE, full.names = TRUE)
    paste(f, file.info(f)$mtime, collapse = "|")
  }, function() Sys.time())

  idx_bump <- reactiveVal(0)
  idx_stamp <- reactivePoll(5000, session, function() file_mtime(REPORTS_IDX),
                            function() file_mtime(REPORTS_IDX))
  library_idx <- reactive({
    u <- req(user())
    idx_bump()
    idx_stamp()
    visible_reports(load_index(), u)
  })

  # Schedule rows with the report label for this user.
  sched_status <- reactive({
    u <- req(user())
    files_bump()
    files_stamp()
    box_bump()
    box_stamp_r()
    s <- schedule()
    s$reports <- report_status(s$game_id, u)
    s$has_box <- vapply(s$game_id, has_box, logical(1))
    s$played <- s$result != "" | s$has_box
    s
  })

  # TrackMan GameKey for a schedule row (by date; doubleheaders use the game number).
  tm_key_for <- function(g) {
    gl <- tm_games()
    if (nrow(gl) == 0) return(NULL)
    same <- gl[gl$date == g$date, , drop = FALSE]
    if (nrow(same) == 0) return(NULL)
    same <- same[order(same$GameKey), , drop = FALSE]
    same$GameKey[min(g$game_num, nrow(same))]
  }

  # Next game: the first one with no result on or after today.
  next_games <- function(s, n = 4) {
    up <- s[s$result == "" & !s$has_box & s$date >= Sys.Date(), , drop = FALSE]
    head(up[order(up$date, up$game_num), , drop = FALSE], n)
  }

  # ---- Login-time setup (role-specific tabs) ----
  observeEvent(user(), {
    u <- user()
    if (is_staff(u)) {
      nav_insert("nav", manage_tab(u), target = "library", position = "after")
    } else {
      nav_remove("p_tabs", "compare")
    }
    s <- isolate(sched_status())
    if (!any(s$played | s$reports != "")) {
      updateRadioButtons(session, "sched_view", selected = "full")
    }
  }, once = TRUE)

  # ---- Home ----
  output$home_ui <- renderUI({
    u <- req(user())
    s <- sched_status()
    nx <- next_games(s)
    any_played <- any(s$played)
    line <- if (nrow(s) == 0) {
      "The schedule shows up here once it's set."
    } else if (!any_played && nrow(nx) > 0) {
      days <- as.integer(nx$date[1] - Sys.Date())
      paste0("Opening Day: ", format(nx$date[1], "%A, %B %d"), " ", nx$matchup[1],
             if (days == 0) " (today)" else if (days == 1) " (tomorrow)" else paste0(" (in ", days, " days)"))
    } else if (nrow(nx) > 0) {
      paste0("Next game: ", format(nx$date[1], "%a %b %d"), " ", nx$matchup[1],
             if (nx$time[1] != "") paste0(", ", nx$time[1]) else "")
    } else {
      "That's the season. Find any game on the Schedule tab."
    }
    banner <- div(class = "home-banner",
                  div(class = "inner",
                      tags$span(class = "brand-badge", tags$img(src = "logo.png", alt = "Mustangs logo")),
                      div(tags$h3(paste0("Welcome, ", u$name)),
                          div(class = "sub", line),
                          div(class = "sub small", "Find any game on the Schedule tab to see its box score and reports."))))
    games_card <- if (nrow(s) == 0) {
      card(fill = FALSE, card_header("Season"),
           card_body(p(class = "mb-0", if (is_staff(u))
             "No schedule yet. Start with the setup checklist in Add & manage."
             else "No schedule yet. Check back soon.")))
    } else if (!any_played && nrow(nx) > 0) {
      days <- as.integer(nx$date[1] - Sys.Date())
      card(fill = FALSE,
           card_header(class = "d-flex justify-content-between align-items-center",
                       "Opening Day", actionLink("go_schedule", "Full schedule")),
           card_body(
             div(class = "opening-day", paste0("Opening Day: ", format(nx$date[1], "%A, %B %d"), " ", nx$matchup[1])),
             div(class = "text-muted mb-2", if (days <= 0) "Today" else paste("in", days, if (days == 1) "day" else "days")),
             if (nrow(nx) > 1) tagList(tags$strong("Next up"),
                                       tableOutput("home_next"))))
    } else {
      card(fill = FALSE,
           card_header(class = "d-flex justify-content-between align-items-center",
                       "Latest games", actionLink("go_schedule", "Full schedule")),
           tableOutput("home_games"))
    }
    tagList(
      banner,
      layout_columns(
        col_widths = breakpoints(sm = 12, lg = c(6, 6)),
        games_card,
        card(fill = FALSE, card_header("Newest reports"), uiOutput("home_reports"))
      )
    )
  })
  observeEvent(input$go_schedule, nav_select("nav", "schedule"))

  output$home_next <- renderTable({
    nx <- next_games(sched_status())[-1, , drop = FALSE]
    req(nrow(nx) > 0)
    data.frame(Date = format(nx$date, "%a %b %d"), Game = nx$matchup, Time = nx$time)
  })

  box_link <- function(gid, label) {
    sprintf("<a href=\"#\" onclick=\"Shiny.setInputValue('open_box', '%s', {priority: 'event'}); return false;\">%s</a>",
            gid, html_escape(label))
  }

  output$home_games <- renderTable({
    s <- sched_status()
    s <- s[s$played | s$reports != "", , drop = FALSE]
    s <- head(s[order(s$date, decreasing = TRUE), , drop = FALSE], 5)
    validate(need(nrow(s) > 0, "No games played yet."))
    data.frame(Date = format(s$date, "%a %b %d"), Game = s$matchup,
               Score = ifelse(s$has_box, box_link(s$game_id, ifelse(s$result == "", "Box score", s$result)),
                              html_escape(s$result)),
               Reports = s$reports)
  }, sanitize.text.function = function(x) x)

  output$home_reports <- renderUI({
    idx <- library_idx()
    if (nrow(idx) == 0) return(p(class = "text-muted mb-0", "No reports yet."))
    tableOutput("home_reports_tbl")
  })
  output$home_reports_tbl <- renderTable({
    idx <- library_idx()
    idx <- head(idx[order(idx$uploaded_at, decreasing = TRUE), , drop = FALSE], 5)
    data.frame(Title = idx$title, Category = idx$category,
               Opponent = coalesce(idx$opponent, ""), Date = idx$date)
  })

  # ---- Schedule ----
  sel_game <- reactiveVal(NULL)

  sched_rows <- reactive({
    s <- sched_status()
    if (identical(input$sched_view, "full")) {
      s[order(s$date, s$game_num), , drop = FALSE]
    } else {
      s <- s[s$played | s$reports != "", , drop = FALSE]
      s[order(s$date, s$game_num, decreasing = TRUE), , drop = FALSE]
    }
  })

  output$sched_table <- renderDT({
    s <- sched_rows()
    nx <- next_games(sched_status(), 1)
    shown <- data.frame(Date = format(s$date, "%a %b %d"), Game = s$matchup,
                        Result = s$result, Reports = s$reports,
                        nxt = s$game_id %in% nx$game_id)
    sel <- match(isolate(sel_game()) %||% "", s$game_id)
    empty_msg <- if (identical(input$sched_view, "full")) "No games on the schedule yet."
                 else "No games with reports yet. Switch to Full schedule."
    datatable(shown, rownames = FALSE,
              selection = list(mode = "single", selected = if (!is.na(sel)) sel else NULL),
              options = list(ordering = FALSE, paging = FALSE, info = FALSE, dom = "ft",
                             scrollY = "65vh", scrollCollapse = TRUE,
                             columnDefs = list(list(targets = 4, visible = FALSE)),
                             language = list(search = "", searchPlaceholder = "Find a team or date",
                                             emptyTable = empty_msg))) |>
      formatStyle("nxt", target = "row", backgroundColor = styleEqual(TRUE, paste0(BRAND$silver, "55")))
  })

  # Scroll the full schedule to the next game when it opens.
  observe({
    req(identical(input$nav, "schedule"), identical(input$sched_view, "full"))
    s <- isolate(sched_rows())
    nx <- isolate(next_games(sched_status(), 1))
    i <- match(nx$game_id[1], s$game_id)
    if (!is.na(i)) session$sendCustomMessage("scroll_sched_row", list(row = i - 1))
  })

  observeEvent(input$sched_table_rows_selected, {
    s <- sched_rows()
    i <- input$sched_table_rows_selected
    req(length(i) == 1, i <= nrow(s))
    new_id <- s$game_id[i]
    if (!identical(new_id, sel_game())) {
      sel_game(new_id)
      session$sendCustomMessage("scroll_to_game", list())
    }
  })

  cur_files <- reactive({
    u <- req(user())
    files_bump()
    files_stamp()
    game_files(sel_game(), u)
  })

  file_preview <- function(path, key) {
    kind <- preview_kind(path)
    if (kind == "none") return(p(class = "small-note", "No preview for this file type. Use Download."))
    url <- session$registerDataObj(key, path, function(data, req) {
      shiny::httpResponse(200, mime_for(data), readBin(data, "raw", file.info(data)$size))
    })
    if (kind == "img") tags$img(src = url, class = "preview-img", alt = basename(path))
    else tags$iframe(src = url, class = "preview-frame", title = basename(path))
  }

  # Box score for this user: everyone sees it, unless PLAYERS_SEE_TEAM_STATS is
  # FALSE, when a player sees the line score and only his own lines.
  box_for_user <- function(gid, u) {
    sb <- season_box()
    if (is_staff(u) || isTRUE(PLAYERS_SEE_TEAM_STATS)) return(box_view(gid, sb))
    box_view(gid, sb, only = unique(c(u$name, roster_name_for(u$tm_name))))
  }

  output$game_page <- renderUI({
    u <- req(user())
    gid <- sel_game()
    s <- sched_status()
    if (is.null(gid) || !gid %in% s$game_id) {
      return(card(card_body(p(class = "text-muted mb-0",
                              "Pick a game on the left to see its box score and reports."))))
    }
    g <- s[s$game_id == gid, , drop = FALSE][1, ]
    f <- head(cur_files(), N_GAME_FILES)
    key <- tm_key_for(g)

    head_card <- card(
      fill = FALSE,
      card_body(
        class = "game-head",
        div(class = "d-flex flex-wrap justify-content-between align-items-start gap-2",
            div(tags$h3(g$matchup),
                div(format(g$date, "%A, %B %d, %Y")),
                div(class = "text-muted", paste(c(g$time, g$location)[c(g$time, g$location) != ""],
                                               collapse = " | "))),
            if (g$result != "") div(class = "game-result", g$result)),
        div(class = "d-flex flex-wrap gap-2 mt-2",
            if (!is.null(key)) actionButton("open_tm", "Game report", icon = icon("chart-line"),
                                            class = "btn-primary btn-sm"),
            if (is_staff(u)) actionButton("open_add", "Add files to this game",
                                          icon = icon("plus"), class = "btn-outline-primary btn-sm"))
      )
    )

    if (!g$played && nrow(f) == 0) {
      return(tagList(head_card, card(card_body(p(class = "text-muted mb-0",
                                                 "Reports will appear here after the game.")))))
    }
    tab_label <- c("Box score" = "Official box score", "Pitcher report" = "Pitcher",
                   "Hitter report" = "Hitter", "Umpire report" = "Umpire", "Other" = "Other")
    file_panels <- lapply(intersect(REPORT_TYPES, f$type), function(tp) {
      rows <- which(f$type == tp)
      nav_panel(tab_label[[tp]], value = tp, lapply(rows, function(i) {
        div(class = "file-row",
            div(class = "d-flex flex-wrap align-items-center gap-2 mb-2",
                tags$strong(f$name[i]),
                if (f$who[i] != "Everyone") span(class = "badge who-badge", f$who[i]),
                downloadButton(paste0("gdl_", i), "Download", class = "btn-sm btn-outline-primary ms-auto")),
            file_preview(f$path[i], paste0("gfile", i)))
      }))
    })
    panels <- c(list(nav_panel("Box score", value = "box", box_for_user(gid, u))), file_panels)
    tagList(head_card, do.call(navset_card_pill, c(list(id = "game_tabs"), panels)))
  })

  for (i in seq_len(N_GAME_FILES)) local({
    ii <- i
    output[[paste0("gdl_", ii)]] <- downloadHandler(
      filename = function() basename(cur_files()$path[ii]),
      content = function(file) {
        f <- cur_files()
        req(ii <= nrow(f))
        file.copy(f$path[ii], file)
      })
  })

  # Open a game's box score (from Stats game logs and the Home page).
  observeEvent(input$open_box, {
    gid <- input$open_box
    s <- sched_rows()
    req(gid %in% schedule()$game_id)
    sel_game(gid)
    nav_select("nav", "schedule")
    i <- match(gid, s$game_id)
    if (is.na(i)) {
      updateRadioButtons(session, "sched_view", selected = "full")
    } else {
      DT::selectRows(DT::dataTableProxy("sched_table"), i)
    }
    session$sendCustomMessage("scroll_to_game", list())
  })

  # ---- Stats, Teams, Analytics ----
  stats_server(input, output, session, user, season_box)
  observeEvent(input$st_go_box, {
    req(is_staff(user()))
    nav_select("nav", "manage")
    nav_select("admin_tabs", "Box scores")
  })

  ws <- analytics_server(input, output, session, user, tm, tm_raw, tm_stamp, season_box)
  observeEvent(input$open_tm, {
    s <- schedule()
    g <- s[s$game_id == sel_game(), , drop = FALSE][1, ]
    key <- tm_key_for(g)
    req(key)
    ws$open_game_report(key)
  })

  # ---- Scouting library ----
  observe({
    idx <- library_idx()
    opps <- sort(unique(idx$opponent[idx$opponent != ""]))
    cur <- isolate(input$lib_opp)
    updateSelectInput(session, "lib_opp", choices = c("All", opps),
                      selected = if (!is.null(cur) && cur %in% opps) cur else "All")
  })

  lib_rows <- reactive({
    idx <- library_idx()
    if (!identical(input$lib_cat, "All") && !is.null(input$lib_cat)) idx <- idx[idx$category == input$lib_cat, , drop = FALSE]
    if (!identical(input$lib_opp, "All") && !is.null(input$lib_opp)) idx <- idx[idx$opponent == input$lib_opp, , drop = FALSE]
    q <- trimws(input$lib_search %||% "")
    if (q != "") {
      hay <- tolower(paste(idx$title, idx$player, idx$notes, idx$opponent))
      idx <- idx[grepl(tolower(q), hay, fixed = TRUE), , drop = FALSE]
    }
    idx[order(idx$uploaded_at, decreasing = TRUE), , drop = FALSE]
  })

  output$lib_main <- renderUI({
    req(user())
    if (nrow(library_idx()) == 0) {
      return(card(card_body(p(class = "mb-0", "No reports yet. Coaches can add them in Add & manage."))))
    }
    dt_card("Reports", DTOutput("lib_table", height = "auto"))
  })

  lib_sel_id <- reactiveVal(NULL)
  output$lib_table <- renderDT({
    idx <- lib_rows()
    shown <- data.frame(Title = idx$title, Category = idx$category, Opponent = idx$opponent,
                        Player = idx$player, Date = idx$date)
    if (is_staff(user())) shown$Visibility <- idx$visibility
    sel <- match(isolate(lib_sel_id()) %||% "", idx$id)
    datatable(shown, rownames = FALSE,
              selection = list(mode = "single", selected = if (!is.na(sel)) sel else NULL),
              options = list(dom = "tip", pageLength = 15, scrollX = TRUE, ordering = FALSE,
                             language = list(emptyTable = "No reports match these filters.")))
  })
  observeEvent(input$lib_table_rows_selected, {
    idx <- lib_rows()
    i <- input$lib_table_rows_selected
    lib_sel_id(if (length(i) == 1 && i <= nrow(idx)) idx$id[i] else NULL)
  }, ignoreNULL = FALSE)

  lib_sel <- reactive({
    id <- lib_sel_id()
    idx <- library_idx()
    if (is.null(id) || !id %in% idx$id) return(NULL)
    idx[idx$id == id, , drop = FALSE][1, ]
  })

  # From the Teams tab: open a report in the library.
  open_library_report <- function(id) {
    req(id %in% library_idx()$id)
    updateSelectInput(session, "lib_cat", selected = "All")
    updateSelectInput(session, "lib_opp", selected = "All")
    updateTextInput(session, "lib_search", value = "")
    lib_sel_id(id)
    nav_select("nav", "library")
  }

  output$lib_preview <- renderUI({
    r <- lib_sel()
    req(r)
    path <- file.path(REPORTS_DIR, r$file)
    card(fill = FALSE,
         card_header(class = "d-flex justify-content-between align-items-center",
                     r$title, downloadButton("lib_dl", "Download", class = "btn-sm btn-outline-primary")),
         if (r$notes != "") p(r$notes),
         if (file.exists(path)) file_preview(path, "libfile") else p("File is missing."))
  })
  output$lib_dl <- downloadHandler(
    filename = function() lib_sel()$file,
    content = function(file) {
      r <- lib_sel()
      req(r)
      file.copy(file.path(REPORTS_DIR, r$file), file)
    })

  teams_server(input, output, session, user, teams_data, schedule, library_idx, tm_raw,
               open_library_report, league_data)

  # ---- Add & manage (staff) ----
  manage_server(input, output, session, user, schedule, sched_bump, files_bump, files_stamp,
                idx_bump, tm_raw, sel_game, setup_bump, box_bump)
}

shinyApp(ui, server)
