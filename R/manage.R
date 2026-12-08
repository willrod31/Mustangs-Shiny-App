# The "Add & manage" tab: UI (built when a coach or admin logs in) and server.

rsconnect_ready <- function() {
  if (!requireNamespace("rsconnect", quietly = TRUE)) return(FALSE)
  acc <- tryCatch(rsconnect::accounts(), error = function(e) NULL)
  !is.null(acc) && NROW(acc) > 0
}

publish_bar <- function(u) {
  if (on_server()) {
    return(div(class = "alert alert-warning mb-3",
               icon("triangle-exclamation"),
               " You're on the website. Changes made here can be wiped when the site restarts. ",
               "Add things on the laptop and publish from there."))
  }
  div(class = "alert alert-info mb-3 d-flex flex-wrap align-items-center gap-2",
      span(icon("laptop"), " Changes save to this computer. Publish to the website when you're done."),
      if (is_admin(u)) {
        if (rsconnect_ready()) actionButton("pub_btn", "Publish to website", icon = icon("cloud-arrow-up"),
                                            class = "btn-primary btn-sm ms-auto")
        else span(class = "ms-auto small", "To publish from here, set up rsconnect once as described in deploy.R.")
      })
}

manage_tab <- function(u) {
  panels <- list(
    box_entry_panel(),
    nav_panel(
      "Game files",
      layout_columns(
        col_widths = breakpoints(sm = 12, lg = c(5, 7)),
        div(
          selectInput("a_game", "Game", choices = NULL, width = "100%"),
          selectInput("a_type", "What is it", choices = REPORT_TYPES, width = "100%"),
          radioButtons("a_aud", "Who is it for", inline = TRUE,
                       choices = c("Whole team" = "team", "Coaches only" = "coaches",
                                   "One player" = "player"), selected = "team"),
          conditionalPanel("input.a_aud == 'player'",
            selectizeInput("a_player", "Player", choices = NULL, width = "100%",
                           options = list(create = TRUE, placeholder = "Pick or type a name"))),
          fileInput("a_file", "File (PDF works best)", width = "100%"),
          textInput("a_result", "Result", placeholder = "e.g. W 6-3", width = "100%"),
          actionButton("a_save", "Save", icon = icon("floppy-disk"), class = "btn-primary"),
          p(class = "small-note mt-2",
            "Players see whole-team files and their own. Coaches see everything. ",
            "A new report replaces the old one of the same type for the same audience.")
        ),
        div(
          tags$h6(class = "fw-bold", "Files already posted for this game"),
          DTOutput("a_files_table", height = "auto"),
          actionButton("a_del_file", "Delete selected file", icon = icon("trash"),
                       class = "btn-outline-danger btn-sm mt-2")
        )
      )
    ),
    nav_panel(
      "Scouting library",
      layout_columns(
        col_widths = breakpoints(sm = 12, lg = c(5, 7)),
        div(
          textInput("u_title", "Title", width = "100%"),
          selectInput("u_cat", "Category", choices = REPORT_CATEGORIES, width = "100%"),
          textInput("u_opp", "Opponent", width = "100%"),
          textInput("u_player", "Player (optional)", width = "100%"),
          dateInput("u_date", "Date", value = Sys.Date(), width = "100%"),
          radioButtons("u_vis", "Visibility", choices = c("Team", "Coaches"), inline = TRUE),
          textAreaInput("u_notes", "Notes", rows = 2, width = "100%"),
          fileInput("u_file", "File", width = "100%"),
          actionButton("u_save", "Add to library", icon = icon("upload"), class = "btn-primary"),
          p(class = "small-note mt-2",
            "Naming a player makes a Team report visible only to that player and the coaches.")
        ),
        div(
          DTOutput("u_table", height = "auto"),
          actionButton("u_del", "Delete selected report", icon = icon("trash"),
                       class = "btn-outline-danger btn-sm mt-2")
        )
      )
    ),
    nav_panel(
      "TrackMan files",
      fileInput("t_files", "TrackMan CSV files", multiple = TRUE, accept = ".csv", width = "100%"),
      p(class = "small-note", "Names for our team are checked against the roster, and team codes against Teams, so spelling mismatches don't split a player's stats in two."),
      actionButton("t_add", "Add to season", icon = icon("plus"), class = "btn-primary mb-3"),
      DTOutput("t_table", height = "auto"),
      actionButton("t_del", "Delete selected file", icon = icon("trash"),
                   class = "btn-outline-danger btn-sm mt-2")
    ),
    nav_panel(
      "Schedule",
      tags$h6(class = "fw-bold", "Add a game"),
      layout_columns(
        col_widths = breakpoints(sm = 12, md = c(2, 3, 2, 2, 3)),
        dateInput("s_date", "Date", value = Sys.Date()),
        textInput("s_opp", "Opponent"),
        selectInput("s_ha", "Home/Away", choices = c("Home", "Away")),
        textInput("s_time", "Time", placeholder = "7:05 PM"),
        textInput("s_loc", "Location")
      ),
      actionButton("s_add", "Add game", icon = icon("plus"), class = "btn-primary mb-3"),
      p(class = "small-note", "Double-click a Time, Location or Result cell, type, then press Enter. Each edit saves right away."),
      tags$script(HTML(
        "$(document).on('keyup', '#s_table td input', function(e) { if (e.key === 'Enter') this.blur(); });")),
      DTOutput("s_table", height = "auto"),
      actionButton("s_remove", "Remove selected game", icon = icon("trash"),
                   class = "btn-outline-danger btn-sm mt-2 mb-4"),
      tags$h6(class = "fw-bold", "Replace the whole schedule"),
      p(class = "small-note", "CSV with at least date, opponent, home_away (time, location, result optional)."),
      fileInput("s_csv", NULL, accept = ".csv", width = "100%"),
      actionButton("s_replace", "Replace schedule", icon = icon("file-import"), class = "btn-outline-primary")
    )
  )
  panels[[length(panels) + 1]] <- season_setup_panel(u)
  if (is_admin(u)) {
    panels[[length(panels) + 1]] <- nav_panel(
      "Logins",
      layout_columns(
        col_widths = breakpoints(sm = 12, lg = c(5, 7)),
        div(
          textInput("l_user", "Username", width = "100%"),
          textInput("l_name", "Full name", width = "100%"),
          selectInput("l_role", "Role", choices = c("player", "coach", "admin"), width = "100%"),
          selectizeInput("l_tm", "Name in TrackMan", choices = NULL, width = "100%",
                         options = list(create = TRUE, placeholder = "e.g. Hollis, Jace")),
          passwordInput("l_pass", "Password (6+ characters)", width = "100%"),
          actionButton("l_save", "Save login", icon = icon("user-plus"), class = "btn-primary"),
          p(class = "small-note mt-2", "Saving an existing username resets that person's password.")
        ),
        div(
          DTOutput("l_table", height = "auto"),
          actionButton("l_remove", "Remove selected login", icon = icon("user-minus"),
                       class = "btn-outline-danger btn-sm mt-2")
        )
      )
    )
  }
  nav_panel(
    "Add & manage", value = "manage", icon = icon("pen-to-square"),
    publish_bar(u),
    uiOutput("setup_checklist"),
    do.call(navset_card_underline, c(list(id = "admin_tabs"), panels))
  )
}

confirm_modal <- function(text, ok_id) {
  modalDialog(title = "Are you sure?", text, easyClose = TRUE,
              footer = tagList(modalButton("Cancel"),
                               actionButton(ok_id, "Delete", class = "btn-danger")))
}

manage_server <- function(input, output, session, user, schedule, sched_bump, files_bump,
                          files_stamp, idx_bump, tm_raw, sel_game, setup_bump, box_bump) {

  staff <- reactive(is_staff(user()))
  users_bump <- reactiveVal(0)
  pending <- reactiveValues()   # what a confirm dialog will delete, captured when it opens

  output$setup_checklist <- renderUI({
    req(staff())
    setup_bump()
    sched_bump()
    users_bump()
    if (!show_setup_checklist()) return(NULL)
    setup_checklist_ui(setup_status())
  })

  box_entry_server(input, output, session, user, schedule, sched_bump, box_bump, tm_raw)
  setup_server(input, output, session, user, setup_bump, sched_bump)

  # ---- Game files ----
  game_choices <- reactive({
    s <- schedule()
    setNames(s$game_id, paste(format(s$date, "%b %d"), s$matchup))
  })

  observe({
    req(staff())
    ch <- game_choices()
    s <- schedule()
    cur <- isolate(input$a_game)
    if (is.null(cur) || !cur %in% ch) {
      past <- s$game_id[s$date <= Sys.Date()]
      cur <- if (length(past) > 0) utils::tail(past, 1) else ch[1]
    }
    updateSelectInput(session, "a_game", choices = ch, selected = cur)
  })

  observeEvent(input$a_type, {
    updateRadioButtons(session, "a_aud",
                       selected = if (input$a_type == "Box score") "team" else "coaches")
  })

  observeEvent(input$a_game, {
    s <- schedule()
    r <- s$result[s$game_id == input$a_game]
    updateTextInput(session, "a_result", value = if (length(r) == 1) r else "")
  })

  observe({
    req(staff())
    users_bump()
    u <- load_users()
    d <- tm_raw()
    setup_bump()
    codes <- our_team_codes()
    names_tm <- if (is.null(d)) character() else
      c(d$Pitcher[d$PitcherTeam %in% codes], d$Batter[d$BatterTeam %in% codes])
    ch <- player_choices(c(u$tm_name[u$role == "player"], names_tm))
    updateSelectizeInput(session, "a_player", choices = ch, selected = isolate(input$a_player),
                         server = FALSE, options = list(create = TRUE))
    if (is_admin(user())) {
      updateSelectizeInput(session, "l_tm", choices = player_choices(names_tm),
                           selected = isolate(input$l_tm), server = FALSE, options = list(create = TRUE))
    }
  })

  last_file <- reactiveVal("")

  observeEvent(input$a_save, {
    req(staff())
    gid <- input$a_game
    req(gid)
    s <- load_schedule()
    req(gid %in% s$game_id)
    saved <- character()
    f <- input$a_file
    has_file <- !is.null(f) && !identical(f$datapath[1], last_file())
    if (has_file) {
      aud <- input$a_aud
      if (aud == "player") {
        aud <- trimws(input$a_player %||% "")
        if (aud == "" || player_slug(aud) == "") {
          showNotification("Pick a player first.", type = "warning")
          return()
        }
      }
      res <- tryCatch(post_game_file(gid, input$a_type, aud, f$datapath[1], f$name[1]),
                      error = function(e) e)
      if (inherits(res, "error")) {
        showNotification(paste("Could not save the file:", conditionMessage(res)), type = "error")
        return()
      }
      last_file(f$datapath[1])
      saved <- c(saved, input$a_type)
      files_bump(files_bump() + 1)
    }
    new_res <- trimws(input$a_result %||% "")
    if (!identical(new_res, s$result[s$game_id == gid])) {
      s$result[s$game_id == gid] <- new_res
      save_schedule(s)
      g <- s[s$game_id == gid, , drop = FALSE][1, ]
      sync_league_score(g$date, g$opponent, g$home_away, new_res)
      sched_bump(sched_bump() + 1)
      saved <- c(saved, "result")
    }
    if (length(saved) == 0) {
      showNotification("Nothing to save: choose a file or change the result.", type = "warning")
    } else {
      showNotification(paste("Saved:", paste(saved, collapse = " + ")), type = "message")
    }
  })

  admin_files <- reactive({
    req(staff())
    files_bump()
    files_stamp()
    game_files(input$a_game, user())
  })

  output$a_files_table <- renderDT({
    f <- admin_files()
    datatable(data.frame(Type = f$type, File = f$name, `Who sees it` = f$who, check.names = FALSE),
              rownames = FALSE, selection = "single",
              options = list(dom = "t", paging = FALSE, ordering = FALSE,
                             language = list(emptyTable = "No files yet.")))
  })

  observeEvent(input$a_del_file, {
    req(staff())
    i <- input$a_files_table_rows_selected
    if (length(i) != 1) return(showNotification("Select a file first.", type = "warning"))
    pending$file <- admin_files()$path[i]
    showModal(confirm_modal(paste("Delete", admin_files()$name[i], "?"), "a_del_ok"))
  })
  observeEvent(input$a_del_ok, {
    req(staff())
    path <- pending$file
    req(path, path %in% admin_files()$path)
    file.remove(path)
    removeModal()
    files_bump(files_bump() + 1)
    showNotification("File deleted.", type = "message")
  })

  # From a game page: open this tab on the right game.
  observeEvent(input$open_add, {
    req(staff())
    nav_select("nav", "manage")
    nav_select("admin_tabs", "Game files")
    updateSelectInput(session, "a_game", selected = sel_game())
  })

  # ---- Scouting library ----
  admin_idx <- reactive({
    req(staff())
    idx_bump()
    idx <- load_index()
    idx[order(idx$uploaded_at, decreasing = TRUE), , drop = FALSE]
  })

  output$u_table <- renderDT({
    idx <- admin_idx()
    datatable(data.frame(Title = idx$title, Category = idx$category, Player = idx$player,
                         Visibility = idx$visibility, File = idx$file),
              rownames = FALSE, selection = "single",
              options = list(dom = "tip", pageLength = 10, ordering = FALSE, scrollX = TRUE))
  })

  observeEvent(input$u_save, {
    req(staff())
    f <- input$u_file
    title <- trimws(input$u_title %||% "")
    if (is.null(f) || title == "") {
      return(showNotification("Add a title and choose a file.", type = "warning"))
    }
    req(input$u_cat %in% REPORT_CATEGORIES, input$u_vis %in% c("Team", "Coaches"))
    id <- new_id()
    fname <- paste0(id, "_", sanitize_name(f$name[1]))
    dir.create(REPORTS_DIR, showWarnings = FALSE, recursive = TRUE)
    file.copy(f$datapath[1], file.path(REPORTS_DIR, fname), overwrite = TRUE)
    idx <- load_index()
    row <- data.frame(id = id, title = title, category = input$u_cat,
                      opponent = trimws(input$u_opp %||% ""), player = trimws(input$u_player %||% ""),
                      date = format(input$u_date %||% Sys.Date()), visibility = input$u_vis,
                      file = fname, notes = trimws(input$u_notes %||% ""),
                      uploaded_by = user()$username, uploaded_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
    save_index(rbind(idx, row))
    idx_bump(idx_bump() + 1)
    updateTextInput(session, "u_title", value = "")
    showNotification(paste("Added:", title), type = "message")
  })

  observeEvent(input$u_del, {
    req(staff())
    i <- input$u_table_rows_selected
    if (length(i) != 1) return(showNotification("Select a report first.", type = "warning"))
    pending$report <- admin_idx()$id[i]
    showModal(confirm_modal(paste("Delete", admin_idx()$title[i], "and its file?"), "u_del_ok"))
  })
  observeEvent(input$u_del_ok, {
    req(staff())
    target <- pending$report
    req(target)
    idx <- load_index()
    gone <- idx[idx$id == target, , drop = FALSE]
    for (fn in gone$file) {
      p <- file.path(REPORTS_DIR, basename(fn))
      if (file.exists(p)) file.remove(p)
    }
    save_index(idx[idx$id != target, , drop = FALSE])
    removeModal()
    idx_bump(idx_bump() + 1)
    showNotification("Report deleted.", type = "message")
  })

  # ---- TrackMan files ----
  tm_file_table <- reactive({
    req(staff())
    d <- tm_raw()
    files <- basename(trackman_files())
    if (length(files) == 0) {
      return(data.frame(File = character(), Date = character(), Game = character(), Pitches = integer()))
    }
    if (is.null(d)) {
      return(data.frame(File = files, Date = "", Game = "", Pitches = 0L))
    }
    info <- d |>
      group_by(SourceFile) |>
      summarise(Date = format(min(GameDate, na.rm = TRUE)),
                Game = paste(first(AwayTeam), "at", first(HomeTeam)),
                Pitches = n(), .groups = "drop")
    out <- data.frame(File = files) |> left_join(info, by = c("File" = "SourceFile"))
    out$Pitches[is.na(out$Pitches)] <- 0L
    out[order(out$Date, decreasing = TRUE), , drop = FALSE]
  })

  output$t_table <- renderDT({
    datatable(tm_file_table(), rownames = FALSE, selection = "single",
              options = list(dom = "tip", pageLength = 15, ordering = FALSE,
                             language = list(emptyTable = "No TrackMan files yet.")))
  })

  observeEvent(input$t_add, {
    req(staff())
    f <- input$t_files
    if (is.null(f)) return(showNotification("Choose one or more CSV files.", type = "warning"))
    bad <- character()
    added <- 0
    unk_names <- character()
    unk_codes <- character()
    dir.create(TRACKMAN_DIR, showWarnings = FALSE, recursive = TRUE)
    for (i in seq_len(nrow(f))) {
      miss <- trackman_missing_cols(f$datapath[i])
      if (length(miss) > 0) {
        bad <- c(bad, paste0(f$name[i], " (missing ", paste(miss, collapse = ", "), ")"))
        next
      }
      unk <- trackman_unknowns(f$datapath[i])
      unk_names <- c(unk_names, unk$names)
      unk_codes <- c(unk_codes, unk$codes)
      nm <- sanitize_name(f$name[i])
      if (!grepl("\\.csv$", nm, ignore.case = TRUE)) nm <- paste0(nm, ".csv")
      file.copy(f$datapath[i], file.path(TRACKMAN_DIR, nm), overwrite = TRUE)
      added <- added + 1
    }
    if (added > 0) showNotification(sprintf("Added %d TrackMan file(s). They show up within a few seconds.", added),
                                    type = "message")
    if (length(bad) > 0) showNotification(paste("Not added:", paste(bad, collapse = "; ")),
                                          type = "error", duration = 15)
    if (length(unk_names) > 0) {
      showNotification(paste("In TrackMan but not on the roster:", paste(sort(unique(unk_names)), collapse = ", "),
                             ". Fix the roster's Name in TrackMan (or the file) so stats don't split."),
                       type = "warning", duration = 20)
    }
    if (length(unk_codes) > 0) {
      showNotification(paste("TrackMan team codes not in Teams:", paste(sort(unique(unk_codes)), collapse = ", "),
                             ". Add them to that team's TrackMan codes."), type = "warning", duration = 20)
    }
  })

  observeEvent(input$t_del, {
    req(staff())
    i <- input$t_table_rows_selected
    if (length(i) != 1) return(showNotification("Select a file first.", type = "warning"))
    pending$tm <- tm_file_table()$File[i]
    showModal(confirm_modal(paste("Delete", tm_file_table()$File[i], "from the season?"), "t_del_ok"))
  })
  observeEvent(input$t_del_ok, {
    req(staff())
    fn <- pending$tm
    req(fn, file.exists(file.path(TRACKMAN_DIR, basename(fn))))
    file.remove(file.path(TRACKMAN_DIR, basename(fn)))
    removeModal()
    showNotification("TrackMan file deleted.", type = "message")
  })

  # ---- Schedule ----
  observeEvent(input$s_add, {
    req(staff())
    opp <- trimws(input$s_opp %||% "")
    if (opp == "" || is.null(input$s_date)) return(showNotification("Add a date and opponent.", type = "warning"))
    s <- load_schedule()
    base <- make_game_ids(input$s_date, opp)
    gid <- base
    n <- 2
    while (gid %in% s$game_id) {
      gid <- paste0(base, "_G", n)
      n <- n + 1
    }
    row <- data.frame(game_id = gid, date = as.Date(input$s_date), time = trimws(input$s_time %||% ""),
                      opponent = opp, home_away = input$s_ha, location = trimws(input$s_loc %||% ""),
                      result = "")
    save_schedule(rbind(s[, SCHEDULE_COLS], row))
    make_game_folders(row)
    sched_bump(sched_bump() + 1)
    updateTextInput(session, "s_opp", value = "")
    showNotification(paste("Added game:", gid), type = "message")
  })

  output$s_table <- renderDT({
    req(staff())
    s <- schedule()
    datatable(data.frame(Date = format(s$date, "%Y-%m-%d"), Opponent = s$opponent,
                         `Home/Away` = s$home_away, Time = s$time, Location = s$location,
                         Result = s$result, check.names = FALSE),
              rownames = FALSE, selection = "single",
              editable = list(target = "cell", disable = list(columns = c(0, 1, 2))),
              options = list(dom = "tip", pageLength = 15, ordering = FALSE))
  })

  observeEvent(input$s_table_cell_edit, {
    req(staff())
    e <- input$s_table_cell_edit
    col <- c("date", "opponent", "home_away", "time", "location", "result")[e$col + 1]
    req(col %in% c("time", "location", "result"))
    s <- load_schedule()
    req(e$row >= 1, e$row <= nrow(s))
    s[[col]][e$row] <- trimws(as.character(e$value))
    save_schedule(s)
    sched_bump(sched_bump() + 1)
  })

  observeEvent(input$s_remove, {
    req(staff())
    i <- input$s_table_rows_selected
    if (length(i) != 1) return(showNotification("Select a game first.", type = "warning"))
    s <- schedule()
    pending$game <- s$game_id[i]
    showModal(confirm_modal(paste0("Remove ", format(s$date[i], "%b %d"), " ", s$matchup[i],
                                   " from the schedule? Its report files stay on disk."), "s_remove_ok"))
  })
  observeEvent(input$s_remove_ok, {
    req(staff())
    s <- load_schedule()
    req(pending$game, pending$game %in% s$game_id)
    save_schedule(s[s$game_id != pending$game, , drop = FALSE])
    removeModal()
    sched_bump(sched_bump() + 1)
    showNotification("Game removed.", type = "message")
  })

  observeEvent(input$s_replace, {
    req(staff())
    f <- input$s_csv
    if (is.null(f)) return(showNotification("Choose a CSV file.", type = "warning"))
    new <- tryCatch(readr::read_csv(f$datapath[1], col_types = readr::cols(.default = "c"),
                                    na = character(), progress = FALSE), error = function(e) NULL)
    need_cols <- c("date", "opponent", "home_away")
    if (is.null(new) || !all(need_cols %in% names(new))) {
      return(showNotification("The CSV needs at least these columns: date, opponent, home_away.",
                              type = "error", duration = 10))
    }
    tmp <- tempfile(fileext = ".csv")
    readr::write_csv(new, tmp)
    s <- load_schedule(tmp)
    if (nrow(s) == 0) return(showNotification("No games with a readable date in that file.", type = "error"))
    save_schedule(s)
    make_game_folders(s)
    sched_bump(sched_bump() + 1)
    showNotification(sprintf("Schedule replaced: %d games.", nrow(s)), type = "message")
  })

  # ---- Logins (admin only) ----
  admin_users <- reactive({
    req(is_admin(user()))
    users_bump()
    load_users()
  })

  output$l_table <- renderDT({
    u <- admin_users()
    datatable(data.frame(Username = u$username, Name = u$name, Role = u$role,
                         `Name in TrackMan` = u$tm_name, check.names = FALSE),
              rownames = FALSE, selection = "single",
              options = list(dom = "ftip", pageLength = 15, ordering = FALSE))
  })

  observeEvent(input$l_save, {
    me <- user()
    req(is_admin(me))
    un <- trimws(input$l_user %||% "")
    nm <- trimws(input$l_name %||% "")
    role <- input$l_role
    tmn <- trimws(input$l_tm %||% "")
    pw <- input$l_pass %||% ""
    if (!valid_username(un)) return(showNotification("Username: letters, numbers, . _ - only.", type = "warning"))
    if (nm == "") return(showNotification("Add the full name.", type = "warning"))
    if (!role %in% c("player", "coach", "admin")) return()
    if (nchar(pw) < 6) return(showNotification("Password needs 6 or more characters.", type = "warning"))
    if (is_owner_name(un)) {
      if (!is_owner_name(me$username)) {
        return(showNotification("Only the owner can change the owner login.", type = "error"))
      }
      role <- "admin"
    }
    if (tmn == "") tmn <- nm
    u <- load_users()
    u <- u[tolower(u$username) != tolower(un), , drop = FALSE]
    u <- rbind(u, data.frame(username = un, name = nm, role = role,
                             hash = sodium::password_store(pw), tm_name = tmn))
    save_users(u)
    users_bump(users_bump() + 1)
    updateTextInput(session, "l_pass", value = "")
    showNotification(paste("Saved login:", un), type = "message")
    if (role == "player") {
      d <- tm_raw()
      known <- if (is.null(d)) character() else unique(c(d$Pitcher, d$Batter))
      if (!tmn %in% known) {
        showNotification(paste0("Saved, but '", tmn, "' isn't in any TrackMan file yet. ",
                                "Check the spelling matches TrackMan."), type = "warning", duration = 10)
      }
    }
  })

  observeEvent(input$l_remove, {
    me <- user()
    req(is_admin(me))
    i <- input$l_table_rows_selected
    if (length(i) != 1) return(showNotification("Select a login first.", type = "warning"))
    u <- admin_users()
    target <- u$username[i]
    if (is_owner_name(target)) return(showNotification("The owner login can't be removed.", type = "error"))
    if (tolower(target) == tolower(me$username)) {
      return(showNotification("You can't remove your own login.", type = "error"))
    }
    pending$login <- target
    showModal(confirm_modal(paste("Remove the login", target, "?"), "l_remove_ok"))
  })
  observeEvent(input$l_remove_ok, {
    me <- user()
    req(is_admin(me))
    target <- pending$login
    req(target)
    req(!is_owner_name(target), tolower(target) != tolower(me$username))
    u <- load_users()
    save_users(u[tolower(u$username) != tolower(target), , drop = FALSE])
    removeModal()
    users_bump(users_bump() + 1)
    showNotification(paste("Removed:", target), type = "message")
  })

  # ---- Publish (admin, laptop only) ----
  observeEvent(input$pub_btn, {
    req(is_admin(user()), !on_server())
    id <- showNotification("Publishing...", duration = NULL, type = "message")
    res <- tryCatch({
      source("deploy.R", local = new.env())
      "ok"
    }, error = function(e) conditionMessage(e))
    removeNotification(id)
    if (identical(res, "ok")) showNotification("Published to the website.", type = "message")
    else showNotification(paste("Publish failed:", res), type = "error", duration = NULL)
  })
}
