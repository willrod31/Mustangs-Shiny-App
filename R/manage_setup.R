# Add & manage > Season setup: teams, rosters, league schedule, logins from the
# roster and clearing demo data. Loading, validation and saving live in R/setup.R.

import_block <- function(k, mode_default, what) {
  div(class = "import-block mb-3",
      tags$h6(class = "fw-bold", paste("Import", what)),
      div(class = "d-flex flex-wrap gap-3 align-items-end",
          downloadButton(paste0("ss_", k, "_tpl"), "Download template", class = "btn-outline-secondary btn-sm mb-3"),
          div(style = "min-width:260px", fileInput(paste0("ss_", k, "_file"), "Upload CSV", accept = ".csv")),
          radioButtons(paste0("ss_", k, "_mode"), "When importing", choices = c("Replace", "Append"),
                       selected = mode_default, inline = TRUE)),
      uiOutput(paste0("ss_", k, "_problems")),
      uiOutput(paste0("ss_", k, "_preview_ui")))
}

season_setup_panel <- function(u) {
  pills <- list(
    nav_panel("Teams",
      import_block("teams", "Replace", "teams"),
      tags$h6(class = "fw-bold", "League teams"),
      p(class = "small-note", "Double-click name, short name, TrackMan codes or division to edit. Separate several TrackMan codes with ;"),
      DTOutput("ss_teams_tbl", height = "auto"),
      actionButton("ss_team_rm", "Remove selected team", icon = icon("trash"), class = "btn-outline-danger btn-sm mt-2 mb-3"),
      tags$h6(class = "fw-bold", "Add a team"),
      layout_columns(col_widths = breakpoints(sm = 12, md = c(2, 3, 2, 2, 2, 1)),
                     textInput("ss_t_id", "team_id", placeholder = "WIL"),
                     textInput("ss_t_name", "Name", placeholder = "Wilson Tobs"),
                     textInput("ss_t_short", "Short name", placeholder = "Wilson"),
                     textInput("ss_t_codes", "TrackMan codes", placeholder = "WIL_TOB"),
                     textInput("ss_t_div", "Division"),
                     checkboxInput("ss_t_us", "Us", FALSE)),
      actionButton("ss_t_add", "Add team", icon = icon("plus"), class = "btn-primary")),
    nav_panel("Rosters",
      import_block("rosters", "Append", "rosters (one file can cover any number of teams)"),
      selectInput("ss_r_team", "Team", choices = NULL, width = "300px"),
      p(class = "small-note", "Double-click a cell to edit. Remove sets a player to Inactive; Delete permanently is for mistakes."),
      DTOutput("ss_roster_tbl", height = "auto"),
      div(class = "d-flex flex-wrap gap-2 mt-2 mb-3",
          actionButton("ss_r_inactive", "Remove player (set Inactive)", icon = icon("user-slash"), class = "btn-outline-secondary btn-sm"),
          actionButton("ss_r_delete", "Delete permanently", icon = icon("trash"), class = "btn-outline-danger btn-sm")),
      tags$h6(class = "fw-bold", "Add a player"),
      layout_columns(col_widths = breakpoints(sm = 12, md = c(3, 3, 1, 1, 1, 1, 2)),
                     textInput("ss_p_name", "Name", placeholder = "Jace Hollis"),
                     textInput("ss_p_tm", "Name in TrackMan", placeholder = "Hollis, Jace"),
                     textInput("ss_p_num", "#"),
                     textInput("ss_p_pos", "Pos", placeholder = "OF"),
                     selectInput("ss_p_bats", "B", choices = c("", "R", "L", "S")),
                     selectInput("ss_p_throws", "T", choices = c("", "R", "L")),
                     textInput("ss_p_school", "School")),
      actionButton("ss_p_add", "Add player", icon = icon("user-plus"), class = "btn-primary")),
    nav_panel("League schedule",
      import_block("league", "Replace", "the league schedule"),
      uiOutput("ss_league_summary"),
      actionButton("ss_build", "Build our schedule", icon = icon("calendar-plus"), class = "btn-primary mt-2"),
      p(class = "small-note mt-2", "Adds our league games to the Schedule tab. Existing games keep their id, result and report folder; only time and location are updated."))
  )
  if (is_admin(u)) {
    pills <- c(pills, list(
      nav_panel("Logins from roster",
        p("Our active roster players who don't have a login yet (matched on Name in TrackMan):"),
        DTOutput("ss_nologin_tbl", height = "auto"),
        actionButton("ss_make_logins", "Create logins", icon = icon("users"), class = "btn-primary mt-2"),
        uiOutput("ss_new_logins")),
      nav_panel("Clear demo data",
        p("Removes everything scripts/make_demo_data.R created: demo TrackMan files, demo games and their report folders and box scores, demo library reports, the demo logins (admin, coach, player, pitcher), and the demo teams, rosters and league schedule. The owner login and anything you added yourself are kept."),
        textInput("ss_clear_text", "Type CLEAR to confirm", width = "220px"),
        actionButton("ss_clear", "Clear demo data", icon = icon("broom"), class = "btn-danger"),
        uiOutput("ss_clear_result"))
    ))
  }
  nav_panel("Season setup", do.call(navset_pill, c(list(id = "ss_tabs"), pills)))
}

setup_checklist_ui <- function(status) {
  div(class = "alert alert-light border mb-3 setup-checklist",
      tags$strong("Season setup checklist"),
      tags$ol(class = "mb-0 mt-1", lapply(names(status), function(nm) {
        tags$li(class = if (status[[nm]]) "text-success" else "",
                icon(if (status[[nm]]) "square-check" else "square"), " ", nm)
      })),
      p(class = "small-note mb-0 mt-1", "Work through these in Season setup below. Each item ticks off when it's done."))
}

setup_server <- function(input, output, session, user, setup_bump, sched_bump, users_bump_ext = NULL) {
  staff <- reactive(is_staff(user()))
  bump <- function() setup_bump(setup_bump() + 1)
  pending <- reactiveValues()   # what a confirm dialog will delete, captured when it opens
  teams <- reactive({ setup_bump(); load_teams() })
  rosters <- reactive({ setup_bump(); load_rosters() })

  read_upload <- function(f) {
    if (is.null(f)) return(NULL)
    tryCatch(as.data.frame(readr::read_csv(f$datapath[1], col_types = readr::cols(.default = "c"),
                                           na = character(), progress = FALSE, show_col_types = FALSE)),
             error = function(e) data.frame())
  }
  problems_ui <- function(p) {
    if (length(p) == 0) return(NULL)
    div(class = "alert alert-danger py-2",
        tags$strong("Nothing was saved. Fix these and upload again:"),
        tags$ul(class = "mb-0", lapply(p, tags$li)))
  }

  # ---- Generic import (teams, rosters, league) ----
  parsed <- list()
  parsed$teams <- reactive({
    d <- read_upload(input$ss_teams_file)
    if (is.null(d)) return(NULL)
    p <- validate_teams(d)
    clean <- if (length(p) == 0) clean_import(d, TEAM_COLS) else NULL
    if (!is.null(clean) && identical(input$ss_teams_mode, "Append")) {
      p <- validate_teams(rbind(save_ready_teams(teams()), clean))
    }
    list(data = clean, problems = p, notes = character())
  })
  parsed$rosters <- reactive({
    d <- read_upload(input$ss_rosters_file)
    if (is.null(d)) return(NULL)
    p <- validate_rosters(d, teams())
    notes <- character()
    clean <- NULL
    if (length(p) == 0) {
      clean <- clean_import(d, ROSTER_COLS)
      blank <- clean$tm_name == ""
      if (any(blank)) {
        clean$tm_name[blank] <- last_first(clean$name[blank])
        notes <- sprintf("%d blank Name in TrackMan filled as 'Last, First'. Check them against the first TrackMan file.", sum(blank))
      }
      clean$bats <- toupper(clean$bats)
      clean$throws <- toupper(clean$throws)
      clean$status[clean$status == ""] <- "Active"
      ids <- teams()$team_id
      clean$team_id <- ids[match(toupper(clean$team_id), toupper(ids))]
    }
    list(data = clean, problems = p, notes = notes)
  })
  parsed$league <- reactive({
    d <- read_upload(input$ss_league_file)
    if (is.null(d)) return(NULL)
    p <- validate_league(d, teams())
    clean <- NULL
    if (length(p) == 0) {
      clean <- clean_import(d, LEAGUE_COLS)
      clean$date <- parse_tm_date(clean$date)
      ids <- teams()$team_id
      clean$home_team <- ids[match(toupper(clean$home_team), toupper(ids))]
      clean$away_team <- ids[match(toupper(clean$away_team), toupper(ids))]
    }
    list(data = clean, problems = p, notes = character())
  })

  for (kk in c("teams", "rosters", "league")) local({
    k <- kk
    output[[paste0("ss_", k, "_tpl")]] <- downloadHandler(
      filename = function() paste0(k, "_template.csv"),
      content = function(file) readr::write_csv(template_csv(k), file, na = ""))
    output[[paste0("ss_", k, "_problems")]] <- renderUI({
      req(staff())
      x <- parsed[[k]]()
      req(x)
      problems_ui(x$problems)
    })
    output[[paste0("ss_", k, "_preview_ui")]] <- renderUI({
      req(staff())
      x <- parsed[[k]]()
      req(x, length(x$problems) == 0)
      tagList(
        if (length(x$notes) > 0) div(class = "alert alert-info py-2", x$notes),
        p(class = "small-note", sprintf("Preview: %d rows will be %s.", nrow(x$data),
                                        if (identical(input[[paste0("ss_", k, "_mode")]], "Append")) "added" else "saved, replacing what's there")),
        DTOutput(paste0("ss_", k, "_preview"), height = "auto"),
        actionButton(paste0("ss_", k, "_import"), "Import", icon = icon("file-import"), class = "btn-primary mt-2"))
    })
    output[[paste0("ss_", k, "_preview")]] <- renderDT({
      x <- parsed[[k]]()
      req(x$data)
      d <- x$data
      if ("date" %in% names(d)) d$date <- format(d$date)
      datatable(d, rownames = FALSE, selection = "none",
                options = list(dom = "tip", pageLength = 8, scrollX = TRUE, ordering = FALSE))
    })
    observeEvent(input[[paste0("ss_", k, "_import")]], {
      req(staff())
      x <- parsed[[k]]()
      req(x, length(x$problems) == 0, x$data)
      append <- identical(input[[paste0("ss_", k, "_mode")]], "Append")
      new <- x$data
      if (k == "teams") {
        out <- if (append) rbind(save_ready_teams(load_teams()), new) else new
        save_teams(out)
      } else if (k == "rosters") {
        if (append) {
          old <- load_rosters()
          key <- function(d) paste(toupper(d$team_id), tolower(d$name))
          out <- rbind(old[!key(old) %in% key(new), , drop = FALSE], new)
        } else out <- new
        save_rosters(out)
      } else {
        out <- if (append) rbind(load_league(), new) else new
        out <- out[!duplicated(paste(out$date, out$time, toupper(out$home_team), toupper(out$away_team))), , drop = FALSE]
        save_league(out)
      }
      bump()
      showNotification(sprintf("Imported %d %s rows.", nrow(new), k), type = "message")
    })
  })

  # ---- Teams ----
  output$ss_teams_tbl <- renderDT({
    req(staff())
    t <- teams()
    datatable(data.frame(team_id = t$team_id, Name = t$name, `Short name` = t$short_name,
                         `TrackMan codes` = t$trackman_codes, Division = t$division,
                         Us = ifelse(t$is_us, "Yes", ""), check.names = FALSE),
              rownames = FALSE, selection = "single",
              editable = list(target = "cell", disable = list(columns = c(0, 5))),
              options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE,
                             language = list(emptyTable = "No teams yet.")))
  })
  observeEvent(input$ss_teams_tbl_cell_edit, {
    req(staff())
    e <- input$ss_teams_tbl_cell_edit
    t <- load_teams()
    col <- c("team_id", "name", "short_name", "trackman_codes", "division", "is_us")[e$col + 1]
    req(col %in% c("name", "short_name", "trackman_codes", "division"), e$row >= 1, e$row <= nrow(t))
    v <- trimws(as.character(e$value))
    if (col %in% c("name", "short_name") && v == "") return(showNotification("That can't be blank.", type = "warning"))
    t[[col]][e$row] <- v
    save_teams(t)
    bump()
  })
  observeEvent(input$ss_t_add, {
    req(staff())
    new <- data.frame(team_id = trimws(input$ss_t_id), name = trimws(input$ss_t_name),
                      short_name = trimws(input$ss_t_short), trackman_codes = trimws(input$ss_t_codes),
                      division = trimws(input$ss_t_div), is_us = if (isTRUE(input$ss_t_us)) "TRUE" else "FALSE")
    all <- rbind(save_ready_teams(load_teams()), new)
    p <- validate_teams(all)
    p <- p[!grepl("^No row has is_us", p)]   # fine while teams are added one at a time
    if (length(p) > 0) return(showNotification(paste(p, collapse = "; "), type = "error", duration = 10))
    save_teams(all)
    bump()
    for (id in c("ss_t_id", "ss_t_name", "ss_t_short", "ss_t_codes", "ss_t_div")) updateTextInput(session, id, value = "")
    showNotification(paste("Added team:", new$name), type = "message")
  })
  observeEvent(input$ss_team_rm, {
    req(staff())
    i <- input$ss_teams_tbl_rows_selected
    t <- teams()
    if (length(i) != 1 || i > nrow(t)) return(showNotification("Select a team first.", type = "warning"))
    id <- t$team_id[i]
    nr <- sum(toupper(load_rosters()$team_id) == toupper(id))
    l <- load_league()
    ng <- sum(toupper(l$home_team) == toupper(id) | toupper(l$away_team) == toupper(id))
    msg <- paste0("Remove ", t$name[i], "?")
    if (nr + ng > 0) msg <- paste0(msg, " This leaves behind ", nr, " roster rows and ", ng,
                                   " league games that point to it (they stay in their files).")
    pending$team <- id
    showModal(confirm_modal(msg, "ss_team_rm_ok"))
  })
  observeEvent(input$ss_team_rm_ok, {
    req(staff())
    t <- load_teams()
    req(pending$team, pending$team %in% t$team_id)
    save_teams(t[t$team_id != pending$team, , drop = FALSE])
    removeModal()
    bump()
    showNotification("Team removed.", type = "message")
  })

  # ---- Rosters ----
  observe({
    req(staff())
    t <- teams()
    t <- t[order(!t$is_us, t$name), , drop = FALSE]
    cur <- isolate(input$ss_r_team)
    updateSelectInput(session, "ss_r_team", choices = setNames(t$team_id, t$name),
                      selected = if (!is.null(cur) && cur %in% t$team_id) cur else t$team_id[1])
  })
  team_roster_rows <- reactive({
    r <- rosters()
    which(toupper(r$team_id) == toupper(input$ss_r_team %||% ""))
  })
  output$ss_roster_tbl <- renderDT({
    req(staff())
    r <- rosters()[team_roster_rows(), setdiff(ROSTER_COLS, "team_id"), drop = FALSE]
    datatable(r, rownames = FALSE, selection = "single", editable = list(target = "cell"),
              options = list(dom = "ft", paging = FALSE, ordering = FALSE, scrollX = TRUE,
                             language = list(emptyTable = "No players on this roster yet.")))
  })
  observeEvent(input$ss_roster_tbl_cell_edit, {
    req(staff())
    e <- input$ss_roster_tbl_cell_edit
    rows <- team_roster_rows()
    req(e$row >= 1, e$row <= length(rows))
    col <- setdiff(ROSTER_COLS, "team_id")[e$col + 1]
    v <- trimws(as.character(e$value))
    if (col == "bats" && !toupper(v) %in% c("", "R", "L", "S")) return(showNotification("Bats: R, L or S.", type = "warning"))
    if (col == "throws" && !toupper(v) %in% c("", "R", "L")) return(showNotification("Throws: R or L.", type = "warning"))
    if (col == "status" && !v %in% c("Active", "Inactive")) return(showNotification("Status: Active or Inactive.", type = "warning"))
    if (col == "name" && v == "") return(showNotification("Name can't be blank.", type = "warning"))
    if (col %in% c("bats", "throws")) v <- toupper(v)
    r <- load_rosters()
    r[[col]][rows[e$row]] <- v
    save_rosters(r)
    bump()
  })
  observeEvent(input$ss_p_add, {
    req(staff())
    nm <- trimws(input$ss_p_name %||% "")
    if (nm == "" || is.null(input$ss_r_team)) return(showNotification("Pick a team and type a name.", type = "warning"))
    tmn <- trimws(input$ss_p_tm %||% "")
    if (tmn == "") tmn <- last_first(nm)
    r <- load_rosters()
    r <- rbind(r, data.frame(team_id = input$ss_r_team, name = nm, tm_name = tmn,
                             number = trimws(input$ss_p_num), position = toupper(trimws(input$ss_p_pos)),
                             bats = input$ss_p_bats, throws = input$ss_p_throws,
                             school = trimws(input$ss_p_school), class_year = "", status = "Active"))
    save_rosters(r)
    bump()
    for (id in c("ss_p_name", "ss_p_tm", "ss_p_num", "ss_p_pos", "ss_p_school")) updateTextInput(session, id, value = "")
    showNotification(paste0("Added ", nm, " (TrackMan: ", tmn, ")"), type = "message")
  })
  observeEvent(input$ss_r_inactive, {
    req(staff())
    i <- input$ss_roster_tbl_rows_selected
    rows <- team_roster_rows()
    if (length(i) != 1 || i > length(rows)) return(showNotification("Select a player first.", type = "warning"))
    r <- load_rosters()
    r$status[rows[i]] <- "Inactive"
    save_rosters(r)
    bump()
    showNotification(paste(r$name[rows[i]], "set to Inactive."), type = "message")
  })
  observeEvent(input$ss_r_delete, {
    req(staff())
    i <- input$ss_roster_tbl_rows_selected
    rows <- team_roster_rows()
    if (length(i) != 1 || i > length(rows)) return(showNotification("Select a player first.", type = "warning"))
    pending$player <- c(rosters()$team_id[rows[i]], rosters()$name[rows[i]])
    showModal(confirm_modal(paste("Delete", rosters()$name[rows[i]], "from the roster for good?"), "ss_r_delete_ok"))
  })
  observeEvent(input$ss_r_delete_ok, {
    req(staff())
    pk <- pending$player
    req(length(pk) == 2)
    r <- load_rosters()
    hit <- which(r$team_id == pk[1] & r$name == pk[2])
    req(length(hit) >= 1)
    save_rosters(r[-hit[1], , drop = FALSE])
    removeModal()
    bump()
    showNotification("Player deleted.", type = "message")
  })

  # ---- League schedule + Build our schedule ----
  output$ss_league_summary <- renderUI({
    req(staff())
    setup_bump()
    l <- load_league()
    if (nrow(l) == 0) return(p(class = "small-note", "No league schedule imported yet."))
    p(class = "small-note", sprintf("League schedule: %d games, %s to %s.", nrow(l),
                                    format(min(l$date), "%b %d"), format(max(l$date), "%b %d")))
  })
  build_plan <- reactiveVal(NULL)
  observeEvent(input$ss_build, {
    req(staff())
    plan <- tryCatch(plan_our_schedule(), error = function(e) e)
    if (inherits(plan, "error")) return(showNotification(conditionMessage(plan), type = "error"))
    build_plan(plan)
    showModal(modalDialog(
      title = "Build our schedule",
      p(sprintf("%d new games, %d updated, %d removed.", plan$new, plan$updated, plan$removed)),
      p(class = "small-note", "Existing game ids, results and report folders are kept."),
      easyClose = TRUE,
      footer = tagList(modalButton("Cancel"),
                       actionButton("ss_build_ok", "Build it", class = "btn-primary"))))
  })
  observeEvent(input$ss_build_ok, {
    req(staff())
    plan <- req(build_plan())
    save_schedule(plan$schedule)
    make_game_folders(load_schedule())
    removeModal()
    sched_bump(sched_bump() + 1)
    bump()
    showNotification(sprintf("Schedule built: %d new games, %d updated.", plan$new, plan$updated), type = "message")
  })

  # ---- Logins from roster (admin) ----
  new_logins <- reactiveVal(NULL)   # in memory only, shown once
  output$ss_nologin_tbl <- renderDT({
    req(is_admin(user()))
    setup_bump()
    r <- roster_without_login()
    datatable(data.frame(Name = r$name, `Name in TrackMan` = r$tm_name, `#` = r$number,
                         Pos = r$position, check.names = FALSE),
              rownames = FALSE, selection = "none",
              options = list(dom = "t", paging = FALSE, ordering = FALSE,
                             language = list(emptyTable = "Every active player on our roster has a login.")))
  })
  observeEvent(input$ss_make_logins, {
    req(is_admin(user()))
    r <- roster_without_login()
    if (nrow(r) == 0) return(showNotification("Everyone already has a login.", type = "message"))
    u <- load_users()
    made <- data.frame(name = character(), username = character(), password = character())
    for (i in seq_len(nrow(r))) {
      un <- make_username(r$name[i], u$username)
      pw <- temp_password()
      u <- rbind(u, data.frame(username = un, name = r$name[i], role = "player",
                               hash = sodium::password_store(pw), tm_name = r$tm_name[i]))
      made <- rbind(made, data.frame(name = r$name[i], username = un, password = pw))
    }
    save_users(u)
    new_logins(made)
    bump()
    showNotification(sprintf("Created %d logins.", nrow(made)), type = "message")
  })
  output$ss_new_logins <- renderUI({
    m <- new_logins()
    req(is_admin(user()), m)
    div(class = "mt-3",
        div(class = "alert alert-warning py-2",
            "These temporary passwords are shown only now and are not saved anywhere. Download the CSV, send each player his login, then delete the file. Players can't reset their own passwords; reset them in Logins."),
        tableOutput("ss_new_logins_tbl"),
        downloadButton("ss_new_logins_csv", "Download CSV", class = "btn-primary btn-sm"),
        actionButton("ss_new_logins_hide", "Hide passwords", class = "btn-outline-secondary btn-sm ms-2"))
  })
  output$ss_new_logins_tbl <- renderTable({
    m <- req(new_logins())
    data.frame(Name = m$name, Username = m$username, `Temporary password` = m$password, check.names = FALSE)
  })
  output$ss_new_logins_csv <- downloadHandler(
    filename = function() "new_logins.csv",
    content = function(file) {
      req(is_admin(user()))
      m <- req(new_logins())
      # Written only to the download stream Shiny hands back to the browser.
      readr::write_csv(m, file)
    })
  observeEvent(input$ss_new_logins_hide, new_logins(NULL))

  # ---- Clear demo data (admin) ----
  clear_msg <- reactiveVal(NULL)
  observeEvent(input$ss_clear, {
    req(is_admin(user()))
    if (!identical(trimws(input$ss_clear_text %||% ""), "CLEAR")) {
      return(showNotification("Type CLEAR in the box first.", type = "warning"))
    }
    res <- clear_demo_data()
    clear_msg(res)
    updateTextInput(session, "ss_clear_text", value = "")
    bump()
    sched_bump(sched_bump() + 1)
    showNotification("Demo data cleared.", type = "message")
  })
  output$ss_clear_result <- renderUI({
    res <- req(clear_msg())
    div(class = "alert alert-success mt-3",
        tags$strong("Removed:"),
        tags$ul(class = "mb-0", lapply(names(res), function(n) tags$li(paste0(n, ": ", res[[n]])))))
  })
}

# teams with is_us as text, ready to bind with an imported (character) file
save_ready_teams <- function(t) {
  t$is_us <- ifelse(as_flag(t$is_us), "TRUE", "FALSE")
  t[, TEAM_COLS, drop = FALSE]
}
