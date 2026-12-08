# The Teams tab: every league team with its roster, our games against it, its
# scouting reports and the pitchers we've seen; plus the whole league schedule.

teams_ui <- function() {
  nav_panel(
    "Teams", value = "teams", icon = icon("people-group"),
    layout_columns(
      col_widths = breakpoints(sm = 12, md = c(4, 8)),
      card(fill = FALSE,
           card_header("League teams"),
           actionLink("tm_league", "League schedule", icon = icon("calendar-days"), class = "mb-2 d-block"),
           DTOutput("teams_list", height = "auto")),
      uiOutput("team_page")
    )
  )
}

# Pitch characteristics only (never outcomes against our hitters), from the
# unfiltered TrackMan data, for one opponent's TrackMan codes.
pitchers_seen <- function(d, codes) {
  if (is.null(d) || nrow(d) == 0 || length(codes) == 0) return(NULL)
  x <- d[d$PitcherTeam %in% codes & !d$PitchType %in% c("Undefined", "Other"), , drop = FALSE]
  if (nrow(x) == 0) return(NULL)
  x |>
    dplyr::group_by(Pitcher) |>
    dplyr::mutate(total = dplyr::n(),
                  Throws = dplyr::first(stats::na.omit(PitcherThrows))) |>
    dplyr::group_by(Pitcher, Throws, total, Pitch = PitchType) |>
    dplyr::summarise(`Use%` = round(100 * dplyr::n() / dplyr::first(total), 1),
                     Velo = round(safe_mean(RelSpeed), 1), Max = round(safe_max(RelSpeed), 1),
                     Spin = round(safe_mean(SpinRate)),
                     IVB = round(safe_mean(InducedVertBreak), 1), HB = round(safe_mean(HorzBreak), 1),
                     .groups = "drop") |>
    dplyr::arrange(dplyr::desc(total), Pitcher, dplyr::desc(`Use%`)) |>
    dplyr::rename(`Pitches seen` = total) |>
    as.data.frame(check.names = FALSE)
}

teams_server <- function(input, output, session, user, teams_data, schedule, library_idx, tm_raw,
                         open_library_report, league_data) {

  teams_sorted <- reactive({
    t <- teams_data()
    t[order(!t$is_us, t$name), , drop = FALSE]
  })
  view <- reactiveVal("league")

  output$teams_list <- renderDT({
    req(user())
    t <- teams_sorted()
    validate(need(nrow(t) > 0, "No teams yet. Coaches add them in Add & manage > Season setup."))
    datatable(data.frame(Team = t$name, Division = t$division), rownames = FALSE,
              selection = "single",
              options = list(dom = "t", paging = FALSE, ordering = FALSE,
                             language = list(emptyTable = "No teams yet.")))
  })
  observeEvent(input$teams_list_rows_selected, {
    t <- teams_sorted()
    i <- input$teams_list_rows_selected
    if (length(i) == 1 && i <= nrow(t)) view(t$team_id[i])
  })
  observeEvent(input$tm_league, {
    view("league")
    DT::selectRows(DT::dataTableProxy("teams_list"), NULL)
  })

  cur_team <- reactive({
    v <- view()
    t <- teams_data()
    if (identical(v, "league") || !v %in% t$team_id) return(NULL)
    t[t$team_id == v, , drop = FALSE][1, ]
  })

  output$team_page <- renderUI({
    req(user())
    tt <- cur_team()
    if (is.null(tt)) {
      return(card(fill = FALSE,
        card_header("League schedule"),
        div(class = "d-flex flex-wrap gap-3",
            selectInput("lg_team", "Team", choices = c("All teams" = "All",
                                                       setNames(teams_sorted()$team_id, teams_sorted()$name)),
                        width = "220px"),
            radioButtons("lg_when", "Show", choices = c("Upcoming", "Played", "All"), inline = TRUE)),
        DTOutput("lg_table", height = "auto")))
    }
    tagList(
      card(fill = FALSE, card_body(
        tags$h3(class = "team-title mb-0", tt$name),
        div(class = "text-muted", paste(c(if (tt$division != "") paste(tt$division, "division"),
                                          if (tt$is_us) "Our team"), collapse = " | "))
      )),
      card(fill = FALSE,
           card_header(class = "d-flex justify-content-between align-items-center",
                       "Roster", checkboxInput("team_inactive", "Show inactive", value = FALSE)),
           DTOutput("team_roster", height = "auto")),
      dt_card(if (tt$is_us) "Our schedule" else paste("Our games against", tt$short_name),
              DTOutput("team_games", height = "auto")),
      card(fill = FALSE, card_header("Scouting reports"), uiOutput("team_reports")),
      if (!tt$is_us) card(fill = FALSE,
                          card_header("Pitchers we've seen"),
                          p(class = "small-note", "Pitch characteristics from our TrackMan files. Nothing here shows results against our hitters."),
                          uiOutput("team_seen"))
    )
  })

  output$team_roster <- renderDT({
    tt <- req(cur_team())
    r <- load_rosters()
    r <- r[toupper(r$team_id) == toupper(tt$team_id), , drop = FALSE]
    if (!isTRUE(input$team_inactive)) r <- r[r$status != "Inactive", , drop = FALSE]
    num <- suppressWarnings(as.integer(r$number))
    r <- r[order(is.na(num), num, r$name), , drop = FALSE]
    shown <- data.frame(`#` = r$number, Name = r$name, Pos = r$position,
                        `B/T` = ifelse(r$bats == "" & r$throws == "", "", paste0(r$bats, "/", r$throws)),
                        School = r$school, Class = r$class_year, check.names = FALSE)
    if (isTRUE(input$team_inactive)) shown$Status <- r$status
    datatable(shown, rownames = FALSE, selection = "none",
              options = list(dom = "ft", paging = FALSE, scrollX = TRUE,
                             language = list(search = "", searchPlaceholder = "Find a player",
                                             emptyTable = "No roster yet.")))
  })

  output$team_games <- renderDT({
    tt <- req(cur_team())
    s <- schedule()
    if (!tt$is_us) {
      keys <- tolower(gsub("[^A-Za-z0-9]", "", c(tt$short_name, tt$team_id, tt$name)))
      s <- s[tolower(gsub("[^A-Za-z0-9]", "", s$opponent)) %in% keys, , drop = FALSE]
    }
    datatable(data.frame(Date = format(s$date, "%a %b %d"), Game = s$matchup, Time = s$time,
                         Result = s$result), rownames = FALSE, selection = "none",
              options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE,
                             language = list(emptyTable = "No games scheduled.")))
  })

  output$team_reports <- renderUI({
    tt <- req(cur_team())
    idx <- library_idx()
    keys <- tolower(c(tt$short_name, tt$team_id, tt$name))
    idx <- idx[tolower(trimws(idx$opponent)) %in% keys & idx$opponent != "", , drop = FALSE]
    if (nrow(idx) == 0) return(p(class = "text-muted mb-0", "No scouting reports for this team yet."))
    tags$ul(class = "mb-0", lapply(seq_len(nrow(idx)), function(i) {
      tags$li(tags$a(href = "#", onclick = sprintf(
        "Shiny.setInputValue('open_lib_report', '%s', {priority: 'event'}); return false;", idx$id[i]),
        idx$title[i]), span(class = "text-muted small", paste0(" (", idx$category[i], ", ", idx$date[i], ")")))
    }))
  })

  output$team_seen <- renderUI({
    tt <- req(cur_team())
    t <- pitchers_seen(tm_raw(), split_codes(tt$trackman_codes))
    if (is.null(t)) return(p(class = "text-muted mb-0", "We haven't faced this team yet."))
    DTOutput("team_seen_tbl", height = "auto")
  })
  output$team_seen_tbl <- renderDT({
    tt <- req(cur_team())
    t <- req(pitchers_seen(tm_raw(), split_codes(tt$trackman_codes)))
    one_dec <- intersect(c("Use%", "Velo", "Max", "IVB", "HB"), names(t))
    datatable(t, rownames = FALSE, selection = "none",
              options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE)) |>
      formatRound(one_dec, 1)
  })

  # League view
  output$lg_table <- renderDT({
    req(user())
    l <- league_data()
    validate(need(nrow(l) > 0, "No league schedule yet."))
    t <- teams_data()
    nm <- function(id) {
      i <- match(toupper(id), toupper(t$team_id))
      ifelse(is.na(i) | t$short_name[i] == "", id, t$short_name[i])
    }
    played <- l$home_score != "" & l$away_score != ""
    when <- input$lg_when %||% "Upcoming"
    keep <- if (when == "Played") played else if (when == "Upcoming") !played else rep(TRUE, nrow(l))
    tf <- input$lg_team %||% "All"
    if (tf != "All") keep <- keep & (toupper(l$home_team) == toupper(tf) | toupper(l$away_team) == toupper(tf))
    l <- l[keep, , drop = FALSE]
    played <- played[keep]
    us <- our_team_row(t)
    ours <- if (is.null(us)) rep(FALSE, nrow(l)) else
      toupper(l$home_team) == toupper(us$team_id) | toupper(l$away_team) == toupper(us$team_id)
    o <- if (when == "Played") order(l$date, decreasing = TRUE) else order(l$date)
    shown <- data.frame(Date = format(l$date, "%a %b %d"), Time = l$time,
                        Game = paste(nm(l$away_team), "@", nm(l$home_team)),
                        Score = ifelse(played, paste0(l$away_score, "-", l$home_score), ""),
                        Location = l$location, ours = ours)[o, , drop = FALSE]
    datatable(shown, rownames = FALSE, selection = "none",
              options = list(dom = "tip", pageLength = 25, ordering = FALSE, scrollX = TRUE,
                             columnDefs = list(list(targets = 5, visible = FALSE)),
                             language = list(emptyTable = "No games match."))) |>
      formatStyle("ours", target = "row", fontWeight = styleEqual(TRUE, "700"),
                  backgroundColor = styleEqual(TRUE, paste0(BRAND$navy, "14")))
  })

  observeEvent(input$open_lib_report, open_library_report(input$open_lib_report))
}
