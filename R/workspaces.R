# The Pitching and Hitting workspaces (Analytics menu): a filter sidebar and
# sub-tabs built from our TrackMan files. Math and plots live in R/analysis.R.
# Players only ever get their own pitches, because everything starts from tm().

NO_TM_MSG <- "No TrackMan data yet. It shows up after the first game."
NO_ROWS   <- "No pitches match these filters."

ws_message <- function(id) uiOutput(id)

plot_card <- function(id, height = "400px") card(plotOutput(id, height = height))

pitching_ui <- function() {
  nav_panel(
    "Pitching", value = "pitching", icon = icon("baseball"),
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        open = "desktop",
        dateRangeInput("p_dates", "Date range", start = NULL, end = NULL),
        selectizeInput("p_pitcher", "Pitcher", choices = c("All pitchers")),
        radioButtons("p_side", "Batter side", choices = c("All", "Right", "Left"), inline = TRUE),
        selectInput("p_type", "Pitch type", choices = "All"),
        actionButton("p_reset", "Reset filters", icon = icon("rotate-left"), class = "btn-outline-secondary btn-sm")
      ),
      ws_message("p_msg"),
      conditionalPanel(
        "output.p_ok",
        navset_card_underline(
          id = "p_tabs",
          nav_panel("Leaderboard", value = "lb",
            div(class = "d-flex flex-wrap align-items-center gap-3",
                radioButtons("p_lb_view", NULL, choices = c("Stuff", "Results"), inline = TRUE),
                uiOutput("p_lb_dl")),
            uiOutput("p_lb_note"),
            DTOutput("p_lb", height = "auto")),
          nav_panel("Pitch shape", value = "shape",
            uiOutput("p_legend"),
            layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6, 6, 6)),
                           plotOutput("p_vs", height = "380px"), plotOutput("p_rel", height = "380px"),
                           plotOutput("p_mov", height = "380px"), plotOutput("p_loc", height = "380px"))),
          nav_panel("Heat maps", value = "heat",
            div(class = "d-flex flex-wrap gap-3",
                radioButtons("p_hm_metric", "Show", inline = TRUE,
                             choices = c("Pitches" = "pitches", "Swing%" = "swing", "Whiff%" = "whiff", "Avg EV" = "ev")),
                selectInput("p_hm_type", "Pitch type", choices = "All", width = "200px")),
            plotOutput("p_hm", height = "520px")),
          nav_panel("Trends", value = "trends",
            radioButtons("p_tr_metric", "Metric", choices = names(TREND_METRICS), inline = TRUE),
            plotOutput("p_tr", height = "420px")),
          nav_panel("Game report", value = "game",
            layout_columns(col_widths = breakpoints(sm = 12, md = c(6, 6)),
                           selectInput("p_gr_game", "Game", choices = NULL, width = "100%"),
                           selectInput("p_gr_pitcher", "Pitcher", choices = NULL, width = "100%")),
            card(fill = FALSE, card_header("Stat line"), tableOutput("p_gr_line")),
            dt_card("Pitch mix", DTOutput("p_gr_mix", height = "auto")),
            layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)),
                           plotOutput("p_gr_mov", height = "420px"), plotOutput("p_gr_loc", height = "420px")),
            plotOutput("p_gr_velo", height = "320px"),
            dt_card("Pitch by pitch", DTOutput("p_gr_log", height = "auto"))),
          nav_panel("Compare", value = "compare",
            p(class = "small-note", "Each side uses the sidebar's dates, batter side and pitch type, with its own pitcher."),
            layout_columns(
              col_widths = breakpoints(sm = 12, lg = c(6, 6)),
              div(selectInput("p_cmp_a", "Pitcher A", choices = NULL, width = "100%"),
                  dt_card("Pitch mix", DTOutput("p_cmp_mix_a", height = "auto")),
                  plotOutput("p_cmp_mov_a", height = "380px"), plotOutput("p_cmp_loc_a", height = "380px")),
              div(selectInput("p_cmp_b", "Pitcher B", choices = NULL, width = "100%"),
                  dt_card("Pitch mix", DTOutput("p_cmp_mix_b", height = "auto")),
                  plotOutput("p_cmp_mov_b", height = "380px"), plotOutput("p_cmp_loc_b", height = "380px"))))
        )
      )
    )
  )
}

hitting_ui <- function() {
  nav_panel(
    "Hitting", value = "hitting", icon = icon("bullseye"),
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        open = "desktop",
        dateRangeInput("h_dates", "Date range", start = NULL, end = NULL),
        selectizeInput("h_hitter", "Hitter", choices = c("All hitters")),
        radioButtons("h_hand", "Pitcher hand", choices = c("All", "Right", "Left"), inline = TRUE),
        selectInput("h_type", "Pitch type", choices = "All"),
        actionButton("h_reset", "Reset filters", icon = icon("rotate-left"), class = "btn-outline-secondary btn-sm")
      ),
      ws_message("h_msg"),
      conditionalPanel(
        "output.h_ok",
        navset_card_underline(
          id = "h_tabs",
          nav_panel("Leaderboard", value = "lb",
            div(class = "d-flex flex-wrap align-items-center gap-3",
                radioButtons("h_lb_view", NULL, choices = c("Batted ball", "Results"), inline = TRUE),
                uiOutput("h_lb_dl")),
            uiOutput("h_lb_note"),
            DTOutput("h_lb", height = "auto")),
          nav_panel("Batted balls", value = "bb",
            layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)),
                           plotOutput("h_evla", height = "420px"), plotOutput("h_spray", height = "420px"))),
          nav_panel("Heat maps", value = "heat",
            div(class = "d-flex flex-wrap gap-3",
                radioButtons("h_hm_metric", "Show", inline = TRUE,
                             choices = c("Pitches seen" = "pitches", "Swing%" = "swing", "Whiff%" = "whiff", "Avg EV" = "ev")),
                selectInput("h_hm_type", "Pitch type", choices = "All", width = "200px")),
            plotOutput("h_hm", height = "520px")),
          nav_panel("Swing decisions", value = "swing",
            layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)),
                           DTOutput("h_sd", height = "auto"), plotOutput("h_sd_plot", height = "360px"))),
          nav_panel("Game report", value = "game",
            layout_columns(col_widths = breakpoints(sm = 12, md = c(6, 6)),
                           selectInput("h_gr_game", "Game", choices = NULL, width = "100%"),
                           selectInput("h_gr_hitter", "Hitter", choices = NULL, width = "100%")),
            dt_card("Hitter summary", DTOutput("h_gr_sum", height = "auto")),
            plotOutput("h_gr_seen", height = "460px"),
            dt_card("Batted balls", DTOutput("h_gr_bb", height = "auto")))
        )
      )
    )
  )
}

small_dt <- function(df, ...) {
  datatable(df, rownames = FALSE, selection = "none",
            options = list(dom = "t", paging = FALSE, scrollX = TRUE, ...))
}

filter_dates <- function(d, dr) {
  if (is.null(d) || length(dr) != 2 || any(is.na(dr))) return(d)
  d[!is.na(d$GameDate) & d$GameDate >= dr[1] & d$GameDate <= dr[2], , drop = FALSE]
}

analytics_server <- function(input, output, session, user, tm, tm_raw, tm_stamp, season_box) {

  staff <- reactive(is_staff(user()))
  codes <- reactive({ tm_stamp(); our_team_codes() })
  cache_key <- reactive(list(user()$username, tm_stamp(), codes()))

  set_disabled <- function(ids, disabled) {
    session$sendCustomMessage("set_disabled", list(ids = ids, disabled = disabled))
  }

  # ============ PITCHING ============
  p_all <- reactive({
    d <- tm()
    if (is.null(d)) return(NULL)
    d <- d[d$PitcherTeam %in% codes() & !d$PitchType %in% c("Undefined", "Other"), , drop = FALSE]
    if (nrow(d) == 0) NULL else d
  })
  p_state <- reactive({
    req(user())
    if (is.null(tm_raw())) "none" else if (is.null(p_all())) "empty" else "ok"
  })
  output$p_ok <- reactive(identical(p_state(), "ok"))
  outputOptions(output, "p_ok", suspendWhenHidden = FALSE)
  output$p_msg <- renderUI({
    st <- p_state()
    if (st == "ok") return(NULL)
    card(card_body(p(class = "mb-0", if (st == "none") NO_TM_MSG else "You don't have any pitching data yet.")))
  })
  observe({
    st <- p_state()
    set_disabled(c("p_dates", "p_side", "p_type", "p_reset"), st != "ok")
    # a player's own name is always locked
    set_disabled("p_pitcher", st != "ok" || !staff())
  })

  observe({
    d <- p_all()
    req(d)
    rng <- range(d$GameDate, na.rm = TRUE)
    updateDateRangeInput(session, "p_dates", start = rng[1], end = rng[2])
  })
  observe({
    d <- p_all()
    u <- user()
    req(d, u)
    if (staff()) {
      ch <- c("All pitchers", player_choices(unique(d$Pitcher)))
      ch <- ch[ch == "All pitchers" | ch %in% d$Pitcher]
      lab <- c("All pitchers", display_names(ch[-1]))
      cur <- isolate(input$p_pitcher)
      updateSelectizeInput(session, "p_pitcher", choices = setNames(ch, lab),
                           selected = if (!is.null(cur) && cur %in% ch) cur else "All pitchers")
      cmp <- ch[-1]
      updateSelectInput(session, "p_cmp_a", choices = setNames(cmp, display_names(cmp)),
                        selected = isolate(input$p_cmp_a) %||% cmp[1])
      updateSelectInput(session, "p_cmp_b", choices = setNames(cmp, display_names(cmp)),
                        selected = isolate(input$p_cmp_b) %||% (if (length(cmp) > 1) cmp[2] else cmp[1]))
    } else {
      me <- unique(d$Pitcher)[1]
      updateSelectizeInput(session, "p_pitcher", choices = me, selected = me)
      set_disabled("p_pitcher", TRUE)
    }
  })
  observeEvent(input$p_reset, {
    d <- p_all()
    req(d)
    rng <- range(d$GameDate, na.rm = TRUE)
    updateDateRangeInput(session, "p_dates", start = rng[1], end = rng[2])
    if (staff()) updateSelectizeInput(session, "p_pitcher", selected = "All pitchers")
    updateRadioButtons(session, "p_side", selected = "All")
    updateSelectInput(session, "p_type", selected = "All")
  })

  p_one <- reactive(!is.null(input$p_pitcher) && input$p_pitcher != "All pitchers" && input$p_pitcher != "")
  p_dated <- reactive(filter_dates(p_all(), input$p_dates))
  p_person <- reactive({
    d <- p_dated()
    if (is.null(d)) return(NULL)
    if (p_one()) d <- d[d$Pitcher %in% input$p_pitcher, , drop = FALSE]
    d
  })
  p_by_side <- function(d) {
    side <- input$p_side %||% "All"
    if (is.null(d) || side == "All") return(d)
    d[d$BatterSide %in% side, , drop = FALSE]
  }
  p_by_type <- function(d, type) {
    if (is.null(d) || is.null(type) || type == "All") return(d)
    d[d$PitchType %in% type, , drop = FALSE]
  }
  p_notype <- reactive(p_by_side(p_person()))
  p_data <- reactive(p_by_type(p_notype(), input$p_type))

  observe({
    d <- p_person()
    types <- if (is.null(d)) character() else names(sort(table(d$PitchType), decreasing = TRUE))
    cur <- isolate(input$p_type)
    updateSelectInput(session, "p_type", choices = c("All", types),
                      selected = if (!is.null(cur) && cur %in% types) cur else "All")
    cur2 <- isolate(input$p_hm_type)
    updateSelectInput(session, "p_hm_type", choices = c("All", types),
                      selected = if (!is.null(cur2) && cur2 %in% types) cur2 else "All")
  })
  observeEvent(input$p_type, {
    d <- p_person()
    types <- if (is.null(d)) character() else names(sort(table(d$PitchType), decreasing = TRUE))
    updateSelectInput(session, "p_hm_type", choices = c("All", unique(c(types, setdiff(input$p_type, "All")))),
                      selected = input$p_type)
  })

  p_title <- function(what) {
    who <- if (p_one()) display_names(input$p_pitcher) else "All pitchers"
    side <- switch(input$p_side %||% "All", Right = "vs RHH", Left = "vs LHH", "")
    paste0(what, "\n", selection_label(who, side, input$p_dates, input$p_type))
  }
  p_rows <- function() {
    d <- p_data()
    validate(need(!is.null(d) && nrow(d) > 0, NO_ROWS))
    d
  }

  # Leaderboard
  p_lb_table <- reactive({
    if (identical(input$p_lb_view, "Results")) {
      pit <- season_box()$pit
      dr <- input$p_dates
      if (length(dr) == 2 && !any(is.na(dr))) pit <- pit[pit$date >= dr[1] & pit$date <= dr[2], , drop = FALSE]
      if (!staff()) {
        mine <- unique(c(tolower(user()$name), tolower(roster_name_for(user()$tm_name))))
        pit <- pit[tolower(pit$player) %in% mine, , drop = FALSE]
      } else if (p_one()) {
        pit <- pit[tolower(pit$player) == tolower(roster_name_for(input$p_pitcher)), , drop = FALSE]
      }
      t <- box_pitching_stats(pit)
      if (is.null(t)) return(NULL)
      t <- format_pit_table(t[order(-t$outs), , drop = FALSE])
      t$Player <- box_display_names(t$player)
      t[, c("Player", PIT_SHOW, "outs")]
    } else {
      d <- p_data()
      if (is.null(d) || nrow(d) == 0) return(NULL)
      if (p_one()) {
        pitch_mix(d)
      } else {
        t <- stuff_leaderboard(d, "Pitcher")
        t$Pitcher <- display_names(t$Pitcher)
        t
      }
    }
  })
  output$p_lb_note <- renderUI({
    if (identical(input$p_lb_view, "Results")) {
      p(class = "small-note", "Results come from the box scores entered after each game (the same numbers as the Stats page). Only the date range and pitcher filters apply.")
    }
  })
  output$p_lb <- renderDT({
    t <- p_lb_table()
    validate(need(!is.null(t) && nrow(t) > 0,
                  if (identical(input$p_lb_view, "Results")) "No box scores match these filters." else NO_ROWS))
    opts <- list(dom = "ft", paging = FALSE, scrollX = TRUE,
                 language = list(search = "", searchPlaceholder = "Search"))
    if ("outs" %in% names(t)) {
      opts$columnDefs <- list(list(targets = which(names(t) == "outs") - 1, visible = FALSE),
                              list(targets = which(names(t) == "IP") - 1, orderData = which(names(t) == "outs") - 1))
    }
    datatable(t, rownames = FALSE, selection = "none", options = opts)
  })
  output$p_lb_dl <- renderUI({
    req(staff())
    downloadButton("p_lb_csv", "Download CSV", class = "btn-outline-primary btn-sm")
  })
  output$p_lb_csv <- downloadHandler(
    filename = function() paste0("pitching_", tolower(input$p_lb_view %||% "stuff"), ".csv"),
    content = function(file) {
      req(staff())
      t <- p_lb_table()
      if (!is.null(t)) t$outs <- NULL
      readr::write_csv(t %||% data.frame(), file, na = "")
    })

  # Pitch shape
  output$p_legend <- renderUI({
    d <- p_data()
    req(d, nrow(d) > 0)
    pitch_legend(names(sort(table(d$PitchType), decreasing = TRUE)))
  })
  p_key <- function(...) list(cache_key(), input$p_dates, input$p_pitcher, input$p_side, input$p_type, ...)
  output$p_vs <- renderPlot(plot_velo_spin(p_rows(), p_title("Velo vs spin")) + no_legend()) |>
    bindCache(p_key("vs"))
  output$p_rel <- renderPlot(plot_release(p_rows(), p_title("Release point")) + no_legend()) |>
    bindCache(p_key("rel"))
  output$p_mov <- renderPlot(plot_movement(p_rows(), p_title("Movement")) + no_legend()) |>
    bindCache(p_key("mov"))
  output$p_loc <- renderPlot(plot_locations(p_rows(), p_title("Locations")) + no_legend()) |>
    bindCache(p_key("loc"))

  # Heat maps
  output$p_hm <- renderPlot({
    d <- p_by_type(p_notype(), input$p_hm_type)
    validate(need(!is.null(d) && nrow(d) > 0, NO_ROWS))
    m <- input$p_hm_metric %||% "pitches"
    who <- if (p_one()) display_names(input$p_pitcher) else "All pitchers"
    side <- switch(input$p_side %||% "All", Right = "vs RHH", Left = "vs LHH", "")
    plot_zone_grid(zone_grid(d, m), m,
                   paste0(ZONE_METRIC_LABEL[[m]], "\n", selection_label(who, side, input$p_dates, input$p_hm_type)))
  }) |> bindCache(p_key("hm", input$p_hm_metric, input$p_hm_type))

  # Trends
  output$p_tr <- renderPlot({
    validate(need(p_one(), "Pick a pitcher to see trends."))
    plot_trend(p_rows(), input$p_tr_metric %||% "Velo", p_title(paste(input$p_tr_metric, "by game")))
  }) |> bindCache(p_key("tr", input$p_tr_metric))

  # Game report
  p_games <- reactive(game_list(p_all()))
  p_pending <- reactiveVal(NULL)
  observe({
    gl <- p_games()
    sel <- isolate(p_pending()) %||% isolate(input$p_gr_game)
    if (is.null(sel) || !sel %in% gl$GameKey) sel <- gl$GameKey[1]
    updateSelectInput(session, "p_gr_game", choices = setNames(gl$GameKey, gl$label), selected = sel)
  })
  observeEvent(p_pending(), updateSelectInput(session, "p_gr_game", selected = p_pending()))
  p_gr_data <- reactive({
    d <- p_all()
    req(d, input$p_gr_game)
    d[d$GameKey == input$p_gr_game, , drop = FALSE]
  })
  observe({
    d <- p_gr_data()
    ppl <- unique(order_pitches(d)$Pitcher)
    side_sel <- isolate(input$p_pitcher)
    cur <- isolate(input$p_gr_pitcher)
    sel <- if (!is.null(side_sel) && side_sel %in% ppl) side_sel else if (!is.null(cur) && cur %in% ppl) cur else ppl[1]
    updateSelectInput(session, "p_gr_pitcher", choices = setNames(ppl, display_names(ppl)), selected = sel)
  })
  observeEvent(input$p_pitcher, {
    d <- p_gr_data()
    if (input$p_pitcher %in% d$Pitcher) updateSelectInput(session, "p_gr_pitcher", selected = input$p_pitcher)
  }, ignoreInit = TRUE)
  p_gr_view <- reactive({
    d <- p_gr_data()
    req(input$p_gr_pitcher)
    d <- d[d$Pitcher %in% input$p_gr_pitcher, , drop = FALSE]
    validate(need(nrow(d) > 0, NO_ROWS))
    d
  })
  output$p_gr_line <- renderTable(pitcher_line(p_gr_view()), digits = 0, na = "-")
  output$p_gr_mix <- renderDT(small_dt(pitch_mix(p_gr_view())))
  output$p_gr_mov <- renderPlot(plot_movement(p_gr_view()))
  output$p_gr_loc <- renderPlot(plot_locations(p_gr_view()))
  output$p_gr_velo <- renderPlot(plot_velo_by_pitch(p_gr_view()))
  output$p_gr_log <- renderDT(datatable(pitch_log(p_gr_view()), rownames = FALSE, selection = "none",
                                        options = list(pageLength = 15, scrollX = TRUE, dom = "tip")))

  # Compare (staff only): each side filtered to its own pitcher.
  cmp_data <- function(who) {
    req(staff())
    d <- p_by_type(p_by_side(p_dated()), input$p_type)
    validate(need(!is.null(who) && who != "", "Pick a pitcher."))
    d <- d[d$Pitcher %in% who, , drop = FALSE]
    validate(need(nrow(d) > 0, NO_ROWS))
    d
  }
  for (s in c("a", "b")) local({
    side <- s
    id <- paste0("p_cmp_", side)
    output[[paste0("p_cmp_mix_", side)]] <- renderDT(small_dt(pitch_mix(cmp_data(input[[id]]))))
    output[[paste0("p_cmp_mov_", side)]] <- renderPlot(
      plot_movement(cmp_data(input[[id]]), paste("Movement:", display_names(input[[id]])))) |>
      bindCache(p_key("cmpmov", input[[id]]))
    output[[paste0("p_cmp_loc_", side)]] <- renderPlot(
      plot_locations(cmp_data(input[[id]]), paste("Locations:", display_names(input[[id]])))) |>
      bindCache(p_key("cmploc", input[[id]]))
  })

  # ============ HITTING ============
  h_all <- reactive({
    d <- tm()
    if (is.null(d)) return(NULL)
    d <- d[d$BatterTeam %in% codes() & !d$PitchType %in% c("Undefined", "Other"), , drop = FALSE]
    if (nrow(d) == 0) NULL else d
  })
  h_state <- reactive({
    req(user())
    if (is.null(tm_raw())) "none" else if (is.null(h_all())) "empty" else "ok"
  })
  output$h_ok <- reactive(identical(h_state(), "ok"))
  outputOptions(output, "h_ok", suspendWhenHidden = FALSE)
  output$h_msg <- renderUI({
    st <- h_state()
    if (st == "ok") return(NULL)
    card(card_body(p(class = "mb-0", if (st == "none") NO_TM_MSG else "You don't have any hitting data yet.")))
  })
  observe({
    st <- h_state()
    set_disabled(c("h_dates", "h_hand", "h_type", "h_reset"), st != "ok")
    set_disabled("h_hitter", st != "ok" || !staff())
  })

  observe({
    d <- h_all()
    req(d)
    rng <- range(d$GameDate, na.rm = TRUE)
    updateDateRangeInput(session, "h_dates", start = rng[1], end = rng[2])
  })
  observe({
    d <- h_all()
    req(d, user())
    if (staff()) {
      ch <- c("All hitters", player_choices(unique(d$Batter)))
      ch <- ch[ch == "All hitters" | ch %in% d$Batter]
      cur <- isolate(input$h_hitter)
      updateSelectizeInput(session, "h_hitter", choices = setNames(ch, c("All hitters", display_names(ch[-1]))),
                           selected = if (!is.null(cur) && cur %in% ch) cur else "All hitters")
    } else {
      me <- unique(d$Batter)[1]
      updateSelectizeInput(session, "h_hitter", choices = me, selected = me)
      set_disabled("h_hitter", TRUE)
    }
  })
  observeEvent(input$h_reset, {
    d <- h_all()
    req(d)
    rng <- range(d$GameDate, na.rm = TRUE)
    updateDateRangeInput(session, "h_dates", start = rng[1], end = rng[2])
    if (staff()) updateSelectizeInput(session, "h_hitter", selected = "All hitters")
    updateRadioButtons(session, "h_hand", selected = "All")
    updateSelectInput(session, "h_type", selected = "All")
  })

  h_one <- reactive(!is.null(input$h_hitter) && input$h_hitter != "All hitters" && input$h_hitter != "")
  h_person <- reactive({
    d <- filter_dates(h_all(), input$h_dates)
    if (is.null(d)) return(NULL)
    if (h_one()) d <- d[d$Batter %in% input$h_hitter, , drop = FALSE]
    d
  })
  h_notype <- reactive({
    d <- h_person()
    hand <- input$h_hand %||% "All"
    if (is.null(d) || hand == "All") return(d)
    d[d$PitcherThrows %in% hand, , drop = FALSE]
  })
  h_data <- reactive(p_by_type(h_notype(), input$h_type))
  observe({
    d <- h_person()
    types <- if (is.null(d)) character() else names(sort(table(d$PitchType), decreasing = TRUE))
    cur <- isolate(input$h_type)
    updateSelectInput(session, "h_type", choices = c("All", types),
                      selected = if (!is.null(cur) && cur %in% types) cur else "All")
    cur2 <- isolate(input$h_hm_type)
    updateSelectInput(session, "h_hm_type", choices = c("All", types),
                      selected = if (!is.null(cur2) && cur2 %in% types) cur2 else "All")
  })
  observeEvent(input$h_type, {
    d <- h_person()
    types <- if (is.null(d)) character() else names(sort(table(d$PitchType), decreasing = TRUE))
    updateSelectInput(session, "h_hm_type", choices = c("All", unique(c(types, setdiff(input$h_type, "All")))),
                      selected = input$h_type)
  })

  h_title <- function(what, type = input$h_type) {
    who <- if (h_one()) display_names(input$h_hitter) else "All hitters"
    hand <- switch(input$h_hand %||% "All", Right = "vs RHP", Left = "vs LHP", "")
    paste0(what, "\n", selection_label(who, hand, input$h_dates, type))
  }
  h_rows <- function() {
    d <- h_data()
    validate(need(!is.null(d) && nrow(d) > 0, NO_ROWS))
    d
  }
  h_key <- function(...) list(cache_key(), input$h_dates, input$h_hitter, input$h_hand, input$h_type, ...)

  h_lb_table <- reactive({
    if (identical(input$h_lb_view, "Results")) {
      bat <- season_box()$bat
      dr <- input$h_dates
      if (length(dr) == 2 && !any(is.na(dr))) bat <- bat[bat$date >= dr[1] & bat$date <= dr[2], , drop = FALSE]
      if (!staff()) {
        mine <- unique(c(tolower(user()$name), tolower(roster_name_for(user()$tm_name))))
        bat <- bat[tolower(bat$player) %in% mine, , drop = FALSE]
      } else if (h_one()) {
        bat <- bat[tolower(bat$player) == tolower(roster_name_for(input$h_hitter)), , drop = FALSE]
      }
      t <- box_batting_stats(bat)
      if (is.null(t)) return(NULL)
      t <- format_bat_table(t[order(-t$PA), , drop = FALSE])
      t$Player <- box_display_names(t$player)
      t[, c("Player", BAT_SHOW)]
    } else {
      d <- h_data()
      if (is.null(d) || nrow(d) == 0) return(NULL)
      if (h_one()) {
        t <- batted_ball_leaderboard(d, "PitchType")
        names(t)[1] <- "Pitch"
        t
      } else {
        t <- batted_ball_leaderboard(d, "Batter")
        t$Batter <- display_names(t$Batter)
        t
      }
    }
  })
  output$h_lb_note <- renderUI({
    if (identical(input$h_lb_view, "Results")) {
      p(class = "small-note", "Results come from the box scores entered after each game (the same numbers as the Stats page). Only the date range and hitter filters apply.")
    }
  })
  output$h_lb <- renderDT({
    t <- h_lb_table()
    validate(need(!is.null(t) && nrow(t) > 0,
                  if (identical(input$h_lb_view, "Results")) "No box scores match these filters." else NO_ROWS))
    datatable(t, rownames = FALSE, selection = "none",
              options = list(dom = "ft", paging = FALSE, scrollX = TRUE,
                             language = list(search = "", searchPlaceholder = "Search")))
  })
  output$h_lb_dl <- renderUI({
    req(staff())
    downloadButton("h_lb_csv", "Download CSV", class = "btn-outline-primary btn-sm")
  })
  output$h_lb_csv <- downloadHandler(
    filename = function() paste0("hitting_", gsub(" ", "_", tolower(input$h_lb_view %||% "batted ball")), ".csv"),
    content = function(file) {
      req(staff())
      readr::write_csv(h_lb_table() %||% data.frame(), file, na = "")
    })

  output$h_evla <- renderPlot(plot_ev_la(h_rows(), h_title("EV vs LA"))) |> bindCache(h_key("evla"))
  output$h_spray <- renderPlot(plot_spray(h_rows(), h_title("Spray chart"))) |> bindCache(h_key("spray"))

  output$h_hm <- renderPlot({
    d <- p_by_type(h_notype(), input$h_hm_type)
    validate(need(!is.null(d) && nrow(d) > 0, NO_ROWS))
    m <- input$h_hm_metric %||% "pitches"
    lab <- c(pitches = "Pitches seen (%)", swing = "Swing%", whiff = "Whiff%", ev = "Avg EV (mph)")[[m]]
    plot_zone_grid(zone_grid(d, m), m, h_title(lab, input$h_hm_type))
  }) |> bindCache(h_key("hm", input$h_hm_metric, input$h_hm_type))

  output$h_sd <- renderDT({
    small_dt(swing_decisions(h_rows()))
  })
  output$h_sd_plot <- renderPlot(plot_swing_decisions(swing_decisions(h_rows()), h_title("Zone swing% vs chase%"))) |>
    bindCache(h_key("sd"))

  # Game report
  h_games <- reactive(game_list(h_all()))
  h_pending <- reactiveVal(NULL)
  observe({
    gl <- h_games()
    sel <- isolate(h_pending()) %||% isolate(input$h_gr_game)
    if (is.null(sel) || !sel %in% gl$GameKey) sel <- gl$GameKey[1]
    updateSelectInput(session, "h_gr_game", choices = setNames(gl$GameKey, gl$label), selected = sel)
  })
  observeEvent(h_pending(), updateSelectInput(session, "h_gr_game", selected = h_pending()))
  h_gr_data <- reactive({
    d <- h_all()
    req(d, input$h_gr_game)
    d[d$GameKey == input$h_gr_game, , drop = FALSE]
  })
  observe({
    d <- h_gr_data()
    ppl <- unique(order_pitches(d)$Batter)
    ch <- if (staff()) c("Whole lineup", ppl) else ppl
    labs <- if (staff()) c("Whole lineup", display_names(ppl)) else display_names(ppl)
    cur <- isolate(input$h_gr_hitter)
    side_sel <- isolate(input$h_hitter)
    sel <- if (!is.null(side_sel) && side_sel %in% ppl) side_sel else if (!is.null(cur) && cur %in% ch) cur else ch[1]
    updateSelectInput(session, "h_gr_hitter", choices = setNames(ch, labs), selected = sel)
  })
  h_gr_view <- reactive({
    d <- h_gr_data()
    req(input$h_gr_hitter)
    if (input$h_gr_hitter != "Whole lineup") d <- d[d$Batter %in% input$h_gr_hitter, , drop = FALSE]
    validate(need(nrow(d) > 0, NO_ROWS))
    d
  })
  output$h_gr_sum <- renderDT({
    t <- hitter_summary(h_gr_view())
    t$Batter <- display_names(t$Batter)
    small_dt(t)
  })
  output$h_gr_seen <- renderPlot(plot_pitches_seen(h_gr_view()))
  output$h_gr_bb <- renderDT({
    b <- batted_balls(h_gr_view())
    validate(need(nrow(b) > 0, "No balls in play."))
    small_dt(b)
  })

  # Opened from a game page: pick the workspace and the game.
  open_game_report <- function(key) {
    u <- user()
    pk <- p_games()$GameKey
    hk <- h_games()$GameKey
    if (is_staff(u) || key %in% pk) {
      req(key %in% pk)
      p_pending(key)
      updateSelectInput(session, "p_gr_game", selected = key)
      nav_select("nav", "pitching")
      nav_select("p_tabs", "game")
    } else {
      req(key %in% hk)
      h_pending(key)
      updateSelectInput(session, "h_gr_game", selected = key)
      nav_select("nav", "hitting")
      nav_select("h_tabs", "game")
    }
  }
  list(open_game_report = open_game_report)
}
