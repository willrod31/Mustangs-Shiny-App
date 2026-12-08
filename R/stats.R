# Traditional season stats: the sum of every entered box score (R/boxscore.R).
# This is the one place W-L, ERA, AVG and the rest come from.

# Every row relabeled as one player, for the team totals row.
as_team <- function(x) {
  x$player <- rep("Team", nrow(x))
  x
}

# Baseball-style rate: .312 (1.000 stays). Blank when NA.
fmt_avg <- function(x) {
  out <- ifelse(is.na(x), "", sprintf("%.3f", x))
  sub("^0\\.", ".", out)
}
fmt_2 <- function(x) ifelse(is.na(x), "", sprintf("%.2f", x))
fmt_1 <- function(x) ifelse(is.na(x), "", sprintf("%.1f", x))

box_batting_stats <- function(bat, by = "player") {
  if (is.null(bat) || nrow(bat) == 0) return(NULL)
  s0 <- function(x) sum(x, na.rm = TRUE)
  bat |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::summarise(
      G = dplyr::n_distinct(game_id),
      AB = s0(AB), R = s0(R), H = s0(H), `2B` = s0(`2B`), `3B` = s0(`3B`), HR = s0(HR),
      RBI = s0(RBI), BB = s0(BB), K = s0(K), HBP = s0(HBP), SB = s0(SB), CS = s0(CS),
      SF = s0(SF), SH = s0(SH), .groups = "drop") |>
    add_batting_rates() |>
    as.data.frame(check.names = FALSE)
}

add_batting_rates <- function(t) {
  t |>
    dplyr::mutate(
      PA = AB + BB + HBP + SF + SH,
      tb = (H - `2B` - `3B` - HR) + 2 * `2B` + 3 * `3B` + 4 * HR,
      AVG = rate(H, AB),
      OBP = rate(H + BB + HBP, AB + BB + HBP + SF),
      SLG = rate(tb, AB),
      OPS = OBP + SLG) |>
    dplyr::relocate(PA, .after = G) |>
    dplyr::select(-tb)
}

box_pitching_stats <- function(pit, by = "player") {
  if (is.null(pit) || nrow(pit) == 0) return(NULL)
  s0 <- function(x) sum(x, na.rm = TRUE)
  pit$dec <- toupper(trimws(pit$decision))
  pit |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::summarise(
      G = dplyr::n_distinct(game_id),
      GS = dplyr::n_distinct(game_id[app == 1]),
      W = sum(dec == "W"), L = sum(dec == "L"), SV = sum(dec == "SV"),
      outs = s0(outs), H = s0(H), R = s0(R), ER = s0(ER), BB = s0(BB), K = s0(K),
      HR = s0(HR), HBP = s0(HBP), .groups = "drop") |>
    add_pitching_rates() |>
    as.data.frame(check.names = FALSE)
}

add_pitching_rates <- function(t) {
  t |>
    dplyr::mutate(
      IP = format_ip(outs),
      ERA = 27 * rate(ER, outs),
      WHIP = 3 * rate(H + BB, outs),
      `K/9` = 27 * rate(K, outs),
      `BB/9` = 27 * rate(BB, outs),
      `K/BB` = rate(K, BB)) |>
    dplyr::relocate(IP, .after = SV)
}

BAT_SHOW <- c("G", "PA", "AB", "R", "H", "2B", "3B", "HR", "RBI", "BB", "K", "HBP", "SB", "CS",
              "SF", "SH", "AVG", "OBP", "SLG", "OPS")
PIT_SHOW <- c("G", "GS", "W", "L", "SV", "IP", "H", "R", "ER", "BB", "K", "HR", "HBP", "ERA",
              "WHIP", "K/9", "BB/9", "K/BB")

# Text versions for display (rate stats blank when the denominator is 0).
format_bat_table <- function(t) {
  for (c in c("AVG", "OBP", "SLG", "OPS")) t[[c]] <- fmt_avg(t[[c]])
  t
}
format_pit_table <- function(t) {
  for (c in c("ERA", "WHIP", "K/9", "BB/9", "K/BB")) t[[c]] <- fmt_2(t[[c]])
  t
}

# Team record from the box-score games: overall, home, away, last 10, streak.
team_record <- function(games) {
  g <- games[order(games$date, games$game_id), , drop = FALSE]
  wl <- function(x) paste0(sum(x$res == "W"), "-", sum(x$res == "L"),
                           if (any(x$res == "T")) paste0("-", sum(x$res == "T")) else "")
  streak <- ""
  if (nrow(g) > 0) {
    r <- rev(g$res)
    n <- which(r != r[1])[1]
    n <- if (is.na(n)) length(r) else n - 1
    streak <- paste0(r[1], n)
  }
  list(overall = wl(g), home = wl(g[g$home_away == "Home", , drop = FALSE]),
       away = wl(g[g$home_away == "Away", , drop = FALSE]), last10 = wl(utils::tail(g, 10)),
       streak = streak, rs = sum(g$us), ra = sum(g$them), diff = sum(g$us) - sum(g$them),
       through = if (nrow(g) > 0) max(g$date) else NA)
}

# The rows of box data this user may see.
visible_box_rows <- function(x, user) {
  if (is.null(user)) return(x[0, , drop = FALSE])
  if (is_staff(user) || isTRUE(PLAYERS_SEE_TEAM_STATS)) return(x)
  mine <- unique(c(tolower(user$name), tolower(roster_name_for(user$tm_name))))
  x[tolower(x$player) %in% mine, , drop = FALSE]
}

# DT with a hidden outs column for IP sorting and a pinned totals footer.
stats_dt <- function(t, totals, kind, selected = NULL) {
  shown <- t
  cols <- c("Player", if (kind == "bat") BAT_SHOW else PIT_SHOW)
  if (kind == "pit") cols <- c(cols, "outs")
  shown <- shown[, cols, drop = FALSE]
  tot <- totals[, cols, drop = FALSE]
  foot <- tags$tfoot(tags$tr(lapply(seq_along(cols), function(i) {
    tags$th(if (cols[i] == "outs") "" else as.character(tot[[i]][1]))
  })))
  container <- tags$table(class = "display",
                          tags$thead(tags$tr(lapply(cols, tags$th))), foot)
  opts <- list(dom = "ft", paging = FALSE, scrollX = TRUE,
               language = list(search = "", searchPlaceholder = "Find a player"))
  if (kind == "pit") {
    ip_i <- which(cols == "IP") - 1
    outs_i <- which(cols == "outs") - 1
    opts$columnDefs <- list(list(targets = outs_i, visible = FALSE),
                            list(targets = ip_i, orderData = outs_i))
  }
  datatable(shown, rownames = FALSE, container = container, options = opts,
            selection = list(mode = "single", selected = selected))
}

# ---- Stats tab ----

stats_ui <- function() {
  nav_panel(
    "Stats", value = "stats", icon = icon("table"),
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        open = "desktop",
        dateRangeInput("st_dates", "Games between", start = NULL, end = NULL),
        radioButtons("st_ha", "Games", choices = c("All", "Home", "Away"), inline = TRUE),
        selectInput("st_opp", "Opponent", choices = "All"),
        numericInput("st_min_pa", "Min PA (batting)", value = 0, min = 0, step = 1),
        numericInput("st_min_ip", "Min IP (pitching)", value = 0, min = 0, step = 1)
      ),
      uiOutput("st_header"),
      navset_card_underline(
        id = "st_tabs",
        nav_panel("Batting", uiOutput("st_bat_dl"), DTOutput("st_bat", height = "auto")),
        nav_panel("Pitching", uiOutput("st_pit_dl"), DTOutput("st_pit", height = "auto"))
      ),
      uiOutput("st_log_card")
    )
  )
}

stats_server <- function(input, output, session, user, season_box) {

  observe({
    sb <- season_box()
    g <- sb$games
    req(nrow(g) > 0)
    rng <- range(g$date)
    updateDateRangeInput(session, "st_dates", start = rng[1], end = rng[2])
    opps <- sort(unique(g$opponent))
    cur <- isolate(input$st_opp)
    updateSelectInput(session, "st_opp", choices = c("All", opps),
                      selected = if (!is.null(cur) && cur %in% opps) cur else "All")
  })

  # Games that pass the filters.
  st_games <- reactive({
    g <- season_box()$games
    dr <- input$st_dates
    if (length(dr) == 2 && !any(is.na(dr))) g <- g[g$date >= dr[1] & g$date <= dr[2], , drop = FALSE]
    if (!identical(input$st_ha, "All") && !is.null(input$st_ha)) g <- g[g$home_away == input$st_ha, , drop = FALSE]
    if (!identical(input$st_opp, "All") && !is.null(input$st_opp)) g <- g[g$opponent == input$st_opp, , drop = FALSE]
    g
  })

  bat_rows <- reactive({
    u <- req(user())
    b <- season_box()$bat
    visible_box_rows(b[b$game_id %in% st_games()$game_id, , drop = FALSE], u)
  })
  pit_rows <- reactive({
    u <- req(user())
    p <- season_box()$pit
    visible_box_rows(p[p$game_id %in% st_games()$game_id, , drop = FALSE], u)
  })

  bat_table <- reactive({
    t <- box_batting_stats(bat_rows())
    if (is.null(t)) return(NULL)
    mn <- input$st_min_pa %||% 0
    if (is.na(mn)) mn <- 0
    t <- t[t$PA >= mn, , drop = FALSE]
    t <- t[order(-t$PA, t$player), , drop = FALSE]
    t$Player <- box_display_names(t$player)
    t
  })
  pit_table <- reactive({
    t <- box_pitching_stats(pit_rows())
    if (is.null(t)) return(NULL)
    mn <- input$st_min_ip %||% 0
    if (is.na(mn)) mn <- 0
    t <- t[t$outs >= 3 * mn, , drop = FALSE]
    t <- t[order(-t$outs, t$player), , drop = FALSE]
    t$Player <- box_display_names(t$player)
    t
  })

  output$st_header <- renderUI({
    u <- req(user())
    sb <- season_box()
    g <- sb$games
    if (nrow(g) == 0) {
      return(card(card_body(p(class = "mb-0 text-muted",
        "No box scores yet. Stats show up here after the first game's box score is entered."))))
    }
    rec <- team_record(g)
    s <- sb$schedule
    played <- s[s$result != "" | s$date < Sys.Date(), , drop = FALSE]
    miss <- played[!played$game_id %in% g$game_id, , drop = FALSE]
    stat <- function(label, value) div(class = "rec-stat", div(class = "rec-val", value), div(class = "rec-lbl", label))
    card(fill = FALSE, card_body(
      div(class = "d-flex flex-wrap gap-4 align-items-end",
          stat("Record", rec$overall), stat("Home", rec$home), stat("Away", rec$away),
          stat("Last 10", rec$last10), stat("Streak", rec$streak),
          stat("Runs scored", rec$rs), stat("Runs allowed", rec$ra),
          stat("Run diff", sprintf("%+d", rec$diff))),
      div(class = "small-note mt-2",
          paste("Through", format(rec$through, "%B %d, %Y")),
          if (nrow(miss) > 0) tagList(
            " | ", tags$strong(sprintf("%d game%s missing a box score", nrow(miss), if (nrow(miss) == 1) "" else "s")),
            if (is_staff(u)) tagList(" ", actionLink("st_go_box", "Enter it now"))))
    ))
  })

  output$st_bat <- renderDT({
    t <- bat_table()
    validate(need(!is.null(t) && nrow(t) > 0, "No batting lines match these filters."))
    raw <- box_batting_stats(as_team(bat_rows()))
    tot <- format_bat_table(raw)
    tot$Player <- "Team totals"
    stats_dt(format_bat_table(t), tot, "bat")
  })
  output$st_pit <- renderDT({
    t <- pit_table()
    validate(need(!is.null(t) && nrow(t) > 0, "No pitching lines match these filters."))
    raw <- box_pitching_stats(as_team(pit_rows()))
    tot <- format_pit_table(raw)
    tot$Player <- "Team totals"
    stats_dt(format_pit_table(t), tot, "pit")
  })

  # The DT sorts on the client but reports the row index of the data we sent.
  st_pick <- reactiveVal(NULL)
  observeEvent(input$st_bat_rows_selected, {
    t <- bat_table()
    i <- input$st_bat_rows_selected
    if (length(i) == 1 && !is.null(t) && i <= nrow(t)) st_pick(list(kind = "bat", player = t$player[i]))
  })
  observeEvent(input$st_pit_rows_selected, {
    t <- pit_table()
    i <- input$st_pit_rows_selected
    if (length(i) == 1 && !is.null(t) && i <= nrow(t)) st_pick(list(kind = "pit", player = t$player[i]))
  })

  output$st_log_card <- renderUI({
    pk <- st_pick()
    req(pk)
    dt_card(paste("Game log:", box_display_names(pk$player)), DTOutput("st_log", height = "auto"))
  })
  output$st_log <- renderDT({
    pk <- req(st_pick())
    box_link <- function(gid, label) {
      sprintf("<a href=\"#\" onclick=\"Shiny.setInputValue('open_box', '%s', {priority: 'event'}); return false;\">%s</a>",
              gid, html_escape(label))
    }
    if (pk$kind == "bat") {
      x <- bat_rows()
      x <- x[x$player == pk$player, , drop = FALSE]
      validate(need(nrow(x) > 0, "No games."))
      t <- box_batting_stats(x, c("game_id", "date", "matchup", "score"))
      t <- format_bat_table(t[order(t$date, decreasing = TRUE), , drop = FALSE])
      out <- data.frame(Date = format(t$date, "%b %d"), Game = t$matchup,
                        Result = box_link(t$game_id, t$score), t[, setdiff(BAT_SHOW, "G")],
                        check.names = FALSE)
    } else {
      x <- pit_rows()
      x <- x[x$player == pk$player, , drop = FALSE]
      validate(need(nrow(x) > 0, "No games."))
      t <- box_pitching_stats(x, c("game_id", "date", "matchup", "score"))
      t <- format_pit_table(t[order(t$date, decreasing = TRUE), , drop = FALSE])
      out <- data.frame(Date = format(t$date, "%b %d"), Game = t$matchup,
                        Result = box_link(t$game_id, t$score),
                        t[, setdiff(PIT_SHOW, c("G", "GS"))], check.names = FALSE)
    }
    datatable(out, rownames = FALSE, escape = -3, selection = "none",
              options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE))
  })

  output$st_bat_dl <- renderUI({
    req(is_staff(user()))
    downloadButton("st_bat_csv", "Download CSV", class = "btn-outline-primary btn-sm mb-2")
  })
  output$st_pit_dl <- renderUI({
    req(is_staff(user()))
    downloadButton("st_pit_csv", "Download CSV", class = "btn-outline-primary btn-sm mb-2")
  })
  output$st_bat_csv <- downloadHandler(
    filename = function() "mustangs_batting.csv",
    content = function(file) {
      req(is_staff(user()))
      t <- bat_table()
      readr::write_csv(if (is.null(t)) data.frame() else
        format_bat_table(t)[, c("Player", BAT_SHOW)], file, na = "")
    })
  output$st_pit_csv <- downloadHandler(
    filename = function() "mustangs_pitching.csv",
    content = function(file) {
      req(is_staff(user()))
      t <- pit_table()
      readr::write_csv(if (is.null(t)) data.frame() else
        format_pit_table(t)[, c("Player", PIT_SHOW)], file, na = "")
    })
}

# Roster name -> "#12 Jace Hollis" when the roster has a number.
box_display_names <- function(names, rosters = load_rosters(), teams = load_teams()) {
  r <- our_roster(rosters, teams, active_only = FALSE)
  i <- match(tolower(names), tolower(r$name))
  ifelse(!is.na(i) & r$number[i] != "", paste0("#", r$number[i], " ", names), names)
}
