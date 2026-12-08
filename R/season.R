# Season hitting and pitching stats built from every TrackMan file.
# The same functions build the season table (by = "Batter" / "Pitcher") and a
# player's game log (by = c("GameDate", "Opp")).

rate <- function(n, d) ifelse(is.na(d) | d == 0, NA_real_, n / d)

# Flags our team's first pitch of each game (used for GS). Run this on all of our
# pitches before filtering down to one pitcher.
mark_starts <- function(d) {
  if (is.null(d) || nrow(d) == 0) return(d)
  d <- order_pitches(d)
  d$first_pitch <- !duplicated(d$GameKey)
  d
}

hitting_stats <- function(d, by = "Batter") {
  d <- add_flags(d)
  if (is.null(d) || nrow(d) == 0) return(NULL)
  d$sac <- d$bip & d$PlayResult %in% "Sacrifice"
  d$ev_bip <- ifelse(d$bip, d$ExitSpeed, NA_real_)
  d |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::summarise(
      G = dplyr::n_distinct(GameKey),
      PA = sum(pa_end), BB = sum(is_bb), HBP = sum(is_hbp), SAC = sum(sac),
      H = sum(hit),
      `2B` = sum(bip & PlayResult %in% "Double"),
      `3B` = sum(bip & PlayResult %in% "Triple"),
      HR = sum(bip & PlayResult %in% "HomeRun"),
      K = sum(is_k),
      sw = sum(swing), wh = sum(whiff), ch = sum(chase), oz = sum(out_zone),
      `Avg EV` = safe_mean(ev_bip), `Max EV` = safe_max(ev_bip),
      hard = sum(bip & !is.na(ev_bip) & ev_bip >= 95), ev_n = sum(!is.na(ev_bip)),
      .groups = "drop") |>
    dplyr::mutate(
      AB = PA - BB - HBP - SAC,
      tb = (H - `2B` - `3B` - HR) + 2 * `2B` + 3 * `3B` + 4 * HR,
      AVG = rate(H, AB),
      OBP = rate(H + BB + HBP, AB + BB + HBP + SAC),
      SLG = rate(tb, AB),
      OPS = OBP + SLG,
      `K%` = round(100 * rate(K, PA), 1), `BB%` = round(100 * rate(BB, PA), 1),
      `Whiff%` = round(pct(wh, sw), 1), `Chase%` = round(pct(ch, oz), 1),
      `Avg EV` = round(`Avg EV`, 1), `Max EV` = round(`Max EV`, 1),
      `Hard%` = round(pct(hard, ev_n), 1)) |>
    dplyr::select(dplyr::all_of(by), G, PA, AB, H, `2B`, `3B`, HR, BB, K, HBP, AVG, OBP, SLG,
                  OPS, `K%`, `BB%`, `Whiff%`, `Chase%`, `Avg EV`, `Max EV`, `Hard%`) |>
    as.data.frame(check.names = FALSE)
}

format_ip <- function(outs) paste0(outs %/% 3, ".", outs %% 3)

pitching_stats <- function(d, by = "Pitcher") {
  d <- add_flags(d)
  if (is.null(d) || nrow(d) == 0) return(NULL)
  if (!"first_pitch" %in% names(d)) d <- mark_starts(d)
  d$outs_bip <- ifelse(!is.na(d$OutsOnPlay), d$OutsOnPlay,
                       as.numeric(d$bip & d$PlayResult %in% c("Out", "Sacrifice", "FieldersChoice")))
  d$outs_pitch <- d$outs_bip + as.numeric(d$is_k & d$outs_bip == 0)
  d$runs <- ifelse(is.na(d$RunsScored), 0, d$RunsScored)
  d$fb_velo <- ifelse(d$PitchType %in% FASTBALLS, d$RelSpeed, NA_real_)
  d |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::summarise(
      G = dplyr::n_distinct(GameKey),
      GS = dplyr::n_distinct(GameKey[first_pitch]),
      outs = sum(outs_pitch),
      BF = sum(pa_end), H = sum(hit), R = sum(runs),
      HR = sum(bip & PlayResult %in% "HomeRun"),
      BB = sum(is_bb), K = sum(is_k), HBP = sum(is_hbp),
      Pitches = dplyr::n(),
      st = sum(strike), sw = sum(swing), wh = sum(whiff), cs = sum(csw),
      `FB Velo` = safe_mean(fb_velo), `Max Velo` = safe_max(RelSpeed),
      .groups = "drop") |>
    dplyr::mutate(
      IP = format_ip(outs),
      `R/9` = round(27 * rate(R, outs), 2),
      WHIP = round(3 * rate(H + BB, outs), 2),
      `K%` = round(100 * rate(K, BF), 1), `BB%` = round(100 * rate(BB, BF), 1),
      `K-BB%` = round(`K%` - `BB%`, 1),
      `Strike%` = round(pct(st, Pitches), 1), `Whiff%` = round(pct(wh, sw), 1),
      `CSW%` = round(pct(cs, Pitches), 1),
      `FB Velo` = round(`FB Velo`, 1), `Max Velo` = round(`Max Velo`, 1)) |>
    dplyr::select(dplyr::all_of(by), G, GS, IP, BF, H, R, HR, BB, K, HBP, `R/9`, WHIP, `K%`,
                  `BB%`, `K-BB%`, Pitches, `Strike%`, `Whiff%`, `CSW%`, `FB Velo`, `Max Velo`,
                  outs) |>
    as.data.frame(check.names = FALSE)
}

# Trend chart: average and max per outing / game.
plot_player_trend <- function(d, kind = c("Pitching", "Hitting"), title = NULL) {
  kind <- match.arg(kind)
  if (kind == "Pitching") {
    d <- d[d$PitchType %in% FASTBALLS, , drop = FALSE]
    v <- d$RelSpeed
    ylab <- "Fastball velo (mph)"
  } else {
    d <- d[d$PitchCall %in% "InPlay", , drop = FALSE]
    v <- d$ExitSpeed
    ylab <- "Exit velo (mph)"
  }
  d$v <- v
  g <- d |>
    dplyr::group_by(GameDate) |>
    dplyr::summarise(Avg = safe_mean(v), Max = safe_max(v), .groups = "drop") |>
    dplyr::filter(!is.na(Avg))
  validate(need(nrow(g) > 0, "No readings to chart yet."))
  p <- ggplot2::ggplot(g, ggplot2::aes(GameDate)) +
    ggplot2::geom_line(ggplot2::aes(y = Avg), color = BRAND$navy, linewidth = 1) +
    ggplot2::geom_point(ggplot2::aes(y = Avg), color = BRAND$navy, size = 3) +
    ggplot2::geom_point(ggplot2::aes(y = Max), color = BRAND$steel, shape = 17, size = 3) +
    ggplot2::labs(x = NULL, y = ylab, title = title,
                  subtitle = "Circles = average, triangles = max") +
    base_theme()
  if (kind == "Hitting") p <- p + ggplot2::geom_hline(yintercept = 95, linetype = "dashed")
  p
}
