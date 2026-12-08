# Math and plots for the Pitching and Hitting workspaces. Modeled on UCLA's
# Bruin Sports Analytics TrackMan dashboard, simplified (ggplot2 + DT only).
# Every function here handles a zero-row data frame without an error.
# (This file is sourced before config.R, so constants are only used inside functions.)

ZONE_X_BREAKS <- c(-1.383, -0.83, -0.277, 0.277, 0.83, 1.383)
ZONE_Z_BREAKS <- c(0.833, 1.5, 2.167, 2.833, 3.5, 4.167)

# 5 x 5 grid, catcher view; the middle 3 x 3 is the strike zone. Pitches outside
# the grid count in the nearest edge cell. Cells with fewer than 3 in the
# denominator get value NA (drawn gray, no number).
zone_grid <- function(d, value = c("pitches", "swing", "whiff", "ev")) {
  value <- match.arg(value)
  xb <- ZONE_X_BREAKS
  zb <- ZONE_Z_BREAKS
  cells <- expand.grid(ix = 1:5, iz = 1:5)
  cells$x <- (xb[cells$ix] + xb[cells$ix + 1]) / 2
  cells$z <- (zb[cells$iz] + zb[cells$iz + 1]) / 2
  cells$w <- xb[cells$ix + 1] - xb[cells$ix]
  cells$h <- zb[cells$iz + 1] - zb[cells$iz]
  cells$n <- 0
  cells$den <- 0
  cells$value <- NA_real_
  if (is.null(d) || nrow(d) == 0) return(cells)
  d <- add_flags(d)
  d <- d[d$has_loc, , drop = FALSE]
  if (nrow(d) == 0) return(cells)
  eps <- 1e-6
  ix <- findInterval(pmin(pmax(d$PlateLocSide, xb[1] + eps), xb[6] - eps), xb)
  iz <- findInterval(pmin(pmax(d$PlateLocHeight, zb[1] + eps), zb[6] - eps), zb)
  key <- paste(ix, iz)
  ckey <- paste(cells$ix, cells$iz)
  tot <- nrow(d)
  for (k in seq_len(nrow(cells))) {
    m <- key == ckey[k]
    x <- d[m, , drop = FALSE]
    if (value == "pitches") {
      cells$n[k] <- nrow(x)
      cells$den[k] <- nrow(x)
      cells$value[k] <- 100 * nrow(x) / tot
    } else if (value == "swing") {
      cells$n[k] <- sum(x$swing)
      cells$den[k] <- nrow(x)
      cells$value[k] <- pct(sum(x$swing), nrow(x))
    } else if (value == "whiff") {
      cells$n[k] <- sum(x$whiff)
      cells$den[k] <- sum(x$swing)
      cells$value[k] <- pct(sum(x$whiff), sum(x$swing))
    } else {
      ev <- x$ExitSpeed[x$bip & !is.na(x$ExitSpeed)]
      cells$n[k] <- length(ev)
      cells$den[k] <- length(ev)
      cells$value[k] <- if (length(ev) > 0) mean(ev) else NA_real_
    }
  }
  cells$value[cells$den < 3] <- NA_real_
  cells
}

ZONE_METRIC_LABEL <- c(pitches = "Pitches (%)", swing = "Swing%", whiff = "Whiff%", ev = "Avg EV (mph)")

plot_zone_grid <- function(g, value = "pitches", title = NULL) {
  validate(need(sum(g$n) > 0 || sum(g$den) > 0, "No pitches match these filters."))
  rng <- range(g$value, na.rm = TRUE)
  if (!all(is.finite(rng))) rng <- c(0, 1)
  mid <- mean(rng)
  g$label <- ifelse(is.na(g$value), "", if (value == "ev") sprintf("%.1f", g$value) else sprintf("%.0f%%", g$value))
  g$txt <- ifelse(!is.na(g$value) & g$value > mid, BRAND$white, BRAND$black)
  ggplot2::ggplot(g, ggplot2::aes(x, z)) +
    ggplot2::geom_tile(ggplot2::aes(width = w, height = h, fill = value), color = BRAND$white, linewidth = 0.6) +
    ggplot2::scale_fill_gradient(low = BRAND$white, high = BRAND$navy, na.value = BRAND$border,
                                 name = ZONE_METRIC_LABEL[[value]], limits = rng) +
    ggplot2::geom_text(ggplot2::aes(label = label, color = txt), size = 4.2, fontface = "bold") +
    ggplot2::scale_color_identity() +
    ggplot2::annotate("rect", xmin = ZONE$x[1], xmax = ZONE$x[2], ymin = ZONE$z[1], ymax = ZONE$z[2],
                      fill = NA, color = BRAND$black, linewidth = 1.1) +
    ggplot2::coord_equal() +
    ggplot2::labs(x = NULL, y = NULL, title = title,
                  caption = "Catcher view. Middle 3 x 3 is the zone. Gray = fewer than 3.") +
    base_theme() +
    ggplot2::theme(axis.text = ggplot2::element_blank(), panel.grid = ggplot2::element_blank(),
                   legend.position = "right")
}

no_legend <- function() ggplot2::theme(legend.position = "none")

plot_velo_spin <- function(d, title = "Velo vs spin") {
  ggplot2::ggplot(d, ggplot2::aes(RelSpeed, SpinRate, color = PitchType)) +
    ggplot2::geom_point(size = 2.4, alpha = 0.75, na.rm = TRUE) +
    pitch_scale(d) +
    ggplot2::labs(x = "Velo (mph)", y = "Spin (rpm)", title = title) +
    base_theme()
}

plot_release <- function(d, title = "Release point (pitcher view)") {
  ggplot2::ggplot(d, ggplot2::aes(RelSide, RelHeight, color = PitchType)) +
    ggplot2::geom_vline(xintercept = 0, color = BRAND$silver) +
    ggplot2::geom_point(size = 2.4, alpha = 0.75, na.rm = TRUE) +
    pitch_scale(d) +
    ggplot2::coord_equal(xlim = c(-4, 4), ylim = c(0, 8)) +
    ggplot2::labs(x = "Release side (ft)", y = "Release height (ft)", title = title) +
    base_theme()
}

TREND_METRICS <- c("Velo" = "RelSpeed", "Spin" = "SpinRate", "IVB" = "InducedVertBreak",
                   "HB" = "HorzBreak", "Extension" = "Extension", "Usage%" = "usage")

plot_trend <- function(d, metric = "Velo", title = NULL) {
  validate(need(!is.null(d) && nrow(d) > 0, "No pitches match these filters."))
  col <- TREND_METRICS[[metric]]
  if (col == "usage") {
    g <- d |>
      dplyr::count(GameDate, PitchType) |>
      dplyr::group_by(GameDate) |>
      dplyr::mutate(y = 100 * n / sum(n)) |>
      dplyr::ungroup()
  } else {
    d$v <- d[[col]]
    g <- d |>
      dplyr::group_by(GameDate, PitchType) |>
      dplyr::summarise(y = safe_mean(v), .groups = "drop") |>
      dplyr::filter(!is.na(y))
  }
  validate(need(nrow(g) > 0, "No readings for this metric."))
  ggplot2::ggplot(g, ggplot2::aes(GameDate, y, color = PitchType, group = PitchType)) +
    ggplot2::geom_line(linewidth = 1) +
    ggplot2::geom_point(size = 3) +
    pitch_scale(g) +
    ggplot2::labs(x = NULL, y = metric, title = title) +
    base_theme()
}

result_group <- function(pr) {
  ifelse(pr %in% c("Single", "Double", "Triple", "HomeRun"), pr,
         ifelse(pr %in% c("Out", "FieldersChoice", "Sacrifice", "Error"), ifelse(pr == "Out", "Out", "Other"),
                "Other"))
}

plot_ev_la <- function(d, title = "Exit velo vs launch angle") {
  b <- d[d$PitchCall %in% "InPlay" & !is.na(d$ExitSpeed) & !is.na(d$Angle), , drop = FALSE]
  validate(need(nrow(b) > 0, "No batted balls with EV and LA match these filters."))
  b$Result <- factor(result_group(b$PlayResult), levels = names(RESULT_COLORS))
  ggplot2::ggplot(b, ggplot2::aes(Angle, ExitSpeed, color = Result)) +
    ggplot2::annotate("rect", xmin = 8, xmax = 32, ymin = -Inf, ymax = Inf, fill = BRAND$silver, alpha = 0.25) +
    ggplot2::geom_hline(yintercept = 95, linetype = "dashed", color = BRAND$steel) +
    ggplot2::geom_point(size = 2.8, alpha = 0.85) +
    ggplot2::scale_color_manual(values = RESULT_COLORS, drop = FALSE) +
    ggplot2::labs(x = "Launch angle (deg)", y = "Exit velo (mph)", title = title,
                  caption = "Band = sweet spot (8 to 32 deg). Dashed = 95 mph.") +
    base_theme()
}

plot_spray <- function(d, title = "Spray chart") {
  b <- d[d$PitchCall %in% "InPlay", , drop = FALSE]
  has_cols <- all(c("Bearing", "Distance") %in% names(b)) && any(!is.na(b$Bearing) & !is.na(b$Distance))
  validate(need(nrow(b) > 0, "No batted balls match these filters."))
  validate(need(has_cols, "Spray chart needs Bearing and Distance from TrackMan."))
  b <- b[!is.na(b$Bearing) & !is.na(b$Distance), , drop = FALSE]
  b$x <- b$Distance * sin(b$Bearing * pi / 180)
  b$y <- b$Distance * cos(b$Bearing * pi / 180)
  b$Result <- factor(result_group(b$PlayResult), levels = names(RESULT_COLORS))
  b$EV <- ifelse(is.na(b$ExitSpeed), 80, b$ExitSpeed)
  arc <- function(r, from = -45, to = 45) {
    a <- seq(from, to, length.out = 60) * pi / 180
    data.frame(x = r * sin(a), y = r * cos(a))
  }
  foul <- data.frame(x = c(-330 * sin(pi / 4), 0, 330 * sin(pi / 4)), y = c(330 * cos(pi / 4), 0, 330 * cos(pi / 4)))
  ggplot2::ggplot(b, ggplot2::aes(x, y)) +
    ggplot2::geom_path(data = foul, color = BRAND$steel) +
    ggplot2::geom_path(data = arc(95), color = BRAND$silver) +
    ggplot2::geom_path(data = arc(330), color = BRAND$steel) +
    ggplot2::geom_point(ggplot2::aes(color = Result, size = EV), alpha = 0.8) +
    ggplot2::scale_color_manual(values = RESULT_COLORS, drop = FALSE) +
    ggplot2::scale_size_continuous(range = c(1.5, 5), name = "EV") +
    ggplot2::coord_equal(xlim = c(-260, 260), ylim = c(-10, 450)) +
    ggplot2::labs(title = title) +
    ggplot2::theme_void(base_size = 13) +
    ggplot2::theme(legend.position = "bottom", legend.box = "vertical",
                   plot.title = ggplot2::element_text(face = "bold"))
}

# Zone swing / chase table by pitch type, plus an All row.
swing_decisions <- function(d) {
  d <- add_flags(d)
  empty <- data.frame(Pitch = character(), Pitches = integer(), `Zone%` = numeric(),
                      `Zone swing%` = numeric(), `Chase%` = numeric(), `Zone contact%` = numeric(),
                      `Whiff%` = numeric(), check.names = FALSE)
  if (is.null(d) || nrow(d) == 0) return(empty)
  one <- function(x, label) {
    zs <- sum(x$swing & x$in_zone)
    data.frame(Pitch = label, Pitches = nrow(x),
               `Zone%` = round(pct(sum(x$in_zone), sum(x$has_loc)), 1),
               `Zone swing%` = round(pct(zs, sum(x$in_zone)), 1),
               `Chase%` = round(pct(sum(x$chase), sum(x$out_zone)), 1),
               `Zone contact%` = round(pct(sum(x$swing & x$in_zone & !x$whiff), zs), 1),
               `Whiff%` = round(pct(sum(x$whiff), sum(x$swing)), 1), check.names = FALSE)
  }
  types <- names(sort(table(d$PitchType), decreasing = TRUE))
  rbind(do.call(rbind, lapply(types, function(t) one(d[d$PitchType == t, , drop = FALSE], t))),
        one(d, "All"))
}

plot_swing_decisions <- function(t, title = "Zone swing% vs chase%") {
  t <- t[t$Pitch != "All", , drop = FALSE]
  validate(need(nrow(t) > 0, "No pitches match these filters."))
  long <- rbind(data.frame(Pitch = t$Pitch, Kind = "Zone swing%", v = t$`Zone swing%`),
                data.frame(Pitch = t$Pitch, Kind = "Chase%", v = t$`Chase%`))
  long$Kind <- factor(long$Kind, levels = c("Zone swing%", "Chase%"))
  long$Pitch <- factor(long$Pitch, levels = t$Pitch)
  ggplot2::ggplot(long, ggplot2::aes(Pitch, v, fill = Kind)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.75), width = 0.7, na.rm = TRUE) +
    ggplot2::scale_fill_manual(values = c("Zone swing%" = BRAND$navy, "Chase%" = BRAND$steel), name = NULL) +
    ggplot2::labs(x = NULL, y = "%", title = title) +
    base_theme()
}

# One row per pitcher (or per `by`) with stuff and command numbers.
stuff_leaderboard <- function(d, by = "Pitcher") {
  d <- add_flags(d)
  if (is.null(d) || nrow(d) == 0) return(data.frame(Pitcher = character()))
  d |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::summarise(
      Pitches = dplyr::n(),
      Velo = round(safe_mean(RelSpeed), 1), `Max Velo` = round(safe_max(RelSpeed), 1),
      Spin = round(safe_mean(SpinRate)),
      IVB = round(safe_mean(InducedVertBreak), 1), HB = round(safe_mean(HorzBreak), 1),
      Extension = round(safe_mean(Extension), 2), `Rel Ht` = round(safe_mean(RelHeight), 2),
      `Strike%` = round(pct(sum(strike), dplyr::n()), 1),
      `Whiff%` = round(pct(sum(whiff), sum(swing)), 1),
      `CSW%` = round(pct(sum(csw), dplyr::n()), 1), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(Pitches)) |>
    as.data.frame(check.names = FALSE)
}

batted_ball_leaderboard <- function(d, by = "Batter") {
  d <- add_flags(d)
  if (is.null(d) || nrow(d) == 0) return(data.frame(Batter = character()))
  d$ev_bip <- ifelse(d$bip, d$ExitSpeed, NA_real_)
  d$la_bip <- ifelse(d$bip, d$Angle, NA_real_)
  d |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::summarise(
      Pitches = dplyr::n(),
      `Swing%` = round(pct(sum(swing), dplyr::n()), 1),
      `Whiff%` = round(pct(sum(whiff), sum(swing)), 1),
      `Chase%` = round(pct(sum(chase), sum(out_zone)), 1),
      BIP = sum(bip),
      `Avg EV` = round(safe_mean(ev_bip), 1), `Max EV` = round(safe_max(ev_bip), 1),
      `Avg LA` = round(safe_mean(la_bip), 1),
      `Hard%` = round(pct(sum(!is.na(ev_bip) & ev_bip >= 95), sum(!is.na(ev_bip))), 1),
      `Sweet spot%` = round(pct(sum(!is.na(la_bip) & la_bip >= 8 & la_bip <= 32), sum(!is.na(la_bip))), 1),
      .groups = "drop") |>
    dplyr::arrange(dplyr::desc(Pitches)) |>
    as.data.frame(check.names = FALSE)
}

# "Eli Carver, vs RHH, Jun 04 to Jun 20" for chart titles.
selection_label <- function(who, side_label, dates, type) {
  parts <- c(who, side_label)
  if (length(dates) == 2 && !any(is.na(dates))) {
    parts <- c(parts, paste(format(dates[1], "%b %d"), "to", format(dates[2], "%b %d")))
  }
  if (!is.null(type) && type != "All") parts <- c(parts, type)
  paste(parts[!is.na(parts) & parts != ""], collapse = ", ")
}

# Colored chips for the shared pitch-type legend.
pitch_legend <- function(types) {
  cols <- PITCH_COLORS[types]
  cols[is.na(cols)] <- PITCH_COLORS[["Other"]]
  div(class = "d-flex flex-wrap gap-3 small mb-2",
      lapply(seq_along(types), function(i) {
        span(span(class = "legend-dot", style = paste0("background:", cols[i])), types[i])
      }))
}
