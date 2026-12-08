# TrackMan stat calculations and ggplot charts for one game (the postgame view).

STRIKE_CALLS <- c("StrikeCalled", "StrikeSwinging", "FoulBall", "FoulBallNotFieldable",
                  "FoulBallFieldable", "InPlay")
SWING_CALLS  <- setdiff(STRIKE_CALLS, "StrikeCalled")
HIT_RESULTS  <- c("Single", "Double", "Triple", "HomeRun")

# Percent with NA when the denominator is 0.
pct <- function(n, d) ifelse(is.na(d) | d == 0, NA_real_, 100 * n / d)

# Turn -Inf / Inf / NaN (max or mean of an empty group) into NA.
clean_num <- function(x) { x[!is.finite(x)] <- NA_real_; x }
safe_mean <- function(x) clean_num(suppressWarnings(mean(x, na.rm = TRUE)))
safe_max  <- function(x) clean_num(suppressWarnings(max(x, na.rm = TRUE)))

add_flags <- function(d) {
  if (is.null(d)) return(NULL)
  pc <- d$PitchCall
  d$strike   <- pc %in% STRIKE_CALLS
  d$swing    <- pc %in% SWING_CALLS
  d$whiff    <- pc %in% "StrikeSwinging"
  d$csw      <- pc %in% c("StrikeCalled", "StrikeSwinging")
  d$has_loc  <- !is.na(d$PlateLocSide) & !is.na(d$PlateLocHeight)
  d$in_zone  <- d$has_loc & d$PlateLocSide >= ZONE$x[1] & d$PlateLocSide <= ZONE$x[2] &
                d$PlateLocHeight >= ZONE$z[1] & d$PlateLocHeight <= ZONE$z[2]
  d$out_zone <- d$has_loc & !d$in_zone
  d$chase    <- d$swing & d$out_zone
  d$bip      <- pc %in% "InPlay"
  d$is_k     <- d$KorBB %in% "Strikeout"
  d$is_bb    <- d$KorBB %in% "Walk"
  d$is_hbp   <- pc %in% "HitByPitch"
  d$pa_end   <- d$is_k | d$is_bb | d$bip | d$is_hbp
  d$hit      <- d$bip & d$PlayResult %in% HIT_RESULTS
  d$hard_hit <- d$bip & !is.na(d$ExitSpeed) & d$ExitSpeed >= 95
  d
}

order_pitches <- function(d) d[order(d$GameKey, d$Inning, d$PitchNo), , drop = FALSE]

# One-line pitcher summary.
pitcher_line <- function(d) {
  d <- add_flags(d)
  data.frame(
    Pitches = nrow(d),
    `Strike%` = pct(sum(d$strike), nrow(d)),
    BF = sum(d$pa_end), K = sum(d$is_k), BB = sum(d$is_bb), H = sum(d$hit),
    `Whiff%` = pct(sum(d$whiff), sum(d$swing)),
    `CSW%` = pct(sum(d$csw), nrow(d)),
    `Chase%` = pct(sum(d$chase), sum(d$out_zone)),
    `Hard hit` = sum(d$hard_hit),
    check.names = FALSE)
}

pitch_mix <- function(d) {
  d <- add_flags(d)
  if (is.null(d) || nrow(d) == 0) {
    return(data.frame(Pitch = character(), `#` = integer(), check.names = FALSE))
  }
  tot <- nrow(d)
  d |>
    dplyr::group_by(Pitch = PitchType) |>
    dplyr::summarise(
      `#` = dplyr::n(),
      `Use%` = pct(dplyr::n(), tot),
      Velo = safe_mean(RelSpeed), Max = safe_max(RelSpeed),
      Spin = safe_mean(SpinRate),
      IVB = safe_mean(InducedVertBreak), HB = safe_mean(HorzBreak),
      `Rel Ht` = safe_mean(RelHeight), Ext = safe_mean(Extension),
      `Strike%` = pct(sum(strike), dplyr::n()),
      `Zone%` = pct(sum(in_zone), sum(has_loc)),
      `Whiff%` = pct(sum(whiff), sum(swing)),
      .groups = "drop") |>
    dplyr::arrange(dplyr::desc(`#`)) |>
    dplyr::mutate(dplyr::across(c(`Use%`, Velo, Max, IVB, HB, `Strike%`, `Zone%`, `Whiff%`),
                                ~ round(.x, 1)),
                  Spin = round(Spin), `Rel Ht` = round(`Rel Ht`, 2), Ext = round(Ext, 2)) |>
    as.data.frame(check.names = FALSE)
}

pitch_scale <- function(d) {
  types <- unique(d$PitchType)
  cols <- PITCH_COLORS[types]
  cols[is.na(cols)] <- PITCH_COLORS[["Other"]]
  names(cols) <- types
  ggplot2::scale_color_manual(values = cols, name = "Pitch")
}

base_theme <- function() {
  ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(legend.position = "bottom", plot.title = ggplot2::element_text(face = "bold"),
                   panel.grid.minor = ggplot2::element_blank())
}

plot_movement <- function(d, title = "Movement (pitcher view)") {
  ggplot2::ggplot(d, ggplot2::aes(HorzBreak, InducedVertBreak, color = PitchType)) +
    ggplot2::geom_hline(yintercept = 0, color = BRAND$silver) +
    ggplot2::geom_vline(xintercept = 0, color = BRAND$silver) +
    ggplot2::geom_point(size = 2.6, alpha = 0.8, na.rm = TRUE) +
    pitch_scale(d) +
    ggplot2::coord_equal(xlim = c(-25, 25), ylim = c(-25, 25)) +
    ggplot2::labs(x = "Horizontal break (in)", y = "Induced vertical break (in)", title = title) +
    base_theme()
}

zone_layers <- function() {
  plate <- data.frame(x = c(-0.708, 0.708, 0.708, 0, -0.708),
                      y = c(0.45, 0.45, 0.30, 0.15, 0.30))
  list(
    ggplot2::annotate("rect", xmin = ZONE$x[1], xmax = ZONE$x[2], ymin = ZONE$z[1],
                      ymax = ZONE$z[2], fill = NA, color = BRAND$black, linewidth = 0.7),
    ggplot2::geom_polygon(data = plate, ggplot2::aes(x, y), inherit.aes = FALSE,
                          fill = BRAND$white, color = BRAND$black)
  )
}

plot_locations <- function(d, title = "Locations (catcher view)") {
  ggplot2::ggplot(d, ggplot2::aes(PlateLocSide, PlateLocHeight, color = PitchType)) +
    zone_layers() +
    ggplot2::geom_point(size = 2.6, alpha = 0.8, na.rm = TRUE) +
    pitch_scale(d) +
    ggplot2::coord_equal(xlim = c(-2.2, 2.2), ylim = c(0, 5)) +
    ggplot2::labs(x = NULL, y = NULL, title = title) +
    base_theme() +
    ggplot2::theme(axis.text = ggplot2::element_blank(), panel.grid = ggplot2::element_blank())
}

plot_velo_by_pitch <- function(d, title = "Velocity by pitch number") {
  d <- order_pitches(d)
  d$n <- seq_len(nrow(d))
  ggplot2::ggplot(d, ggplot2::aes(n, RelSpeed, color = PitchType)) +
    ggplot2::geom_point(size = 2.2, na.rm = TRUE) +
    pitch_scale(d) +
    ggplot2::labs(x = "Pitch number", y = "Velo (mph)", title = title) +
    base_theme()
}

pitch_log <- function(d) {
  d <- order_pitches(d)
  data.frame(
    Inn = d$Inning, Batter = d$Batter,
    Count = paste0(d$Balls, "-", d$Strikes),
    Pitch = d$PitchType, Velo = round(d$RelSpeed, 1), Spin = round(d$SpinRate),
    IVB = round(d$InducedVertBreak, 1), HB = round(d$HorzBreak, 1),
    Call = d$PitchCall,
    Result = ifelse(d$PitchCall %in% "InPlay", d$PlayResult,
                    ifelse(d$KorBB %in% c("Strikeout", "Walk"), d$KorBB, "")),
    EV = round(d$ExitSpeed, 1), LA = round(d$Angle))
}

hitter_summary <- function(d) {
  d <- add_flags(d)
  if (is.null(d) || nrow(d) == 0) return(data.frame(Batter = character()))
  d |>
    dplyr::group_by(Batter) |>
    dplyr::summarise(
      PA = sum(pa_end), H = sum(hit), K = sum(is_k), BB = sum(is_bb),
      Pitches = dplyr::n(),
      `Swing%` = round(pct(sum(swing), dplyr::n()), 1),
      `Whiff%` = round(pct(sum(whiff), sum(swing)), 1),
      `Chase%` = round(pct(sum(chase), sum(out_zone)), 1),
      `Avg EV` = round(safe_mean(ExitSpeed[bip]), 1),
      `Max EV` = round(safe_max(ExitSpeed[bip]), 1),
      `95+` = sum(hard_hit),
      .groups = "drop") |>
    as.data.frame(check.names = FALSE)
}

pitch_outcome <- function(pc) {
  ifelse(pc %in% "StrikeSwinging", "Whiff",
  ifelse(pc %in% "InPlay", "In play",
  ifelse(grepl("^Foul", pc), "Foul",
  ifelse(pc %in% "StrikeCalled", "Called strike", "Ball"))))
}

plot_pitches_seen <- function(d, title = "Pitches seen (catcher view)") {
  d$Outcome <- factor(pitch_outcome(d$PitchCall), levels = names(OUTCOME_COLORS))
  ggplot2::ggplot(d, ggplot2::aes(PlateLocSide, PlateLocHeight, color = Outcome)) +
    zone_layers() +
    ggplot2::geom_point(size = 2.6, alpha = 0.85, na.rm = TRUE) +
    ggplot2::scale_color_manual(values = OUTCOME_COLORS, drop = FALSE) +
    ggplot2::coord_equal(xlim = c(-2.2, 2.2), ylim = c(0, 5)) +
    ggplot2::labs(x = NULL, y = NULL, title = title) +
    base_theme() +
    ggplot2::theme(axis.text = ggplot2::element_blank(), panel.grid = ggplot2::element_blank())
}

batted_balls <- function(d) {
  d <- order_pitches(d[d$PitchCall %in% "InPlay", , drop = FALSE])
  data.frame(Inn = d$Inning, Batter = d$Batter, Pitcher = d$Pitcher, Pitch = d$PitchType,
             Velo = round(d$RelSpeed, 1), Result = d$PlayResult,
             EV = round(d$ExitSpeed, 1), LA = round(d$Angle), Dist = round(d$Distance))
}
