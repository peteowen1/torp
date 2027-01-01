# Smooth 2-Component GMM 50m Penalty Probability Scorer
# ======================================================
# Detects AFL 50m-penalty marches directly from play-by-play coordinates and
# clock intervals without hard distance/zone cliffs.
#
# Physical geometry: a 50m penalty advances a set-piece holder (mark or free
# kick) ~46m toward goal (accounting for taking the kick ~4m behind the mark),
# clamped at the 7m goal square:
#   expected_adv = pmin(pmax(prev_gx - 7, 12), 46)
#   target_gx    = pmax(7, prev_gx - 46)
#   adv_ratio    = dx_goal / expected_adv
#   shortfall    = cur_gx - target_gx
#   log_dt       = log1p(dt_sec)
#
# Fitted strictly on seasons <= 2023 (tied-covariance 2-component GMM so the
# posterior log-odds is strictly linear in (adv_ratio, shortfall / 20, log_dt),
# eliminating Gaussian tail reversal) and multiplied by smooth logistic physical
# forward-advance gates in dx_goal and prev_gx. Every factor is C-infinity
# smooth and non-decreasing in forward advance and march duration, yielding a
# continuous probability strictly between 0 and 1 with zero hard cliffs.

#' Score smooth 50m-penalty march probability for every play-by-play row
#'
#' Evaluates the frozen (fitted on seasons 2021 to 2023) 2-component
#' tied-covariance Gaussian mixture model on consecutive same-player
#' set-piece-to-disposal pairs `(prev_desc -> description)` to estimate the
#' continuous probability that the disposal followed a 50m penalty march.
#'
#' The probability is assigned to the **disposal row** that completes the march
#' (e.g. `Kick`, `Handball`, `Ground Kick` immediately following a mark or free
#' kick by the same player in the same quarter). In the Net Points ledger
#' (`build_net_points()`), the EPV jump from marching 50m forward sits on the
#' preceding set-piece row, so `.np_build_ledger()` shifts `p_50m` by one row
#' back within each match onto that set-piece row.
#'
#' When coordinate or clock columns (`goal_x`, `period`, `period_seconds`) are
#' absent from `pbp_data` (for example in minimal synthetic fixtures), this
#' function returns a numeric vector of zeros of length `nrow(pbp_data)`.
#'
#' @param pbp_data Play-by-play data frame or data.table carrying `match_id`,
#'   `display_order`, `period`, `period_seconds`, `description`, `home_away`,
#'   `player_id`, and `goal_x`.
#' @param params Named list of frozen GMM parameters. Defaults to
#'   `NP_50M_GMM_PARAMS`.
#' @return Numeric vector of length `nrow(pbp_data)` in the input row order,
#'   with continuous values between 0 and 1 inclusive (0 on non-eligible rows).
#' @export
score_50m_penalty_prob <- function(pbp_data, params = NP_50M_GMM_PARAMS) {
  n <- nrow(pbp_data)
  out <- numeric(n)
  if (is.null(pbp_data) || n == 0L) return(out)

  need <- c("match_id", "display_order", "period", "period_seconds",
            "description", "home_away", "player_id", "goal_x")
  if (!all(need %in% names(pbp_data))) return(out)

  dt <- data.table::data.table(
    .row_ord = seq_len(n),
    match_id = as.character(pbp_data$match_id),
    display_order = pbp_data$display_order,
    period = pbp_data$period,
    period_seconds = as.numeric(pbp_data$period_seconds),
    description = as.character(pbp_data$description),
    home_away = as.character(pbp_data$home_away),
    player_id = as.character(pbp_data$player_id),
    goal_x = as.numeric(pbp_data$goal_x)
  )
  data.table::setorder(dt, match_id, display_order)

  dt[, `:=`(
    prev_m    = data.table::shift(match_id, 1L),
    prev_q    = data.table::shift(period, 1L),
    prev_p    = data.table::shift(player_id, 1L),
    prev_ha   = data.table::shift(home_away, 1L),
    prev_desc = data.table::shift(description, 1L),
    prev_gx   = data.table::shift(goal_x, 1L),
    prev_sec  = data.table::shift(period_seconds, 1L)
  )]

  elig <- !is.na(dt$prev_m) & dt$match_id == dt$prev_m &
    !is.na(dt$period) & !is.na(dt$prev_q) & dt$period == dt$prev_q &
    !is.na(dt$player_id) & !is.na(dt$prev_p) & dt$player_id == dt$prev_p &
    !is.na(dt$home_away) & !is.na(dt$prev_ha) & dt$home_away == dt$prev_ha &
    dt$prev_desc %chin% NP_50M_SET_PIECE_DESCS &
    dt$description %chin% NP_50M_DISP_DESCS &
    is.finite(dt$prev_gx) & is.finite(dt$goal_x) &
    is.finite(dt$period_seconds) & is.finite(dt$prev_sec)

  if (!any(elig)) return(out)

  e <- dt[elig]
  dx_goal <- e$prev_gx - e$goal_x
  dt_sec <- pmin(pmax(e$period_seconds - e$prev_sec, 0), 120)
  expected_adv <- pmin(pmax(e$prev_gx - 7, 12), 46)
  target_gx <- pmax(7, e$prev_gx - 46)
  shortfall <- pmin(pmax(e$goal_x - target_gx, -25), 50)
  adv_ratio <- pmin(pmax(dx_goal / expected_adv, -0.5), 2.2)
  log_dt <- log1p(dt_sec)

  eta <- params[["intercept"]] +
    params[["w_adv_ratio"]] * adv_ratio +
    params[["w_shortfall_20"]] * (shortfall / 20) +
    params[["w_log_dt"]] * log_dt

  p_gmm <- stats::plogis(pmin(pmax(eta, -40), 40))
  gate_dx <- stats::plogis(pmin(pmax((dx_goal - params[["gate_dx_mid"]]) / params[["gate_dx_scale"]], -40), 40))
  gate_gx <- stats::plogis(pmin(pmax((e$prev_gx - params[["gate_gx_mid"]]) / params[["gate_gx_scale"]], -40), 40))

  out[e$.row_ord] <- p_gmm * gate_dx * gate_gx
  out
}
