# Shot Model v2: Dual-Track Kicker-Agnostic & Causal Kicker-Aware xScore Engine
# =============================================================================
# Track A (`xscore_geo`): Purely kicker-agnostic "Shot Quality" combining a
#   29-parameter analytical 2D Normal-CDF Physics Core with 3-class XGBoost,
#   Physics-Offset Residual XGBoost, and 2-Stage Factorized XGBoost
#   (P(score) * P(goal | score)). Guaranteed 100% player-invariant (zero
#   player_id, zero player_position, zero physique).
#
# Track B (`xscore_full`): Strictly causal, pre-match updating kicker-aware
#   "Expected Conversion" combining Gameweek-by-Gameweek Newton-IRLS
#   Hierarchical Random Effects, Online State-Space Extended Kalman Filter,
#   Two-Horizon Exponential Decay (90d fast / 900d slow), Multilevel
#   Context-Specific Shrinkage (set-shot/open-play, long/short range,
#   left/right pocket), 7-point Gauss-Hermite Posterior Predictive Integration,
#   and Residual XGBoost with Rookie Cold-Start calibration.

# ---- Internal Math Helpers --------------------------------------------------

.shot_v2_subtended_angle <- function(gx, y_val, half_w) {
  gx_safe <- pmax(gx, 0.25)
  abs(atan2(y_val + half_w, gx_safe) - atan2(y_val - half_w, gx_safe))
}

.shot_v2_softmax <- function(Z) {
  z_max <- apply(Z, 1L, max)
  E <- exp(Z - z_max)
  E / rowSums(E)
}

.shot_v2_clip_probs <- function(P, eps = 1e-7) {
  P <- pmin(pmax(P, eps), 1 - eps)
  P / rowSums(P)
}

.shot_v2_gh_sigmoid <- function(mu_vec, sd_vec) {
  # Exact 7-point Gauss-Hermite expectation E[plogis(mu + sd * Z)], Z ~ N(0, 1)
  Z_mat <- outer(mu_vec, rep(1, length(SHOT_V2_GH_Z))) +
    outer(sd_vec, SHOT_V2_GH_Z)
  as.numeric(stats::plogis(Z_mat) %*% SHOT_V2_GH_W)
}

.shot_v2_log_blend <- function(prob_list, weights) {
  weights <- as.numeric(weights)
  weights <- weights / sum(weights)
  acc <- matrix(0, nrow = nrow(prob_list[[1L]]), ncol = 3L)
  for (i in seq_along(prob_list)) {
    if (weights[i] > 0) {
      acc <- acc + weights[i] * log(pmax(prob_list[[i]], 1e-7))
    }
  }
  .shot_v2_clip_probs(.shot_v2_softmax(acc))
}

.shot_v2_num_geo_cols <- function() {
  c(
    "goal_x_near", "y_signed", "abs_y_clean", "dist_center", "log_dist",
    "goal_angle", "total_score_angle", "behind_angle", "goal_to_score_angle_ratio",
    "center_angle", "signed_center_angle", "eff_goal_width", "dist_x_angle",
    "near_post_dist", "far_post_dist", "is_extreme_range", "is_goal_square",
    "venue_length", "venue_width",
    "lag_goal_x", "lag_goal_x5", "lag_y", "speed1", "speed5",
    "dt_prev1", "log_dt_prev1", "dt_prev2", "chain_len_prior", "chain_dur_prior",
    "same_player_prev1", "same_team_prev1", "is_set_shot", "is_play_on_ss",
    "is_long_delay_ss", "dx_prev1", "dy_prev1", "d_abs_y_prev1",
    "move_dist_prev1", "move_speed_prev1", "heading_to_goal",
    "n_events_3s", "n_events_5s", "n_cont_5s", "had_spoil_5s", "had_bounce_chain",
    "had_f50_prev2", "n_hb_chain", "n_kick_chain", "opp_touch_5s",
    "is_roof_num", "eff_wind", "eff_precip", "eff_log_precip", "eff_is_rain",
    "eff_humidity", "eff_temp", "dist_x_wind", "dist_x_rain",
    "ss_x_dist", "ss_x_angle", "open_x_sp5", "open_x_cont",
    "home", "round_number", "is_finals", "period",
    "est_qtr_elapsed", "est_qtr_remaining", "est_match_elapsed", "est_match_remaining",
    "points_diff", "abs_points_diff", "is_q4_close", "is_late_qtr",
    "tot_goals", "team_prior_shots_match"
  )
}

.shot_v2_cat_geo_cols <- function() {
  c("play_type", "phase_of_play", "initial_state", "prev1_desc", "prev2_desc", "venue_name")
}

# ---- 1. Leak-Free Pre-Shot Feature Preparation ------------------------------

#' Prepare Leak-Free Pre-Shot Features for Shot Model v2
#'
#' Extracts strictly pre-shot geometry, physics angles (exact 6.4m goal face and
#' 19.2m total scoring face), preceding chain kinematics and 5-second defensive
#' congestion counts, roof-masked weather (`Marvel Stadium` zeroed), and
#' optional player biographical features (kept strictly out of Track A).
#'
#' @param pbp Play-by-play data frame (output of [clean_pbp()] / [load_pbp()]).
#'   Can contain all play-by-play rows (preferred, so prior chain kinematics and
#'   in-game shot counts are computed) or pre-filtered shot rows.
#' @param chains Optional raw chains data frame (`load_chains()`). When supplied,
#'   raw chain events dropped before PBP (e.g. `Spoil`, `Contest Target`,
#'   `Bounce`, `Tackle`) are used for strictly prior chain kinematics and
#'   congestion features. When `NULL`, prior chain features are computed from
#'   `pbp` itself.
#' @param weather Optional match-level weather data frame (`load_weather()`).
#'   When supplied, joins `wind_avg`, `precipitation_total`, `temp_avg`,
#'   `humidity_avg`, and `is_roof` by `match_id` and masks wind/rain to zero
#'   under closed roofs (`is_roof == TRUE`).
#' @param player_details Optional player details data frame (`load_player_details()`),
#'   used strictly by Track B (`height_cm`, `weight_kg`, `age`, `debut_year`).
#' @param shots_only Logical, default `TRUE`. If `TRUE`, filters the returned
#'   data.table to `shot_at_goal == TRUE` rows.
#'
#' @return A `data.table` sorted chronologically (`utc_ts`, `match_id`, `period`,
#'   `display_order`) with all pre-shot v2 feature columns attached.
#' @export
#' @importFrom data.table as.data.table setorder shift fifelse fcase copy
prepare_shot_v2_features <- function(pbp,
                                     chains = NULL,
                                     weather = NULL,
                                     player_details = NULL,
                                     shots_only = TRUE) {
  if (!is.data.frame(pbp) || nrow(pbp) == 0L) {
    cli::cli_abort("{.arg pbp} must be a non-empty data frame.")
  }

  dt <- data.table::as.data.table(pbp)

  if (!"match_id" %in% names(dt)) dt[, match_id := "M0"]
  if (!"display_order" %in% names(dt)) dt[, display_order := seq_len(.N)]
  if (!"period" %in% names(dt)) dt[, period := 1L]
  if (!"period_seconds" %in% names(dt)) dt[, period_seconds := 600]
  if (!"chain_number" %in% names(dt)) dt[, chain_number := seq_len(.N)]
  if (!"venue_length" %in% names(dt)) dt[, venue_length := 160]
  if (!"team_id" %in% names(dt)) dt[, team_id := "T0"]
  if (!"player_id" %in% names(dt)) {
    dt[, player_id := if ("player_id_shot" %in% names(dt)) as.character(player_id_shot) else "UNK"]
  }
  if (!"x" %in% names(dt) && "goal_x" %in% names(dt)) {
    vlen_tmp <- as.numeric(dt$venue_length)
    vlen_tmp[!is.finite(vlen_tmp)] <- 160
    dt[, x := vlen_tmp / 2 - as.numeric(goal_x)]
  }
  if (!"y" %in% names(dt) && "abs_y" %in% names(dt)) {
    dt[, y := as.numeric(abs_y)]
  }
  if (!"shot_at_goal" %in% names(dt)) dt[, shot_at_goal := TRUE]
  dt[, `_input_row_id` := seq_len(.N)]
  if (!"season" %in% names(dt) && "match_id" %in% names(dt)) {
    dt[, season := suppressWarnings(as.integer(substr(as.character(match_id), 5L, 8L)))]
  }
  if (!"utc_ts" %in% names(dt)) {
    if ("utc_start_time" %in% names(dt)) {
      ts_val <- suppressWarnings(as.numeric(lubridate::ymd_hms(dt$utc_start_time, quiet = TRUE)))
      dt[, utc_ts := data.table::fifelse(is.finite(ts_val), ts_val, 0)]
    } else if ("date" %in% names(dt)) {
      ts_val <- suppressWarnings(as.numeric(as.POSIXct(dt$date, tz = "UTC")))
      dt[, utc_ts := data.table::fifelse(is.finite(ts_val), ts_val, 0)]
    } else {
      dt[, utc_ts := 0]
    }
  }

  data.table::setorder(dt, utc_ts, match_id, period, display_order)

  # Strictly causal within-match prior action/shot counts (computed BEFORE shot filter)
  if ("player_id" %in% names(dt)) {
    dt[, player_prior_actions_match := seq_len(.N) - 1L, by = .(match_id, player_id)]
    is_s <- as.integer(!is.na(dt$shot_at_goal) & dt$shot_at_goal == TRUE)
    is_g <- if ("points_shot" %in% names(dt)) as.integer(!is.na(dt$points_shot) & dt$points_shot == 6) else integer(nrow(dt))
    is_b <- if ("points_shot" %in% names(dt)) as.integer(!is.na(dt$points_shot) & dt$points_shot == 1) else integer(nrow(dt))
    dt[, `_is_s` := is_s]
    dt[, `_is_g` := is_g]
    dt[, `_is_b` := is_b]
    dt[, player_prior_shots_match   := cumsum(`_is_s`) - `_is_s`, by = .(match_id, player_id)]
    dt[, player_prior_goals_match   := cumsum(`_is_g`) - `_is_g`, by = .(match_id, player_id)]
    dt[, player_prior_behinds_match := cumsum(`_is_b`) - `_is_b`, by = .(match_id, player_id)]
    if ("team_id" %in% names(dt)) {
      dt[, team_prior_shots_match := cumsum(`_is_s`) - `_is_s`, by = .(match_id, team_id)]
    } else {
      dt[, team_prior_shots_match := 0L]
    }
    dt[, c("_is_s", "_is_g", "_is_b") := NULL]
  } else {
    dt[, `:=`(
      player_prior_actions_match = 0L, player_prior_shots_match = 0L,
      player_prior_goals_match = 0L, player_prior_behinds_match = 0L,
      team_prior_shots_match = 0L
    )]
  }

  # Extract strictly prior chain kinematics & congestion from raw `chains` (or `pbp` fallback)
  src <- if (!is.null(chains) && is.data.frame(chains) && nrow(chains) > 0L) {
    data.table::as.data.table(chains)
  } else {
    dt
  }
  chain_feats <- .extract_strict_prior_chain_features(dt, src)

  if (isTRUE(shots_only)) {
    keep_mask <- !is.na(dt$shot_at_goal) & dt$shot_at_goal == TRUE
    dt <- dt[keep_mask]
    chain_feats <- chain_feats[keep_mask]
  }

  # Attach strictly prior chain features
  for (cn in names(chain_feats)) {
    dt[, (cn) := chain_feats[[cn]]]
  }

  # Join roof-masked weather if supplied
  if (!is.null(weather) && is.data.frame(weather) && nrow(weather) > 0L && "match_id" %in% names(weather)) {
    wdt <- unique(data.table::as.data.table(weather)[, intersect(
      c("match_id", "temp_avg", "precipitation_total", "wind_avg", "humidity_avg", "is_roof"),
      names(weather)
    ), with = FALSE], by = "match_id")
    # Drop overlapping weather cols on dt before join
    overlap <- setdiff(names(wdt), "match_id")
    for (oc in intersect(overlap, names(dt))) dt[, (oc) := NULL]
    dt <- wdt[dt, on = "match_id"]
  }

  # Roof masking (Principle 7: Marvel Stadium closed roof zeros wind & rain!)
  is_roof_v <- if ("is_roof" %in% names(dt)) {
    as.numeric(!is.na(dt$is_roof) & dt$is_roof == TRUE)
  } else if ("venue_name" %in% names(dt)) {
    as.numeric(grepl("Marvel|Docklands", as.character(dt$venue_name), ignore.case = TRUE))
  } else {
    rep(0, nrow(dt))
  }
  wind_raw   <- if ("wind_avg" %in% names(dt)) as.numeric(dt$wind_avg) else rep(12, nrow(dt))
  precip_raw <- if ("precipitation_total" %in% names(dt)) as.numeric(dt$precipitation_total) else rep(0, nrow(dt))
  hum_raw    <- if ("humidity_avg" %in% names(dt)) as.numeric(dt$humidity_avg) else rep(60, nrow(dt))
  temp_raw   <- if ("temp_avg" %in% names(dt)) as.numeric(dt$temp_avg) else rep(16, nrow(dt))

  wind_raw[!is.finite(wind_raw)]     <- 12
  precip_raw[!is.finite(precip_raw)] <- 0
  hum_raw[!is.finite(hum_raw)]       <- 60
  temp_raw[!is.finite(temp_raw)]     <- 16

  dt[, `:=`(
    is_roof_num    = is_roof_v,
    eff_wind       = wind_raw * (1 - is_roof_v),
    eff_precip     = precip_raw * (1 - is_roof_v),
    eff_log_precip = log1p(pmax(0, precip_raw * (1 - is_roof_v))),
    eff_is_rain    = as.numeric(precip_raw * (1 - is_roof_v) > 0.2),
    eff_humidity   = ifelse(is_roof_v > 0.5, 50, hum_raw),
    eff_temp       = ifelse(is_roof_v > 0.5, 20, temp_raw)
  )]

  # Join player biographical features (Track B ONLY)
  if (!is.null(player_details) && is.data.frame(player_details) && nrow(player_details) > 0L) {
    pdd <- data.table::as.data.table(player_details)
    keep_pd <- intersect(c("player_id", "season", "height_cm", "weight_kg", "age", "debut_year"), names(pdd))
    if (all(c("player_id", "season") %in% keep_pd)) {
      pdd <- unique(pdd[, keep_pd, with = FALSE], by = c("player_id", "season"))
      for (oc in setdiff(keep_pd, c("player_id", "season"))) {
        if (oc %in% names(dt)) dt[, (oc) := NULL]
      }
      dt <- pdd[dt, on = c("player_id", "season")]
    }
  }
  for (pc in c("height_cm", "weight_kg", "age", "debut_year")) {
    if (!pc %in% names(dt)) dt[, (pc) := NA_real_]
    dt[, (pc) := suppressWarnings(as.numeric(get(pc)))]
  }
  dt[, experience_yrs := pmin(pmax(as.numeric(season) - debut_year, 0), 25)]
  dt[, bmi := weight_kg / ((height_cm / 100)^2)]

  # Exact physics shot geometry (near-goal folded safely)
  vlen <- if ("venue_length" %in% names(dt)) as.numeric(dt$venue_length) else rep(160, nrow(dt))
  vlen[!is.finite(vlen)] <- 160
  vwid <- if ("venue_width" %in% names(dt)) as.numeric(dt$venue_width) else rep(135, nrow(dt))
  vwid[!is.finite(vwid)] <- 135
  dt[, `:=`(venue_length = vlen, venue_width = vwid)]

  gx_raw <- if ("goal_x" %in% names(dt)) as.numeric(dt$goal_x) else vlen / 2 - as.numeric(dt$x)
  gx_near <- pmax(pmin(gx_raw, vlen - gx_raw), 0)
  y_s <- as.numeric(dt$y)
  y_s[!is.finite(y_s)] <- 0
  ay <- abs(y_s)
  dc <- sqrt(gx_near^2 + ay^2)

  ga <- .shot_v2_subtended_angle(gx_near, y_s, SHOT_V2_GOAL_WIDTH / 2)
  ta <- .shot_v2_subtended_angle(gx_near, y_s, SHOT_V2_BEHIND_TOTAL_WIDTH / 2)
  ba <- pmax(0, ta - ga)
  ca <- atan2(ay, pmax(gx_near, 0.5))
  sca <- atan2(y_s, pmax(gx_near, 0.5))

  is_ss <- as.numeric(as.character(dt$phase_of_play) == "Set Shot")
  is_ss[is.na(is_ss)] <- 0

  dt[, `:=`(
    goal_x_near               = gx_near,
    y_signed                  = y_s,
    abs_y_clean               = ay,
    dist_center               = dc,
    log_dist                  = log1p(dc),
    goal_angle                = ga,
    total_score_angle         = ta,
    behind_angle              = ba,
    goal_to_score_angle_ratio = ga / pmax(ta, 1e-4),
    center_angle              = ca,
    signed_center_angle       = sca,
    eff_goal_width            = SHOT_V2_GOAL_WIDTH * cos(ca),
    dist_x_angle              = dc * ca,
    near_post_dist            = sqrt(gx_near^2 + pmax(0, ay - SHOT_V2_GOAL_WIDTH / 2)^2),
    far_post_dist             = sqrt(gx_near^2 + (ay + SHOT_V2_GOAL_WIDTH / 2)^2),
    is_extreme_range          = as.numeric(dc >= 52),
    is_goal_square            = as.numeric(gx_near <= 10 & ay <= 4.5),
    is_set_shot               = is_ss,
    dist_x_wind               = dc * eff_wind / 100,
    dist_x_rain               = dc * eff_log_precip / 40,
    ss_x_dist                 = is_ss * dc,
    ss_x_angle                = is_ss * ca
  )]

  # Ensure optional PBP numeric columns exist with safe defaults
  for (col_def in list(
    list("lag_goal_x", 35), list("lag_goal_x5", 50), list("lag_y", 0),
    list("speed1", 0), list("speed5", 0), list("home", 0),
    list("round_number", 10), list("period", 1),
    list("est_qtr_elapsed", 600), list("est_qtr_remaining", 600),
    list("est_match_elapsed", 2400), list("est_match_remaining", 2400),
    list("points_diff", 0), list("tot_goals", 0)
  )) {
    cn <- col_def[[1L]]; dv <- col_def[[2L]]
    if (!cn %in% names(dt)) dt[, (cn) := dv]
    v <- as.numeric(dt[[cn]])
    v[!is.finite(v)] <- dv
    dt[, (cn) := v]
  }

  dt[, `:=`(
    open_x_sp5      = (1 - is_set_shot) * speed5,
    open_x_cont     = (1 - is_set_shot) * n_cont_5s,
    is_play_on_ss   = as.numeric(is_set_shot == 1 & dt_prev1 <= 6),
    is_long_delay_ss = as.numeric(is_set_shot == 1 & dt_prev1 >= 45),
    is_finals       = as.numeric(round_number >= 25),
    abs_points_diff = abs(points_diff),
    is_q4_close     = as.numeric(period == 4 & abs(points_diff) <= 18),
    is_late_qtr     = as.numeric(est_qtr_remaining <= 120)
  )]

  # Ensure categorical columns exist
  for (cc in c("play_type", "phase_of_play", "initial_state", "venue_name", "player_position_fac")) {
    if (!cc %in% names(dt)) dt[, (cc) := "Unknown"]
    v <- as.character(dt[[cc]])
    v[is.na(v) | !nzchar(v)] <- "Unknown"
    dt[, (cc) := v]
  }

  # Target coding when points_shot is available (0=clanger/miss, 1=behind, 2=goal)
  if ("points_shot" %in% names(dt)) {
    ps <- as.numeric(dt$points_shot)
    dt[, y_cls := data.table::fcase(
      ps == 6, 2L,
      ps == 1, 1L,
      default = 0L
    )]
    dt[, pts := data.table::fifelse(is.na(ps), 0, ps)]
  }

  if (isTRUE(shots_only)) {
    data.table::setorder(dt, utc_ts, match_id, period, display_order)
  } else {
    data.table::setorder(dt, `_input_row_id`)
  }
  dt[, `_input_row_id` := NULL]
  dt
}

#' Strictly Prior Chain Kinematics & Congestion Extractor
#' @keywords internal
.extract_strict_prior_chain_features <- function(dt, src) {
  n <- nrow(dt)
  # Vectorized extraction on `src` grouped by (match_id, chain_number) strictly lagged
  s <- data.table::copy(src[, intersect(
    c("match_id", "chain_number", "display_order", "period_seconds", "description",
      "player_id", "team_id", "x", "y", "venue_length"),
    names(src)
  ), with = FALSE])
  if (!"display_order" %in% names(s)) s[, display_order := seq_len(.N)]
  if (!"chain_number" %in% names(s))  s[, chain_number := 1L]
  if (!"period_seconds" %in% names(s)) s[, period_seconds := 0]
  if (!"description" %in% names(s))    s[, description := "Unknown"]
  if (!"player_id" %in% names(s))      s[, player_id := ""]
  if (!"team_id" %in% names(s))        s[, team_id := ""]
  if (!"x" %in% names(s))              s[, x := 0]
  if (!"y" %in% names(s))              s[, y := 0]
  if (!"venue_length" %in% names(s))   s[, venue_length := 160]

  data.table::setorder(s, match_id, chain_number, display_order)

  # Flat vectorized prior lags & chain counts (100x faster than 55k-group data.table shift loops!)
  n_s <- nrow(s)
  desc_v <- as.character(s$description); desc_v[is.na(desc_v)] <- "Unknown"
  sec_v  <- as.numeric(s$period_seconds)
  x_v    <- as.numeric(s$x)
  y_v    <- as.numeric(s$y)
  pid_v  <- as.character(s$player_id); pid_v[is.na(pid_v)] <- ""
  tid_v  <- as.character(s$team_id); tid_v[is.na(tid_v)] <- ""

  # Integer group boundary detection on sorted (match_id, chain_number)
  is_new_g <- c(TRUE, s$match_id[-1L] != s$match_id[-n_s] | s$chain_number[-1L] != s$chain_number[-n_s])
  gid <- cumsum(is_new_g)
  g_start <- which(is_new_g)
  g_start_for_row <- g_start[gid]

  same1 <- if (n_s > 1L) c(FALSE, gid[-1L] == gid[-n_s]) else FALSE
  same2 <- if (n_s > 2L) c(FALSE, FALSE, gid[-c(1L, 2L)] == gid[-c(n_s - 1L, n_s)]) else rep(FALSE, n_s)

  lag1_chr <- function(v, fill) if (n_s > 1L) ifelse(same1, c(fill, v[-n_s]), fill) else rep(fill, n_s)
  lag1_num <- function(v)       if (n_s > 1L) ifelse(same1, c(NA_real_, v[-n_s]), NA_real_) else rep(NA_real_, n_s)
  lag2_chr <- function(v, fill) if (n_s > 2L) ifelse(same2, c(fill, fill, v[-c(n_s - 1L, n_s)]), fill) else rep(fill, n_s)
  lag2_num <- function(v)       if (n_s > 2L) ifelse(same2, c(NA_real_, NA_real_, v[-c(n_s - 1L, n_s)]), NA_real_) else rep(NA_real_, n_s)

  cont_v   <- as.integer(desc_v %in% SHOT_V2_CONTESTED_DESCS)
  spoil_v  <- as.integer(desc_v == "Spoil")
  bounce_v <- as.integer(desc_v == "Bounce")
  hb_v     <- as.integer(desc_v == "Handball")
  kick_v   <- as.integer(desc_v == "Kick")

  # Vectorized prior cumulative count within each group via global cumsum minus group-start offset!
  prior_cumsum_grp <- function(v) {
    cs <- cumsum(v)
    base_off <- ifelse(g_start_for_row > 1L, cs[pmax(1L, g_start_for_row - 1L)], 0)
    (cs - base_off) - v
  }

  s[, `:=`(
    prev1_desc       = lag1_chr(desc_v, "NONE"),
    prev2_desc       = lag2_chr(desc_v, "NONE"),
    prev1_sec        = lag1_num(sec_v),
    prev2_sec        = lag2_num(sec_v),
    prev1_x          = lag1_num(x_v),
    prev1_y          = lag1_num(y_v),
    prev1_pid        = lag1_chr(pid_v, ""),
    prev1_tid        = lag1_chr(tid_v, ""),
    chain_len_prior  = seq_len(n_s) - g_start_for_row,
    chain_start_sec  = sec_v[g_start_for_row],
    had_bounce_chain = as.numeric(prior_cumsum_grp(bounce_v) > 0),
    n_hb_chain       = as.numeric(prior_cumsum_grp(hb_v)),
    n_kick_chain     = as.numeric(prior_cumsum_grp(kick_v))
  )]

  # Strictly prior 3s / 5s congestion counts via flat vectorized lag shift + group-id boundary check
  n3 <- numeric(n_s); n5 <- numeric(n_s); nc5 <- numeric(n_s)
  sp5 <- numeric(n_s); ot5 <- numeric(n_s)
  for (lag_k in 1:6) {
    if (n_s <= lag_k) break
    idx_cur <- (lag_k + 1L):n_s
    idx_lag <- seq_len(n_s - lag_k)
    same_g <- gid[idx_cur] == gid[idx_lag]
    dt_k <- sec_v[idx_cur] - sec_v[idx_lag]
    in3 <- same_g & !is.na(dt_k) & dt_k >= 0 & dt_k <= 3
    in5 <- same_g & !is.na(dt_k) & dt_k >= 0 & dt_k <= 5
    n3[idx_cur]  <- n3[idx_cur]  + as.numeric(in3)
    n5[idx_cur]  <- n5[idx_cur]  + as.numeric(in5)
    nc5[idx_cur] <- nc5[idx_cur] + as.numeric(in5 & cont_v[idx_lag] == 1L)
    sp5[idx_cur] <- pmax(sp5[idx_cur], as.numeric(in5 & spoil_v[idx_lag] == 1L))
    ot5[idx_cur] <- pmax(ot5[idx_cur], as.numeric(in5 & nzchar(tid_v[idx_lag]) & tid_v[idx_lag] != tid_v[idx_cur]))
  }
  s[, `:=`(
    n_events_3s = n3, n_events_5s = n5, n_cont_5s = nc5,
    had_spoil_5s = sp5, opp_touch_5s = ot5
  )]

  # Join back onto dt by (match_id, chain_number, display_order)
  s_join <- unique(s[, .(
    match_id, chain_number, display_order,
    prev1_desc, prev2_desc, prev1_sec, prev2_sec, prev1_x, prev1_y,
    prev1_pid, prev1_tid, chain_len_prior, chain_start_sec,
    had_bounce_chain, n_hb_chain, n_kick_chain,
    n_events_3s, n_events_5s, n_cont_5s, had_spoil_5s, opp_touch_5s,
    src_x = as.numeric(x)
  )], by = c("match_id", "chain_number", "display_order"))

  m <- s_join[dt[, .(match_id, chain_number, display_order,
                     dt_sec = as.numeric(period_seconds),
                     dt_x = as.numeric(x), dt_y = as.numeric(y),
                     dt_vlen = as.numeric(venue_length),
                     dt_pid = as.character(player_id),
                     dt_tid = as.character(team_id))],
              on = c("match_id", "chain_number", "display_order")]

  # Detect sign flip if raw chains had opposite coordinate orientation to cleaned PBP
  flip <- ifelse(!is.na(m$src_x) & abs(m$src_x) > 1 & abs(m$dt_x) > 1 & sign(m$src_x) != sign(m$dt_x), -1, 1)
  px1 <- m$prev1_x * flip
  py1 <- m$prev1_y * flip
  vlen <- ifelse(is.finite(m$dt_vlen), m$dt_vlen, 160)
  sgx <- vlen / 2 - m$dt_x
  pgx1 <- vlen / 2 - px1

  dx1 <- ifelse(is.finite(pgx1 - sgx), pgx1 - sgx, 0)
  dy1 <- ifelse(is.finite(m$dt_y - py1), m$dt_y - py1, 0)
  day1 <- ifelse(is.finite(abs(m$dt_y) - abs(py1)), abs(m$dt_y) - abs(py1), 0)
  md1 <- sqrt(dx1^2 + dy1^2)

  gx_vec <- vlen / 2 - px1
  gy_vec <- -py1
  gnorm <- sqrt(gx_vec^2 + gy_vec^2)
  hdg <- ifelse(is.finite(md1) & md1 > 0.5 & is.finite(gnorm) & gnorm > 0.5,
                ((m$dt_x - px1) * gx_vec + (m$dt_y - py1) * gy_vec) / (md1 * gnorm), 0)

  dt1 <- pmax(0, m$dt_sec - m$prev1_sec)
  dt1[!is.finite(dt1)] <- 1
  dt2 <- pmax(0, m$dt_sec - m$prev2_sec)
  dt2[!is.finite(dt2)] <- 5
  cdur <- pmax(0, m$dt_sec - m$chain_start_sec)
  cdur[!is.finite(cdur)] <- 0

  p1d <- as.character(m$prev1_desc); p1d[is.na(p1d) | !nzchar(p1d)] <- "NONE"
  p2d <- as.character(m$prev2_desc); p2d[is.na(p2d) | !nzchar(p2d)] <- "NONE"

  data.table::data.table(
    prev1_desc        = p1d,
    prev2_desc        = p2d,
    dt_prev1          = dt1,
    log_dt_prev1      = log1p(dt1),
    dt_prev2          = dt2,
    chain_len_prior   = ifelse(is.finite(m$chain_len_prior), m$chain_len_prior, 0),
    chain_dur_prior   = cdur,
    same_player_prev1 = as.numeric(!is.na(m$prev1_pid) & nzchar(m$prev1_pid) & m$prev1_pid == m$dt_pid),
    same_team_prev1   = as.numeric(!is.na(m$prev1_tid) & nzchar(m$prev1_tid) & m$prev1_tid == m$dt_tid),
    dx_prev1          = dx1,
    dy_prev1          = dy1,
    d_abs_y_prev1     = day1,
    move_dist_prev1   = md1,
    move_speed_prev1  = md1 / pmax(dt1, 1),
    heading_to_goal   = hdg,
    n_events_3s       = ifelse(is.finite(m$n_events_3s), m$n_events_3s, 0),
    n_events_5s       = ifelse(is.finite(m$n_events_5s), m$n_events_5s, 0),
    n_cont_5s         = ifelse(is.finite(m$n_cont_5s), m$n_cont_5s, 0),
    had_spoil_5s      = ifelse(is.finite(m$had_spoil_5s), m$had_spoil_5s, 0),
    had_bounce_chain  = ifelse(is.finite(m$had_bounce_chain), m$had_bounce_chain, 0),
    had_f50_prev2     = as.numeric(p2d %in% c("Kick Inside 50 Result", "Kick Into F50")),
    n_hb_chain        = ifelse(is.finite(m$n_hb_chain), m$n_hb_chain, 0),
    n_kick_chain      = ifelse(is.finite(m$n_kick_chain), m$n_kick_chain, 0),
    opp_touch_5s      = ifelse(is.finite(m$opp_touch_5s), m$opp_touch_5s, 0)
  )
}

# ---- 2. Analytical 29-Param Physics 2D Gaussian Shot Model ------------------

.physics_2d_design <- function(df) {
  get_num <- function(cn, def) {
    v <- if (cn %in% names(df)) as.numeric(df[[cn]]) else rep(def, nrow(df))
    v[!is.finite(v)] <- def
    v
  }
  list(
    dist = pmin(pmax(get_num("dist_center", 30), 0.5), 90),
    ca   = pmin(pmax(get_num("center_angle", 0), 0), 1.57),
    ga   = pmin(pmax(get_num("goal_angle", 0.15), 0.005), 3.1),
    ta   = pmin(pmax(get_num("total_score_angle", 0.45), 0.015), 3.14),
    ss   = get_num("is_set_shot", 0),
    gk   = as.numeric(as.character(df$play_type) == "Ground Kick"),
    hb   = as.numeric(as.character(df$phase_of_play) == "Hard Ball"),
    lb   = as.numeric(as.character(df$phase_of_play) == "Loose Ball"),
    wind = pmin(pmax(get_num("eff_wind", 10), 0), 50) / 10,
    rain = pmin(pmax(get_num("eff_log_precip", 0), 0), 4),
    sp5  = pmin(pmax(get_num("speed5", 0), -10), 15) / 5,
    cont = pmin(pmax(get_num("n_cont_5s", 0), 0), 6),
    p_on = get_num("is_play_on_ss", 0)
  )
}

.physics_2d_probs <- function(theta, d) {
  d40 <- d$dist / 40
  log_sig <- theta[1] + theta[2] * d40 + theta[3] * (d40^2) + theta[4] * d$ca +
    theta[5] * d$ss + theta[6] * d$gk + theta[7] * d$hb + theta[8] * d$lb +
    theta[9] * d$wind + theta[10] * d$rain + theta[11] * d$sp5 +
    theta[12] * d$cont + theta[13] * d$p_on
  sigma <- exp(pmin(pmax(log_sig, -4.5), 1.5))

  logit_reach <- theta[14] + theta[15] * d40 + theta[16] * (d40^2) + theta[17] * d$ca +
    theta[18] * d$ss + theta[19] * d$gk + theta[20] * d$hb + theta[21] * d$wind +
    theta[22] * d$rain + theta[23] * d$sp5 + theta[24] * d$cont
  p_reach <- stats::plogis(pmin(pmax(logit_reach, -15), 15))

  w_goal <- exp(pmin(pmax(theta[25], -1.5), 1.5))
  w_tot  <- exp(pmin(pmax(theta[26], -1.5), 1.5))
  # P(|Z| <= half_w) = 2 * Phi(half_w / sigma) - 1
  p_in_goal  <- 2 * stats::pnorm(0.5 * d$ga * w_goal / pmax(sigma, 1e-4)) - 1
  p_in_total <- pmax(p_in_goal, 2 * stats::pnorm(0.5 * d$ta * w_tot / pmax(sigma, 1e-4)) - 1)

  p_rush <- stats::plogis(pmin(pmax(theta[27] + theta[28] * d40 + theta[29] * d$ss, -15), 15))

  p_goal <- p_reach * p_in_goal
  p_behind_direct <- p_reach * (p_in_total - p_in_goal)
  p_miss_raw <- pmax(0, 1 - p_goal - p_behind_direct)
  p_behind <- p_behind_direct + p_miss_raw * p_rush
  p_clanger <- pmax(1e-7, 1 - p_goal - p_behind)

  .shot_v2_clip_probs(cbind(p_clanger, p_behind, p_goal))
}

#' Fit 29-Parameter Analytical 2D Gaussian Shot Physics Model
#'
#' Models 3-class AFL shot outcomes (`clanger`, `behind`, `goal`) by integrating
#' Gaussian angular dispersion analytically across the exact 6.4m goal posts and
#' 19.2m total scoring face, combined with logistic reach probability and
#' rushed-behind transfer. Serves as both a smooth, physically monotone
#' standalone model and a `base_margin` physics offset for residual GBDTs.
#'
#' @param shots_df Prepared shot data from [prepare_shot_v2_features()] with
#'   `y_cls` in `{0, 1, 2}`.
#' @param max_rows Maximum number of rows used for BFGS MLE via deterministic
#'   uniform stride subsampling (default `25000L`; `NULL` uses all rows).
#'
#' @return An S3 object of class `"torp_shot_physics_2d"`.
#' @export
fit_shot_physics_2d <- function(shots_df, max_rows = 25000L) {
  n_all <- nrow(shots_df)
  if (!is.null(max_rows) && is.finite(max_rows) && n_all > max_rows) {
    # Deterministic uniform stride subsample preserves full season/venue/distance mix
    # while cutting BFGS wall-time 3-5x on 29-param smooth MLE (SE < 0.0002).
    sel <- unique(round(seq(1, n_all, length.out = as.integer(max_rows))))
    shots_fit <- shots_df[sel, , drop = FALSE]
  } else {
    shots_fit <- shots_df
  }
  d <- .physics_2d_design(shots_fit)
  y <- as.integer(shots_fit$y_cls)
  idx <- cbind(seq_along(y), y + 1L)

  x0 <- rep(0, 29L)
  x0[1] <- log(0.18)
  x0[14] <- 2.5
  x0[15] <- -1.5
  x0[27] <- -1.5

  loss_fn <- function(theta) {
    P <- .physics_2d_probs(theta, d)
    -mean(log(P[idx])) + 1e-5 * sum(theta^2)
  }

  opt <- stats::optim(x0, loss_fn, method = "BFGS", control = list(maxit = 80, reltol = 1e-6))
  structure(list(params = opt$par, value = opt$value, convergence = opt$convergence),
            class = "torp_shot_physics_2d")
}

#' Predict 3-Class Probabilities from 2D Gaussian Shot Physics Model
#'
#' @param model A `"torp_shot_physics_2d"` object from [fit_shot_physics_2d()].
#' @param newdata Prepared shot data from [prepare_shot_v2_features()].
#'
#' @return Numeric matrix `(nrow(newdata) x 3)` with columns
#'   `c("clanger_prob", "behind_prob", "goal_prob")`.
#' @export
predict_shot_physics_2d <- function(model, newdata) {
  P <- .physics_2d_probs(model$params, .physics_2d_design(newdata))
  colnames(P) <- c("clanger_prob", "behind_prob", "goal_prob")
  P
}

# ---- 3. Strictly Causal Pre-Match Kicker-Skill Engine -----------------------

#' Compute Strictly Causal Pre-Match Kicker Skills (IRLS RE, Kalman EKF, Two-Horizon, Context)
#'
#' Runs strictly chronologically (updating ONLY after each `match_id` finishes;
#' zero within-match or future leakage) against kicker-agnostic Track A
#' probabilities `p_geo`:
#' 1. **Gameweek-by-Gameweek Newton-IRLS Hierarchical Random Effects** shrunk
#'    toward causal position-specific priors (`tau = 0.16`).
#' 2. **Online State-Space Extended Kalman Filter** with continuous daily
#'    carryover (`rho = 0.90`) and process noise (`q = 0.008/yr`).
#' 3. **Two-Horizon Exponential Decay** (`90d` fast form + `900d` slow class).
#' 4. **Multilevel Context-Specific Shrinkage** (set-shot vs open-play, long
#'    `>=38m` vs short `<38m`, left `y<0` vs right `y>=0` pocket asymmetry).
#' 5. **7-Point Gauss-Hermite Posterior Predictive Probabilities** integrating
#'    epistemic kicker uncertainty (`irls_gh7`).
#'
#' @param shots_df Chronologically sorted shot table from [prepare_shot_v2_features()].
#' @param p_geo Numeric matrix `(nrow(shots_df) x 3)` of kicker-agnostic
#'   probabilities `(clanger, behind, goal)` (MUST be out-of-sample on `shots_df`
#'   during training to prevent leakage).
#' @param tau Prior SD for Newton-IRLS random effects and Kalman cold start.
#' @param kf_rho Annual Kalman carryover factor.
#' @param kf_q_yr Annual Kalman drift variance.
#' @param h_fast Fast EWMA half-life in days.
#' @param h_slow Slow EWMA half-life in days.
#' @param tau_ctx Multilevel context-specific prior SD around player mean.
#' @param n_newton Number of Newton-Raphson iterations per round for IRLS RE.
#'
#' @return A list with:
#'   - `features`: `data.table` of strictly pre-match causal kicker features
#'     aligned 1-to-1 with `shots_df`.
#'   - `gh_probs`: `(nrow(shots_df) x 3)` matrix of closed-form Gauss-Hermite
#'     predicted probabilities using Round-by-Round Newton-IRLS REs.
#'   - `current_state`: List containing end-of-history player skill table and
#'     position priors for scoring upcoming/unseen matches cleanly.
#' @export
compute_causal_kicker_skills <- function(shots_df,
                                         p_geo,
                                         tau = SHOT_V2_IRLS_TAU,
                                         kf_rho = SHOT_V2_KF_RHO,
                                         kf_q_yr = SHOT_V2_KF_Q_YR,
                                         h_fast = SHOT_V2_EWMA_FAST_DAYS,
                                         h_slow = SHOT_V2_EWMA_SLOW_DAYS,
                                         tau_ctx = SHOT_V2_CTX_TAU,
                                         n_newton = 3L) {
  dt <- data.table::as.data.table(shots_df)
  n <- nrow(dt)
  P <- .shot_v2_clip_probs(as.matrix(p_geo), eps = 1e-6)
  p0_g <- P[, 1L]; p1_g <- P[, 2L]; p2_g <- P[, 3L]
  p_score_g <- pmin(pmax(p1_g + p2_g, 1e-6), 1 - 1e-6)
  p_acc_g   <- pmin(pmax(p2_g / p_score_g, 1e-6), 1 - 1e-6)
  xsc_g     <- 6 * p2_g + p1_g
  var_pts_g <- pmax(36 * p2_g + p1_g - xsc_g^2, 0.5)

  eta_goal_g  <- stats::qlogis(p2_g)
  eta_score_g <- stats::qlogis(p_score_g)
  eta_acc_g   <- stats::qlogis(p_acc_g)

  y_cls   <- as.integer(dt$y_cls)
  pts     <- as.numeric(dt$pts)
  y_goal  <- as.numeric(y_cls == 2L)
  y_score <- as.numeric(y_cls >= 1L)

  days_all <- (as.numeric(dt$utc_ts) - as.numeric(dt$utc_ts[1L])) / 86400
  days_all[!is.finite(days_all)] <- 0

  pids <- as.character(dt$player_id); pids[is.na(pids) | !nzchar(pids)] <- "UNK"
  pos_fac <- as.character(dt$player_position_fac); pos_fac[is.na(pos_fac) | !nzchar(pos_fac)] <- "Unknown"
  mids <- as.character(dt$match_id)
  rkeys <- paste0(dt$season, "_", dt$round_number)

  is_ss    <- as.integer(dt$is_set_shot == 1)
  is_long  <- as.integer(dt$dist_center >= 38)
  is_right <- as.integer(dt$y_signed >= 0)
  dist_v   <- as.numeric(dt$dist_center)

  # Integer maps for fast vectorized Newton-IRLS
  u_pids <- unique(pids); pid_i <- match(pids, u_pids); n_p <- length(u_pids)
  u_pos  <- unique(pos_fac); pos_i <- match(pos_fac, u_pos); n_pos <- length(u_pos)

  # ---- Part A: Gameweek-by-Gameweek Newton-IRLS Hierarchical Random Effects ----
  re_g_mu <- numeric(n); re_g_sd <- rep(tau, n)
  re_s_mu <- numeric(n); re_s_sd <- rep(tau, n)
  re_a_mu <- numeric(n); re_a_sd <- rep(tau, n)

  p_pos_last <- rep(1L, n_p)
  inv_tau2 <- 1 / (tau^2)
  pos_prec <- SHOT_V2_POS_PRIOR_PREC

  solve_irls <- function(hi, eta_h, y_h) {
    if (length(hi) == 0L) {
      return(list(theta = numeric(n_p), sd = rep(tau, n_p), pos_mu = numeric(n_pos)))
    }
    pi_h <- pid_i[hi]
    po_h <- pos_i[hi]
    # 2-step Newton for position priors
    pos_mu <- numeric(n_pos)
    for (it in seq_len(2L)) {
      ph <- stats::plogis(eta_h + pos_mu[po_h])
      g_po <- as.numeric(rowsum(y_h - ph, po_h, reorder = FALSE))
      h_po <- as.numeric(rowsum(ph * (1 - ph), po_h, reorder = FALSE))
      u_po <- unique(po_h)
      pos_mu[u_po] <- pos_mu[u_po] + (g_po - pos_prec * pos_mu[u_po]) / (h_po + pos_prec)
    }
    # Multi-step Newton for player REs around each player's position prior
    mu0_p <- pos_mu[p_pos_last]
    theta <- mu0_p
    u_pi <- unique(pi_h)
    hess_full <- rep(inv_tau2, n_p)
    for (it in seq_len(n_newton)) {
      ph <- stats::plogis(eta_h + theta[pi_h])
      g_p <- as.numeric(rowsum(y_h - ph, pi_h, reorder = FALSE))
      h_p <- as.numeric(rowsum(ph * (1 - ph), pi_h, reorder = FALSE))
      grad <- g_p - inv_tau2 * (theta[u_pi] - mu0_p[u_pi])
      hess <- h_p + inv_tau2
      theta[u_pi] <- theta[u_pi] + grad / hess
      hess_full[u_pi] <- hess
    }
    list(theta = theta, sd = 1 / sqrt(hess_full), pos_mu = pos_mu)
  }

  # Chronological round order
  uniq_rks <- unique(rkeys)
  rk_split <- split(seq_len(n), factor(rkeys, levels = uniq_rks))
  hist_vec <- integer(0)
  seen_p <- logical(n_p)

  last_irls_g <- list(theta = numeric(n_p), sd = rep(tau, n_p), pos_mu = numeric(n_pos))
  last_irls_s <- list(theta = numeric(n_p), sd = rep(tau, n_p), pos_mu = numeric(n_pos))
  last_irls_a <- list(theta = numeric(n_p), sd = rep(tau, n_p), pos_mu = numeric(n_pos))

  for (rk in uniq_rks) {
    cur <- rk_split[[rk]]
    if (length(hist_vec) > 0L) {
      rg <- solve_irls(hist_vec, eta_goal_g[hist_vec], y_goal[hist_vec])
      rs <- solve_irls(hist_vec, eta_score_g[hist_vec], y_score[hist_vec])
      hi_sc <- hist_vec[y_score[hist_vec] > 0.5]
      ra <- solve_irls(hi_sc, eta_acc_g[hi_sc], y_goal[hi_sc])

      cp <- pid_i[cur]; cpo <- pos_i[cur]; sp <- seen_p[cp]
      re_g_mu[cur] <- ifelse(sp, rg$theta[cp], rg$pos_mu[cpo])
      re_g_sd[cur] <- ifelse(sp, rg$sd[cp], tau)
      re_s_mu[cur] <- ifelse(sp, rs$theta[cp], rs$pos_mu[cpo])
      re_s_sd[cur] <- ifelse(sp, rs$sd[cp], tau)
      re_a_mu[cur] <- ifelse(sp, ra$theta[cp], ra$pos_mu[cpo])
      re_a_sd[cur] <- ifelse(sp, ra$sd[cp], tau)
    }
    p_pos_last[pid_i[cur]] <- pos_i[cur]
    seen_p[pid_i[cur]] <- TRUE
    hist_vec <- c(hist_vec, cur)
  }
  # Final end-of-history IRLS snapshot for live serving on upcoming fixtures!
  if (length(hist_vec) > 0L) {
    last_irls_g <- solve_irls(hist_vec, eta_goal_g[hist_vec], y_goal[hist_vec])
    last_irls_s <- solve_irls(hist_vec, eta_score_g[hist_vec], y_score[hist_vec])
    hi_sc <- hist_vec[y_score[hist_vec] > 0.5]
    last_irls_a <- solve_irls(hi_sc, eta_acc_g[hi_sc], y_goal[hi_sc])
  }

  # ---- Part B: Pre-Match Online Kalman EKF + Two-Horizon EWMA + Context ----
  pos_S_g <- numeric(n_pos); pos_I_g <- numeric(n_pos)
  pos_S_s <- numeric(n_pos); pos_I_s <- numeric(n_pos)
  pos_S_a <- numeric(n_pos); pos_I_a <- numeric(n_pos)

  kf_g_mu <- rep(NA_real_, n_p); kf_g_P <- rep(tau^2, n_p); kf_g_day <- rep(NA_real_, n_p)
  kf_s_mu <- rep(NA_real_, n_p); kf_s_P <- rep(tau^2, n_p); kf_s_day <- rep(NA_real_, n_p)
  kf_a_mu <- rep(NA_real_, n_p); kf_a_P <- rep(tau^2, n_p); kf_a_day <- rep(NA_real_, n_p)

  f_S <- numeric(n_p); f_I <- numeric(n_p); f_day <- rep(NA_real_, n_p)
  s_S <- numeric(n_p); s_I <- numeric(n_p); s_day <- rep(NA_real_, n_p)

  # 6 context channels per player: 1=ss, 2=op, 3=lg, 4=sh, 5=lt, 6=rt
  ctx_S <- matrix(0, nrow = n_p, ncol = 6L)
  ctx_I <- matrix(0, nrow = n_p, ncol = 6L)

  p_cnt <- numeric(n_p); p_dist_sum <- numeric(n_p); p_ss_sum <- numeric(n_p); p_rt_sum <- numeric(n_p)
  p_goae_S <- numeric(n_p); p_goae_I <- numeric(n_p)

  out_kf_g_mu <- numeric(n); out_kf_g_sd <- rep(tau, n)
  out_kf_s_mu <- numeric(n); out_kf_s_sd <- rep(tau, n)
  out_kf_a_mu <- numeric(n); out_kf_a_sd <- rep(tau, n)
  out_ewma_f  <- numeric(n); out_ewma_s  <- numeric(n)
  out_eb_ph   <- numeric(n); out_eb_rg   <- numeric(n); out_eb_sd <- numeric(n); out_eb_lr <- numeric(n)
  out_n_prior <- numeric(n); out_avg_d   <- rep(32, n); out_ss_sh <- rep(0.55, n); out_goae  <- numeric(n)
  out_pos_g   <- numeric(n); out_pos_s   <- numeric(n); out_pos_a <- numeric(n)

  inv_tc2 <- 1 / (tau_ctx^2)
  inv_tp2 <- 1 / (SHOT_V2_PTS_TAU^2)
  ln2 <- log(2)

  # Identify atomic match boundaries (strict pre-match batching!)
  m_change <- c(1L, which(mids[-1L] != mids[-n]) + 1L, n + 1L)
  for (mb in seq_len(length(m_change) - 1L)) {
    i1 <- m_change[mb]
    i2 <- m_change[mb + 1L] - 1L
    idx <- i1:i2

    # 1. Read strictly pre-match state for every shot in this match
    for (k in idx) {
      p <- pid_i[k]; ps <- pos_i[k]; day <- days_all[k]
      mu0_g <- pos_S_g[ps] / (pos_prec + pos_I_g[ps])
      mu0_s <- pos_S_s[ps] / (pos_prec + pos_I_s[ps])
      mu0_a <- pos_S_a[ps] / (pos_prec + pos_I_a[ps])
      out_pos_g[k] <- mu0_g; out_pos_s[k] <- mu0_s; out_pos_a[k] <- mu0_a

      if (is.na(kf_g_mu[p])) {
        gm <- mu0_g; gP <- tau^2
      } else {
        dt_y <- max(0, (day - kf_g_day[p]) / 365); a <- kf_rho^dt_y
        gm <- mu0_g + a * (kf_g_mu[p] - mu0_g)
        gP <- min((a^2) * kf_g_P[p] + kf_q_yr * dt_y, tau^2 * 1.3)
      }
      if (is.na(kf_s_mu[p])) {
        sm <- mu0_s; sP <- tau^2
      } else {
        dt_y <- max(0, (day - kf_s_day[p]) / 365); a <- kf_rho^dt_y
        sm <- mu0_s + a * (kf_s_mu[p] - mu0_s)
        sP <- min((a^2) * kf_s_P[p] + kf_q_yr * dt_y, tau^2 * 1.3)
      }
      if (is.na(kf_a_mu[p])) {
        am <- mu0_a; aP <- tau^2
      } else {
        dt_y <- max(0, (day - kf_a_day[p]) / 365); a <- kf_rho^dt_y
        am <- mu0_a + a * (kf_a_mu[p] - mu0_a)
        aP <- min((a^2) * kf_a_P[p] + kf_q_yr * dt_y, tau^2 * 1.3)
      }
      out_kf_g_mu[k] <- gm; out_kf_g_sd[k] <- sqrt(gP)
      out_kf_s_mu[k] <- sm; out_kf_s_sd[k] <- sqrt(sP)
      out_kf_a_mu[k] <- am; out_kf_a_sd[k] <- sqrt(aP)

      # Two-horizon EWMA
      if (!is.na(f_day[p])) {
        df_f <- exp(-ln2 * max(0, day - f_day[p]) / h_fast)
        out_ewma_f[k] <- (mu0_g * inv_tau2 + f_S[p] * df_f) / (inv_tau2 + f_I[p] * df_f)
      } else {
        out_ewma_f[k] <- mu0_g
      }
      if (!is.na(s_day[p])) {
        df_s <- exp(-ln2 * max(0, day - s_day[p]) / h_slow)
        out_ewma_s[k] <- (mu0_g * inv_tau2 + s_S[p] * df_s) / (inv_tau2 + s_I[p] * df_s)
      } else {
        out_ewma_s[k] <- mu0_g
      }

      # Multilevel context shrinkage around player Kalman mean gm
      c_ss <- (gm * inv_tc2 + ctx_S[p, 1L]) / (inv_tc2 + ctx_I[p, 1L])
      c_op <- (gm * inv_tc2 + ctx_S[p, 2L]) / (inv_tc2 + ctx_I[p, 2L])
      c_lg <- (gm * inv_tc2 + ctx_S[p, 3L]) / (inv_tc2 + ctx_I[p, 3L])
      c_sh <- (gm * inv_tc2 + ctx_S[p, 4L]) / (inv_tc2 + ctx_I[p, 4L])
      c_lt <- (gm * inv_tc2 + ctx_S[p, 5L]) / (inv_tc2 + ctx_I[p, 5L])
      c_rt <- (gm * inv_tc2 + ctx_S[p, 6L]) / (inv_tc2 + ctx_I[p, 6L])
      out_eb_ph[k] <- if (is_ss[k] == 1L) c_ss else c_op
      out_eb_rg[k] <- if (is_long[k] == 1L) c_lg else c_sh
      out_eb_sd[k] <- if (is_right[k] == 1L) c_rt else c_lt
      out_eb_lr[k] <- c_rt - c_lt

      cnt <- p_cnt[p]
      out_n_prior[k] <- cnt
      out_avg_d[k]   <- (p_dist_sum[p] + 320) / (cnt + 10)
      out_ss_sh[k]   <- (p_ss_sum[p] + 5.5) / (cnt + 10)
      out_goae[k]    <- p_goae_S[p] / (inv_tp2 + p_goae_I[p])
    }

    # 2. Update states AFTER match completes
    for (k in idx) {
      p <- pid_i[k]; ps <- pos_i[k]; day <- days_all[k]
      eg <- y_goal[k] - p2_g[k]; hg <- p2_g[k] * (1 - p2_g[k])
      es <- y_score[k] - p_score_g[k]; hs <- p_score_g[k] * (1 - p_score_g[k])
      pos_S_g[ps] <- pos_S_g[ps] + eg; pos_I_g[ps] <- pos_I_g[ps] + hg
      pos_S_s[ps] <- pos_S_s[ps] + es; pos_I_s[ps] <- pos_I_s[ps] + hs
      if (y_score[k] > 0.5) {
        ea <- y_goal[k] - p_acc_g[k]; ha <- p_acc_g[k] * (1 - p_acc_g[k])
        pos_S_a[ps] <- pos_S_a[ps] + ea; pos_I_a[ps] <- pos_I_a[ps] + ha
      }

      mu0_g <- pos_S_g[ps] / (pos_prec + pos_I_g[ps])
      mu0_s <- pos_S_s[ps] / (pos_prec + pos_I_s[ps])
      mu0_a <- pos_S_a[ps] / (pos_prec + pos_I_a[ps])

      # Kalman Laplace updates
      if (is.na(kf_g_mu[p])) { mp <- mu0_g; Pp <- tau^2 } else {
        dt_y <- max(0, (day - kf_g_day[p]) / 365); a <- kf_rho^dt_y
        mp <- mu0_g + a * (kf_g_mu[p] - mu0_g)
        Pp <- min((a^2) * kf_g_P[p] + kf_q_yr * dt_y, tau^2 * 1.3)
      }
      ph <- stats::plogis(eta_goal_g[k] + mp); hh <- max(ph * (1 - ph), 1e-5)
      P_post <- 1 / (1 / Pp + hh)
      kf_g_mu[p] <- mp + P_post * (y_goal[k] - ph); kf_g_P[p] <- P_post; kf_g_day[p] <- day

      if (is.na(kf_s_mu[p])) { mp <- mu0_s; Pp <- tau^2 } else {
        dt_y <- max(0, (day - kf_s_day[p]) / 365); a <- kf_rho^dt_y
        mp <- mu0_s + a * (kf_s_mu[p] - mu0_s)
        Pp <- min((a^2) * kf_s_P[p] + kf_q_yr * dt_y, tau^2 * 1.3)
      }
      ph <- stats::plogis(eta_score_g[k] + mp); hh <- max(ph * (1 - ph), 1e-5)
      P_post <- 1 / (1 / Pp + hh)
      kf_s_mu[p] <- mp + P_post * (y_score[k] - ph); kf_s_P[p] <- P_post; kf_s_day[p] <- day

      if (y_score[k] > 0.5) {
        if (is.na(kf_a_mu[p])) { mp <- mu0_a; Pp <- tau^2 } else {
          dt_y <- max(0, (day - kf_a_day[p]) / 365); a <- kf_rho^dt_y
          mp <- mu0_a + a * (kf_a_mu[p] - mu0_a)
          Pp <- min((a^2) * kf_a_P[p] + kf_q_yr * dt_y, tau^2 * 1.3)
        }
        ph <- stats::plogis(eta_acc_g[k] + mp); hh <- max(ph * (1 - ph), 1e-5)
        P_post <- 1 / (1 / Pp + hh)
        kf_a_mu[p] <- mp + P_post * (y_goal[k] - ph); kf_a_P[p] <- P_post; kf_a_day[p] <- day
      }

      # Two-horizon EWMA updates
      if (!is.na(f_day[p])) {
        df_f <- exp(-ln2 * max(0, day - f_day[p]) / h_fast)
        f_S[p] <- f_S[p] * df_f + eg; f_I[p] <- f_I[p] * df_f + hg
      } else { f_S[p] <- eg; f_I[p] <- hg }
      f_day[p] <- day

      if (!is.na(s_day[p])) {
        df_s <- exp(-ln2 * max(0, day - s_day[p]) / h_slow)
        s_S[p] <- s_S[p] * df_s + eg; s_I[p] <- s_I[p] * df_s + hg
      } else { s_S[p] <- eg; s_I[p] <- hg }
      s_day[p] <- day

      # Context updates
      c1 <- if (is_ss[k] == 1L) 1L else 2L
      c2 <- if (is_long[k] == 1L) 3L else 4L
      c3 <- if (is_right[k] == 1L) 6L else 5L
      ctx_S[p, c1] <- ctx_S[p, c1] + eg; ctx_I[p, c1] <- ctx_I[p, c1] + hg
      ctx_S[p, c2] <- ctx_S[p, c2] + eg; ctx_I[p, c2] <- ctx_I[p, c2] + hg
      ctx_S[p, c3] <- ctx_S[p, c3] + eg; ctx_I[p, c3] <- ctx_I[p, c3] + hg

      p_cnt[p] <- p_cnt[p] + 1
      p_dist_sum[p] <- p_dist_sum[p] + dist_v[k]
      p_ss_sum[p] <- p_ss_sum[p] + is_ss[k]
      p_rt_sum[p] <- p_rt_sum[p] + is_right[k]
      inv_v <- 1 / var_pts_g[k]
      p_goae_S[p] <- p_goae_S[p] + (pts[k] - xsc_g[k]) * inv_v
      p_goae_I[p] <- p_goae_I[p] + inv_v
    }
  }

  # Closed-form 7-point Gauss-Hermite predictive probabilities (using Round-IRLS RE!)
  ps_gh <- .shot_v2_gh_sigmoid(eta_score_g + re_s_mu, re_s_sd)
  pa_gh <- .shot_v2_gh_sigmoid(eta_acc_g   + re_a_mu, re_a_sd)
  gh_probs <- .shot_v2_clip_probs(cbind(1 - ps_gh, ps_gh * (1 - pa_gh), ps_gh * pa_gh))
  colnames(gh_probs) <- c("clanger_prob", "behind_prob", "goal_prob")

  feats <- data.table::data.table(
    pos_prior_g = out_pos_g, pos_prior_s = out_pos_s, pos_prior_a = out_pos_a,
    irls_re_goal_mu = re_g_mu, irls_re_goal_sd = re_g_sd,
    irls_re_score_mu = re_s_mu, irls_re_score_sd = re_s_sd,
    irls_re_acc_mu = re_a_mu, irls_re_acc_sd = re_a_sd,
    kf_goal_mu = out_kf_g_mu, kf_goal_sd = out_kf_g_sd,
    kf_score_mu = out_kf_s_mu, kf_score_sd = out_kf_s_sd,
    kf_acc_mu = out_kf_a_mu, kf_acc_sd = out_kf_a_sd,
    ewma_fast_goal = out_ewma_f, ewma_slow_goal = out_ewma_s,
    eb_phase_match_mu = out_eb_ph, eb_range_match_mu = out_eb_rg,
    eb_side_match_mu = out_eb_sd, eb_lr_diff = out_eb_lr,
    player_n_shots_prior = out_n_prior, player_avg_dist_prior = out_avg_d,
    player_ss_share_prior = out_ss_sh, eb_pts_goae = out_goae
  )

  # Compact end-of-history state table for live serving on future/unseen fixtures
  end_day <- max(days_all, na.rm = TRUE)
  cur_players <- data.table::data.table(
    player_id = u_pids,
    irls_re_goal_mu = last_irls_g$theta, irls_re_goal_sd = last_irls_g$sd,
    irls_re_score_mu = last_irls_s$theta, irls_re_score_sd = last_irls_s$sd,
    irls_re_acc_mu = last_irls_a$theta, irls_re_acc_sd = last_irls_a$sd,
    kf_goal_mu = ifelse(is.na(kf_g_mu), 0, kf_g_mu), kf_goal_sd = sqrt(kf_g_P),
    kf_score_mu = ifelse(is.na(kf_s_mu), 0, kf_s_mu), kf_score_sd = sqrt(kf_s_P),
    kf_acc_mu = ifelse(is.na(kf_a_mu), 0, kf_a_mu), kf_acc_sd = sqrt(kf_a_P),
    ewma_fast_goal = ifelse(is.na(f_day), 0, (f_S * exp(-ln2 * pmax(0, end_day - f_day) / h_fast)) / (inv_tau2 + f_I * exp(-ln2 * pmax(0, end_day - f_day) / h_fast))),
    ewma_slow_goal = ifelse(is.na(s_day), 0, (s_S * exp(-ln2 * pmax(0, end_day - s_day) / h_slow)) / (inv_tau2 + s_I * exp(-ln2 * pmax(0, end_day - s_day) / h_slow))),
    ctx_ss = (ifelse(is.na(kf_g_mu), 0, kf_g_mu) * inv_tc2 + ctx_S[, 1L]) / (inv_tc2 + ctx_I[, 1L]),
    ctx_op = (ifelse(is.na(kf_g_mu), 0, kf_g_mu) * inv_tc2 + ctx_S[, 2L]) / (inv_tc2 + ctx_I[, 2L]),
    ctx_lg = (ifelse(is.na(kf_g_mu), 0, kf_g_mu) * inv_tc2 + ctx_S[, 3L]) / (inv_tc2 + ctx_I[, 3L]),
    ctx_sh = (ifelse(is.na(kf_g_mu), 0, kf_g_mu) * inv_tc2 + ctx_S[, 4L]) / (inv_tc2 + ctx_I[, 4L]),
    ctx_lt = (ifelse(is.na(kf_g_mu), 0, kf_g_mu) * inv_tc2 + ctx_S[, 5L]) / (inv_tc2 + ctx_I[, 5L]),
    ctx_rt = (ifelse(is.na(kf_g_mu), 0, kf_g_mu) * inv_tc2 + ctx_S[, 6L]) / (inv_tc2 + ctx_I[, 6L]),
    player_n_shots_prior = p_cnt,
    player_avg_dist_prior = (p_dist_sum + 320) / (p_cnt + 10),
    player_ss_share_prior = (p_ss_sum + 5.5) / (p_cnt + 10),
    eb_pts_goae = p_goae_S / (inv_tp2 + p_goae_I)
  )
  cur_pos <- data.table::data.table(
    player_position_fac = u_pos,
    pos_prior_g = last_irls_g$pos_mu,
    pos_prior_s = last_irls_s$pos_mu,
    pos_prior_a = last_irls_a$pos_mu
  )

  list(
    features = feats,
    gh_probs = gh_probs,
    current_state = list(players = cur_players, positions = cur_pos, tau = tau)
  )
}

# ---- 4. Matrix Encoding & Calibration Helpers -------------------------------

.fit_shot_v2_encoder <- function(df, num_cols, cat_cols, min_count = 40L) {
  meds <- stats::setNames(numeric(length(num_cols)), num_cols)
  for (nc in num_cols) {
    v <- if (nc %in% names(df)) as.numeric(df[[nc]]) else NA_real_
    m <- stats::median(v[is.finite(v)])
    meds[nc] <- if (is.finite(m)) m else 0
  }
  cat_levels <- list()
  for (cc in cat_cols) {
    v <- if (cc %in% names(df)) as.character(df[[cc]]) else rep("Unknown", nrow(df))
    v[is.na(v) | !nzchar(v)] <- "Unknown"
    tab <- table(v)
    cat_levels[[cc]] <- sort(names(tab)[tab >= min_count])
  }
  list(num_cols = num_cols, cat_cols = cat_cols, meds = meds, cat_levels = cat_levels)
}

.apply_shot_v2_encoder <- function(df, enc) {
  n <- nrow(df)
  num_mat <- matrix(0, nrow = n, ncol = length(enc$num_cols))
  colnames(num_mat) <- enc$num_cols
  for (j in seq_along(enc$num_cols)) {
    nc <- enc$num_cols[j]
    v <- if (nc %in% names(df)) as.numeric(df[[nc]]) else rep(enc$meds[nc], n)
    v[!is.finite(v)] <- enc$meds[nc]
    num_mat[, j] <- v
  }
  cat_mats <- list()
  for (cc in enc$cat_cols) {
    lvls <- enc$cat_levels[[cc]]
    if (length(lvls) == 0L) next
    v <- if (cc %in% names(df)) as.character(df[[cc]]) else rep("Unknown", n)
    v[is.na(v) | !nzchar(v)] <- "Unknown"
    cm <- matrix(0, nrow = n, ncol = length(lvls))
    colnames(cm) <- paste0(cc, "__", seq_along(lvls))
    for (k in seq_along(lvls)) {
      cm[, k] <- as.numeric(v == lvls[k])
    }
    cat_mats[[cc]] <- cm
  }
  if (length(cat_mats) > 0L) cbind(num_mat, do.call(cbind, cat_mats)) else num_mat
}

.fit_rookie_coldstart_cal <- function(P_raw, n_prior, y_cls) {
  L <- log(pmax(P_raw, 1e-7))
  rook <- exp(-pmax(0, n_prior) / SHOT_V2_ROOKIE_DECAY_SHOTS)
  idx <- cbind(seq_along(y_cls), as.integer(y_cls) + 1L)
  loss_fn <- function(th) {
    # Pure rookie cold-start offset (2 params: behind & goal log-odds shift for debutants; T=1 fixed to avoid seasonal drift!)
    Z <- L
    Z[, 2L] <- Z[, 2L] + rook * th[1L]
    Z[, 3L] <- Z[, 3L] + rook * th[2L]
    P <- .shot_v2_softmax(Z)
    -mean(log(pmax(P[idx], 1e-7))) + 1e-3 * sum(th^2)
  }
  opt <- stats::optim(c(0, 0), loss_fn, method = "BFGS")
  list(rook_b = opt$par[1L], rook_g = opt$par[2L])
}

.apply_rookie_coldstart_cal <- function(P_raw, n_prior, cal) {
  if (is.null(cal)) return(P_raw)
  L <- log(pmax(P_raw, 1e-7))
  rook <- exp(-pmax(0, n_prior) / SHOT_V2_ROOKIE_DECAY_SHOTS)
  L[, 2L] <- L[, 2L] + rook * cal$rook_b
  L[, 3L] <- L[, 3L] + rook * cal$rook_g
  .shot_v2_clip_probs(.shot_v2_softmax(L))
}

# ---- 5. Dual-Track Training & Prediction API --------------------------------

.xgb_pack_ubj <- function(bst) {
  xgboost::xgb.save.raw(bst, raw_format = "ubj")
}

.xgb_unpack_ubj <- function(obj) {
  if (is.raw(obj)) return(xgboost::xgb.load.raw(obj))
  obj
}

.xgb_predict_3cls <- function(bst, dmat) {
  bst <- .xgb_unpack_ubj(bst)
  p <- stats::predict(bst, dmat)
  if (is.matrix(p)) return(.shot_v2_clip_probs(p))
  .shot_v2_clip_probs(matrix(p, ncol = 3L, byrow = TRUE))
}

.xgb_predict_1d <- function(bst, dmat) {
  bst <- .xgb_unpack_ubj(bst)
  as.numeric(stats::predict(bst, dmat))
}

.fit_track_a_core <- function(shots_df, enc, nthread = 4L, seed = 42L) {
  X <- .apply_shot_v2_encoder(shots_df, enc)
  y <- as.integer(shots_df$y_cls)
  n <- nrow(X)
  cut <- max(100L, floor(n * 0.85))
  tr_i <- seq_len(cut)
  va_i <- (cut + 1L):n

  # 1. Physics 2D Gaussian core
  phys <- fit_shot_physics_2d(shots_df, max_rows = 15000L)
  p_phys <- predict_shot_physics_2d(phys, shots_df)
  bm_phys <- log(pmax(p_phys, 1e-6))

  # 2. Pure 3-class XGBoost
  px_pure <- list(
    objective = "multi:softprob", num_class = 3L, eval_metric = "mlogloss",
    tree_method = "hist", learning_rate = 0.03, max_depth = 5L,
    min_child_weight = 35, subsample = 0.8, colsample_bytree = 0.75,
    reg_alpha = 1.0, reg_lambda = 5.0, nthread = nthread
  )
  d_t0 <- xgboost::xgb.DMatrix(X[tr_i, , drop = FALSE], label = y[tr_i])
  d_v0 <- xgboost::xgb.DMatrix(X[va_i, , drop = FALSE], label = y[va_i])
  set.seed(seed)
  b_p <- xgboost::xgb.train(px_pure, d_t0, nrounds = 1000L, evals = list(val = d_v0),
                            early_stopping_rounds = 45L, verbose = 0L)
  it_p <- max(20L, as.integer(b_p$best_iteration %||% 250L))
  set.seed(seed)
  bst_pure <- xgboost::xgb.train(px_pure, xgboost::xgb.DMatrix(X, label = y), nrounds = it_p, verbose = 0L)

  # 3. Physics-Offset Residual 3-class XGBoost
  px_off <- list(
    objective = "multi:softprob", num_class = 3L, eval_metric = "mlogloss",
    tree_method = "hist", learning_rate = 0.025, max_depth = 4L,
    min_child_weight = 50, subsample = 0.8, colsample_bytree = 0.7,
    reg_alpha = 2.0, reg_lambda = 10.0, nthread = nthread
  )
  d_to <- xgboost::xgb.DMatrix(X[tr_i, , drop = FALSE], label = y[tr_i], base_margin = bm_phys[tr_i, , drop = FALSE])
  d_vo <- xgboost::xgb.DMatrix(X[va_i, , drop = FALSE], label = y[va_i], base_margin = bm_phys[va_i, , drop = FALSE])
  set.seed(seed + 1L)
  b_o <- xgboost::xgb.train(px_off, d_to, nrounds = 1000L, evals = list(val = d_vo),
                            early_stopping_rounds = 45L, verbose = 0L)
  it_o <- max(20L, as.integer(b_o$best_iteration %||% 250L))
  set.seed(seed + 1L)
  bst_off <- xgboost::xgb.train(px_off, xgboost::xgb.DMatrix(X, label = y, base_margin = bm_phys), nrounds = it_o, verbose = 0L)

  # 4. 2-Stage Factorized XGBoost: P(score) * P(goal | score)
  ys <- as.integer(y >= 1L)
  sc_mask <- y >= 1L
  ya <- as.integer(y[sc_mask] == 2L)
  X_sc <- X[sc_mask, , drop = FALSE]
  cut_sc <- max(80L, floor(nrow(X_sc) * 0.85))
  px_bin <- list(
    objective = "binary:logistic", eval_metric = "logloss", tree_method = "hist",
    learning_rate = 0.025, max_depth = 5L, min_child_weight = 45,
    subsample = 0.8, colsample_bytree = 0.7, reg_alpha = 1.5, reg_lambda = 8.0,
    nthread = nthread
  )
  set.seed(seed + 2L)
  b_s1 <- xgboost::xgb.train(
    px_bin,
    xgboost::xgb.DMatrix(X[tr_i, , drop = FALSE], label = ys[tr_i]),
    nrounds = 1000L,
    evals = list(val = xgboost::xgb.DMatrix(X[va_i, , drop = FALSE], label = ys[va_i])),
    early_stopping_rounds = 45L, verbose = 0L
  )
  it_s1 <- max(20L, as.integer(b_s1$best_iteration %||% 200L))
  set.seed(seed + 2L)
  bst_s1 <- xgboost::xgb.train(px_bin, xgboost::xgb.DMatrix(X, label = ys), nrounds = it_s1, verbose = 0L)

  set.seed(seed + 3L)
  b_s2 <- xgboost::xgb.train(
    px_bin,
    xgboost::xgb.DMatrix(X_sc[seq_len(cut_sc), , drop = FALSE], label = ya[seq_len(cut_sc)]),
    nrounds = 1000L,
    evals = list(val = xgboost::xgb.DMatrix(X_sc[(cut_sc + 1L):nrow(X_sc), , drop = FALSE], label = ya[(cut_sc + 1L):nrow(X_sc)])),
    early_stopping_rounds = 45L, verbose = 0L
  )
  it_s2 <- max(20L, as.integer(b_s2$best_iteration %||% 200L))
  set.seed(seed + 3L)
  bst_s2 <- xgboost::xgb.train(px_bin, xgboost::xgb.DMatrix(X_sc, label = ya), nrounds = it_s2, verbose = 0L)

  list(
    physics = phys,
    bst_pure = .xgb_pack_ubj(bst_pure),
    bst_phys_offset = .xgb_pack_ubj(bst_off),
    bst_stage1 = .xgb_pack_ubj(bst_s1),
    bst_stage2 = .xgb_pack_ubj(bst_s2),
    weights = SHOT_V2_TRACK_A_WEIGHTS
  )
}

.predict_track_a_core <- function(track_a, shots_df, enc) {
  X <- .apply_shot_v2_encoder(shots_df, enc)
  p_phys <- predict_shot_physics_2d(track_a$physics, shots_df)
  bm_phys <- log(pmax(p_phys, 1e-6))

  p_pure <- .xgb_predict_3cls(track_a$bst_pure, xgboost::xgb.DMatrix(X))
  p_off  <- .xgb_predict_3cls(track_a$bst_phys_offset, xgboost::xgb.DMatrix(X, base_margin = bm_phys))
  ps <- .xgb_predict_1d(track_a$bst_stage1, xgboost::xgb.DMatrix(X))
  pa <- .xgb_predict_1d(track_a$bst_stage2, xgboost::xgb.DMatrix(X))
  p_2s <- .shot_v2_clip_probs(cbind(1 - ps, ps * (1 - pa), ps * pa))

  P <- .shot_v2_log_blend(list(p_pure, p_off, p_2s), track_a$weights)
  colnames(P) <- c("clanger_prob_geo", "behind_prob_geo", "goal_prob_geo")
  P
}

.build_track_b_frame <- function(shots_df, p_geo, kf_feats) {
  dt <- data.table::as.data.table(shots_df)
  P <- .shot_v2_clip_probs(as.matrix(p_geo), eps = 1e-6)
  xsc_g <- 6 * P[, 3L] + P[, 2L]

  extra_cols <- c(
    "height_cm", "weight_kg", "bmi", "age", "experience_yrs",
    "player_prior_actions_match", "player_prior_shots_match",
    "player_prior_goals_match", "player_prior_behinds_match",
    "dist_center", "goal_angle", "center_angle", "y_signed", "is_set_shot",
    "eff_wind", "eff_log_precip", "is_q4_close", "period", "home",
    "dt_prev1", "n_cont_5s", "speed5", "player_position_fac"
  )
  base_sub <- dt[, intersect(extra_cols, names(dt)), with = FALSE]
  out <- cbind(data.table::as.data.table(kf_feats), base_sub)
  out[, `:=`(
    ta_p0 = P[, 1L], ta_p1 = P[, 2L], ta_p2 = P[, 3L], ta_xsc = xsc_g,
    irls_x_dist = irls_re_goal_mu * (dist_center / 40),
    irls_x_ss   = irls_re_goal_mu * is_set_shot,
    kf_x_snr    = kf_goal_mu / pmax(kf_goal_sd, 0.05)
  )]
  out
}

#' Train Dual-Track Shot Model v2 (Kicker-Agnostic Track A + Causal Kicker-Aware Track B)
#'
#' Fits both Track A (`xscore_geo`: strictly player-blind Physics 2D Gaussian +
#' XGBoost ensemble) and Track B (`xscore_full`: strictly causal pre-match
#' Gameweek-by-Gameweek Newton-IRLS RE + Kalman EKF + Two-Horizon EWMA +
#' Context-Specific Bayes + 7-pt Gauss-Hermite + Residual XGBoost with rookie
#' cold-start calibration). Uses match-grouped 5-fold out-of-sample Track A
#' predictions inside the training window so Track B's causal kicker skills have
#' zero in-sample leakage.
#'
#' @param shots_df Prepared, chronologically sorted training shots from
#'   [prepare_shot_v2_features()] containing `y_cls` and `pts`.
#' @param n_cv_folds Integer number of match-grouped folds for OOF Track A
#'   predictions feeding Track B (default `5L`).
#' @param nthread Integer number of CPU threads for XGBoost (default `4L`).
#' @param seed Random seed (default `42L`).
#'
#' @return An S3 object of class `"torp_shot_model_v2"`.
#' @export
train_shot_model_v2 <- function(shots_df, n_cv_folds = 5L, nthread = 4L, seed = 42L) {
  if (!requireNamespace("xgboost", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg xgboost} is required for {.fn train_shot_model_v2}.")
  }
  dt <- data.table::as.data.table(shots_df)
  data.table::setorder(dt, utc_ts, match_id, period, display_order)
  n <- nrow(dt)
  y <- as.integer(dt$y_cls)

  # Track A encoder (STRICTLY player-blind: NO player_id, NO player_position, NO physique!)
  enc_a <- .fit_shot_v2_encoder(dt, .shot_v2_num_geo_cols(), .shot_v2_cat_geo_cols(), min_count = 40L)

  # 1. Generate strictly match-grouped OOF Track A predictions across training data
  uniq_m <- unique(dt$match_id)
  set.seed(seed)
  m_folds <- stats::setNames(rep(seq_len(n_cv_folds), length.out = length(uniq_m)), sample(uniq_m))
  row_folds <- unname(m_folds[as.character(dt$match_id)])
  p_geo_oof <- matrix(NA_real_, nrow = n, ncol = 3L)

  for (fk in seq_len(n_cv_folds)) {
    tr_f <- which(row_folds != fk)
    te_f <- which(row_folds == fk)
    ta_f <- .fit_track_a_core(dt[tr_f], enc_a, nthread = nthread, seed = seed + fk * 10L)
    p_geo_oof[te_f, ] <- .predict_track_a_core(ta_f, dt[te_f], enc_a)
  }

  # 2. Fit final full-window Track A model
  track_a <- .fit_track_a_core(dt, enc_a, nthread = nthread, seed = seed)

  # 3. Compute strictly causal pre-match kicker skills on OOF Track A probabilities!
  kicker_res <- compute_causal_kicker_skills(dt, p_geo_oof)
  kf_feats <- kicker_res$features
  p_gh_oof <- kicker_res$gh_probs

  # 4. Build Track B residual matrix on OOF Track A base margins
  tb_df <- .build_track_b_frame(dt, p_geo_oof, kf_feats)
  tb_num_cols <- setdiff(names(tb_df), "player_position_fac")
  enc_b <- .fit_shot_v2_encoder(tb_df, tb_num_cols, "player_position_fac", min_count = 20L)
  X_b <- .apply_shot_v2_encoder(tb_df, enc_b)

  bm_3 <- log(pmax(p_geo_oof, 1e-6))
  p_sc_oof <- pmin(pmax(p_geo_oof[, 2L] + p_geo_oof[, 3L], 1e-6), 1 - 1e-6)
  p_ac_oof <- pmin(pmax(p_geo_oof[, 3L] / p_sc_oof, 1e-6), 1 - 1e-6)
  eta_s_oof <- stats::qlogis(p_sc_oof)
  eta_a_oof <- stats::qlogis(p_ac_oof)

  cut <- max(100L, floor(n * 0.85))
  tr_i <- seq_len(cut); va_i <- (cut + 1L):n

  # Residual 3-class XGBoost
  px_b3 <- list(
    objective = "multi:softprob", num_class = 3L, eval_metric = "mlogloss",
    tree_method = "hist", learning_rate = 0.015, max_depth = 3L,
    min_child_weight = 140, subsample = 0.75, colsample_bytree = 0.55,
    reg_alpha = 6.0, reg_lambda = 30.0, nthread = nthread
  )
  set.seed(seed + 100L)
  b3_cv <- xgboost::xgb.train(
    px_b3,
    xgboost::xgb.DMatrix(X_b[tr_i, , drop = FALSE], label = y[tr_i], base_margin = bm_3[tr_i, , drop = FALSE]),
    nrounds = 800L,
    evals = list(val = xgboost::xgb.DMatrix(X_b[va_i, , drop = FALSE], label = y[va_i], base_margin = bm_3[va_i, , drop = FALSE])),
    early_stopping_rounds = 40L, verbose = 0L
  )
  it_b3 <- max(10L, as.integer(b3_cv$best_iteration %||% 120L))
  set.seed(seed + 100L)
  bst_b3 <- xgboost::xgb.train(px_b3, xgboost::xgb.DMatrix(X_b, label = y, base_margin = bm_3), nrounds = it_b3, verbose = 0L)

  # Residual 2-stage binary XGBoost (P(score) and P(goal|score))
  ys <- as.integer(y >= 1L)
  sc_mask <- y >= 1L
  ya <- as.integer(y[sc_mask] == 2L)
  X_b_sc <- X_b[sc_mask, , drop = FALSE]
  ea_sc <- eta_a_oof[sc_mask]
  cut_sc <- max(80L, floor(nrow(X_b_sc) * 0.85))
  px_b2 <- list(
    objective = "binary:logistic", eval_metric = "logloss", tree_method = "hist",
    learning_rate = 0.015, max_depth = 3L, min_child_weight = 140,
    subsample = 0.75, colsample_bytree = 0.55, reg_alpha = 6.0, reg_lambda = 30.0,
    nthread = nthread
  )
  set.seed(seed + 101L)
  b2_s1 <- xgboost::xgb.train(
    px_b2,
    xgboost::xgb.DMatrix(X_b[tr_i, , drop = FALSE], label = ys[tr_i], base_margin = eta_s_oof[tr_i]),
    nrounds = 800L,
    evals = list(val = xgboost::xgb.DMatrix(X_b[va_i, , drop = FALSE], label = ys[va_i], base_margin = eta_s_oof[va_i])),
    early_stopping_rounds = 40L, verbose = 0L
  )
  it_bs1 <- max(10L, as.integer(b2_s1$best_iteration %||% 100L))
  set.seed(seed + 101L)
  bst_bs1 <- xgboost::xgb.train(px_b2, xgboost::xgb.DMatrix(X_b, label = ys, base_margin = eta_s_oof), nrounds = it_bs1, verbose = 0L)

  set.seed(seed + 102L)
  b2_s2 <- xgboost::xgb.train(
    px_b2,
    xgboost::xgb.DMatrix(X_b_sc[seq_len(cut_sc), , drop = FALSE], label = ya[seq_len(cut_sc)], base_margin = ea_sc[seq_len(cut_sc)]),
    nrounds = 800L,
    evals = list(val = xgboost::xgb.DMatrix(X_b_sc[(cut_sc + 1L):nrow(X_b_sc), , drop = FALSE], label = ya[(cut_sc + 1L):nrow(X_b_sc)], base_margin = ea_sc[(cut_sc + 1L):nrow(X_b_sc)])),
    early_stopping_rounds = 40L, verbose = 0L
  )
  it_bs2 <- max(10L, as.integer(b2_s2$best_iteration %||% 100L))
  set.seed(seed + 102L)
  bst_bs2 <- xgboost::xgb.train(px_b2, xgboost::xgb.DMatrix(X_b_sc, label = ya, base_margin = ea_sc), nrounds = it_bs2, verbose = 0L)

  # Fit 2-parameter rookie cold-start calibration strictly on validation tail (last 15% chronological)
  p_va_b3 <- .xgb_predict_3cls(b3_cv, xgboost::xgb.DMatrix(X_b[va_i, , drop = FALSE], base_margin = bm_3[va_i, , drop = FALSE]))
  ps_va   <- as.numeric(stats::predict(b2_s1, xgboost::xgb.DMatrix(X_b[va_i, , drop = FALSE], base_margin = eta_s_oof[va_i])))
  pa_va   <- as.numeric(stats::predict(b2_s2, xgboost::xgb.DMatrix(X_b[va_i, , drop = FALSE], base_margin = eta_a_oof[va_i])))
  p_va_b2 <- .shot_v2_clip_probs(cbind(1 - ps_va, ps_va * (1 - pa_va), ps_va * pa_va))
  p_va_ens <- .shot_v2_log_blend(list(p_gh_oof[va_i, , drop = FALSE], p_va_b3, p_va_b2), SHOT_V2_TRACK_B_WEIGHTS)
  rookie_cal <- .fit_rookie_coldstart_cal(p_va_ens, kf_feats$player_n_shots_prior[va_i], y[va_i])

  structure(
    list(
      enc_a = enc_a,
      track_a = track_a,
      enc_b = enc_b,
      track_b = list(
        bst_3cls = .xgb_pack_ubj(bst_b3),
        bst_stage1 = .xgb_pack_ubj(bst_bs1),
        bst_stage2 = .xgb_pack_ubj(bst_bs2),
        weights = SHOT_V2_TRACK_B_WEIGHTS,
        rookie_cal = rookie_cal
      ),
      kicker_state = kicker_res$current_state,
      n_train = n,
      seasons = sort(unique(dt$season)),
      oof_metrics = list(
        track_a_mlogloss = -mean(log(pmax(p_geo_oof[cbind(seq_len(n), y + 1L)], 1e-7))),
        track_b_gh_mlogloss = -mean(log(pmax(p_gh_oof[cbind(seq_len(n), y + 1L)], 1e-7)))
      ),
      oof_p_geo = p_geo_oof
    ),
    class = "torp_shot_model_v2"
  )
}

#' Map Static End-of-History Kicker State onto New/Upcoming Shots
#' @keywords internal
.lookup_kicker_state_features <- function(shots_df, p_geo, kicker_state) {
  dt <- data.table::as.data.table(shots_df)
  n <- nrow(dt)
  P <- .shot_v2_clip_probs(as.matrix(p_geo), eps = 1e-6)
  p_score_g <- pmin(pmax(P[, 2L] + P[, 3L], 1e-6), 1 - 1e-6)
  p_acc_g   <- pmin(pmax(P[, 3L] / p_score_g, 1e-6), 1 - 1e-6)
  eta_s <- stats::qlogis(p_score_g)
  eta_a <- stats::qlogis(p_acc_g)

  pl <- kicker_state$players
  po <- kicker_state$positions
  tau <- kicker_state$tau %||% SHOT_V2_IRLS_TAU

  pos_v <- as.character(dt$player_position_fac)
  m_po <- match(pos_v, po$player_position_fac)
  pm_g <- ifelse(is.na(m_po), 0, po$pos_prior_g[m_po])
  pm_s <- ifelse(is.na(m_po), 0, po$pos_prior_s[m_po])
  pm_a <- ifelse(is.na(m_po), 0, po$pos_prior_a[m_po])

  pid_v <- as.character(dt$player_id)
  m_pl <- match(pid_v, pl$player_id)
  seen <- !is.na(m_pl)

  get_pl <- function(col, fallback) ifelse(seen, pl[[col]][m_pl], fallback)

  re_g_mu <- get_pl("irls_re_goal_mu", pm_g); re_g_sd <- get_pl("irls_re_goal_sd", tau)
  re_s_mu <- get_pl("irls_re_score_mu", pm_s); re_s_sd <- get_pl("irls_re_score_sd", tau)
  re_a_mu <- get_pl("irls_re_acc_mu", pm_a); re_a_sd <- get_pl("irls_re_acc_sd", tau)

  is_ss <- as.integer(dt$is_set_shot == 1)
  is_lg <- as.integer(dt$dist_center >= 38)
  is_rt <- as.integer(dt$y_signed >= 0)

  ctx_ss <- get_pl("ctx_ss", pm_g); ctx_op <- get_pl("ctx_op", pm_g)
  ctx_lg <- get_pl("ctx_lg", pm_g); ctx_sh <- get_pl("ctx_sh", pm_g)
  ctx_lt <- get_pl("ctx_lt", pm_g); ctx_rt <- get_pl("ctx_rt", pm_g)

  feats <- data.table::data.table(
    pos_prior_g = pm_g, pos_prior_s = pm_s, pos_prior_a = pm_a,
    irls_re_goal_mu = re_g_mu, irls_re_goal_sd = re_g_sd,
    irls_re_score_mu = re_s_mu, irls_re_score_sd = re_s_sd,
    irls_re_acc_mu = re_a_mu, irls_re_acc_sd = re_a_sd,
    kf_goal_mu = get_pl("kf_goal_mu", pm_g), kf_goal_sd = get_pl("kf_goal_sd", tau),
    kf_score_mu = get_pl("kf_score_mu", pm_s), kf_score_sd = get_pl("kf_score_sd", tau),
    kf_acc_mu = get_pl("kf_acc_mu", pm_a), kf_acc_sd = get_pl("kf_acc_sd", tau),
    ewma_fast_goal = get_pl("ewma_fast_goal", pm_g), ewma_slow_goal = get_pl("ewma_slow_goal", pm_g),
    eb_phase_match_mu = ifelse(is_ss == 1L, ctx_ss, ctx_op),
    eb_range_match_mu = ifelse(is_lg == 1L, ctx_lg, ctx_sh),
    eb_side_match_mu  = ifelse(is_rt == 1L, ctx_rt, ctx_lt),
    eb_lr_diff        = ctx_rt - ctx_lt,
    player_n_shots_prior  = get_pl("player_n_shots_prior", 0),
    player_avg_dist_prior = get_pl("player_avg_dist_prior", 32),
    player_ss_share_prior = get_pl("player_ss_share_prior", 0.55),
    eb_pts_goae           = get_pl("eb_pts_goae", 0)
  )

  ps_gh <- .shot_v2_gh_sigmoid(eta_s + re_s_mu, re_s_sd)
  pa_gh <- .shot_v2_gh_sigmoid(eta_a + re_a_mu, re_a_sd)
  gh_probs <- .shot_v2_clip_probs(cbind(1 - ps_gh, ps_gh * (1 - pa_gh), ps_gh * pa_gh))
  list(features = feats, gh_probs = gh_probs)
}

#' Predict Dual-Track Shot Probabilities & Expected Scores (v2)
#'
#' Emits BOTH **Track A** (strictly kicker-agnostic `xscore_geo`) and
#' **Track B** (strictly causal kicker-aware `xscore_full`).
#'
#' @param model A `"torp_shot_model_v2"` object from [train_shot_model_v2()].
#' @param newdata Prepared shot data from [prepare_shot_v2_features()].
#' @param causal_history Optional historical shots data frame (containing `y_cls`
#'   and `pts`) strictly prior to or including `newdata` when scoring a
#'   multi-round season sequentially. When supplied, `compute_causal_kicker_skills()`
#'   updates kicker skills round-by-round across `causal_history + newdata` with
#'   zero leakage. When `NULL` (live single-match/round serving), uses the
#'   fitted `model$kicker_state` snapshot directly.
#'
#' @return A `data.table` with Track A (`clanger_prob_geo`, `behind_prob_geo`,
#'   `goal_prob_geo`, `xscore_geo`), Track B (`clanger_prob_full`,
#'   `behind_prob_full`, `goal_prob_full`, `xscore_full`), and diagnostic
#'   kicker skill columns (`kicker_skill_goal`, `kicker_skill_sd`,
#'   `player_n_shots_prior`).
#' @export
predict_shot_model_v2 <- function(model, newdata, causal_history = NULL) {
  if (!inherits(model, "torp_shot_model_v2")) {
    cli::cli_abort("{.arg model} must be a {.cls torp_shot_model_v2} object.")
  }
  dt_new <- data.table::as.data.table(newdata)
  p_geo <- .predict_track_a_core(model$track_a, dt_new, model$enc_a)

  if (!is.null(causal_history) && is.data.frame(causal_history)) {
    # Combine strictly prior history (may be 0-row for cold-start first season) + newdata,
    # score Track A on both, run causal engine round-by-round, and slice newdata rows.
    dt_hist <- data.table::as.data.table(causal_history)
    n_h <- nrow(dt_hist)
    n_n <- nrow(dt_new)
    if (n_h > 0L) {
      common_cols <- intersect(names(dt_hist), names(dt_new))
      dt_comb <- data.table::rbindlist(list(
        dt_hist[, common_cols, with = FALSE],
        dt_new[, common_cols, with = FALSE]
      ), use.names = TRUE, fill = TRUE)
      p_geo_hist <- .predict_track_a_core(model$track_a, dt_hist, model$enc_a)
      p_geo_comb <- rbind(p_geo_hist, p_geo)
    } else {
      dt_comb <- data.table::copy(dt_new)
      p_geo_comb <- p_geo
    }
    dt_comb[, `_is_new_row` := c(rep(FALSE, n_h), rep(TRUE, n_n))]
    dt_comb[, `_orig_new_idx` := c(rep(NA_integer_, n_h), seq_len(n_n))]
    if (!"y_cls" %in% names(dt_comb)) dt_comb[, y_cls := 0L]
    if (!"pts" %in% names(dt_comb))   dt_comb[, pts := 0]
    dt_comb[is.na(y_cls), y_cls := 0L]
    dt_comb[is.na(pts), pts := 0]

    ord <- order(dt_comb$utc_ts, dt_comb$match_id, dt_comb$period, dt_comb$display_order)
    dt_comb <- dt_comb[ord]
    p_geo_comb <- p_geo_comb[ord, , drop = FALSE]

    kres <- compute_causal_kicker_skills(dt_comb, p_geo_comb)
    new_pos <- which(dt_comb$`_is_new_row`)
    # Restore exact original row order of newdata
    restore <- order(dt_comb$`_orig_new_idx`[new_pos])
    sel <- new_pos[restore]
    kf_feats <- kres$features[sel]
    p_gh <- kres$gh_probs[sel, , drop = FALSE]
  } else {
    lk <- .lookup_kicker_state_features(dt_new, p_geo, model$kicker_state)
    kf_feats <- lk$features
    p_gh <- lk$gh_probs
  }

  tb_df <- .build_track_b_frame(dt_new, p_geo, kf_feats)
  X_b <- .apply_shot_v2_encoder(tb_df, model$enc_b)
  bm_3 <- log(pmax(p_geo, 1e-6))
  p_sc <- pmin(pmax(p_geo[, 2L] + p_geo[, 3L], 1e-6), 1 - 1e-6)
  p_ac <- pmin(pmax(p_geo[, 3L] / p_sc, 1e-6), 1 - 1e-6)
  eta_s <- stats::qlogis(p_sc)
  eta_a <- stats::qlogis(p_ac)

  p_b3 <- .xgb_predict_3cls(model$track_b$bst_3cls, xgboost::xgb.DMatrix(X_b, base_margin = bm_3))
  ps2  <- .xgb_predict_1d(model$track_b$bst_stage1, xgboost::xgb.DMatrix(X_b, base_margin = eta_s))
  pa2  <- .xgb_predict_1d(model$track_b$bst_stage2, xgboost::xgb.DMatrix(X_b, base_margin = eta_a))
  p_b2 <- .shot_v2_clip_probs(cbind(1 - ps2, ps2 * (1 - pa2), ps2 * pa2))

  p_full_raw <- .shot_v2_log_blend(list(p_gh, p_b3, p_b2), model$track_b$weights)
  p_full <- .apply_rookie_coldstart_cal(p_full_raw, kf_feats$player_n_shots_prior, model$track_b$rookie_cal)

  data.table::data.table(
    clanger_prob_geo     = p_geo[, 1L],
    behind_prob_geo      = p_geo[, 2L],
    goal_prob_geo        = p_geo[, 3L],
    xscore_geo           = 6 * p_geo[, 3L] + p_geo[, 2L],
    clanger_prob_full    = p_full[, 1L],
    behind_prob_full     = p_full[, 2L],
    goal_prob_full       = p_full[, 3L],
    xscore_full          = 6 * p_full[, 3L] + p_full[, 2L],
    kicker_skill_goal    = kf_feats$irls_re_goal_mu,
    kicker_skill_sd      = kf_feats$irls_re_goal_sd,
    player_n_shots_prior = kf_feats$player_n_shots_prior
  )
}

# ---- 6. Week-by-Week AFL Finishing Ratings (ITG Leaderboard & Trajectories) --

#' Calculate Week-by-Week AFL Finishing Ratings from Shot Model v2
#'
#' Produces BOTH a current AFL Finishing Ratings leaderboard and a strictly
#' causal round-by-round weekly trajectory (`2021 R1` onward) measuring each
#' player's finishing ability above Track A kicker-agnostic `xscore_geo`.
#'
#' Ratings are reported both on the latent log-odds scale (`finishing_skill_logit`)
#' and on an intuitive points scale (`finishing_pts_per_100`: expected extra
#' points per 100 league-average shots above an average AFL kicker, roughly
#' `125 * (plogis(finishing_skill_logit) - 0.5) * 6` around `p = 0.50` — exact
#' counterfactual gain at an average 50% goal / 35% behind shot).
#'
#' @param shots_df Chronologically sorted prepared shots from
#'   [prepare_shot_v2_features()] containing `y_cls` and `pts`.
#' @param model Optional `"torp_shot_model_v2"` object. If `NULL`, loads
#'   `"shot_v2"` via `load_model_with_fallback("shot_v2")`.
#' @param p_geo Optional pre-computed `(nrow(shots_df) x 3)` Track A probability
#'   matrix (e.g. out-of-fold Track A predictions during training). When `NULL`,
#'   scored via `model$track_a`.
#' @param min_shots Minimum career shots in `shots_df` for the returned
#'   leaderboard (default `15L`). The weekly table keeps all active players.
#'
#' @return A list with:
#'   - `leaderboard`: `data.table` sorted by `finishing_pts_per_100` descending
#'     with specialist sub-skills (`set_shot_skill`, `open_play_skill`,
#'     `long_range_skill`, `short_range_skill`, `left_pocket_skill`,
#'     `right_pocket_skill`, `lr_asymmetry`, `form_90d_skill`, `career_900d_skill`).
#'   - `weekly`: `data.table` with one row per `(season, round_number, player_id)`
#'     recording each player's strictly causal pre-round finishing rating,
#'     uncertainty SD, cumulative shots, and cumulative GOAE over time.
#' @export
calculate_kicking_ratings <- function(shots_df,
                                      model = NULL,
                                      p_geo = NULL,
                                      min_shots = 15L) {
  dt <- data.table::as.data.table(shots_df)
  data.table::setorder(dt, utc_ts, match_id, period, display_order)

  if (is.null(p_geo)) {
    if (is.null(model)) model <- load_model_with_fallback("shot_v2")
    p_geo <- .predict_track_a_core(model$track_a, dt, model$enc_a)
  }
  p_geo <- .shot_v2_clip_probs(as.matrix(p_geo), eps = 1e-6)
  xsc_geo <- 6 * p_geo[, 3L] + p_geo[, 2L]

  kres <- compute_causal_kicker_skills(dt, p_geo)
  kf <- kres$features
  cur <- data.table::copy(kres$current_state$players)

  # Helper: convert log-odds skill shift at a benchmark 50% goal / 35% behind shot
  # into intuitive extra expected points per 100 shots
  logit_to_pts100 <- function(mu) {
    # At baseline p_score = 0.85, p_goal|score = 0.588 (p_goal = 0.50, p_behind = 0.35):
    # shifting goal|score log-odds by mu changes E[pts] by 5 * 0.85 * (plogis(qlogis(0.588) + mu) - 0.588)
    p0 <- 0.5882353
    100 * 5 * 0.85 * (stats::plogis(stats::qlogis(p0) + mu) - p0)
  }

  # Aggregate observed totals per player
  obs_dt <- data.table::data.table(
    player_id = as.character(dt$player_id),
    player_name = if ("player_name" %in% names(dt)) as.character(dt$player_name) else as.character(dt$player_id),
    team = if ("team" %in% names(dt)) as.character(dt$team) else NA_character_,
    position = as.character(dt$player_position_fac),
    season = as.integer(dt$season),
    round_number = as.integer(dt$round_number),
    y_cls = as.integer(dt$y_cls),
    pts = as.numeric(dt$pts),
    xscore_geo = xsc_geo,
    goae = as.numeric(dt$pts) - xsc_geo
  )

  p_sum <- obs_dt[, .(
    player_name    = player_name[.N],
    team           = team[.N],
    position       = position[.N],
    last_season    = max(season, na.rm = TRUE),
    n_shots        = .N,
    goals          = sum(y_cls == 2L),
    behinds        = sum(y_cls == 1L),
    misses         = sum(y_cls == 0L),
    actual_pts     = sum(pts),
    xscore_geo_sum = round(sum(xscore_geo), 2),
    goae_total     = round(sum(goae), 2),
    goae_per_shot  = round(mean(goae), 3)
  ), by = player_id]

  lb <- merge(p_sum, cur, by = "player_id", all.x = TRUE)
  lb[, `:=`(
    finishing_skill_logit  = round(irls_re_goal_mu, 4),
    finishing_skill_sd     = round(irls_re_goal_sd, 4),
    finishing_pts_per_100  = round(logit_to_pts100(irls_re_goal_mu), 1),
    finishing_sd_pts100    = round(abs(logit_to_pts100(irls_re_goal_mu + irls_re_goal_sd) -
                                         logit_to_pts100(irls_re_goal_mu)), 1),
    kalman_skill_logit     = round(kf_goal_mu, 4),
    form_90d_pts100        = round(logit_to_pts100(ewma_fast_goal), 1),
    career_900d_pts100     = round(logit_to_pts100(ewma_slow_goal), 1),
    set_shot_pts100        = round(logit_to_pts100(ctx_ss), 1),
    open_play_pts100       = round(logit_to_pts100(ctx_op), 1),
    long_range_pts100      = round(logit_to_pts100(ctx_lg), 1),
    short_range_pts100     = round(logit_to_pts100(ctx_sh), 1),
    left_pocket_pts100     = round(logit_to_pts100(ctx_lt), 1),
    right_pocket_pts100    = round(logit_to_pts100(ctx_rt), 1),
    lr_asymmetry_pts100    = round(logit_to_pts100(ctx_rt) - logit_to_pts100(ctx_lt), 1)
  )]

  lb <- lb[n_shots >= min_shots]
  data.table::setorder(lb, -finishing_pts_per_100, -goae_total)
  lb[, rank := seq_len(.N)]

  lb_out <- lb[, .(
    rank, player_id, player_name, team, position, last_season,
    n_shots, goals, behinds, misses, actual_pts, xscore_geo_sum,
    goae_total, goae_per_shot,
    finishing_pts_per_100, finishing_sd_pts100,
    finishing_skill_logit, finishing_skill_sd, kalman_skill_logit,
    form_90d_pts100, career_900d_pts100,
    set_shot_pts100, open_play_pts100,
    long_range_pts100, short_range_pts100,
    left_pocket_pts100, right_pocket_pts100, lr_asymmetry_pts100
  )]

  # Week-by-week trajectory (strictly causal pre-round rating + cumulative GOAE)
  wk_raw <- data.table::data.table(
    season = obs_dt$season,
    round_number = obs_dt$round_number,
    player_id = obs_dt$player_id,
    player_name = obs_dt$player_name,
    team = obs_dt$team,
    position = obs_dt$position,
    pts = obs_dt$pts,
    xscore_geo = obs_dt$xscore_geo,
    goae = obs_dt$goae,
    irls_mu = kf$irls_re_goal_mu,
    irls_sd = kf$irls_re_goal_sd,
    kf_mu = kf$kf_goal_mu,
    ewma_fast = kf$ewma_fast_goal,
    n_prior = kf$player_n_shots_prior
  )
  wk <- wk_raw[, .(
    player_name           = player_name[.N],
    team                  = team[.N],
    position              = position[.N],
    round_shots           = .N,
    round_pts             = sum(pts),
    round_xscore_geo      = round(sum(xscore_geo), 2),
    round_goae            = round(sum(goae), 2),
    n_shots_prior         = as.integer(n_prior[1L]),
    finishing_pts_per_100 = round(logit_to_pts100(irls_mu[1L]), 1),
    finishing_sd_pts100   = round(abs(logit_to_pts100(irls_mu[1L] + irls_sd[1L]) -
                                        logit_to_pts100(irls_mu[1L])), 1),
    finishing_skill_logit = round(irls_mu[1L], 4),
    kalman_skill_logit    = round(kf_mu[1L], 4),
    form_90d_pts100       = round(logit_to_pts100(ewma_fast[1L]), 1)
  ), by = .(season, round_number, player_id)]
  data.table::setorder(wk, player_id, season, round_number)
  wk[, cum_goae := round(cumsum(round_goae), 2), by = player_id]
  wk[, cum_shots := cumsum(round_shots), by = player_id]

  list(leaderboard = lb_out, weekly = wk)
}

#' Load Published AFL Kicking / Finishing Ratings
#'
#' Convenience loader fetching the published `shot_v2_kicker_ratings` sidecar
#' from `torpmodels` (current leaderboard + round-by-round weekly trajectories).
#'
#' @param type One of `"leaderboard"` (default), `"weekly"`, or `"all"`.
#' @param min_shots Minimum shots filter applied to `"leaderboard"` (default `15L`).
#' @param force_download Logical, passed through to `torpmodels::load_torp_model()`.
#'
#' @return A `data.table` (for `"leaderboard"` or `"weekly"`) or the full list
#'   (for `"all"`).
#' @export
load_kicking_ratings <- function(type = c("leaderboard", "weekly", "all"),
                                 min_shots = 15L,
                                 force_download = FALSE) {
  type <- match.arg(type)
  obj <- if (isTRUE(force_download)) {
    if (!requireNamespace("torpmodels", quietly = TRUE)) {
      cli::cli_abort("Package {.pkg torpmodels} is required for {.fn load_kicking_ratings}.")
    }
    torpmodels::load_torp_model("shot_v2_kicker_ratings", force_download = TRUE, verbose = FALSE)
  } else {
    load_model_with_fallback("shot_v2_kicker_ratings")
  }
  if (type == "all") return(obj)
  if (type == "weekly") return(obj$weekly)
  lb <- data.table::as.data.table(obj$leaderboard)
  lb[n_shots >= min_shots]
}
