# Per-game player stat forecasting helpers
# ========================================
# Forecasts expected per-game box-score counts and calibrated overdispersed
# prop probabilities P(X >= k) for named AFL players from Bayesian stat ratings
# (per-80-minute rates) multiplied by conditional time on ground
# (`cond_tog_rating`), with explicit named-sub override (`SUB -> 0.33`).
#
# Phase 1 + Phase 2 strictly causal, OOS-validated upgrades:
#   - Two-part conditional TOG% model (`fit_expected_tog_model()` /
#     `predict_expected_tog()`): early-exit logistic + normal-game linear model
#     using cond_tog_rating, recent TOG (last 1/3/5), symmetric fine lineup
#     slot, experience band, short rest, return-from-layoff, plus optional
#     physical 18-player on-field conservation (`normalize_team_tog`).
#   - Causal usage redistribution & specialist role features
#     (`compute_causal_usage_features()`, called automatically by
#     `compute_causal_stat_matchup_features()`):
#       * Teammate-absence usage vacuum (team & role-group summed rating drops,
#         competing ruckman hitouts/ruck-contests, solo-ruck indicator,
#         teammate CBA and kick-in vacuum).
#       * Specialist role proxies (causal rolling CBA%, kick-in share, ruck
#         contest share, recent role trends, compact onball/wing/RK/keyfwd
#         slot indicators).
#       * Roof-adjusted causal forecast weather (zeroed at closed-roof venues
#         like Marvel Stadium; pooled-only multiplier so sparse position fits
#         never overfit wet games).
#   - Empirical-Bayes shrunk Poisson offset stat projection model
#     (`fit_stat_projection_model()`): blends position-specific and pooled
#     multiplicative Poisson GLMs with offset = log(max(rate * exp_tog, 0.01)),
#     built-in cold-start zero-rating guard, and per-stat Negative Binomial +
#     2-part TOG-exit mixture dispersion calibration (`predict_stat_probabilities()`).
#
# Never uses unconditional `torp_ratings$pred_tog` (which multiplies by squad
# selection probability and severely under-predicts stats for players who are
# already named to play).

#' Core stats supported by the player stat-prediction pipeline
#' @keywords internal
STAT_PRED_CORE_STATS <- c(
  "disposals", "kicks", "handballs", "marks", "tackles", "goals", "behinds",
  "hitouts", "frees_for", "frees_against", "clangers", "turnovers",
  "clearances", "inside50s"
)

#' Default expected time on ground (fraction of match) for a named substitute
#' @keywords internal
STAT_PRED_SUB_TOG <- 0.33

#' Default empirical-Bayes shrinkage denominator for position-vs-pooled stat GLMs
#' @keywords internal
STAT_PRED_POS_SHRINK_K <- 3000

#' Default prior pseudo-team-games for causal venue factor shrinkage
#' @keywords internal
STAT_PRED_VENUE_PRIOR_N <- 40

#' Physical number of on-field players per AFL team (TOG conservation target)
#' @keywords internal
STAT_PRED_ONFIELD_PLAYERS <- 18.0


# Internal helper: standardize rating column lookup (supports `<stat>_rating` or `sr_<stat>_rating`)
.resolve_torp_rating_col <- function(stat, cols) {
  cands <- c(paste0(stat, "_rating"), paste0("sr_", stat, "_rating"))
  hit <- intersect(cands, cols)
  if (length(hit) > 0L) hit[1L] else NA_character_
}

# Internal helper: resolve conditional TOG column
.resolve_torp_cond_tog_col <- function(cols) {
  cands <- c("cond_tog_rating", "sr_cond_tog_rating", "cond_tog_skill")
  hit <- intersect(cands, cols)
  if (length(hit) > 0L) hit[1L] else NA_character_
}

# Internal helper: strip heavy training data/environment from glm/lm objects before storing
.trim_stat_fit <- function(fit) {
  fit$y <- NULL
  fit$model <- NULL
  fit$residuals <- NULL
  fit$fitted.values <- NULL
  fit$effects <- NULL
  fit$linear.predictors <- NULL
  fit$weights <- NULL
  fit$prior.weights <- NULL
  fit$data <- NULL
  attr(fit$terms, ".Environment") <- asNamespace("stats")
  fit
}

# Internal helper: extract safe numeric column with default fill
.safe_num_col <- function(dt, col, default = 0) {
  if (!col %in% names(dt)) return(rep(default, nrow(dt)))
  v <- as.numeric(dt[[col]])
  v[!is.finite(v)] <- default
  v
}

# Internal helper: map detailed AFL lineup positions into 11 symmetric fine slots
.map_fine_lineup_slot <- function(lineup_position) {
  lp <- as.character(lineup_position)
  data.table::fcase(
    lp == "RK", "RK",
    lp %in% c("C", "R", "RR"), "ONBALL",
    lp %in% c("WL", "WR"), "WING",
    lp %in% c("FF", "CHF"), "KEY_FWD",
    lp %in% c("FPL", "FPR"), "PKT_FWD",
    lp %in% c("HFFL", "HFFR"), "HALF_FWD",
    lp %in% c("FB", "CHB"), "KEY_DEF",
    lp %in% c("BPL", "BPR"), "PKT_DEF",
    lp %in% c("HBFL", "HBFR"), "HALF_DEF",
    lp == "INT", "INT",
    lp == "SUB", "SUB",
    lp == "EMERG", "EMERG",
    default = NA_character_
  )
}

# Internal helper: check whether lineup_position carries rich AFL fine slots
.has_fine_lineup_slots <- function(dt) {
  if (!"lineup_position" %in% names(dt)) return(FALSE)
  lp <- unique(as.character(dt$lineup_position))
  sum(lp %in% c("RK", "C", "R", "RR", "WL", "WR", "FF", "CHF", "FB", "CHB")) >= 4L
}

# Internal helper: water-filling normalization so full named teams conserve 18.0 on-field players
.normalize_team_tog_vec <- function(pred, dt, target_sum = STAT_PRED_ONFIELD_PLAYERS,
                                    min_team_n = 20L, cap = 0.99) {
  if (!all(c("match_id", "team") %in% names(dt))) return(pred)
  out <- as.numeric(pred)
  tmp <- data.table::data.table(
    idx = seq_along(out),
    match_id = dt$match_id,
    team = dt$team,
    val = out
  )
  grp <- tmp[, {
    pos <- which(is.finite(val) & val > 0)
    if (length(pos) >= min_team_n) {
      v <- val[pos]
      # Iterative water-filling capped at `cap` so sum(v) == target_sum
      for (iter in 1:4) {
        s <- sum(v)
        if (!is.finite(s) || s <= 0 || abs(s - target_sum) < 1e-6) break
        free <- which(v < cap - 1e-9)
        if (length(free) == 0L) break
        fixed_sum <- sum(v[-free])
        rem <- target_sum - fixed_sum
        if (rem <= 0) break
        v[free] <- pmin(v[free] * (rem / sum(v[free])), cap)
      }
      val[pos] <- v
    }
    list(idx = idx, val = val)
  }, by = .(match_id, team)]
  out[grp$idx] <- grp$val
  out
}

# Internal helper: resolve roof-adjusted causal weather covariates (rain & wind)
.extract_causal_weather <- function(dt) {
  n <- nrow(dt)
  is_roof <- if ("is_roof" %in% names(dt)) {
    as.integer(!is.na(dt$is_roof) & (dt$is_roof == TRUE | suppressWarnings(as.numeric(dt$is_roof)) > 0))
  } else if ("venue_name" %in% names(dt)) {
    as.integer(tolower(as.character(dt$venue_name)) %in% c("marvel stadium", "docklands", "etihad stadium"))
  } else {
    rep(0L, n)
  }
  is_roof[is.na(is_roof)] <- 0L

  # Priority: pre-computed log_wx_precip/wx_wind_sc > wx_precip/wx_wind > fc_precip/fc_wind > rain_mm/wind_kmh
  if ("log_wx_precip" %in% names(dt)) {
    log_wx_precip <- .safe_num_col(dt, "log_wx_precip", 0)
  } else {
    raw_p <- if ("wx_precip" %in% names(dt)) {
      .safe_num_col(dt, "wx_precip", 0)
    } else if ("fc_precip" %in% names(dt)) {
      .safe_num_col(dt, "fc_precip", 0)
    } else if ("rain_mm" %in% names(dt)) {
      .safe_num_col(dt, "rain_mm", 0)
    } else {
      rep(0, n)
    }
    raw_p[is_roof == 1L] <- 0
    log_wx_precip <- log1p(pmax(raw_p, 0))
  }

  if ("wx_wind_sc" %in% names(dt)) {
    wx_wind_sc <- .safe_num_col(dt, "wx_wind_sc", 0)
  } else {
    raw_w <- if ("wx_wind" %in% names(dt)) {
      .safe_num_col(dt, "wx_wind", 12)
    } else if ("fc_wind" %in% names(dt)) {
      .safe_num_col(dt, "fc_wind", 12)
    } else if ("wind_kmh" %in% names(dt)) {
      .safe_num_col(dt, "wind_kmh", 12)
    } else {
      rep(12, n)
    }
    raw_w[is_roof == 1L] <- 0
    wx_wind_sc <- pmax(raw_w - 12, 0) / 10
  }

  if ("wx_humid" %in% names(dt)) {
    wx_humid <- .safe_num_col(dt, "wx_humid", 0)
  } else {
    raw_h <- if ("fc_humidity" %in% names(dt)) {
      .safe_num_col(dt, "fc_humidity", 70)
    } else if ("humidity_avg" %in% names(dt)) {
      .safe_num_col(dt, "humidity_avg", 70)
    } else if ("humidity" %in% names(dt)) {
      .safe_num_col(dt, "humidity", 70)
    } else {
      rep(70, n)
    }
    raw_h[is_roof == 1L] <- 50
    wx_humid <- (pmin(pmax(raw_h, 0), 100) - 70) / 10
  }

  list(log_wx_precip = log_wx_precip, wx_wind_sc = wx_wind_sc,
       wx_humid = wx_humid, is_roof = as.numeric(is_roof))
}

# Internal helper: per-stat Phase 2 Tune-validated feature sets (shared & pooled-only weather)
.phase2_shared_terms_for_stat <- function(stat) {
  switch(
    stat,
    hitouts    = c("tm_vac", "log_other_ho", "log_other_rk", "is_top_ruck",
                   "rk_sh_named", "solo_ruck", "is_rk"),
    clearances = c("cba_pct_l5", "cba_trend", "log_sr_cba", "rk_sh_l5",
                   "is_onball", "is_wing", "tm_vac", "grp_vac", "vac_cba",
                   "is_top_ruck"),
    tackles    = c("cba_pct_l5", "cba_trend", "log_sr_cba", "is_onball",
                   "is_wing", "tm_vac", "vac_cba"),
    disposals  = c("cba_pct_l5", "cba_trend", "ki_sh_l5", "ki_trend",
                   "is_onball", "is_wing", "tm_vac", "grp_vac", "vac_cba",
                   "log_other_ki"),
    kicks      = c("cba_pct_l5", "cba_trend", "ki_sh_l5", "ki_trend",
                   "is_onball", "is_wing", "tm_vac", "grp_vac", "vac_cba",
                   "log_other_ki"),
    inside50s  = c("cba_pct_l5", "cba_trend", "is_onball", "is_wing",
                   "tm_vac", "grp_vac"),
    marks      = c("ki_sh_l5", "is_wing", "is_keyfwd", "tm_vac", "grp_vac"),
    handballs  = c("tm_vac"),
    goals      = c("is_keyfwd", "tm_vac", "grp_vac"),
    behinds    = c("is_keyfwd", "tm_vac", "grp_vac"),
    # Default for remaining core stats (frees_for, frees_against, clangers, turnovers)
    c("tm_vac")
  )
}

.phase2_pooled_weather_terms_for_stat <- function(stat) {
  if (stat %in% c("goals", "behinds")) {
    # Strict OOS Tune <=2023 -> Holdout 2024-2026: +Hum+Roof (p<0.0001) + pooled pred_total (BF p=0.011)
    c("log_wx_precip", "wx_wind_sc", "wx_humid", "is_roof", "pred_total")
  } else if (stat %in% c("marks", "tackles")) {
    # Strict OOS Tune <=2023 -> Holdout 2024-2026: +Hum+Roof over Rain+Wind (Marks p=0.008, Tackles p=0.002)
    c("log_wx_precip", "wx_wind_sc", "wx_humid", "is_roof")
  } else if (stat %in% c("disposals", "kicks", "clearances", "inside50s")) {
    c("log_wx_precip")
  } else {
    character(0)
  }
}

# Internal helper: normalize named lineup slot & position group columns for TOG model
.prepare_tog_covariates <- function(dt, tog_col, default_tog = 0.80, use_fine_slot = FALSE) {
  out <- data.table::data.table(
    r = as.numeric(dt[[tog_col]])
  )
  out[!is.finite(r), r := default_tog]
  out[, r := pmin(pmax(r, 0), 1)]

  gb <- if ("games_before" %in% names(dt)) as.integer(dt$games_before) else rep(5L, nrow(dt))
  gb[!is.finite(gb)] <- 5L

  l1 <- if ("tog_l1" %in% names(dt)) as.numeric(dt$tog_l1) else if ("tog_last1" %in% names(dt)) as.numeric(dt$tog_last1) else out$r
  l1[gb == 0L | !is.finite(l1)] <- out$r[gb == 0L | !is.finite(l1)]

  l3 <- if ("tog_l3" %in% names(dt)) as.numeric(dt$tog_l3) else if ("tog_last3_mean" %in% names(dt)) as.numeric(dt$tog_last3_mean) else out$r
  l3[gb == 0L | !is.finite(l3)] <- out$r[gb == 0L | !is.finite(l3)]

  l5 <- if ("tog_l5" %in% names(dt)) {
    as.numeric(dt$tog_l5)
  } else if ("tog_last5_mean" %in% names(dt)) {
    as.numeric(dt$tog_last5_mean)
  } else if ("tog_last5" %in% names(dt)) {
    ifelse(gb > 0L, as.numeric(dt$tog_last5) / pmin(gb, 5L), out$r)
  } else {
    l3
  }
  l5[gb == 0L | !is.finite(l5)] <- out$r[gb == 0L | !is.finite(l5)]

  if (isTRUE(use_fine_slot) && "lineup_position" %in% names(dt)) {
    slot_raw <- .map_fine_lineup_slot(dt$lineup_position)
    miss_s <- is.na(slot_raw)
    if (any(miss_s)) {
      fb <- if ("named_pos_group" %in% names(dt)) as.character(dt$named_pos_group) else rep("INT", nrow(dt))
      slot_raw[miss_s] <- fb[miss_s]
    }
  } else if ("named_pos_group" %in% names(dt)) {
    slot_raw <- as.character(dt$named_pos_group)
  } else if ("lineup_position" %in% names(dt)) {
    lp <- as.character(dt$lineup_position)
    slot_raw <- data.table::fcase(
      lp %in% "SUB", "SUB",
      lp %in% "INT", "BENCH",
      lp %in% "EMERG", "EMERG",
      default = if (exists(".map_position_group", mode = "function")) .map_position_group(lp) else "BENCH"
    )
  } else if ("pos_group" %in% names(dt)) {
    slot_raw <- as.character(dt$pos_group)
  } else if ("sr_pos_group" %in% names(dt)) {
    slot_raw <- as.character(dt$sr_pos_group)
  } else {
    slot_raw <- rep("BENCH", nrow(dt))
  }
  slot_raw[is.na(slot_raw) | !nzchar(slot_raw)] <- if (isTRUE(use_fine_slot)) "INT" else "BENCH"

  hb <- if ("hist_band" %in% names(dt)) {
    as.character(dt$hist_band)
  } else {
    data.table::fcase(gb == 0L, "0", gb <= 4L, "1-4", default = "5+")
  }
  hb[is.na(hb) | !nzchar(hb)] <- "5+"

  sr <- if ("short_rest" %in% names(dt)) {
    as.numeric(.safe_num_col(dt, "short_rest", 0) > 0)
  } else if ("team_days_rest" %in% names(dt)) {
    as.numeric(is.finite(as.numeric(dt$team_days_rest)) & as.numeric(dt$team_days_rest) <= 5)
  } else {
    rep(0, nrow(dt))
  }

  pr <- if ("player_return" %in% names(dt)) {
    as.numeric(.safe_num_col(dt, "player_return", 0) > 0)
  } else if ("days_since_last" %in% names(dt)) {
    as.numeric(is.finite(as.numeric(dt$days_since_last)) & as.numeric(dt$days_since_last) >= 21)
  } else {
    rep(0, nrow(dt))
  }

  out[, `:=`(
    tog_l1 = pmin(pmax(l1, 0), 1),
    tog_l3 = pmin(pmax(l3, 0), 1),
    tog_l5 = pmin(pmax(l5, 0), 1),
    slot = slot_raw,
    hist_band = hb,
    short_rest = sr,
    player_return = pr
  )]
  out
}


#' Compute strictly causal teammate-absence usage vacuum and specialist role proxies
#'
#' Builds strictly pre-match (\code{< match_date}) specialist usage shares
#' (rolling CBA%, kick-in share, ruck contest share, and recent role trends)
#' together with named-lineup teammate-absence usage redistribution ("usage
#' vacuum") features: when a primary ruckman or top ball-winning midfielder or
#' forward is absent from the named 23, the team's summed pre-match rating drops
#' relative to its causal prior baseline and remaining role-mates absorb usage.
#'
#' @param player_games Data.frame / data.table of historical or upcoming named
#'   player-games containing \code{match_id}, \code{match_date},
#'   \code{player_id}, and \code{team}. Optional columns used when available:
#'   \code{lineup_position}, \code{cond_tog_rating} / \code{sr_cond_tog_rating},
#'   \code{pos_group} / \code{sr_pos_group}, \code{<stat>_rating} /
#'   \code{sr_<stat>_rating}, \code{centre_bounce_attendances} (or \code{cba}),
#'   \code{kickins}, \code{ruck_contests}, and roof-adjusted weather columns.
#' @param stats Character vector of target stats for which team/group usage
#'   vacuum columns (\code{tm_vac_<stat>}, \code{grp_vac_<stat>}) are computed.
#' @param prior_window Integer rolling window of strictly prior team matches
#'   for computing each team's baseline named-lineup rating sum (default
#'   \code{10L}).
#'
#' @return A \code{data.table} copy of \code{player_games} augmented with
#'   strictly causal usage-vacuum and specialist-role features.
#' @export
compute_causal_usage_features <- function(player_games,
                                          stats = STAT_PRED_CORE_STATS,
                                          prior_window = 10L) {
  dt <- data.table::copy(data.table::as.data.table(player_games))
  req <- c("match_id", "match_date", "player_id", "team")
  miss <- setdiff(req, names(dt))
  if (length(miss) > 0L) {
    cli::cli_abort("{.arg player_games} missing required columns: {paste(miss, collapse = ', ')}.")
  }
  dt[, match_date := as.Date(substr(as.character(match_date), 1, 10))]
  n <- nrow(dt)

  # 1. Compact fine lineup slot indicators (100% known from team sheet)
  if ("lineup_position" %in% names(dt)) {
    lp <- as.character(dt$lineup_position)
    dt[, `:=`(
      fine_slot = .map_fine_lineup_slot(lp),
      is_onball = as.numeric(lp %in% c("C", "R", "RR")),
      is_wing   = as.numeric(lp %in% c("WL", "WR")),
      is_rk     = as.numeric(lp == "RK"),
      is_keyfwd = as.numeric(lp %in% c("FF", "CHF"))
    )]
  } else {
    dt[, `:=`(is_onball = 0, is_wing = 0, is_rk = 0, is_keyfwd = 0)]
  }

  # 2. Causal rolling specialist usage shares (CBA%, kick-in share, ruck contest share)
  cba_col <- intersect(c("centre_bounce_attendances", "cba"), names(dt))
  ki_col  <- intersect(c("kickins"), names(dt))
  rk_col  <- intersect(c("ruck_contests"), names(dt))

  sr_cba_col <- .resolve_torp_rating_col("centre_bounce_attendances", names(dt))
  sr_ki_col  <- .resolve_torp_rating_col("kickins", names(dt))
  sr_rk_col  <- .resolve_torp_rating_col("ruck_contests", names(dt))
  sr_ho_col  <- .resolve_torp_rating_col("hitouts", names(dt))

  dt[, `:=`(
    .sr_cba = if (!is.na(sr_cba_col)) pmax(.safe_num_col(dt, sr_cba_col, 0), 0) else 0,
    .sr_ki  = if (!is.na(sr_ki_col))  pmax(.safe_num_col(dt, sr_ki_col, 0), 0)  else 0,
    .sr_rk  = if (!is.na(sr_rk_col))  pmax(.safe_num_col(dt, sr_rk_col, 0), 0)  else 0,
    .sr_ho  = if (!is.na(sr_ho_col))  pmax(.safe_num_col(dt, sr_ho_col, 0), 0)  else 0
  )]
  dt[, `:=`(
    .sr_cba_proxy = pmin(pmax(.sr_cba / 25, 0), 1),
    .sr_ki_proxy  = pmin(pmax(.sr_ki / 9, 0), 1),
    .sr_rk_proxy  = pmin(pmax(.sr_rk / 75, 0), 1),
    log_sr_cba    = log1p(.sr_cba),
    log_sr_ki     = log1p(.sr_ki),
    log_sr_rk     = log1p(.sr_rk)
  )]

  data.table::setorder(dt, player_id, match_date, match_id)
  roll_prev_mean <- function(x, k) {
    data.table::shift(data.table::frollmean(x, k, align = "right", na.rm = TRUE, partial = TRUE), 1L)
  }

  if (length(cba_col) > 0L) {
    dt[, .tmp_cba := pmax(.safe_num_col(dt, cba_col[1L], 0), 0)]
    dt[, .tmp_tm_b := pmax(sum(.tmp_cba, na.rm = TRUE) / 4, 1), by = .(match_id, team)]
    dt[, .tmp_g_cba := pmin(pmax(.tmp_cba / .tmp_tm_b, 0), 1)]
    dt[, `:=`(
      cba_pct_l3 = roll_prev_mean(.tmp_g_cba, 3L),
      cba_pct_l5 = roll_prev_mean(.tmp_g_cba, 5L)
    ), by = player_id]
    dt[!is.finite(cba_pct_l3), cba_pct_l3 := .sr_cba_proxy]
    dt[!is.finite(cba_pct_l5), cba_pct_l5 := .sr_cba_proxy]
    dt[, c(".tmp_cba", ".tmp_tm_b", ".tmp_g_cba") := NULL]
  } else {
    dt[, `:=`(cba_pct_l3 = .sr_cba_proxy, cba_pct_l5 = .sr_cba_proxy)]
  }

  if (length(ki_col) > 0L) {
    dt[, .tmp_ki := pmax(.safe_num_col(dt, ki_col[1L], 0), 0)]
    dt[, .tmp_tm_ki := pmax(sum(.tmp_ki, na.rm = TRUE), 1), by = .(match_id, team)]
    dt[, .tmp_g_ki := pmin(pmax(.tmp_ki / .tmp_tm_ki, 0), 1)]
    dt[, `:=`(
      ki_sh_l3 = roll_prev_mean(.tmp_g_ki, 3L),
      ki_sh_l5 = roll_prev_mean(.tmp_g_ki, 5L)
    ), by = player_id]
    dt[!is.finite(ki_sh_l3), ki_sh_l3 := .sr_ki_proxy]
    dt[!is.finite(ki_sh_l5), ki_sh_l5 := .sr_ki_proxy]
    dt[, c(".tmp_ki", ".tmp_tm_ki", ".tmp_g_ki") := NULL]
  } else {
    dt[, `:=`(ki_sh_l3 = .sr_ki_proxy, ki_sh_l5 = .sr_ki_proxy)]
  }

  if (length(rk_col) > 0L) {
    dt[, .tmp_rk := pmax(.safe_num_col(dt, rk_col[1L], 0), 0)]
    dt[, .tmp_tm_rk := pmax(sum(.tmp_rk, na.rm = TRUE), 1), by = .(match_id, team)]
    dt[, .tmp_g_rk := pmin(pmax(.tmp_rk / .tmp_tm_rk, 0), 1)]
    dt[, `:=`(
      rk_sh_l3 = roll_prev_mean(.tmp_g_rk, 3L),
      rk_sh_l5 = roll_prev_mean(.tmp_g_rk, 5L)
    ), by = player_id]
    dt[!is.finite(rk_sh_l3), rk_sh_l3 := .sr_rk_proxy]
    dt[!is.finite(rk_sh_l5), rk_sh_l5 := .sr_rk_proxy]
    dt[, c(".tmp_rk", ".tmp_tm_rk", ".tmp_g_rk") := NULL]
  } else {
    dt[, `:=`(rk_sh_l3 = .sr_rk_proxy, rk_sh_l5 = .sr_rk_proxy)]
  }

  dt[, `:=`(
    cba_trend = cba_pct_l3 - .sr_cba_proxy,
    ki_trend  = ki_sh_l3 - .sr_ki_proxy,
    rk_trend  = rk_sh_l3 - .sr_rk_proxy
  )]

  # 3. Teammate-Absence Usage Redistribution ("Usage Vacuum")
  tog_col <- .resolve_torp_cond_tog_col(names(dt))
  base_tog <- if (!is.na(tog_col)) pmin(pmax(.safe_num_col(dt, tog_col, 0.80), 0.10), 0.98) else rep(0.80, n)
  if ("lineup_position" %in% names(dt)) {
    lp <- as.character(dt$lineup_position)
    base_tog[!is.na(lp) & lp == "SUB"] <- STAT_PRED_SUB_TOG
    base_tog[!is.na(lp) & lp == "EMERG"] <- 0
  }
  dt[, .pre_et := base_tog]

  # Exclude EMERG players from teammate usage sums
  dt[, `:=`(
    .p_ho  = .sr_ho * .pre_et,
    .p_rk  = .sr_rk * .pre_et,
    .p_cba = .sr_cba * .pre_et,
    .p_ki  = .sr_ki * .pre_et
  )]
  dt[, `:=`(
    .tm_ho  = sum(.p_ho),
    .tm_rk  = sum(.p_rk),
    .tm_cba = sum(.p_cba),
    .tm_ki  = sum(.p_ki),
    .tm_max_rk = max(.p_rk)
  ), by = .(match_id, team)]

  dt[, `:=`(
    log_other_ho = log(pmax(.tm_ho - .p_ho, 0) + 2),
    log_other_rk = log(pmax(.tm_rk - .p_rk, 0) + 5),
    log_other_ki = log(pmax(.tm_ki - .p_ki, 0) + 1),
    is_top_ruck  = as.numeric(.p_rk >= .tm_max_rk - 1e-6 & .p_rk > 5),
    rk_sh_named  = data.table::fifelse(.tm_rk > 1, .p_rk / .tm_rk, 0),
    solo_ruck    = as.numeric((.sr_rk >= 10 | is_rk == 1) & pmax(.tm_ho - .p_ho, 0) < 6)
  )]

  # Broad role group for position-group vacuum
  pos_src <- if ("sr_pos_group" %in% names(dt)) {
    as.character(dt$sr_pos_group)
  } else if ("pos_group" %in% names(dt)) {
    as.character(dt$pos_group)
  } else {
    rep("MEDIUM_FORWARD", n)
  }
  dt[, .role_grp := data.table::fcase(
    pos_src == "RUCK", "RUCK",
    pos_src == "MIDFIELDER", "MID",
    pos_src %in% c("KEY_FORWARD", "MEDIUM_FORWARD"), "FWD",
    default = "DEF"
  )]

  # Per-stat team and role-group rating sums
  rated_stats <- character(0)
  for (st in stats) {
    rc <- .resolve_torp_rating_col(st, names(dt))
    if (!is.na(rc)) {
      rated_stats <- c(rated_stats, st)
      r_v <- pmax(.safe_num_col(dt, rc, 0), 0) * dt$.pre_et
      dt[, .tmp_e := r_v]
      dt[, (paste0(".tm_sum_", st)) := sum(.tmp_e), by = .(match_id, team)]
      dt[, (paste0(".grp_sum_", st)) := sum(.tmp_e), by = .(match_id, team, .role_grp)]
      dt[, .tmp_e := NULL]
    }
  }

  # Causal prior rolling baseline (strictly prior prior_window matches) per team
  tm_cols <- c(".tm_cba", if (length(rated_stats) > 0L) paste0(".tm_sum_", rated_stats) else character(0))
  tm_tbl <- unique(dt[, c("match_id", "match_date", "team", tm_cols), with = FALSE])
  data.table::setorder(tm_tbl, team, match_date, match_id)
  for (col in tm_cols) {
    tm_tbl[, (paste0(".pr", col)) := data.table::shift(
      data.table::frollmean(get(col), prior_window, align = "right", partial = TRUE), 1L
    ), by = team]
  }
  dt <- merge(dt, tm_tbl[, c("match_id", "team", paste0(".pr", tm_cols)), with = FALSE],
              by = c("match_id", "team"), all.x = TRUE, sort = FALSE)

  dt[, vac_cba := data.table::fifelse(
    is.finite(.pr.tm_cba) & .pr.tm_cba > 0,
    log((.pr.tm_cba + 15) / (.tm_cba + 15)), 0
  )]

  if (length(rated_stats) > 0L) {
    grp_cols <- paste0(".grp_sum_", rated_stats)
    grp_tbl <- unique(dt[, c("match_id", "match_date", "team", ".role_grp", grp_cols), with = FALSE])
    data.table::setorder(grp_tbl, team, .role_grp, match_date, match_id)
    for (col in grp_cols) {
      grp_tbl[, (paste0(".pr", col)) := data.table::shift(
        data.table::frollmean(get(col), prior_window, align = "right", partial = TRUE), 1L
      ), by = .(team, .role_grp)]
    }
    dt <- merge(dt, grp_tbl[, c("match_id", "team", ".role_grp", paste0(".pr", grp_cols)), with = FALSE],
                by = c("match_id", "team", ".role_grp"), all.x = TRUE, sort = FALSE)

    for (st in rated_stats) {
      ts  <- dt[[paste0(".tm_sum_", st)]]
      pts <- dt[[paste0(".pr.tm_sum_", st)]]
      gs  <- dt[[paste0(".grp_sum_", st)]]
      pgs <- dt[[paste0(".pr.grp_sum_", st)]]
      c_tm <- max(stats::median(ts[ts > 0], na.rm = TRUE) * 0.15, 1)
      c_gp <- max(stats::median(gs[gs > 0], na.rm = TRUE) * 0.25, 0.5)
      if (!is.finite(c_tm)) c_tm <- 1
      if (!is.finite(c_gp)) c_gp <- 0.5
      dt[, (paste0("tm_vac_", st)) := data.table::fifelse(
        is.finite(pts) & pts > 0, log((pts + c_tm) / (ts + c_tm)), 0
      )]
      dt[, (paste0("grp_vac_", st)) := data.table::fifelse(
        is.finite(pgs) & pgs > 0, log((pgs + c_gp) / (gs + c_gp)), 0
      )]
    }
  }

  # 4. Roof-adjusted causal weather features
  wx <- .extract_causal_weather(dt)
  dt[, `:=`(log_wx_precip = wx$log_wx_precip, wx_wind_sc = wx$wx_wind_sc)]

  # Drop internal temp columns
  tmp_drop <- grep("^\\.", names(dt), value = TRUE)
  if (length(tmp_drop) > 0L) dt[, (tmp_drop) := NULL]

  data.table::setorder(dt, match_date, match_id, player_id)
  dt[]
}


#' Compute strictly causal pre-match matchup and venue features for AFL stat forecasting
#'
#' Builds strictly pre-match (\code{< match_date}) opponent-conceded ratios,
#' empirical-Bayes shrunk venue factors, recent player TOG/form history, rest
#' indicators, teammate-absence usage vacuum, specialist usage proxies (CBA%,
#' kick-in share, ruck contest share), and roof-adjusted causal weather features
#' from historical player-game rows. Zero future or same-match information
#' enters any feature.
#'
#' @param player_games Data.frame / data.table of historical player-games with
#'   \code{match_id}, \code{match_date}, \code{player_id}, \code{team},
#'   \code{opp}, \code{tog} (or \code{time_on_ground_percentage}), and target
#'   stat columns.
#' @param stats Character vector of target stats. Defaults to
#'   \code{STAT_PRED_CORE_STATS} intersected with columns present in
#'   \code{player_games}.
#' @param opp_window Integer rolling window of prior team matches for opponent
#'   conceded ratios (default \code{10L}).
#' @param venue_prior_n Numeric empirical-Bayes prior pseudo-team-games for
#'   shrinking venue stat ratios toward 1.0 (default \code{40}).
#' @param include_usage Logical. Also compute teammate-absence usage vacuum,
#'   specialist usage shares, and roof-adjusted weather via
#'   \code{\link{compute_causal_usage_features}} (default \code{TRUE}).
#'
#' @return A \code{data.table} copy of \code{player_games} augmented with
#'   strictly causal matchup, venue, form, usage-vacuum, and specialist features.
#' @export
compute_causal_stat_matchup_features <- function(player_games,
                                                 stats = STAT_PRED_CORE_STATS,
                                                 opp_window = 10L,
                                                 venue_prior_n = STAT_PRED_VENUE_PRIOR_N,
                                                 include_usage = TRUE) {
  dt <- data.table::copy(data.table::as.data.table(player_games))
  req <- c("match_id", "match_date", "player_id", "team", "opp")
  miss <- setdiff(req, names(dt))
  if (length(miss) > 0L) {
    cli::cli_abort("{.arg player_games} missing required columns: {paste(miss, collapse = ', ')}.")
  }
  dt[, match_date := as.Date(substr(as.character(match_date), 1, 10))]
  if (!"tog" %in% names(dt)) {
    if ("time_on_ground_percentage" %in% names(dt)) {
      dt[, tog := as.numeric(time_on_ground_percentage) / 100]
    } else {
      cli::cli_abort("{.arg player_games} must contain {.field tog} or {.field time_on_ground_percentage}.")
    }
  }
  stats_use <- intersect(stats, names(dt))
  if (length(stats_use) == 0L) {
    cli::cli_abort("None of {.arg stats} were found in {.arg player_games}.")
  }

  data.table::setorder(dt, player_id, match_date, match_id)
  roll_prev_sum <- function(x, k) {
    data.table::shift(data.table::frollsum(x, k, align = "right", na.rm = TRUE, partial = TRUE), 1L)
  }

  if (!"games_before" %in% names(dt)) {
    dt[, games_before := seq_len(.N) - 1L, by = player_id]
  }
  if (!"days_since_last" %in% names(dt)) {
    dt[, days_since_last := as.numeric(match_date - data.table::shift(match_date)), by = player_id]
  }
  dt[, player_return := as.integer(!is.na(days_since_last) & days_since_last >= 21)]
  dt[, hist_band := data.table::fcase(games_before == 0L, "0", games_before <= 4L, "1-4", default = "5+")]

  if (!"tog_l1" %in% names(dt)) {
    dt[, tog_l1 := data.table::shift(tog, 1L), by = player_id]
  }
  if (!"tog_l3" %in% names(dt)) {
    dt[, tog_l3 := roll_prev_sum(tog, 3L) / pmin(games_before, 3L), by = player_id]
    dt[games_before == 0L, tog_l3 := NA_real_]
  }
  if (!"tog_l5" %in% names(dt)) {
    dt[, tog_l5 := roll_prev_sum(tog, 5L) / pmin(games_before, 5L), by = player_id]
    dt[games_before == 0L, tog_l5 := NA_real_]
  }
  t5_sum <- dt[, roll_prev_sum(tog, 5L), by = player_id]$V1
  for (s in stats_use) {
    l5_col <- paste0(s, "_last5")
    if (!l5_col %in% names(dt)) {
      s5_sum <- dt[, roll_prev_sum(as.numeric(get(s)), 5L), by = player_id]$V1
      dt[, (l5_col) := ifelse(is.finite(t5_sum) & t5_sum > 0, s5_sum / t5_sum, NA_real_)]
    }
  }

  # Team rest days
  if (!"team_days_rest" %in% names(dt)) {
    td <- unique(dt[, .(match_id, team, match_date)])
    data.table::setorder(td, team, match_date, match_id)
    td[, team_days_rest := as.numeric(match_date - data.table::shift(match_date)), by = team]
    dt <- merge(dt, td[, .(match_id, team, team_days_rest)], by = c("match_id", "team"), all.x = TRUE, sort = FALSE)
  }
  dt[, short_rest := as.integer(!is.na(team_days_rest) & team_days_rest <= 5)]

  # Team-match aggregates strictly < match_date for opponent-conceded and venue factors
  tm <- dt[, c(list(
    match_date = match_date[1],
    venue_name = if ("venue_name" %in% names(dt)) venue_name[1] else NA_character_
  ), lapply(.SD, function(x) sum(as.numeric(x), na.rm = TRUE))),
  by = .(match_id, team, opp), .SDcols = stats_use]

  data.table::setorder(tm, match_date, match_id, team)
  lg_d <- tm[, c(list(n_tm = .N), lapply(.SD, sum)), by = match_date, .SDcols = stats_use][order(match_date)]
  lg_d[, cum_n := data.table::shift(cumsum(n_tm), 1L, fill = 0L)]
  for (s in stats_use) {
    lg_d[, (paste0("lg_", s)) := data.table::fifelse(
      cum_n > 0L, data.table::shift(cumsum(get(s)), 1L, fill = 0) / cum_n, NA_real_
    )]
  }
  tm <- merge(tm, lg_d[, c("match_date", paste0("lg_", stats_use)), with = FALSE], by = "match_date", all.x = TRUE)

  # Opponent conceded rolling mean (strictly prior opp_window matches)
  conc <- tm[, c("match_id", "match_date", "opp", stats_use), with = FALSE]
  data.table::setorder(conc, opp, match_date, match_id)
  for (s in stats_use) {
    conc[, (paste0("conc_", s)) := data.table::shift(
      data.table::frollmean(get(s), opp_window, align = "right", partial = TRUE), 1L
    ), by = opp]
  }
  tm <- merge(tm, conc[, c("match_id", "opp", paste0("conc_", stats_use)), with = FALSE],
              by = c("match_id", "opp"), all.x = TRUE)

  # Causal shrunk venue factors
  has_venue <- "venue_name" %in% names(tm) && any(!is.na(tm$venue_name))
  if (has_venue) {
    vd <- tm[, c(list(vn = .N), lapply(.SD, sum)), by = .(venue_name, match_date), .SDcols = stats_use][order(venue_name, match_date)]
    vd[, v_cum_n := data.table::shift(cumsum(vn), 1L, fill = 0L), by = venue_name]
    for (s in stats_use) {
      vd[, (paste0("v_sum_", s)) := data.table::shift(cumsum(get(s)), 1L, fill = 0), by = venue_name]
    }
    tm <- merge(tm, vd[, c("venue_name", "match_date", "v_cum_n", paste0("v_sum_", stats_use)), with = FALSE],
                by = c("venue_name", "match_date"), all.x = TRUE)
  }

  for (s in stats_use) {
    lgs <- tm[[paste0("lg_", s)]]
    cs <- tm[[paste0("conc_", s)]]
    rat_opp <- data.table::fifelse(is.finite(lgs) & lgs > 0 & is.finite(cs) & cs > 0, cs / lgs, 1.0)
    tm[, (paste0("log_opp_", s)) := log(pmin(pmax(rat_opp, 0.5), 2.0))]

    if (has_venue) {
      vsum <- tm[[paste0("v_sum_", s)]]
      vn <- tm$v_cum_n
      rat_v <- data.table::fifelse(is.finite(lgs) & lgs > 0 & is.finite(vsum) & is.finite(vn),
                                   (vsum + venue_prior_n * lgs) / ((vn + venue_prior_n) * lgs), 1.0)
      tm[, (paste0("log_venue_", s)) := log(pmin(pmax(rat_v, 0.5), 2.0))]
    } else {
      tm[, (paste0("log_venue_", s)) := 0]
    }
  }

  add_cols <- c(paste0("log_opp_", stats_use), paste0("log_venue_", stats_use))
  drop_existing <- intersect(add_cols, names(dt))
  if (length(drop_existing) > 0L) dt[, (drop_existing) := NULL]
  dt <- merge(dt, tm[, c("match_id", "team", add_cols), with = FALSE],
              by = c("match_id", "team"), all.x = TRUE, sort = FALSE)

  if (isTRUE(include_usage)) {
    dt <- compute_causal_usage_features(dt, stats = stats_use, prior_window = opp_window)
  }

  data.table::setorder(dt, match_date, match_id, player_id)
  dt[]
}


#' Fit a strictly causal two-part AFL expected time-on-ground (TOG%) model
#'
#' Models conditional time on ground (given the player plays) as a two-part
#' mixture:
#' \enumerate{
#'   \item \strong{Early-exit probability} (\code{tog < exit_threshold}, e.g.
#'     injury, concussion, or tactical sub-off): binomial logistic regression on
#'     named lineup slot, experience band, and return-from-layoff.
#'   \item \strong{Normal-game TOG%}: linear model on \code{cond_tog_rating},
#'     recent TOG (last 1/3/5 games), named lineup slot, experience band, short
#'     rest, and return-from-layoff.
#'   \item \strong{Named substitute}: empirical mean TOG for named \code{SUB}
#'     appearances in the training window (fallback \code{STAT_PRED_SUB_TOG}).
#' }
#'
#' @param player_games Data.frame / data.table of historical played player-games.
#' @param train_cutoff Optional Date (or \code{"YYYY-MM-DD"}). Strictly filters
#'   training rows to \code{match_date < train_cutoff}.
#' @param exit_threshold Numeric TOG cutoff defining early exits (default
#'   \code{0.50}).
#' @param default_tog Fallback conditional TOG when \code{cond_tog_rating} is
#'   missing (default \code{0.80}).
#' @param use_fine_slot Logical or \code{NULL}. If \code{TRUE} (or \code{NULL}
#'   when rich AFL lineup positions like \code{RK}, \code{C}, \code{WL},
#'   \code{FF} are present), maps \code{lineup_position} to 11 symmetric fine
#'   slots.
#'
#' @return An S3 object of class \code{torp_tog_model}.
#' @seealso \code{\link{predict_expected_tog}}, \code{\link{fit_stat_projection_model}}
#' @export
fit_expected_tog_model <- function(player_games,
                                   train_cutoff = NULL,
                                   exit_threshold = 0.50,
                                   default_tog = 0.80,
                                   use_fine_slot = NULL) {
  dt <- data.table::copy(data.table::as.data.table(player_games))
  if (!is.null(train_cutoff)) {
    if (!"match_date" %in% names(dt)) {
      cli::cli_abort("{.arg player_games} must contain {.field match_date} when {.arg train_cutoff} is set.")
    }
    dt[, .md := as.Date(substr(as.character(match_date), 1, 10))]
    dt <- dt[!is.na(.md) & .md < as.Date(train_cutoff)]
    dt[, .md := NULL]
  }
  if (!"tog" %in% names(dt)) {
    if ("time_on_ground_percentage" %in% names(dt)) {
      dt[, tog := as.numeric(time_on_ground_percentage) / 100]
    } else {
      cli::cli_abort("{.arg player_games} must contain {.field tog} or {.field time_on_ground_percentage}.")
    }
  }
  dt <- dt[is.finite(tog) & tog > 0 & tog <= 1]
  # Guard against cold-start unrated rows (e.g. 2021 R1 where disposals_rating == 0)
  disp_col <- .resolve_torp_rating_col("disposals", names(dt))
  if (!is.na(disp_col)) {
    dr <- as.numeric(dt[[disp_col]])
    if (any(is.finite(dr) & dr > 0)) {
      dt <- dt[is.finite(dr) & dr > 0]
    }
  }
  if (nrow(dt) < 30L) {
    cli::cli_abort("Need at least 30 valid played rows to fit {.fn fit_expected_tog_model}.")
  }
  tog_col <- .resolve_torp_cond_tog_col(names(dt))
  if (is.na(tog_col)) {
    cli::cli_abort("{.arg player_games} must contain {.field cond_tog_rating} (or {.field sr_cond_tog_rating}).")
  }

  fine_flag <- if (is.null(use_fine_slot)) .has_fine_lineup_slots(dt) else isTRUE(use_fine_slot)
  covs <- .prepare_tog_covariates(dt, tog_col, default_tog = default_tog, use_fine_slot = fine_flag)
  covs[, tog := dt$tog]

  is_sub <- covs$slot == "SUB"
  sub_mean <- if (sum(is_sub) >= 10L) mean(covs$tog[is_sub]) else STAT_PRED_SUB_TOG

  tr_ns <- covs[!is_sub]
  if (nrow(tr_ns) < 20L) {
    cli::cli_abort("Need at least 20 non-sub played rows to fit {.fn fit_expected_tog_model}.")
  }
  tr_ns[, slot_f := factor(slot)]
  slot_levels <- levels(tr_ns$slot_f)
  slot_fallback <- if ("INT" %in% slot_levels) {
    "INT"
  } else if ("BENCH" %in% slot_levels) {
    "BENCH"
  } else {
    slot_levels[which.max(tabulate(tr_ns$slot_f))]
  }

  hb_levels <- unique(tr_ns$hist_band)
  use_hb <- length(hb_levels) >= 2L
  if (use_hb) tr_ns[, hb_f := factor(hist_band, levels = hb_levels)]

  tr_ns[, exit := as.integer(tog < exit_threshold)]
  use_slot <- length(slot_levels) >= 2L
  use_pr_ex <- stats::sd(tr_ns$player_return) > 1e-9

  ex_terms <- c(
    if (use_slot) "slot_f",
    if (use_hb) "hb_f",
    if (use_pr_ex) "player_return"
  )
  if (length(ex_terms) == 0L) ex_terms <- "1"

  tr_ok <- tr_ns[exit == 0L]
  has_exits <- sum(tr_ns$exit == 1L) >= 5L && nrow(tr_ok) >= 20L
  if (has_exits) {
    g_exit <- suppressWarnings(stats::glm(
      stats::as.formula(paste("exit ~", paste(ex_terms, collapse = " + "))),
      family = stats::binomial(), data = tr_ns
    ))
    mu_exit <- mean(tr_ns$tog[tr_ns$exit == 1L])
    ok_data <- tr_ok
  } else {
    g_exit <- NULL
    mu_exit <- 0.30
    ok_data <- tr_ns
  }

  ok_terms <- c("r")
  if (stats::sd(ok_data$tog_l1) > 1e-9 && stats::cor(ok_data$tog_l1, ok_data$r) < 0.9999) ok_terms <- c(ok_terms, "tog_l1")
  if (stats::sd(ok_data$tog_l3) > 1e-9 && stats::cor(ok_data$tog_l3, ok_data$r) < 0.9999) ok_terms <- c(ok_terms, "tog_l3")
  if (stats::sd(ok_data$tog_l5) > 1e-9 && stats::cor(ok_data$tog_l5, ok_data$r) < 0.9999) ok_terms <- c(ok_terms, "tog_l5")
  if (use_slot && data.table::uniqueN(ok_data$slot_f) >= 2L) ok_terms <- c(ok_terms, "slot_f")
  if (use_hb && data.table::uniqueN(ok_data$hb_f) >= 2L) ok_terms <- c(ok_terms, "hb_f")
  if (stats::sd(ok_data$short_rest) > 1e-9) ok_terms <- c(ok_terms, "short_rest")
  if (stats::sd(ok_data$player_return) > 1e-9) ok_terms <- c(ok_terms, "player_return")

  m_ok <- stats::lm(
    stats::as.formula(paste("tog ~", paste(ok_terms, collapse = " + "))),
    data = ok_data
  )

  structure(
    list(
      g_exit = if (!is.null(g_exit)) .trim_stat_fit(g_exit) else NULL,
      m_ok = .trim_stat_fit(m_ok),
      mu_exit = mu_exit,
      sub_mean = sub_mean,
      exit_threshold = exit_threshold,
      slot_levels = slot_levels,
      slot_fallback = slot_fallback,
      hb_levels = hb_levels,
      use_hb = use_hb,
      use_fine_slot = fine_flag,
      default_tog = default_tog,
      train_cutoff = if (!is.null(train_cutoff)) as.Date(train_cutoff) else NULL,
      n_train = nrow(dt)
    ),
    class = c("torp_tog_model", "list")
  )
}


#' Predict conditional expected TOG% from a fitted \code{torp_tog_model}
#'
#' @param tog_model Object of class \code{torp_tog_model} from
#'   \code{\link{fit_expected_tog_model}}.
#' @param newdata Data.frame / data.table containing \code{cond_tog_rating} (or
#'   \code{sr_cond_tog_rating}) and optional lineup/recent-TOG covariates.
#' @param sub_tog Optional override for named \code{SUB} TOG; defaults to the
#'   fitted \code{tog_model$sub_mean}.
#' @param default_tog Fallback TOG when \code{cond_tog_rating} is \code{NA}.
#' @param normalize_team_tog Logical. When \code{TRUE} and \code{newdata} has
#'   \code{match_id} and \code{team} with at least 20 named non-emergency
#'   players per team-match, rescales team TOG predictions (capped at 0.99) to
#'   conserve the physical 18.0 on-field AFL players (handles rule changes such
#'   as 5-interchange / no-sub automatically). Default \code{FALSE}.
#' @param return_components Logical. If \code{TRUE}, returns a list containing
#'   \code{exp_tog}, \code{p_exit}, \code{mu_ok}, \code{mu_exit}, and
#'   \code{is_sub} for downstream 2-part count distribution calibration.
#'
#' @return Numeric vector of predicted expected TOG fractions in \code{[0, 1]}
#'   (or a named list when \code{return_components = TRUE}).
#' @export
predict_expected_tog <- function(tog_model,
                                 newdata,
                                 sub_tog = NULL,
                                 default_tog = NULL,
                                 normalize_team_tog = FALSE,
                                 return_components = FALSE) {
  if (!inherits(tog_model, "torp_tog_model")) {
    cli::cli_abort("{.arg tog_model} must be a {.cls torp_tog_model} from {.fn fit_expected_tog_model}.")
  }
  dt <- data.table::as.data.table(newdata)
  tog_col <- .resolve_torp_cond_tog_col(names(dt))
  if (is.na(tog_col)) {
    cli::cli_abort("{.arg newdata} must contain {.field cond_tog_rating} (or {.field sr_cond_tog_rating}).")
  }
  dtog <- if (!is.null(default_tog)) default_tog else tog_model$default_tog
  covs <- .prepare_tog_covariates(
    dt, tog_col, default_tog = dtog,
    use_fine_slot = isTRUE(tog_model$use_fine_slot)
  )

  is_emerg <- covs$slot == "EMERG"
  is_sub <- covs$slot == "SUB"
  if ("lineup_position" %in% names(dt)) {
    lp <- as.character(dt$lineup_position)
    is_emerg <- is_emerg | (!is.na(lp) & lp == "EMERG")
    is_sub <- is_sub | (!is.na(lp) & lp == "SUB")
  }

  slot_chr <- ifelse(covs$slot %in% tog_model$slot_levels, covs$slot, tog_model$slot_fallback)
  covs[, slot_f := factor(slot_chr, levels = tog_model$slot_levels)]
  if (isTRUE(tog_model$use_hb)) {
    hb_chr <- ifelse(covs$hist_band %in% tog_model$hb_levels, covs$hist_band, tog_model$hb_levels[1L])
    covs[, hb_f := factor(hb_chr, levels = tog_model$hb_levels)]
  }

  mu_ok <- suppressWarnings(as.numeric(stats::predict(tog_model$m_ok, newdata = covs)))
  mu_ok[!is.finite(mu_ok)] <- covs$r[!is.finite(mu_ok)]
  mu_ok <- pmin(pmax(mu_ok, if (!is.null(tog_model$g_exit)) tog_model$exit_threshold else 0.10), 0.98)

  if (!is.null(tog_model$g_exit)) {
    p_ex <- suppressWarnings(as.numeric(stats::predict(tog_model$g_exit, newdata = covs, type = "response")))
    p_ex[!is.finite(p_ex)] <- 0
    p_ex <- pmin(pmax(p_ex, 0), 0.50)
    pred <- p_ex * tog_model$mu_exit + (1 - p_ex) * mu_ok
  } else {
    p_ex <- rep(0, nrow(covs))
    pred <- mu_ok
  }
  pred <- pmin(pmax(pred, 0.10), 0.98)

  st_use <- if (!is.null(sub_tog)) sub_tog else tog_model$sub_mean
  pred[is_sub] <- st_use
  pred[is_emerg] <- 0
  p_ex[is_sub | is_emerg] <- 0

  if (isTRUE(normalize_team_tog)) {
    pred_norm <- .normalize_team_tog_vec(pred, dt)
    scale_fac <- ifelse(pred > 1e-6, pred_norm / pred, 1.0)
    mu_ok <- pmin(pmax(mu_ok * scale_fac, 0.10), 0.99)
    pred <- pred_norm
  }

  if (isTRUE(return_components)) {
    return(list(
      exp_tog = pred,
      p_exit = p_ex,
      mu_ok = mu_ok,
      mu_exit = rep(tog_model$mu_exit, length(pred)),
      is_sub = is_sub,
      is_emerg = is_emerg
    ))
  }
  pred
}


# Internal helper: build design table for one AFL stat Poisson offset GLM
.build_torp_stat_design <- function(dt, stat, rcol, exp_tog, pos_levels = NULL,
                                    slot_levels = NULL, hb_levels = NULL) {
  n <- nrow(dt)
  rate <- pmax(.safe_num_col(dt, rcol, 0), 0)
  et <- pmin(pmax(as.numeric(exp_tog), 0), 1)
  et[!is.finite(et)] <- 0.80

  # Opponent conceded ratio (accepts log_opp_<stat> OR opp_conc_ratio_<stat>)
  log_opp <- if (paste0("log_opp_", stat) %in% names(dt)) {
    .safe_num_col(dt, paste0("log_opp_", stat), 0)
  } else if (paste0("opp_conc_ratio_", stat) %in% names(dt)) {
    oc <- .safe_num_col(dt, paste0("opp_conc_ratio_", stat), 1)
    log(pmin(pmax(ifelse(oc > 0, oc, 1), 0.5), 2.0))
  } else {
    rep(0, n)
  }

  # Venue factor (accepts log_venue_<stat>)
  log_ven <- if (paste0("log_venue_", stat) %in% names(dt)) {
    .safe_num_col(dt, paste0("log_venue_", stat), 0)
  } else {
    rep(0, n)
  }

  home <- .safe_num_col(dt, "home", 0.5)
  pred_margin <- if ("pred_margin" %in% names(dt)) {
    .safe_num_col(dt, "pred_margin", 0) / 20
  } else if ("epr_diff" %in% names(dt)) {
    .safe_num_col(dt, "epr_diff", 0) / 10
  } else {
    rep(0, n)
  }
  log_pred_score <- .safe_num_col(dt, "log_pred_score", 0)

  pred_total <- if ("pred_total" %in% names(dt)) {
    (.safe_num_col(dt, "pred_total", 165) - 165) / 20
  } else if ("mkt_total" %in% names(dt)) {
    (.safe_num_col(dt, "mkt_total", 165) - 165) / 20
  } else {
    rep(0, n)
  }

  # Recent form log ratio (strictly causal last-5 vs rating)
  gb <- if ("games_before" %in% names(dt)) as.integer(.safe_num_col(dt, "games_before", 5)) else rep(5L, n)
  l5_col <- paste0(stat, "_last5")
  form_diff <- if (l5_col %in% names(dt)) {
    l5 <- as.numeric(dt[[l5_col]])
    ifelse(gb >= 3L & is.finite(l5) & l5 >= 0,
           log((l5 + 0.5 * pmax(rate, 0.1) + 0.2) / (1.5 * pmax(rate, 0.1) + 0.2)),
           0)
  } else {
    rep(0, n)
  }

  pos_chr <- if ("sr_pos_group" %in% names(dt)) {
    as.character(dt$sr_pos_group)
  } else if ("pos_group" %in% names(dt)) {
    as.character(dt$pos_group)
  } else {
    rep("MEDIUM_FORWARD", n)
  }
  pos_chr[is.na(pos_chr) | !nzchar(pos_chr)] <- "MEDIUM_FORWARD"

  slot_chr <- if ("named_pos_group" %in% names(dt)) {
    as.character(dt$named_pos_group)
  } else if ("lineup_position" %in% names(dt)) {
    lp <- as.character(dt$lineup_position)
    data.table::fcase(
      lp %in% "SUB", "SUB",
      lp %in% "INT", "BENCH",
      default = if (exists(".map_position_group", mode = "function")) .map_position_group(lp) else pos_chr
    )
  } else {
    pos_chr
  }
  slot_chr[is.na(slot_chr) | !nzchar(slot_chr)] <- "BENCH"

  hb_chr <- if ("hist_band" %in% names(dt)) {
    as.character(dt$hist_band)
  } else {
    data.table::fcase(gb == 0L, "0", gb <= 4L, "1-4", default = "5+")
  }
  hb_chr[is.na(hb_chr) | !nzchar(hb_chr)] <- "5+"

  if (!is.null(pos_levels)) pos_chr[!pos_chr %in% pos_levels] <- pos_levels[1L]
  if (!is.null(slot_levels)) slot_chr[!slot_chr %in% slot_levels] <- if ("BENCH" %in% slot_levels) "BENCH" else slot_levels[1L]
  if (!is.null(hb_levels)) hb_chr[!hb_chr %in% hb_levels] <- hb_levels[1L]

  # Phase 2 causal features (gracefully default to 0 if not supplied in dt)
  wx <- .extract_causal_weather(dt)
  lp_vec <- if ("lineup_position" %in% names(dt)) as.character(dt$lineup_position) else rep(NA_character_, n)

  out <- data.table::data.table(
    off = log(pmax(rate * et, 0.01)),
    log_opp = log_opp,
    home = home,
    log_ven = log_ven,
    pred_margin = pred_margin,
    log_pred_score = log_pred_score,
    log_rate = log(pmax(rate, 0.05)),
    form_diff = form_diff,
    pos = if (!is.null(pos_levels)) factor(pos_chr, levels = pos_levels) else factor(pos_chr),
    slot = if (!is.null(slot_levels)) factor(slot_chr, levels = slot_levels) else factor(slot_chr),
    hist = if (!is.null(hb_levels)) factor(hb_chr, levels = hb_levels) else factor(hb_chr),
    # Fine slot compact indicators
    is_onball = if ("is_onball" %in% names(dt)) .safe_num_col(dt, "is_onball", 0) else as.numeric(lp_vec %in% c("C", "R", "RR")),
    is_wing   = if ("is_wing" %in% names(dt))   .safe_num_col(dt, "is_wing", 0)   else as.numeric(lp_vec %in% c("WL", "WR")),
    is_rk     = if ("is_rk" %in% names(dt))     .safe_num_col(dt, "is_rk", 0)     else as.numeric(lp_vec == "RK"),
    is_keyfwd = if ("is_keyfwd" %in% names(dt)) .safe_num_col(dt, "is_keyfwd", 0) else as.numeric(lp_vec %in% c("FF", "CHF")),
    # Specialist role & usage proxies
    cba_pct_l5 = .safe_num_col(dt, "cba_pct_l5", 0),
    cba_trend  = .safe_num_col(dt, "cba_trend", 0),
    log_sr_cba = if ("log_sr_cba" %in% names(dt)) .safe_num_col(dt, "log_sr_cba", 0) else log1p(pmax(.safe_num_col(dt, .resolve_torp_rating_col("centre_bounce_attendances", names(dt)), 0), 0)),
    ki_sh_l5   = .safe_num_col(dt, "ki_sh_l5", 0),
    ki_trend   = .safe_num_col(dt, "ki_trend", 0),
    rk_sh_l5   = .safe_num_col(dt, "rk_sh_l5", 0),
    # Teammate-absence usage vacuum
    tm_vac       = .safe_num_col(dt, paste0("tm_vac_", stat), 0),
    grp_vac      = .safe_num_col(dt, paste0("grp_vac_", stat), 0),
    vac_cba      = .safe_num_col(dt, "vac_cba", 0),
    log_other_ho = .safe_num_col(dt, "log_other_ho", 0),
    log_other_rk = .safe_num_col(dt, "log_other_rk", 0),
    log_other_ki = .safe_num_col(dt, "log_other_ki", 0),
    is_top_ruck  = .safe_num_col(dt, "is_top_ruck", 0),
    rk_sh_named  = .safe_num_col(dt, "rk_sh_named", 0),
    solo_ruck    = .safe_num_col(dt, "solo_ruck", 0),
    # Roof-adjusted causal weather & pooled total anchor (used in pooled fit_all ONLY)
    log_wx_precip = wx$log_wx_precip,
    wx_wind_sc    = wx$wx_wind_sc,
    wx_humid      = wx$wx_humid,
    is_roof       = wx$is_roof,
    pred_total    = pred_total
  )
  out
}

# Internal helper: fit NB dispersion & 2-part TOG-exit NB mixture parameters strictly on training data
.fit_stat_nb_dispersion <- function(y, mu, p_exit = NULL, mu_ok = NULL,
                                    mu_exit = NULL, is_sub = NULL) {
  ok <- is.finite(y) & y >= 0 & is.finite(mu) & mu > 1e-4
  if (sum(ok) < 30L) {
    return(list(theta_nb = 25, theta_ok = 25, theta_sub = 4, theta_exit = 2))
  }
  y_ok <- round(y[ok])
  m_ok <- pmax(mu[ok], 1e-4)

  # Single Negative Binomial MLE
  nll_nb <- function(log_th) {
    -sum(stats::dnbinom(y_ok, size = exp(log_th), mu = m_ok, log = TRUE))
  }
  th_nb <- exp(stats::optimize(nll_nb, interval = c(log(0.2), log(500)))$minimum)

  # Optional ZINB dispersion fit for zero-heavy stats (strict OOS Tune <=2023 -> Holdout 2024-2026:
  # beats 2-part TOG-exit NB on goals by -0.00043 NLL, match-clustered p=0.0020).
  zinb_fit <- NULL
  if (mean(y_ok == 0L) >= 0.05 && length(y_ok) >= 100L) {
    lmu_z <- log1p(m_ok)
    sb_z <- if (!is.null(is_sub)) as.numeric(as.logical(is_sub[ok])) else rep(0, length(y_ok))
    y0_z <- (y_ok == 0L)
    nll_zinb <- function(par) {
      th <- exp(pmin(log(500), pmax(log(0.15), par[1])))
      pi0 <- stats::plogis(pmin(10, pmax(-10, par[2] + par[3] * lmu_z + par[4] * sb_z)))
      dn <- stats::dnbinom(y_ok, size = th, mu = m_ok)
      pr <- ifelse(y0_z, pi0 + (1 - pi0) * dn, (1 - pi0) * dn)
      -mean(log(pmax(pr, 1e-300))) + 1e-4 * sum(par[2:4]^2)
    }
    opt_z <- tryCatch(stats::optim(c(log(min(max(th_nb, 0.5), 100)), -3.5, -0.5, 0.5), nll_zinb, method = "BFGS"),
                      error = function(e) NULL)
    if (!is.null(opt_z) && all(is.finite(opt_z$par))) {
      zinb_fit <- list(
        theta = exp(pmin(log(500), pmax(log(0.15), opt_z$par[1]))),
        b0 = opt_z$par[2],
        b1 = opt_z$par[3],
        b2 = opt_z$par[4]
      )
    }
  }

  if (is.null(p_exit) || is.null(mu_ok) || is.null(mu_exit)) {
    return(list(theta_nb = th_nb, theta_ok = th_nb,
                theta_sub = min(th_nb, 4.0), theta_exit = min(th_nb, 2.0),
                zinb = zinb_fit))
  }

  pex <- pmin(pmax(p_exit[ok], 0), 0.50)
  mok <- pmax(mu_ok[ok], 0.10)
  mex <- pmax(mu_exit[ok], 0.05)
  sub <- if (!is.null(is_sub)) as.logical(is_sub[ok]) else rep(FALSE, length(y_ok))

  ratio <- pmin(pmax(mex / mok, 0.15), 0.70)
  mu1 <- m_ok / pmax((1 - pex) + pex * ratio, 0.10)
  mu0 <- mu1 * ratio

  ns <- !sub
  if (sum(ns) >= 30L && any(pex[ns] > 0)) {
    nll_ns <- function(log_th) {
      th <- exp(log_th)
      th_ex <- min(th, 2.0)
      p1 <- stats::dnbinom(y_ok[ns], size = th, mu = pmax(mu1[ns], 1e-4))
      p0 <- stats::dnbinom(y_ok[ns], size = th_ex, mu = pmax(mu0[ns], 1e-4))
      -sum(log(pmax((1 - pex[ns]) * p1 + pex[ns] * p0, 1e-300)))
    }
    th_ok <- exp(stats::optimize(nll_ns, interval = c(log(0.2), log(500)))$minimum)
  } else {
    th_ok <- th_nb
  }

  th_sub <- if (sum(sub) >= 30L) {
    nll_s <- function(log_th) {
      -sum(stats::dnbinom(y_ok[sub], size = exp(log_th), mu = m_ok[sub], log = TRUE))
    }
    exp(stats::optimize(nll_s, interval = c(log(0.2), log(200)))$minimum)
  } else {
    min(th_ok, 3.5)
  }

  list(
    theta_nb = th_nb,
    theta_ok = th_ok,
    theta_sub = th_sub,
    theta_exit = min(th_ok, 2.0),
    zinb = zinb_fit
  )
}


#' Fit OOS-validated causal matchup, usage & count-distribution models for AFL player stats
#'
#' Fits an empirical-Bayes shrunk blend of position-specific and pooled Poisson
#' offset GLMs strictly on historical games before \code{train_cutoff}. Accounts
#' for opponent-conceded stat ratio, home advantage, shrunk venue factor,
#' match-context (\code{pred_margin} / \code{log_pred_score}), named lineup
#' slot, player experience band, rate-scale calibration, shrunk recent form,
#' teammate-absence usage vacuum, specialist role proxies (CBA%, kick-in share,
#' ruck contest share), and pooled roof-adjusted causal weather, combined with
#' an optional two-part conditional TOG% model and Negative Binomial + 2-part
#' TOG-exit dispersion parameters for calibrated \code{P(X >= k)} prop pricing.
#'
#' Automatically excludes cold-start unrated rows (e.g. 2021 Round 1 where
#' \code{disposals_rating == 0}) so zero-rating outliers never distort Poisson
#' offsets.
#'
#' @param player_games Data.frame / data.table of historical played player-games.
#' @param stats Character vector of target stats. Defaults to
#'   \code{STAT_PRED_CORE_STATS} intersected with columns present in
#'   \code{player_games}.
#' @param train_cutoff Optional Date (or \code{"YYYY-MM-DD"}). Strictly filters
#'   training rows to \code{match_date < train_cutoff}.
#' @param shrink_k Empirical-Bayes shrinkage denominator blending position-group
#'   predictions with the pooled model (\code{w = n_pos / (n_pos + shrink_k)}).
#'   Default \code{3000}.
#' @param fit_tog Logical. Also fit an embedded \code{\link{fit_expected_tog_model}}
#'   on the same pre-cutoff rows (default \code{TRUE}).
#' @param fit_dispersion Logical. Also fit per-stat Negative Binomial & 2-part
#'   TOG-exit mixture dispersion parameters for \code{\link{predict_stat_probabilities}}
#'   (default \code{TRUE}).
#' @param normalize_team_tog Logical. Apply physical 18-player on-field TOG
#'   conservation when predicting training TOG (default \code{FALSE}; applied
#'   cleanly at forecast time when full named teams are supplied).
#' @param min_pos_n Minimum training observations in a position group to fit a
#'   position-specific GLM (default \code{500L}).
#'
#' @return An S3 object of class \code{torp_stat_projection_model}.
#' @seealso \code{\link{forecast_player_stats}}, \code{\link{predict_stat_probabilities}},
#'   \code{\link{fit_expected_tog_model}}
#' @export
fit_stat_projection_model <- function(player_games,
                                      stats = STAT_PRED_CORE_STATS,
                                      train_cutoff = NULL,
                                      shrink_k = STAT_PRED_POS_SHRINK_K,
                                      fit_tog = TRUE,
                                      fit_dispersion = TRUE,
                                      normalize_team_tog = FALSE,
                                      min_pos_n = 500L) {
  dt <- data.table::copy(data.table::as.data.table(player_games))
  if (!is.null(train_cutoff)) {
    if (!"match_date" %in% names(dt)) {
      cli::cli_abort("{.arg player_games} must contain {.field match_date} when {.arg train_cutoff} is set.")
    }
    dt[, .md := as.Date(substr(as.character(match_date), 1, 10))]
    dt <- dt[!is.na(.md) & .md < as.Date(train_cutoff)]
    dt[, .md := NULL]
  }

  # Cold-start unrated guard (e.g. 2021 Round 1 where disposals_rating == 0)
  disp_col <- .resolve_torp_rating_col("disposals", names(dt))
  if (!is.na(disp_col)) {
    dr <- as.numeric(dt[[disp_col]])
    if (any(is.finite(dr) & dr > 0)) {
      dt <- dt[is.finite(dr) & dr > 0]
    }
  }

  if (nrow(dt) < 50L) {
    cli::cli_abort("Need at least 50 training rows to fit {.fn fit_stat_projection_model}.")
  }

  tog_col <- .resolve_torp_cond_tog_col(names(dt))
  if (is.na(tog_col)) {
    cli::cli_abort("{.arg player_games} must contain {.field cond_tog_rating} (or {.field sr_cond_tog_rating}).")
  }

  # Fit optional two-part TOG model strictly on pre-cutoff training data
  tog_model <- NULL
  tog_parts_tr <- NULL
  if (isTRUE(fit_tog) && any(c("tog", "time_on_ground_percentage") %in% names(dt))) {
    tog_model <- fit_expected_tog_model(dt, train_cutoff = NULL)
    tog_parts_tr <- predict_expected_tog(
      tog_model, dt,
      normalize_team_tog = normalize_team_tog,
      return_components = TRUE
    )
    exp_tog_tr <- tog_parts_tr$exp_tog
  } else {
    exp_tog_tr <- pmin(pmax(.safe_num_col(dt, tog_col, 0.80), 0), 1)
    if ("lineup_position" %in% names(dt)) {
      lp <- as.character(dt$lineup_position)
      exp_tog_tr[!is.na(lp) & lp == "SUB"] <- STAT_PRED_SUB_TOG
      exp_tog_tr[!is.na(lp) & lp == "EMERG"] <- 0
    }
  }

  # Match stats with both realized target and rating column available
  valid_stats <- character(0)
  rating_col_map <- character(0)
  for (st in stats) {
    rc <- .resolve_torp_rating_col(st, names(dt))
    if (st %in% names(dt) && !is.na(rc)) {
      valid_stats <- c(valid_stats, st)
      rating_col_map[st] <- rc
    }
  }
  if (length(valid_stats) == 0L) {
    cli::cli_abort("No stats in {.arg stats} had both realized counts and rating columns in {.arg player_games}.")
  }

  fit_glm_safe <- function(X_dt, y_vec, candidate_terms) {
    active <- character(0)
    for (tm in candidate_terms) {
      if (!tm %in% names(X_dt)) next
      v <- X_dt[[tm]]
      if (is.factor(v)) {
        if (data.table::uniqueN(v) >= 2L) active <- c(active, tm)
      } else if (is.numeric(v)) {
        if (stats::sd(v, na.rm = TRUE) > 1e-9) active <- c(active, tm)
      }
    }
    rhs <- if (length(active) > 0L) paste(active, collapse = " + ") else "1"
    dat <- cbind(data.table::data.table(y = y_vec), X_dt)
    fit <- suppressWarnings(stats::glm(
      stats::as.formula(paste0("y ~ ", rhs, " + offset(off)")),
      family = stats::poisson(),
      data = dat
    ))
    list(fit = .trim_stat_fit(fit), active = active)
  }

  base_terms <- c("log_opp", "home", "log_ven", "pred_margin", "log_pred_score",
                  "slot", "hist", "log_rate", "form_diff")
  stat_fits <- list()
  dispersion <- list()

  for (st in valid_stats) {
    y_vec <- as.numeric(dt[[st]])
    r_vec <- as.numeric(dt[[rating_col_map[st]]])
    ok <- is.finite(y_vec) & y_vec >= 0 & is.finite(r_vec) & is.finite(exp_tog_tr) & exp_tog_tr > 0
    if (sum(ok) < 30L) next
    sub_dt <- dt[ok]
    y_ok <- y_vec[ok]
    et_ok <- exp_tog_tr[ok]

    X <- .build_torp_stat_design(sub_dt, st, rating_col_map[st], et_ok)
    pos_lvls <- levels(X$pos)
    slot_lvls <- levels(X$slot)
    hb_lvls <- levels(X$hist)

    sh_terms <- .phase2_shared_terms_for_stat(st)
    po_terms <- .phase2_pooled_weather_terms_for_stat(st)
    pos_cand <- c(base_terms, sh_terms)
    all_cand <- c(pos_cand, po_terms, "pos")

    res_all <- fit_glm_safe(X, y_ok, all_cand)
    fit_all <- res_all$fit
    active_po <- intersect(po_terms, res_all$active)

    pos_fits <- list()
    pos_n <- integer(0)
    for (pg in pos_lvls) {
      ii <- which(X$pos == pg)
      if (length(ii) >= min_pos_n && sum(y_ok[ii]) >= 100) {
        fp <- tryCatch(fit_glm_safe(X[ii], y_ok[ii], pos_cand)$fit, error = function(e) NULL)
        if (!is.null(fp)) {
          pos_fits[[pg]] <- fp
          pos_n[pg] <- length(ii)
        }
      }
    }

    sf <- list(
      fit_all = fit_all,
      pos_fits = pos_fits,
      pos_n = pos_n,
      active_po = active_po,
      max_y = max(y_ok, na.rm = TRUE),
      pos_levels = pos_lvls,
      slot_levels = slot_lvls,
      hb_levels = hb_lvls
    )
    stat_fits[[st]] <- sf

    if (isTRUE(fit_dispersion)) {
      mu_tr <- .predict_stat_fit_mean(sf, X, pmax(.safe_num_col(sub_dt, rating_col_map[st], 0), 0) * et_ok, shrink_k)
      dispersion[[st]] <- .fit_stat_nb_dispersion(
        y = y_ok,
        mu = mu_tr,
        p_exit = if (!is.null(tog_parts_tr)) tog_parts_tr$p_exit[ok] else NULL,
        mu_ok = if (!is.null(tog_parts_tr)) tog_parts_tr$mu_ok[ok] else NULL,
        mu_exit = if (!is.null(tog_parts_tr)) tog_parts_tr$mu_exit[ok] else NULL,
        is_sub = if (!is.null(tog_parts_tr)) tog_parts_tr$is_sub[ok] else NULL
      )
    }
  }

  structure(
    list(
      stat_fits = stat_fits,
      dispersion = dispersion,
      stats = names(stat_fits),
      rating_col_map = rating_col_map[names(stat_fits)],
      tog_model = tog_model,
      shrink_k = shrink_k,
      min_pos_n = as.integer(min_pos_n),
      train_cutoff = if (!is.null(train_cutoff)) as.Date(train_cutoff) else NULL,
      n_train = nrow(dt)
    ),
    class = c("torp_stat_projection_model", "list")
  )
}

# Internal helper: evaluate shrunk pooled + position-specific GLM prediction with pooled weather preservation
.predict_stat_fit_mean <- function(sf, X, mu_base, shrink_k) {
  mu_all <- suppressWarnings(as.numeric(stats::predict(sf$fit_all, newdata = X, type = "response")))
  mu_all[!is.finite(mu_all) | mu_all < 0] <- mu_base[!is.finite(mu_all) | mu_all < 0]
  mu_pred <- mu_all

  # Preserve pooled weather multiplier when blending position-specific fits
  po_names <- sf$active_po
  if (length(po_names) > 0L && length(sf$pos_fits) > 0L) {
    X0 <- data.table::copy(X)
    for (nm in po_names) X0[, (nm) := 0]
    mu_all_0 <- suppressWarnings(as.numeric(stats::predict(sf$fit_all, newdata = X0, type = "response")))
    po_mult <- ifelse(is.finite(mu_all_0) & mu_all_0 > 1e-6, mu_all / mu_all_0, 1.0)
    po_mult <- pmin(pmax(po_mult, 0.5), 2.0)
  } else {
    po_mult <- rep(1.0, nrow(X))
  }

  if (length(sf$pos_fits) > 0L) {
    for (pg in names(sf$pos_fits)) {
      ii <- which(as.character(X$pos) == pg)
      if (length(ii) == 0L) next
      pr_p <- tryCatch(
        suppressWarnings(as.numeric(stats::predict(sf$pos_fits[[pg]], newdata = X[ii], type = "response"))),
        error = function(e) mu_all[ii]
      )
      pr_p <- pr_p * po_mult[ii]
      bad <- !is.finite(pr_p) | pr_p < 0 | pr_p > 5 * max(sf$max_y, 1)
      pr_p[bad] <- mu_all[ii][bad]
      w <- sf$pos_n[[pg]] / (sf$pos_n[[pg]] + shrink_k)
      mu_pred[ii] <- w * pr_p + (1 - w) * mu_all[ii]
    }
  }
  pmax(mu_pred, 0)
}


#' Forecast per-game player box-score stats from stat ratings
#'
#' Computes expected per-game stat counts for players by multiplying each
#' player's per-full-game Bayesian stat rating (\code{<stat>_rating}) by their
#' conditional time on ground (\code{cond_tog_rating}), overriding named
#' substitutes (\code{lineup_position == "SUB"}) to \code{sub_tog} (default
#' \code{0.33}) and emergencies (\code{"EMERG"}) to \code{0}.
#'
#' When an optional \code{projection_model} (from
#' \code{\link{fit_stat_projection_model}}) and/or \code{tog_model} (from
#' \code{\link{fit_expected_tog_model}}) is supplied, applies the OOS-validated
#' two-part expected TOG% model (with optional physical 18-player on-field team
#' conservation) and empirical-Bayes shrunk Poisson matchup, usage-vacuum,
#' specialist-role, and roof-adjusted weather adjustments.
#'
#' Refuses unconditional \code{pred_tog} (from \code{torp_ratings}, which
#' includes squad-selection probability) so named-player forecasts are never
#' silently deflated.
#'
#' @param skills A data.frame or data.table of player stat ratings (e.g. from
#'   \code{\link{load_player_stat_ratings}}) containing \code{player_id},
#'   \code{cond_tog_rating} (or \code{sr_cond_tog_rating}), and
#'   \code{<stat>_rating} columns.
#' @param stats Character vector of stat names to forecast. Defaults to the 14
#'   core stats.
#' @param lineup Optional data.frame with \code{player_id} and
#'   \code{lineup_position} (plus optional \code{match_id} or
#'   \code{season}/\code{round} keys).
#' @param sub_tog Expected TOG fraction for named substitutes
#'   (\code{lineup_position == "SUB"}), default \code{0.33}.
#' @param default_tog Fallback conditional TOG fraction when
#'   \code{cond_tog_rating} is \code{NA} for a player, default \code{0.80}.
#' @param projection_model Optional \code{torp_stat_projection_model} from
#'   \code{\link{fit_stat_projection_model}}.
#' @param tog_model Optional \code{torp_tog_model} from
#'   \code{\link{fit_expected_tog_model}}. If \code{NULL} and
#'   \code{projection_model$tog_model} exists, uses the embedded TOG model.
#' @param normalize_team_tog Logical. When \code{TRUE} (default) and a full
#'   named team (\code{>= 20} non-emergency players per \code{match_id} x
#'   \code{team}) is passed with a \code{tog_model}, rescales predicted
#'   \code{exp_tog} so each team conserves the physical 18.0 on-field players.
#'
#' @return A \code{data.table} carrying identifier columns, \code{exp_tog},
#'   optional two-part TOG components (\code{tog_p_exit}, \code{tog_mu_ok},
#'   \code{tog_mu_exit}), and one \code{pred_<stat>} column per available stat.
#' @export
forecast_player_stats <- function(skills,
                                  stats = STAT_PRED_CORE_STATS,
                                  lineup = NULL,
                                  sub_tog = STAT_PRED_SUB_TOG,
                                  default_tog = 0.80,
                                  projection_model = NULL,
                                  tog_model = NULL,
                                  normalize_team_tog = TRUE) {
  if (!is.data.frame(skills) || nrow(skills) == 0L) {
    cli::cli_abort("{.arg skills} must be a non-empty data frame.")
  }
  if (!is.character(stats) || length(stats) == 0L) {
    cli::cli_abort("{.arg stats} must be a non-empty character vector.")
  }
  if (!is.numeric(sub_tog) || length(sub_tog) != 1L || is.na(sub_tog) || sub_tog < 0 || sub_tog > 1) {
    cli::cli_abort("{.arg sub_tog} must be a single number between 0 and 1 inclusive.")
  }
  if (!is.numeric(default_tog) || length(default_tog) != 1L || is.na(default_tog) || default_tog < 0 || default_tog > 1) {
    cli::cli_abort("{.arg default_tog} must be a single number between 0 and 1 inclusive.")
  }
  if (!is.null(projection_model) && !inherits(projection_model, "torp_stat_projection_model")) {
    cli::cli_abort("{.arg projection_model} must be a {.cls torp_stat_projection_model}.")
  }
  if (!is.null(tog_model) && !inherits(tog_model, "torp_tog_model")) {
    cli::cli_abort("{.arg tog_model} must be a {.cls torp_tog_model}.")
  }

  dt <- data.table::copy(data.table::as.data.table(skills))

  # Resolve conditional TOG; explicitly reject unconditional pred_tog-only frames
  tog_col <- .resolve_torp_cond_tog_col(names(dt))
  if (is.na(tog_col)) {
    if ("pred_tog" %in% names(dt)) {
      cli::cli_abort(c(
        "{.arg skills} carries unconditional {.field pred_tog} but is missing {.field cond_tog_rating}.",
        "x" = "Unconditional pred_tog multiplies by selection probability and under-predicts named-player stats.",
        "i" = "Supply {.field cond_tog_rating} from {.fn load_player_stat_ratings}."
      ))
    }
    cli::cli_abort(c(
      "{.arg skills} must contain {.field cond_tog_rating} for per-game stat forecasting.",
      "i" = "Load stat ratings via {.fn load_player_stat_ratings}."
    ))
  }

  # Optional lineup join for SUB/EMERG override
  if (!is.null(lineup)) {
    lu <- data.table::as.data.table(lineup)
    if (!all(c("player_id", "lineup_position") %in% names(lu))) {
      cli::cli_abort("{.arg lineup} must contain {.field player_id} and {.field lineup_position}.")
    }
    join_keys <- intersect(c("match_id", "season", "round", "player_id"),
                           intersect(names(dt), names(lu)))
    if (!"player_id" %in% join_keys) {
      cli::cli_abort("{.arg skills} must contain {.field player_id} to join {.arg lineup}.")
    }
    lu_clean <- unique(lu[, c(join_keys, "lineup_position"), with = FALSE],
                       by = join_keys, fromLast = TRUE)
    if ("lineup_position" %in% names(dt)) dt[, lineup_position := NULL]
    dt <- merge(dt, lu_clean, by = join_keys, all.x = TRUE, sort = FALSE)
  }

  # Compute conditional expected TOG (never reading pred_tog)
  active_tog_model <- if (!is.null(tog_model)) {
    tog_model
  } else if (!is.null(projection_model) && !is.null(projection_model$tog_model)) {
    projection_model$tog_model
  } else {
    NULL
  }

  tog_parts <- NULL
  if (!is.null(active_tog_model)) {
    tog_parts <- predict_expected_tog(
      active_tog_model, dt,
      sub_tog = if (!missing(sub_tog)) sub_tog else NULL,
      default_tog = default_tog,
      normalize_team_tog = normalize_team_tog,
      return_components = TRUE
    )
    exp_tog <- tog_parts$exp_tog
  } else {
    exp_tog <- as.numeric(dt[[tog_col]])
    n_na_tog <- sum(is.na(exp_tog))
    if (n_na_tog > 0L) {
      cli::cli_alert_warning(
        "{n_na_tog} row{?s} missing {.field {tog_col}}; filling conditional TOG with {default_tog}."
      )
      exp_tog[is.na(exp_tog)] <- default_tog
    }
    exp_tog <- pmin(pmax(exp_tog, 0), 1)

    if ("lineup_position" %in% names(dt)) {
      lp <- as.character(dt$lineup_position)
      exp_tog[!is.na(lp) & lp == "SUB"] <- sub_tog
      exp_tog[!is.na(lp) & lp == "EMERG"] <- 0
    }
  }
  dt[, exp_tog := exp_tog]
  if (!is.null(tog_parts)) {
    dt[, `:=`(
      tog_p_exit = tog_parts$p_exit,
      tog_mu_ok = tog_parts$mu_ok,
      tog_mu_exit = tog_parts$mu_exit
    )]
  }

  # Resolve available stat rating columns
  rcols <- vapply(stats, function(st) .resolve_torp_rating_col(st, names(dt)), character(1))
  avail <- !is.na(rcols)
  if (!any(avail)) {
    cli::cli_abort("No matching {.code <stat>_rating} columns found in {.arg skills} for requested stats.")
  }
  if (any(!avail)) {
    cli::cli_warn("Stat rating columns not found (skipped): {paste(stats[!avail], collapse = ', ')}")
  }

  pred_cols <- character(0)
  for (st in stats[avail]) {
    rc <- rcols[st]
    pc <- paste0("pred_", st)
    if (!is.null(projection_model) && st %in% names(projection_model$stat_fits)) {
      sf <- projection_model$stat_fits[[st]]
      X <- .build_torp_stat_design(
        dt, st, rc, exp_tog,
        pos_levels = sf$pos_levels,
        slot_levels = sf$slot_levels,
        hb_levels = sf$hb_levels
      )
      mu_base <- pmax(.safe_num_col(dt, rc, 0), 0) * exp_tog
      mu_pred <- .predict_stat_fit_mean(sf, X, mu_base, projection_model$shrink_k)
      mu_pred[exp_tog <= 0] <- 0
      dt[, (pc) := mu_pred]
    } else {
      dt[, (pc) := pmax(as.numeric(get(rc)), 0) * exp_tog]
    }
    pred_cols <- c(pred_cols, pc)
  }

  id_cols <- intersect(
    c("player_id", "player_name", "season", "round", "match_id", "team",
      "pos_group", "sr_pos_group", "lineup_position"),
    names(dt)
  )
  extra_tog_cols <- intersect(c("tog_p_exit", "tog_mu_ok", "tog_mu_exit"), names(dt))
  dt[, c(id_cols, "exp_tog", extra_tog_cols, pred_cols), with = FALSE]
}


#' Predict calibrated count prop probabilities P(X >= k) for AFL player stats
#'
#' Converts expected per-game player stat projections into calibrated exceedance
#' probabilities \code{P(X >= k)} for integer thresholds \code{k} (e.g.
#' \code{disposals >= 15, 20, 25, 30}, \code{goals >= 1, 2, 3},
#' \code{tackles >= 4, 6}, \code{marks >= 4, 6}, \code{clearances >= 4, 6}).
#'
#' Supports three count distributions:
#' \itemize{
#'   \item \code{"tog_nb_mixture"} (default): Two-part Negative Binomial mixture
#'     linking the fitted \code{torp_tog_model}'s early-exit probability
#'     \code{p_exit} (injury/concussion/sub-off tail) with per-stat overdispersion
#'     \code{theta_ok}, \code{theta_exit}, and named-sub dispersion
#'     \code{theta_sub}, while preserving exact expected value \code{mu}.
#'   \item \code{"nb"}: Single Negative Binomial with per-stat overdispersion
#'     \code{theta_nb}.
#'   \item \code{"poisson"}: Naive Poisson baseline \code{1 - ppois(k - 1, mu)}.
#' }
#'
#' @param forecasts A data.frame / data.table from
#'   \code{\link{forecast_player_stats}} containing \code{pred_<stat>} (and
#'   optionally \code{tog_p_exit}, \code{tog_mu_ok}, \code{tog_mu_exit},
#'   \code{lineup_position}).
#' @param stat Single character stat name (e.g. \code{"disposals"},
#'   \code{"goals"}).
#' @param thresholds Integer vector of thresholds \code{k} for \code{P(X >= k)}.
#' @param projection_model Optional \code{torp_stat_projection_model} carrying
#'   fitted \code{$dispersion[[stat]]} parameters.
#' @param method Character distribution family: \code{"tog_nb_mixture"}
#'   (default), \code{"nb"}, or \code{"poisson"}.
#' @param dispersion Optional manual override list (\code{theta_nb},
#'   \code{theta_ok}, \code{theta_sub}, \code{theta_exit}) when
#'   \code{projection_model} is \code{NULL}.
#'
#' @return A \code{data.table} carrying player/match IDs, \code{pred_<stat>},
#'   and one \code{prob_<stat>_ge_<k>} column per threshold in \code{thresholds}.
#' @export
predict_stat_probabilities <- function(forecasts,
                                       stat,
                                       thresholds,
                                       projection_model = NULL,
                                       method = c("tog_nb_mixture", "nb", "zinb", "poisson"),
                                       dispersion = NULL) {
  method <- match.arg(method)
  if (!is.data.frame(forecasts) || nrow(forecasts) == 0L) {
    cli::cli_abort("{.arg forecasts} must be a non-empty data frame.")
  }
  if (!is.character(stat) || length(stat) != 1L) {
    cli::cli_abort("{.arg stat} must be a single character stat name.")
  }
  thresholds <- as.integer(thresholds)
  if (length(thresholds) == 0L || any(is.na(thresholds)) || any(thresholds < 0L)) {
    cli::cli_abort("{.arg thresholds} must be non-negative integers.")
  }

  dt <- data.table::as.data.table(forecasts)
  pc <- paste0("pred_", stat)
  if (!pc %in% names(dt)) {
    cli::cli_abort("{.arg forecasts} is missing predicted mean column {.field {pc}}.")
  }
  mu <- pmax(as.numeric(dt[[pc]]), 0)
  mu[!is.finite(mu)] <- 0
  n <- length(mu)

  par <- dispersion
  if (is.null(par) && !is.null(projection_model) &&
      inherits(projection_model, "torp_stat_projection_model") &&
      stat %in% names(projection_model$dispersion)) {
    par <- projection_model$dispersion[[stat]]
  }
  if (is.null(par) && method != "poisson") {
    cli::cli_abort("Supply {.arg projection_model} (fitted with {.code fit_dispersion = TRUE}) or {.arg dispersion} for method {.val {method}}.")
  }

  p_exit <- if ("tog_p_exit" %in% names(dt)) pmin(pmax(.safe_num_col(dt, "tog_p_exit", 0), 0), 0.50) else rep(0, n)
  mu_ok  <- if ("tog_mu_ok" %in% names(dt))  pmax(.safe_num_col(dt, "tog_mu_ok", 0.82), 0.10) else rep(0.82, n)
  mu_ex  <- if ("tog_mu_exit" %in% names(dt)) pmax(.safe_num_col(dt, "tog_mu_exit", 0.28), 0.05) else rep(0.28, n)
  is_sub <- if ("lineup_position" %in% names(dt)) (!is.na(dt$lineup_position) & as.character(dt$lineup_position) == "SUB") else rep(FALSE, n)

  id_cols <- intersect(
    c("player_id", "player_name", "season", "round", "match_id", "team", "lineup_position"),
    names(dt)
  )
  out <- data.table::copy(dt[, c(id_cols, pc), with = FALSE])

  for (k in thresholds) {
    cname <- paste0("prob_", stat, "_ge_", k)
    if (k == 0L) {
      out[, (cname) := 1.0]
      next
    }
    if (method == "poisson") {
      pr <- ifelse(mu <= 0, 0, stats::ppois(k - 1L, lambda = pmax(mu, 1e-9), lower.tail = FALSE))
    } else if (method == "nb") {
      th <- par$theta_nb %||% par$theta_ok
      pr <- ifelse(mu <= 0, 0, stats::pnbinom(k - 1L, size = th, mu = pmax(mu, 1e-9), lower.tail = FALSE))
    } else if (method == "zinb") {
      zf <- par$zinb
      if (!is.null(zf) && is.list(zf)) {
        pi0 <- stats::plogis(pmin(10, pmax(-10, zf$b0 + zf$b1 * log1p(pmax(mu, 1e-4)) + zf$b2 * as.numeric(is_sub))))
        pr <- ifelse(mu <= 0, 0, (1 - pi0) * stats::pnbinom(k - 1L, size = zf$theta, mu = pmax(mu, 1e-9), lower.tail = FALSE))
      } else {
        th <- par$theta_nb %||% par$theta_ok
        pr <- ifelse(mu <= 0, 0, stats::pnbinom(k - 1L, size = th, mu = pmax(mu, 1e-9), lower.tail = FALSE))
      }
    } else {
      ratio <- pmin(pmax(mu_ex / mu_ok, 0.15), 0.70)
      mu1 <- mu / pmax((1 - p_exit) + p_exit * ratio, 0.10)
      mu0 <- mu1 * ratio
      th_ok <- par$theta_ok %||% par$theta_nb
      th_ex <- par$theta_exit %||% min(th_ok, 2.0)
      th_sub <- par$theta_sub %||% min(th_ok, 3.5)

      p1 <- stats::pnbinom(k - 1L, size = th_ok, mu = pmax(mu1, 1e-9), lower.tail = FALSE)
      p0 <- stats::pnbinom(k - 1L, size = th_ex, mu = pmax(mu0, 1e-9), lower.tail = FALSE)
      pr <- (1 - p_exit) * p1 + p_exit * p0
      if (any(is_sub)) {
        pr[is_sub] <- stats::pnbinom(k - 1L, size = th_sub, mu = pmax(mu[is_sub], 1e-9), lower.tail = FALSE)
      }
      pr[mu <= 0] <- 0
    }
    out[, (cname) := pmin(pmax(pr, 0), 1)]
  }
  out
}


#' @export
print.torp_tog_model <- function(x, ...) {
  cat(sprintf("<torp_tog_model>: %d training rows%s | exit_threshold = %.2f | sub_mean = %.3f | fine_slot = %s\n",
              x$n_train,
              if (!is.null(x$train_cutoff)) sprintf(" (< %s)", x$train_cutoff) else "",
              x$exit_threshold, x$sub_mean,
              if (isTRUE(x$use_fine_slot)) "yes" else "no"))
  invisible(x)
}


#' @export
print.torp_stat_projection_model <- function(x, ...) {
  cat(sprintf("<torp_stat_projection_model>: %d stats, %d training rows%s | shrink_k = %.0f | tog_model = %s | dispersion = %s\n",
              length(x$stats), x$n_train,
              if (!is.null(x$train_cutoff)) sprintf(" (< %s)", x$train_cutoff) else "",
              x$shrink_k,
              if (!is.null(x$tog_model)) "yes" else "no",
              if (length(x$dispersion) > 0L) "yes" else "no"))
  cat("  Stats:", paste(x$stats, collapse = ", "), "\n")
  invisible(x)
}
