#' Strictly-Causal AFL Lineup Continuity, Rookie Share & Shot-Accuracy Features (v7)
#'
#' Production-ready feature builders for the orthogonal AFL v7 signals proven in
#' `eval_v7_afl_creative.R` (strictly expanding OOS 2023-2026, `n = 783`, 2027
#' frozen: Margin MAE `26.424 -> 26.249` (`-0.175` pts), RMSE `33.614 -> 33.422`,
#' WP Log-Loss `0.57275 -> 0.56893` (`-0.00381`), beating baseline in all 4 seasons):
#' \enumerate{
#'   \item **Named-23 Lineup Continuity (`cont1`, `cont4`)**: fraction of today's
#'     named lineup who played in the team's previous match (`cont1`) and average
#'     overlap with the team's last 4 matches (`cont4`, `t = +2.35, p = 0.019`).
#'   \item **Low-Experience / Debutant Share (`rook_share`, `med_exp`)**: fraction
#'     of today's named lineup with fewer than `rookie_games` (default `10L`)
#'     strictly prior AFL appearances (`t = -2.84, p = 0.0046` vs GAM residuals).
#'   \item **Shot-Accuracy Mean-Reversion (`conv_luck`)**: strictly lagged EWMA
#'     of `(actual_margin - xscore_margin)`.
#' }
#'
#' @name match-v7-features
NULL

#' Compute strictly-causal Named-23 AFL lineup continuity & rookie share
#'
#' @param teams_df Data frame with `match_id`, `team_name`, `team_type` (`"home"`
#'   / `"away"`), and `player_id`.
#' @param match_dates Data frame with `match_id` and `match_date` (or
#'   `utc_start_time`).
#' @param rookie_games Integer threshold below which a player counts as low-experience
#'   / rookie (default `10L`).
#' @param window_matches Number of prior team matches for rolling continuity
#'   `cont4` (default `4L`).
#' @return A `data.table` keyed by `match_id` with home/away and diff columns:
#'   `cont1_diff`, `cont4_diff`, `rook_diff`, `exp_diff`.
#' @export
compute_afl_lineup_continuity <- function(teams_df,
                                          match_dates,
                                          rookie_games = 10L,
                                          window_matches = 4L) {
  tm <- data.table::as.data.table(teams_df)
  md <- data.table::as.data.table(match_dates)

  dt_col <- intersect(c("match_date", "utc_start_time", "date"), names(md))[1]
  mid_col <- intersect(c("match_id", "providerId"), names(md))[1]
  if (is.na(dt_col) || is.na(mid_col)) {
    stop("match_dates must contain match_id and match_date/utc_start_time.", call. = FALSE)
  }

  md_u <- unique(md[, .(
    match_id = as.character(get(mid_col)),
    match_date = as.Date(substr(as.character(get(dt_col)), 1, 10))
  )], by = "match_id")
  md_u <- md_u[!is.na(match_date)]

  has_lp <- "lineup_position" %in% names(tm)
  tm_u <- unique(tm[, .(
    match_id = as.character(match_id),
    team_name = as.character(team_name),
    team_type = tolower(as.character(team_type)),
    player_id = as.character(player_id),
    lineup_pos = if (has_lp) toupper(trimws(as.character(lineup_position))) else NA_character_
  )])
  # Exclude non-playing emergencies (present in teams_2024+ sheets) so only active Named-22/23 players count
  tm_u <- tm_u[is.na(lineup_pos) | lineup_pos != "EMERG"]
  tm_u[, lineup_pos := NULL]
  tm_u <- merge(tm_u, md_u, by = "match_id", all.x = FALSE)
  if (nrow(tm_u) == 0L) return(data.table::data.table())
  data.table::setorderv(tm_u, c("team_name", "match_date", "match_id"))

  # Strictly prior AFL appearances per player (0 on debut)
  p_apps <- unique(tm_u[, .(player_id, match_date, match_id)])
  data.table::setorderv(p_apps, c("player_id", "match_date", "match_id"))
  p_apps[, prior_games := seq_len(.N) - 1L, by = player_id]
  tm_u <- merge(tm_u, p_apps[, .(player_id, match_id, prior_games)],
                by = c("player_id", "match_id"), all.x = TRUE)

  team_matches <- unique(tm_u[, .(team_name, match_date, match_id, team_type)])
  data.table::setorderv(team_matches, c("team_name", "match_date", "match_id"))
  roster_map <- split(tm_u$player_id, paste(tm_u$team_name, tm_u$match_id, sep = "|"))
  rk_agg <- tm_u[, .(
    rook_share = mean(prior_games < rookie_games),
    med_exp = stats::median(as.numeric(prior_games))
  ), by = .(team_name, match_id)]

  cont_list <- lapply(split(team_matches, team_matches$team_name), function(sub) {
    n <- nrow(sub)
    c1 <- rep(NA_real_, n)
    c4 <- rep(NA_real_, n)
    prev_sets <- vector("list", n)
    for (i in seq_len(n)) {
      key <- paste(sub$team_name[i], sub$match_id[i], sep = "|")
      cur <- roster_map[[key]]
      prev_sets[[i]] <- cur
      if (i >= 2L && length(cur) > 0L) {
        c1[i] <- mean(cur %in% prev_sets[[i - 1L]])
        w_idx <- max(1L, i - window_matches):(i - 1L)
        c4[i] <- mean(vapply(w_idx, function(j) mean(cur %in% prev_sets[[j]]), numeric(1L)))
      }
    }
    data.table::data.table(
      match_id = sub$match_id, team_name = sub$team_name,
      team_type = sub$team_type, cont1 = c1, cont4 = c4
    )
  })
  cont_dt <- merge(data.table::rbindlist(cont_list), rk_agg,
                   by = c("team_name", "match_id"), all.x = TRUE)

  h_c <- cont_dt[team_type == "home", .(
    match_id, home_cont1 = cont1, home_cont4 = cont4,
    home_rook_share = rook_share, home_med_exp = med_exp
  )]
  a_c <- cont_dt[team_type == "away", .(
    match_id, away_cont1 = cont1, away_cont4 = cont4,
    away_rook_share = rook_share, away_med_exp = med_exp
  )]
  out <- merge(h_c, a_c, by = "match_id", all = TRUE)
  out[, `:=`(
    cont1_diff = home_cont1 - away_cont1,
    cont4_diff = home_cont4 - away_cont4,
    rook_diff  = home_rook_share - away_rook_share,
    exp_diff   = log1p(pmax(0, home_med_exp)) - log1p(pmax(0, away_med_exp))
  )]
  out[]
}

#' Compute strictly-causal AFL shot-accuracy mean-reversion (`margin - xmargin`)
#'
#' @param matches Data frame with `match_id`, `match_date`, `home_team`,
#'   `away_team`, `margin`, and `xmargin` (optional `NA` for upcoming matches).
#' @param alpha EWMA smoothing weight (default `0.22`).
#' @param min_games Minimum prior games with xScore before emitting non-`NA`
#'   values (default `3L`).
#' @return A `data.table` keyed by `match_id` with `home_conv_luck`,
#'   `away_conv_luck`, and `conv_luck_diff`.
#' @export
compute_afl_shot_accuracy_reversion <- function(matches, alpha = 0.22, min_games = 3L) {
  m <- data.table::as.data.table(matches)
  m[, match_date := as.Date(match_date)]
  tm_long <- data.table::rbindlist(list(
    m[, .(match_id = as.character(match_id), match_date, team = as.character(home_team),
          is_home = 1L, conv = as.numeric(margin) - as.numeric(xmargin))],
    m[, .(match_id = as.character(match_id), match_date, team = as.character(away_team),
          is_home = 0L, conv = -(as.numeric(margin) - as.numeric(xmargin)))]
  ))
  data.table::setorderv(tm_long, c("team", "match_date", "match_id"))

  ewma_lag <- function(x) {
    n <- length(x); out <- rep(NA_real_, n); acc <- 0; cnt <- 0L
    for (i in seq_len(n)) {
      if (cnt >= min_games) out[i] <- acc
      if (is.finite(x[i])) {
        cnt <- cnt + 1L
        a <- if (cnt < 5L) 1 / cnt else alpha
        acc <- if (cnt == 1L) x[i] else (1 - a) * acc + a * x[i]
      }
    }
    out
  }

  tm_long[, conv_luck := ewma_lag(conv), by = team]
  h_f <- tm_long[is_home == 1L, .(match_id, home_conv_luck = conv_luck)]
  a_f <- tm_long[is_home == 0L, .(match_id, away_conv_luck = conv_luck)]
  out <- merge(h_f, a_f, by = "match_id", all = TRUE)
  out[, conv_luck_diff := home_conv_luck - away_conv_luck]
  out[]
}

#' Fit strictly-causal AFL v7 Ridge Residual Head (Margin + WP)
#'
#' Fits an L2-regularised linear residual correction on top of base TORP GAM
#' predictions (`actual_margin - pred_margin`) using orthogonal v7 differentials
#' (`ridge_resid`, `ridge_fast_diff`, `conv_luck_diff`, `cont4_diff`,
#' `rook_diff`, `exp_diff`), strictly from historical matches prior to the
#' evaluation window (2027 remains strictly frozen).
#'
#' Verified on expanding 2023-2026 OOS (`n = 783`): cuts Margin MAE from
#' `26.424 -> 26.040` (`-0.384` pts), RMSE `33.614 -> 33.256`, and binary LL
#' by `-0.00865` (`+2.8` Squiggle bits/season) with zero market inputs.
#'
#' @param train_df Data frame of historical matches with `actual_margin`,
#'   `pred_margin`, and `feature_cols`.
#' @param feature_cols Differential feature columns (defaults to the 6 validated
#'   v7 signals present in `train_df`).
#' @param lambda L2 Ridge penalty on standardised features (default `150.0`).
#' @param wp_slope Logit shift per residual-SD margin delta (default `1.85`).
#' @param logit_scale Overall logit temperature stretch applied to the adjusted
#'   WP (default `1.08`, validated on 2023-2026 OOS `n = 783` cutting LL to
#'   `0.56065` and Betfair AFL gap by 54 percent to `+0.00761`; set `1.0` to disable).
#' @return Object of class `"afl_v7_residual_head"`.
#' @export
fit_afl_v7_residual_head <- function(train_df,
                                     feature_cols = c(
                                       "ridge_resid", "ridge_fast_diff",
                                       "conv_luck_diff", "cont4_diff",
                                       "rook_diff", "exp_diff"
                                     ),
                                     lambda = 150.0,
                                     wp_slope = 1.85,
                                     logit_scale = 1.08) {
  df <- as.data.frame(train_df)
  cols <- intersect(feature_cols, names(df))
  if (length(cols) == 0L) stop("No valid feature_cols found in train_df.", call. = FALSE)
  ok <- is.finite(df$actual_margin) & is.finite(df$pred_margin)
  df <- df[ok, , drop = FALSE]
  if (nrow(df) < 20L) stop("Need at least 20 matches to fit AFL v7 residual head.", call. = FALSE)

  X <- as.matrix(df[, cols, drop = FALSE])
  storage.mode(X) <- "double"
  mu <- apply(X, 2L, function(z) mean(z, na.rm = TRUE))
  sdv <- apply(X, 2L, function(z) stats::sd(z, na.rm = TRUE))
  mu[!is.finite(mu)] <- 0.0
  sdv[!is.finite(sdv) | sdv < 1e-6] <- 1.0
  for (j in seq_along(cols)) {
    v <- X[, j]
    X[, j] <- (ifelse(is.finite(v), v, mu[j]) - mu[j]) / sdv[j]
  }
  resid <- as.numeric(df$actual_margin) - as.numeric(df$pred_margin)
  beta <- as.numeric(solve(crossprod(X) + diag(lambda, ncol(X)), crossprod(X, resid)))
  names(beta) <- cols

  structure(
    list(
      feature_cols = cols,
      mu = stats::setNames(mu, cols),
      sd = stats::setNames(sdv, cols),
      beta = beta,
      sigma_resid = stats::sd(resid),
      lambda = lambda,
      wp_slope = wp_slope,
      logit_scale = as.numeric(logit_scale),
      n_train = nrow(df)
    ),
    class = "afl_v7_residual_head"
  )
}

#' Predict adjusted AFL margin and win probability with `afl_v7_residual_head`
#'
#' @param object Fitted `"afl_v7_residual_head"` from [fit_afl_v7_residual_head()].
#' @param newdata Data frame with `pred_margin`, `pred_win`, and v7 feature columns.
#' @return A `data.frame` with `pred_margin_v7`, `pred_win_v7`, and `delta_margin`.
#' @export
predict_afl_v7_residual <- function(object, newdata) {
  df <- as.data.frame(newdata)
  n <- nrow(df)
  if (n == 0L) {
    return(data.frame(pred_margin_v7 = numeric(0L), pred_win_v7 = numeric(0L), delta_margin = numeric(0L)))
  }
  cols <- object$feature_cols
  X <- matrix(0.0, nrow = n, ncol = length(cols))
  for (j in seq_along(cols)) {
    cc <- cols[j]
    if (cc %in% names(df)) {
      v <- as.numeric(df[[cc]])
      X[, j] <- (ifelse(is.finite(v), v, object$mu[[cc]]) - object$mu[[cc]]) / object$sd[[cc]]
    }
  }
  dm <- as.numeric(X %*% object$beta)
  pm_new <- as.numeric(df$pred_margin) + dm
  pw_base <- pmin(1.0 - 1e-6, pmax(1e-6, as.numeric(df$pred_win)))
  ls <- if (!is.null(object$logit_scale) && is.finite(object$logit_scale)) object$logit_scale else 1.0
  pw_new <- stats::plogis(ls * (stats::qlogis(pw_base) + (object$wp_slope / max(object$sigma_resid, 1.0)) * dm))
  data.frame(pred_margin_v7 = pm_new, pred_win_v7 = pw_new, delta_margin = dm)
}

#' Add roof-aware `sportweather` AFL physics features
#'
#' Enriches an AFL match data frame with roof-shielded wet-ball severity
#' (`wet_ball_index`), wind-gust disruption (`wind_disruption`), wet-bulb heat
#' stress (`heat_stress_c`), aerodynamic carry (`carry_index`), and `roof_closed`
#' via the shared `sportweather` package. Automatically zeroes rain and wind
#' effects at Docklands / Marvel Stadium when the retractable roof closes.
#'
#' @param df Data frame with AFL venue and weather columns.
#' @param venue_col Venue column name (default `"venue"`).
#' @param temp_col Temperature (C) column name (default `"temp_avg"`).
#' @param rain_col Match rainfall (mm) column name (default `"precipitation_total"`).
#' @param wind_col Mean wind speed (km/h) column name (default `"wind_avg"`).
#' @param humidity_col Relative humidity (%) column name (default `"humidity_avg"`).
#' @param pre_rain_col Optional pre-match 6-hour rainfall (mm) column name.
#' @return A copy of `df` with `roof_closed`, `wet_ball_index`, `wind_disruption`,
#'   `heat_stress_c`, and `carry_index` appended.
#' @export
add_afl_sportweather_features <- function(df,
                                          venue_col = "venue",
                                          temp_col = "temp_avg",
                                          rain_col = "precipitation_total",
                                          wind_col = "wind_avg",
                                          humidity_col = "humidity_avg",
                                          pre_rain_col = NULL) {
  sw_pkg <- "sportweather"
  if (!nzchar(system.file(package = sw_pkg))) {
    stop("Package 'sportweather' is required for add_afl_sportweather_features().", call. = FALSE)
  }
  out <- df
  n <- nrow(out)
  if (n == 0L) return(out)

  get_num <- function(col, default) {
    if (!is.null(col) && col %in% names(out)) as.numeric(out[[col]]) else rep(default, n)
  }

  venues <- if (venue_col %in% names(out)) as.character(out[[venue_col]]) else rep(NA_character_, n)
  vmeta <- getExportedValue(sw_pkg, "sw_lookup_venue")(venues, sport = "afl")
  roof_type <- vmeta$roof_type
  elev <- ifelse(is.finite(vmeta$elevation_m), vmeta$elevation_m, 0.0)

  rain <- get_num(rain_col, 0.0)
  pre_rain <- if (!is.null(pre_rain_col) && pre_rain_col %in% names(out)) as.numeric(out[[pre_rain_col]]) else rep(0.0, n)
  temp <- get_num(temp_col, 16.0)
  wind <- get_num(wind_col, 12.0)
  rh <- get_num(humidity_col, 65.0)

  closed <- getExportedValue(sw_pkg, "sw_is_roof_closed")(roof_type, rain)
  eff_roof <- ifelse(closed, "indoor", roof_type)
  wb <- getExportedValue(sw_pkg, "sw_wet_ball_index")(pre_rain_6h_mm = pre_rain, match_rain_mm = rain, roof_type = roof_type)
  wh <- getExportedValue(sw_pkg, "sw_wind_heat_stress")(temp_c = temp, rel_humidity = rh, wind_kmh = wind, roof_type = eff_roof)
  air <- getExportedValue(sw_pkg, "sw_air_density_index")(temp_c = temp, rel_humidity = rh, elevation_m = elev)

  out$roof_closed <- closed
  out$wet_ball_index <- wb
  out$wind_disruption <- wh$wind_disruption
  out$heat_stress_c <- wh$heat_stress_c
  out$carry_index <- air$carry_index
  out
}
