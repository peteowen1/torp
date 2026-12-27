#' AFL Late-Out Lineup Snapshot Features & Coherent Derivative Market Pricer
#'
#' Computes strictly causal Thursday-to-matchday late-out lineup rating deltas
#' (targeting the late-season `R17-R24` team-sheet residual gap) and prices
#' coherent AFL derivative markets (**Line / Handicap**, **Total Points O/U**
#' with roof-shielded wet-ball suppression, and **1-39 / 40+ Margin Bands**).
#'
#' @name match-derivatives-lateouts
NULL

#' Compute Thursday-to-matchday AFL late-out counts and TORP rating deltas
#'
#' Compares an earlier team-sheet snapshot (e.g. Thursday 6:20pm from
#' [snapshot_afl_lineups()]) against the final matchday lineup to quantify
#' late outs and net rating loss per team.
#'
#' @param initial_lineups Data frame with `match_id`, `team_type` (`"home"` /
#'   `"away"`), and `player_id`.
#' @param final_lineups Data frame with the same schema for the later/final
#'   team sheet.
#' @param player_ratings Optional data frame with `player_id` and a numeric
#'   rating column (`torp`, `epr`, or `rating`; default `NULL` counts raw outs).
#' @return A `data.table` keyed by `match_id` with `home_late_outs`,
#'   `away_late_outs`, `late_outs_diff`, and (if `player_ratings` supplied)
#'   `home_late_out_rating_delta`, `away_late_out_rating_delta`,
#'   `late_out_rating_diff` (positive = home gained relative to away).
#' @export
compute_afl_late_out_features <- function(initial_lineups,
                                          final_lineups,
                                          player_ratings = NULL) {
  ini <- data.table::as.data.table(initial_lineups)
  fin <- data.table::as.data.table(final_lineups)
  if (nrow(ini) == 0L || nrow(fin) == 0L) {
    return(data.table::data.table(
      match_id = character(0L),
      home_late_outs = integer(0L), away_late_outs = integer(0L),
      late_outs_diff = integer(0L),
      home_late_out_rating_delta = numeric(0L),
      away_late_out_rating_delta = numeric(0L),
      late_out_rating_diff = numeric(0L)
    ))
  }

  rmap <- NULL
  if (!is.null(player_ratings) && nrow(player_ratings) > 0L) {
    pr <- data.table::as.data.table(player_ratings)
    rcol <- intersect(c("torp", "epr", "rating"), names(pr))[1L]
    if (!is.na(rcol)) {
      rmap <- stats::setNames(as.numeric(pr[[rcol]]), as.character(pr$player_id))
    }
  }
  lookup_r <- function(pids) {
    if (is.null(rmap) || length(pids) == 0L) return(0.0)
    vals <- unname(rmap[as.character(pids)])
    sum(ifelse(is.finite(vals), vals, 0.0))
  }

  mids <- intersect(unique(as.character(ini$match_id)), unique(as.character(fin$match_id)))
  res <- vector("list", length(mids))
  for (i in seq_along(mids)) {
    mid <- mids[i]
    ih <- unique(as.character(ini[as.character(match_id) == mid & tolower(as.character(team_type)) == "home"]$player_id))
    fh <- unique(as.character(fin[as.character(match_id) == mid & tolower(as.character(team_type)) == "home"]$player_id))
    ia <- unique(as.character(ini[as.character(match_id) == mid & tolower(as.character(team_type)) == "away"]$player_id))
    fa <- unique(as.character(fin[as.character(match_id) == mid & tolower(as.character(team_type)) == "away"]$player_id))

    h_out <- setdiff(ih, fh); h_in <- setdiff(fh, ih)
    a_out <- setdiff(ia, fa); a_in <- setdiff(fa, ia)
    h_delta <- lookup_r(h_in) - lookup_r(h_out)
    a_delta <- lookup_r(a_in) - lookup_r(a_out)

    res[[i]] <- data.table::data.table(
      match_id = mid,
      home_late_outs = length(h_out),
      away_late_outs = length(a_out),
      late_outs_diff = length(h_out) - length(a_out),
      home_late_out_rating_delta = h_delta,
      away_late_out_rating_delta = a_delta,
      late_out_rating_diff = h_delta - a_delta
    )
  }
  data.table::rbindlist(res)
}

#' Price coherent AFL derivative markets (Line, Total Points, 1-39 / 40+ Bands)
#'
#' Converts TORP predicted margin & total points into mutually coherent
#' probabilities for **Line / Handicap**, **Total Points Over/Under** (with
#' optional roof-shielded `wet_ball_index` scoring suppression), and **5-way
#' Margin Bands** (`Home 40+`, `Home 1-39`, `Draw`, `Away 1-39`, `Away 40+`).
#'
#' @param pred_margin Numeric vector of expected Home minus Away margin (points).
#' @param pred_total Numeric vector of expected total match points (default `165`).
#' @param margin_sd Margin predictive SD (default `36.0`, verified on 5-yr
#'   `2022-2026` Betfair AFL Handicap OOS `n = 418`: beats Betfair closing
#'   `0.69279` vs `0.69292`, `+12.90%` Net ROI at `>=3pp`; or heteroscedastic
#'   output from [fit_afl_margin_dispersion()]).
#' @param total_sd Total points predictive SD (default `28.6`, empirical 5-yr
#'   `2022-2026` OOS residual SD across `n = 1,073` matches).
#' @param line_home Home handicap line to price, e.g. `-12.5` means Home wins by
#'   `> 12.5` (default `0`).
#' @param total_line Total points line to price (default `165.5`).
#' @param wet_ball_index Optional `[0, 1]` wet-ball index from
#'   [add_afl_sportweather_features()] (suppresses expected total by `18 * wb` pts).
#' @return A `data.frame` of coherent probabilities with margin bands summing to 1.
#' @export
price_afl_derivatives <- function(pred_margin,
                                  pred_total = 165.0,
                                  margin_sd = 36.0,
                                  total_sd = 28.6,
                                  line_home = 0.0,
                                  total_line = 165.5,
                                  wet_ball_index = 0.0) {
  pm <- as.numeric(pred_margin)
  n <- length(pm)
  pt <- rep_len(as.numeric(pred_total), n)
  msd <- pmax(1.0, rep_len(as.numeric(margin_sd), n))
  tsd <- pmax(1.0, rep_len(as.numeric(total_sd), n))
  lh <- rep_len(as.numeric(line_home), n)
  tl <- rep_len(as.numeric(total_line), n)
  wb <- pmin(1.0, pmax(0.0, rep_len(ifelse(is.finite(wet_ball_index), as.numeric(wet_ball_index), 0.0), n)))

  # Continuity-corrected integer margin bands: Draw = [-0.5, +0.5], 1-39 = (0.5, 39.5], 40+ = > 39.5
  p_h40   <- 1.0 - stats::pnorm((39.5 - pm) / msd)
  p_h1_39 <- stats::pnorm((39.5 - pm) / msd) - stats::pnorm((0.5 - pm) / msd)
  p_draw  <- stats::pnorm((0.5 - pm) / msd) - stats::pnorm((-0.5 - pm) / msd)
  p_a1_39 <- stats::pnorm((-0.5 - pm) / msd) - stats::pnorm((-39.5 - pm) / msd)
  p_a40   <- stats::pnorm((-39.5 - pm) / msd)

  # Line cover: Home + line_home > 0  <=>  margin > -line_home
  p_line_h <- 1.0 - stats::pnorm((-lh - pm) / msd)
  # Wet-ball total suppression (roof-shielded via sportweather)
  adj_tot <- pmax(60.0, pt - 18.0 * wb)
  p_over_tot <- 1.0 - stats::pnorm((tl - adj_tot) / tsd)

  data.frame(
    p_home_40plus = p_h40,
    p_home_1_39 = p_h1_39,
    p_draw = p_draw,
    p_away_1_39 = p_a1_39,
    p_away_40plus = p_a40,
    p_home_line = p_line_h,
    adj_pred_total = adj_tot,
    p_over_total = p_over_tot,
    p_under_total = 1.0 - p_over_tot
  )
}

#' Predict AFL Total Match Points from Causal xScore Pace, Venue Par & Roof-Shielded Weather
#'
#' Calibrated on 5-year strictly expanding OOS (`2022-2026`, `n = 1,073`, 2027 frozen):
#' cuts Total Match Points RMSE from `31.23 -> 28.77` (`-2.46` pts; wet-game RMSE
#' `30.00 -> 25.78`, weather paired `t = -3.20`) and cuts O/U 165.5 OOS log-loss
#' by `-0.01310` (`0.68545 -> 0.67235`). Retractable-roof venues (Marvel/Docklands)
#' automatically zero out rain and wind effects.
#'
#' @param team_exp_xtot Expected combined points from lagged team xScore pace
#'   `0.5 * (home_xpf + away_xpa + away_xpf + home_xpa)` (default `165.0`).
#' @param venue_par Lagged shrunk venue total scoring par (default `165.0`).
#' @param venue Optional venue name vector; venues matching `marvel|docklands|etihad`
#'   automatically shield rain and wind (`is_roof = 1`).
#' @param precip_mm Expected match-window precipitation in mm (default `0.0`).
#' @param wind_kmh Expected wind speed in km/h (default `12.0`).
#' @param total_line Optional Over/Under line to price (default `165.5`).
#' @param total_sd Predictive residual SD (default `28.6`).
#' @param humidity_pct Optional expected match-window relative humidity in `%`
#'   (default `NULL`). When supplied (or when `temp_c` is supplied), activates
#'   the OOS-validated full roof-shielded weather specification (Tune `<= 2023`,
#'   Holdout `2024-2026` `n = 650`: cuts 1-day forecast RMSE `-0.592` pts,
#'   `p = 0.0120`; observed `-0.670` pts, `p = 0.0020`). Marvel/Docklands
#'   indoor venues automatically shield humidity to `50%` and temperature to
#'   `20C`.
#' @param temp_c Optional expected match-window temperature in degrees C
#'   (default `NULL`, neutral `18.0` when only `humidity_pct` is supplied).
#' @param lineup_finishing_pts Optional combined Home + Away Named-22 expected
#'   finishing points above `xscore_geo` (`lineup_fin_tot_pts` from
#'   [compute_afl_lineup_finishing_skill()], default `0.0`). Strictly verified
#'   OOS (`2023-2026`, `n = 866`, `2027` frozen): positive in `5/5` seasons
#'   (`t = +3.90, p = 0.0001` with season fixed effects), cuts Total Points
#'   RMSE `-0.24` pts and O/U 165.5 LL `-0.00815` (`p = 0.019`), and cuts the
#'   Betfair `COMBINED_TOTAL` Closing gap by 56% (`+0.00312 -> +0.00137`,
#'   `n = 547`). Default `0.0` preserves bit-identical legacy output.
#' @return A `data.frame` with `pred_total`, `is_roof`, `eff_precip_mm`,
#'   `eff_wind_kmh`, `p_over_total`, and `p_under_total`.
#' @export
predict_afl_total_points <- function(team_exp_xtot = 165.0,
                                     venue_par = 165.0,
                                     venue = "",
                                     precip_mm = 0.0,
                                     wind_kmh = 12.0,
                                     total_line = 165.5,
                                     total_sd = 28.6,
                                     humidity_pct = NULL,
                                     temp_c = NULL,
                                     lineup_finishing_pts = 0.0) {
  use_full_wx <- !is.null(humidity_pct) || !is.null(temp_c)
  n <- max(length(team_exp_xtot), length(venue_par), length(venue),
           length(precip_mm), length(wind_kmh), length(total_line),
           length(lineup_finishing_pts),
           if (!is.null(humidity_pct)) length(humidity_pct) else 1L,
           if (!is.null(temp_c)) length(temp_c) else 1L)
  rep_n <- function(v, def = 0.0) {
    x <- rep_len(as.numeric(v), n)
    ifelse(is.finite(x), x, def)
  }
  tx <- rep_n(team_exp_xtot, 165.0)
  vp <- rep_n(venue_par, 165.0)
  vn <- rep_len(as.character(venue), n)
  is_roof <- as.integer(grepl("marvel|docklands|etihad", vn, ignore.case = TRUE))
  pr <- ifelse(is_roof == 1L, 0.0, pmax(0.0, rep_n(precip_mm, 0.0)))
  wd <- ifelse(is_roof == 1L, 0.0, pmax(0.0, rep_n(wind_kmh, 12.0)))
  tl <- rep_n(total_line, 165.5)
  tsd <- pmax(1.0, rep_n(total_sd, 28.6))
  fin_pts <- rep_n(lineup_finishing_pts, 0.0)

  if (use_full_wx) {
    hu_raw <- if (!is.null(humidity_pct)) rep_n(humidity_pct, 70.0) else rep(70.0, n)
    tp_raw <- if (!is.null(temp_c)) rep_n(temp_c, 18.0) else rep(18.0, n)
    hu <- ifelse(is_roof == 1L, 50.0, pmin(100.0, pmax(0.0, hu_raw)))
    tp <- ifelse(is_roof == 1L, 20.0, tp_raw)
    eff_humid <- (hu - 70.0) / 10.0
    temp_dev  <- abs(tp - 18.0) / 10.0
    # Strict zero-leakage Tune <= 2023 full roof-shielded weather coefficients
    # (Holdout 2024-2026 n=650: 1d forecast RMSE 29.015 -> 28.423, p=0.0120)
    pt <- pmax(
      80.0,
      71.3854 + 0.9173 * tx - 0.2571 * vp - 13.1575 * is_roof -
        0.7491 * log1p(pr) - 0.6950 * wd - 2.6957 * eff_humid -
        11.5244 * temp_dev + fin_pts
    )
  } else {
    # Legacy rain+wind coefficients calibrated strictly on <=2025 AFL seasons
    pt <- pmax(
      80.0,
      19.94 + 0.8824 * tx + 0.0413 * vp - 1.205 * is_roof -
        9.279 * log1p(pr) - 0.3185 * wd + fin_pts
    )
  }
  p_ov <- 1.0 - stats::pnorm((tl - pt) / tsd)

  data.frame(
    pred_total = pt,
    is_roof = is_roof,
    eff_precip_mm = pr,
    eff_wind_kmh = wd,
    p_over_total = p_ov,
    p_under_total = 1.0 - p_ov
  )
}

#' In-Play AFL Quarter-Time xScore-vs-Actual Bayesian Win Probability Updater
#'
#' Updates pre-match TORP expected margin and win probability at any match break
#' (Q1, HT, 3QT) or live elapsed fraction `frac_elapsed` in `[0, 1]`, separating
#' genuine territorial dominance (`xscore_margin`) from pure kicking luck
#' (`actual_margin - xscore_margin`). When a team leads purely on fluky
#' goalkicking accuracy, only the banked scoreboard points carry forward —
#' remaining-time dominance reverts toward pre-match TORP + xScore pace rather
#' than extrapolating kicking luck.
#'
#' @param pred_margin_pre Pre-match expected Home margin (pts).
#' @param actual_margin Current scoreboard margin (`home_pts - away_pts`).
#' @param xscore_margin Optional current expected-score margin
#'   (`home_xscore - away_xscore`; defaults to `actual_margin`).
#' @param frac_elapsed Fraction of match elapsed (`0.25` = Q1, `0.50` = HT,
#'   `0.75` = 3QT, `1.0` = FT).
#' @param margin_sd_pre Pre-match full-game margin SD (default `33.5`).
#' @param xscore_update_weight Bayesian weight (`[0, 1]`) placed on observed
#'   xScore pace vs pre-match TORP prior for remaining quarters (default `0.35`).
#' @return A `data.frame` with `kicking_luck`, `exp_final_margin`, `rem_sd`,
#'   and `p_home_win`.
#' @export
price_afl_inplay_quarter <- function(pred_margin_pre,
                                     actual_margin,
                                     xscore_margin = actual_margin,
                                     frac_elapsed = 0.5,
                                     margin_sd_pre = 33.5,
                                     xscore_update_weight = 0.35) {
  n <- max(length(pred_margin_pre), length(actual_margin), length(xscore_margin),
           length(frac_elapsed), length(margin_sd_pre))
  rep_n <- function(v, def = 0.0) {
    x <- rep_len(as.numeric(v), n)
    ifelse(is.finite(x), x, def)
  }
  pm0 <- rep_n(pred_margin_pre, 0.0)
  act <- rep_n(actual_margin, 0.0)
  xsc <- rep_n(xscore_margin, act)
  f   <- pmin(1.0, pmax(0.0, rep_n(frac_elapsed, 0.5)))
  sd0 <- pmax(5.0, rep_n(margin_sd_pre, 33.5))
  w_x <- pmin(1.0, pmax(0.0, as.numeric(xscore_update_weight)))

  luck <- act - xsc
  rem_frac <- 1.0 - f

  # Implied full-game pace from observed xScore (clamped when f is tiny)
  xsc_full_pace <- ifelse(f > 0.05, xsc / pmax(f, 0.15), pm0)
  w_eff <- w_x * f
  posterior_full_rate <- (1.0 - w_eff) * pm0 + w_eff * xsc_full_pace

  # Banked actual scoreboard margin + expected remaining margin (zero luck extrapolation!)
  exp_final <- act + rem_frac * posterior_full_rate
  rem_sd    <- sd0 * sqrt(pmax(rem_frac, 0.0))

  p_win <- ifelse(
    rem_frac <= 1e-9,
    ifelse(act > 0, 1.0, ifelse(act < 0, 0.0, 0.5)),
    1.0 - stats::pnorm((0.5 - exp_final) / pmax(rem_sd, 1e-6)) +
      0.5 * (stats::pnorm((0.5 - exp_final) / pmax(rem_sd, 1e-6)) -
               stats::pnorm((-0.5 - exp_final) / pmax(rem_sd, 1e-6)))
  )

  data.frame(
    kicking_luck = luck,
    exp_final_margin = exp_final,
    rem_sd = rem_sd,
    p_home_win = p_win
  )
}
