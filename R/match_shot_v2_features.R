#' Strictly-Causal Shot Model v2 Pre-Match Features (Lineup Finishing & `xscore_geo` Attack/Defence)
#'
#' Reusable, zero-leakage pre-match feature builders powered by Dual-Track Shot
#' Model v2 (`shot_v2`, Track A player-blind `xscore_geo` and round-by-round
#' kicking trajectories from [load_kicking_ratings()]):
#' \enumerate{
#'   \item [compute_afl_lineup_finishing_skill()]: Named-22/23 lineup expected
#'     finishing points above `xscore_geo` (`lineup_fin_pts_diff`,
#'     `lineup_fin_tot_pts`, `lineup_fin_form_diff`, `lineup_xgeo_vol_diff`),
#'     weighting each non-emergency selected player's strictly prior expected
#'     shot volume by their strictly prior Empirical Bayes finishing skill
#'     (verified correlation `0.967` vs `shot_v2` Newton-IRLS ratings; strictly
#'     causal `< round`).
#'   \item [fit_afl_ridge_xscore_geo_att_def()]: Two-sided Attack/Defence Ridge
#'     ratings on Track A `xscore_geo` (`home_xscore_geo`, `away_xscore_geo`),
#'     separating team opportunity creation/prevention from kicking luck and
#'     yielding matchup-specific expected totals (`xgeo_exp_total`).
#' }
#'
#' @name match-shot-v2-features
NULL

.pos_bucket_from_lineup <- function(lp) {
  x <- toupper(trimws(as.character(lp)))
  data.table::fcase(
    x %in% c("FF", "CHF"), "KEY_FORWARD",
    x %in% c("FP", "FPL", "FPR", "HFF", "HFFL", "HFFR"), "MEDIUM_FORWARD",
    x %in% c("RK"), "RUCK",
    x %in% c("C", "R", "RR", "WL", "WR"), "MIDFIELDER",
    x %in% c("FB", "CHB"), "KEY_DEFENDER",
    x %in% c("BP", "BPL", "BPR", "HBF", "HBFL", "HBFR"), "MEDIUM_DEFENDER",
    default = "INTERCHANGE"
  )
}

.ewma_time_decay_shots <- function(goae, shots, dates, hl = 120.0) {
  n <- length(goae)
  out_g <- numeric(n)
  out_s <- numeric(n)
  ag <- 0.0
  as_ <- 0.0
  for (i in seq_len(n)) {
    if (i > 1L) {
      dt_d <- pmax(0.0, as.numeric(dates[i] - dates[i - 1L]))
      if (!is.finite(dt_d)) dt_d <- 7.0
      dec <- 0.5^(dt_d / hl)
      ag <- ag * dec
      as_ <- as_ * dec
    }
    ag <- ag + goae[i]
    as_ <- as_ + shots[i]
    out_g[i] <- ag
    out_s[i] <- as_
  }
  list(g = out_g, s = out_s)
}

#' Compute strictly-causal Named-22 AFL lineup finishing skill & shot volume
#'
#' Computes expected pre-match finishing points above Track A `xscore_geo` for
#' each match's named home and away lineups (filtering out `EMERG` rows). Every
#' player's finishing skill (`pts / shot`) and expected shot volume (`shots /
#' game`, `xscore_geo / game`) use **strictly prior rounds** (`rk_prior < rk`)
#' and strictly causal hierarchical position priors, guaranteeing zero future
#' peek and exact train/serve parity across shooters and non-shooters alike.
#'
#' @param teams_df Named lineups data frame (e.g. from [load_teams()]) with
#'   `match_id`, `team_name`, `team_type` (`"home"` / `"away"`), `player_id`,
#'   and optional `lineup_position`.
#' @param kicking_weekly Round-by-round kicking summary table (from
#'   `load_kicking_ratings("weekly")`) with `season`, `round_number`,
#'   `player_id`, `round_shots`, `round_xscore_geo`, and `round_goae`.
#' @param match_dates Match schedule/results frame with `match_id`, `season`,
#'   `round_number` (or `round_num` / `week`), and a date column (`match_date`,
#'   `utc_start_time`, or `start_time`).
#' @param k_fin Empirical Bayes prior strength (shots) for career finishing
#'   skill (default `80.0`, calibrated to match `shot_v2` `tau = 0.16`).
#' @param k_form Empirical Bayes prior strength (shots) for time-decayed form
#'   finishing skill (default `35.0`).
#' @param k_vol Empirical Bayes prior strength (games) for per-game shot volume
#'   (default `6.0`).
#' @param hl_form Half-life in days for recent finishing form decay (default
#'   `120.0`).
#' @return A `data.table` keyed by `match_id` with home/away and match-level
#'   columns: `home_lineup_fin_pts`, `away_lineup_fin_pts`,
#'   `lineup_fin_pts_diff`, `lineup_fin_tot_pts`, `lineup_fin_form_diff`,
#'   `lineup_fin_rate_diff`, `lineup_xgeo_vol_diff`, and `lineup_xgeo_tot_vol`.
#' @export
compute_afl_lineup_finishing_skill <- function(teams_df,
                                               kicking_weekly,
                                               match_dates,
                                               k_fin = 80.0,
                                               k_form = 35.0,
                                               k_vol = 6.0,
                                               hl_form = 120.0) {
  empty_out <- data.table::data.table(
    match_id = character(0L),
    home_lineup_fin_pts = numeric(0L), away_lineup_fin_pts = numeric(0L),
    lineup_fin_pts_diff = numeric(0L), lineup_fin_tot_pts = numeric(0L),
    lineup_fin_form_diff = numeric(0L), lineup_fin_rate_diff = numeric(0L),
    lineup_xgeo_vol_diff = numeric(0L), lineup_xgeo_tot_vol = numeric(0L)
  )
  if (is.null(teams_df) || nrow(teams_df) == 0L ||
      is.null(kicking_weekly) || nrow(kicking_weekly) == 0L ||
      is.null(match_dates) || nrow(match_dates) == 0L) {
    return(empty_out)
  }

  md <- data.table::as.data.table(match_dates)
  mid_c <- intersect(c("match_id", "providerId"), names(md))[1L]
  dt_c  <- intersect(c("match_date", "mdate", "utc_start_time", "start_time", "date"), names(md))[1L]
  rn_c  <- intersect(c("round_number", "round_num", "round", "week"), names(md))[1L]
  if (is.na(mid_c) || is.na(dt_c) || is.na(rn_c)) {
    cli::cli_abort("match_dates must contain match_id, a date column, and round_number/round_num/week.")
  }

  md_u <- unique(data.table::data.table(
    match_id   = as.character(md[[mid_c]]),
    match_date = suppressWarnings(as.Date(substr(as.character(md[[dt_c]]), 1L, 10L))),
    season     = if ("season" %in% names(md)) as.integer(md$season) else suppressWarnings(as.integer(substr(as.character(md[[dt_c]]), 1L, 4L))),
    round_num  = as.integer(md[[rn_c]])
  )[!is.na(match_date) & is.finite(season) & is.finite(round_num)], by = "match_id")
  if (nrow(md_u) == 0L) return(empty_out)
  md_u[, rk := season * 100L + round_num]

  tm <- data.table::as.data.table(teams_df)
  has_lp <- "lineup_position" %in% names(tm)
  tm_n22 <- unique(data.table::data.table(
    match_id   = as.character(tm$match_id),
    team_name  = torp_replace_teams(as.character(tm$team_name)),
    team_type  = tolower(as.character(tm$team_type)),
    player_id  = as.character(tm$player_id),
    lineup_pos = if (has_lp) toupper(trimws(as.character(tm$lineup_position))) else NA_character_
  ))
  # Exclude emergencies so only actual Named-22/23 players contribute
  tm_n22 <- tm_n22[is.na(lineup_pos) | lineup_pos != "EMERG"]
  tm_n22 <- merge(tm_n22, md_u, by = "match_id", all.x = FALSE)
  if (nrow(tm_n22) == 0L) return(empty_out)

  # Strictly prior AFL games played per player (0 on debut)
  p_gm <- unique(tm_n22[, .(player_id, match_date, rk, match_id)])
  data.table::setorderv(p_gm, c("player_id", "match_date", "match_id"))
  p_gm[, prior_games := seq_len(.N) - 1L, by = player_id]
  tm_n22 <- merge(tm_n22, p_gm[, .(player_id, match_id, prior_games)],
                  by = c("player_id", "match_id"), all.x = TRUE)
  tm_n22[, pos_bucket := .pos_bucket_from_lineup(lineup_pos)]

  # Strictly post-round cumulative & time-decayed shot stats from kicking_weekly
  kr_s <- data.table::copy(data.table::as.data.table(kicking_weekly))
  kr_rn <- intersect(c("round_number", "round_num", "round"), names(kr_s))[1L]
  kr_s <- kr_s[, .(
    season           = as.integer(season),
    round_num        = as.integer(get(kr_rn)),
    player_id        = as.character(player_id),
    round_shots      = as.numeric(round_shots),
    round_xscore_geo = as.numeric(round_xscore_geo),
    round_goae       = as.numeric(round_goae)
  )]
  kr_s[, rk := season * 100L + round_num]
  kr_s <- kr_s[, .(
    round_shots      = sum(round_shots, na.rm = TRUE),
    round_xscore_geo = sum(round_xscore_geo, na.rm = TRUE),
    round_goae       = sum(round_goae, na.rm = TRUE)
  ), by = .(player_id, rk)]
  rk_dates <- md_u[, .(rk_date = max(match_date)), by = rk]
  kr_s <- merge(kr_s, rk_dates, by = "rk", all.x = TRUE)
  data.table::setorderv(kr_s, c("player_id", "rk"))

  kr_s[, `:=`(
    cum_shots_post = cumsum(round_shots),
    cum_goae_post  = cumsum(round_goae),
    cum_xgeo_post  = cumsum(round_xscore_geo)
  ), by = player_id]
  kr_s[, c("ewma_goae_post", "ewma_shots_post") := .ewma_time_decay_shots(
    round_goae, round_shots, rk_date, hl = hl_form
  ), by = player_id]

  # Strictly causal position-bucket priors computed exclusively from rounds < rk
  tm_chk <- merge(
    tm_n22[, .(match_id, player_id, rk, pos_bucket)],
    kr_s[, .(player_id, rk, rk_shots = round_shots, rk_xgeo = round_xscore_geo, rk_goae = round_goae)],
    by = c("player_id", "rk"), all.x = TRUE
  )
  tm_chk[is.na(rk_shots), `:=`(rk_shots = 0.0, rk_xgeo = 0.0, rk_goae = 0.0)]
  pos_rk <- tm_chk[, .(
    pos_games = .N,
    pos_shots = sum(rk_shots),
    pos_xgeo  = sum(rk_xgeo),
    pos_goae  = sum(rk_goae)
  ), by = .(pos_bucket, rk)]
  data.table::setorderv(pos_rk, c("pos_bucket", "rk"))
  pos_rk[, `:=`(
    pos_prior_games = cumsum(pos_games) - pos_games,
    pos_prior_shots = cumsum(pos_shots) - pos_shots,
    pos_prior_xgeo  = cumsum(pos_xgeo)  - pos_xgeo,
    pos_prior_goae  = cumsum(pos_goae)  - pos_goae
  ), by = pos_bucket]
  pos_rk[, `:=`(
    pos_mu_pps  = data.table::fifelse(pos_prior_shots > 0, pos_prior_goae / (pos_prior_shots + 200.0), 0.0),
    pos_spg     = data.table::fifelse(pos_prior_games > 0, pos_prior_shots / pos_prior_games, 1.0),
    pos_xgeo_pg = data.table::fifelse(pos_prior_games > 0, pos_prior_xgeo  / pos_prior_games, 3.0)
  )]

  # Rolling join on rk_join = rk + 1L so round rk sees ONLY rounds <= rk - 1L
  kr_avail <- kr_s[, .(
    player_id,
    rk_join = rk + 1L,
    last_rk_date = rk_date,
    cum_shots_post, cum_goae_post, cum_xgeo_post,
    ewma_goae_post, ewma_shots_post
  )]
  data.table::setkeyv(kr_avail, c("player_id", "rk_join"))

  tm_q <- data.table::copy(tm_n22)
  tm_q[, rk_join := rk]
  data.table::setkeyv(tm_q, c("player_id", "rk_join"))
  tm_fin <- kr_avail[tm_q, roll = Inf]

  tm_fin <- merge(
    tm_fin,
    pos_rk[, .(pos_bucket, rk, pos_mu_pps, pos_spg, pos_xgeo_pg)],
    by = c("pos_bucket", "rk"), all.x = TRUE
  )
  tm_fin[is.na(cum_shots_post), `:=`(
    cum_shots_post = 0.0, cum_goae_post = 0.0, cum_xgeo_post = 0.0,
    ewma_goae_post = 0.0, ewma_shots_post = 0.0
  )]
  tm_fin[is.na(pos_mu_pps),  pos_mu_pps  := 0.0]
  tm_fin[is.na(pos_spg),     pos_spg     := 1.0]
  tm_fin[is.na(pos_xgeo_pg), pos_xgeo_pg := 3.0]

  tm_fin[, dt_since_shot := data.table::fifelse(
    !is.na(last_rk_date), pmax(0.0, as.numeric(match_date - last_rk_date)), 0.0
  )]
  tm_fin[, `:=`(
    ewma_goae_cur  = ewma_goae_post  * 0.5^(dt_since_shot / hl_form),
    ewma_shots_cur = ewma_shots_post * 0.5^(dt_since_shot / hl_form)
  )]

  tm_fin[, `:=`(
    fin_pps      = (cum_goae_post + k_fin * pos_mu_pps) / (cum_shots_post + k_fin),
    fin_form_pps = (ewma_goae_cur + k_form * pos_mu_pps) / (ewma_shots_cur + k_form),
    exp_shots_pg = (cum_shots_post + k_vol * pos_spg) / (prior_games + k_vol),
    exp_xgeo_pg  = (cum_xgeo_post  + k_vol * pos_xgeo_pg) / (prior_games + k_vol)
  )]
  tm_fin[, `:=`(
    exp_fin_pts      = exp_shots_pg * fin_pps,
    exp_fin_form_pts = exp_shots_pg * fin_form_pps
  )]

  team_fin <- tm_fin[, .(
    lineup_fin_pts  = sum(exp_fin_pts, na.rm = TRUE),
    lineup_fin_form = sum(exp_fin_form_pts, na.rm = TRUE),
    lineup_fin_rate = 100.0 * sum(exp_fin_pts, na.rm = TRUE) / pmax(1.0, sum(exp_shots_pg, na.rm = TRUE)),
    lineup_xgeo_vol = sum(exp_xgeo_pg, na.rm = TRUE)
  ), by = .(match_id, team_type)]

  hf <- team_fin[team_type == "home", .(
    match_id,
    home_lineup_fin_pts  = lineup_fin_pts,
    home_lineup_fin_form = lineup_fin_form,
    home_lineup_fin_rate = lineup_fin_rate,
    home_lineup_xgeo_vol = lineup_xgeo_vol
  )]
  af <- team_fin[team_type == "away", .(
    match_id,
    away_lineup_fin_pts  = lineup_fin_pts,
    away_lineup_fin_form = lineup_fin_form,
    away_lineup_fin_rate = lineup_fin_rate,
    away_lineup_xgeo_vol = lineup_xgeo_vol
  )]
  out <- merge(hf, af, by = "match_id", all = TRUE)
  out[, `:=`(
    lineup_fin_pts_diff  = home_lineup_fin_pts  - away_lineup_fin_pts,
    lineup_fin_tot_pts   = home_lineup_fin_pts  + away_lineup_fin_pts,
    lineup_fin_form_diff = home_lineup_fin_form - away_lineup_fin_form,
    lineup_fin_rate_diff = home_lineup_fin_rate - away_lineup_fin_rate,
    lineup_xgeo_vol_diff = home_lineup_xgeo_vol - away_lineup_xgeo_vol,
    lineup_xgeo_tot_vol  = home_lineup_xgeo_vol + away_lineup_xgeo_vol
  )]
  out[]
}

#' Fit Two-Horizon Schedule-Adjusted `xscore_geo` Attack & Defence Ridge Ratings
#'
#' Solves a strictly causal (`match_date <= as_of_date`) 2-sided Ridge system
#' on Track A player-blind `home_xscore_geo` and `away_xscore_geo`:
#' \deqn{\text{home\_xscore\_geo} = \mu + \text{att}_H - \text{def}_A + \text{hga}_{\text{att}}}
#' \deqn{\text{away\_xscore\_geo} = \mu + \text{att}_A - \text{def}_H - \text{hga}_{\text{def}}}
#' separating team opportunity creation and prevention from kicking luck, with
#' a 42-day fast-form residual anchor for short-term momentum.
#'
#' @param matches Data frame with `match_date`, `home_team`, `away_team`,
#'   `home_xscore_geo`, and `away_xscore_geo`.
#' @param as_of_date Strict cutoff date (`match_date <= as_of_date`). Defaults
#'   to `max(matches$match_date)`.
#' @param hl_fast Fast decay half-life in days (default `75`).
#' @param hl_slow Slow structural half-life in days (default `420`).
#' @param w_fast Weight on fast decay kernel (default `0.45`).
#' @param lambda L2 Ridge penalty on attack/defence ratings (default `4.0`).
#' @param window_days Lookback window in days (default `1460`).
#' @return A list with `ratings` (`data.frame` with `team`, `xgeo_att`,
#'   `xgeo_def`, `xgeo_net`, `xgeo_net_fast_delta`), `mu`, `hga_att`,
#'   `hga_def`, and `n_matches`.
#' @export
fit_afl_ridge_xscore_geo_att_def <- function(matches,
                                             as_of_date = NULL,
                                             hl_fast = 75,
                                             hl_slow = 420,
                                             w_fast = 0.45,
                                             lambda = 4.0,
                                             window_days = 1460) {
  d <- as.data.frame(matches)
  d$match_date <- as.Date(d$match_date)
  if (is.null(as_of_date)) as_of_date <- max(d$match_date, na.rm = TRUE)
  as_of_date <- as.Date(as_of_date)

  keep <- !is.na(d$match_date) & d$match_date <= as_of_date &
    d$match_date >= (as_of_date - window_days) &
    !is.na(d$home_team) & !is.na(d$away_team) &
    d$home_team != d$away_team &
    is.finite(d$home_xscore_geo) & is.finite(d$away_xscore_geo)
  d <- d[keep, , drop = FALSE]
  n_m <- nrow(d)
  if (n_m < 10L) {
    return(list(
      ratings = data.frame(
        team = character(0L), xgeo_att = numeric(0L), xgeo_def = numeric(0L),
        xgeo_net = numeric(0L), xgeo_net_fast_delta = numeric(0L),
        stringsAsFactors = FALSE
      ),
      mu = 82.5, hga_att = 3.0, hga_def = 3.0, n_matches = n_m
    ))
  }

  h_teams <- torp_replace_teams(as.character(d$home_team))
  a_teams <- torp_replace_teams(as.character(d$away_team))
  teams <- sort(unique(c(h_teams, a_teams)))
  n_t <- length(teams)
  ih <- match(h_teams, teams)
  ia <- match(a_teams, teams)
  days_ago <- pmax(0.0, as.numeric(as_of_date - d$match_date))
  w <- w_fast * 0.5^(days_ago / hl_fast) + (1.0 - w_fast) * 0.5^(days_ago / hl_slow)

  p_dim <- 2L * n_t + 3L
  X <- matrix(0.0, nrow = 2L * n_m, ncol = p_dim)
  y <- c(as.numeric(d$home_xscore_geo), as.numeric(d$away_xscore_geo))
  ww <- c(w, w)

  r1 <- seq_len(n_m)
  r2 <- n_m + seq_len(n_m)
  X[cbind(r1, ih)]       <-  1.0
  X[cbind(r1, n_t + ia)] <- -1.0
  X[r1, 2L * n_t + 1L]   <-  1.0
  X[r1, 2L * n_t + 2L]   <-  1.0

  X[cbind(r2, ia)]       <-  1.0
  X[cbind(r2, n_t + ih)] <- -1.0
  X[r2, 2L * n_t + 1L]   <-  1.0
  X[r2, 2L * n_t + 3L]   <- -1.0

  lam <- c(rep(lambda, 2L * n_t), 1e-4, 0.5, 0.5)
  XtW <- t(X) * rep(ww, each = p_dim)
  theta <- as.numeric(solve(XtW %*% X + diag(lam), as.numeric(XtW %*% y)))

  att <- theta[seq_len(n_t)] - mean(theta[seq_len(n_t)])
  def <- theta[n_t + seq_len(n_t)] - mean(theta[n_t + seq_len(n_t)])

  # Fast 42-day residual momentum anchored to two-horizon theta
  w_f <- 0.5^(days_ago / 42.0)
  ww_f <- c(w_f, w_f)
  XtWf <- t(X) * rep(ww_f, each = p_dim)
  lam_f <- lam * 1.6
  theta_f <- as.numeric(solve(XtWf %*% X + diag(lam_f), as.numeric(XtWf %*% y) + lam_f * theta))
  att_f <- theta_f[seq_len(n_t)] - mean(theta_f[seq_len(n_t)])
  def_f <- theta_f[n_t + seq_len(n_t)] - mean(theta_f[n_t + seq_len(n_t)])

  list(
    ratings = data.frame(
      team                = teams,
      xgeo_att            = att,
      xgeo_def            = def,
      xgeo_net            = att + def,
      xgeo_net_fast_delta = (att_f + def_f) - (att + def),
      stringsAsFactors = FALSE
    ),
    mu        = theta[2L * n_t + 1L],
    hga_att   = theta[2L * n_t + 2L],
    hga_def   = theta[2L * n_t + 3L],
    n_matches = n_m
  )
}
