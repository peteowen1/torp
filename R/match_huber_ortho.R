#' AFL Pseudo-Huber Orthogonal Residual Head + Late-Season Shrinkage (m2 + H3)
#'
#' Production implementation of the AFL overnight autoresearch champion
#' (`9959166c`: `m2_huber_ortho_v7_epr` + `h3_late_season_shrink`), verified on
#' the locked 2025-2026 AFLM holdout (`n = 430` binary / `434` margin, trained
#' strictly on `<= 2024` with zero market inputs):
#' \itemize{
#'   \item Holdout binary Log-Loss: `0.529448 -> 0.517325` (`-0.012124`,
#'     season-round cluster bootstrap `p = 0.0270`).
#'   \item Brier Score: `0.179563 -> 0.174681`.
#'   \item Margin MAE: `25.936 -> 25.735` pts (RMSE `32.701 -> 32.545` pts).
#'   \item Betfair Match Odds Closing gap cut by 52.1 percent (`+0.01522 -> +0.00729`,
#'     `n = 105`) while retaining Betfair Handicap Closing edge (`-0.01168` vs
#'     market, `n = 102`).
#' }
#'
#' Architecture:
#' \enumerate{
#'   \item Seven strictly-causal orthogonal features built on top of the base
#'     TORP GAM predictions: `ridge_resid` (`ridge_margin - pred_margin`),
#'     `ridge_fast_diff`, `2 * tanh(z(conv_luck_diff) / 2)`, `cont4_diff`,
#'     `rook_diff`, `exp_diff`, and `epr_psr_diff` (`epr_diff - psr_diff`).
#'   \item Pseudo-Huber L2 continuous margin residual head (`delta = 35` pts)
#'     downweighting 80-120pt AFL junk-time blowouts; L2 penalty tuned via
#'     leave-one-season-out (LOSO) CV.
#'   \item Conservative Handicap margin head (`lam_hc = max(3 * lam_m, 900)`,
#'     6pt `tanh` cap) preserving line/handicap calibration.
#'   \item H3 late-season shrinkage layer (`round_num %in% 17:24`) fitting an
#'     L2-penalized offset logistic correction on `(is_late * lgt, is_late * cont4,
#'     is_late * rook)` via LOSO CV.
#'   \item Joint LOSO CV projection of denoised `dm_wp / sigma_base` into the
#'     WP logit on top of H3 with tuned `(wp_slope, logit_scale)`.
#' }
#'
#' @name match-huber-ortho
NULL

# Internal constants and numerical helpers ----

.AFL_HUBER_ORTHO_BASE_COLS <- c(
  "ridge_resid", "ridge_fast_diff", "conv_luck_diff",
  "cont4_diff", "rook_diff", "exp_diff", "epr_psr_diff"
)

.clip_ortho_prob <- function(p, eps = 1e-6) {
  p <- as.numeric(p)
  out <- pmin(1.0 - eps, pmax(eps, p))
  out[!is.finite(p)] <- NA_real_
  out
}

.softplus_stable <- function(eta) {
  ifelse(eta > 0, eta + log1p(exp(-eta)), log1p(exp(eta)))
}

.fit_pseudo_huber_l2 <- function(X_tr, r_tr, lam, delta = 35.0) {
  n <- length(r_tr)
  p <- ncol(X_tr)
  if (n == 0L || p == 0L) return(numeric(p))
  obj <- function(b) {
    e <- r_tr - as.numeric(X_tr %*% b)
    mean(delta^2 * (sqrt(1.0 + (e / delta)^2) - 1.0)) + (lam / (2.0 * n)) * sum(b^2)
  }
  grad <- function(b) {
    e <- r_tr - as.numeric(X_tr %*% b)
    g <- e / sqrt(1.0 + (e / delta)^2)
    -as.numeric(crossprod(X_tr, g)) / n + (lam / n) * b
  }
  stats::optim(rep(0.0, p), obj, grad, method = "BFGS")$par
}

.fit_offset_logit_l2 <- function(lgt_tr, X_tr, y_tr, lam) {
  n <- length(y_tr)
  p <- ncol(X_tr)
  if (n == 0L || p == 0L) return(numeric(p))
  obj <- function(b) {
    eta <- lgt_tr + as.numeric(X_tr %*% b)
    mean(.softplus_stable(eta) - y_tr * eta) + (lam / n) * sum(b^2)
  }
  grad <- function(b) {
    eta <- lgt_tr + as.numeric(X_tr %*% b)
    r <- (stats::plogis(eta) - y_tr) / n
    as.numeric(crossprod(X_tr, r)) + 2.0 * (lam / n) * b
  }
  stats::optim(rep(0.0, p), obj, grad, method = "BFGS")$par
}

.get_ortho_col_raw <- function(df, col) {
  n <- nrow(df)
  if (col == "epr_psr_diff") {
    if ("epr_psr_diff" %in% names(df)) {
      return(as.numeric(df$epr_psr_diff))
    }
    if (all(c("epr_diff", "psr_diff") %in% names(df))) {
      return(as.numeric(df$epr_diff) - as.numeric(df$psr_diff))
    }
    return(rep(NA_real_, n))
  }
  if (col %in% names(df)) {
    return(as.numeric(df[[col]]))
  }
  rep(NA_real_, n)
}

.extract_ortho_z_vec <- function(df, col, mu, sdv) {
  v <- .get_ortho_col_raw(df, col)
  m <- mu[[col]]
  s <- sdv[[col]]
  v[!is.finite(v)] <- m
  (v - m) / s
}

.build_ortho_design <- function(df, mu, sdv) {
  cbind(
    ridge_resid = .extract_ortho_z_vec(df, "ridge_resid", mu, sdv),
    ridge_fast  = .extract_ortho_z_vec(df, "ridge_fast_diff", mu, sdv),
    conv_clip   = 2.0 * tanh(.extract_ortho_z_vec(df, "conv_luck_diff", mu, sdv) / 2.0),
    cont4       = .extract_ortho_z_vec(df, "cont4_diff", mu, sdv),
    rook        = .extract_ortho_z_vec(df, "rook_diff", mu, sdv),
    exp         = .extract_ortho_z_vec(df, "exp_diff", mu, sdv),
    epr_psr     = .extract_ortho_z_vec(df, "epr_psr_diff", mu, sdv)
  )
}

.extract_round_num <- function(df) {
  if ("round_num" %in% names(df)) {
    return(as.numeric(df$round_num))
  }
  if ("round" %in% names(df)) {
    return(as.numeric(df$round))
  }
  if ("week" %in% names(df)) {
    return(as.numeric(df$week))
  }
  rep(NA_real_, nrow(df))
}

.build_h3_matrix <- function(df, c4_z, rk_z, late_rounds = 17:24) {
  lgt <- stats::qlogis(.clip_ortho_prob(df$pred_win))
  rn <- .extract_round_num(df)
  r_min <- min(late_rounds)
  r_max <- max(late_rounds)
  is_late <- as.numeric(is.finite(rn) & rn >= r_min & rn <= r_max)
  lgt_safe <- ifelse(is.finite(lgt), lgt, 0.0)
  X <- cbind(
    late_lgt   = is_late * lgt_safe,
    late_cont4 = is_late * c4_z,
    late_rook  = is_late * rk_z
  )
  list(lgt = lgt, X = X, is_late = is_late)
}

.make_cv_folds <- function(seasons_vec) {
  u_s <- sort(unique(seasons_vec[is.finite(seasons_vec)]))
  if (length(u_s) >= 2L) {
    return(lapply(u_s, function(s) which(seasons_vec == s)))
  }
  n <- length(seasons_vec)
  k <- min(5L, max(2L, n))
  fold_id <- ((seq_len(n) - 1L) %% k) + 1L
  lapply(seq_len(k), function(f) which(fold_id == f))
}

.parse_match_date_col <- function(df) {
  n <- nrow(df)
  out <- rep(as.Date(NA), n)
  for (col in c("mdate", "match_date", "utc_start_time", "start_time")) {
    if (col %in% names(df)) {
      cand <- suppressWarnings(as.Date(substr(as.character(df[[col]]), 1, 10)))
      fill <- is.na(out) & !is.na(cand)
      out[fill] <- cand[fill]
    }
  }
  out
}

# build_afl_huber_ortho_features ----

#' Build strictly-causal orthogonal features for the AFL Huber-Ortho head
#'
#' Computes the seven pre-game orthogonal differentials required by
#' [fit_afl_huber_ortho_head()] and [predict_afl_huber_ortho_head()] from
#' match predictions, historical results, expected scores, and named lineups:
#' `ridge_resid`, `ridge_fast_diff`, `conv_luck_diff`, `cont4_diff`,
#' `rook_diff`, `exp_diff`, and `epr_psr_diff`.
#'
#' All features are strictly causal:
#' \itemize{
#'   \item Two-horizon Ridge xScore ratings (`fit_afl_ridge_xscore()`) are
#'     fitted on weekly cutoffs (`as_of_date = week_start - 1L`) using only
#'     completed matches strictly prior to each week.
#'   \item Shot-accuracy mean reversion (`compute_afl_shot_accuracy_reversion()`)
#'     is strictly lagged and supports upcoming matches with `margin = NA`.
#'   \item Named-23 lineup continuity and rookie share
#'     (`compute_afl_lineup_continuity()`) use only strictly prior appearances.
#' }
#'
#' Team names across `preds_df`, `results_df`, and `teams_df` are normalised
#' internally via [torp_replace_teams()] so AFL API abbreviations and
#' Indigenous Round aliases align cleanly without altering original columns.
#'
#' @param preds_df Match-level predictions data frame containing `match_id`,
#'   `home_team`, `away_team`, `pred_margin`, `pred_win`, and a date column
#'   (`utc_start_time`, `start_time`, or `match_date`).
#' @param results_df Historical match results data frame (from `load_results()`).
#' @param xg_df Optional expected-score data frame (from `load_xg()`) containing
#'   `match_id` and `xscore_diff`.
#' @param teams_df Optional lineup data frame (from `load_teams()`) containing
#'   `match_id`, `team_name`, `team_type`, and `player_id`.
#' @param ridge_step_days Window width in days for weekly strictly-causal Ridge
#'   xScore refits (default `7L`).
#' @param hl_fast Fast form decay half-life in days (default `75`).
#' @param hl_slow Slow structural class half-life in days (default `420`).
#' @param w_fast Weight on fast kernel (default `0.45`).
#' @param ridge_lambda L2 Ridge penalty for `fit_afl_ridge_xscore()` (default `3.5`).
#' @param rookie_games Prior-games threshold for low-experience share (default `10L`).
#' @param window_matches Rolling lineup overlap window in matches (default `4L`).
#' @param conv_alpha EWMA smoothing weight for shot accuracy reversion (default `0.22`).
#' @param conv_min_games Minimum prior games before emitting `conv_luck_diff` (default `3L`).
#' @param use_joint_ridge If `TRUE`, replaces the margin-only two-horizon Ridge
#'   with the OOS-validated Joint Off/Def + Interstate/Venue Ridge
#'   ([fit_afl_joint_team_strength()]) for `ridge_margin` and `ridge_fast_diff`,
#'   and appends `joint_off_diff`, `joint_def_diff`, `joint_net_diff`, and
#'   `joint_pred_total` (default `FALSE` preserves legacy behavior).
#' @param joint_family Scoring family when `use_joint_ridge = TRUE` (default
#'   `"poisson"`).
#' @param joint_xscore_weight xScore blend weight when `use_joint_ridge = TRUE`
#'   (default `JOINT_TEAM_XSCORE_WEIGHT`).
#' @param joint_halflife_days Time-decay half-life in days when
#'   `use_joint_ridge = TRUE` (default `JOINT_TEAM_HALFLIFE_DAYS`).
#' @param joint_lambda_team Team Ridge penalty when `use_joint_ridge = TRUE`
#'   (default `JOINT_TEAM_LAMBDA`).
#' @param joint_include_venue_travel Include interstate/venue covariates when
#'   `use_joint_ridge = TRUE` (default `TRUE`).
#' @return A `data.table` with all columns of `preds_df` (same row count and
#'   row order) plus `ridge_margin`, `ridge_resid`, `ridge_fast_diff`,
#'   `conv_luck_diff`, `cont4_diff`, `rook_diff`, `exp_diff`, and `epr_psr_diff`
#'   (plus `joint_off_diff`, `joint_def_diff`, `joint_net_diff`, and
#'   `joint_pred_total` when `use_joint_ridge = TRUE`).
#' @export
build_afl_huber_ortho_features <- function(preds_df,
                                           results_df,
                                           xg_df = NULL,
                                           teams_df = NULL,
                                           ridge_step_days = 7L,
                                           hl_fast = 75,
                                           hl_slow = 420,
                                           w_fast = 0.45,
                                           ridge_lambda = 3.5,
                                           rookie_games = 10L,
                                           window_matches = 4L,
                                           conv_alpha = 0.22,
                                           conv_min_games = 3L,
                                           use_joint_ridge = FALSE,
                                           joint_family = "poisson",
                                           joint_xscore_weight = JOINT_TEAM_XSCORE_WEIGHT,
                                           joint_halflife_days = JOINT_TEAM_HALFLIFE_DAYS,
                                           joint_lambda_team = JOINT_TEAM_LAMBDA,
                                           joint_include_venue_travel = TRUE) {
  ev <- data.table::copy(data.table::as.data.table(preds_df))
  n_ev <- nrow(ev)
  if (n_ev == 0L) {
    for (cc in c("ridge_margin", .AFL_HUBER_ORTHO_BASE_COLS)) {
      ev[, (cc) := numeric(0L)]
    }
    return(ev[])
  }

  ev[, .ortho_row_id := seq_len(.N)]
  ev[, match_id := as.character(match_id)]
  ev[, .home_norm := torp_replace_teams(as.character(home_team))]
  ev[, .away_norm := torp_replace_teams(as.character(away_team))]
  ev[, .mdate := .parse_match_date_col(ev)]
  ev_ven_col <- intersect(c("venue_name", "venue"), names(ev))[1L]
  ev[, .venue_raw := if (!is.na(ev_ven_col)) as.character(ev[[ev_ven_col]]) else rep("", .N)]
  ev[, .venue_st := if ("venue_state" %in% names(ev)) as.character(ev$venue_state) else rep(NA_character_, .N)]

  # Drop pre-existing feature columns so joins never create .x/.y suffixes
  drop_existing <- intersect(
    c("ridge_margin", "ridge_resid", "ridge_fast_diff",
      "conv_luck_diff", "cont4_diff", "rook_diff", "exp_diff", "epr_psr_diff",
      if (isTRUE(use_joint_ridge)) c("joint_off_diff", "joint_def_diff", "joint_net_diff", "joint_pred_total")),
    names(ev)
  )
  if (length(drop_existing) > 0L) {
    ev[, (drop_existing) := NULL]
  }

  # 1. Completed match history (results + optional xScore)
  m_hist <- data.table::data.table(
    match_id = character(0L),
    match_date = as.Date(character(0L)),
    home_team = character(0L),
    away_team = character(0L),
    home_score = numeric(0L),
    away_score = numeric(0L),
    venue_name = character(0L),
    venue_state = character(0L),
    margin = numeric(0L),
    xmargin = numeric(0L),
    home_xscore = numeric(0L),
    away_xscore = numeric(0L),
    home_xmargin = numeric(0L)
  )

  if (!is.null(results_df) && nrow(results_df) > 0L) {
    res <- data.table::as.data.table(results_df)
    mid_col <- intersect(c("match_id", "providerId"), names(res))[1L]
    h_col <- intersect(c("home_team_name", "home_team"), names(res))[1L]
    a_col <- intersect(c("away_team_name", "away_team"), names(res))[1L]
    if (!is.na(mid_col) && !is.na(h_col) && !is.na(a_col)) {
      res_hs <- if ("home_score" %in% names(res)) as.numeric(res$home_score) else rep(NA_real_, nrow(res))
      res_as <- if ("away_score" %in% names(res)) as.numeric(res$away_score) else rep(NA_real_, nrow(res))
      res_margin <- if ("margin" %in% names(res)) {
        as.numeric(res$margin)
      } else if (all(c("home_score", "away_score") %in% names(res))) {
        res_hs - res_as
      } else {
        rep(NA_real_, nrow(res))
      }
      r_ven_col <- intersect(c("venue_name", "venue"), names(res))[1L]
      res_ven <- if (!is.na(r_ven_col)) as.character(res[[r_ven_col]]) else rep("", nrow(res))
      res_vst <- if ("venue_state" %in% names(res)) as.character(res$venue_state) else rep(NA_character_, nrow(res))
      res_date <- .parse_match_date_col(res)
      m_hist <- unique(data.table::data.table(
        match_id    = as.character(res[[mid_col]]),
        match_date  = res_date,
        home_team   = torp_replace_teams(as.character(res[[h_col]])),
        away_team   = torp_replace_teams(as.character(res[[a_col]])),
        home_score  = res_hs,
        away_score  = res_as,
        venue_name  = res_ven,
        venue_state = res_vst,
        margin      = res_margin
      )[is.finite(margin) & !is.na(match_date)], by = "match_id")
    }
  }

  if (nrow(m_hist) > 0L && !is.null(xg_df) && nrow(xg_df) > 0L) {
    xg <- data.table::as.data.table(xg_df)
    xg_mid <- intersect(c("match_id", "providerId"), names(xg))[1L]
    # Prefer Track A player-blind xscore_geo_diff (shot_v2) over legacy xscore_diff
    xg_diff <- intersect(c("xscore_geo_diff", "xscore_diff", "xmargin"), names(xg))[1L]
    xg_hx <- intersect(c("home_xscore_geo", "home_xscore"), names(xg))[1L]
    xg_ax <- intersect(c("away_xscore_geo", "away_xscore"), names(xg))[1L]
    if (!is.na(xg_mid) && (!is.na(xg_diff) || (!is.na(xg_hx) && !is.na(xg_ax)))) {
      xg_u <- unique(data.table::data.table(
        match_id    = as.character(xg[[xg_mid]]),
        xmargin     = if (!is.na(xg_diff)) as.numeric(xg[[xg_diff]]) else rep(NA_real_, nrow(xg)),
        home_xscore = if (!is.na(xg_hx)) as.numeric(xg[[xg_hx]]) else rep(NA_real_, nrow(xg)),
        away_xscore = if (!is.na(xg_ax)) as.numeric(xg[[xg_ax]]) else rep(NA_real_, nrow(xg))
      ), by = "match_id")
      m_hist <- merge(m_hist, xg_u, by = "match_id", all.x = TRUE)
    } else {
      m_hist[, `:=`(xmargin = NA_real_, home_xscore = NA_real_, away_xscore = NA_real_)]
    }
  } else {
    m_hist[, `:=`(xmargin = NA_real_, home_xscore = NA_real_, away_xscore = NA_real_)]
  }
  m_hist[, home_xmargin := data.table::fifelse(
    is.finite(xmargin), 0.65 * xmargin + 0.35 * margin, margin
  )]

  # Backfill missing ev$.mdate / venue from m_hist if needed
  if (nrow(m_hist) > 0L && anyNA(ev$.mdate)) {
    md_map <- stats::setNames(m_hist$match_date, m_hist$match_id)
    miss <- is.na(ev$.mdate)
    ev[miss, .mdate := unname(md_map[match_id])]
  }
  if (nrow(m_hist) > 0L && isTRUE(use_joint_ridge)) {
    v_miss <- !nzchar(ev$.venue_raw) | is.na(ev$.venue_raw)
    if (any(v_miss)) {
      v_map <- stats::setNames(m_hist$venue_name, m_hist$match_id)
      cand_v <- unname(v_map[ev$match_id[v_miss]])
      ev[v_miss, .venue_raw := ifelse(is.na(cand_v), "", cand_v)]
    }
    vs_miss <- is.na(ev$.venue_st) | !nzchar(ev$.venue_st)
    if (any(vs_miss)) {
      vs_map <- stats::setNames(m_hist$venue_state, m_hist$match_id)
      ev[vs_miss, .venue_st := unname(vs_map[match_id])]
    }
  }

  # 2. Strictly-causal lineup continuity & rookie share (cont4_diff, rook_diff, exp_diff)
  ev[, `:=`(cont4_diff = NA_real_, rook_diff = NA_real_, exp_diff = NA_real_)]
  if (!is.null(teams_df) && nrow(teams_df) > 0L &&
      all(c("match_id", "team_name", "team_type", "player_id") %in% names(teams_df))) {
    md_all <- unique(data.table::rbindlist(list(
      m_hist[, .(match_id, match_date)],
      ev[!is.na(.mdate), .(match_id, match_date = .mdate)]
    )), by = "match_id")
    if (nrow(md_all) > 0L) {
      tm_in <- data.table::as.data.table(teams_df)
      has_lp <- "lineup_position" %in% names(tm_in)
      tm_norm <- tm_in[, .(
        match_id        = as.character(match_id),
        team_name       = torp_replace_teams(as.character(team_name)),
        team_type       = tolower(as.character(team_type)),
        player_id       = as.character(player_id),
        lineup_position = if (has_lp) as.character(lineup_position) else NA_character_
      )]
      cont_dt <- compute_afl_lineup_continuity(
        tm_norm, md_all,
        rookie_games = rookie_games,
        window_matches = window_matches
      )
      if (nrow(cont_dt) > 0L) {
        idx <- match(ev$match_id, cont_dt$match_id)
        hit <- !is.na(idx)
        ev[hit, `:=`(
          cont4_diff = cont_dt$cont4_diff[idx[hit]],
          rook_diff  = cont_dt$rook_diff[idx[hit]],
          exp_diff   = cont_dt$exp_diff[idx[hit]]
        )]
      }
    }
  }

  # 3. Strictly-lagged shot accuracy mean reversion (conv_luck_diff)
  # Include upcoming matches from ev (with margin=NA, xmargin=NA) so they
  # inherit each team's latest strictly prior EWMA without leaking.
  ev[, conv_luck_diff := NA_real_]
  if (nrow(m_hist) > 0L) {
    extra_ev <- unique(ev[!match_id %in% m_hist$match_id & !is.na(.mdate), .(
      match_id   = match_id,
      match_date = .mdate,
      home_team  = .home_norm,
      away_team  = .away_norm,
      margin     = NA_real_,
      xmargin    = NA_real_
    )], by = "match_id")
    m_conv <- data.table::rbindlist(list(
      m_hist[, .(match_id, match_date, home_team, away_team, margin, xmargin)],
      extra_ev
    ), use.names = TRUE)
    conv_dt <- compute_afl_shot_accuracy_reversion(
      m_conv, alpha = conv_alpha, min_games = conv_min_games
    )
    if (nrow(conv_dt) > 0L) {
      idx <- match(ev$match_id, conv_dt$match_id)
      hit <- !is.na(idx)
      ev[hit, conv_luck_diff := conv_dt$conv_luck_diff[idx[hit]]]
    }
  }

  # 4. Strictly-causal weekly Ridge xScore (margin-only legacy OR joint Off/Def + Interstate/Venue)
  ev[, `:=`(ridge_margin = NA_real_, ridge_fast_diff = NA_real_)]
  if (isTRUE(use_joint_ridge)) {
    ev[, `:=`(
      joint_off_diff = NA_real_, joint_def_diff = NA_real_,
      joint_net_diff = NA_real_, joint_pred_total = NA_real_
    )]
  }
  valid_dates <- ev$.mdate[!is.na(ev$.mdate)]
  if (nrow(m_hist) >= 10L && length(valid_dates) > 0L) {
    d_min <- min(valid_dates)
    d_max <- max(valid_dates)
    step_str <- paste(as.integer(max(1L, ridge_step_days)), "days")
    wks <- seq(d_min, d_max, by = step_str)
    if (isTRUE(use_joint_ridge)) {
      prev_fit <- NULL
      r_parts <- vector("list", length(wks))
      for (i in seq_along(wks)) {
        d0 <- wks[i]
        d1 <- if (i < length(wks)) wks[i + 1L] else d_max + 1L
        sub_idx <- which(!is.na(ev$.mdate) & ev$.mdate >= d0 & ev$.mdate < d1)
        if (length(sub_idx) == 0L) next
        fit <- fit_afl_joint_team_strength(
          m_hist,
          as_of_date           = d0 - 1L,
          family               = joint_family,
          xscore_weight        = joint_xscore_weight,
          halflife_days        = joint_halflife_days,
          lambda_team          = joint_lambda_team,
          include_venue_travel = joint_include_venue_travel,
          warm_start           = prev_fit
        )
        if (fit$n_matches >= 6L) prev_fit <- fit
        inter <- .joint_resolve_interstate(
          home_team   = ev$.home_norm[sub_idx],
          away_team   = ev$.away_norm[sub_idx],
          venue       = ev$.venue_raw[sub_idx],
          venue_state = ev$.venue_st[sub_idx]
        )
        pr <- predict_afl_joint_match(
          fit             = fit,
          home_team       = ev$.home_norm[sub_idx],
          away_team       = ev$.away_norm[sub_idx],
          venue           = ev$.venue_raw[sub_idx],
          home_interstate = inter$home_interstate,
          away_interstate = inter$away_interstate
        )
        r_parts[[i]] <- data.table::data.table(
          .ortho_row_id    = ev$.ortho_row_id[sub_idx],
          ridge_margin     = pr$joint_pred_margin,
          ridge_fast_diff  = pr$joint_fast_diff,
          joint_off_diff   = pr$joint_off_diff,
          joint_def_diff   = pr$joint_def_diff,
          joint_net_diff   = pr$joint_net_diff,
          joint_pred_total = pr$joint_pred_total
        )
      }
      r_all <- data.table::rbindlist(r_parts)
      if (nrow(r_all) > 0L) {
        idx <- match(ev$.ortho_row_id, r_all$.ortho_row_id)
        hit <- !is.na(idx)
        ev[hit, `:=`(
          ridge_margin     = r_all$ridge_margin[idx[hit]],
          ridge_fast_diff  = r_all$ridge_fast_diff[idx[hit]],
          joint_off_diff   = r_all$joint_off_diff[idx[hit]],
          joint_def_diff   = r_all$joint_def_diff[idx[hit]],
          joint_net_diff   = r_all$joint_net_diff[idx[hit]],
          joint_pred_total = r_all$joint_pred_total[idx[hit]]
        )]
      }
    } else {
      r_parts <- lapply(seq_along(wks), function(i) {
        d0 <- wks[i]
        d1 <- if (i < length(wks)) wks[i + 1L] else d_max + 1L
        sub_idx <- which(!is.na(ev$.mdate) & ev$.mdate >= d0 & ev$.mdate < d1)
        if (length(sub_idx) == 0L) return(NULL)
        fit <- fit_afl_ridge_xscore(
          m_hist,
          as_of_date = d0 - 1L,
          hl_fast    = hl_fast,
          hl_slow    = hl_slow,
          w_fast     = w_fast,
          lambda     = ridge_lambda
        )
        rt <- fit$ratings
        if (nrow(rt) == 0L) {
          return(data.table::data.table(
            .ortho_row_id   = ev$.ortho_row_id[sub_idx],
            ridge_margin    = rep(as.numeric(fit$hga_base), length(sub_idx)),
            ridge_fast_diff = rep(0.0, length(sub_idx))
          ))
        }
        ih <- match(ev$.home_norm[sub_idx], rt$team)
        ia <- match(ev$.away_norm[sub_idx], rt$team)
        data.table::data.table(
          .ortho_row_id   = ev$.ortho_row_id[sub_idx],
          ridge_margin    = (ifelse(is.na(ih), 0.0, rt$ridge_xrating[ih]) -
                             ifelse(is.na(ia), 0.0, rt$ridge_xrating[ia])) + fit$hga_base,
          ridge_fast_diff = ifelse(is.na(ih), 0.0, rt$ridge_form_delta[ih]) -
                            ifelse(is.na(ia), 0.0, rt$ridge_form_delta[ia])
        )
      })
      r_all <- data.table::rbindlist(r_parts)
      if (nrow(r_all) > 0L) {
        idx <- match(ev$.ortho_row_id, r_all$.ortho_row_id)
        hit <- !is.na(idx)
        ev[hit, `:=`(
          ridge_margin    = r_all$ridge_margin[idx[hit]],
          ridge_fast_diff = r_all$ridge_fast_diff[idx[hit]]
        )]
      }
    }
  }

  # 5. Residuals and EPR-PSR differential
  ev[, ridge_resid := as.numeric(ridge_margin) - as.numeric(pred_margin)]
  ev[, epr_psr_diff := .get_ortho_col_raw(ev, "epr_psr_diff")]

  data.table::setorderv(ev, ".ortho_row_id")
  ev[, c(".ortho_row_id", ".home_norm", ".away_norm", ".mdate", ".venue_raw", ".venue_st") := NULL]
  ev[]
}

# fit_afl_huber_ortho_head ----

#' Fit the AFL Pseudo-Huber Orthogonal Residual Head + H3 Late-Season Layer
#'
#' Fits the promoted AFL match-prediction champion (`m2_huber_ortho_v7_epr` +
#' `h3_late_season_shrink`) strictly on completed historical matches with zero
#' market inputs. Regularization penalties (`lam_m`, `lam_h3`) and WP projection
#' parameters (`wp_slope`, `logit_scale`) are selected strictly via
#' leave-one-season-out (LOSO) CV inside `train_df`.
#'
#' @param train_df Match-level training data frame with `season`, `round_num`
#'   (or `round`), `pred_margin`, `pred_win`, `actual_margin` (or `margin`),
#'   and the seven orthogonal feature columns (`ridge_resid`, `ridge_fast_diff`,
#'   `conv_luck_diff`, `cont4_diff`, `rook_diff`, `exp_diff`, and either
#'   `epr_psr_diff` or `epr_diff` + `psr_diff`).
#' @param delta Pseudo-Huber transition scale in margin points (default `35.0`).
#' @param hc_cap Soft `tanh` cap in margin points for the conservative Handicap
#'   margin head (default `6.0`).
#' @param lam_m_grid Candidate L2 penalty grid for the Pseudo-Huber margin head.
#' @param lam_h3_grid Candidate L2 penalty grid for the H3 late-season logit head.
#' @param slope_grid Candidate WP logit projection slopes on `dm_wp / sigma_base`.
#' @param scale_grid Candidate overall logit temperature scales.
#' @param late_rounds Integer range of late regular-season rounds where H3
#'   shrinkage applies (default `17:24`).
#' @param h3_shrink_only If `TRUE` (default), constrains the H3 late-season
#'   logit slope `beta_h3["late_lgt"] <= 0.0` during CV and final fitting so the
#'   late-season layer can only shrink (never stretch) heavy-favorite logits in
#'   `R17-R24` when training seasons are small.
#' @param verbose If `TRUE`, emit CV diagnostics via `cli::cli_inform()`.
#' @return An S3 object of class `"afl_huber_ortho_head"`.
#' @export
fit_afl_huber_ortho_head <- function(train_df,
                                     delta = 35.0,
                                     hc_cap = 6.0,
                                     lam_m_grid = c(150, 250, 400, 650, 1000, 1600),
                                     lam_h3_grid = c(0.5, 2, 5, 12, 30, 80, 200, 500),
                                     slope_grid = seq(0.6, 2.4, by = 0.2),
                                     scale_grid = c(0.85, 0.90, 0.95, 1.00),
                                     late_rounds = 17:24,
                                     h3_shrink_only = TRUE,
                                     verbose = FALSE) {
  df <- data.table::copy(data.table::as.data.table(train_df))
  if (nrow(df) < 20L) {
    cli::cli_abort("fit_afl_huber_ortho_head() requires at least 20 rows (got {nrow(df)}).")
  }

  # Normalise margin and outcome columns
  if (!"actual_margin" %in% names(df)) {
    if ("margin" %in% names(df)) {
      df[, actual_margin := as.numeric(margin)]
    } else {
      cli::cli_abort("train_df must contain {.field actual_margin} or {.field margin}.")
    }
  } else {
    df[, actual_margin := as.numeric(actual_margin)]
  }
  if (!"y" %in% names(df)) {
    df[, y := ifelse(actual_margin > 0, 1.0, ifelse(actual_margin < 0, 0.0, 0.5))]
  }
  if (!"season" %in% names(df)) {
    df[, season := 1L]
  }
  df[, epr_psr_diff := .get_ortho_col_raw(df, "epr_psr_diff")]

  # Standardisation parameters from full training frame
  base_cols <- .AFL_HUBER_ORTHO_BASE_COLS
  mu <- stats::setNames(numeric(length(base_cols)), base_cols)
  sdv <- stats::setNames(rep(1.0, length(base_cols)), base_cols)
  for (cc in base_cols) {
    v <- .get_ortho_col_raw(df, cc)
    m <- mean(v, na.rm = TRUE)
    s <- stats::sd(v, na.rm = TRUE)
    mu[[cc]] <- if (is.finite(m)) m else 0.0
    sdv[[cc]] <- if (is.finite(s) && s > 1e-6) s else 1.0
  }

  # 1. Pseudo-Huber L2 continuous margin head
  m_ok <- is.finite(df$actual_margin) & is.finite(df$pred_margin)
  df_m <- df[m_ok]
  if (nrow(df_m) < 20L) {
    cli::cli_abort("fit_afl_huber_ortho_head() needs at least 20 finite margin rows (got {nrow(df_m)}).")
  }
  res_m <- as.numeric(df_m$actual_margin) - as.numeric(df_m$pred_margin)
  Xm <- .build_ortho_design(df_m, mu, sdv)
  delta_h <- as.numeric(delta)
  cap_h <- as.numeric(hc_cap)
  folds_m <- .make_cv_folds(df_m$season)

  cv_huber <- vapply(lam_m_grid, function(lam) {
    oof <- numeric(nrow(df_m))
    for (va_idx in folds_m) {
      tr_idx <- setdiff(seq_len(nrow(df_m)), va_idx)
      if (length(tr_idx) == 0L || length(va_idx) == 0L) next
      b <- .fit_pseudo_huber_l2(Xm[tr_idx, , drop = FALSE], res_m[tr_idx], lam, delta_h)
      oof[va_idx] <- as.numeric(Xm[va_idx, , drop = FALSE] %*% b)
    }
    e <- res_m - oof
    mean(delta_h^2 * (sqrt(1.0 + (e / delta_h)^2) - 1.0))
  }, numeric(1L))
  best_lam_m <- lam_m_grid[which.min(cv_huber)]
  beta_m <- .fit_pseudo_huber_l2(Xm, res_m, best_lam_m, delta_h)
  names(beta_m) <- colnames(Xm)

  # Conservative Handicap margin head (heavy shrinkage + soft tanh cap)
  lam_hc <- max(best_lam_m * 3.0, 900.0)
  beta_hc <- .fit_pseudo_huber_l2(Xm, res_m, lam_hc, delta_h)
  names(beta_hc) <- colnames(Xm)

  oof_dm_hc <- numeric(nrow(df_m))
  for (va_idx in folds_m) {
    tr_idx <- setdiff(seq_len(nrow(df_m)), va_idx)
    if (length(tr_idx) == 0L || length(va_idx) == 0L) next
    b <- .fit_pseudo_huber_l2(Xm[tr_idx, , drop = FALSE], res_m[tr_idx], lam_hc, delta_h)
    raw_hc <- as.numeric(Xm[va_idx, , drop = FALSE] %*% b)
    oof_dm_hc[va_idx] <- cap_h * tanh(raw_hc / cap_h)
  }
  margin_sd <- stats::sd(res_m - oof_dm_hc, na.rm = TRUE)
  if (!is.finite(margin_sd) || margin_sd <= 1.0) margin_sd <- 33.0
  sigma_base <- stats::sd(res_m, na.rm = TRUE)
  if (!is.finite(sigma_base) || sigma_base <= 1.0) sigma_base <- 33.0

  # 2. H3 Late-Season Shrinkage Layer
  bin <- df[y %in% c(0, 1) & is.finite(pred_win)]
  if (nrow(bin) < 20L) {
    cli::cli_abort("fit_afl_huber_ortho_head() needs at least 20 binary outcome rows (got {nrow(bin)}).")
  }
  yb <- as.numeric(bin$y)
  X_bin <- .build_ortho_design(bin, mu, sdv)
  bh3 <- .build_h3_matrix(bin, X_bin[, "cont4"], X_bin[, "rook"], late_rounds = late_rounds)
  folds_b <- .make_cv_folds(bin$season)

  cv_h3 <- vapply(lam_h3_grid, function(lam) {
    oof_p <- numeric(nrow(bin))
    for (va_idx in folds_b) {
      tr_idx <- setdiff(seq_len(nrow(bin)), va_idx)
      if (length(tr_idx) == 0L || length(va_idx) == 0L) next
      b <- .fit_offset_logit_l2(bh3$lgt[tr_idx], bh3$X[tr_idx, , drop = FALSE], yb[tr_idx], lam)
      if (isTRUE(h3_shrink_only)) b[1L] <- min(0.0, b[1L])
      oof_p[va_idx] <- .clip_ortho_prob(stats::plogis(bh3$lgt[va_idx] + as.numeric(bh3$X[va_idx, , drop = FALSE] %*% b)))
    }
    mean(-(yb * log(oof_p) + (1.0 - yb) * log(1.0 - oof_p)))
  }, numeric(1L))
  best_lam_h3 <- lam_h3_grid[which.min(cv_h3)]
  beta_h3 <- .fit_offset_logit_l2(bh3$lgt, bh3$X, yb, best_lam_h3)
  if (isTRUE(h3_shrink_only)) beta_h3[1L] <- min(0.0, beta_h3[1L])
  names(beta_h3) <- colnames(bh3$X)

  lgt_h3_oof <- bh3$lgt
  for (va_idx in folds_b) {
    tr_idx <- setdiff(seq_len(nrow(bin)), va_idx)
    if (length(tr_idx) == 0L || length(va_idx) == 0L) next
    b <- .fit_offset_logit_l2(bh3$lgt[tr_idx], bh3$X[tr_idx, , drop = FALSE], yb[tr_idx], best_lam_h3)
    if (isTRUE(h3_shrink_only)) b[1L] <- min(0.0, b[1L])
    lgt_h3_oof[va_idx] <- bh3$lgt[va_idx] + as.numeric(bh3$X[va_idx, , drop = FALSE] %*% b)
  }

  # 3. Project continuous OOF margin delta onto WP logit
  # Match season-blocked folds when >= 2 seasons exist; else align on fold index
  u_seasons <- sort(unique(df$season[is.finite(df$season)]))
  dm_oof_bin <- numeric(nrow(bin))
  if (length(u_seasons) >= 2L) {
    for (s in u_seasons) {
      tr_m <- df_m$season != s
      va_b <- bin$season == s
      if (!any(tr_m) || !any(va_b)) next
      b <- .fit_pseudo_huber_l2(Xm[tr_m, , drop = FALSE], res_m[tr_m], best_lam_m, delta_h)
      dm_oof_bin[va_b] <- as.numeric(X_bin[va_b, , drop = FALSE] %*% b)
    }
  } else {
    for (va_idx in folds_b) {
      tr_idx <- setdiff(seq_len(nrow(bin)), va_idx)
      if (length(tr_idx) == 0L || length(va_idx) == 0L) next
      rm_tr <- as.numeric(bin$actual_margin[tr_idx]) - as.numeric(bin$pred_margin[tr_idx])
      ok_tr <- is.finite(rm_tr)
      if (sum(ok_tr) < 5L) next
      b <- .fit_pseudo_huber_l2(X_bin[tr_idx[ok_tr], , drop = FALSE], rm_tr[ok_tr], best_lam_m, delta_h)
      dm_oof_bin[va_idx] <- as.numeric(X_bin[va_idx, , drop = FALSE] %*% b)
    }
  }
  dm_z_oof <- dm_oof_bin / sigma_base

  # Tune (wp_slope, logit_scale) jointly on OOF binary log-loss
  best_ll <- Inf
  best_slope <- 1.6
  best_scale <- 1.00
  for (sl in slope_grid) {
    for (ls in scale_grid) {
      p <- .clip_ortho_prob(stats::plogis(ls * (lgt_h3_oof + sl * dm_z_oof)))
      val <- mean(-(yb * log(p) + (1.0 - yb) * log(1.0 - p)))
      if (is.finite(val) && val < best_ll) {
        best_ll <- val
        best_slope <- sl
        best_scale <- ls
      }
    }
  }

  base_p <- .clip_ortho_prob(bin$pred_win)
  base_cv_ll <- mean(-(yb * log(base_p) + (1.0 - yb) * log(1.0 - base_p)))

  if (isTRUE(verbose)) {
    cli::cli_inform(
      "AFL Huber-Ortho CV ({nrow(df_m)} margin / {nrow(bin)} binary): lam_m={best_lam_m}, lam_hc={lam_hc}, lam_h3={best_lam_h3}, slope={best_slope}, scale={best_scale}, cv_ll={round(best_ll, 5)} (base={round(base_cv_ll, 5)}, d={sprintf('%+.5f', best_ll - base_cv_ll)})"
    )
  }

  structure(
    list(
      name           = "m2_huber_ortho_v7_epr",
      model_version  = AFL_MATCH_MODEL_VERSION,
      feature_cols   = base_cols,
      mu             = mu,
      sdv            = sdv,
      beta_m         = beta_m,
      beta_hc        = beta_hc,
      beta_h3        = beta_h3,
      wp_slope       = best_slope,
      logit_scale    = best_scale,
      delta          = delta_h,
      hc_cap         = cap_h,
      late_rounds    = late_rounds,
      best_lam_m     = best_lam_m,
      lam_hc         = lam_hc,
      best_lam_h3    = best_lam_h3,
      sigma_base     = sigma_base,
      margin_sd      = margin_sd,
      n_train_margin = nrow(df_m),
      n_train_bin    = nrow(bin),
      train_seasons  = u_seasons,
      cv_ll          = best_ll,
      base_cv_ll     = base_cv_ll
    ),
    class = "afl_huber_ortho_head"
  )
}

# predict_afl_huber_ortho_head ----

#' Predict adjusted AFL win probabilities and margins with `afl_huber_ortho_head`
#'
#' Applies the fitted Pseudo-Huber orthogonal margin-projected WP head and
#' H3 late-season shrinkage layer to match-level base GAM predictions.
#'
#' @param object Fitted `"afl_huber_ortho_head"` from [fit_afl_huber_ortho_head()].
#' @param newdata Data frame with `pred_win`, `pred_margin`, optional `round_num`
#'   (or `round`), optional `match_id`, and orthogonal feature columns. Any
#'   missing or non-finite feature values are imputed to training means
#'   (standardised 0, neutral).
#' @param reconcile_sign If `TRUE`, on the rare rows (~1.4 percent) where the
#'   uncapped WP projection crosses 0.50 while the 6pt-capped Handicap margin
#'   remains on the opposite side (`abs(pred_margin) > 1` and
#'   `abs(pred_win - 0.5) > 0.02` with opposing signs), nudge `pred_margin` to
#'   `sign(pred_win - 0.5) * 0.5` so production sign-agreement validation never
#'   aborts while `pred_win` stays unchanged. Default `FALSE` reproduces the
#'   exact autoresearch champion output.
#' @return A `data.frame` with `pred_win`, `pred_margin`, `margin_sd`,
#'   `delta_margin_wp`, `delta_margin_hc` (and `match_id` if present in `newdata`).
#' @export
predict_afl_huber_ortho_head <- function(object, newdata, reconcile_sign = FALSE) {
  stopifnot(inherits(object, "afl_huber_ortho_head"))
  df <- as.data.frame(newdata)
  n <- nrow(df)
  has_id <- "match_id" %in% names(df)

  if (n == 0L) {
    out <- data.frame(
      pred_win        = numeric(0L),
      pred_margin     = numeric(0L),
      margin_sd       = numeric(0L),
      delta_margin_wp = numeric(0L),
      delta_margin_hc = numeric(0L),
      stringsAsFactors = FALSE
    )
    if (has_id) out <- cbind(data.frame(match_id = character(0L), stringsAsFactors = FALSE), out)
    return(out)
  }

  X_ortho <- .build_ortho_design(df, object$mu, object$sdv)
  dm_wp <- as.numeric(X_ortho %*% object$beta_m)
  cap_h <- if (!is.null(object$hc_cap) && is.finite(object$hc_cap) && object$hc_cap > 0) object$hc_cap else 6.0
  dm_hc <- cap_h * tanh(as.numeric(X_ortho %*% object$beta_hc) / cap_h)

  late_rds <- if (!is.null(object$late_rounds)) object$late_rounds else 17:24
  bh3 <- .build_h3_matrix(df, X_ortho[, "cont4"], X_ortho[, "rook"], late_rounds = late_rds)
  sig <- max(as.numeric(object$sigma_base), 1.0)
  eta <- object$logit_scale * (bh3$lgt + as.numeric(bh3$X %*% object$beta_h3) + object$wp_slope * (dm_wp / sig))

  p <- .clip_ortho_prob(stats::plogis(eta))
  m <- as.numeric(df$pred_margin) + dm_hc

  if (isTRUE(reconcile_sign)) {
    dis <- is.finite(m) & is.finite(p) &
      abs(m) > 1.0 & abs(p - 0.5) > 0.02 &
      sign(m) != sign(p - 0.5)
    if (any(dis)) {
      m[dis] <- sign(p[dis] - 0.5) * 0.5
    }
  }

  out <- data.frame(
    pred_win        = p,
    pred_margin     = m,
    margin_sd       = rep(as.numeric(object$margin_sd), n),
    delta_margin_wp = dm_wp,
    delta_margin_hc = dm_hc,
    stringsAsFactors = FALSE
  )
  if (has_id) {
    out <- cbind(
      data.frame(match_id = as.character(df$match_id), stringsAsFactors = FALSE),
      out
    )
  }
  out
}

# .apply_afl_huber_ortho_pipeline ----

#' Fit and apply the AFL Huber-Ortho residual head inside `build_prediction_state()`
#'
#' Internal production hook called right after `.format_match_preds()` and
#' `.finals_win_from_margin()`. Uses strictly-causal orthogonal features and
#' trains exclusively on completed matches (substituting out-of-fold base GAM
#' win probabilities when `oof_win_map` is supplied so the head never fits on
#' in-sample `afl_win_mdl` probabilities).
#'
#' @param all_preds Match-level prediction frame from `.format_match_preds()`.
#' @param results_df Historical results frame from `load_results()`.
#' @param xg_df Expected-score frame from `load_xg()`.
#' @param teams_df Lineups frame from `load_teams()`.
#' @param oof_win_map Optional named numeric vector (`match_id -> oof_pred_win`)
#'   from season-grouped `.oof_predict_gam()` on `afl_win_mdl`.
#' @param reconcile_sign Passed to [predict_afl_huber_ortho_head()] (default `TRUE`).
#' @param min_train_matches Minimum completed matches required to fit the head
#'   (default `100L`; below this, returns base predictions unchanged).
#' @param use_joint_ridge Passed to [build_afl_huber_ortho_features()] (default
#'   `MATCH_USE_JOINT_RIDGE = TRUE`, upgrading the margin-only Ridge component
#'   to the OOS-validated Joint Off/Def + Interstate/Venue Ridge).
#' @return A list with `preds` (updated `all_preds`) and `head` (fitted
#'   `"afl_huber_ortho_head"` or `NULL` on fallback).
#' @keywords internal
.apply_afl_huber_ortho_pipeline <- function(all_preds,
                                            results_df,
                                            xg_df = NULL,
                                            teams_df = NULL,
                                            oof_win_map = NULL,
                                            reconcile_sign = TRUE,
                                            min_train_matches = 100L,
                                            use_joint_ridge = MATCH_USE_JOINT_RIDGE) {
  if (is.null(all_preds) || nrow(all_preds) == 0L) {
    return(list(preds = all_preds, head = NULL))
  }

  feat_dt <- build_afl_huber_ortho_features(
    preds_df        = all_preds,
    results_df      = results_df,
    xg_df           = xg_df,
    teams_df        = teams_df,
    use_joint_ridge = use_joint_ridge
  )

  # Build training frame from completed matches using OOF win probabilities when available
  train_dt <- data.table::copy(feat_dt)
  if (!is.null(oof_win_map) && length(oof_win_map) > 0L) {
    oof_vals <- unname(oof_win_map[as.character(train_dt$match_id)])
    ok_oof <- is.finite(oof_vals) & oof_vals > 0 & oof_vals < 1
    train_dt[ok_oof, pred_win := oof_vals[ok_oof]]
  }
  train_dt <- train_dt[
    is.finite(margin) & is.finite(pred_margin) & is.finite(pred_win)
  ]

  if (nrow(train_dt) < min_train_matches) {
    cli::cli_warn(
      "AFL Huber-Ortho head skipped: only {nrow(train_dt)} completed training matches (< {min_train_matches}); serving base GAM predictions."
    )
    return(list(preds = all_preds, head = NULL))
  }

  head_fit <- fit_afl_huber_ortho_head(train_dt, verbose = TRUE)
  scored <- predict_afl_huber_ortho_head(head_fit, feat_dt, reconcile_sign = reconcile_sign)

  out <- all_preds
  ok_w <- is.finite(scored$pred_win) & scored$pred_win > 0 & scored$pred_win < 1
  ok_m <- is.finite(scored$pred_margin)
  out$pred_win[ok_w] <- scored$pred_win[ok_w]
  out$pred_margin[ok_m] <- scored$pred_margin[ok_m]
  if ("model_version" %in% names(out)) {
    out$model_version <- AFL_MATCH_MODEL_VERSION
  }

  cli::cli_alert_success(
    "Applied AFL Huber-Ortho + H3 residual head ({head_fit$name}, n_train={head_fit$n_train_bin}, cv_dLL={sprintf('%+.5f', head_fit$cv_ll - head_fit$base_cv_ll)})"
  )

  list(preds = out, head = head_fit)
}
