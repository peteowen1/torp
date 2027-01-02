# Tests for R/match_huber_ortho.R (m2_huber_ortho_v7_epr + h3_late_season_shrink)

.make_synthetic_ortho_df <- function(n_per_season = 90L, seasons = 2022:2024, seed = 20261215L) {
  set.seed(seed)
  n <- n_per_season * length(seasons)
  s_vec <- rep(seasons, each = n_per_season)
  r_vec <- rep(rep(1:24, length.out = n_per_season), length(seasons))

  pred_margin <- stats::rnorm(n, 0, 22)
  pred_win <- stats::plogis(pred_margin / 20)

  ridge_resid <- stats::rnorm(n, 0, 8)
  ridge_fast_diff <- stats::rnorm(n, 0, 6)
  conv_luck_diff <- stats::rnorm(n, 0, 10)
  cont4_diff <- stats::rnorm(n, 0, 0.12)
  rook_diff <- stats::rnorm(n, 0, 0.08)
  exp_diff <- stats::rnorm(n, 0, 0.4)
  epr_diff <- stats::rnorm(n, 0, 15)
  psr_diff <- epr_diff + stats::rnorm(n, 0, 5)

  true_dm <- 0.65 * ridge_resid +
    0.55 * ridge_fast_diff -
    0.20 * conv_luck_diff +
    25.0 * cont4_diff -
    60.0 * rook_diff +
    4.0 * exp_diff +
    0.30 * (epr_diff - psr_diff)

  actual_margin <- pred_margin + true_dm + stats::rnorm(n, 0, 28)

  data.frame(
    match_id        = sprintf("CD_M%d014%02d%02d", s_vec, r_vec, seq_len(n)),
    season          = as.integer(s_vec),
    round_num       = as.integer(r_vec),
    pred_margin     = pred_margin,
    pred_win        = pred_win,
    actual_margin   = actual_margin,
    ridge_resid     = ridge_resid,
    ridge_fast_diff = ridge_fast_diff,
    conv_luck_diff  = conv_luck_diff,
    cont4_diff      = cont4_diff,
    rook_diff       = rook_diff,
    exp_diff        = exp_diff,
    epr_diff        = epr_diff,
    psr_diff        = psr_diff,
    stringsAsFactors = FALSE
  )
}

test_that("fit_afl_huber_ortho_head and predict_afl_huber_ortho_head enforce valid bounds and zero NaNs", {
  df <- .make_synthetic_ortho_df()
  fit <- fit_afl_huber_ortho_head(df)

  expect_s3_class(fit, "afl_huber_ortho_head")
  expect_identical(fit$name, "m2_huber_ortho_v7_epr")
  expect_length(fit$beta_m, 7L)
  expect_length(fit$beta_hc, 7L)
  expect_length(fit$beta_h3, 3L)
  expect_true(all(is.finite(fit$beta_m)))
  expect_true(all(is.finite(fit$beta_hc)))
  expect_true(all(is.finite(fit$beta_h3)))
  expect_gt(fit$beta_m[["ridge_resid"]], 0)
  expect_gt(fit$beta_m[["ridge_fast"]], 0)
  expect_lt(fit$beta_m[["rook"]], 0)

  # Stress test extreme values, NA, Inf, -Inf, boundary probabilities
  nd <- data.frame(
    match_id        = paste0("T", 1:6),
    round_num       = c(1L, 18L, 24L, 26L, NA_integer_, 10L),
    pred_margin     = c(-80, 0, 80, 15, -5, 10),
    pred_win        = c(0.0, 0.5, 1.0, 1e-12, 1 - 1e-12, 0.62),
    ridge_resid     = c(1e6, NA_real_, -1e6, Inf, -Inf, 5),
    ridge_fast_diff = c(-1e6, Inf, 1e6, NA_real_, 0, 3),
    conv_luck_diff  = c(500, -500, NA_real_, 0, Inf, -12),
    cont4_diff      = c(1, -1, 0, NA_real_, Inf, 0.05),
    rook_diff       = c(-1, 1, 0, -Inf, NA_real_, -0.02),
    exp_diff        = c(10, -10, NA_real_, 0, 0, 0.3),
    epr_diff        = c(100, -100, NA_real_, 10, 0, 8),
    psr_diff        = c(-100, 100, 5, NA_real_, 0, 4),
    stringsAsFactors = FALSE
  )

  pr <- predict_afl_huber_ortho_head(fit, nd)
  expect_equal(nrow(pr), nrow(nd))
  expect_false(any(is.nan(pr$pred_win)))
  expect_false(any(is.nan(pr$pred_margin)))
  expect_true(all(is.finite(pr$pred_win)))
  expect_true(all(is.finite(pr$pred_margin)))
  expect_true(all(pr$pred_win >= 1e-6 & pr$pred_win <= 1 - 1e-6))
  expect_true(all(abs(pr$delta_margin_hc) <= fit$hc_cap))

  # 0-row newdata returns clean 0-row data.frame
  pr0 <- predict_afl_huber_ortho_head(fit, nd[0, , drop = FALSE])
  expect_equal(nrow(pr0), 0L)
  expect_true(all(c("match_id", "pred_win", "pred_margin", "margin_sd") %in% names(pr0)))
})

test_that("predict_afl_huber_ortho_head preserves home/away symmetry and monotonicity", {
  df <- .make_synthetic_ortho_df()
  fit <- fit_afl_huber_ortho_head(df)

  # Zero-centered mu guarantees exact odd symmetry when home/away perspectives flip
  sym_fit <- fit
  sym_fit$mu[] <- 0.0

  home_row <- data.frame(
    match_id        = c("R05", "R20"),
    round_num       = c(5L, 20L),
    pred_margin     = c(12.5, -8.0),
    pred_win        = c(0.66, 0.38),
    ridge_resid     = c(4.0, -6.5),
    ridge_fast_diff = c(3.2, -2.1),
    conv_luck_diff  = c(7.5, -9.0),
    cont4_diff      = c(0.08, -0.11),
    rook_diff       = c(-0.05, 0.09),
    exp_diff        = c(0.35, -0.40),
    epr_diff        = c(14.0, -10.0),
    psr_diff        = c(9.0, -12.0),
    stringsAsFactors = FALSE
  )
  away_row <- transform(
    home_row,
    pred_margin     = -pred_margin,
    pred_win        = 1.0 - pred_win,
    ridge_resid     = -ridge_resid,
    ridge_fast_diff = -ridge_fast_diff,
    conv_luck_diff  = -conv_luck_diff,
    cont4_diff      = -cont4_diff,
    rook_diff       = -rook_diff,
    exp_diff        = -exp_diff,
    epr_diff        = -epr_diff,
    psr_diff        = -psr_diff
  )

  p_h <- predict_afl_huber_ortho_head(sym_fit, home_row)
  p_a <- predict_afl_huber_ortho_head(sym_fit, away_row)

  expect_equal(p_h$pred_win + p_a$pred_win, rep(1.0, 2L), tolerance = 1e-12)
  expect_equal(p_h$pred_margin + p_a$pred_margin, rep(0.0, 2L), tolerance = 1e-12)
  expect_equal(p_h$delta_margin_wp + p_a$delta_margin_wp, rep(0.0, 2L), tolerance = 1e-12)
  expect_equal(p_h$delta_margin_hc + p_a$delta_margin_hc, rep(0.0, 2L), tolerance = 1e-12)

  # Monotonicity in base pred_win (regular and late rounds)
  pw_grid <- seq(0.15, 0.85, by = 0.05)
  nd_mono <- data.frame(
    round_num       = rep(10L, length(pw_grid)),
    pred_margin     = stats::qlogis(pw_grid) * 20,
    pred_win        = pw_grid,
    ridge_resid     = 0,
    ridge_fast_diff = 0,
    conv_luck_diff  = 0,
    cont4_diff      = 0,
    rook_diff       = 0,
    exp_diff        = 0,
    epr_psr_diff    = 0
  )
  pr_mono <- predict_afl_huber_ortho_head(fit, nd_mono)
  expect_true(all(diff(pr_mono$pred_win) > 0))

  # Monotonicity in positive-beta ridge_resid
  rr_grid <- seq(-20, 20, by = 5)
  nd_rr <- data.frame(
    round_num       = rep(10L, length(rr_grid)),
    pred_margin     = rep(0, length(rr_grid)),
    pred_win        = rep(0.5, length(rr_grid)),
    ridge_resid     = rr_grid,
    ridge_fast_diff = 0,
    conv_luck_diff  = 0,
    cont4_diff      = 0,
    rook_diff       = 0,
    exp_diff        = 0,
    epr_psr_diff    = 0
  )
  pr_rr <- predict_afl_huber_ortho_head(fit, nd_rr)
  expect_true(all(diff(pr_rr$pred_win) > 0))
  expect_true(all(diff(pr_rr$pred_margin) > 0))
})

test_that("H3 late-season layer is active strictly on R17-R24 and inactive otherwise", {
  df <- .make_synthetic_ortho_df()
  fit <- fit_afl_huber_ortho_head(df)
  fit$beta_h3 <- c(late_lgt = -0.12, late_cont4 = 0.08, late_rook = -0.10)

  base_nd <- data.frame(
    round_num       = c(1L, 16L, 17L, 20L, 24L, 25L, 28L),
    pred_margin     = rep(15, 7L),
    pred_win        = rep(0.75, 7L),
    ridge_resid     = rep(0, 7L),
    ridge_fast_diff = rep(0, 7L),
    conv_luck_diff  = rep(0, 7L),
    cont4_diff      = rep(0.1, 7L),
    rook_diff       = rep(0.05, 7L),
    exp_diff        = rep(0, 7L),
    epr_psr_diff    = rep(0, 7L)
  )
  pr <- predict_afl_huber_ortho_head(fit, base_nd)

  # Rounds 1, 16, 25, 28 must be identical (H3 off)
  expect_equal(pr$pred_win[1], pr$pred_win[2], tolerance = 1e-12)
  expect_equal(pr$pred_win[1], pr$pred_win[6], tolerance = 1e-12)
  expect_equal(pr$pred_win[1], pr$pred_win[7], tolerance = 1e-12)

  # Rounds 17, 20, 24 must be identical (H3 on) and differ from non-late rounds
  expect_equal(pr$pred_win[3], pr$pred_win[4], tolerance = 1e-12)
  expect_equal(pr$pred_win[3], pr$pred_win[5], tolerance = 1e-12)
  expect_false(isTRUE(all.equal(pr$pred_win[1], pr$pred_win[3])))
})

test_that("fit_afl_huber_ortho_head h3_shrink_only prevents late-season logit stretching", {
  df <- .make_synthetic_ortho_df(n_per_season = 100L, seasons = 2022:2024, seed = 99L)
  # Make late-round base predictions deliberately underconfident so unconstrained H3 wants beta_h3[1] > 0
  late_mask <- df$round_num >= 17L & df$round_num <= 24L
  df$pred_win[late_mask] <- stats::plogis(stats::qlogis(df$pred_win[late_mask]) * 0.45)

  fit_shr <- fit_afl_huber_ortho_head(df, h3_shrink_only = TRUE)
  fit_unc <- fit_afl_huber_ortho_head(df, h3_shrink_only = FALSE)
  expect_lte(fit_shr$beta_h3[["late_lgt"]], 0.0)
  expect_gt(fit_unc$beta_h3[["late_lgt"]], 0.0)
})

test_that("build_afl_huber_ortho_features prefers xscore_geo_diff and excludes EMERG rows", {
  dates <- as.Date("2025-03-15") + (0:4) * 7L
  m_rows <- list()
  idx <- 0L
  pairs <- rbind(c("Carlton", "Collingwood"), c("Melbourne", "St Kilda"), c("Carlton", "Melbourne"))
  for (w in 1:5) {
    for (k in 1:3) {
      idx <- idx + 1L
      m_rows[[idx]] <- data.frame(
        match_id       = sprintf("MG_%02d", idx),
        utc_start_time = paste0(format(dates[w], "%Y-%m-%d"), "T09:00:00.000+0000"),
        home_team_name = pairs[k, 1],
        away_team_name = pairs[k, 2],
        home_score     = 90 + (idx %% 3) * 10,
        away_score     = 80 + ((idx + 1) %% 3) * 5,
        stringsAsFactors = FALSE
      )
    }
  }
  results_df <- do.call(rbind, m_rows)
  xg_both <- data.frame(
    match_id        = results_df$match_id,
    xscore_diff     = rep(0.0, nrow(results_df)),
    xscore_geo_diff = (results_df$home_score - results_df$away_score) + 15.0,
    stringsAsFactors = FALSE
  )
  xg_geo_only <- data.frame(
    match_id    = results_df$match_id,
    xscore_diff = xg_both$xscore_geo_diff,
    stringsAsFactors = FALSE
  )
  preds_df <- data.frame(
    match_id       = results_df$match_id,
    season         = 2025L,
    round          = rep(1:5, each = 3L),
    home_team      = torp_replace_teams(results_df$home_team_name),
    away_team      = torp_replace_teams(results_df$away_team_name),
    utc_start_time = results_df$utc_start_time,
    epr_diff       = 0, psr_diff = 0, pred_margin = 5, pred_win = 0.55,
    margin         = results_df$home_score - results_df$away_score,
    stringsAsFactors = FALSE
  )
  f_both <- build_afl_huber_ortho_features(preds_df, results_df, xg_df = xg_both)
  f_geo  <- build_afl_huber_ortho_features(preds_df, results_df, xg_df = xg_geo_only)
  expect_equal(f_both$ridge_margin, f_geo$ridge_margin, tolerance = 1e-12)
  expect_equal(f_both$conv_luck_diff, f_geo$conv_luck_diff, tolerance = 1e-12)
})

test_that("Pseudo-Huber L2 loss resists junk-time blowout outliers compared to OLS Ridge", {
  set.seed(77)
  n <- 150L
  X <- matrix(stats::rnorm(n * 2L), nrow = n, ncol = 2L)
  r_clean <- 4.0 * X[, 1] - 3.0 * X[, 2] + stats::rnorm(n, 0, 15)
  r_blowout <- r_clean
  # Inject 5 extreme 160pt junk-time blowouts in the opposite direction
  idx_out <- 1:5
  X[idx_out, 1] <- 2.5
  r_blowout[idx_out] <- -160.0

  lam <- 50.0
  b_huber_clean <- torp:::.fit_pseudo_huber_l2(X, r_clean, lam, delta = 35.0)
  b_huber_out   <- torp:::.fit_pseudo_huber_l2(X, r_blowout, lam, delta = 35.0)

  b_ols_clean <- as.numeric(solve(crossprod(X) + diag(lam, 2L), crossprod(X, r_clean)))
  b_ols_out   <- as.numeric(solve(crossprod(X) + diag(lam, 2L), crossprod(X, r_blowout)))

  shift_huber <- abs(b_huber_out[1] - b_huber_clean[1])
  shift_ols   <- abs(b_ols_out[1] - b_ols_clean[1])
  expect_lt(shift_huber, shift_ols)
})

test_that("reconcile_sign eliminates margin/win sign contradictions without changing pred_win", {
  df <- .make_synthetic_ortho_df()
  fit <- fit_afl_huber_ortho_head(df)
  fit$mu[] <- 0.0
  fit$sdv[] <- 1.0
  fit$beta_m <- c(ridge_resid = 8, ridge_fast = 0, conv_clip = 0, cont4 = 0, rook = 0, exp = 0, epr_psr = 0)
  fit$beta_hc <- c(ridge_resid = 0.5, ridge_fast = 0, conv_clip = 0, cont4 = 0, rook = 0, exp = 0, epr_psr = 0)
  fit$beta_h3 <- c(late_lgt = 0, late_cont4 = 0, late_rook = 0)
  fit$wp_slope <- 2.0
  fit$logit_scale <- 1.0
  fit$sigma_base <- 30.0

  # Base margin is -5 (home underdog), but huge positive ridge_resid pushes WP > 0.55
  # while capped dm_hc leaves pred_margin negative
  nd <- data.frame(
    match_id        = "M_FLIP",
    round_num       = 5L,
    pred_margin     = -5.0,
    pred_win        = 0.45,
    ridge_resid     = 2.0,
    ridge_fast_diff = 0,
    conv_luck_diff  = 0,
    cont4_diff      = 0,
    rook_diff       = 0,
    exp_diff        = 0,
    epr_psr_diff    = 0,
    stringsAsFactors = FALSE
  )

  pr_raw <- predict_afl_huber_ortho_head(fit, nd, reconcile_sign = FALSE)
  expect_gt(pr_raw$pred_win, 0.52)
  expect_lt(pr_raw$pred_margin, -1.0)

  pr_rec <- predict_afl_huber_ortho_head(fit, nd, reconcile_sign = TRUE)
  expect_identical(pr_rec$pred_win, pr_raw$pred_win)
  expect_equal(pr_rec$pred_margin, 0.5)
  expect_equal(sign(pr_rec$pred_margin), sign(pr_rec$pred_win - 0.5))
})

test_that("predict_afl_huber_ortho_head is strictly slice-invariant", {
  df <- .make_synthetic_ortho_df()
  fit <- fit_afl_huber_ortho_head(df[df$season <= 2023L, ])
  te <- df[df$season == 2024L, ]

  full_pr <- predict_afl_huber_ortho_head(fit, te)
  sub_idx <- rev(seq_len(25L))
  sub_pr <- predict_afl_huber_ortho_head(fit, te[sub_idx, ])
  sub_aligned <- sub_pr[match(te$match_id[seq_len(25L)], sub_pr$match_id), ]

  expect_equal(sub_aligned$pred_win, full_pr$pred_win[seq_len(25L)], tolerance = 1e-12)
  expect_equal(sub_aligned$pred_margin, full_pr$pred_margin[seq_len(25L)], tolerance = 1e-12)
})

test_that("build_afl_huber_ortho_features is causal, normalizes team names, and handles upcoming games", {
  # Build a small 4-team, 6-week league with Indigenous Round aliases in teams_df
  dates <- as.Date("2025-03-15") + (0:5) * 7L
  pairs <- rbind(
    c("Carlton", "Collingwood"),
    c("Melbourne", "St Kilda"),
    c("Carlton", "Melbourne"),
    c("Collingwood", "St Kilda"),
    c("St Kilda", "Carlton"),
    c("Collingwood", "Melbourne")
  )
  # Expand to 18 historical matches (weeks 1-5) + 2 upcoming (week 6)
  m_rows <- list()
  idx <- 0L
  for (w in 1:5) {
    for (k in 1:3) {
      idx <- idx + 1L
      p_i <- ((w + k - 2L) %% nrow(pairs)) + 1L
      m_rows[[idx]] <- data.frame(
        match_id       = sprintf("M_%02d", idx),
        utc_start_time = paste0(format(dates[w], "%Y-%m-%d"), "T09:00:00.000+0000"),
        home_team_name = pairs[p_i, 1],
        away_team_name = pairs[p_i, 2],
        home_score     = 90 + (idx %% 4) * 8,
        away_score     = 80 + ((idx + 1) %% 3) * 6,
        stringsAsFactors = FALSE
      )
    }
  }
  results_df <- do.call(rbind, m_rows)
  xg_df <- data.frame(
    match_id    = results_df$match_id,
    xscore_diff = (results_df$home_score - results_df$away_score) - 5.0,
    stringsAsFactors = FALSE
  )

  # Predictions frame uses full canonical names + 1 upcoming match in week 6
  preds_df <- data.frame(
    match_id       = c(results_df$match_id, "M_UPCOMING"),
    season         = 2025L,
    round          = c(rep(1:5, each = 3L), 6L),
    home_team      = c(torp_replace_teams(results_df$home_team_name), "Melbourne Demons"),
    away_team      = c(torp_replace_teams(results_df$away_team_name), "St Kilda Saints"),
    utc_start_time = c(results_df$utc_start_time, paste0(format(dates[6], "%Y-%m-%d"), "T09:00:00.000+0000")),
    epr_diff       = rep(5.0, nrow(results_df) + 1L),
    psr_diff       = rep(3.0, nrow(results_df) + 1L),
    pred_margin    = rep(6.0, nrow(results_df) + 1L),
    pred_win       = rep(0.58, nrow(results_df) + 1L),
    margin         = c(results_df$home_score - results_df$away_score, NA_real_),
    stringsAsFactors = FALSE
  )

  # Lineups with Indigenous Round alias "NAR" (Melbourne) and "EUR" (St Kilda) on M_UPCOMING
  teams_df <- rbind(
    data.frame(match_id = "M_02", team_name = "Melbourne Demons", team_type = "home", player_id = c("p1", "p2", "p3", "p4"), stringsAsFactors = FALSE),
    data.frame(match_id = "M_02", team_name = "St Kilda Saints", team_type = "away", player_id = c("q1", "q2", "q3", "q4"), stringsAsFactors = FALSE),
    data.frame(match_id = "M_UPCOMING", team_name = "NAR", team_type = "home", player_id = c("p1", "p2", "p3", "p5"), stringsAsFactors = FALSE),
    data.frame(match_id = "M_UPCOMING", team_name = "EUR", team_type = "away", player_id = c("q1", "q5", "q6", "q7"), stringsAsFactors = FALSE)
  )

  f1 <- build_afl_huber_ortho_features(preds_df, results_df, xg_df = xg_df, teams_df = teams_df)
  expect_equal(nrow(f1), nrow(preds_df))
  expect_identical(f1$match_id, preds_df$match_id)
  expect_equal(f1$epr_psr_diff, rep(2.0, nrow(preds_df)))

  # Upcoming row gets valid ridge_margin, conv_luck_diff, and normalized lineup continuity
  up <- f1[match_id == "M_UPCOMING"]
  expect_true(is.finite(up$ridge_margin))
  expect_true(is.finite(up$conv_luck_diff))
  expect_true(is.finite(up$cont4_diff))
  expect_gt(up$cont4_diff, 0)

  # Causality: mutating week-5 results MUST NOT alter week-4 features
  results_mut <- results_df
  results_mut$home_score[13:15] <- 250
  f2 <- build_afl_huber_ortho_features(preds_df, results_mut, xg_df = xg_df, teams_df = teams_df)
  expect_equal(f2$ridge_margin[1:12], f1$ridge_margin[1:12], tolerance = 1e-12)
  expect_equal(f2$conv_luck_diff[1:12], f1$conv_luck_diff[1:12], tolerance = 1e-12)
})

test_that(".apply_afl_huber_ortho_pipeline handles both normal fit and cold-start fallback", {
  df <- .make_synthetic_ortho_df(n_per_season = 60L, seasons = 2022:2024)
  preds <- data.frame(
    season         = df$season,
    round          = df$round_num,
    match_id       = df$match_id,
    home_team      = rep(c("Carlton Blues", "Collingwood Magpies", "Geelong Cats", "Sydney Swans"), length.out = nrow(df)),
    away_team      = rep(c("Essendon Bombers", "Richmond Tigers", "Brisbane Lions", "Hawthorn Hawks"), length.out = nrow(df)),
    utc_start_time = paste0(df$season, "-05-01T09:00:00.000+0000"),
    epr_diff       = df$epr_diff,
    psr_diff       = df$psr_diff,
    pred_margin    = df$pred_margin,
    pred_win       = df$pred_win,
    margin         = df$actual_margin,
    model_version  = AFL_MATCH_MODEL_VERSION,
    stringsAsFactors = FALSE
  )
  # Cold start (< min_train_matches) warns and returns base predictions untouched
  expect_warning(
    res_cold <- torp:::.apply_afl_huber_ortho_pipeline(
      preds[1:15, ], results_df = NULL, xg_df = NULL, teams_df = NULL, min_train_matches = 50L
    ),
    "skipped"
  )
  expect_null(res_cold$head)
  expect_identical(res_cold$preds$pred_win, preds$pred_win[1:15])

  # Normal fit on >= min_train_matches updates predictions cleanly with zero sign disagreements
  res_ok <- suppressMessages(torp:::.apply_afl_huber_ortho_pipeline(
    preds, results_df = NULL, xg_df = NULL, teams_df = NULL, min_train_matches = 50L
  ))
  expect_s3_class(res_ok$head, "afl_huber_ortho_head")
  expect_true(all(is.finite(res_ok$preds$pred_win)))
  expect_true(all(res_ok$preds$pred_win > 0 & res_ok$preds$pred_win < 1))
  dis <- abs(res_ok$preds$pred_margin) > 1 &
    abs(res_ok$preds$pred_win - 0.5) > 0.02 &
    sign(res_ok$preds$pred_margin) != sign(res_ok$preds$pred_win - 0.5)
  expect_false(any(dis))

  # Production default MATCH_USE_JOINT_RIDGE = TRUE runs end-to-end with results + venue + xScore
  expect_true(isTRUE(torp:::MATCH_USE_JOINT_RIDGE))
  res_df <- data.frame(
    match_id       = preds$match_id,
    utc_start_time = paste0(preds$season, "-", sprintf("%02d", pmin(12L, 3L + (preds$round %% 6L))), "-15T09:00:00Z"),
    home_team_name = preds$home_team,
    away_team_name = preds$away_team,
    venue_name     = rep(c("M.C.G.", "Adelaide Oval", "Perth Stadium", "Gabba"), length.out = nrow(preds)),
    home_score     = pmax(30, round(85 + preds$margin / 2)),
    away_score     = pmax(30, round(85 - preds$margin / 2)),
    stringsAsFactors = FALSE
  )
  preds_v <- preds
  preds_v$utc_start_time <- res_df$utc_start_time
  preds_v$venue <- res_df$venue_name
  res_jt <- suppressMessages(torp:::.apply_afl_huber_ortho_pipeline(
    preds_v, results_df = res_df, xg_df = NULL, teams_df = NULL, min_train_matches = 50L
  ))
  expect_s3_class(res_jt$head, "afl_huber_ortho_head")
  expect_lte(res_jt$head$logit_scale, 1.00)
  expect_true(all(is.finite(res_jt$preds$pred_win)))
  expect_true(all(is.finite(res_jt$preds$pred_margin)))
  expect_true(all(res_jt$preds$pred_win > 0 & res_jt$preds$pred_win < 1))
})
