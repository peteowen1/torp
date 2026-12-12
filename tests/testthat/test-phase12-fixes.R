# Regression & unit tests for Phase 1 and Phase 2 fixes:
#   - label_wp stoppage recomputation in clean_model_data_epv()
#   - AFL structural WP (add_wp_prematch_strength, train_wp_structural, predict_wp_structural)
#   - B56 legacy scale removal on v4 frames
#   - PSV_ROLE_CENTRE_BY_ROUND = TRUE leak prevention
#   - MIDFIELDER_FORWARD -> MEDIUM_FORWARD collapse in .prepare_final_dataframe()
#   - MATCH_USE_XRAPM = FALSE default gate

test_that("clean_model_data_epv recomputes label_wp when throw_in lead team changes", {
  # Simulate clean_pbp() output where a stoppage row (throw_in = 1) originally
  # had team_id_mdl = away (home = 0, label_wp = 0 because home won 100-60),
  # preceded by an irrelevant row that clean_model_data_epv() filters out, so
  # after filtering the next row is home team (team_id = "H", home = 1).
  df <- data.frame(
    match_id = rep("CD_M20260140101", 4),
    period = rep(1L, 4),
    tot_goals = rep(0L, 4),
    throw_in = c(0L, 1L, 0L, 0L),
    description = c("Kick", "Out of Bounds", "Spoil", "Handball"),
    team_id = c("H", NA_character_, "A", "H"),
    team_id_mdl = c("H", "A", "A", "H"),
    home_team_id = rep("H", 4),
    away_team_id = rep("A", 4),
    home = c(1L, 0L, 0L, 1L),
    home_score = rep(100L, 4),
    away_score = rep(60L, 4),
    label_wp = c(1, 0, 0, 1),
    x = c(10, 0, 5, 20),
    y = c(5, 0, 2, 10),
    lead_x_tot = c(0, 5, 20, 20),
    lead_y_tot = c(0, 2, 10, 10),
    home_points = c(12L, 12L, 12L, 12L),
    away_points = c(6L, 6L, 6L, 6L),
    period_seconds = c(100, 110, 112, 115),
    venue_length = rep(160, 4),
    player_name = c("P1", NA_character_, "P2", "P3"),
    play_type = c("kick", "other", "other", "handball"),
    phase_of_play = c("general_play", "general_play", "general_play", "handball_received"),
    stringsAsFactors = FALSE
  )

  out <- clean_model_data_epv(df)
  oob <- out[out$description == "Out of Bounds", ]
  expect_equal(nrow(oob), 1L)
  # Spoil was filtered out, so Out of Bounds now leads into Handball (team H, home = 1)
  expect_identical(oob$team_id_mdl, "H")
  expect_identical(oob$home, 1L)
  # label_wp must match the updated home = 1L (home won 100 > 60 -> label_wp = 1)
  expect_equal(oob$label_wp, 1)
})

test_that("structural WP joins pre-match strength, trains brownian & xgboost, and obeys monotonicity", {
  set.seed(123)
  n_matches <- 20L
  rows_per <- 30L
  n <- n_matches * rows_per
  mids <- sprintf("M%03d", seq_len(n_matches))
  pm_true <- stats::rnorm(n_matches, 0, 25)
  # Simulate outcomes driven by pre-match margin + score margin
  home_win <- as.numeric(pm_true + stats::rnorm(n_matches, 0, 20) > 0)

  pbp <- data.frame(
    match_id = rep(mids, each = rows_per),
    period = rep(rep(1:4, length.out = rows_per), times = n_matches),
    est_match_remaining = rep(seq(4700, 100, length.out = rows_per), times = n_matches),
    home = sample(c(0L, 1L), n, replace = TRUE),
    stringsAsFactors = FALSE
  )
  # Margin drifts toward final sign
  m_idx <- match(pbp$match_id, mids)
  frac_done <- 1 - pbp$est_match_remaining / 4800
  final_sign <- ifelse(home_win[m_idx] == 1, 1, -1)
  m_home <- round(final_sign * 30 * frac_done + stats::rnorm(n, 0, 10))
  pbp$home_points <- pmax(0, 40 + m_home)
  pbp$away_points <- pmax(0, 40 - m_home)
  pbp$label_wp <- ifelse(pbp$home == 1L, home_win[m_idx], 1 - home_win[m_idx])
  pbp$exp_pts <- stats::runif(n, -1.5, 2.5)
  pbp$goal <- 0.20; pbp$behind <- 0.15; pbp$no_score <- 0.45
  pbp$opp_behind <- 0.10; pbp$opp_goal <- 0.10

  mp <- data.frame(match_id = mids, pred_margin = pm_true, stringsAsFactors = FALSE)
  pbp_j <- add_wp_prematch_strength(pbp, mp)
  expect_true("pred_margin" %in% names(pbp_j))
  expect_equal(nrow(pbp_j), n)

  # Brownian backend
  mdl_b <- suppressMessages(train_wp_structural(pbp_j, method = "brownian", nfolds = 3L))
  expect_s3_class(mdl_b, "torp_wp_structural")
  expect_true(is.finite(mdl_b$cv_logloss))

  p_epv <- predict_wp_structural(mdl_b, pbp_j, threat_mode = "epv_shift")
  p_ex5 <- predict_wp_structural(mdl_b, pbp_j, threat_mode = "exact5")
  p_brd <- predict_wp_structural(mdl_b, pbp_j, threat_mode = "board_only")
  p_agn <- predict_wp_structural(mdl_b, pbp_j, threat_mode = "epv_shift", team_agnostic = TRUE)

  expect_true(all(p_epv >= 0 & p_epv <= 1))
  expect_true(all(p_ex5 >= 0 & p_ex5 <= 1))
  expect_true(all(p_brd >= 0 & p_brd <= 1))
  expect_false(isTRUE(all.equal(p_epv, p_agn)))

  # Monotonicity in home margin and pre-match strength (home possession)
  probe <- data.frame(
    match_id = rep("M001", 3), period = c(2L, 2L, 2L),
    est_match_remaining = c(2400, 2400, 2400), home = c(1L, 1L, 1L),
    home_points = c(40, 52, 64), away_points = c(50, 50, 50),
    pred_margin = c(0, 0, 0), exp_pts = c(0, 0, 0)
  )
  p_m <- predict_wp_structural(mdl_b, probe, threat_mode = "epv_shift")
  expect_true(p_m[1] < p_m[2] && p_m[2] < p_m[3])

  probe_pm <- probe
  probe_pm$home_points <- c(50, 50, 50)
  probe_pm$pred_margin <- c(-20, 0, 20)
  p_pm <- predict_wp_structural(mdl_b, probe_pm, threat_mode = "epv_shift")
  expect_true(p_pm[1] < p_pm[2] && p_pm[2] < p_pm[3])

  # XGBoost backend smoke test
  if (requireNamespace("xgboost", quietly = TRUE)) {
    mdl_x <- suppressMessages(train_wp_structural(pbp_j, method = "xgboost", nfolds = 3L, nrounds = 20L))
    expect_s3_class(mdl_x, "torp_wp_structural")
    px <- predict_wp_structural(mdl_x, pbp_j, threat_mode = "exact5")
    expect_true(all(px >= 0 & px <= 1))
  }
})

test_that("B56: centre_epv_by_position does not apply legacy EPV_POINTS_SCALE = 0.919 to v4 frames", {
  pgd <- data.table::data.table(
    player_id = paste0("P", 1:6),
    season = 2026L, round = 1L,
    position_group = rep("MIDFIELDER", 6),
    time_on_ground_percentage = rep(80, 6),
    epv_recv_adj = c(-3, -2, -1, 1, 2, 3),
    epv_disp_adj = c(3, 2, 1, -1, -2, -3),
    epv_spoil_adj = rep(0, 6),
    epv_hitout_adj = rep(0, 6),
    epv_adj = rep(0, 6)
  )
  attr(pgd, "epv_engine") <- "v4"
  out <- suppressMessages(centre_epv_by_position(pgd))
  # Already zero-mean within MIDFIELDER; v4 must keep exact 1.0x scale (NOT 0.919x)
  expect_equal(out$epv_recv_adj, c(-3, -2, -1, 1, 2, 3), tolerance = 1e-10)
  expect_equal(out$epv_disp_adj, c(3, 2, 1, -1, -2, -3), tolerance = 1e-10)
})

test_that("PSV_ROLE_CENTRE_BY_ROUND is TRUE and prevents future-season leakage", {
  expect_true(isTRUE(PSV_ROLE_CENTRE_BY_ROUND))
  coef_df <- data.frame(stat_name = "kicks", beta = 1, stringsAsFactors = FALSE)
  s25 <- data.table::data.table(
    player_id = c("P1", "P2"), player_name = c("A", "B"),
    season = 2025L, round = 1L, match_id = c("M1", "M1"),
    position_group = c("MIDFIELDER", "MIDFIELDER"),
    lineup_position = c("C", "C"),
    tog = c(1, 1), kicks = c(10, 20)
  )
  s26 <- data.table::data.table(
    player_id = c("P3", "P4"), player_name = c("C", "D"),
    season = 2026L, round = 1L, match_id = c("M2", "M2"),
    position_group = c("MIDFIELDER", "MIDFIELDER"),
    lineup_position = c("C", "C"),
    tog = c(1, 1), kicks = c(100, 120)
  )
  p25_alone <- calculate_psv(s25, coef_df, center = TRUE)
  p25_with26 <- calculate_psv(rbind(s25, s26), coef_df, center = TRUE)[season == 2025L]
  expect_equal(p25_alone$psv, p25_with26$psv, tolerance = 1e-12)
})

test_that(".prepare_final_dataframe collapses MIDFIELDER_FORWARD to MEDIUM_FORWARD", {
  plyr_tm <- data.frame(
    player_id = c("P1", "P2"),
    player_name = c("Mid Fwd", "Key Def"),
    team = c("Team A", "Team B"),
    position = c("MIDFIELDER_FORWARD", "KEY_DEFENDER"),
    season = c(2026L, 2026L),
    date_of_birth = as.Date(c("2000-01-01", "1999-01-01")),
    stringsAsFactors = FALSE
  )
  pgd <- data.frame(
    player_id = c("P1", "P2"),
    player_name = c("Mid Fwd", "Key Def"),
    epr = c(2.0, 1.0), epr_recv = c(1.0, 0.5), epr_disp = c(1.0, 0.5),
    epr_spoil = c(0, 0), epr_hitout = c(0, 0),
    gms = c(20L, 20L), wt_gms = c(15, 15), wt_tog = c(80, 80),
    wt_gms_recv = c(15, 15), wt_gms_disp = c(15, 15),
    wt_gms_spoil = c(15, 15), wt_gms_hitout = c(15, 15),
    pred_tog = c(0.8, 0.8), pred_selection = c(0.9, 0.9), pred_cond_tog = c(0.85, 0.85),
    stringsAsFactors = FALSE
  )
  fix_sum <- data.frame(season = 2026L, round = 1L, ref_date = as.Date("2026-03-15"))
  out <- torp:::.prepare_final_dataframe(plyr_tm, pgd, 2026L, 1L, fix_summary = fix_sum)
  expect_false(any(out$position_group == "MIDFIELDER_FORWARD", na.rm = TRUE))
  expect_identical(out$position_group[out$player_id == "P1"], "MEDIUM_FORWARD")
  expect_identical(out$position_group[out$player_id == "P2"], "KEY_DEFENDER")
})

test_that("MATCH_USE_XRAPM is FALSE by default and gates xrapm_diff out of match XGBoost", {
  expect_false(isTRUE(MATCH_USE_XRAPM))
  src <- paste(deparse(body(torp:::.train_match_xgb)), collapse = "\n")
  expect_true(grepl("MATCH_USE_XRAPM", src, fixed = TRUE))
})
