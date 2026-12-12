# Tests for Hybrid Bottom-Up + Top-Down team stat forecaster and reconciliation in R/team_stat_preds.R

test_that("compute_causal_team_stat_features is strictly causal and aggregates player rows cleanly", {
  dates <- as.Date("2025-04-01") + seq(0, by = 7, length.out = 6)
  rows <- list()
  for (i in seq_along(dates)) {
    mid <- sprintf("M%02d", i)
    rows[[i]] <- data.table::data.table(
      match_id = mid, match_date = dates[i], venue_name = "MCG",
      player_id = c("A1", "A2", "B1", "B2"),
      team = c("TeamA", "TeamA", "TeamB", "TeamB"),
      opp  = c("TeamB", "TeamB", "TeamA", "TeamA"),
      home = c(1L, 1L, 0L, 0L),
      disposals = c(180, 170, 160, 150),
      marks = c(45, 40, 42, 38),
      goals = c(6, 5, 7, 4),
      is_roof = 0L, fc_precip = c(0, 0, 5, 0, 0, 2)[i], fc_wind = 15
    )
  }
  df1 <- data.table::rbindlist(rows)
  df2 <- data.table::copy(df1)
  df2[match_id == "M06", `:=`(disposals = disposals * 5, marks = marks * 5, goals = goals + 20)]

  t1 <- compute_causal_team_stat_features(df1, stats = c("disposals", "marks", "goals"))
  t2 <- compute_causal_team_stat_features(df2, stats = c("disposals", "marks", "goals"))

  expect_equal(nrow(t1), 12L)
  expect_equal(t1[match_id == "M01" & team == "TeamA"]$disposals, 350)
  # Strict causality: perturbing final match actuals leaves all pre-match features bit-identical
  expect_equal(t1$lg_disposals, t2$lg_disposals, tolerance = 1e-12)
  expect_equal(t1$own_shrunk_disposals, t2$own_shrunk_disposals, tolerance = 1e-12)
  expect_equal(t1$conc_shrunk_marks, t2$conc_shrunk_marks, tolerance = 1e-12)
  expect_equal(t1$log_ven_goals, t2$log_ven_goals, tolerance = 1e-12)
})

test_that("fit_team_stat_model & forecast_team_stats combine Top-Down and Bottom-Up into superior Hybrid", {
  set.seed(2026)
  n_matches <- 200L
  teams <- paste0("T", sprintf("%02d", 1:8))
  dates <- as.Date("2024-03-01") + rep(seq_len(n_matches), each = 2)
  mids  <- sprintf("M%03d", rep(seq_len(n_matches), each = 2))

  tm_vec <- character(2 * n_matches)
  opp_vec <- character(2 * n_matches)
  for (m in seq_len(n_matches)) {
    pair <- sample(teams, 2)
    tm_vec[2 * m - 1]  <- pair[1]; opp_vec[2 * m - 1] <- pair[2]
    tm_vec[2 * m]      <- pair[2]; opp_vec[2 * m]     <- pair[1]
  }
  home <- rep(c(1L, 0L), n_matches)
  pred_margin <- stats::rnorm(2 * n_matches, 0, 22)
  pred_total  <- stats::rnorm(2 * n_matches, 165, 12)
  wx_precip   <- stats::rbinom(2 * n_matches, 1, 0.15) * stats::runif(2 * n_matches, 1, 8)

  # Latent truth combines team/opp/weather (captured by TD) + lineup personnel shock (captured by BU)
  pers_shock <- stats::rnorm(2 * n_matches, 0, 0.08)
  mu_disp <- 350 * exp(0.03 * (pred_margin / 20) + pers_shock)
  mu_mrks <- 88 * exp(-0.12 * log1p(wx_precip) + 0.04 * (pred_margin / 20) + pers_shock)

  dt <- data.table::data.table(
    match_id = mids, match_date = dates, team = tm_vec, opp = opp_vec,
    venue_name = "MCG", home = home,
    pred_margin = pred_margin, pred_total = pred_total,
    is_roof = 0L, fc_precip = wx_precip, fc_wind = 12,
    disposals = stats::rpois(2 * n_matches, mu_disp),
    marks = stats::rpois(2 * n_matches, mu_mrks)
  )
  # Synthetic Bottom-Up player sums (aligned to exact (match_id, team) BEFORE reordering!)
  bu_dt <- data.table::data.table(
    match_id = dt$match_id, team = dt$team,
    bu_disposals = pmax(mu_disp + stats::rnorm(nrow(dt), 0, 14), 100),
    bu_marks     = pmax(mu_mrks + stats::rnorm(nrow(dt), 0, 7), 20)
  )
  dt <- compute_causal_team_stat_features(dt, stats = c("disposals", "marks"))
  # Create 2-player mock player_preds that sum to bu_dt
  pl_preds <- data.table::rbindlist(list(
    data.table::data.table(match_id = bu_dt$match_id, team = bu_dt$team, player_id = "P1",
                           pred_disposals = 0.6 * bu_dt$bu_disposals, pred_marks = 0.6 * bu_dt$bu_marks),
    data.table::data.table(match_id = bu_dt$match_id, team = bu_dt$team, player_id = "P2",
                           pred_disposals = 0.4 * bu_dt$bu_disposals, pred_marks = 0.4 * bu_dt$bu_marks)
  ))

  cutoff_tune <- dates[200]
  cutoff_test <- dates[300]
  mod_pre <- fit_team_stat_model(dt, stats = c("disposals", "marks"), train_cutoff = cutoff_tune)
  expect_s3_class(mod_pre, "torp_team_stat_model")

  # Learn hybrid weights strictly on Tune slice [cutoff_tune, cutoff_test)
  tune_dt <- dt[match_date >= cutoff_tune & match_date < cutoff_test]
  tune_fc <- forecast_team_stats(mod_pre, tune_dt, player_preds = pl_preds)
  tune_ev <- merge(tune_dt[, .(match_id, team, disposals, marks)],
                   tune_fc[, .(match_id, team, td_disposals, bu_disposals, td_marks, bu_marks)],
                   by = c("match_id", "team"))

  mod_final <- fit_team_stat_model(dt, stats = c("disposals", "marks"),
                                   train_cutoff = cutoff_test, tune_eval = tune_ev)
  expect_true(all(mod_final$hybrid_weights >= 0 & mod_final$hybrid_weights <= 1))

  te_dt <- dt[match_date >= cutoff_test]
  fc_te <- forecast_team_stats(mod_final, te_dt, player_preds = pl_preds)
  ev_te <- merge(te_dt[, .(match_id, team, disposals, marks)], fc_te, by = c("match_id", "team"))

  # Verify exact convex identity pred = w*bu + (1-w)*td
  w_d <- mod_final$hybrid_weights[["disposals"]]
  expect_equal(ev_te$pred_disposals, w_d * ev_te$bu_disposals + (1 - w_d) * ev_te$td_disposals, tolerance = 1e-10)

  # Hybrid RMSE beats both pure Top-Down and pure Bottom-Up on holdout marks
  rmse_td  <- sqrt(mean((ev_te$td_marks - ev_te$marks)^2))
  rmse_bu  <- sqrt(mean((ev_te$bu_marks - ev_te$marks)^2))
  rmse_hyb <- sqrt(mean((ev_te$pred_marks - ev_te$marks)^2))
  expect_lt(rmse_hyb, rmse_td)
  expect_lt(rmse_hyb, rmse_bu)
})

test_that("reconcile_player_to_team_stats enforces exact coherence while preserving zeros and row order", {
  pl <- data.table::data.table(
    match_id = c("M1", "M1", "M1", "M2", "M2"),
    team = c("T1", "T1", "T1", "T1", "T1"),
    player_id = c("P1", "P2", "EM", "P1", "P2"),
    pred_disposals = c(25, 15, 0, 30, 20),
    pred_goals = c(2.0, 1.0, 0.0, 1.5, 0.5)
  )
  tm <- data.table::data.table(
    match_id = c("M1", "M2"),
    team = c("T1", "T1"),
    pred_disposals = c(44.0, 45.0),
    pred_goals = c(3.6, 2.4)
  )

  rec <- reconcile_player_to_team_stats(pl, tm)
  # Row order preserved
  expect_equal(rec$player_id, pl$player_id)
  # Exact emergency zero preserved
  expect_equal(rec[player_id == "EM"]$pred_disposals, 0)
  expect_equal(rec[player_id == "EM"]$pred_goals, 0)
  # Exact hierarchical sum coherence
  sums <- rec[, .(s_disp = sum(pred_disposals), s_goals = sum(pred_goals)), by = .(match_id, team)]
  expect_equal(sums[match_id == "M1"]$s_disp, 44.0, tolerance = 1e-10)
  expect_equal(sums[match_id == "M2"]$s_disp, 45.0, tolerance = 1e-10)
  expect_equal(sums[match_id == "M1"]$s_goals, 3.6, tolerance = 1e-10)
  expect_equal(sums[match_id == "M2"]$s_goals, 2.4, tolerance = 1e-10)
  # Proportions preserved within team
  expect_equal(rec[match_id == "M1" & player_id == "P1"]$pred_disposals /
                 rec[match_id == "M1" & player_id == "P2"]$pred_disposals, 25 / 15, tolerance = 1e-10)
})
