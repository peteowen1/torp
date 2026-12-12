# Tests for forecast_player_stats(), TOG% model, and matchup projection model in R/stat_preds.R

test_that("forecast_player_stats uses cond_tog_rating with SUB -> 0.33 and supports clearances and inside50s", {
  skills <- data.table::data.table(
    player_id = c("P1", "P2", "P3"),
    player_name = c("Mid Star", "Named Sub", "Emergency"),
    season = 2026L,
    round = 10L,
    pos_group = c("MIDFIELDER", "MEDIUM_FORWARD", "KEY_DEFENDER"),
    cond_tog_rating = c(0.85, 0.78, 0.82),
    pred_tog = c(0.40, 0.20, 0.10), # unconditional pred_tog must be ignored!
    disposals_rating = c(30, 18, 14),
    clearances_rating = c(8.0, 2.0, 0.5),
    inside50s_rating = c(6.0, 4.0, 1.0)
  )
  lineup <- data.table::data.table(
    player_id = c("P1", "P2", "P3"),
    season = 2026L,
    round = 10L,
    lineup_position = c("C", "SUB", "EMERG")
  )

  out <- forecast_player_stats(
    skills,
    stats = c("disposals", "clearances", "inside50s"),
    lineup = lineup
  )

  expect_s3_class(out, "data.table")
  expect_equal(out$exp_tog, c(0.85, 0.33, 0.0))
  # P1 uses cond_tog_rating (0.85), never unconditional pred_tog (0.40)
  expect_equal(out[player_id == "P1"]$pred_disposals, 30 * 0.85)
  expect_equal(out[player_id == "P1"]$pred_clearances, 8.0 * 0.85)
  expect_equal(out[player_id == "P1"]$pred_inside50s, 6.0 * 0.85)
  # P2 (SUB) uses 0.33
  expect_equal(out[player_id == "P2"]$pred_disposals, 18 * 0.33)
  expect_equal(out[player_id == "P2"]$pred_clearances, 2.0 * 0.33)
  expect_equal(out[player_id == "P2"]$pred_inside50s, 4.0 * 0.33)
  # P3 (EMERG) gets 0
  expect_equal(out[player_id == "P3"]$pred_disposals, 0)
  expect_equal(out[player_id == "P3"]$pred_clearances, 0)
  expect_equal(out[player_id == "P3"]$pred_inside50s, 0)
})

test_that("forecast_player_stats refuses unconditional pred_tog without cond_tog_rating", {
  bad_skills <- data.table::data.table(
    player_id = "P1",
    pred_tog = 0.45,
    disposals_rating = 25
  )
  expect_error(
    forecast_player_stats(bad_skills, stats = "disposals"),
    "unconditional.*pred_tog|cond_tog_rating"
  )
})

test_that("STAT_PRED_CORE_STATS includes clearances and inside50s alongside all 12 base stats", {
  expect_equal(length(torp:::STAT_PRED_CORE_STATS), 14L)
  expect_true(all(c("clearances", "inside50s", "disposals", "goals", "tackles") %in% torp:::STAT_PRED_CORE_STATS))
})

test_that("compute_causal_stat_matchup_features is strictly causal (future games never leak)", {
  set.seed(101)
  dates <- as.Date("2025-04-01") + seq(0, by = 7, length.out = 6)
  rows <- list()
  for (i in seq_along(dates)) {
    mid <- sprintf("M%02d", i)
    rows[[length(rows) + 1L]] <- data.table::data.table(
      match_id = mid, match_date = dates[i], venue_name = "MCG",
      player_id = c("A1", "A2", "B1", "B2"),
      team = c("TeamA", "TeamA", "TeamB", "TeamB"),
      opp = c("TeamB", "TeamB", "TeamA", "TeamA"),
      tog = c(0.85, 0.80, 0.85, 0.75),
      disposals = c(20, 15, 22, 18),
      goals = c(1, 2, 1, 0)
    )
  }
  df1 <- data.table::rbindlist(rows)
  df2 <- data.table::copy(df1)
  # Massively perturb the final match only
  df2[match_id == "M06", `:=`(disposals = disposals * 10, goals = goals + 20)]

  f1 <- compute_causal_stat_matchup_features(df1, stats = c("disposals", "goals"))
  f2 <- compute_causal_stat_matchup_features(df2, stats = c("disposals", "goals"))

  # Matches M01..M05 and even M06's pre-match features must be bit-identical
  expect_equal(f1$log_opp_disposals, f2$log_opp_disposals, tolerance = 1e-12)
  expect_equal(f1$log_venue_disposals, f2$log_venue_disposals, tolerance = 1e-12)
  expect_equal(f1$disposals_last5, f2$disposals_last5, tolerance = 1e-12)
  expect_equal(f1$tog_l1, f2$tog_l1, tolerance = 1e-12)
})

test_that("fit_stat_projection_model & fit_expected_tog_model improve OOS MAE/RMSE cleanly", {
  set.seed(2026)
  n_tr <- 1800L
  n_te <- 600L
  n <- n_tr + n_te
  slots <- sample(c("MIDFIELDER", "KEY_FORWARD", "BENCH", "SUB"), n,
                  replace = TRUE, prob = c(0.35, 0.30, 0.25, 0.10))
  pos <- ifelse(slots %in% c("BENCH", "SUB"), sample(c("MIDFIELDER", "KEY_FORWARD"), n, replace = TRUE), slots)
  cond_tog <- ifelse(pos == "MIDFIELDER", 0.82, 0.86) + stats::rnorm(n, 0, 0.04)
  cond_tog <- pmin(pmax(cond_tog, 0.65), 0.96)
  # True TOG: BENCH plays ~0.08 less than rating, SUB plays ~0.30, occasional early exit
  early_exit <- ifelse(slots != "SUB", stats::rbinom(n, 1, ifelse(slots == "BENCH", 0.06, 0.02)), 0L)
  true_tog <- ifelse(
    slots == "SUB",
    pmin(pmax(stats::rnorm(n, 0.30, 0.10), 0.05), 0.65),
    ifelse(early_exit == 1L, stats::runif(n, 0.15, 0.45),
           pmin(pmax(cond_tog - ifelse(slots == "BENCH", 0.08, 0) + stats::rnorm(n, 0, 0.04), 0.52), 0.99))
  )
  rate_disp <- ifelse(pos == "MIDFIELDER", 28, 13) + stats::rnorm(n, 0, 3)
  rate_goals <- ifelse(pos == "KEY_FORWARD", 2.1, 0.5) + stats::rnorm(n, 0, 0.2)
  rate_disp <- pmax(rate_disp, 5)
  rate_goals <- pmax(rate_goals, 0.1)

  log_opp_disp <- stats::rnorm(n, 0, 0.12)
  log_opp_goals <- stats::rnorm(n, 0, 0.18)
  pred_margin <- stats::rnorm(n, 0, 30)
  home <- stats::rbinom(n, 1, 0.5)

  mu_disp <- rate_disp * true_tog * exp(0.85 * log_opp_disp + 0.04 * home)
  mu_goals <- rate_goals * true_tog * exp(0.80 * log_opp_goals + 0.12 * (pred_margin / 20) + 0.05 * home)

  dt <- data.table::data.table(
    match_id = sprintf("M%04d", seq_len(n)),
    match_date = c(as.Date("2024-04-01") + sample(0:150, n_tr, replace = TRUE),
                   as.Date("2025-04-01") + sample(0:150, n_te, replace = TRUE)),
    player_id = sprintf("P%03d", sample(1:80, n, replace = TRUE)),
    pos_group = pos,
    named_pos_group = slots,
    lineup_position = ifelse(slots == "SUB", "SUB", ifelse(slots == "BENCH", "INT", "C")),
    cond_tog_rating = cond_tog,
    tog_l1 = pmin(pmax(true_tog + stats::rnorm(n, 0, 0.05), 0.15), 0.98),
    tog_l3 = pmin(pmax(true_tog + stats::rnorm(n, 0, 0.04), 0.15), 0.98),
    tog_l5 = pmin(pmax(true_tog + stats::rnorm(n, 0, 0.04), 0.15), 0.98),
    games_before = sample(0:50, n, replace = TRUE),
    tog = true_tog,
    home = home,
    pred_margin = pred_margin,
    log_pred_score = pred_margin / 200,
    disposals_rating = rate_disp,
    goals_rating = rate_goals,
    log_opp_disposals = log_opp_disp,
    log_opp_goals = log_opp_goals,
    log_venue_disposals = 0,
    log_venue_goals = 0,
    disposals = stats::rpois(n, mu_disp),
    goals = stats::rpois(n, mu_goals)
  )

  cutoff <- as.Date("2025-01-01")
  mod <- fit_stat_projection_model(
    dt, stats = c("disposals", "goals"),
    train_cutoff = cutoff, shrink_k = 1000, fit_tog = TRUE
  )
  expect_s3_class(mod, "torp_stat_projection_model")
  expect_s3_class(mod$tog_model, "torp_tog_model")
  expect_equal(mod$n_train, n_tr)

  te <- dt[match_date >= cutoff]
  p_base <- forecast_player_stats(te, stats = c("disposals", "goals"))
  p_upg  <- forecast_player_stats(te, stats = c("disposals", "goals"), projection_model = mod)

  # TOG% model improves over raw cond_tog_rating
  expect_lt(mean(abs(p_upg$exp_tog - te$tog)), mean(abs(p_base$exp_tog - te$tog)))

  # Upgraded projections improve OOS MAE and RMSE on both stats
  expect_lt(mean(abs(p_upg$pred_disposals - te$disposals)), mean(abs(p_base$pred_disposals - te$disposals)))
  expect_lt(sqrt(mean((p_upg$pred_disposals - te$disposals)^2)), sqrt(mean((p_base$pred_disposals - te$disposals)^2)))
  expect_lt(mean(abs(p_upg$pred_goals - te$goals)), mean(abs(p_base$pred_goals - te$goals)))
  expect_lt(sqrt(mean((p_upg$pred_goals - te$goals)^2)), sqrt(mean((p_base$pred_goals - te$goals)^2)))

  # Emergency override still produces strictly 0
  te_em <- data.table::copy(te[1:2])
  te_em[2, `:=`(lineup_position = "EMERG", named_pos_group = "EMERG")]
  p_em <- forecast_player_stats(te_em, stats = c("disposals", "goals"), projection_model = mod)
  expect_equal(p_em$exp_tog[2], 0)
  expect_equal(p_em$pred_disposals[2], 0)
  expect_equal(p_em$pred_goals[2], 0)
})
