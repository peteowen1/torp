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

test_that("fit_stat_projection_model guards against cold-start zero-rating rows", {
  set.seed(42)
  n <- 400L
  dt <- data.table::data.table(
    match_id = sprintf("M%03d", seq_len(n)),
    match_date = as.Date("2021-04-01") + seq_len(n),
    player_id = sprintf("P%02d", sample(1:20, n, replace = TRUE)),
    pos_group = sample(c("MIDFIELDER", "KEY_FORWARD"), n, replace = TRUE),
    named_pos_group = sample(c("MIDFIELDER", "KEY_FORWARD", "BENCH"), n, replace = TRUE),
    cond_tog_rating = stats::runif(n, 0.72, 0.90),
    tog = stats::runif(n, 0.70, 0.92),
    disposals_rating = stats::runif(n, 14, 30)
  )
  dt[, disposals := stats::rpois(n, disposals_rating * tog)]

  # Inject 25 cold-start unrated rows with disposals_rating == 0 and real disposals ~16
  cold <- dt[1:25]
  cold[, `:=`(disposals_rating = 0, cond_tog_rating = 0.5, disposals = 16L)]
  dt_all <- data.table::rbindlist(list(cold, dt))

  mod <- fit_stat_projection_model(dt_all, stats = "disposals", fit_tog = FALSE)
  expect_equal(mod$n_train, n)
  # log_rate coefficient must stay near 0 (not ~ -1.0 as happens without the guard!)
  lr_coef <- stats::coef(mod$stat_fits$disposals$fit_all)[["log_rate"]]
  expect_true(is.finite(lr_coef) && abs(lr_coef) < 0.35)
})

test_that("compute_causal_usage_features is strictly causal and detects ruck usage vacuum", {
  dates <- as.Date("2025-04-01") + c(0, 7, 14)
  rows <- list()
  for (i in seq_along(dates)) {
    # Round 3: Primary ruck R1 is OUT, replaced by forward F2 -> R2 becomes solo ruck!
    pids <- if (i < 3L) c("R1", "R2", "M1", "D1") else c("F2", "R2", "M1", "D1")
    lps  <- if (i < 3L) c("RK", "FF", "C", "HBFL") else c("FF", "RK", "C", "HBFL")
    posg <- if (i < 3L) c("RUCK", "RUCK", "MIDFIELDER", "MEDIUM_DEFENDER") else c("KEY_FORWARD", "RUCK", "MIDFIELDER", "MEDIUM_DEFENDER")
    r_ho <- if (i < 3L) c(32, 12, 0.2, 0.1) else c(0.5, 12, 0.2, 0.1)
    r_rk <- if (i < 3L) c(60, 22, 1, 0.5) else c(2, 22, 1, 0.5)
    rows[[i]] <- data.table::data.table(
      match_id = sprintf("M%02d", i), match_date = dates[i],
      team = "T1", opp = "T2", player_id = pids,
      lineup_position = lps, sr_pos_group = posg,
      sr_cond_tog_rating = 0.85,
      sr_hitouts_rating = r_ho,
      sr_ruck_contests_rating = r_rk,
      sr_centre_bounce_attendances_rating = c(18, 6, 22, 0),
      sr_kickins_rating = c(0, 0, 0.5, 6),
      sr_disposals_rating = c(15, 13, 28, 20),
      centre_bounce_attendances = c(18, 6, 20, 0),
      kickins = c(0, 0, 0, 6),
      ruck_contests = if (i < 3L) c(60, 20, 0, 0) else c(0, 75, 0, 0),
      is_roof = c(0L, 1L, 0L)[i],
      fc_precip = c(0, 8.0, 4.0)[i],
      fc_wind = c(10, 30, 25)[i]
    )
  }
  df1 <- data.table::rbindlist(rows)
  df2 <- data.table::copy(df1)
  df2[match_id == "M03", `:=`(centre_bounce_attendances = 99, ruck_contests = 99, kickins = 99)]

  u1 <- compute_causal_usage_features(df1, stats = c("hitouts", "disposals"))
  u2 <- compute_causal_usage_features(df2, stats = c("hitouts", "disposals"))

  # Strictly causal: perturbing final match actuals leaves all pre-match features identical
  expect_equal(u1$cba_pct_l5, u2$cba_pct_l5, tolerance = 1e-12)
  expect_equal(u1$rk_sh_l5, u2$rk_sh_l5, tolerance = 1e-12)
  expect_equal(u1$ki_sh_l5, u2$ki_sh_l5, tolerance = 1e-12)
  expect_equal(u1$tm_vac_hitouts, u2$tm_vac_hitouts, tolerance = 1e-12)

  # When R1 is out in M03, R2 sees sharp positive hitouts vacuum, much lower log_other_ho, and solo_ruck == 1
  r2_m2 <- u1[match_id == "M02" & player_id == "R2"]
  r2_m3 <- u1[match_id == "M03" & player_id == "R2"]
  expect_gt(r2_m3$tm_vac_hitouts, r2_m2$tm_vac_hitouts + 0.5)
  expect_lt(r2_m3$log_other_ho, r2_m2$log_other_ho - 1.5)
  expect_equal(r2_m3$solo_ruck, 1)
  expect_equal(r2_m3$is_top_ruck, 1)

  # Closed roof (M02) zeros out rain & wind; open roof (M03) preserves them
  expect_equal(unique(u1[match_id == "M02"]$log_wx_precip), 0)
  expect_equal(unique(u1[match_id == "M02"]$wx_wind_sc), 0)
  expect_gt(unique(u1[match_id == "M03"]$log_wx_precip), 1.5)
  expect_gt(unique(u1[match_id == "M03"]$wx_wind_sc), 1.0)
})

test_that("normalize_team_tog conserves physical 18.0 on-field players under no-sub 23-player lineups", {
  set.seed(123)
  # Synthetic training set with 2025-style 18 starters + 4 INT + 1 SUB
  n_tm <- 20L
  slots_tr <- c("FB","BPL","BPR","CHB","HBFL","HBFR","C","WL","WR","RK","R","RR",
                "CHF","HFFL","HFFR","FF","FPL","FPR","INT","INT","INT","INT","SUB")
  tr <- data.table::rbindlist(lapply(seq_len(n_tm), function(m) {
    data.table::data.table(
      match_id = sprintf("TR%02d", m), team = "T1",
      match_date = as.Date("2025-04-01") + m,
      player_id = sprintf("P%02d", 1:23),
      lineup_position = slots_tr,
      cond_tog_rating = ifelse(slots_tr == "SUB", 0.78, ifelse(slots_tr == "INT", 0.74, 0.83)),
      tog = ifelse(slots_tr == "SUB", 0.32, ifelse(slots_tr == "INT", 0.73, 0.82))
    )
  }))
  tm <- fit_expected_tog_model(tr)
  expect_true(isTRUE(tm$use_fine_slot))

  # 2026-style NO-SUB lineup: 18 starters + 5 INT (0 SUB)
  slots_26 <- c(slots_tr[1:22], "INT")
  te26 <- data.table::data.table(
    match_id = "M2026_1", team = "T1",
    player_id = sprintf("P%02d", 1:23),
    lineup_position = slots_26,
    cond_tog_rating = ifelse(slots_26 == "INT", 0.75, 0.83)
  )
  p_raw  <- predict_expected_tog(tm, te26, normalize_team_tog = FALSE)
  p_norm <- predict_expected_tog(tm, te26, normalize_team_tog = TRUE)

  # Unnormalized over-sums above 18 due to 5th INT replacing SUB; normalized sums to exact 18.0!
  expect_gt(sum(p_raw), 18.1)
  expect_equal(sum(p_norm), 18.0, tolerance = 1e-6)
  expect_true(all(p_norm <= 0.99 & p_norm > 0))
})

test_that("predict_stat_probabilities improves OOS Log-Loss over naive Poisson on overdispersed + early-exit data", {
  set.seed(999)
  n_tr <- 1500L
  n_te <- 1500L
  n <- n_tr + n_te
  slots <- sample(c("MIDFIELDER", "BENCH", "SUB"), n, replace = TRUE, prob = c(0.65, 0.25, 0.10))
  cond_tog <- pmin(pmax(stats::rnorm(n, 0.82, 0.04), 0.65), 0.95)
  p_ex_true <- ifelse(slots == "BENCH", 0.10, ifelse(slots == "MIDFIELDER", 0.04, 0))
  is_ex <- ifelse(slots != "SUB", stats::rbinom(n, 1, p_ex_true), 0L)
  tog <- ifelse(
    slots == "SUB",
    pmin(pmax(stats::rnorm(n, 0.32, 0.14), 0.05), 0.70),
    ifelse(is_ex == 1L, stats::runif(n, 0.12, 0.42),
           pmin(pmax(cond_tog + stats::rnorm(n, 0, 0.04), 0.55), 0.98))
  )
  rate <- stats::runif(n, 15, 32)
  # Overdispersed NB counts (theta = 15) driven by true realized TOG
  disp <- stats::rnbinom(n, size = 15, mu = rate * tog)

  dt <- data.table::data.table(
    match_id = sprintf("M%04d", seq_len(n)),
    match_date = c(rep(as.Date("2024-06-01"), n_tr), rep(as.Date("2025-06-01"), n_te)),
    player_id = sprintf("P%03d", sample(1:60, n, replace = TRUE)),
    pos_group = "MIDFIELDER",
    named_pos_group = slots,
    lineup_position = ifelse(slots == "SUB", "SUB", ifelse(slots == "BENCH", "INT", "C")),
    cond_tog_rating = cond_tog,
    tog = tog,
    disposals_rating = rate,
    disposals = disp
  )
  mod <- fit_stat_projection_model(dt, stats = "disposals", train_cutoff = as.Date("2025-01-01"),
                                   fit_tog = TRUE, fit_dispersion = TRUE)
  expect_true("disposals" %in% names(mod$dispersion))
  expect_lt(mod$dispersion$disposals$theta_sub, mod$dispersion$disposals$theta_ok)

  te <- dt[match_date >= as.Date("2025-01-01")]
  fc <- forecast_player_stats(te, stats = "disposals", projection_model = mod, normalize_team_tog = FALSE)
  pr_pois <- predict_stat_probabilities(fc, "disposals", c(15, 20, 25), projection_model = mod, method = "poisson")
  pr_mix  <- predict_stat_probabilities(fc, "disposals", c(15, 20, 25), projection_model = mod, method = "tog_nb_mixture")

  # Monotonicity across thresholds: P(X>=15) >= P(X>=20) >= P(X>=25)
  expect_true(all(pr_mix$prob_disposals_ge_15 >= pr_mix$prob_disposals_ge_20 - 1e-12))
  expect_true(all(pr_mix$prob_disposals_ge_20 >= pr_mix$prob_disposals_ge_25 - 1e-12))

  ll <- function(y, p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -mean(y * log(p) + (1 - y) * log(1 - p)) }
  y15 <- as.integer(te$disposals >= 15L)
  y25 <- as.integer(te$disposals >= 25L)
  expect_lt(ll(y15, pr_mix$prob_disposals_ge_15), ll(y15, pr_pois$prob_disposals_ge_15))
  expect_lt(ll(y25, pr_mix$prob_disposals_ge_25), ll(y25, pr_pois$prob_disposals_ge_25))
})

test_that("fit_stat_projection_model supports roof-shielded humidity, pooled pred_total on goals, and ZINB probabilities", {
  set.seed(20261215)
  n <- 1200L
  is_roof <- rep(c(0L, 0L, 1L), length.out = n)
  fc_hum <- ifelse(is_roof == 1L, 90, runif(n, 45, 95))
  fc_precip <- ifelse(is_roof == 1L, 5, rgamma(n, 0.5, 0.5))
  pred_tot <- rnorm(n, 165, 14)
  r_goals <- rgamma(n, 2, 2.5)
  # True DGP: goals increase with pred_total and drop with outdoor humidity; zero-inflated (25% structural zeros)
  eff_hum <- ifelse(is_roof == 1L, -2.0, (fc_hum - 70) / 10)
  mu_true <- pmax(r_goals * 0.8 * exp(0.15 * (pred_tot - 165) / 20 - 0.06 * eff_hum), 0.05)
  is_zero <- rbinom(n, 1, 0.25) == 1L
  goals <- ifelse(is_zero, 0L, rnbinom(n, size = 4, mu = mu_true))

  dt <- data.table::data.table(
    match_id = sprintf("M%03d", rep(1:120, each = 10)),
    match_date = as.Date("2024-03-01") + rep(0:119, each = 10) * 3L,
    player_id = sprintf("P%03d", rep(1:40, length.out = n)),
    team = rep(c("A", "B"), length.out = n),
    pos_group = rep("MEDIUM_FORWARD", n),
    lineup_position = rep(c("FF", "CHF", "HFFL", "SUB"), length.out = n),
    venue_name = ifelse(is_roof == 1L, "Marvel Stadium", "MCG"),
    is_roof = is_roof,
    fc_precip = fc_precip,
    fc_wind = 15,
    fc_humidity = fc_hum,
    pred_total = pred_tot,
    cond_tog_rating = 0.80,
    tog = 0.80,
    disposals_rating = 15,
    goals_rating = r_goals,
    goals = goals
  )

  # Verify roof-shielded humidity extraction
  wx <- torp:::.extract_causal_weather(dt)
  expect_equal(wx$wx_humid[is_roof == 1L], rep(-2.0, sum(is_roof == 1L)))
  expect_equal(wx$is_roof, as.numeric(is_roof))

  mod <- fit_stat_projection_model(
    dt, stats = "goals", train_cutoff = as.Date("2024-10-01"),
    fit_tog = FALSE, fit_dispersion = TRUE
  )
  expect_true(!is.null(mod$dispersion$goals$zinb))
  expect_true("pred_total" %in% mod$stat_fits$goals$active_po)
  expect_true("wx_humid" %in% mod$stat_fits$goals$active_po)

  te <- dt[match_date >= as.Date("2024-10-01")]
  fc <- forecast_player_stats(te, stats = "goals", projection_model = mod, normalize_team_tog = FALSE)
  pr_zinb <- predict_stat_probabilities(fc, "goals", c(1, 2, 3), projection_model = mod, method = "zinb")
  expect_true(all(pr_zinb$prob_goals_ge_1 >= pr_zinb$prob_goals_ge_2 - 1e-12))
  expect_true(all(pr_zinb$prob_goals_ge_2 >= pr_zinb$prob_goals_ge_3 - 1e-12))
  expect_true(all(pr_zinb$prob_goals_ge_1 >= 0 & pr_zinb$prob_goals_ge_1 <= 1))
})
