test_that("compute_afl_late_out_features quantifies late outs and rating delta accurately", {
  ini <- data.frame(
    match_id = rep("M1", 4),
    team_type = c("home", "home", "away", "away"),
    player_id = c("H1", "H2", "A1", "A2"),
    stringsAsFactors = FALSE
  )
  fin <- data.frame(
    match_id = rep("M1", 4),
    team_type = c("home", "home", "away", "away"),
    player_id = c("H1", "H3", "A1", "A2"),
    stringsAsFactors = FALSE
  )
  pr <- data.frame(player_id = c("H1", "H2", "H3", "A1", "A2"), torp = c(5, 8, 2, 4, 4))
  out <- compute_afl_late_out_features(ini, fin, pr)
  expect_equal(out$home_late_outs, 1L)
  expect_equal(out$away_late_outs, 0L)
  expect_equal(out$late_outs_diff, 1L)
  expect_equal(out$home_late_out_rating_delta, -6.0)
  expect_equal(out$late_out_rating_diff, -6.0)
})

test_that("price_afl_derivatives conserves margin band probabilities and responds to wet-ball weather", {
  d <- price_afl_derivatives(c(15, -15), pred_total = c(165, 165), wet_ball_index = c(0.0, 0.8))
  tot_p <- d$p_home_40plus + d$p_home_1_39 + d$p_draw + d$p_away_1_39 + d$p_away_40plus
  expect_equal(tot_p, c(1, 1), tolerance = 1e-12)
  # Exact orientation symmetry on margin bands
  expect_equal(d$p_home_40plus[1], d$p_away_40plus[2], tolerance = 1e-12)
  expect_equal(d$p_home_1_39[1], d$p_away_1_39[2], tolerance = 1e-12)
  expect_equal(d$p_draw[1], d$p_draw[2], tolerance = 1e-12)
  # Wet ball suppresses expected total and Over probability
  expect_lt(d$adj_pred_total[2], d$adj_pred_total[1])
  expect_lt(d$p_over_total[2], d$p_over_total[1])
})

test_that("price_afl_inplay_quarter separates genuine xScore dominance from kicking luck", {
  # Both teams lead by +18 at HT (pre-match equal 0), but Case 1 dominates xScore (+18)
  # while Case 2 leads purely on kicking luck (xScore = -4 -> kicking_luck = +22)
  ip <- price_afl_inplay_quarter(
    pred_margin_pre = c(0, 0),
    actual_margin   = c(18, 18),
    xscore_margin   = c(18, -4),
    frac_elapsed    = c(0.5, 0.5)
  )
  expect_equal(ip$kicking_luck, c(0, 22))
  expect_gt(ip$exp_final_margin[1], ip$exp_final_margin[2])
  expect_gt(ip$p_home_win[1], ip$p_home_win[2])
  # Orientation symmetry
  ip_sym <- price_afl_inplay_quarter(
    pred_margin_pre = c(10, -10),
    actual_margin   = c(12, -12),
    xscore_margin   = c(6, -6),
    frac_elapsed    = c(0.5, 0.5)
  )
  expect_equal(ip_sym$p_home_win[1], 1 - ip_sym$p_home_win[2], tolerance = 1e-12)
  # Terminal FT bounds
  ft <- price_afl_inplay_quarter(0, c(5, -5, 0), frac_elapsed = 1.0)
  expect_equal(ft$p_home_win, c(1.0, 0.0, 0.5))
})

test_that("predict_afl_total_points shields Marvel Stadium from rain/wind and suppresses outdoor wet totals", {
  res <- predict_afl_total_points(
    team_exp_xtot = c(170, 170, 170),
    venue_par = c(168, 168, 168),
    venue = c("MCG", "MCG", "Marvel Stadium"),
    precip_mm = c(0, 8, 8),
    wind_kmh = c(10, 28, 28),
    total_line = 165.5
  )
  expect_equal(res$is_roof, c(0L, 0L, 1L))
  expect_equal(res$eff_precip_mm, c(0, 8, 0))
  expect_equal(res$eff_wind_kmh, c(10, 28, 0))
  # Outdoor rain + wind suppresses expected total strongly (>20 pts vs dry MCG)
  expect_lt(res$pred_total[2], res$pred_total[1] - 20.0)
  expect_lt(res$p_over_total[2], res$p_over_total[1])
  # Marvel roof shields the exact same storm -> stays near dry MCG total!
  expect_gt(res$pred_total[3], res$pred_total[2] + 20.0)
  expect_equal(res$p_over_total + res$p_under_total, c(1, 1, 1), tolerance = 1e-12)
})

test_that("predict_afl_total_points full roof-shielded weather responds to humidity and temperature", {
  # Dry mild outdoor vs humid/cold outdoor vs Marvel Stadium (shielded to 50% / 20C)
  res <- predict_afl_total_points(
    team_exp_xtot = c(170, 170, 170),
    venue_par = c(168, 168, 168),
    venue = c("MCG", "MCG", "Marvel Stadium"),
    precip_mm = c(0, 6, 6),
    wind_kmh = c(10, 26, 26),
    humidity_pct = c(55, 90, 90),
    temp_c = c(18, 10, 10),
    total_line = 165.5
  )
  expect_equal(res$is_roof, c(0L, 0L, 1L))
  expect_equal(res$eff_precip_mm, c(0, 6, 0))
  expect_equal(res$eff_wind_kmh, c(10, 26, 0))
  # Humid cold wet windy outdoor suppresses total strongly vs dry mild MCG
  expect_lt(res$pred_total[2], res$pred_total[1] - 25.0)
  # Marvel closed roof shields rain, wind, humidity, and cold (>20 pts above storm MCG)
  expect_gt(res$pred_total[3], res$pred_total[2] + 20.0)
  expect_equal(res$p_over_total + res$p_under_total, c(1, 1, 1), tolerance = 1e-12)
})

test_that("dynamically-anchored AFL Total Points model is causal, roof-shielded, and regime-adaptive", {
  set.seed(20261231L)
  n_per_sea <- 45L
  seasons <- c(2022L, 2023L, 2024L)
  n <- n_per_sea * length(seasons)
  sea <- rep(seasons, each = n_per_sea)
  dates <- as.Date(paste0(sea, "-03-15")) + rep(seq_len(n_per_sea) * 3L, length(seasons))
  teams <- c("Carlton Blues", "Collingwood Magpies", "Geelong Cats", "Sydney Swans", "Brisbane Lions", "Hawthorn Hawks")
  ht <- rep(teams, length.out = n)
  at <- rep(teams[c(2, 3, 4, 5, 6, 1)], length.out = n)
  venues <- rep(c("MCG", "Marvel Stadium", "Adelaide Oval"), length.out = n)
  rain <- ifelse(seq_len(n) %% 5L == 0L, 6.0, 0.0)
  wind <- ifelse(seq_len(n) %% 3L == 0L, 24.0, 10.0)
  is_rf <- venues == "Marvel Stadium"

  # Inject a +15 pt scoring regime shift in 2024 and realistic rain/wind suppression
  era_mean <- ifelse(sea == 2024L, 180.0, 165.0)
  eff_r <- ifelse(is_rf, 0.0, rain)
  eff_w <- ifelse(is_rf, 0.0, wind)
  tot <- era_mean - 8.0 * log1p(eff_r) - 0.5 * eff_w + stats::rnorm(n, 0, 18)
  hs <- round(tot / 2 + 4)
  as_ <- round(tot / 2 - 4)

  matches_df <- data.frame(
    match_id       = sprintf("TM_%03d", seq_len(n)),
    season         = sea,
    round_number   = rep(seq_len(n_per_sea), length(seasons)),
    utc_start_time = paste0(format(dates, "%Y-%m-%d"), "T09:30:00.000+0000"),
    home_team_name = ht,
    away_team_name = at,
    venue_name     = venues,
    home_score     = hs,
    away_score     = as_,
    stringsAsFactors = FALSE
  )
  weather_df <- data.frame(
    match_id            = matches_df$match_id,
    precipitation_total = rain,
    wind_avg            = wind,
    humidity_avg        = rep(70.0, n),
    temp_avg            = rep(18.0, n),
    is_roof             = is_rf,
    stringsAsFactors    = FALSE
  )

  f1 <- build_afl_total_points_features(matches_df, weather_df = weather_df, ewma_halflife = 30.0)
  expect_equal(nrow(f1), n)
  expect_identical(f1$match_id, matches_df$match_id)

  # Roof shielding: Marvel rows have 0 eff_rain & 0 eff_wind even when outdoor storm=6mm/24kmh
  expect_true(all(f1[is_roof == 1L]$eff_rain == 0.0))
  expect_true(all(f1[is_roof == 1L]$eff_wind == 0.0))

  # Causality: mutating 2024 scores MUST NOT alter 2022-2023 features
  m_mut <- matches_df
  m_mut$home_score[sea == 2024L] <- 180
  f2 <- build_afl_total_points_features(m_mut, weather_df = weather_df, ewma_halflife = 30.0)
  i_early <- which(sea <= 2023L)
  expect_equal(f2$lg_ewma_tot[i_early], f1$lg_ewma_tot[i_early], tolerance = 1e-12)
  expect_equal(f2$blend_team_del[i_early], f1$blend_team_del[i_early], tolerance = 1e-12)

  # Fit strictly on 2022-2023, predict on 2024 (regime shift adapts via lg_ewma_tot!)
  mod <- fit_afl_total_points_model(f1[season <= 2023L])
  expect_s3_class(mod, "afl_total_points_model")
  expect_lt(mod$beta[["log_rain"]], 0.0)
  expect_lt(mod$beta[["eff_wind"]], 0.0)

  pr <- predict_afl_total_points_model(mod, f1[season == 2024L], total_line = 175.5)
  expect_equal(nrow(pr), n_per_sea)
  expect_true(all(is.finite(pr$pred_total)))
  expect_equal(pr$p_over_total + pr$p_under_total, rep(1.0, n_per_sea), tolerance = 1e-12)
  # Regime adaptation: lg_ewma_tot and predicted totals track the +15pt 2024 shift vs 2023
  pr23 <- predict_afl_total_points_model(mod, f1[season == 2023L], total_line = 165.5)
  expect_gt(mean(f1[season == 2024L]$lg_ewma_tot[31:45]), mean(f1[season == 2024L]$lg_ewma_tot[1:5]) + 3.0)
  expect_gt(mean(pr$pred_total[31:45]), mean(pr23$pred_total) + 4.0)

  # 0-row newdata edge case
  pr0 <- predict_afl_total_points_model(mod, f1[0, ])
  expect_equal(nrow(pr0), 0L)
  expect_true(all(c("match_id", "pred_total", "total_sd", "p_over_total", "p_under_total") %in% names(pr0)))
})
