test_that("prepare_shot_v2_features masks roof weather and computes exact physics angles", {
  pbp <- data.frame(
    match_id = c("CD_M20250140101", "CD_M20250140101", "CD_M20250140102", "CD_M20250140102"),
    season = 2025L,
    round_number = c(1L, 1L, 1L, 1L),
    utc_start_time = c("2025-03-14T08:40:00Z", "2025-03-14T08:40:00Z",
                       "2025-03-15T08:40:00Z", "2025-03-15T08:40:00Z"),
    period = 1L,
    chain_number = c(1L, 1L, 1L, 1L),
    display_order = c(1L, 2L, 1L, 2L),
    period_seconds = c(100, 128, 200, 202),
    description = c("Uncontested Mark", "Kick", "Spoil", "Kick"),
    player_id = c("P1", "P1", "P_OPP", "P2"),
    team_id = c("T1", "T1", "T2", "T1"),
    x = c(50, 50, 60, 62),
    y = c(0, 0, 15, 10),
    goal_x = c(30, 30, 20, 18),
    venue_length = 160,
    venue_width = 135,
    venue_name = c("Marvel Stadium", "Marvel Stadium", "GMHBA Stadium", "GMHBA Stadium"),
    play_type = c("Reception", "Kick", "Reception", "Kick"),
    phase_of_play = c("Set Shot", "Set Shot", "Hard Ball", "Hard Ball"),
    initial_state = "possGain",
    player_position_fac = c("KEY_FORWARD", "KEY_FORWARD", "KEY_DEFENDER", "MEDIUM_FORWARD"),
    shot_at_goal = c(NA, TRUE, NA, TRUE),
    points_shot = c(NA, 6, NA, 1),
    stringsAsFactors = FALSE
  )
  weather <- data.frame(
    match_id = c("CD_M20250140101", "CD_M20250140102"),
    temp_avg = c(14, 14),
    precipitation_total = c(8.5, 8.5),
    wind_avg = c(28.0, 28.0),
    humidity_avg = c(85, 85),
    is_roof = c(TRUE, FALSE),
    stringsAsFactors = FALSE
  )

  shots <- prepare_shot_v2_features(pbp, weather = weather, shots_only = TRUE)
  expect_equal(nrow(shots), 2L)

  # Roof masking: Marvel Stadium must zero wind & precip; GMHBA keeps them
  expect_equal(shots$eff_wind[1], 0)
  expect_equal(shots$eff_precip[1], 0)
  expect_equal(shots$eff_wind[2], 28.0)
  expect_equal(shots$eff_precip[2], 8.5)

  # Exact subtended angles: straight in front at 30m -> 2*atan(3.2/30)
  expect_equal(shots$goal_angle[1], 2 * atan(3.2 / 30), tolerance = 1e-6)
  expect_true(shots$total_score_angle[1] > shots$goal_angle[1])
  expect_true(shots$behind_angle[1] > 0)

  # Raw-chain prior kinematics & congestion
  expect_equal(shots$prev1_desc[1], "Uncontested Mark")
  expect_equal(shots$dt_prev1[1], 28)
  expect_equal(shots$prev1_desc[2], "Spoil")
  expect_equal(shots$had_spoil_5s[2], 1)
  expect_equal(shots$opp_touch_5s[2], 1)
  expect_equal(shots$n_cont_5s[2], 1)
})

test_that("compute_causal_kicker_skills is strictly causal (zero future or within-match leakage)", {
  set.seed(123)
  n_m <- 6L
  shots_per_m <- 12L
  n <- n_m * shots_per_m
  dt <- data.table::data.table(
    match_id = rep(sprintf("CD_M2025014%02d01", seq_len(n_m)), each = shots_per_m),
    season = 2025L,
    round_number = rep(seq_len(n_m), each = shots_per_m),
    utc_ts = rep(1700000000 + seq_len(n_m) * 7 * 86400, each = shots_per_m),
    period = 1L,
    display_order = rep(seq_len(shots_per_m), times = n_m),
    player_id = rep(c("P_ELITE", "P_POOR", "P_MID"), length.out = n),
    player_position_fac = rep(c("KEY_FORWARD", "RUCK", "MEDIUM_FORWARD"), length.out = n),
    is_set_shot = rep(c(1, 0), length.out = n),
    dist_center = rep(c(25, 42, 35), length.out = n),
    y_signed = rep(c(-10, 12, 0), length.out = n),
    y_cls = rep(c(2L, 0L, 1L), length.out = n)
  )
  dt[, pts := ifelse(y_cls == 2L, 6, ifelse(y_cls == 1L, 1, 0))]
  p_geo <- matrix(rep(c(0.15, 0.35, 0.50), each = n), ncol = 3L)

  res1 <- compute_causal_kicker_skills(dt, p_geo)

  # Flip ALL outcomes in rounds 4..6 and verify rounds 1..3 are BIT-IDENTICAL!
  dt_mod <- data.table::copy(dt)
  dt_mod[round_number >= 4L, y_cls := 2L - y_cls]
  dt_mod[, pts := ifelse(y_cls == 2L, 6, ifelse(y_cls == 1L, 1, 0))]
  res2 <- compute_causal_kicker_skills(dt_mod, p_geo)

  early <- which(dt$round_number <= 3L)
  expect_equal(res1$features[early], res2$features[early], tolerance = 0)
  expect_equal(res1$gh_probs[early, ], res2$gh_probs[early, ], tolerance = 0)

  # Within round 1 (first match), player_n_shots_prior must be 0 for EVERY shot in match 1!
  expect_true(all(res1$features$player_n_shots_prior[dt$round_number == 1L] == 0))

  # By round 6, P_ELITE (100% goals) must have strictly higher skill than P_POOR (0% goals)
  r6 <- which(dt$round_number == 6L)
  sk_elite <- mean(res1$features$irls_re_goal_mu[r6][dt$player_id[r6] == "P_ELITE"])
  sk_poor  <- mean(res1$features$irls_re_goal_mu[r6][dt$player_id[r6] == "P_POOR"])
  expect_gt(sk_elite, sk_poor + 0.10)
})

test_that("train_shot_model_v2 + predict_shot_model_v2 enforces Track A player invariance & valid probs", {
  skip_if_not_installed("xgboost")
  set.seed(42)
  n_m <- 20L
  n_s <- 15L
  n <- n_m * n_s
  dist_v <- runif(n, 8, 68)
  ang_v <- runif(n, -0.8, 0.8)
  gx_v <- pmax(2, dist_v * cos(ang_v))
  y_v  <- dist_v * sin(ang_v)
  pids <- sample(paste0("P", 1:15), n, replace = TRUE)
  p_skill <- ifelse(pids %in% c("P1", "P2", "P3"), 0.8, ifelse(pids %in% c("P13", "P14", "P15"), -0.8, 0.0))
  p_goal_true <- stats::plogis(1.4 - 0.045 * dist_v - 0.8 * abs(ang_v) + p_skill)
  p_miss_true <- stats::plogis(-3.0 + 0.04 * dist_v)
  u <- runif(n)
  y_cls <- ifelse(u < p_miss_true, 0L, ifelse(u < p_miss_true + (1 - p_miss_true) * (1 - p_goal_true), 1L, 2L))

  pbp <- data.frame(
    match_id = rep(sprintf("CD_M2025014%02d01", seq_len(n_m)), each = n_s),
    season = 2025L,
    round_number = rep(seq_len(n_m), each = n_s),
    utc_start_time = rep(format(as.POSIXct("2025-03-14", tz = "UTC") + seq_len(n_m) * 7 * 86400, "%Y-%m-%dT%H:%M:%SZ"), each = n_s),
    period = sample(1:4, n, replace = TRUE),
    chain_number = seq_len(n),
    display_order = seq_len(n),
    period_seconds = runif(n, 10, 1500),
    description = "Kick",
    player_id = pids,
    team_id = sample(c("T1", "T2"), n, replace = TRUE),
    x = 80 - gx_v,
    y = y_v,
    goal_x = gx_v,
    venue_length = 160,
    venue_width = 135,
    venue_name = sample(c("MCG", "Marvel Stadium"), n, replace = TRUE),
    play_type = "Kick",
    phase_of_play = sample(c("Set Shot", "Handball Received", "Loose Ball"), n, replace = TRUE),
    initial_state = "possGain",
    player_position_fac = sample(c("KEY_FORWARD", "MEDIUM_FORWARD", "RUCK"), n, replace = TRUE),
    shot_at_goal = TRUE,
    points_shot = ifelse(y_cls == 2L, 6, ifelse(y_cls == 1L, 1, NA_real_)),
    stringsAsFactors = FALSE
  )

  shots <- prepare_shot_v2_features(pbp, shots_only = TRUE)
  mdl <- train_shot_model_v2(shots, n_cv_folds = 3L, nthread = 2L, seed = 42L)
  expect_s3_class(mdl, "torp_shot_model_v2")

  # Predict on two identical rows with swapped player identity & physique
  probe <- data.table::copy(shots[1:2])
  probe[2] <- probe[1]
  probe$player_id[1] <- "P1"
  probe$player_id[2] <- "P15"
  probe$player_position_fac[1] <- "KEY_FORWARD"
  probe$player_position_fac[2] <- "RUCK"
  probe$height_cm[1] <- 180; probe$height_cm[2] <- 205
  probe$age[1] <- 29; probe$age[2] <- 19

  pr <- predict_shot_model_v2(mdl, probe)
  expect_equal(nrow(pr), 2L)
  # Probabilities sum cleanly to 1
  expect_equal(pr$clanger_prob_geo + pr$behind_prob_geo + pr$goal_prob_geo, c(1, 1), tolerance = 1e-6)
  expect_equal(pr$clanger_prob_full + pr$behind_prob_full + pr$goal_prob_full, c(1, 1), tolerance = 1e-6)
  # Track A MUST be 100.000% player-invariant (identical despite swapping player_id/position/height/age!)
  expect_equal(pr$xscore_geo[1], pr$xscore_geo[2], tolerance = 1e-12)
  # Track B MUST reflect the strong vs weak kicker
  expect_gt(pr$xscore_full[1], pr$xscore_full[2])

  # Physics 2D model monotone check: 20m straight > 70m straight
  long_probe <- data.table::copy(shots[1:2])
  long_probe$dist_center <- c(20, 70)
  long_probe$goal_x_near <- c(20, 70)
  long_probe$abs_y_clean <- c(0, 0)
  long_probe$center_angle <- c(0, 0)
  long_probe$goal_angle <- c(2 * atan(3.2 / 20), 2 * atan(3.2 / 70))
  long_probe$total_score_angle <- c(2 * atan(9.6 / 20), 2 * atan(9.6 / 70))
  pp <- predict_shot_physics_2d(mdl$track_a$physics, long_probe)
  expect_gt(6 * pp[1, 3] + pp[1, 2], 6 * pp[2, 3] + pp[2, 2] + 2.0)

  # UBJ RDS serialization round-trip must produce bit-identical predictions
  tmp_rds <- tempfile(fileext = ".rds")
  on.exit(unlink(tmp_rds), add = TRUE)
  saveRDS(mdl, tmp_rds)
  mdl_reloaded <- readRDS(tmp_rds)
  expect_true(is.raw(mdl_reloaded$track_a$bst_pure))
  pr2 <- predict_shot_model_v2(mdl_reloaded, probe)
  expect_equal(pr, pr2, tolerance = 1e-12)

  # Week-by-week AFL Finishing Ratings leaderboard & trajectory
  kr <- calculate_kicking_ratings(shots, model = mdl, min_shots = 5L)
  expect_true(all(c("leaderboard", "weekly") %in% names(kr)))
  expect_true(nrow(kr$leaderboard) > 0L)
  expect_true(nrow(kr$weekly) > 0L)
  expect_true(all(c("finishing_pts_per_100", "set_shot_pts100", "open_play_pts100", "lr_asymmetry_pts100") %in% names(kr$leaderboard)))
})
