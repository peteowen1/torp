test_that("compute_afl_lineup_finishing_skill is strictly causal and excludes EMERG", {
  md <- data.frame(
    match_id = c("M1", "M2"),
    season = c(2025L, 2025L),
    round_number = c(1L, 2L),
    match_date = as.Date(c("2025-03-15", "2025-03-22")),
    stringsAsFactors = FALSE
  )
  teams <- data.frame(
    match_id = c(rep("M1", 5), rep("M2", 5)),
    team_name = c("Sydney Swans", "Sydney Swans", "Sydney Swans", "Carlton Blues", "Carlton Blues",
                  "Sydney Swans", "Sydney Swans", "Sydney Swans", "Carlton Blues", "Carlton Blues"),
    team_type = c("home", "home", "home", "away", "away",
                  "home", "home", "home", "away", "away"),
    player_id = c("P1", "P2", "P_EMERG", "P3", "P4",
                  "P1", "P2", "P_EMERG", "P3", "P4"),
    lineup_position = c("FF", "CHF", "EMERG", "FF", "CHF",
                        "FF", "CHF", "EMERG", "FF", "CHF"),
    stringsAsFactors = FALSE
  )
  # P1 kicks huge positive GOAE in R1; P3 kicks huge negative GOAE in R1;
  # P_EMERG kicks huge GOAE in R1 (must be ignored because EMERG!)
  # R2 has massive opposite shots that MUST NOT leak into R1 OR R2 pre-match!
  kr_wk <- data.frame(
    season = c(2025L, 2025L, 2025L, 2025L, 2025L),
    round_number = c(1L, 1L, 1L, 2L, 2L),
    player_id = c("P1", "P3", "P_EMERG", "P1", "P3"),
    round_shots = c(10, 10, 20, 50, 50),
    round_xscore_geo = c(30, 30, 60, 150, 150),
    round_goae = c(15.0, -15.0, 40.0, -100.0, 100.0),
    stringsAsFactors = FALSE
  )

  out <- compute_afl_lineup_finishing_skill(teams, kr_wk, md)
  expect_equal(nrow(out), 2L)

  # Round 1: ZERO prior shots -> home and away must be identical (diff == 0)
  r1 <- out[match_id == "M1"]
  expect_equal(r1$lineup_fin_pts_diff, 0.0, tolerance = 1e-12)
  expect_equal(r1$home_lineup_fin_pts, 0.0, tolerance = 1e-12)

  # Round 2: sees R1 ONLY (not R2's -100/+100!) -> home (P1) > away (P3)
  r2 <- out[match_id == "M2"]
  expect_gt(r2$lineup_fin_pts_diff, 0.0)
  expect_gt(r2$home_lineup_fin_pts, r2$away_lineup_fin_pts)

  # Verify mutating R2 shots does NOT change R2 pre-match output (strict causality!)
  kr_wk_mut <- kr_wk
  kr_wk_mut$round_goae[kr_wk_mut$round_number == 2L] <- c(999.0, -999.0)
  out_mut <- compute_afl_lineup_finishing_skill(teams, kr_wk_mut, md)
  expect_equal(out_mut$lineup_fin_pts_diff, out$lineup_fin_pts_diff, tolerance = 1e-12)
  expect_equal(out_mut$lineup_fin_tot_pts, out$lineup_fin_tot_pts, tolerance = 1e-12)

  # Verify EMERG player is excluded (removing P_EMERG yields identical result)
  out_no_emerg <- compute_afl_lineup_finishing_skill(
    teams[teams$lineup_position != "EMERG", ], kr_wk, md
  )
  expect_equal(out_no_emerg$home_lineup_fin_pts, out$home_lineup_fin_pts, tolerance = 1e-12)

  # Verify orientation symmetry: swapping home <-> away negates diff & preserves total
  teams_swap <- teams
  teams_swap$team_type <- ifelse(teams$team_type == "home", "away", "home")
  out_swap <- compute_afl_lineup_finishing_skill(teams_swap, kr_wk, md)
  expect_equal(out_swap$lineup_fin_pts_diff, -out$lineup_fin_pts_diff, tolerance = 1e-12)
  expect_equal(out_swap$lineup_fin_tot_pts, out$lineup_fin_tot_pts, tolerance = 1e-12)
})

test_that("fit_afl_ridge_xscore_geo_att_def respects as_of_date and separates attack/defence", {
  set.seed(42)
  teams <- c("Adelaide Crows", "Brisbane Lions", "Carlton", "Collingwood")
  rows <- list()
  d0 <- as.Date("2025-03-01")
  # Brisbane has elite attack (+20), Carlton has elite defence (+20)
  att_true <- c("Adelaide Crows" = -10, "Brisbane Lions" = 20, "Carlton" = 0, "Collingwood" = -10)
  def_true <- c("Adelaide Crows" = -5, "Brisbane Lions" = 0, "Carlton" = 20, "Collingwood" = -15)
  k <- 1L
  for (w in 1:8) {
    for (i in 1:4) {
      j <- (i %% 4L) + 1L
      ht <- teams[i]; at <- teams[j]
      rows[[k]] <- data.frame(
        match_date = d0 + (w - 1L) * 7L,
        home_team = ht, away_team = at,
        home_xscore_geo = 82 + att_true[[ht]] - def_true[[at]] + 4 + stats::rnorm(1, 0, 2),
        away_xscore_geo = 82 + att_true[[at]] - def_true[[ht]] - 2 + stats::rnorm(1, 0, 2),
        stringsAsFactors = FALSE
      )
      k <- k + 1L
    }
  }
  m_df <- do.call(rbind, rows)
  # Add huge future outlier after cutoff that MUST be ignored
  m_df <- rbind(m_df, data.frame(
    match_date = as.Date("2025-12-01"),
    home_team = "Adelaide Crows", away_team = "Brisbane Lions",
    home_xscore_geo = 999.0, away_xscore_geo = 1.0,
    stringsAsFactors = FALSE
  ))

  fit <- fit_afl_ridge_xscore_geo_att_def(m_df, as_of_date = as.Date("2025-06-01"))
  expect_equal(fit$n_matches, 32L)
  rt <- fit$ratings
  expect_equal(rt$team[which.max(rt$xgeo_att)], "Brisbane Lions")
  expect_equal(rt$team[which.max(rt$xgeo_def)], "Carlton Blues")
  expect_equal(mean(rt$xgeo_att), 0.0, tolerance = 1e-10)
  expect_equal(mean(rt$xgeo_def), 0.0, tolerance = 1e-10)
})

test_that("predict_afl_total_points lineup_finishing_pts preserves legacy default and shifts linearly", {
  base <- predict_afl_total_points(
    team_exp_xtot = 168, venue_par = 165, venue = "MCG",
    precip_mm = 0, wind_kmh = 12, humidity_pct = 65, temp_c = 18
  )
  zero <- predict_afl_total_points(
    team_exp_xtot = 168, venue_par = 165, venue = "MCG",
    precip_mm = 0, wind_kmh = 12, humidity_pct = 65, temp_c = 18,
    lineup_finishing_pts = 0.0
  )
  plus3 <- predict_afl_total_points(
    team_exp_xtot = 168, venue_par = 165, venue = "MCG",
    precip_mm = 0, wind_kmh = 12, humidity_pct = 65, temp_c = 18,
    lineup_finishing_pts = 3.0
  )
  expect_identical(base, zero)
  expect_equal(plus3$pred_total - base$pred_total, 3.0, tolerance = 1e-12)
  expect_gt(plus3$p_over_total, base$p_over_total)
})
