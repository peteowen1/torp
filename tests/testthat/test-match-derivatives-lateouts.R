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
