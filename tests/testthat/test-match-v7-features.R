test_that("compute_afl_lineup_continuity is strictly causal and exact", {
  md <- data.frame(
    match_id = c("m1", "m2", "m3"),
    match_date = as.Date(c("2025-03-15", "2025-03-22", "2025-03-29")),
    stringsAsFactors = FALSE
  )
  # Home team keeps 3 of 4 players from m1 -> m2; Away team keeps 1 of 4
  mk_tm <- function(mid, tname, ttype, pids) {
    data.frame(match_id = mid, team_name = tname, team_type = ttype,
               player_id = pids, stringsAsFactors = FALSE)
  }
  teams <- rbind(
    mk_tm("m1", "Cats", "home", c("p1", "p2", "p3", "p4")),
    mk_tm("m1", "Lions", "away", c("q1", "q2", "q3", "q4")),
    mk_tm("m2", "Cats", "home", c("p1", "p2", "p3", "p5")),
    mk_tm("m2", "Lions", "away", c("q1", "q5", "q6", "q7")),
    mk_tm("m3", "Cats", "home", c("p1", "p2", "p3", "p4")),
    mk_tm("m3", "Lions", "away", c("q1", "q2", "q3", "q4"))
  )

  res <- compute_afl_lineup_continuity(teams, md, rookie_games = 2L)
  r1 <- res[match_id == "m1"]
  r2 <- res[match_id == "m2"]
  r3 <- res[match_id == "m3"]

  expect_true(is.na(r1$home_cont1))
  expect_equal(r2$home_cont1, 0.75)
  expect_equal(r2$away_cont1, 0.25)
  expect_equal(r2$cont1_diff, 0.50)

  # By m3: p1,p2,p3 have 2 prior games (not rookies under rookie_games=2), p4 has 1 (rookie) -> 0.25
  expect_equal(r3$home_rook_share, 0.25)
  # q1 has 2 prior games, q2,q3,q4 have 1 prior game -> 0.75
  expect_equal(r3$away_rook_share, 0.75)
  expect_equal(r3$rook_diff, -0.50)
})

test_that("compute_afl_shot_accuracy_reversion is strictly lagged", {
  m <- data.frame(
    match_id = sprintf("m%d", 1:5),
    match_date = as.Date("2025-03-01") + (0:4) * 7L,
    home_team = rep("Cats", 5),
    away_team = rep("Lions", 5),
    margin = c(20, 20, 20, 20, NA),
    xmargin = c(10, 10, 10, 10, NA),
    stringsAsFactors = FALSE
  )
  out <- compute_afl_shot_accuracy_reversion(m, min_games = 3L)
  expect_true(all(is.na(out$home_conv_luck[1:3])))
  expect_equal(out$home_conv_luck[4], 10)
  expect_equal(out$away_conv_luck[4], -10)
  expect_equal(out$conv_luck_diff[5], 20)
})
