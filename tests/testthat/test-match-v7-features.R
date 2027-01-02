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

  # Adding non-playing EMERG rookies must not alter continuity or rookie share
  emerg <- data.frame(
    match_id = c("m1", "m2", "m2", "m3"),
    team_name = c("Cats", "Cats", "Lions", "Cats"),
    team_type = c("home", "home", "away", "home"),
    player_id = c("e1", "e2", "e3", "e4"),
    lineup_position = rep("EMERG", 4L),
    stringsAsFactors = FALSE
  )
  teams_with_lp <- transform(teams, lineup_position = "MID")
  res_em <- compute_afl_lineup_continuity(rbind(teams_with_lp, emerg), md, rookie_games = 2L)
  expect_equal(res_em[match_id == "m2"]$cont1_diff, r2$cont1_diff, tolerance = 1e-12)
  expect_equal(res_em[match_id == "m3"]$rook_diff, r3$rook_diff, tolerance = 1e-12)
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

test_that("fit_afl_v7_residual_head and predict_afl_v7_residual shift margin and WP consistently", {
  set.seed(42)
  n <- 120L
  df <- data.frame(
    pred_margin = rnorm(n, 0, 20),
    ridge_fast_diff = rnorm(n, 0, 10),
    rook_diff = rnorm(n, 0, 0.1),
    cont4_diff = rnorm(n, 0, 0.1)
  )
  df$pred_win <- stats::plogis(df$pred_margin / 20)
  df$actual_margin <- df$pred_margin + 0.6 * df$ridge_fast_diff - 25 * df$rook_diff + rnorm(n, 0, 25)

  fit <- fit_afl_v7_residual_head(df, feature_cols = c("ridge_fast_diff", "rook_diff", "cont4_diff"), lambda = 50)
  expect_s3_class(fit, "afl_v7_residual_head")
  expect_gt(fit$beta[["ridge_fast_diff"]], 0)
  expect_lt(fit$beta[["rook_diff"]], 0)

  nd <- data.frame(
    pred_margin = c(0, 10),
    pred_win = c(0.5, 0.65),
    ridge_fast_diff = c(20, NA),
    rook_diff = c(-0.2, 0),
    cont4_diff = c(0.1, 0)
  )
  pr <- predict_afl_v7_residual(fit, nd)
  expect_equal(nrow(pr), 2L)
  expect_gt(pr$pred_margin_v7[1], nd$pred_margin[1])
  expect_gt(pr$pred_win_v7[1], nd$pred_win[1])
  expect_true(all(pr$pred_win_v7 > 0 & pr$pred_win_v7 < 1))

  # logit_scale > 1.0 sharpens probabilities away from 0.5 monotonically
  fit_s1 <- fit_afl_v7_residual_head(df, feature_cols = c("ridge_fast_diff", "rook_diff", "cont4_diff"), lambda = 50, logit_scale = 1.0)
  pr_s1 <- predict_afl_v7_residual(fit_s1, nd)
  expect_equal(pr$pred_margin_v7, pr_s1$pred_margin_v7)
  expect_gt(abs(pr$pred_win_v7[1] - 0.5), abs(pr_s1$pred_win_v7[1] - 0.5))
})

test_that("add_afl_sportweather_features shields Marvel Stadium / Docklands when roof closes", {
  skip_if_not_installed("sportweather")
  df <- data.frame(
    venue = c("MCG", "Marvel Stadium", "Manuka Oval"),
    temp_avg = c(14, 14, 14),
    precipitation_total = c(10, 10, 0),
    wind_avg = c(36, 36, 15),
    humidity_avg = c(85, 85, 60),
    stringsAsFactors = FALSE
  )
  out <- add_afl_sportweather_features(df)

  expect_false(out$roof_closed[1])
  expect_true(out$roof_closed[2])
  expect_gt(out$wet_ball_index[1], 0.90)
  expect_equal(out$wet_ball_index[2], 0.0)
  expect_gt(out$wind_disruption[1], 0.70)
  expect_equal(out$wind_disruption[2], 0.0)
  # Canberra Manuka Oval (577m) has higher aerodynamic carry than sea-level MCG
  expect_gt(out$carry_index[3], out$carry_index[1] + 0.05)
})

test_that(".fetch_forecast_weather delegates to sportweather::sw_fetch_hourly with shared cache and fallback coords", {
  skip_if_not_installed("sportweather")

  fixtures <- tibble::tibble(
    match_id = c("M1", "M2"),
    venue_name = c("M.C.G.", "Marvel Stadium"),
    utc_start_time = c("2027-03-20T08:00", "2027-03-20T08:00")
  )
  # Deliberately omit Marvel Stadium from all_grounds so sportweather::sw_lookup_venue fills it
  grounds <- tibble::tibble(
    venue = "M.C.G.",
    Latitude = -37.8199,
    Longitude = 144.9834
  )

  seen_cache_dirs <- character()
  testthat::local_mocked_bindings(
    sw_fetch_hourly = function(lat, lon, start_date, end_date, mode, cache_dir, ...) {
      seen_cache_dirs <<- c(seen_cache_dirs, as.character(cache_dir))
      tibble::tibble(
        time = as.POSIXct(c("2027-03-20 08:00:00", "2027-03-20 09:00:00", "2027-03-20 10:00:00"), tz = "UTC"),
        temp_c = c(20, 19, 18),
        rain_mm = c(0.5, 1.0, 0.5),
        wind_kmh = c(12, 15, 18),
        humidity = c(60, 65, 70)
      )
    },
    .package = "sportweather"
  )

  res <- torp:::.fetch_forecast_weather(fixtures, grounds)
  expect_equal(nrow(res), 2L)
  expect_setequal(res$match_id, c("M1", "M2"))
  expect_equal(res$temp_avg[res$match_id == "M1"], 19.0)
  expect_equal(res$precipitation_total[res$match_id == "M1"], 2.0)
  expect_equal(res$wind_avg[res$match_id == "M1"], 15.0)
  expect_equal(res$humidity_avg[res$match_id == "M1"], 65.0)
  expect_false(res$is_roof[res$match_id == "M1"])
  expect_true(res$is_roof[res$match_id == "M2"])
  expect_true(all(nzchar(seen_cache_dirs)))
})
