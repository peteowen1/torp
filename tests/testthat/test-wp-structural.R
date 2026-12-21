# Tests for structural WP integration in add_wp_vars()

.fake_structural_wp <- function() {
  structure(
    list(
      method = "brownian",
      par = c(
        b0 = 0.13,
        log_b1 = -0.28,
        log_c_pm = 0.10,
        log_eps = -0.62,
        logit_alpha = 0.62,
        log_pm_pow = 0.14
      ),
      use_possession = FALSE,
      cv_logloss = 0.41,
      type = "structural"
    ),
    class = c("torp_wp_structural", "list")
  )
}

test_that("add_wp_vars scores structural WP cleanly with exact wpa and wpa_neutral conservation", {
  mdl <- .fake_structural_wp()
  # Sequence: Home lines up a set shot (exp_pts = 2.83) and misses for a behind
  # (+1 pt, Away kick-in at exp_pts = -0.41); later Home kicks and Away
  # intercepts (turnover to Away at exp_pts = 0.33).
  pbp <- data.frame(
    match_id = rep("M1", 5),
    period = rep(1L, 5),
    period_seconds = c(300, 315, 500, 505, 520),
    display_order = c(97L, 100L, 182L, 183L, 185L),
    team_id_mdl = c("H", "A", "H", "A", "A"),
    home = c(1L, 0L, 1L, 0L, 0L),
    home_points = c(10L, 11L, 11L, 11L, 11L),
    away_points = c(16L, 16L, 21L, 21L, 21L),
    est_match_remaining = c(4500, 4485, 4300, 4295, 4280),
    pred_margin = rep(-5.0, 5),
    exp_pts = c(2.83, -0.41, 0.76, 0.33, 0.46),
    stringsAsFactors = FALSE
  )

  out <- add_wp_vars(pbp, wp_model = mdl, threat_mode = "epv_shift", add_neutral = TRUE)
  expect_true(all(c("wp", "wpa", "wp_neutral", "wpa_neutral", "wp_category", "high_leverage") %in% names(out)))

  # Missed set-shot behind (expected +2.83 -> got +1 and ceded ball) must be negative WPA
  expect_lt(out$wpa[out$display_order == 97L], 0)
  expect_lt(out$wpa_neutral[out$display_order == 97L], 0)

  # Intercepted kick (Home loses ball at +0.76 -> Away owns at +0.33) must be negative WPA
  expect_lt(out$wpa[out$display_order == 182L], 0)
  expect_lt(out$wpa_neutral[out$display_order == 182L], 0)

  # Exact conservation in home frame for both wpa and wpa_neutral
  sgn <- ifelse(out$home == 1L, 1, -1)
  wp_h <- ifelse(out$home == 1L, out$wp, 1 - out$wp)
  wpn_h <- ifelse(out$home == 1L, out$wp_neutral, 1 - out$wp_neutral)
  expect_lt(abs(sum(out$wpa * sgn) - (wp_h[nrow(out)] - wp_h[1L])), 1e-12)
  expect_lt(abs(sum(out$wpa_neutral * sgn) - (wpn_h[nrow(out)] - wpn_h[1L])), 1e-12)
})

test_that("add_wp_vars anchors final row of completed matches with label_wp (after-the-siren kick)", {
  mdl <- .fake_structural_wp()
  # Home trails by 4 with 5 seconds left (est_match_remaining = 5) and kicks
  # a winning goal after the siren -> label_wp = 1 for Home on all rows.
  pbp <- data.frame(
    match_id = rep("M_SIREN", 3),
    period = rep(4L, 3),
    period_seconds = c(1780, 1790, 1795),
    display_order = c(1001L, 1002L, 1003L),
    team_id_mdl = c("A", "H", "H"),
    home = c(0L, 1L, 1L),
    home_points = c(70L, 70L, 70L),
    away_points = c(74L, 74L, 74L),
    est_match_remaining = c(20, 10, 5),
    pred_margin = rep(0.0, 3),
    exp_pts = c(0.1, 1.5, 3.2),
    label_wp = c(0, 1, 1),
    stringsAsFactors = FALSE
  )

  out <- add_wp_vars(pbp, wp_model = mdl, threat_mode = "epv_shift", add_neutral = TRUE)
  # Final row (after-the-siren winning goal) must get substantial positive WPA = 1 - wp
  last_row <- out[nrow(out), ]
  expect_gt(last_row$wpa, 0.25)
  expect_equal(last_row$wpa, 1 - last_row$wp, tolerance = 1e-12)
  expect_equal(last_row$wpa_neutral, 1 - last_row$wp_neutral, tolerance = 1e-12)

  # Telescoping in home frame reaches realised outcome (1.0) minus opening wp_home
  sgn <- ifelse(out$home == 1L, 1, -1)
  wp_h0 <- ifelse(out$home[1L] == 1L, out$wp[1L], 1 - out$wp[1L])
  expect_equal(sum(out$wpa * sgn), 1.0 - wp_h0, tolerance = 1e-12)

  # Opting out via anchor_result = FALSE restores 0 closing WPA
  out_no <- add_wp_vars(pbp, wp_model = mdl, anchor_result = FALSE)
  expect_equal(out_no$wpa[nrow(out_no)], 0, tolerance = 1e-12)
})

test_that("add_wp_vars rejects non-structural wp_model objects", {
  pbp <- data.frame(match_id = "M1", period = 1L, period_seconds = 10)
  expect_error(add_wp_vars(pbp, wp_model = list(a = 1)), "torp_wp_structural")
})
