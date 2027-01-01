# Tests for EPV / Net Points Penalisation Fairness:
#   1. Smooth 2-component GMM 50m penalty probability (`score_50m_penalty_prob()`)
#   2. 50m-march attack-pool routing (`NP_50M_ATTACK_POOL` / `pen50_attack_pool`)
#   3. Free-Against box-score blame-pool routing (`NP_FA_POOL_SHARE` / `fa_share`)

# ---- 1. Smooth 2-component GMM 50m penalty scorer ---------------------------

mk_50m_pair <- function(prev_gx, cur_gx, dt_sec,
                        prev_desc = "Uncontested Mark",
                        cur_desc = "Kick",
                        same_player = TRUE,
                        same_team = TRUE,
                        same_period = TRUE,
                        same_match = TRUE) {
  data.table::data.table(
    match_id = if (same_match) c("M1", "M1") else c("M1", "M2"),
    display_order = c(10L, 20L),
    period = if (same_period) c(1L, 1L) else c(1L, 2L),
    period_seconds = c(100, 100 + dt_sec),
    description = c(prev_desc, cur_desc),
    team = if (same_team) c("Home FC", "Home FC") else c("Home FC", "Away FC"),
    home_away = if (same_team) c("Home", "Home") else c("Home", "Away"),
    player_id = if (same_player) c("p1", "p1") else c("p1", "p2"),
    goal_x = c(prev_gx, cur_gx)
  )
}

test_that("score_50m_penalty_prob separates 50m marches from normal play-ons and set shots", {
  # Outfield 48m march after mark (~25s): high probability > 0.99
  p_outfield <- score_50m_penalty_prob(mk_50m_pair(80, 32, 25))[2]
  expect_gt(p_outfield, 0.99)
  expect_lte(p_outfield, 1.0)

  # Inside-F50 50m penalty clamped to goal square (35m -> 7m, 25s): > 0.99
  p_f50 <- score_50m_penalty_prob(mk_50m_pair(35, 7, 25))[2]
  expect_gt(p_f50, 0.99)

  # Normal 10m play-on after mark (80m -> 70m, 5s): < 0.01
  p_playon <- score_50m_penalty_prob(mk_50m_pair(80, 70, 5))[2]
  expect_lt(p_playon, 0.01)
  expect_gte(p_playon, 0.0)

  # Stationary set shot inside F50 (25m -> 25m, 30s): < 0.01
  p_setshot <- score_50m_penalty_prob(mk_50m_pair(25, 25, 30))[2]
  expect_lt(p_setshot, 0.01)

  # First row of any pair is never eligible -> exact 0
  expect_identical(score_50m_penalty_prob(mk_50m_pair(80, 32, 25))[1], 0)
})

test_that("score_50m_penalty_prob is continuous, monotonic, and has zero hard cliffs", {
  # Monotonic in dx_goal across a fine 1m grid at both slow (25s) and fast (5s) pace
  dxs <- seq(0, 52, by = 1)
  for (dt_s in c(5, 25)) {
    ps <- vapply(dxs, function(dx) {
      score_50m_penalty_prob(mk_50m_pair(80, 80 - dx, dt_s))[2]
    }, numeric(1))
    expect_true(all(is.finite(ps) & ps >= 0 & ps <= 1))
    # Monotonically non-decreasing across the full grid
    expect_true(all(diff(ps) >= -1e-12), info = paste("dt =", dt_s))
    # Smooth: no hard cliff (no 1m step jumps by > 0.30)
    expect_lt(max(diff(ps)), 0.30, label = paste("max 1m jump at dt =", dt_s))
    expect_lt(ps[dxs == 10], 0.01)
    expect_gt(ps[dxs == 46], 0.99)
  }

  # Monotonic in march duration dt_sec at intermediate forward advance (dx = 25m)
  dts <- c(1, 3, 5, 10, 15, 20, 25, 35, 50)
  ps_dt <- vapply(dts, function(dt_s) {
    score_50m_penalty_prob(mk_50m_pair(80, 55, dt_s))[2]
  }, numeric(1))
  expect_true(all(diff(ps_dt) >= -1e-12))
  expect_gt(tail(ps_dt, 1), head(ps_dt, 1))
})

test_that("score_50m_penalty_prob enforces eligibility, row order, and graceful fallback", {
  expect_identical(score_50m_penalty_prob(mk_50m_pair(80, 32, 25, same_player = FALSE))[2], 0)
  expect_identical(score_50m_penalty_prob(mk_50m_pair(80, 32, 25, same_team = FALSE))[2], 0)
  expect_identical(score_50m_penalty_prob(mk_50m_pair(80, 32, 25, same_period = FALSE))[2], 0)
  expect_identical(score_50m_penalty_prob(mk_50m_pair(80, 32, 25, same_match = FALSE))[2], 0)
  expect_identical(score_50m_penalty_prob(mk_50m_pair(80, 32, 25, prev_desc = "Loose Ball Get"))[2], 0)
  expect_identical(score_50m_penalty_prob(mk_50m_pair(80, 32, 25, cur_desc = "Uncontested Mark"))[2], 0)

  # Unsorted input preserves original row alignment
  d <- mk_50m_pair(80, 32, 25)
  d_rev <- d[c(2L, 1L)]
  p_rev <- score_50m_penalty_prob(d_rev)
  expect_gt(p_rev[1], 0.99)
  expect_identical(p_rev[2], 0)

  # Graceful fallback when coordinate/clock columns are absent or 0 rows
  d_min <- d[, .(match_id, display_order, description, home_away, player_id)]
  expect_identical(score_50m_penalty_prob(d_min), c(0, 0))
  expect_identical(score_50m_penalty_prob(d[0]), numeric(0))
})

# ---- 2. 50m-march attack-pool routing + exact conservation ------------------

np_penalisation_fixture <- function(include_fa = TRUE) {
  # Match M_PEN:
  #   Row 1: Home p1 Uncontested Mark at goal_x = 80, t = 100, delta_epv = +1.80
  #          (followed by p1's 48m march to goal_x = 32 at t = 125 -> p_50m > 0.99!)
  #   Row 2: Home p1 Kick at goal_x = 32, t = 125, delta_epv = +0.40 (retained by p2)
  #   Row 3: Home p2 Kick at goal_x = 20, t = 132, delta_epv = +1.20 (retained into Home p1 Free For!)
  #   Row 4: Home p1 Free For at goal_x = 18, t = 140, delta_epv = +0.30 (followed by p1 Kick, same spot -> no 50m)
  #   Row 5: Home p1 Kick at goal_x = 18, t = 155, delta_epv = -2.00 (turned over to Away p3 Free For!)
  #   Row 6: Away p3 Free For at goal_x = 140, t = 162, delta_epv = +0.50 (followed by Away p3 Kick)
  #   Row 7: Away p3 Kick at goal_x = 138, t = 170, delta_epv = -0.50 (terminal)
  pbp <- data.table::data.table(
    match_id = "M_PEN",
    display_order = 1:7,
    period = 1L,
    period_seconds = c(100, 125, 132, 140, 155, 162, 170),
    description = c("Uncontested Mark", "Kick", "Kick", "Free For",
                    "Kick", "Free For", "Kick"),
    team = c("Home FC", "Home FC", "Home FC", "Home FC",
             "Home FC", "Away FC", "Away FC"),
    home_away = c("Home", "Home", "Home", "Home",
                  "Home", "Away", "Away"),
    player_id = c("p1", "p1", "p2", "p1",
                  "p1", "p3", "p3"),
    delta_epv = c(1.80, 0.40, 1.20, 0.30, -2.00, 0.50, -0.50),
    home_points = 0L,
    away_points = 0L,
    home = c(1L, 1L, 1L, 1L, 1L, 0L, 0L),
    x = 0,
    goal_x = c(80, 32, 20, 18, 18, 140, 138),
    exp_pts = c(0.5, 2.3, 2.7, 3.9, 4.2, 0.4, 0.9)
  )
  # Add Away p4 on the roster so Away has 2 players (p3 clean 0 FA, p4 infringer 5 FA)
  # Add Home p2 (0 FA) vs Home p1 (4 FA)
  stats <- data.table::data.table(
    match_id = "M_PEN",
    player_id = c("p1", "p2", "p3", "p4"),
    position = c("FF", "C", "FB", "WL"),
    time_on_ground_percentage = c(80, 80, 80, 80),
    hitouts_to_advantage = c(1, 0, 1, 0),
    ruck_contests = c(2, 0, 2, 0),
    hitouts = c(1, 0, 1, 0),
    tackles = c(2, 2, 2, 2),
    pressure_acts = c(5, 5, 5, 5),
    spoils = c(0, 0, 1, 1),
    intercepts = c(1, 1, 1, 1),
    one_percenters = c(1, 1, 1, 1)
  )
  if (isTRUE(include_fa)) {
    stats[, frees_against := c(4L, 0L, 0L, 5L)]
  }
  # Ensure p4 appears in ledger with a tiny 0-delta act so p4 is on the roster
  p4_row <- data.table::data.table(
    match_id = "M_PEN", display_order = 8L, period = 1L, period_seconds = 175,
    description = "Handball", team = "Away FC", home_away = "Away",
    player_id = "p4", delta_epv = 0.0, home_points = 0L, away_points = 0L,
    home = 0L, x = 0, goal_x = 135, exp_pts = 0.4
  )
  pbp <- data.table::rbindlist(list(pbp, p4_row), use.names = TRUE)
  results <- data.table::data.table(
    match_id = "M_PEN",
    home_team_name = "Home FC", away_team_name = "Away FC",
    home_score = 72, away_score = 60
  )
  list(pbp = pbp, stats = stats, results = results)
}

test_that("50m-march routing shifts windfall from np_direct to attack_pool with < 1e-12 conservation", {
  f <- np_penalisation_fixture()
  p50 <- score_50m_penalty_prob(f$pbp)
  expect_gt(p50[2], 0.99) # row 2 (Kick after 48m march) scores > 0.99

  np_off <- suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, reconcile = FALSE, spread = "tog",
    pen50_attack_pool = FALSE, return_payments = TRUE))
  np_on <- suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, reconcile = FALSE, spread = "tog",
    pen50_attack_pool = TRUE, return_payments = TRUE))

  # Raw ledger total is strictly conserved to < 1e-12
  expect_equal(sum(np_on$net_points_hm), sum(np_off$net_points_hm), tolerance = 1e-12)
  # Home team total is strictly conserved to < 1e-12 (transfer within Home only)
  expect_equal(
    np_on[team == "Home FC", sum(net_points)],
    np_off[team == "Home FC", sum(net_points)],
    tolerance = 1e-12
  )

  # Exact shift across Home's two set-piece->disposal pairs:
  # row 1 (Uncontested Mark +1.80 -> 48m march, p50[2] > 0.99) plus
  # row 4 (stationary Free For +0.30 -> 0m kick, smooth tail p50[5] < 0.001).
  expect_lt(p50[5], 0.001)
  shift_expected <- p50[2] * 1.80 + p50[5] * 0.30
  expect_equal(
    np_off[player_id == "p1"]$np_direct - np_on[player_id == "p1"]$np_direct,
    shift_expected, tolerance = 1e-12
  )
  expect_equal(
    np_on[team == "Home FC", sum(np_team)] - np_off[team == "Home FC", sum(np_team)],
    shift_expected, tolerance = 1e-12
  )
  # Teammate p2 (equal TOG) receives half the attack pool windfall
  expect_equal(
    np_on[player_id == "p2"]$np_team - np_off[player_id == "p2"]$np_team,
    0.5 * shift_expected, tolerance = 1e-12
  )

  # Payments table reflects actor vs attack_pool split and sums to ledger
  pay_on <- attr(np_on, "np_payments")[doubled == FALSE]
  r1 <- pay_on[display_order == 1L]
  expect_equal(r1[role == "actor"]$hm, (1 - p50[2]) * 1.80, tolerance = 1e-12)
  expect_equal(r1[role == "attack_pool"]$hm, p50[2] * 1.80, tolerance = 1e-12)

  # Team-margin convention + breakdown + family gate hold to < 1e-12
  tm_on <- suppressMessages(torp:::.np_team_margin(np_on, f$pbp, f$stats, f$results))
  expect_equal(tm_on[team == "Home FC", sum(net_points)], 12, tolerance = 1e-12)
  expect_equal(tm_on[team == "Away FC", sum(net_points)], -12, tolerance = 1e-12)
  bd <- torp:::.np_breakdown(tm_on, f$pbp)
  expect_equal(bd[, sum(value), by = player_id][order(player_id)]$V1,
               tm_on[order(player_id)]$net_points, tolerance = 1e-12)
})

test_that("pen50_attack_pool rejects non-logical inputs", {
  f <- np_penalisation_fixture()
  expect_error(
    suppressMessages(build_net_points(f$pbp, f$stats, f$results, pen50_attack_pool = NA)),
    "TRUE or FALSE"
  )
  expect_error(
    suppressMessages(build_net_points(f$pbp, f$stats, f$results, pen50_attack_pool = 0.5)),
    "TRUE or FALSE"
  )
})

# ---- 3. Free-Against box-score blame-pool routing ---------------------------

test_that("Free For conceding pool spreads to high-frees_against infringers with < 1e-12 conservation", {
  f <- np_penalisation_fixture(include_fa = TRUE)
  np_base <- suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, reconcile = FALSE, spread = "tog",
    return_payments = TRUE))

  tm0 <- suppressMessages(torp:::.np_team_margin(data.table::copy(np_base), f$pbp, f$stats, f$results, fa_share = 0))
  tm5 <- suppressMessages(torp:::.np_team_margin(data.table::copy(np_base), f$pbp, f$stats, f$results, fa_share = 0.5))
  tm1 <- suppressMessages(torp:::.np_team_margin(data.table::copy(np_base), f$pbp, f$stats, f$results, fa_share = 1.0))

  # Exact < 1e-12 team-margin conservation across every fa_share
  for (tm in list(tm0, tm5, tm1)) {
    expect_equal(tm[team == "Home FC", sum(net_points)], 12, tolerance = 1e-12)
    expect_equal(tm[team == "Away FC", sum(net_points)], -12, tolerance = 1e-12)
    parts <- intersect(c("np_direct", "np_defensive_won", "np_contest_won",
                         "np_defensive", "np_ceded", "np_team", "np_stoppage",
                         "np_residual"), names(tm))
    expect_equal(rowSums(as.matrix(tm[, ..parts])), tm$net_points, tolerance = 1e-12)
  }

  # Away FC: row 3 (Home Kick +1.20 -> Home Free For) and row 4 (Home Free For +0.30)
  # both generate negative conceding pool_row for Away FC (total pool_fa = -1.50).
  # p4 has 5 FA (100% of Away FA) vs p3 with 0 FA (equal TOG = 50% each).
  # Moving fa_share 0 -> 1 must shift p4's share by -1.50 * (1 - 0.5) = -0.75
  # and p3's share by +0.75!
  expect_equal(tm1[player_id == "p4"]$net_points - tm0[player_id == "p4"]$net_points, -0.75, tolerance = 1e-12)
  expect_equal(tm1[player_id == "p3"]$net_points - tm0[player_id == "p3"]$net_points, +0.75, tolerance = 1e-12)
  # At fa_share = 0.5, exactly half that shift (-0.375 / +0.375)
  expect_equal(tm5[player_id == "p4"]$net_points - tm0[player_id == "p4"]$net_points, -0.375, tolerance = 1e-12)
  expect_equal(tm5[player_id == "p3"]$net_points - tm0[player_id == "p3"]$net_points, +0.375, tolerance = 1e-12)

  # Home FC: row 5 (Home Kick -2.00 -> Away Free For, blame_pool = -0.60) and
  # row 6 (Away Free For +0.50, Home conceding pool = -0.50) => pool_fa = -1.10.
  # p1 has 4 FA (100% of Home FA) vs p2 with 0 FA (equal TOG = 50% each).
  # Moving fa_share 0 -> 1 shifts p1 by -1.10 * 0.5 = -0.55 and p2 by +0.55!
  expect_equal(tm1[player_id == "p1"]$net_points - tm0[player_id == "p1"]$net_points, -0.55, tolerance = 1e-12)
  expect_equal(tm1[player_id == "p2"]$net_points - tm0[player_id == "p2"]$net_points, +0.55, tolerance = 1e-12)

  # Breakdown and family gate still rebuild net_points to < 1e-12
  bd5 <- torp:::.np_breakdown(tm5, f$pbp)
  fams <- torp:::.np_family_sums(bd5)
  chk <- merge(tm5[, .(match_id, player_id, net_points)], fams, by = c("match_id", "player_id"))
  expect_no_error(torp:::.np_family_gate(chk, bd5))
})

test_that("Free-Against pool routing falls back cleanly to TOG when frees_against is absent or all zero", {
  # Case A: frees_against column absent from player_stats
  f_no_fa <- np_penalisation_fixture(include_fa = FALSE)
  np_base <- suppressMessages(build_net_points(
    f_no_fa$pbp, f_no_fa$stats, f_no_fa$results, reconcile = FALSE, spread = "tog",
    return_payments = TRUE))
  tm_off <- suppressMessages(torp:::.np_team_margin(data.table::copy(np_base), f_no_fa$pbp, f_no_fa$stats, f_no_fa$results, fa_share = 0))
  tm_on  <- suppressMessages(torp:::.np_team_margin(data.table::copy(np_base), f_no_fa$pbp, f_no_fa$stats, f_no_fa$results, fa_share = 0.5))
  expect_equal(tm_on$net_points, tm_off$net_points, tolerance = 1e-12)

  # Case B: frees_against column present but all zero for a team
  f_zero <- np_penalisation_fixture(include_fa = TRUE)
  f_zero$stats[, frees_against := 0L]
  tm_z_off <- suppressMessages(torp:::.np_team_margin(data.table::copy(np_base), f_zero$pbp, f_zero$stats, f_zero$results, fa_share = 0))
  tm_z_on  <- suppressMessages(torp:::.np_team_margin(data.table::copy(np_base), f_zero$pbp, f_zero$stats, f_zero$results, fa_share = 0.5))
  expect_equal(tm_z_on$net_points, tm_z_off$net_points, tolerance = 1e-12)

  # Invalid fa_share aborts cleanly
  expect_error(
    torp:::.np_team_margin(data.table::copy(np_base), f_zero$pbp, f_zero$stats, f_zero$results, fa_share = 1.5),
    "between 0 and 1"
  )
  expect_error(
    torp:::.np_team_margin(data.table::copy(np_base), f_zero$pbp, f_zero$stats, f_zero$results, fa_share = NA_real_),
    "between 0 and 1"
  )
})

test_that("FA pool routing does not cross period boundaries", {
  f <- np_penalisation_fixture(include_fa = TRUE)
  # Move row 4 (Home Free For) into period 2 so row 3 (Q1 Kick) does NOT transition into it
  f$pbp[display_order >= 4L, period := 2L]
  np_base <- suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, reconcile = FALSE, spread = "tog",
    return_payments = TRUE))
  tm0 <- suppressMessages(torp:::.np_team_margin(data.table::copy(np_base), f$pbp, f$stats, f$results, fa_share = 0))
  tm1 <- suppressMessages(torp:::.np_team_margin(data.table::copy(np_base), f$pbp, f$stats, f$results, fa_share = 1))
  # Away's pool_fa now contains ONLY row 4 (-0.30), NOT row 3 (-1.20):
  # shift on p4 is -0.30 * 0.5 = -0.15 instead of -0.75!
  expect_equal(tm1[player_id == "p4"]$net_points - tm0[player_id == "p4"]$net_points, -0.15, tolerance = 1e-12)
  expect_equal(tm1[team == "Away FC", sum(net_points)], -12, tolerance = 1e-12)
})

# ---- 4. Constants & vintage guard wiring ------------------------------------

test_that("penalisation fairness constants have locked values and are wired into defining constants", {
  expect_identical(torp:::NP_50M_ATTACK_POOL, TRUE)
  expect_identical(torp:::NP_FA_POOL_SHARE, 0.50)
  dc <- torp:::.rating_defining_constants()
  expect_true(all(c(
    "NP_50M_ATTACK_POOL", "NP_FA_POOL_SHARE", "NP_FREE_FOR_DESCS",
    "NP_50M_SET_PIECE_DESCS", "NP_50M_DISP_DESCS", "NP_50M_GMM_PARAMS"
  ) %in% names(dc)))
  expect_length(torp:::.diff_defining_constants(torp:::.round_trip_constants(dc), dc), 0L)
})
