# Net points is the one metric here whose correctness can be ASSERTED rather
# than eyeballed: the margin is a known total and the allocation either sums to
# it or it does not. So these tests check the identity exactly (to floating
# point), not to a tolerance chosen to make them pass.
#
# What these tests CANNOT see, stated up front so nobody reads a green run as
# more than it is: conservation holds no matter WHICH players are paid. A rule
# that credited the margin entirely to the first player alphabetically would
# pass every test in this file. Whether the right people are credited is a
# football question, checked in data-raw/04-analysis/, not here.

# ---- fixture ---------------------------------------------------------------
# Two matches, hand-built so every expected number can be worked out by hand.
np_fixture <- function() {
  pbp <- data.table::data.table(
    match_id = c(rep("M1", 8), rep("M2", 4)),
    display_order = c(1:8, 1:4),
    description = c("Kick", "Handball", "Kick", "Uncontested Mark",
                    "Kick", "Centre Bounce", "Handball", "Kick",
                    "Kick", "Handball", "Kick", "Handball"),
    team = c("Home FC", "Home FC", "Home FC", "Away FC",
             "Away FC", "Home FC", "Away FC", "Away FC",
             "Home FC", "Away FC", "Home FC", "Home FC"),
    home_away = c("Home", "Home", "Home", "Away",
                  "Away", "Home", "Away", "Away",
                  "Home", "Away", "Home", "Home"),
    player_id = c("p1", "p2", "p1", "p3", "p3", "p2", "p4", "p3",
                  "p1", "p3", "p2", "p1"),
    delta_epv = c(1.0, -2.0, 3.0, 0.5, -1.5, 99.0, 2.0, -0.5,
                  4.0, -1.0, 2.5, -3.0),
    # running score, booked on the row AFTER the scoring act as PBP does;
    # constant here so no row is terminal by score. The scoring test below
    # moves it.
    home_points = 0L, away_points = 0L,
    # frame, location and state for the stoppage rule; inert under "exclude"
    home = c(1L, 1L, 1L, 0L, 0L, 1L, 0L, 0L, 1L, 0L, 1L, 1L),
    x = 0, exp_pts = 0
  )
  stats <- data.table::data.table(
    match_id = c(rep("M1", 4), rep("M2", 4)),
    player_id = rep(c("p1", "p2", "p3", "p4"), 2),
    position = c("FF", "C", "FB", "WL", "FF", "C", "FB", "WL"),
    time_on_ground_percentage = c(90, 80, 100, 70, 90, 80, 100, 70),
    hitouts_to_advantage = c(2, 0, 3, 0, 2, 0, 3, 0),
    ruck_contests = c(5, 0, 6, 0, 5, 0, 6, 0),
    hitouts = c(2, 0, 3, 0, 2, 0, 3, 0),
    tackles = c(1, 2, 3, 4, 1, 2, 3, 4),
    pressure_acts = c(5, 6, 7, 8, 5, 6, 7, 8),
    spoils = c(0, 1, 2, 3, 0, 1, 2, 3),
    intercepts = c(1, 1, 1, 1, 1, 1, 1, 1),
    one_percenters = c(0, 0, 1, 1, 0, 0, 1, 1)
  )
  results <- data.table::data.table(
    match_id = c("M1", "M2"),
    home_team_name = "Home FC", away_team_name = "Away FC",
    home_score = c(100, 60), away_score = c(80, 75)
  )
  list(pbp = pbp, stats = stats, results = results)
}

# ---- the identity ----------------------------------------------------------
test_that("allocation sums to the margin exactly, in every match", {
  f <- np_fixture()
  np <- suppressMessages(build_net_points(f$pbp, f$stats, f$results))
  chk <- np[, .(alloc = sum(net_points_hm), margin = data.table::first(margin)),
            by = match_id]
  expect_equal(chk$alloc, chk$margin, tolerance = 1e-10)
  expect_silent(suppressMessages(check_net_points_conservation(np)))
})

test_that("check_net_points_conservation aborts on a broken ledger", {
  f <- np_fixture()
  np <- suppressMessages(build_net_points(f$pbp, f$stats, f$results))
  np[1, net_points_hm := net_points_hm + 10]
  expect_error(check_net_points_conservation(np), "does not conserve")
})

test_that("the team difference IS the margin, in own-team frames", {
  f <- np_fixture()
  np <- suppressMessages(build_net_points(f$pbp, f$stats, f$results))
  d <- np[, .(v = sum(net_points)), by = .(match_id, home_away)]
  h <- d[home_away == "Home"]; a <- d[home_away == "Away"]
  got <- merge(h[, .(match_id, h = v)], a[, .(match_id, a = v)], by = "match_id")
  got <- merge(got, unique(np[, .(match_id, margin)]), by = "match_id")
  expect_equal(got$h - got$a, got$margin, tolerance = 1e-10)
})

test_that("components sum to the total", {
  f <- np_fixture()
  np <- suppressMessages(build_net_points(f$pbp, f$stats, f$results))
  expect_equal(np$np_direct + np$np_defensive + np$np_defensive_won +
                 np$np_ceded + np$np_residual,
               np$net_points, tolerance = 1e-10)
})

# ---- the test that is NOT satisfied by the reconciler ----------------------
# Everything above runs with reconcile = TRUE, which FORCES the match total to
# the margin. So those tests would stay green on a ledger with a sign error, a
# leaking spread rule, or a dropped act type -- the reconciler would quietly
# absorb all of it into np_residual. Confirmed by mutation: flipping the away
# sign in .np_build_ledger() leaves every reconciled test passing.
#
# This is the one that actually constrains the allocation: with the reconciler
# off, the allocated total must equal the LEDGER total, because allocation may
# move value and may never create or destroy it.
# The expected totals are worked out BY HAND from the fixture below, not read
# back from .np_build_ledger(). Deriving them from the function under test makes
# the check self-referential: an away-sign mutation moves both sides together
# and the test stays green. That mutant passed all 48 tests on 2026-09-05 before
# these numbers were hard-coded.
#
#   M1, Centre Bounce (+99) excluded, away rows negated:
#     +1.0 -2.0 +3.0  -0.5 +1.5  -2.0 +0.5  =  1.5
#   M2:
#     +4.0 +1.0 +2.5 -3.0                    =  4.5
NP_FIXTURE_LEDGER_HM <- c(M1 = 1.5, M2 = 4.5)

test_that("the ledger orients away acts against the home margin", {
  f <- np_fixture()
  led <- suppressMessages(torp:::.np_build_ledger(f$pbp))
  away <- led[home_away == "Away"]
  src <- f$pbp[home_away == "Away" & description != "Centre Bounce"]
  expect_equal(sum(away$hm), -sum(src$delta_epv), tolerance = 1e-10)
  got <- led[, .(hm = sum(hm)), by = match_id]
  expect_equal(got$hm, unname(NP_FIXTURE_LEDGER_HM[got$match_id]),
               tolerance = 1e-10)
})

test_that("raw allocation neither creates nor destroys ledger value", {
  f <- np_fixture()
  for (sp in c("matchup", "defensive_acts", "tog")) {
    for (phi in c(0, 0.3, 0.9)) {
      np <- suppressMessages(build_net_points(
        f$pbp, f$stats, f$results, defensive_share = phi,
        spread = sp, reconcile = FALSE))
      got <- np[, .(v = sum(net_points_hm)), by = match_id]
      expect_equal(got$v, unname(NP_FIXTURE_LEDGER_HM[got$match_id]),
                   tolerance = 1e-10, info = paste(sp, phi))
    }
  }
})

test_that("residual is zero when the ledger already lands on the margin", {
  # A reconciler that always fires cannot be distinguished from one that fires
  # only when needed, unless a case exists where it must do nothing.
  f <- np_fixture()
  res <- data.table::copy(f$results)
  res[, home_score := 100]
  res[, away_score := 100 - unname(NP_FIXTURE_LEDGER_HM[match_id])]
  np <- suppressMessages(build_net_points(f$pbp, f$stats, res, level = "sum"))
  expect_lt(max(abs(np$np_residual)), 1e-9)
})

# ---- invariance: a reallocation may never change a total -------------------
# This is the property that makes the spread rule safe to change later, so it is
# worth pinning rather than assuming.
test_that("conservation holds for every spread rule and every share", {
  f <- np_fixture()
  for (sp in c("matchup", "defensive_acts", "tog")) {
    for (phi in c(0, 0.3, 1)) {
      for (alpha in c(0, 0.5)) {
        np <- suppressMessages(build_net_points(
          f$pbp, f$stats, f$results, defensive_share = phi,
          receiver_share = alpha, spread = sp))
        chk <- np[, .(a = sum(net_points_hm), m = data.table::first(margin)),
                  by = match_id]
        expect_equal(chk$a, chk$m, tolerance = 1e-10,
                     info = paste(sp, phi, alpha))
      }
    }
  }
})

test_that("the receiver split moves value without changing any team total", {
  f <- np_fixture()
  a0 <- suppressMessages(build_net_points(f$pbp, f$stats, f$results,
                                          receiver_share = 0, reconcile = FALSE))
  a5 <- suppressMessages(build_net_points(f$pbp, f$stats, f$results,
                                          receiver_share = 0.5, reconcile = FALSE))
  t0 <- a0[, .(v = sum(net_points_hm)), by = .(match_id, team)]
  t5 <- a5[, .(v = sum(net_points_hm)), by = .(match_id, team)]
  tt <- merge(t0, t5, by = c("match_id", "team"))
  expect_equal(tt$v.x, tt$v.y, tolerance = 1e-10)
  # ...and it must actually move something, or the test above is vacuous.
  p0 <- a0[, .(match_id, player_id, v = net_points_hm)]
  p5 <- a5[, .(match_id, player_id, v = net_points_hm)]
  pp <- merge(p0, p5, by = c("match_id", "player_id"))
  expect_true(max(abs(pp$v.x - pp$v.y)) > 1e-6)
})

test_that("the defensive share moves value BETWEEN teams but not the margin", {
  f <- np_fixture()
  d0 <- suppressMessages(build_net_points(f$pbp, f$stats, f$results,
                                          defensive_share = 0, reconcile = FALSE))
  d9 <- suppressMessages(build_net_points(f$pbp, f$stats, f$results,
                                          defensive_share = 0.9, reconcile = FALSE))
  # the match total is untouched...
  m0 <- d0[, .(v = sum(net_points_hm)), by = match_id]
  m9 <- d9[, .(v = sum(net_points_hm)), by = match_id]
  expect_equal(m0$v, merge(m0, m9, by = "match_id")$v.y, tolerance = 1e-10)
  # ...but a team total IS, which is the whole point of a cross-team transfer.
  t0 <- d0[, .(v = sum(net_points_hm)), by = .(match_id, team)]
  t9 <- d9[, .(v = sum(net_points_hm)), by = .(match_id, team)]
  tt <- merge(t0, t9, by = c("match_id", "team"))
  expect_true(max(abs(tt$v.x - tt$v.y)) > 1e-6)
})

# ---- adjacency: the defect conservation could never see --------------------
# Filtering rows out and THEN taking the next row steps over the gap, so the
# "next actor" becomes whoever followed it. On 2026 that made 19.2% of detected
# turnovers actually restarts, and classified 2,586 goals -- half of all goal
# kicks -- as turnovers, firing the defensive pool and paying the opposition for
# conceding. Every conservation test stayed green throughout: it is a pure
# attribution error and the totals never moved.
test_that("adjacency is taken on the unfiltered sequence", {
  f <- np_fixture()
  # M1 row 5 is a Kick by Away FC, immediately followed by the excluded Centre
  # Bounce (row 6). Its next actor must be NOBODY -- a restart is chain-terminal.
  # Filter-then-shift instead sees row 7 (Handball, Away FC) and calls it a
  # retained disposal.
  adj <- torp:::.np_adjacency(f$pbp)
  r5 <- adj[match_id == "M1" & display_order == 5]
  expect_true(is.na(r5$next_team))
  expect_true(is.na(r5$next_player))
  # ...and a genuine same-team pass still resolves.
  r1 <- adj[match_id == "M1" & display_order == 1]
  expect_equal(r1$next_team, "Home FC")
  expect_equal(r1$next_player, "p2")
})

test_that("a disposal into a restart is neither retained nor a turnover", {
  f <- np_fixture()
  led <- suppressMessages(torp:::.np_build_ledger(f$pbp))
  r5 <- led[match_id == "M1" & display_order == 5]
  expect_true(is.na(r5$next_team))
  # With no next team it cannot be a turnover, so no defensive pool fires for it
  # and no receiver share is paid. Verify by making the receiver share total:
  # p3's row-5 value must stay entirely with p3.
  a <- suppressMessages(build_net_points(f$pbp, f$stats, f$results,
                                         receiver_share = 1, defensive_share = 1,
                                         reconcile = FALSE))
  expect_equal(sum(a$net_points_hm), unname(sum(NP_FIXTURE_LEDGER_HM)),
               tolerance = 1e-10)
})

# ---- the exclusion rule ----------------------------------------------------
test_that("centre-bounce phantom value is excluded, not merely dropped", {
  f <- np_fixture()
  # The fixture puts a deliberately absurd +99 on a Centre Bounce row with a
  # named player and a real team, so only an explicit description rule can
  # remove it -- the is.na(team) filter cannot.
  np <- suppressMessages(build_net_points(f$pbp, f$stats, f$results,
                                          reconcile = FALSE))
  expect_lt(max(abs(np$net_points_hm)), 50)
  expect_true("Centre Bounce" %in% NP_EXCLUDED_DESCS)
})

# ---- the mirror map --------------------------------------------------------
test_that("the positional mirror is symmetric and closed", {
  m <- NP_POSITION_MIRROR
  expect_true(all(m %in% names(m)))
  expect_equal(unname(m[unname(m)]), unname(names(m)))
})

test_that("mirror lookup warns rather than silently dropping an unknown slot", {
  expect_warning(out <- .np_mirror_of(c("FF", "NOT_A_SLOT")), "no mirror")
  expect_equal(out, c("FB", "NOT_A_SLOT"))
})

# ---- guards ----------------------------------------------------------------
test_that("the observed ball-winner is paid, and paying him conserves", {
  f <- np_fixture()
  b0 <- suppressMessages(build_net_points(f$pbp, f$stats, f$results,
                                          ball_winner_share = 0, reconcile = FALSE))
  b1 <- suppressMessages(build_net_points(f$pbp, f$stats, f$results,
                                          ball_winner_share = 1, reconcile = FALSE))
  expect_equal(sum(b0$np_defensive_won), 0)
  expect_true(sum(abs(b1$np_defensive_won)) > 1e-6)
  # routing the pool differently must not change any match total
  for (b in list(b0, b1)) {
    got <- b[, .(v = sum(net_points_hm)), by = match_id]
    expect_equal(got$v, unname(NP_FIXTURE_LEDGER_HM[got$match_id]),
                 tolerance = 1e-10)
  }
  # ...and it must actually move who is paid, or the check above is vacuous
  m <- merge(b0[, .(match_id, player_id, v = net_points_hm)],
             b1[, .(match_id, player_id, v = net_points_hm)],
             by = c("match_id", "player_id"))
  expect_true(max(abs(m$v.x - m$v.y)) > 1e-6)
})

test_that("out-of-range shares are refused", {
  f <- np_fixture()
  expect_error(suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, defensive_share = 1.5)), "must be one number")
  expect_error(suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, receiver_share = -1)), "must be one number")
})

test_that("missing pbp columns abort with the column named", {
  f <- np_fixture()
  bad <- data.table::copy(f$pbp)[, delta_epv := NULL]
  expect_error(suppressMessages(build_net_points(bad, f$stats, f$results)),
               "delta_epv")
})

test_that("matchup spread refuses to degrade silently when positions are absent", {
  f <- np_fixture()
  bad <- data.table::copy(f$stats)[, position := NA_character_]
  expect_error(
    suppressMessages(build_net_points(f$pbp, bad, f$results, spread = "matchup")),
    "flat spread")
})

test_that("the default level is sum, and it barely disturbs the raw allocation", {
  # half_margin was the default until it was measured: its residual runs a median
  # 2.64 points against a median |net_points| of about the same size (102%), and
  # it reorders players at Spearman 0.7425 because it spreads by TOG and TOG
  # varies. "sum" gets the SAME margin identity for a median residual of 0.10.
  f <- np_fixture()
  d <- suppressMessages(build_net_points(f$pbp, f$stats, f$results))
  expect_equal(attr(d, "np_params")$level, "sum")

  hm <- suppressMessages(build_net_points(f$pbp, f$stats, f$results,
                                          level = "half_margin"))
  # The STRUCTURAL difference, which is exact and fixture-independent: under
  # "sum" both teams absorb the same total correction, (margin - total)/2 each,
  # so it is a pure shift. Under "half_margin" each team absorbs its own
  # distance from margin/2, which differs between them whenever the levels are
  # asymmetric -- and on real data they are, by a median of 61.4 points.
  #
  # The magnitude claim (median residual 0.10 vs 2.64, Spearman 0.9993 vs
  # 0.7425) is a real-data result and is recorded in docs/plans/EPV-NET-POINTS.md
  # rather than asserted here: this fixture's two teams happen to be symmetric,
  # so the two modes coincide on it exactly. Asserting it here would have been a
  # test that passes for the wrong reason.
  sides <- d[, .(r = sum(np_residual)), by = .(match_id, home_away)]
  h <- sides[home_away == "Home"][order(match_id)]
  a <- sides[home_away == "Away"][order(match_id)]
  expect_equal(h$match_id, a$match_id)
  # Equal and OPPOSITE in own-team frames: in the home-margin frame both sides
  # take the same +(margin - total)/2, and the away side's sign then flips on
  # output. Measured here as 9.2 / -9.2 -- if these ever came out equal with the
  # same sign, the final frame flip would have stopped being applied.
  expect_equal(h$r, -a$r, tolerance = 1e-10)

  for (x in list(d, hm)) {
    chk <- x[, .(a = sum(net_points_hm), m = data.table::first(margin)),
             by = match_id]
    expect_equal(chk$a, chk$m, tolerance = 1e-10)
  }
})

test_that("level = half_margin pins each team to half the margin", {
  f <- np_fixture()
  np <- suppressMessages(build_net_points(f$pbp, f$stats, f$results,
                                          level = "half_margin"))
  d <- np[, .(v = sum(net_points_hm)), by = .(match_id, team)]
  d <- merge(d, unique(np[, .(match_id, margin)]), by = "match_id")
  expect_equal(d$v, d$margin / 2, tolerance = 1e-10)
})

# ---- chains-aware sequence ---------------------------------------------------
# PBP is a subset of chains on (match_id, display_order). With chains supplied
# the VALUE must not move at all -- every point still comes from a PBP row --
# while each disposal learns what it resolved into (a spoil, a goal), which PBP
# never shows. The fixture spaces display_order by 10 so chains-only rows can
# sit between PBP rows.
np_chains_fixture <- function() {
  f <- np_fixture()
  pbp <- data.table::copy(f$pbp)
  pbp[, display_order := display_order * 10L]
  pbp[, team_id := data.table::fifelse(home_away == "Home", "H", "A")]
  extra <- data.table::data.table(
    match_id      = c("M1", "M1", "M1", "M2"),
    display_order = c(15L, 33L, 36L, 35L),
    description   = c("Kick Into F50", "Contest Target", "Spoil", "Goal"),
    team_id       = c("H", "H", "A", "H"),
    player_id     = c("p1", "p2", "p3", "p2")
  )
  chains <- data.table::rbindlist(list(
    pbp[, .(match_id, display_order, description, team_id, player_id)], extra),
    use.names = TRUE)
  data.table::setorder(chains, match_id, display_order)
  list(pbp = pbp, chains = chains, stats = f$stats, results = f$results)
}

test_that("chains change nothing about the allocation", {
  f <- np_chains_fixture()
  for (rs in c(0, 0.3)) {
    a <- suppressMessages(build_net_points(f$pbp, f$stats, f$results,
                                           receiver_share = rs))
    b <- suppressMessages(build_net_points(f$pbp, f$stats, f$results,
                                           chains = f$chains, receiver_share = rs))
    data.table::setorder(a, match_id, player_id)
    data.table::setorder(b, match_id, player_id)
    # the params attribute records that chains were supplied; the DATA must
    # be bit-identical
    expect_identical(as.data.frame(a), as.data.frame(b), ignore_attr = TRUE)
    expect_identical(a$net_points, b$net_points)
  }
  expect_true(attr(b, "np_params")$chains)
})

test_that("the sequence keeps adjacency on PBP rows and names the resolution", {
  f <- np_chains_fixture()
  l0 <- suppressMessages(torp:::.np_build_ledger(f$pbp))
  l1 <- suppressMessages(torp:::.np_build_ledger(f$pbp, f$chains))
  # same ledger rows, same value, same next actor: chains-only rows are not
  # states and must not become "who acted next"
  expect_equal(nrow(l1), nrow(l0))
  expect_identical(l1[, .(match_id, display_order, hm, next_team, next_player)],
                   l0[, .(match_id, display_order, hm, next_team, next_player)])
  expect_true(all(is.na(l0$resolve_desc)))
  # M1 row 30: Kick by p1, then Contest Target (in flight) then Spoil by p3.
  # Adjacency still says p3 (the next PBP row); resolution names the spoil.
  r30 <- l1[match_id == "M1" & display_order == 30]
  expect_equal(r30$next_player, "p3")
  expect_equal(r30$resolve_desc, "Spoil")
  expect_equal(r30$resolve_player, "p3")
  expect_equal(r30$resolve_team, "Away FC")
  expect_equal(r30$resolve_lag, 2L)
  # M1 row 10: Kick, then an in-flight annotation, then the Handball. The
  # annotation is skipped.
  r10 <- l1[match_id == "M1" & display_order == 10]
  expect_equal(r10$resolve_desc, "Handball")
  expect_equal(r10$resolve_player, "p2")
  expect_equal(r10$resolve_lag, 2L)
  # M2 row 30: a Kick resolving to a chains-only Goal row by the kicker.
  r30b <- l1[match_id == "M2" & display_order == 30]
  expect_equal(r30b$resolve_desc, "Goal")
  expect_equal(r30b$resolve_player, "p2")
  # a chains-only row is oriented by PBP's own team map
  s <- suppressMessages(torp:::.np_sequence(f$pbp, f$chains))
  sp <- s[match_id == "M1" & display_order == 36]
  expect_false(sp$in_pbp)
  expect_equal(sp$team, "Away FC")
  expect_equal(sp$home_away, "Away")
  expect_true(is.na(sp$delta_epv))
})

test_that("a sequence with holes or duplicates is refused", {
  f <- np_chains_fixture()
  holed <- f$chains[!(match_id == "M1" & display_order == 20)]
  expect_error(suppressMessages(torp:::.np_sequence(f$pbp, holed)),
               "not in")
  duped <- data.table::rbindlist(list(f$chains, f$chains[1]))
  expect_error(suppressMessages(torp:::.np_sequence(f$pbp, duped)),
               "duplicated")
  # same key, different act: not the same data
  wrong <- data.table::copy(f$chains)
  wrong[match_id == "M1" & display_order == 20, description := "Kick"]
  expect_error(suppressMessages(torp:::.np_sequence(f$pbp, wrong)),
               "disagree on 1 description")
  # same key and act, different player: would silently move credit (review
  # finding, 2026-09-06), so it must abort too
  wrong_p <- data.table::copy(f$chains)
  wrong_p[match_id == "M1" & display_order == 30, player_id := "pX"]
  expect_error(suppressMessages(torp:::.np_sequence(f$pbp, wrong_p)),
               "1 player")
  wrong_t <- data.table::copy(f$chains)
  wrong_t[match_id == "M1" & display_order == 30, team_id := "A"]
  expect_error(suppressMessages(torp:::.np_sequence(f$pbp, wrong_t)),
               "1 team")
})

# ---- scoring acts are terminal ----------------------------------------------
test_that("a behind is followed by a restart, not a turnover", {
  f <- np_fixture()
  # M1 row 3 is a Kick by Home p1 followed by an Away Uncontested Mark (row 4):
  # a turnover as the fixture stands. Book one home point from row 4 onward and
  # it becomes a behind followed by the kick-in.
  base <- suppressMessages(build_net_points(f$pbp, f$stats, f$results,
                                            defensive_share = 1, reconcile = FALSE))
  pbp <- data.table::copy(f$pbp)
  pbp[match_id == "M1" & display_order >= 4, home_points := 1L]
  adj <- torp:::.np_adjacency(pbp)
  r3 <- adj[match_id == "M1" & display_order == 3]
  expect_true(is.na(r3$next_team))
  expect_true(is.na(r3$next_player))
  # the row before it is untouched
  expect_equal(adj[match_id == "M1" & display_order == 2]$next_player, "p1")
  led <- suppressMessages(torp:::.np_build_ledger(pbp))
  expect_true(is.na(led[match_id == "M1" & display_order == 3]$next_team))
  # no defensive pool fires for it, so with defensive_share = 1 the kicker keeps
  # the whole row where before the whole row went to the opposition
  np <- suppressMessages(build_net_points(pbp, f$stats, f$results,
                                          defensive_share = 1, reconcile = FALSE))
  p1_before <- base[match_id == "M1" & player_id == "p1"]$net_points_hm
  p1_after  <- np[match_id == "M1" & player_id == "p1"]$net_points_hm
  expect_equal(p1_after - p1_before, 3.0, tolerance = 1e-10)
  # and the ledger total has not moved
  expect_equal(sum(np$net_points_hm), unname(sum(NP_FIXTURE_LEDGER_HM)),
               tolerance = 1e-10)
})

# ---- difficulty credit ------------------------------------------------------
# The terms are injected by hand so the arithmetic is checked, not the GAMs.
np_terms_fixture <- function() {
  data.table::data.table(
    match_id      = c("M1", "M1"),
    display_order = c(1L, 3L),
    # row 1: Kick by Home p1, retained by p2, delta 1.0 = 0.3 + 0.7
    # row 3: Kick by Home p1, turned over to Away p3, delta 3.0 = -0.5 + 3.5
    p_hat    = c(0.4, 0.5),
    decision = c(0.3, -0.5),
    surprise = c(0.7, 3.5)
  )
}

test_that("flat credit leaves np_team at zero and the totals where they were", {
  f <- np_fixture()
  np <- suppressMessages(build_net_points(f$pbp, f$stats, f$results, reconcile = FALSE))
  expect_true(all(np$np_team == 0))
  expect_equal(sum(np$net_points_hm), unname(sum(NP_FIXTURE_LEDGER_HM)), tolerance = 1e-10)
})

test_that("difficulty credit pays decision, split surprise, blame and the pools", {
  # this test is about D6's p-weighted split; the flat uncontested share (R4)
  # has its own test below
  testthat::local_mocked_bindings(NP_UNCONTESTED_RECEIVER_SHARE = NA_real_, .package = "torp")
  f <- np_fixture()
  np <- suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, credit = "difficulty",
    difficulty_terms = np_terms_fixture(), reconcile = FALSE, spread = "tog",
    receiver_share = 0.3, defensive_share = 0.3, ball_winner_share = 1,
    blame_share = 0.3, offence_pool_share = 0.1))
  m1 <- np[match_id == "M1"]
  p1 <- m1[player_id == "p1"]; p2 <- m1[player_id == "p2"]; p3 <- m1[player_id == "p3"]
  # p1, row 1 retained: keeps 0.9 * (0.3 + 0.4 * 0.7) = 0.522; p2 receives
  # 0.9 * 0.6 * 0.7 = 0.378; the Home pool takes 0.1.
  # p1, row 3 turnover: keeps -0.5 + 0.3 * 3.5 = 0.55, cedes 0.7 * 3.5 = 2.45;
  # np_direct reports the row at face value (3.0) and np_ceded the transfer.
  # p1 also receives the flat share of p2's unscored handball (row 2, -2.0):
  # 0.3 * -2.0 = -0.6.
  expect_equal(p1$np_direct, 0.522 + 3.0 - 0.6, tolerance = 1e-9)
  expect_equal(p1$np_ceded, -2.45, tolerance = 1e-9)
  # p3 is away: he won the ball with an Uncontested Mark, so under difficulty
  # credit the by-act table (0.80, NP_BALL_WINNER_SHARE_BY_ACT) applies, not
  # the flat ball_winner_share; reported in his own frame
  expect_equal(p3$np_defensive_won, -0.8 * 2.45, tolerance = 1e-9)
  # the offence pool (0.1 from row 1) spreads by TOG over Home FC's p1 (90)
  # and p2 (80)
  expect_equal(p1$np_team, 0.1 * 90 / 170, tolerance = 1e-9)
  expect_equal(p2$np_team, 0.1 * 80 / 170, tolerance = 1e-9)
  # p2's direct: his own unscored handball under the flat rule (keeps 70% of
  # -2.0) plus the surprise he received on row 1
  expect_equal(p2$np_direct, -1.4 + 0.378, tolerance = 1e-9)
  # and nothing was created or destroyed
  expect_equal(sum(np$net_points_hm), unname(sum(NP_FIXTURE_LEDGER_HM)), tolerance = 1e-10)
  expect_equal(attr(np, "np_params")$credit, "difficulty")
})

test_that("difficulty terms that do not rebuild the row are refused", {
  f <- np_fixture()
  bad <- np_terms_fixture()
  bad[1, surprise := 0.9]  # 0.3 + 0.9 != 1.0
  expect_error(
    suppressMessages(build_net_points(f$pbp, f$stats, f$results, credit = "difficulty",
                                      difficulty_terms = bad)),
    "do not rebuild")
})

test_that("difficulty credit without chains or terms is refused", {
  f <- np_fixture()
  expect_error(
    suppressMessages(build_net_points(f$pbp, f$stats, f$results, credit = "difficulty")),
    "needs")
})

# ---- contested kicks: three terms, three recipients (D8) ----------------------
test_that("a contest the defence won pays the winner, the pool and the ground ball", {
  testthat::local_mocked_bindings(NP_UNCONTESTED_RECEIVER_SHARE = NA_real_, .package = "torp")
  f <- np_fixture()
  # M1 row 3 (Kick, Home p1, 3.0, turned over to Away p3) becomes a spoil by p3:
  # decision -0.5, contest surprise -1.5, ground surprise 5.0 (sums to 3.0).
  terms <- np_terms_fixture()
  terms[display_order == 3, `:=`(contested = TRUE, cont_desc = "Spoil",
                                 cont_surprise = -1.5, ground_surprise = 5.0,
                                 def_win = TRUE, winner_pid = "p3")]
  np <- suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, credit = "difficulty", difficulty_terms = terms,
    reconcile = FALSE, spread = "tog", receiver_share = 0.3, defensive_share = 0.3,
    ball_winner_share = 1, blame_share = 0.3, offence_pool_share = 0.1))
  m1 <- np[match_id == "M1"]
  p1 <- m1[player_id == "p1"]; p3 <- m1[player_id == "p3"]; p4 <- m1[player_id == "p4"]
  # p1 keeps decision + 0.3 of both losses: -0.5 - 0.45 + 1.5 = 0.55; cedes
  # 0.7 * -1.5 = -1.05 at the contest and 0.7 * 5.0 = 3.5 on the ground ball.
  # Face value is unchanged (0.55 - 1.05 + 3.5 = 3.0), so np_direct is as before.
  expect_equal(p1$np_direct, 0.522 + 3.0 - 0.6, tolerance = 1e-9)
  expect_equal(p1$np_ceded, -(3.5 - 1.05), tolerance = 1e-9)
  # p3 (away): 80% of the ground-ball cession (he won it with an Uncontested
  # Mark, by-act table) and half the contest cession as the spoiler
  # (NP_CONTEST_WINNER_SHARE["Spoil"] = 0.5), both in his own frame
  expect_equal(p3$np_defensive_won, -0.8 * 3.5, tolerance = 1e-9)
  expect_equal(p3$np_contest_won, 0.525, tolerance = 1e-9)
  # the pool is the other half of the contest cession (-0.525 in the home
  # frame) plus the unpaid 20% of the ground-ball cession (+0.7): +0.175, spread
  # by TOG over Away FC (p3 100, p4 70) and read in their own frame
  expect_equal(p3$np_defensive, -0.175 * 100 / 170, tolerance = 1e-9)
  expect_equal(p4$np_defensive, -0.175 * 70 / 170, tolerance = 1e-9)
  expect_equal(sum(np$net_points_hm), unname(sum(NP_FIXTURE_LEDGER_HM)), tolerance = 1e-10)
})

test_that("a contest the attack won pays the same-team winner directly", {
  f <- np_fixture()
  # M2 row 3 (Kick, Home p2, 2.5, retained by p1): a contested mark by p1.
  terms <- data.table::data.table(
    match_id = "M2", display_order = 3L, p_hat = 0.5, decision = 0.5, surprise = 2.0,
    contested = TRUE, cont_desc = "Contested Mark", cont_surprise = 1.5,
    ground_surprise = 0.5, def_win = FALSE, winner_pid = "p1")
  np <- suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, credit = "difficulty", difficulty_terms = terms,
    reconcile = FALSE, spread = "tog", receiver_share = 0.3, defensive_share = 0.3,
    ball_winner_share = 1, blame_share = 0.3, offence_pool_share = 0.1))
  m2 <- np[match_id == "M2"]
  p1 <- m2[player_id == "p1"]; p2 <- m2[player_id == "p2"]
  # p2 keeps 0.9 * decision; p1 gets 0.9 * (1.5 + 0.5) as winner and receiver;
  # the Home pool takes 0.1 * 2.5.
  expect_equal(p2$np_direct, 0.9 * 0.5, tolerance = 1e-9)
  # p1's other rows: row 1 Kick (4.0, unscored turnover, face value) and row 4
  # Handball (-3.0, terminal)
  expect_equal(p1$np_direct, 4.0 - 3.0 + 0.9 * 2.0, tolerance = 1e-9)
  expect_equal(p1$np_team, 0.25 * 90 / 170, tolerance = 1e-9)
  expect_equal(p2$np_team, 0.25 * 80 / 170, tolerance = 1e-9)
  expect_true(all(m2$np_contest_won == 0))
  expect_equal(sum(np$net_points_hm), unname(sum(NP_FIXTURE_LEDGER_HM)), tolerance = 1e-10)
})

# ---- routing by act and the context spread (D11, D12) -------------------------
test_that("under difficulty the ball-winner's share follows what he did", {
  f <- np_fixture()
  # M1 row 3: p1 turns it over to p3, whose next act is an Uncontested Mark
  # (0.80 by act) -- the flat rule would pay ball_winner_share.
  np <- suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, credit = "difficulty",
    difficulty_terms = np_terms_fixture(), reconcile = FALSE, spread = "tog",
    ball_winner_share = 0.6, blame_share = 0.3, offence_pool_share = 0))
  p3 <- np[match_id == "M1" & player_id == "p3"]
  # ceded on row 3 = 0.7 * 3.5 = 2.45; an intercept mark takes 80% of it
  expect_equal(p3$np_defensive_won, -0.8 * 2.45, tolerance = 1e-9)
  expect_equal(sum(np$net_points_hm), unname(sum(NP_FIXTURE_LEDGER_HM)), tolerance = 1e-10)
})

test_that("the context spread conserves and honours an observed pairing", {
  f <- np_fixture()
  # Away FC in M1 is p3 (FB, 100% TOG, 3 tackles ...) and p4 (WL, 70%).
  # A pairing says p4 was the one contesting p1's kicks.
  pairs <- data.table::data.table(match_id = "M1", att = "p1", def = "p4", n = 3L)
  base <- suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, reconcile = FALSE, spread = "context",
    ball_winner_share = 0, defensive_share = 1))
  paired <- suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, reconcile = FALSE, spread = "context",
    ball_winner_share = 0, defensive_share = 1, contest_pairs = pairs))
  for (np in list(base, paired)) {
    expect_equal(sum(np$net_points_hm), unname(sum(NP_FIXTURE_LEDGER_HM)), tolerance = 1e-10)
  }
  # p1's turnovers in M1 pool to Away FC; with the pairing, p4's share of
  # those pools rises and p3's falls (compared in size: away players read the
  # pool in their own frame), and the team sum is unchanged
  b <- base[match_id == "M1"]; q <- paired[match_id == "M1"]
  expect_gt(abs(q[player_id == "p4"]$np_defensive), abs(b[player_id == "p4"]$np_defensive))
  expect_lt(abs(q[player_id == "p3"]$np_defensive), abs(b[player_id == "p3"]$np_defensive))
  expect_equal(q[team == "Away FC", sum(np_defensive)], b[team == "Away FC", sum(np_defensive)],
               tolerance = 1e-10)
  # And the exact weights, from the constants, so a mislabelled component would
  # fail (review, 2026-09-06). The only Away pool in M1 is p1's row-3 turnover
  # (3.0, all of it pooled). p3 is FB (p1 is FF, so p3 is the mirror), TOG 100,
  # defensive acts 3+7+2+1+1 = 14; p4 is WL, TOG 70, acts 4+8+3+1+1 = 17.
  cw <- NP_CONTEXT_WEIGHTS
  w3 <- cw[["acts"]] * 14 / 31 + cw[["mirror"]] * 1 + cw[["tog"]] * 100 / 170
  w4 <- cw[["acts"]] * 17 / 31 + cw[["mirror"]] * 0 + cw[["tog"]] * 70 / 170
  expect_equal(b[player_id == "p4"]$np_defensive, -3.0 * w4 / (w3 + w4), tolerance = 1e-9)
  expect_equal(b[player_id == "p3"]$np_defensive, -3.0 * w3 / (w3 + w4), tolerance = 1e-9)
  w4p <- w4 + cw[["pair"]] * 1
  expect_equal(q[player_id == "p4"]$np_defensive, -3.0 * w4p / (w3 + w4p), tolerance = 1e-9)
  # a pairing table with a repeated key is summed, not truncated to its last
  # row: p4 seen 2 + 1 times and p3 once must equal p4 3, p3 1 (pair shares
  # 0.75 / 0.25), where truncation would give 1 / 1 (0.5 / 0.5)
  dup <- data.table::data.table(match_id = "M1", att = "p1", def = c("p4", "p4", "p3"), n = c(2L, 1L, 1L))
  agg <- data.table::data.table(match_id = "M1", att = "p1", def = c("p4", "p3"), n = c(3L, 1L))
  run <- function(pr) suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, reconcile = FALSE, spread = "context",
    ball_winner_share = 0, defensive_share = 1, contest_pairs = pr))[match_id == "M1"]
  expect_equal(run(dup)[player_id == "p4"]$np_defensive, run(agg)[player_id == "p4"]$np_defensive,
               tolerance = 1e-10)
  w4d <- w4 + cw[["pair"]] * 0.75; w3d <- w3 + cw[["pair"]] * 0.25
  expect_equal(run(dup)[player_id == "p4"]$np_defensive, -3.0 * w4d / (w3d + w4d), tolerance = 1e-9)
})

# ---- the opposition is the other roster, never the resolution row -------------
test_that("a contest the defence won but the attack regathered pays the opposition", {
  f <- np_fixture()
  # M1 row 1: Kick by Home p1, retained by p2 (delta 1.0). Terms say the
  # defence (p3) spoiled it and Home regathered: decision 0.3, contest -0.5,
  # ground 1.2. No chains are supplied, so the ledger's resolve_team is NA and
  # the opposition must be derived from the roster.
  terms <- data.table::data.table(
    match_id = "M1", display_order = 1L, p_hat = 0.4, decision = 0.3, surprise = 0.7,
    contested = TRUE, cont_desc = "Spoil", cont_surprise = -0.5, ground_surprise = 1.2,
    def_win = TRUE, winner_pid = "p3")
  np <- suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, credit = "difficulty", difficulty_terms = terms,
    reconcile = FALSE, spread = "tog", blame_share = 0.3, offence_pool_share = 0.1))
  expect_false(anyNA(np$team))
  expect_equal(nrow(np[, .N, by = .(match_id, player_id)][N > 1]), 0)
  p3 <- np[match_id == "M1" & player_id == "p3"]
  expect_equal(p3$team, "Away FC")
  # spoiler takes half of the ceded 0.7 * -0.5 = -0.35 (home frame), own frame +
  expect_equal(p3$np_contest_won, 0.5 * 0.35, tolerance = 1e-9)
  # p2 receives 0.9 * 1.2 as the regatherer
  expect_equal(np[match_id == "M1" & player_id == "p2"]$np_direct, -1.4 + 0.9 * 1.2, tolerance = 1e-9)
  expect_equal(sum(np$net_points_hm), unname(sum(NP_FIXTURE_LEDGER_HM)), tolerance = 1e-10)
  # a winner who is not on the opposition's roster: share to the pool, no
  # phantom row, total unchanged
  terms[, winner_pid := "pZ"]
  np2 <- suppressWarnings(suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, credit = "difficulty", difficulty_terms = terms,
    reconcile = FALSE, spread = "tog", blame_share = 0.3, offence_pool_share = 0.1)))
  expect_false("pZ" %in% np2$player_id)
  expect_true(all(np2$np_contest_won == 0))
  expect_equal(np2[match_id == "M1" & team == "Away FC", sum(np_defensive)],
               np[match_id == "M1" & team == "Away FC", sum(np_defensive + np_contest_won)],
               tolerance = 1e-10)
  expect_equal(sum(np2$net_points_hm), unname(sum(NP_FIXTURE_LEDGER_HM)), tolerance = 1e-10)
})

# ---- the payment table rebuilds the ledger ------------------------------------
test_that("return_payments gives one row per act and recipient that sums to the ledger", {
  f <- np_fixture()
  terms <- np_terms_fixture()
  terms[display_order == 3, `:=`(contested = TRUE, cont_desc = "Spoil",
                                 cont_surprise = -1.5, ground_surprise = 5.0,
                                 def_win = TRUE, winner_pid = "p3")]
  np <- suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, credit = "difficulty", difficulty_terms = terms,
    reconcile = FALSE, spread = "tog", return_payments = TRUE))
  pay_all <- attr(np, "np_payments")
  expect_true(data.table::is.data.table(pay_all))
  # the ledger's own payments; the `doubled` rows are the blame side's second
  # allocation (NP_BLAME_POOL) and are tested separately below
  pay <- pay_all[doubled == FALSE]
  expect_setequal(unique(pay$role), c("actor", "receiver", "contest_winner", "ball_winner",
                                      "attack_pool", "defence_pool"))
  # the table is the ledger, re-expressed
  expect_equal(sum(pay$hm), unname(sum(NP_FIXTURE_LEDGER_HM)), tolerance = 1e-10)
  # and it names the spoiler on row 3 at his share
  r3 <- pay[match_id == "M1" & display_order == 3]
  expect_equal(r3[role == "contest_winner"]$player_id, "p3")
  expect_equal(r3[role == "contest_winner"]$team, "Away FC")
  expect_equal(r3[role == "contest_winner"]$hm, 0.7 * -1.5 * 0.5, tolerance = 1e-9)
  # per row, named payments + pools = the row's value
  led <- suppressMessages(torp:::.np_build_ledger(f$pbp))
  chk <- merge(pay[, .(paid = sum(hm)), by = .(match_id, display_order)],
               led[, .(match_id, display_order, hm)], by = c("match_id", "display_order"))
  expect_equal(chk$paid, chk$hm, tolerance = 1e-9)
})

# ---- stoppages: baseline, repricing, rucks (D15) -------------------------------
np_stoppage_fixture <- function() {
  f <- np_fixture()
  pbp <- data.table::copy(f$pbp)
  pbp[, display_order := display_order * 10L]
  # M2 between row 20 (Handball, Away p3, -1.0) and row 30 (Kick, Home p2, 2.5):
  # a ball-up whose state is filled from the eventual winner (home), then a
  # Gather From Hitout by Home p2 -- the ruck (p1 has the hitouts) tapped it.
  stop <- data.table::data.table(
    match_id = "M2", display_order = 25L, description = "Ball Up Call",
    team = NA_character_, home_away = NA_character_, player_id = NA_character_,
    delta_epv = 0.6, home_points = 0L, away_points = 0L, home = 1L, x = 10, exp_pts = 0.4)
  # the first possession becomes a Gather From Hitout (was a Kick) with the
  # same value, so the ledger total moves only by the stoppage row itself
  pbp[match_id == "M2" & display_order == 30L, description := "Gather From Hitout"]
  # M1's deliberately absurd +99 centre bounce is a stoppage too; it belongs to
  # the exclusion test, not to this one
  pbp <- pbp[!(match_id == "M1" & display_order == 60L)]
  pbp <- data.table::rbindlist(list(pbp, stop), use.names = TRUE)
  data.table::setorder(pbp, match_id, display_order)
  list(pbp = pbp, stats = f$stats, results = f$results)
}

test_that("stoppage rows are excluded by default and allocated on request", {
  f <- np_stoppage_fixture()
  # baseline injected: this ball-up is worth 0.1 to the home side at neutral
  bl <- data.table::data.table(description = "Ball Up Call", band = 0, baseline = 0.1, n = 1L)
  ex <- suppressMessages(build_net_points(f$pbp, f$stats, f$results, reconcile = FALSE))
  expect_true(all(ex$np_stoppage == 0))
  # np_stoppage_fixture() multiplies every display_order by 10 (row 1 -> 10,
  # row 3 -> 30), so np_terms_fixture()'s own display_order = c(1, 3) never
  # matched here -- found by the empty-subject guard (torp#202) added
  # 2026-09-09, which is exactly what it exists to catch. This test's own
  # assertions never depended on M1's disposals actually being difficulty-
  # split (817-829 are all M2 stoppage credit, or a difference between two
  # consistently-built frames that cancels either way), so the fixture bug was
  # harmless to what was being checked -- but it means credit = "difficulty"
  # had silently been running the flat rule here the whole time. Scaling the
  # terms to match is the real fix, not loosening the guard.
  terms <- data.table::copy(np_terms_fixture())
  terms[, display_order := display_order * 10L]
  # the same difficulty build with and without the stoppage, so pool sums can
  # be compared net of the turnover pools that exist either way
  ex_d <- suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, credit = "difficulty", difficulty_terms = terms,
    reconcile = FALSE, spread = "tog", offence_pool_share = 0))
  al <- suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, credit = "difficulty", difficulty_terms = terms,
    reconcile = FALSE, spread = "tog", offence_pool_share = 0, stoppages = "allocate",
    stoppage_baseline = bl, stoppage_loser_share = 0.5))
  # the ledger now carries the stoppage row's raw value, and only that: the
  # repricing below is a transfer between two rows of the same match and can
  # never move a total, so this line says nothing about shares or direction
  # (those are asserted row by row further down)
  expect_equal(sum(al$net_points_hm) - sum(ex$net_points_hm), 0.6, tolerance = 1e-10)
  # repricing: adj = baseline - exp_pts * sgn = 0.1 - 0.4 = -0.3. The row before
  # (Away p3's handball, delta -1.0, so +1.0 in the home frame) is paid +adj =
  # 0.7; the stoppage swing is 0.6 - adj = 0.9: the home side won the ball at
  # 0.9 above neutral.
  led <- suppressMessages(torp:::.np_build_ledger(f$pbp, stoppages = "allocate",
                                                  stoppage_baseline = bl))
  expect_equal(led[match_id == "M2" & display_order == 20L]$hm, 0.7, tolerance = 1e-10)
  expect_equal(led[match_id == "M2" & display_order == 25L]$hm, 0.9, tolerance = 1e-10)
  expect_true(led[match_id == "M2" & display_order == 25L]$is_stoppage)
  # split: winner half 0.45 (hitout: ruck 0.5 / player 0.3 / pool 0.2), loser
  # half 0.45 (rucks 0.5 by contests lost, pool 0.5). Home rucks: p1 has the
  # hitouts_to_advantage (2), p2 none. Away rucks by ruck_contests - hitouts:
  # p3 (6 - 3 = 3), p4 (0).
  m2 <- al[match_id == "M2"]
  expect_equal(m2[player_id == "p1"]$np_stoppage, 0.45 * 0.5, tolerance = 1e-9)   # ruck credit
  expect_equal(m2[player_id == "p2"]$np_stoppage, 0.45 * 0.3, tolerance = 1e-9)   # gatherer
  # p3 is away: the losing ruck wears 0.45 * 0.5 in the home frame = -0.225 own
  expect_equal(m2[player_id == "p3"]$np_stoppage, -0.45 * 0.5, tolerance = 1e-9)
  # p4 has no act in M2 and no stoppage payment, so no row at all
  expect_equal(nrow(m2[player_id == "p4"]), 0)
  # pools, net of the turnover pools both builds share: home 0.45 * 0.2 = 0.09,
  # away 0.45 * 0.5 = 0.225 (home frame, so negative in Away's own frame)
  e2 <- ex_d[match_id == "M2"]
  expect_equal(m2[team == "Home FC", sum(np_defensive)] - e2[team == "Home FC", sum(np_defensive)],
               0.09, tolerance = 1e-9)
  expect_equal(m2[team == "Away FC", sum(np_defensive)] - e2[team == "Away FC", sum(np_defensive)],
               -0.225, tolerance = 1e-9)
  # and the payment table rebuilds the ledger, stoppage rows included
  al2 <- suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, credit = "difficulty", difficulty_terms = terms,
    reconcile = FALSE, spread = "tog", offence_pool_share = 0, stoppages = "allocate",
    stoppage_baseline = bl, return_payments = TRUE))
  pay <- attr(al2, "np_payments")[doubled == FALSE]
  expect_equal(sum(pay$hm), sum(al2$net_points_hm), tolerance = 1e-9)
  expect_setequal(pay[display_order == 25L]$role, c("stoppage_ruck", "stoppage_player", "stoppage_pool"))
})

test_that("a supplied stoppage baseline is priced on, never refitted, and handed back (torp#250)", {
  f <- np_stoppage_fixture()
  bl <- data.table::data.table(description = "Ball Up Call", band = 0, baseline = 0.1, n = 1L)
  testthat::local_mocked_bindings(
    .np_stoppage_baseline = function(...) stop("refitted the stoppage baseline"),
    .package = "torp")
  led <- suppressMessages(torp:::.np_build_ledger(f$pbp, stoppages = "allocate",
                                                  stoppage_baseline = bl))
  expect_equal(attr(led, "np_stoppage_baseline"), bl)
  terms <- data.table::copy(np_terms_fixture())
  terms[, display_order := display_order * 10L]
  args <- list(f$pbp, f$stats, f$results, credit = "difficulty", difficulty_terms = terms,
               reconcile = FALSE, spread = "tog", stoppages = "allocate", stoppage_baseline = bl)
  with_fit <- suppressMessages(do.call(build_net_points, c(args, return_fit = TRUE)))
  plain <- suppressMessages(do.call(build_net_points, args))
  fit <- attr(with_fit, "np_fit")
  expect_equal(fit$stoppage_baseline, bl)
  # precomputed terms fit nothing, so there are no models to hand back
  expect_null(fit$disposal_models)
  expect_null(attr(plain, "np_fit"))
  # asking for the fit changes nothing else
  attr(with_fit, "np_fit") <- NULL
  expect_equal(with_fit, plain)
})

# ---- Pete's four rules, 2026-09-09 ---------------------------------------------
test_that("R1: the conceding side gets a blame pool equal to what the row ceded, marked doubled", {
  f <- np_fixture()
  np <- suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, credit = "difficulty", difficulty_terms = np_terms_fixture(),
    reconcile = FALSE, spread = "tog", blame_share = 0.3, offence_pool_share = 0.1,
    return_payments = TRUE))
  pay <- attr(np, "np_payments")
  bl <- pay[role == "blame_pool"]
  expect_true(all(bl$doubled))
  expect_true(all(is.na(bl$player_id)))
  # M1 row 3: p1's kick turned over, cedes 0.7 * 3.5 = 2.45 to Away; the blame
  # pool books the same 2.45 against Home (home frame, so the same sign)
  r3 <- bl[match_id == "M1" & display_order == 3]
  expect_equal(r3$team, "Home FC")
  expect_equal(r3$hm, 0.7 * 3.5, tolerance = 1e-9)
  # every ceded amount is mirrored once, and the doubled rows never touch the ledger sum
  led <- suppressMessages(torp:::.np_build_ledger(f$pbp))
  expect_equal(sum(pay[doubled == FALSE]$hm), sum(led$hm), tolerance = 1e-9)
  ceded <- pay[doubled == FALSE & role %in% c("ball_winner", "defence_pool", "contest_winner") &
                 !(role == "contest_winner" & team == "Home FC" & display_order == 1),
               .(v = sum(hm)), by = .(match_id, display_order)]
  mirrored <- pay[doubled == TRUE, .(m = sum(hm)), by = .(match_id, display_order)]
  chk <- merge(ceded, mirrored, by = c("match_id", "display_order"))
  expect_equal(chk$m, chk$v, tolerance = 1e-9)
  # under the team-margin convention the blame pool takes the side's shortfall:
  # the conceding actor is no longer rescaled to the whole row
  tm <- suppressMessages(torp:::.np_team_margin(np, f$pbp, f$stats, f$results))
  parts <- attr(tm, "np_team_margin_parts")
  expect_equal(sum(tm[match_id == "M1" & team == "Home FC"]$net_points), 20, tolerance = 1e-9)
  expect_equal(sum(tm[match_id == "M1" & team == "Away FC"]$net_points), -20, tolerance = 1e-9)
  # the final-value payments + pool share + reconciliation rebuild each
  # player's net_points exactly -- the identity the play-type page relies on
  paid <- data.table::as.data.table(attr(tm, "np_team_margin_payments"))
  expect_gt(nrow(paid), 0)
  rebuilt <- merge(paid[, .(named = sum(paid)), by = .(match_id, player_id)],
                   data.table::as.data.table(parts)[, .(match_id, player_id, share, recon)],
                   by = c("match_id", "player_id"), all = TRUE)
  rebuilt[is.na(named), named := 0]
  rebuilt <- merge(rebuilt, tm[, .(match_id, player_id, net_points)],
                   by = c("match_id", "player_id"))
  expect_gt(nrow(rebuilt), 0)
  expect_equal(rebuilt$named + rebuilt$share + rebuilt$recon, rebuilt$net_points,
               tolerance = 1e-9)
  # the published play-type breakdown is that identity, labelled: every
  # player-match's categories add up to its net_points
  bd <- torp:::.np_breakdown(tm, f$pbp)
  expect_setequal(names(bd), c("match_id", "player_id", "category", "value"))
  expect_true("Team pool share" %in% bd$category)
  bsum <- merge(bd[, .(b = sum(value)), by = .(match_id, player_id)],
                tm[, .(match_id = as.character(match_id), player_id = as.character(player_id), net_points)],
                by = c("match_id", "player_id"))
  expect_equal(bsum$b, bsum$net_points, tolerance = 1e-9)
  # and a payment that goes missing is caught, not published
  broken <- data.table::copy(tm)
  data.table::setattr(broken, "np_team_margin_payments", paid[-which.max(abs(paid))])
  data.table::setattr(broken, "np_team_margin_parts", parts)
  expect_error(torp:::.np_breakdown(broken, f$pbp), "do not add up")
  # and the per-row pools are the same money as the shared-out pool: per team,
  # named payments + row pools = named + pool shares
  prows <- data.table::as.data.table(attr(tm, "np_team_margin_pool_rows"))
  expect_gt(nrow(prows), 0)
  lhs <- merge(paid[, .(a = sum(paid)), by = .(match_id, team)],
               prows[, .(b = sum(pool)), by = .(match_id, team)],
               by = c("match_id", "team"), all = TRUE)
  lhs[is.na(a), a := 0][is.na(b), b := 0]
  rhs <- data.table::as.data.table(parts)[, .(r = sum(named) + sum(share)), by = .(match_id, team)]
  chk2 <- merge(lhs, rhs, by = c("match_id", "team"))
  expect_equal(nrow(chk2), nrow(rhs))
  expect_equal(chk2$a + chk2$b, chk2$r, tolerance = 1e-9)

  # book_conceding: every row is booked to BOTH teams, the margins still hold,
  # and while the pool is split by time on ground alone (NP_POOL_DACTS_SHARE =
  # 0) leaving it off changes no number
  testthat::local_mocked_bindings(NP_POOL_DACTS_SHARE = 0, .package = "torp")
  base <- suppressMessages(torp:::.np_team_margin(np, f$pbp, f$stats, f$results, book_conceding = TRUE))
  off <- suppressMessages(torp:::.np_team_margin(np, f$pbp, f$stats, f$results, book_conceding = FALSE))
  expect_equal(off$net_points, base$net_points, tolerance = 1e-9)
  on <- suppressMessages(torp:::.np_team_margin(np, f$pbp, f$stats, f$results, book_conceding = TRUE))
  expect_equal(sum(on[match_id == "M1" & team == "Home FC"]$net_points), 20, tolerance = 1e-9)
  expect_equal(sum(on[match_id == "M1" & team == "Away FC"]$net_points), -20, tolerance = 1e-9)
  booked <- rbind(
    data.table::as.data.table(attr(on, "np_team_margin_payments"))[, .(match_id, display_order, team)],
    data.table::as.data.table(attr(on, "np_team_margin_pool_rows"))[, .(match_id, display_order, team)])
  sides <- unique(booked)[, .N, by = .(match_id, display_order)]
  expect_gt(nrow(sides), 0)
  expect_true(all(sides$N == 2))
  # pool credit by defensive acts. Team totals hold for any k by construction,
  # so they cannot catch a split that goes the WRONG way; the per-player check
  # below can. Moving k from 0 to 1 must move each player's pool share by
  # exactly pool_d * (his share of his side's defensive acts - his share of its
  # time on ground), pool_d being his side's credit on rows where the OTHER
  # side had the ball.
  k0 <- suppressMessages(torp:::.np_team_margin(np, f$pbp, f$stats, f$results, dacts_share = 0))
  k1 <- suppressMessages(torp:::.np_team_margin(np, f$pbp, f$stats, f$results, dacts_share = 1))
  for (x in list(k0, k1)) {
    expect_equal(sum(x[match_id == "M1" & team == "Home FC"]$net_points), 20, tolerance = 1e-9)
    expect_equal(sum(x[match_id == "M1" & team == "Away FC"]$net_points), -20, tolerance = 1e-9)
  }
  pr1 <- data.table::as.data.table(attr(k1, "np_team_margin_pool_rows"))
  act <- unique(data.table::as.data.table(f$pbp)[!is.na(team),
                  .(match_id = as.character(match_id), display_order, acting = team)])
  pr1 <- merge(pr1, act, by = c("match_id", "display_order"), all.x = TRUE)
  pd <- pr1[, .(pool_d = sum(pool[!is.na(acting) & team != acting & pool > 0])), by = .(match_id, team)]
  expect_true(any(pd$pool_d > 0))           # the fixture must exercise the split
  st <- data.table::as.data.table(f$stats)[, .(
    match_id = as.character(match_id), player_id = as.character(player_id),
    tog = pmax(time_on_ground_percentage, 1) / 100,
    dacts = tackles + intercepts + one_percenters)]
  st <- merge(st, unique(data.table::as.data.table(k1)[, .(match_id = as.character(match_id),
                                                         player_id = as.character(player_id), team)]),
              by = c("match_id", "player_id"))
  st <- merge(st, pd, by = c("match_id", "team"), all.x = TRUE)[is.na(pool_d), pool_d := 0]
  st[, want := pool_d * (dacts / sum(dacts) - tog / sum(tog)), by = .(match_id, team)]
  s0 <- data.table::as.data.table(attr(k0, "np_team_margin_parts"))[, .(match_id, player_id, s0 = share)]
  s1 <- data.table::as.data.table(attr(k1, "np_team_margin_parts"))[, .(match_id, player_id, s1 = share)]
  got <- merge(merge(s0, s1, by = c("match_id", "player_id")), st, by = c("match_id", "player_id"))
  expect_gt(nrow(got), 0)
  expect_equal(got$s1 - got$s0, got$want, tolerance = 1e-9)
  # (Whether the reconciliation SHRINKS is an empirical question about real
  # matches, where conceded rows add up to roughly the opponent's score -- it is
  # measured in data-raw/04-analysis/np_book_conceding_ab.R, not asserted here.)
  # off: no doubled rows at all
  testthat::local_mocked_bindings(NP_BLAME_POOL = FALSE, .package = "torp")
  np0 <- suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, credit = "difficulty", difficulty_terms = np_terms_fixture(),
    reconcile = FALSE, spread = "tog", return_payments = TRUE))
  expect_equal(sum(attr(np0, "np_payments")$doubled), 0)
})

test_that("R2: a player tackled after a teammate's pass sends half his blame pool back to the passer", {
  # Home p1 handballs to p2, p2 loses it on the receive to Away p3
  pbp <- data.table::data.table(
    match_id = "M9", display_order = 1:4,
    description = c("Handball", "Handball Received", "Kick", "Kick"),
    team = c("Home FC", "Home FC", "Away FC", "Away FC"),
    home_away = c("Home", "Home", "Away", "Away"),
    player_id = c("p1", "p2", "p3", "p3"),
    delta_epv = c(0.5, -2.0, 1.0, 0.5),
    home_points = 0L, away_points = 0L, home = c(1L, 1L, 0L, 0L), x = 0, exp_pts = 0)
  f <- np_fixture()
  stats <- f$stats[match_id == "M1"][, match_id := "M9"]
  res <- data.table::data.table(match_id = "M9", home_team_name = "Home FC", away_team_name = "Away FC",
                                home_score = 10, away_score = 12)
  terms <- data.table::data.table(match_id = "M9", display_order = 1L, p_hat = 0.1,
                                  decision = 0.1, surprise = 0.4)
  np <- suppressMessages(build_net_points(
    pbp, stats, res, credit = "difficulty", difficulty_terms = terms,
    reconcile = FALSE, spread = "tog", defensive_share = 0.3, return_payments = TRUE))
  pay <- attr(np, "np_payments")
  # row 2 is a non-disposal turnover under the flat rule: cedes 0.3 * -2.0 = -0.6
  r2 <- pay[match_id == "M9" & display_order == 2]
  pb <- r2[role == "pressure_back"]
  expect_equal(nrow(pb), 1)
  expect_equal(pb$player_id, "p1")
  expect_equal(pb$team, "Home FC")
  expect_equal(pb$hm, 0.5 * -0.6, tolerance = 1e-9)
  expect_equal(r2[role == "blame_pool"]$hm, 0.5 * -0.6, tolerance = 1e-9)
  # the passer's pressure-back is NAMED under the team-margin convention, so it
  # lands on him, not on the pool
  tm <- suppressMessages(torp:::.np_team_margin(np, pbp, stats, res))
  parts <- data.table::as.data.table(attr(tm, "np_team_margin_parts"))
  expect_lt(parts[player_id == "p1"]$named, 0.1 + 0.9 * 0.4 * 0.5 + 1e-9)
  # a disposal turnover gets no pressure-back: row 3 is a kick
  expect_equal(nrow(pay[display_order == 3 & role == "pressure_back"]), 0)
})

test_that("R3: a quarter's last act goes to the possessing side's pool, and the rule says so when it cannot fire", {
  f <- np_fixture()
  pbp <- data.table::copy(f$pbp)
  # M1: rows 1-5 are Q1, the centre bounce at row 6 opens Q2. Row 5 (Kick, Away
  # p3, -1.5) is Q1's last act: with period known it is terminal at the siren.
  pbp[, period := data.table::fifelse(match_id == "M1" & display_order >= 6, 2L, 1L)]
  np <- suppressMessages(build_net_points(
    pbp, f$stats, f$results, credit = "difficulty", difficulty_terms = np_terms_fixture(),
    reconcile = FALSE, spread = "tog", offence_pool_share = 0.1, return_payments = TRUE))
  pay <- attr(np, "np_payments")
  r5 <- pay[match_id == "M1" & display_order == 5]
  expect_equal(nrow(r5[role == "actor"]), 0)
  expect_equal(r5[role == "attack_pool"]$team, "Away FC")
  # the row's full value (home frame: -(-1.5) = +1.5) goes to the pool
  expect_equal(r5[role == "attack_pool"]$hm, 1.5, tolerance = 1e-9)
  # the last row of the MATCH (M1 row 8, M2 row 4) is a siren too
  expect_equal(nrow(pay[match_id == "M2" & display_order == 4 & role == "actor"]), 0)
  # totals are untouched: it is a transfer within the side
  expect_equal(sum(np$net_points_hm), unname(sum(NP_FIXTURE_LEDGER_HM)), tolerance = 1e-10)
  # without period the rule cannot fire and the ledger says so
  expect_message(torp:::.np_build_ledger(f$pbp), "period")
  led <- suppressMessages(torp:::.np_build_ledger(f$pbp))
  expect_false(any(led$last_in_period))
  # off: the actor keeps it
  testthat::local_mocked_bindings(NP_SIREN_TO_POOL = FALSE, .package = "torp")
  np0 <- suppressMessages(build_net_points(
    pbp, f$stats, f$results, credit = "difficulty", difficulty_terms = np_terms_fixture(),
    reconcile = FALSE, spread = "tog", offence_pool_share = 0.1, return_payments = TRUE))
  expect_equal(attr(np0, "np_payments")[match_id == "M1" & display_order == 5 & role == "actor"]$hm,
               1.5, tolerance = 1e-9)
})

test_that("R4: an uncontested reception splits its surprise by the flat share, a contested one by p", {
  f <- np_fixture()
  # row 1: Kick by Home p1 retained by p2, decision 0.3, surprise 0.7, p 0.4,
  # offence pool 0.1. Flat share 0.5: p1 keeps 0.9 * (0.3 + 0.35) = 0.585,
  # p2 receives 0.9 * 0.35 = 0.315 (D6 would give 0.522 / 0.378).
  np <- suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, credit = "difficulty", difficulty_terms = np_terms_fixture(),
    reconcile = FALSE, spread = "tog", blame_share = 0.3, offence_pool_share = 0.1,
    return_payments = TRUE))
  r1 <- attr(np, "np_payments")[match_id == "M1" & display_order == 1]
  expect_equal(r1[role == "actor"]$hm, 0.9 * (0.3 + 0.5 * 0.7), tolerance = 1e-9)
  expect_equal(r1[role == "receiver"]$hm, 0.9 * 0.5 * 0.7, tolerance = 1e-9)
  # a contested row is untouched by the flat share
  terms <- np_terms_fixture()
  terms[display_order == 1, `:=`(contested = TRUE, cont_desc = "Contested Mark",
                                 cont_surprise = 0.2, ground_surprise = 0.5,
                                 def_win = FALSE, winner_pid = "p2")]
  npc <- suppressMessages(build_net_points(
    f$pbp, f$stats, f$results, credit = "difficulty", difficulty_terms = terms,
    reconcile = FALSE, spread = "tog", blame_share = 0.3, offence_pool_share = 0.1,
    return_payments = TRUE))
  r1c <- attr(npc, "np_payments")[match_id == "M1" & display_order == 1]
  expect_equal(r1c[role == "actor"]$hm, 0.9 * 0.3, tolerance = 1e-9)
  expect_equal(r1c[role == "receiver"]$hm, 0.9 * 0.5, tolerance = 1e-9)
  expect_equal(sum(np$net_points_hm), unname(sum(NP_FIXTURE_LEDGER_HM)), tolerance = 1e-10)
})

test_that("allocating stoppages under the flat rule is refused", {
  f <- np_stoppage_fixture()
  expect_error(suppressMessages(build_net_points(f$pbp, f$stats, f$results, stoppages = "allocate")),
               "difficulty")
})

test_that("consecutive stoppages telescope, and a stoppage that opens a match keeps its swing", {
  f <- np_stoppage_fixture()
  pbp <- data.table::copy(f$pbp)
  # a second ball-up straight after the first (no possession between)
  second <- pbp[match_id == "M2" & display_order == 25L]
  second[, `:=`(display_order = 27L, delta_epv = 0.2, exp_pts = 0.3)]
  # and a centre bounce as the very first row of M1 (home wins it: +0.8)
  opener <- data.table::copy(second)[, `:=`(match_id = "M1", display_order = 5L,
                                            description = "Centre Bounce", delta_epv = 0.8,
                                            exp_pts = 0, x = 0)]
  pbp <- data.table::rbindlist(list(pbp, second, opener), use.names = TRUE)
  data.table::setorder(pbp, match_id, display_order)
  bl <- data.table::data.table(description = c("Ball Up Call", "Centre Bounce"),
                               band = 0, baseline = c(0.1, 0.05), n = 1L)
  led <- suppressMessages(torp:::.np_build_ledger(pbp, stoppages = "allocate", stoppage_baseline = bl))
  raw <- suppressMessages(torp:::.np_build_ledger(pbp, stoppages = "exclude"))
  m2 <- led[match_id == "M2"]
  # adj25 = 0.1 - 0.4 = -0.3; adj27 = 0.1 - 0.3 = -0.2. Row 20 takes +adj25,
  # row 25 takes -adj25 + adj27, row 27 takes -adj27: one payer and one
  # receiver per adj, and the three rows still sum to the raw 1.0 + 0.6 + 0.2.
  expect_equal(m2[display_order == 20L]$hm, 1.0 - 0.3, tolerance = 1e-10)
  expect_equal(m2[display_order == 25L]$hm, 0.6 + 0.3 - 0.2, tolerance = 1e-10)
  expect_equal(m2[display_order == 27L]$hm, 0.2 + 0.2, tolerance = 1e-10)
  expect_equal(m2[display_order %in% c(20L, 25L, 27L), sum(hm)], 1.8, tolerance = 1e-10)
  # the opener has no row before it, so it keeps its raw home-frame value and
  # nothing is paid to a row that does not exist
  expect_equal(led[match_id == "M1" & display_order == 5L]$hm, 0.8, tolerance = 1e-10)
  # and the match totals are exactly the excluded totals plus the raw stoppage values
  expect_equal(led[, sum(hm)], raw[, sum(hm)] + 0.6 + 0.2 + 0.8, tolerance = 1e-10)
})

# ---- the v4 engine's channel mapping ----------------------------------------
test_that("the v4 channels are own / won / pools and nothing else", {
  np <- data.table::data.table(
    player_id = c("a", "b"), match_id = "M",
    np_direct = c(5, -1), np_ceded = c(-2, 0.5), np_defensive_won = c(1, 0),
    np_contest_won = c(0.5, 0), np_stoppage = c(0, 2), np_defensive = c(0.3, 0.2),
    np_team = c(0.1, 0.1), np_residual = c(0.05, -0.05))
  np[, net_points := np_direct + np_ceded + np_defensive_won + np_contest_won + np_stoppage +
                     np_defensive + np_team + np_residual]
  ch <- torp:::.np_v4_channels(np)
  expect_equal(ch[player_id == "a"]$np_own, 3)          # 5 - 2: own acts net of what he ceded
  expect_equal(ch[player_id == "a"]$np_won, 1.5)        # turnover + contest won
  expect_equal(ch[player_id == "a"]$np_pool, 0.45)      # pools + residual
  expect_equal(ch[player_id == "b"]$np_won, 2)          # a ruck's stoppage credit is "won"
  expect_equal(ch$np_own + ch$np_won + ch$np_pool, ch$net_points, tolerance = 1e-12)
  # a frame whose parts do not add up is refused
  np[1, np_residual := 9]
  expect_error(torp:::.np_v4_channels(np), "do not sum")
})

# ---- NP_TURNOVER_ON_ALL_ACTS ------------------------------------------------
# The branch this pins moves 27.1 points a match and every published rating, and
# it shipped with nothing asserting it directly -- only downstream aggregate
# gates, which cannot say WHICH rows changed. A review called that out and it was
# right. The fixture is the exact shape the defect lived in: a non-disposal act
# that loses the ball, which used to pay 100% to the actor and credit the
# opponent who took it nothing.

np_ballwin_fixture <- function() {
  # Home wins it, loses it at a Loose Ball Get, Away kicks it away.
  pbp <- data.table::data.table(
    match_id = "M1",
    display_order = 1:4,
    description = c("Kick", "Loose Ball Get", "Kick", "Handball"),
    team = c("Home FC", "Home FC", "Away FC", "Away FC"),
    home_away = c("Home", "Home", "Away", "Away"),
    player_id = c("p1", "p2", "p3", "p4"),
    delta_epv = c(1.0, -4.0, 2.0, 1.0),
    home_points = 0L, away_points = 0L,
    home = c(1L, 1L, 0L, 0L),
    x = 0, exp_pts = 0
  )
  stats <- data.table::data.table(
    match_id = "M1", player_id = c("p1", "p2", "p3", "p4"),
    position = c("FF", "C", "FB", "WL"),
    time_on_ground_percentage = c(90, 80, 100, 70),
    hitouts_to_advantage = 0, ruck_contests = 0, hitouts = 0,
    tackles = 1, pressure_acts = 5, spoils = 0, intercepts = 1, one_percenters = 0
  )
  results <- data.table::data.table(
    match_id = "M1", home_team_name = "Home FC", away_team_name = "Away FC",
    home_score = 100, away_score = 80)
  list(pbp = pbp, stats = stats, results = results)
}

test_that("a non-disposal act that loses the ball is a turnover, not a free hit", {
  f <- np_ballwin_fixture()
  led <- torp:::.np_build_ledger(f$pbp, chains = NULL)
  # row 2 is the Loose Ball Get whose next act belongs to Away
  on <- withr::with_options(list(), {
    testthat::local_mocked_bindings(NP_TURNOVER_ON_ALL_ACTS = TRUE, .package = "torp")
    torp:::.np_credit_terms(led, credit = "flat", alpha = 0.3, phi = 0.3)
  })
  r <- on[display_order == 2 & match_id == "M1"]
  expect_equal(r$kind, "turnover")
  # the actor keeps 1 - phi, the opposition is ceded phi -- neither is zero
  expect_equal(r$own_hm, r$hm * 0.7, tolerance = 1e-9)
  expect_equal(r$cede_hm, r$hm * 0.3, tolerance = 1e-9)
  expect_true(abs(r$cede_hm) > 1e-9)
})

test_that("with the flag off the same row is an act and credits nobody", {
  # the regression guard: this is the behaviour that lost 27.1 points a match,
  # kept explicit so flipping the flag back is a visible change and not a quiet one
  f <- np_ballwin_fixture()
  led <- torp:::.np_build_ledger(f$pbp, chains = NULL)
  off <- {
    testthat::local_mocked_bindings(NP_TURNOVER_ON_ALL_ACTS = FALSE, .package = "torp")
    torp:::.np_credit_terms(led, credit = "flat", alpha = 0.3, phi = 0.3)
  }
  r <- off[display_order == 2 & match_id == "M1"]
  expect_equal(r$kind, "act")
  expect_equal(r$own_hm, r$hm, tolerance = 1e-9)
  expect_equal(r$cede_hm, 0, tolerance = 1e-9)
})

test_that("the flag never reclassifies a disposal or a chain-terminal row", {
  # fcase evaluates in order, so the new branch sits before the old catch-all.
  # It must intercept ONLY non-disposal rows whose next act is the opposition.
  f <- np_ballwin_fixture()
  led <- torp:::.np_build_ledger(f$pbp, chains = NULL)
  both <- lapply(c(TRUE, FALSE), function(flag) {
    testthat::local_mocked_bindings(NP_TURNOVER_ON_ALL_ACTS = flag, .package = "torp")
    torp:::.np_credit_terms(led, credit = "flat", alpha = 0.3, phi = 0.3)[
      , .(match_id, display_order, kind)]
  })
  d <- merge(both[[1]], both[[2]], by = c("match_id", "display_order"),
             suffixes = c("_on", "_off"))
  moved <- d[kind_on != kind_off]
  # exactly one row moves, and it is the non-disposal one
  expect_equal(nrow(moved), 1L)
  expect_equal(moved$display_order, 2L)
  expect_equal(moved$kind_off, "act")
  expect_equal(moved$kind_on, "turnover")
})

# ---- the team-sum convention ----------------------------------------------
# .np_team_margin() reallocates every row twice, as credit to the side that
# gained it and as blame to the side that conceded it, so each team totals its
# OWN margin instead of only the difference between the sides being pinned.
#
# NOTE the entry point. build_net_points() does NOT apply the convention;
# .np_engine_frame() does, after building payments. Writing these tests against
# build_net_points() first produced Home 10.35 and Away -9.65 -- which differ by
# exactly the 20-point margin, so every eyeball check passes. Only the per-team
# assertion can tell the two ledgers apart, which is the reason to have it.
#
# What these tests CANNOT see: whether the right players are credited. Same
# limitation as the rest of this file, and not fixable here.
np_conv <- function(f) {
  np <- suppressMessages(build_net_points(f$pbp, f$stats, f$results,
                                          return_payments = TRUE))
  suppressMessages(torp:::.np_team_margin(np, f$pbp, f$stats, f$results))
}
# M1 is 100-80, so +20 to the home side; M2 is 60-75, so -15.
np_conv_want <- data.table::data.table(
  match_id = c("M1", "M1", "M2", "M2"),
  home_away = c("Home", "Away", "Home", "Away"),
  want = c(20, -20, -15, 15))

test_that("each team sums to its own margin, not just the difference", {
  got <- merge(np_conv(np_fixture())[, .(v = sum(net_points)),
                                     by = .(match_id, home_away)],
               np_conv_want, by = c("match_id", "home_away"))
  expect_equal(nrow(got), 4L)
  expect_equal(got$v, got$want, tolerance = 1e-9)
})

test_that("the convention is what produces that, not the base ledger", {
  # if this ever stops holding, the test above has gone vacuous
  f <- np_fixture()
  base <- suppressMessages(build_net_points(f$pbp, f$stats, f$results))
  d <- base[match_id == "M1", .(v = sum(net_points)), by = home_away]
  h <- d[home_away == "Home"]$v; a <- d[home_away == "Away"]$v
  expect_equal(h - a, 20, tolerance = 1e-9)          # difference: already right
  expect_false(isTRUE(all.equal(h, 20, tolerance = 1e-6)))  # own margin: not yet
})

test_that("the identity holds under both named-share branches", {
  for (share in list(NA_real_, 0.5)) {
    testthat::local_mocked_bindings(NP_TEAM_MARGIN_NAMED_SHARE = share,
                                    .package = "torp")
    got <- merge(np_conv(np_fixture())[, .(v = sum(net_points)),
                                       by = .(match_id, home_away)],
                 np_conv_want, by = c("match_id", "home_away"))
    expect_equal(got$v, got$want, tolerance = 1e-9,
                 label = paste("named share", share))
  }
})

test_that("the identity holds under both pool weightings", {
  for (by in c("tog", "dacts")) {
    testthat::local_mocked_bindings(NP_TEAM_MARGIN_POOL_BY = by, .package = "torp")
    got <- merge(np_conv(np_fixture())[, .(v = sum(net_points)),
                                       by = .(match_id, home_away)],
                 np_conv_want, by = c("match_id", "home_away"))
    expect_equal(got$v, got$want, tolerance = 1e-9, label = paste("pool by", by))
  }
})

test_that("components still sum to the total after the convention", {
  cv <- np_conv(np_fixture())
  parts <- intersect(c("np_direct", "np_defensive_won", "np_contest_won",
                       "np_defensive", "np_ceded", "np_team", "np_stoppage",
                       "np_residual"), names(cv))
  expect_equal(rowSums(as.matrix(cv[, ..parts])), cv$net_points, tolerance = 1e-9)
})

test_that("the per-player split is exposed and adds up", {
  sp <- data.table::as.data.table(attr(np_conv(np_fixture()),
                                       "np_team_margin_parts"))
  expect_true(all(c("named", "share", "recon", "val") %in% names(sp)))
  # all three parts, not two and a total: the reconciliation is a real payment
  # and hiding it inside `val` makes a hand-traced number impossible to check
  expect_equal(sp$named + sp$share + sp$recon, sp$val, tolerance = 1e-9)
})

test_that("a missing payment table is an error, not a silent pass-through", {
  f <- np_fixture()
  np <- suppressMessages(build_net_points(f$pbp, f$stats, f$results))
  expect_error(torp:::.np_team_margin(np, f$pbp, f$stats, f$results),
               "payment table")
})

# Two different real-world causes put an NA into `out$tog`, and ONE guard
# there catches both (`.np_team_margin()`'s comment above that guard explains
# why an earlier, second guard upstream was removed: disabling each in
# isolation, on this fixture, showed the upstream one changed nothing --
# not the warning, not net_points, not even which internal column the value
# landed in -- for every pool-spread setting tried). Both scenarios below
# converge on that one guard's message, "no time on ground on record", which
# names both causes rather than picking one.

test_that("a player with a lineup row but no time-on-ground value doesn't take his team down", {
  # sum(tog) is a GROUP SCALAR in the reconciliation below, so an unguarded NA
  # here would make every value on his team NA, not just his own.
  f <- np_fixture()
  f$stats[match_id == "M1" & player_id == "p2",
          time_on_ground_percentage := NA_real_]
  expect_warning(cv <- np_conv(f), "no time on ground on record")
  expect_false(anyNA(cv$net_points))
  expect_equal(cv[match_id == "M1" & home_away == "Home", sum(net_points)], 20,
               tolerance = 1e-9)
})

test_that("a paid player absent from player_stats entirely does not take a team down", {
  # `out` is built with all = TRUE, so a named player with no player_stats row
  # at all still arrives here, with tog NA. This is the genuinely load-bearing
  # case: disabling the guard on it aborts with "a team total is 20 off its
  # own margin", confirmed by direct test, not by reading the code.
  f <- np_fixture()
  f$stats <- f$stats[!(match_id == "M1" & player_id == "p2")]
  expect_warning(cv <- np_conv(f), "no time on ground on record")
  expect_false(anyNA(cv$net_points))
  expect_equal(cv[match_id == "M1" & home_away == "Home", sum(net_points)], 20,
               tolerance = 1e-9)
})

# ---- the stoppage location comes from chains, in the home frame -------------
# Added 2026-09-09 after review: every symbol in the chains-location path
# shipped untested, because np_chains_fixture() carries no x/y/chain_team_id
# and so takes the `has_loc = FALSE` branch on every run. These fixtures carry
# the coordinates, which is the only way the sign flip below ever executes.
#
# The frame case is the one that matters. Chains x is in the CHAIN-OWNING
# team's attacking frame, so an away-owned chain has to have its sign flipped
# to read as home margin. On a home-owned chain the transform is the identity,
# which is exactly why a sign error there is invisible -- so both sides are
# asserted, with the same magnitude and opposite signs.
np_loc_fixture <- function(chain_team = c("H", "A"), x = 40, y = 5) {
  pbp <- data.table::data.table(
    match_id = "M1", display_order = 1:3,
    description = c("Kick", "Ball Up Call", "Handball"),
    team = c("Home FC", NA, "Away FC"),
    home_away = c("Home", NA, "Away"),
    team_id = c("H", NA, "A"),
    player_id = c("p1", NA, "p3"),
    delta_epv = c(1, 0.5, -1),
    home_points = 0L, away_points = 0L,
    home = c(1L, 1L, 0L),
    x = c(0, -70, 0),          # deliberately NOT the chains x, so we can tell
    exp_pts = c(0, 0.25, 0.75)
  )
  chains <- data.table::data.table(
    match_id = "M1", display_order = 1:3,
    description = c("Kick", "Ball Up Call", "Handball"),
    team_id = c("H", NA, "A"), player_id = c("p1", NA, "p3"),
    x = c(0, x, 0), y = c(0, y, 0),
    chain_team_id = chain_team[1], home_team_id = "H"
  )
  list(pbp = pbp, chains = chains)
}

test_that("chains gives the stoppage its own location, flipped to the home frame", {
  home_chain <- np_loc_fixture("H", x = 40, y = 5)
  away_chain <- np_loc_fixture("A", x = 40, y = 5)
  sh <- suppressMessages(torp:::.np_sequence(home_chain$pbp, home_chain$chains))
  sa <- suppressMessages(torp:::.np_sequence(away_chain$pbp, away_chain$chains))

  # same raw chains x, opposite home-frame sign purely because of who owns the chain
  expect_equal(sh[display_order == 2L]$chain_x_home, 40)
  expect_equal(sa[display_order == 2L]$chain_x_home, -40)
  # |y| needs no flip: it is the same number from either end
  expect_equal(sh[display_order == 2L]$chain_aby, 5)
  expect_equal(sa[display_order == 2L]$chain_aby, 5)
})

test_that("the chains location beats PBP's, which is the whole point of the change", {
  f <- np_loc_fixture("H", x = 40, y = 5)
  s <- suppressMessages(torp:::.np_sequence(f$pbp, f$chains))
  d <- data.table::as.data.table(s)[display_order == 2L]
  torp:::.np_stoppage_cells(d)
  # PBP says x = -70 (band -80); chains says +40 (band +40). Chains must win.
  expect_equal(d$x_home, 40)
  expect_equal(d$band, 40)
})

test_that("without chains the cell key falls back to PBP's x, and says the same thing twice", {
  f <- np_loc_fixture("H")
  d <- data.table::as.data.table(
    suppressMessages(torp:::.np_sequence(f$pbp, NULL)))[display_order == 2L]
  n_true <- torp:::.np_stoppage_cells(d)
  expect_equal(n_true, 0L)          # nothing was located from chains
  expect_equal(d$x_home, -70)       # PBP's own x, in the home frame
  expect_equal(d$band, -80)
})

test_that("the corridor bins bucket on |y|, and a missing y gets its own bin", {
  mk <- function(y) {
    f <- np_loc_fixture("H", x = 40, y = y)
    d <- data.table::as.data.table(
      suppressMessages(torp:::.np_sequence(f$pbp, f$chains)))[display_order == 2L]
    torp:::.np_stoppage_cells(d)
    d$yband
  }
  expect_equal(mk(5), 0)     # corridor
  expect_equal(mk(20), 15)   # middle
  expect_equal(mk(55), 30)   # boundary
  expect_equal(mk(-55), 30)  # sign of y must not matter
  expect_equal(mk(NA_real_), -1)  # sentinel, never folded in with the corridor
})

test_that("the win-rate range check warns at Pete's band and aborts outside it", {
  cell <- function(p) data.table::data.table(
    description = "Ball Up Call", band = 0, yband = 0, n = 500L, p_home = p)
  expect_silent(torp:::.np_check_stoppage_win_rate(cell(0.50)))
  expect_silent(torp:::.np_check_stoppage_win_rate(cell(c(0.46, 0.54))))
  expect_message(torp:::.np_check_stoppage_win_rate(cell(c(0.44, 0.56))),
                 "outside the expected")
  expect_error(torp:::.np_check_stoppage_win_rate(cell(c(0.30, 0.50))),
               "two-sided contest")
  expect_error(torp:::.np_check_stoppage_win_rate(cell(c(0.50, 0.70))),
               "two-sided contest")
})

test_that("a thin extreme cell cannot drag a healthy result into warn/abort (torp#225)", {
  # the actual fix's purpose: a live single-round sample throws in a few
  # coin-flip-sized cells (n = 1-3, seen in the issue) alongside real ones.
  # The thin cell here (p_home 0.90) would abort outright under the old,
  # unfiltered check; once it's below NP_STOPPAGE_WIN_MIN_N it's excluded from
  # the sense check, and the one well-populated, in-band cell leaves nothing
  # to warn or abort on.
  ok_and_thin <- data.table::data.table(
    description = "Ball Up Call", band = c(0, 20), yband = 0,
    n = c(1L, 500L), p_home = c(0.90, 0.50))
  expect_silent(torp:::.np_check_stoppage_win_rate(ok_and_thin))
})

test_that("a well-populated cell still trips the abort/warn band even alongside thin ones", {
  mixed <- data.table::data.table(
    description = "Ball Up Call", band = c(0, 20), yband = 0,
    n = c(1L, 500L), p_home = c(0.90, 0.70))
  expect_error(torp:::.np_check_stoppage_win_rate(mixed), "two-sided contest")
})

test_that("the check skips cleanly (not silently or with an error) when every cell is thin", {
  all_thin <- data.table::data.table(
    description = "Ball Up Call", band = 0, yband = 0, n = 1L, p_home = 0.90)
  expect_message(torp:::.np_check_stoppage_win_rate(all_thin), "check skipped")
})

# ---- an empty terms join must abort, not silently run as the flat rule -----
# torp#202, fixed 2026-09-09. If difficulty_terms matches NOTHING in the
# play-by-play (vintage mismatch, wrong season, a match_id format difference),
# `scored` was FALSE on every row, the row-identity check's `any(l$scored)`
# guard made it vacuously pass (gap set to 0), and the ledger silently ran
# entirely on the flat rule -- a caller who asked for credit = "difficulty"
# got credit = "flat" with only a routine-severity log line saying so.
#
# The guard is deliberately narrow: n_scored == 0 despite disposals existing,
# not a coverage percentage. This suite's own fixtures routinely supply terms
# for only a handful of a scenario's rows by design (see np_terms_fixture()
# above, and R2/R3 below) -- a coverage floor aborted those too, which would
# have been the wrong fix for the wrong shape of problem.

test_that("difficulty terms matching nothing abort instead of silently flattening", {
  f <- np_fixture()
  # a real terms table shape, but for a match_id that does not exist in f$pbp
  # at all -- the join finds zero rows, exactly the empty-subject case
  none <- data.table::data.table(
    match_id = c("ZZZZ_NOT_A_MATCH", "ZZZZ_NOT_A_MATCH"),
    display_order = c(1L, 3L),
    p_hat = c(0.4, 0.5), decision = c(0.3, -0.5), surprise = c(0.7, 3.5))
  expect_error(
    suppressMessages(build_net_points(f$pbp, f$stats, f$results, credit = "difficulty",
                                      difficulty_terms = none)),
    "None of")
})

test_that("difficulty terms matching even one row do not trip the empty-subject guard", {
  # deliberately thin, mirroring how this suite's other difficulty-credit
  # tests already work (np_terms_fixture() itself only covers 2 of several
  # rows) -- must NOT abort, because the one row that does score gets real
  # verification from the row-identity check, so partial coverage is not the
  # defect this guard exists to catch
  f <- np_fixture()
  one_row <- data.table::data.table(
    match_id = "M1", display_order = 1L,
    p_hat = 0.4, decision = 0.3, surprise = 0.7)
  expect_no_error(
    suppressMessages(build_net_points(f$pbp, f$stats, f$results, credit = "difficulty",
                                      difficulty_terms = one_row,
                                      reconcile = FALSE, spread = "tog")))
})

test_that("difficulty terms covering the real fixture do not trip the guard either", {
  f <- np_fixture()
  expect_no_error(
    suppressMessages(build_net_points(f$pbp, f$stats, f$results, credit = "difficulty",
                                      difficulty_terms = np_terms_fixture(),
                                      reconcile = FALSE, spread = "tog")))
})

# ---- a per-season blind spot in the whole-batch guard above (torp#204) -----
# The empty-subject guard sums n_scored across the WHOLE call. A full-history
# vintage rebuild calls build_net_points() once across several seasons
# (`.np_engine_frame()`), so if difficulty_terms matches nothing in ONE season
# out of several, the other seasons' scored rows keep the aggregate above
# zero and the guard above never fires -- the exact gap this issue describes.
# Real match_ids encode season at chars 5-8 (`CD_M<season>...`, matching
# `.np_engine_frame()`'s own `substr(match_id, 5, 8)`); np_fixture()'s plain
# "M1"/"M2" don't, which is why the tests above never exercise this path.

np_seasoned_fixture <- function() {
  f <- np_fixture()
  relabel <- c(M1 = "CD_M20240001", M2 = "CD_M20250001")
  f$pbp$match_id <- unname(relabel[f$pbp$match_id])
  f$stats$match_id <- unname(relabel[f$stats$match_id])
  f$results$match_id <- unname(relabel[f$results$match_id])
  f
}

test_that("a season with zero scored disposals aborts even though the batch total is nonzero", {
  f <- np_seasoned_fixture()
  # terms for 2024 (M1) only -- np_terms_fixture() relabelled the same way.
  # 2025 (M2) has real disposal rows (from np_fixture()) but NO terms at all.
  terms <- np_terms_fixture()
  terms$match_id <- "CD_M20240001"
  expect_error(
    suppressMessages(build_net_points(f$pbp, f$stats, f$results, credit = "difficulty",
                                      difficulty_terms = terms,
                                      reconcile = FALSE, spread = "tog")),
    "ZERO disposals in season"
  )
})

test_that("terms covering every season in a multi-season call do not trip the per-season guard", {
  # same season-shaped match_ids as above, but terms for BOTH seasons -- must
  # not error just because match_id happens to encode more than one season.
  f <- np_seasoned_fixture()
  terms_2024 <- np_terms_fixture(); terms_2024$match_id <- "CD_M20240001"
  # M2's rows 1 and 3 (both Home, so hm = delta_epv): delta_epv 4.0 and 2.5 --
  # decision/surprise must rebuild those exactly, or the row-identity check
  # (a different guard) rejects them; the split itself is arbitrary.
  terms_2025 <- data.table::data.table(
    match_id = "CD_M20250001", display_order = c(1L, 3L),
    p_hat = c(0.4, 0.5), decision = c(4.0, 2.5), surprise = c(0, 0)
  )
  terms <- rbind(terms_2024, terms_2025)
  expect_no_error(
    suppressMessages(build_net_points(f$pbp, f$stats, f$results, credit = "difficulty",
                                      difficulty_terms = terms,
                                      reconcile = FALSE, spread = "tog")))
})

test_that(".np_tackle_actor ties a chains Tackle to the PBP act before it", {
  seq <- data.table::data.table(
    match_id = "m1", display_order = 1:5,
    description = c("Handball", "Tackle", "Loose Ball Get", "Ball Up Call", "Tackle"),
    player_id = c("p1", "t1", "p2", NA, "t2"), team = c("A", "B", "B", NA, "A"),
    in_pbp = c(TRUE, FALSE, TRUE, TRUE, FALSE))
  tk <- .np_tackle_actor(seq)
  expect_equal(tk$display_order, c(1L, 4L))
  expect_equal(tk$tackle_pid, c("t1", "t2"))
  expect_equal(tk$tackle_team, c("B", "A"))
  expect_equal(nrow(.np_tackle_actor(seq[description != "Tackle"])), 0L)
})

test_that("NP_FREE_AGAINST_BLAME routes a teammate's Free Against through the error finder", {
  seq <- data.table::data.table(
    match_id = "m1", display_order = 1:3,
    description = c("Handball", "Free Against", "Free For"),
    player_id = c("disposer", "offender", "opp"), team = c("A", "A", "B"),
    in_pbp = c(TRUE, FALSE, TRUE))
  local_mocked_bindings(NP_FREE_AGAINST_BLAME = FALSE, .package = "torp")
  expect_equal(nrow(.np_error_actor(seq)), 0L)          # off: nothing moves
  local_mocked_bindings(NP_FREE_AGAINST_BLAME = TRUE, .package = "torp")
  e <- .np_error_actor(seq)
  expect_equal(e$err_pid, "offender")
  expect_equal(e$display_order, 1L)
  expect_equal(e$err_desc, "Free Against")
})

test_that("v18 Net Points flags hold their decided values (flag-on paths proven on real matches, 15d6c30a / fbe97d35)", {
  expect_identical(torp:::NP_NAMED_LOSER_SHARE, 1)
  expect_identical(torp:::NP_FREE_AGAINST_BLAME, TRUE)
  expect_identical(torp:::NP_TACKLE_POOL_SHARE, 0.5)
  expect_identical(torp:::NP_TACKLE_STOPPAGE_SHARE, 0.5)
})

test_that(".np_team_margin never flips positive defensive spoil credits on conceding rows", {
  # Synthetic reproduction of CD_M20260140002 ord 202: Home gains +0.156 overall,
  # while Away defender D1 earns a positive D8 contest_winner spoil (+0.038 in
  # Away's own frame, i.e. hm = -0.038) alongside an Away defence_pool (+0.038).
  pbp <- data.table::data.table(
    match_id = "M_SPOIL",
    display_order = c(1L, 2L),
    team = c("Home FC", "Away FC"),
    home_away = c("Home", "Away")
  )
  stats <- data.table::data.table(
    match_id = "M_SPOIL",
    player_id = c("H1", "H2", "A1", "A2"),
    time_on_ground_percentage = c(80, 80, 80, 80),
    tackles = c(2, 2, 3, 1),
    intercepts = c(1, 1, 2, 1),
    one_percenters = c(1, 1, 4, 0)
  )
  results <- data.table::data.table(
    match_id = "M_SPOIL",
    home_score = 10,
    away_score = 0
  )
  np <- data.table::data.table(
    match_id = "M_SPOIL",
    player_id = c("H1", "H2", "A1", "A2"),
    team = c("Home FC", "Home FC", "Away FC", "Away FC"),
    np_direct = c(0.156, 0, 0, 0),
    np_defensive_won = 0,
    np_contest_won = c(0, 0, 0.038, 0),
    np_defensive = 0,
    np_ceded = 0,
    np_team = 0,
    np_stoppage = 0,
    np_residual = 0,
    net_points = c(0.156, 0, 0.038, 0)
  )
  # Row 1: Home gains +0.156 net (v = +0.156), Away has positive spoil + pool
  # Row 2: Away has positive spoil with NO pool row (edge case)
  pay <- data.table::data.table(
    match_id = "M_SPOIL",
    display_order = c(1L, 1L, 1L, 1L, 2L, 2L),
    role = c("actor", "receiver", "contest_winner", "defence_pool", "actor", "contest_winner"),
    team = c("Home FC", "Home FC", "Away FC", "Away FC", "Home FC", "Away FC"),
    player_id = c("H1", "H2", "A1", NA_character_, "H1", "A1"),
    hm = c(-0.310, 0.542, -0.038, -0.038, 0.250, -0.050),
    doubled = c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE)
  )
  data.table::setattr(np, "np_payments", pay)

  tm <- suppressMessages(torp:::.np_team_margin(data.table::copy(np), pbp, stats, results))
  paid <- data.table::as.data.table(attr(tm, "np_team_margin_payments"))
  prows <- data.table::as.data.table(attr(tm, "np_team_margin_pool_rows"))

  # A1's spoil credits must remain strictly positive on BOTH rows
  a1_r1 <- paid[display_order == 1L & player_id == "A1"]$paid
  a1_r2 <- paid[display_order == 2L & player_id == "A1"]$paid
  expect_equal(a1_r1, 0.038, tolerance = 1e-12)
  expect_equal(a1_r2, 0.050, tolerance = 1e-12)

  # Exact row-side conservation: named + pool == -v for Away on both rows
  v1 <- sum(pay[display_order == 1L]$hm)
  v2 <- sum(pay[display_order == 2L]$hm)
  expect_equal(a1_r1 + prows[display_order == 1L & team == "Away FC"]$pool, -v1, tolerance = 1e-12)
  expect_equal(a1_r2 + prows[display_order == 2L & team == "Away FC"]$pool, -v2, tolerance = 1e-12)

  # Exact team-margin conservation: sum(net_points) == margin for each side
  expect_equal(sum(tm[team == "Home FC"]$net_points), 10, tolerance = 1e-12)
  expect_equal(sum(tm[team == "Away FC"]$net_points), -10, tolerance = 1e-12)
})
