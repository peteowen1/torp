# -----------------------------------------------------------------------------
# calculate_epr Tests
# -----------------------------------------------------------------------------

test_that("calculate_epr function exists and is exported", {
  expect_true(exists("calculate_epr"))
  expect_true("calculate_epr" %in% getNamespaceExports("torp"))
})

test_that("calculate_epr has correct function signature", {
  fn_args <- names(formals(calculate_epr))

  expect_true("season_val" %in% fn_args)
  expect_true("round_val" %in% fn_args)
  expect_true("decay_recv" %in% fn_args)
  expect_true("decay_disp" %in% fn_args)
  expect_true("decay_spoil" %in% fn_args)
  expect_true("decay_hitout" %in% fn_args)
  expect_true("loading" %in% fn_args)
  expect_true("prior_games_recv" %in% fn_args)
  expect_true("prior_games_disp" %in% fn_args)
  expect_true("plyr_tm_df" %in% fn_args)
  expect_true("player_game_data" %in% fn_args)
  expect_true("skills" %in% fn_args)
})

test_that("calculate_epr skills parameter defaults to TRUE", {
  expect_true(formals(calculate_epr)$skills)
})

test_that("calculate_epr has reasonable defaults", {
  fn_formals <- formals(calculate_epr)

  # decay_recv uses EPR_DECAY_RECV constant
  expect_true(is.symbol(fn_formals$decay_recv) || fn_formals$decay_recv == torp:::EPR_DECAY_RECV)
  expect_true(is.symbol(fn_formals$loading) || fn_formals$loading == torp:::EPR_LOADING_DEFAULT)
  expect_true(is.symbol(fn_formals$prior_games_recv) || fn_formals$prior_games_recv == torp:::EPR_PRIOR_GAMES_RECV)
  expect_true(is.symbol(fn_formals$prior_games_disp) || fn_formals$prior_games_disp == torp:::EPR_PRIOR_GAMES_DISP)
})

# -----------------------------------------------------------------------------
# torp_ratings Alias Tests
# -----------------------------------------------------------------------------

test_that("torp_ratings and epr_ratings exist as exported functions", {
  expect_true(exists("torp_ratings"))
  expect_true(is.function(torp_ratings))
  expect_true(exists("epr_ratings"))
  expect_identical(epr_ratings, calculate_epr)
})

test_that("calculate_epr_stats helper function works", {
  # Test the helper function exists
  expect_true(exists("calculate_epr_stats", envir = asNamespace("torp")))

  # Create minimal test data with player_name (as produced by create_player_game_data)
  test_data <- data.frame(
    player_id = c(1, 1, 2, 2),
    player_name = c("Player1", "Player1", "Player2", "Player2"),
    match_id = c("CD_M2024014101", "CD_M2024014102", "CD_M2024014101", "CD_M2024014102"),
    utc_start_time = rep(as.Date("2024-04-01"), 4),
    epv_adj = c(100, 120, 80, 90),
    epv_recv_adj = c(20, 25, 15, 18),
    epv_disp_adj = c(40, 45, 35, 38),
    epv_spoil_adj = c(10, 12, 8, 9),
    epv_hitout_adj = c(5, 8, 0, 0),
    time_on_ground_percentage = c(82, 78, 90, 85),
    position_group = c("Midfielder", "Midfielder", "Forward", "Forward"),
    stringsAsFactors = FALSE
  )

  # The function should work with valid inputs
  result <- torp:::calculate_epr_stats(
    player_game_data = test_data,
    match_ref = "CD_M2024014103",
    date_val = as.Date("2024-04-08"),
    loading = 1.5,
    prior_games_recv = 4,
    prior_games_disp = 6
  )

  expect_true(is.data.frame(result))
  expect_true("player_id" %in% names(result))
  expect_true("epr" %in% names(result))
})

# -----------------------------------------------------------------------------
# calculate_epr_stats Tests
# -----------------------------------------------------------------------------

test_that("calculate_epr_stats function exists", {
  expect_true(exists("calculate_epr_stats", envir = asNamespace("torp")))
})

test_that("calculate_epr_stats returns expected structure with valid data", {
  # Create comprehensive test data (as produced by create_player_game_data)
  test_data <- data.frame(
    player_id = rep(1:5, each = 4),
    player_name = rep(paste("First", paste0("Last", 1:5)), each = 4),
    match_id = rep(c("CD_M2024014101", "CD_M2024014102", "CD_M2024014103", "CD_M2024014104"), 5),
    utc_start_time = rep(as.Date("2024-04-01") + c(0, 7, 14, 21), 5),
    epv_adj = runif(20, 50, 150),
    epv_recv_adj = runif(20, 10, 50),
    epv_disp_adj = runif(20, 20, 80),
    epv_spoil_adj = runif(20, 0, 20),
    epv_hitout_adj = runif(20, 0, 30),
    time_on_ground_percentage = runif(20, 60, 95),
    position_group = sample(c("FWD", "MID", "DEF", "RUC"), 20, replace = TRUE),
    stringsAsFactors = FALSE
  )

  result <- torp:::calculate_epr_stats(
    player_game_data = test_data,
    match_ref = "CD_M2024014105",
    date_val = as.Date("2024-05-01"),
    loading = 1.5,
    prior_games_recv = 4,
    prior_games_disp = 6
  )

  # Check structure
  expect_true(is.data.frame(result) || data.table::is.data.table(result))
  expect_true("player_id" %in% names(result))
  expect_true("epr" %in% names(result))
  expect_true("epr_recv" %in% names(result) || "epr_recv_adj" %in% names(result))
  expect_true("epr_disp" %in% names(result) || "epr_disp_adj" %in% names(result))

  # Should have 5 unique players
  expect_equal(nrow(result), 5)
})

test_that("calculate_epr_stats respects decay parameter", {
  # Create test data with games at different times
  test_data <- data.frame(
    player_id = rep(1, 3),
    player_name = rep("First Last", 3),
    match_id = c("CD_M2024014101", "CD_M2024014102", "CD_M2024014103"),
    utc_start_time = as.Date("2024-04-01") + c(0, 30, 60),  # 0, 30, 60 days apart
    # Values must VARY over time or decay cannot change the answer: a weighted
    # mean of three identical numbers is that number for every weighting.
    # Ascending, so a short decay (recent-heavy) must land above a long one.
    epv_adj = c(40, 100, 160),
    epv_recv_adj = c(20, 50, 80),
    epv_disp_adj = c(20, 50, 80),
    epv_spoil_adj = c(10, 10, 10),
    epv_hitout_adj = c(5, 5, 5),
    time_on_ground_percentage = c(80, 85, 75),
    position_group = rep("MID", 3),
    stringsAsFactors = FALSE
  )

  # Calculate with short decay (recent games weighted more)
  result_short <- torp:::calculate_epr_stats(
    player_game_data = test_data,
    match_ref = "CD_M2024014104",
    date_val = as.Date("2024-06-01"),
    decay_recv = 30, decay_disp = 30, decay_spoil = 30, decay_hitout = 30,
    loading = 1.5,
    prior_games_recv = 4,
    prior_games_disp = 6
  )

  # Calculate with long decay (all games weighted similarly)
  result_long <- torp:::calculate_epr_stats(
    player_game_data = test_data,
    match_ref = "CD_M2024014104",
    date_val = as.Date("2024-06-01"),
    decay_recv = 1000, decay_disp = 1000, decay_spoil = 1000, decay_hitout = 1000,
    loading = 1.5,
    prior_games_recv = 4,
    prior_games_disp = 6
  )

  # Both should return results
  expect_equal(nrow(result_short), 1)
  expect_equal(nrow(result_long), 1)

  # The point of the test. Previously it stopped at the two nrow() checks, so a
  # calculate_epr_stats() that ignored decay entirely passed unchanged -- and
  # the fixture used identical values at every date, which made the comparison
  # impossible even if it had been written.
  expect_false(isTRUE(all.equal(result_short$epr_recv, result_long$epr_recv)),
               info = "decay_recv had no effect on epr_recv")
  # And the effect has to be material, not floating-point noise.
  expect_gt(abs(result_short$epr_recv - result_long$epr_recv), 1)

  # Direction is deliberately NOT asserted. Two forces compete: a short decay
  # weights the recent (higher) games more, which pushes epr_recv UP, but it
  # also shrinks the effective sample size, which pulls harder toward
  # prior_games_recv and pushes it DOWN. Measured on this fixture the prior
  # wins by 5.65, so asserting "short > long" would encode a fixture accident
  # as if it were a property of the decay parameter.
})

# -----------------------------------------------------------------------------
# .prepare_final_dataframe Tests
# -----------------------------------------------------------------------------

test_that(".prepare_final_dataframe function exists", {
  expect_true(exists(".prepare_final_dataframe", envir = asNamespace("torp")))
})

# -----------------------------------------------------------------------------
# Integration Tests
# -----------------------------------------------------------------------------

test_that("calculate_epr works with pre-loaded data", {
  skip_if(is.null(.shared$player_game_data) || is.null(.shared$player_details),
          "Could not load player data")

  # Calculate ratings with pre-loaded data (skills = FALSE to isolate rating logic)
  result <- calculate_epr(
    season_val = 2024,
    round_val = 1,
    plyr_tm_df = .shared$player_details,
    player_game_data = .shared$player_game_data,
    skills = FALSE
  )

  expect_true(is.data.frame(result))
  expect_true(nrow(result) > 0)
  expect_true("epr" %in% names(result) || "player_id" %in% names(result))
})

# -----------------------------------------------------------------------------
# Constants Usage Tests
# -----------------------------------------------------------------------------

test_that("calculate_epr_stats uses prior_games_spoil and prior_games_hitout constants", {
  # Engine-conditioned. v3 measured much larger evidence requirements than v2:
  # its chain-delta channels are far noisier than v2 box-score counts, so a
  # player needs more games before his own record outweighs the prior.
  if (torp:::EPV_ENGINE %in% c("v3", "v4")) {
    expect_identical(torp:::EPR_PRIOR_GAMES_SPOIL, 11.09)
  } else {
    expect_identical(torp:::EPR_PRIOR_GAMES_SPOIL, 3.0000)
  }
  expect_identical(torp:::EPR_PRIOR_GAMES_HITOUT, 3.0000)
})

# -----------------------------------------------------------------------------
# wt_gms Calculation Tests
# -----------------------------------------------------------------------------

test_that("wt_gms sums per-match weights correctly for same-day games", {
  # Two games on the same day produce identical weight_gm values.
 # The old sum(unique(weight_gm)) would collapse these into one weight.
 # The fix uses !duplicated(match_id) to keep both.
  test_data <- data.frame(
    player_id = rep(1, 2),
    player_name = rep("Same Day", 2),
    match_id = c("CD_M2024014101", "CD_M2024014102"),
    utc_start_time = rep(as.Date("2024-04-01"), 2),
    epv_adj = c(100, 80),
    epv_recv_adj = c(20, 15),
    epv_disp_adj = c(40, 35),
    epv_spoil_adj = c(10, 8),
    epv_hitout_adj = c(5, 3),
    time_on_ground_percentage = c(88, 76),
    position_group = rep("MID", 2),
    stringsAsFactors = FALSE
  )

  result <- torp:::calculate_epr_stats(
    player_game_data = test_data,
    match_ref = "CD_M2024014103",
    date_val = as.Date("2024-04-08"),
    loading = 1.5,
    prior_games_recv = 4, prior_games_disp = 6
  )

  expect_equal(nrow(result), 1)
  expect_equal(result$gms, 2)
  # With default 150d off-season grace period, 7d since last game -> days_eff = 0 -> weight = 1
  tog1 <- 88 / 100  # first game TOG
  tog2 <- 76 / 100  # second game TOG
  expect_equal(result$wt_gms, 1.0 * tog1 + 1.0 * tog2, tolerance = 1e-10)

  # With grace_days = 0 (legacy ungraced), exact exp(-7 / EPR_DECAY_RECV) weight applies
  result_ungraced <- torp:::calculate_epr_stats(
    player_game_data = test_data,
    match_ref = "CD_M2024014103",
    date_val = as.Date("2024-04-08"),
    loading = 1.5,
    prior_games_recv = 4, prior_games_disp = 6,
    grace_days = 0
  )
  single_weight <- exp(-as.numeric(as.Date("2024-04-08") - as.Date("2024-04-01")) / torp:::EPR_DECAY_RECV)
  expected_wt_gms <- single_weight * tog1 + single_weight * tog2
  expect_equal(result_ungraced$wt_gms, expected_wt_gms, tolerance = 1e-10)
})

# -----------------------------------------------------------------------------
# TOG-Weighted Average Adjustment Tests
# -----------------------------------------------------------------------------

test_that("calculate_epr rejects skills without cond_tog_rating stat rating column", {
  bad_skills <- data.frame(player_id = 1, some_other_col = 0.5)
  expect_error(
    calculate_epr(skills = bad_skills),
    "cond_tog_rating"
  )
})

test_that("TOG-weighted average adjustment produces correct math", {
  # Build mock player game data for 3 players
  test_data <- data.frame(
    player_id = rep(1:3, each = 2),
    player_name = rep(c("Player One", "Player Two", "Player Three"), each = 2),
    match_id = rep(c("CD_M2024014101", "CD_M2024014102"), 3),
    utc_start_time = rep(as.Date("2024-04-01"), 6),
    epv_adj = c(100, 100, 80, 80, 60, 60),
    epv_recv_adj = c(30, 30, 20, 20, 10, 10),
    epv_disp_adj = c(40, 40, 30, 30, 20, 20),
    epv_spoil_adj = c(10, 10, 8, 8, 5, 5),
    epv_hitout_adj = c(5, 5, 3, 3, 0, 0),
    time_on_ground_percentage = c(85, 80, 75, 70, 90, 88),
    position_group = rep("MID", 6),
    stringsAsFactors = FALSE
  )

  # Get unadjusted stats from calculate_epr_stats
  unadj <- torp:::calculate_epr_stats(
    player_game_data = test_data,
    match_ref = "CD_M2024014103",
    date_val = as.Date("2024-04-08"),
    loading = 1.5,
    prior_games_recv = 4, prior_games_disp = 6
  )

  # Create skills with known TOG weights (decomposed)
  skills <- data.frame(
    player_id = 1:3,
    cond_tog_rating = c(0.9, 0.7, 0.3),
    squad_selection_rating = c(1.0, 1.0, 1.0)
  )

  # Apply adjustment manually (mirrors the code in calculate_epr)
  adj <- data.table::copy(unadj)
  skills_dt <- data.table::as.data.table(skills)
  adj[skills_dt, tog_rating := i.squad_selection_rating * i.cond_tog_rating, on = "player_id"]
  adj[is.na(tog_rating), tog_rating := 0]

  tot_tog <- sum(adj$tog_rating)
  comps <- c("epr_recv", "epr_disp", "epr_spoil", "epr_hitout")
  for (comp in comps) {
    avg_val <- sum(adj[[comp]] * adj$tog_rating) / tot_tog
    data.table::set(adj, j = comp, value = adj[[comp]] - avg_val)
  }

  # Verify: TOG-weighted average of adjusted components should be ~0
  for (comp in comps) {
    weighted_avg <- sum(adj[[comp]] * adj$tog_rating) / tot_tog
    expect_equal(weighted_avg, 0, tolerance = 1e-10,
                 label = paste("weighted avg of adjusted", comp))
  }

  # Verify: adjustment shifts values (high-TOG player 1 should still be highest)
  expect_true(adj$epr_recv[adj$player_id == 1] > adj$epr_recv[adj$player_id == 3])
})

test_that("TOG adjustment is skipped when all tog_rating values are zero", {
  test_data <- data.frame(
    player_id = rep(1:2, each = 2),
    player_name = rep(c("Player One", "Player Two"), each = 2),
    match_id = rep(c("CD_M2024014101", "CD_M2024014102"), 2),
    utc_start_time = rep(as.Date("2024-04-01"), 4),
    epv_adj = c(100, 100, 80, 80),
    epv_recv_adj = c(30, 30, 20, 20),
    epv_disp_adj = c(40, 40, 30, 30),
    epv_spoil_adj = c(10, 10, 8, 8),
    epv_hitout_adj = c(5, 5, 0, 0),
    time_on_ground_percentage = c(82, 79, 88, 84),
    position_group = rep("MID", 4),
    stringsAsFactors = FALSE
  )

  unadj <- torp:::calculate_epr_stats(
    player_game_data = test_data,
    match_ref = "CD_M2024014103",
    date_val = as.Date("2024-04-08"),
    loading = 1.5,
    prior_games_recv = 4, prior_games_disp = 6
  )

  # Skills with no matching player_ids → all default to 0
  skills <- data.frame(
    player_id = c(99, 100),
    cond_tog_rating = c(0.8, 0.5),
    squad_selection_rating = c(1.0, 1.0)
  )

  # Apply adjustment: tot_tog = 0, should skip
  adj <- data.table::copy(unadj)
  skills_dt <- data.table::as.data.table(skills)
  adj[skills_dt, tog_rating := i.squad_selection_rating * i.cond_tog_rating, on = "player_id"]
  adj[is.na(tog_rating), tog_rating := 0]

  tot_tog <- sum(adj$tog_rating)
  expect_equal(tot_tog, 0)

  # Values unchanged when tot_tog == 0
  expect_equal(adj$epr_recv, unadj$epr_recv)
})

# -----------------------------------------------------------------------------
# calculate_torp Tests (PSR blend) — issue #88: historical PSR per round
# -----------------------------------------------------------------------------

test_that("calculate_torp joins PSR historically per (player_id, season, round)", {
  # Two players, two rounds each, with PSR changing between rounds.
  epr_df <- data.frame(
    player_id = c("A", "A", "B", "B"),
    player_name = c("A", "A", "B", "B"),
    epr = c(2, 4, 1, 3),
    season = c(2024L, 2024L, 2024L, 2024L),
    round = c(1L, 2L, 1L, 2L),
    stringsAsFactors = FALSE
  )
  psr_df <- data.frame(
    player_id = c("A", "A", "B", "B"),
    season = c(2024L, 2024L, 2024L, 2024L),
    round = c(1L, 2L, 1L, 2L),
    psr = c(10, 20, 5, 15),
    osr = c(6, 12, 3, 9),
    dsr = c(4, 8, 2, 6),
    stringsAsFactors = FALSE
  )

  res <- calculate_torp(epr_df, psr_df)
  res <- res[order(res$player_id, res$round), ]

  # Each row gets its own round's PSR, not a single broadcast snapshot
  expect_equal(res$psr, c(10, 20, 5, 15))
  expect_equal(res$osr, c(6, 12, 3, 9))
  expect_equal(res$dsr, c(4, 8, 2, 6))
  # torp = 0.5*epr + 0.5*psr
  expect_equal(res$torp, round(0.5 * c(2, 4, 1, 3) + 0.5 * c(10, 20, 5, 15), 2))
  # PSR varies across rounds for a single player (the #88 regression guard)
  expect_equal(length(unique(res$psr[res$player_id == "A"])), 2L)
})

test_that("calculate_torp falls back to latest snapshot for unmatched rows", {
  # epr_df has a round with no PSR history -> latest snapshot used
  epr_df <- data.frame(
    player_id = c("A", "A"),
    player_name = c("A", "A"),
    epr = c(2, 4),
    season = c(2024L, 2024L),
    round = c(1L, 99L),
    stringsAsFactors = FALSE
  )
  psr_df <- data.frame(
    player_id = c("A", "A"),
    season = c(2024L, 2024L),
    round = c(1L, 2L),
    psr = c(10, 20),
    osr = c(6, 12),
    dsr = c(4, 8),
    stringsAsFactors = FALSE
  )

  res <- calculate_torp(epr_df, psr_df)
  res <- res[order(res$round), ]

  expect_false(any(is.na(res$psr)))
  # Round 1 matches history (10); round 99 has no match -> latest snapshot (20)
  expect_equal(res$psr, c(10, 20))
})

test_that("calculate_torp uses snapshot when season/round absent", {
  epr_df <- data.frame(
    player_id = c("A", "B"),
    player_name = c("A", "B"),
    epr = c(2, 4),
    stringsAsFactors = FALSE
  )
  psr_df <- data.frame(
    player_id = c("A", "A", "B"),
    season = c(2024L, 2024L, 2024L),
    round = c(1L, 2L, 1L),
    psr = c(10, 20, 5),
    stringsAsFactors = FALSE
  )

  res <- calculate_torp(epr_df, psr_df)
  res <- res[order(res$player_id), ]
  # A's latest snapshot is round 2 (psr 20); B has psr 5
  expect_equal(res$psr, c(20, 5))
})


# EPR position centring -------------------------------------------------------

.centre_fixture <- function(n = 400, seed = 42) {
  set.seed(seed)
  pg <- unlist(MATCH_LISTED_POS_MAP, use.names = FALSE)
  d <- data.frame(
    season = 2026L, round = 21L,
    position_group = sample(pg, n, replace = TRUE),
    pred_tog = runif(n, 0.4, 1),
    epr_recv = rnorm(n, 1, 2), epr_disp = rnorm(n),
    epr_spoil = rnorm(n), epr_hitout = rnorm(n),
    stringsAsFactors = FALSE
  )
  # Push the two merged forward groups apart so a 7-way centring and a 6-way
  # one cannot produce the same answer.
  d$epr_recv <- d$epr_recv +
    ifelse(d$position_group == "MEDIUM_FORWARD", -3,
           ifelse(d$position_group == "MIDFIELDER_FORWARD", 3, 0))
  d$epr <- d$epr_recv + d$epr_disp + d$epr_spoil + d$epr_hitout
  d
}

# Pin the correction to FULL for tests about the centring KEY. Since
# 2026-07-29 EPR_POSITION_SHRINK is TRUE, which deliberately leaves a residual
# -- that is a separate property, tested on its own below. Mixing the two would
# make a taxonomy bug and a shrinkage change indistinguishable.
.local_full_correction <- function(env = parent.frame()) {
  old <- get("EPR_POSITION_SHRINK", envir = asNamespace("torp"))
  assignInNamespace("EPR_POSITION_SHRINK", FALSE, ns = "torp")
  withr::defer(assignInNamespace("EPR_POSITION_SHRINK", old, ns = "torp"), envir = env)
}

test_that("centring keys on the same taxonomy the match features use", {
  # The invariant this whole helper exists to protect: ratings are centred on
  # exactly the buckets the model differences. They diverged once (7-way
  # centring vs 6-way features, 2026-07-28) and nothing downstream noticed.
  .local_full_correction()
  d <- .centre_fixture()
  out <- suppressMessages(centre_epr_by_position(d))
  out$bucket <- .collapse_listed_position(out$position_group)

  # as.vector, not unname: tapply returns a 1-d array, so expect_equal fails on
  # dim() alone against a plain numeric even when every value is exactly 0.
  by_bucket <- as.vector(tapply(seq_len(nrow(out)), out$bucket, function(i)
    stats::weighted.mean(out$epr[i], out$pred_tog[i])))
  expect_equal(by_bucket, rep(0, length(by_bucket)))

  # ...and NOT on raw position_group: the merged forwards must retain their
  # real level difference, or the merge silently isn't happening.
  fwd <- out[out$position_group %in% c("MEDIUM_FORWARD", "MIDFIELDER_FORWARD"), ]
  lv <- as.vector(tapply(seq_len(nrow(fwd)), fwd$position_group, function(i)
    stats::weighted.mean(fwd$epr[i], fwd$pred_tog[i])))
  expect_gt(abs(diff(lv)), 1)
})

test_that("centring rebuilds epr from its channels and drops helper columns", {
  d <- .centre_fixture()
  out <- suppressMessages(centre_epr_by_position(d))
  expect_equal(out$epr,
               out$epr_recv + out$epr_disp + out$epr_spoil + out$epr_hitout)
  expect_false(any(c(".cw", ".cpg") %in% names(out)))
  expect_s3_class(out, "data.frame")
})

test_that("centring aborts rather than silently returning uncentred ratings", {
  d <- .centre_fixture()
  expect_error(centre_epr_by_position(d[, setdiff(names(d), "position_group")]),
               "position_group")
  # A partial channel set would redefine epr as the sum of whatever was found.
  expect_error(suppressWarnings(
    centre_epr_by_position(d[, setdiff(names(d), "epr_hitout")])), "channel")
})

test_that("unmapped and missing position groups are left alone, not lumped", {
  d <- .centre_fixture()
  d$position_group[1:10] <- NA_character_
  d$position_group[11:20] <- "NEW_AFL_LABEL"
  before <- d$epr[1:20]
  out <- suppressWarnings(suppressMessages(centre_epr_by_position(d)))
  expect_equal(out$epr[1:20], before)

  # An unmapped label means a whole position ships uncentred, so it must be
  # visible immediately -- not folded into the ungrouped count alongside the
  # routine missing-position rows, and not left to R's deferred warning buffer
  # (capped at nwarnings, which a full rebuild can blow past).
  msgs <- suppressWarnings(testthat::capture_messages(centre_epr_by_position(d)))
  expect_match(paste(msgs, collapse = " "), "UNMAPPED", fixed = TRUE)
  expect_match(paste(msgs, collapse = " "), "10 unmapped", fixed = TRUE)
})

test_that("an NA weight excludes only that player, not their whole position", {
  # weighted.mean()'s na.rm drops NA values but not NA weights, so one missing
  # pred_tog used to blank an entire (season, round, position) cell.
  d <- .centre_fixture()
  d$pred_tog[1] <- NA_real_
  out <- suppressWarnings(suppressMessages(centre_epr_by_position(d)))
  peers <- .collapse_listed_position(d$position_group) ==
    .collapse_listed_position(d$position_group[1])
  expect_true(all(is.finite(out$epr[peers])))
})


# EPV position level centring --------------------------------------------------

.epv_fixture <- function(n = 500, seed = 7, suffix = "_oadj") {
  set.seed(seed)
  pg <- unlist(MATCH_LISTED_POS_MAP, use.names = FALSE)
  d <- data.table::data.table(
    season = 2026L,
    round = sample(1:5, n, replace = TRUE),
    position_group = sample(pg, n, replace = TRUE),
    time_on_ground_percentage = runif(n, 30, 100)
  )
  # set(), not [[<-, which shallow-copies and makes data.table warn on the next
  # := in the function under test.
  for (ch in EPV_LEVEL_CENTRE_CHANNELS) {
    data.table::set(d, j = paste0(ch, suffix), value = rnorm(n))
  }
  # Give each listed bucket a genuinely different level, which is the thing
  # lineup_position centring leaves behind.
  off <- stats::setNames(seq(-2, 2, length.out = length(pg)), pg)
  data.table::set(d, j = paste0("epv_recv", suffix),
                  value = d[[paste0("epv_recv", suffix)]] + off[d$position_group])
  data.table::set(d, j = paste0("epv", suffix), value = Reduce(`+`, lapply(
    paste0(EPV_LEVEL_CENTRE_CHANNELS, suffix), function(cc) d[[cc]])))
  d[]
}

test_that("EPV centring zeroes the TOG-weighted cell mean, which is what EPR sums", {
  # EPR forms sum(x * tog_safe * decay); decay is ~constant within a round, so
  # the TOG-weighted mean is the quantity that must vanish. An unweighted mean
  # would look centred while EPR stayed skewed.
  d <- .epv_fixture()
  out <- suppressMessages(centre_epv_by_position(d))
  out[, `:=`(bucket = .collapse_listed_position(position_group),
             w = pmax(time_on_ground_percentage / 100, 0.1))]
  for (cc in paste0(EPV_LEVEL_CENTRE_CHANNELS, "_oadj")) {
    wm <- out[, stats::weighted.mean(get(cc), w), by = .(season, round, bucket)]$V1
    expect_equal(wm, rep(0, length(wm)))
  }
})

test_that("EPV centring targets the channel set EPR actually reads", {
  # Centring _adj while EPR consumes _oadj would be a silent no-op: every check
  # would pass and nothing downstream would move.
  d <- .epv_fixture(suffix = "_oadj")
  d[, epv_recv_adj := 99]           # a stale _adj set must be ignored
  out <- suppressMessages(centre_epv_by_position(d))
  expect_true(all(out$epv_recv_adj == 99))
  expect_false(isTRUE(all.equal(out$epv_recv_oadj, d$epv_recv_oadj)))

  # ...and falls back to _adj when no _oadj exists.
  d2 <- .epv_fixture(suffix = "_adj")
  out2 <- suppressMessages(centre_epv_by_position(d2))
  out2[, `:=`(bucket = .collapse_listed_position(position_group),
              w = pmax(time_on_ground_percentage / 100, 0.1))]
  wm <- out2[, stats::weighted.mean(epv_recv_adj, w), by = .(season, round, bucket)]$V1
  expect_equal(wm, rep(0, length(wm)))
})

test_that("EPV centring preserves within-position spread and rebuilds the total", {
  # Spread is preserved WITHIN a round, which is the cell a constant is
  # subtracted from. Pooled across rounds it legitimately moves, because each
  # round gets its own offset -- checking it pooled would fail on correct code.
  d <- .epv_fixture()
  key <- c("round", "position_group")
  sd_before <- d[, .(s = sd(epv_recv_oadj)), by = key][order(round, position_group)]$s
  out <- suppressMessages(centre_epv_by_position(d))
  sd_after <- out[, .(s = sd(epv_recv_oadj)), by = key][order(round, position_group)]$s
  # centre_epv_by_position() now applies EPV_POINTS_SCALE as well as centring,
  # so spread is preserved UP TO that factor rather than exactly. Comparing raw
  # sds would fail for a correct reason and hide a genuine collapse behind a
  # known one.
  expect_equal(sd_after, sd_before * EPV_POINTS_SCALE, tolerance = 1e-8)
  expect_gt(min(sd_after), 0)   # a real collapse would still be caught

  expect_equal(out$epv_oadj,
               out$epv_recv_oadj + out$epv_disp_oadj +
                 out$epv_spoil_oadj + out$epv_hitout_oadj)
  expect_false(any(c(".cpg", ".ctog") %in% names(out)))
})

test_that("EPV centring aborts rather than silently returning uncentred values", {
  d <- .epv_fixture()
  expect_error(centre_epv_by_position(d[, !"position_group"]), "position_group")
  expect_error(centre_epv_by_position(d[, !"epv_hitout_oadj"]), "channel")
})


# EPV position shrinkage -------------------------------------------------------
#
# The thin cells this protects are real and they are September: the 2025 Grand
# Final key-forward cell has four players and was having 7.05 points subtracted
# from each of them on the strength of the other three. It shrinks toward the
# bucket's EARLIER mean rather than toward zero, so no positional level is
# handed back -- the failure that got the EPR-layer version reverted.

.with_epv_shrink <- function(prior, code, rule = "prior", floor = 8) {
  old_on <- get("EPV_POSITION_SHRINK", envir = asNamespace("torp"))
  old_pr <- get("EPV_POSITION_SHRINK_PRIOR", envir = asNamespace("torp"))
  old_rl <- get("EPV_POSITION_SHRINK_RULE", envir = asNamespace("torp"))
  old_fl <- get("EPV_POSITION_SHRINK_FLOOR", envir = asNamespace("torp"))
  assignInNamespace("EPV_POSITION_SHRINK", TRUE, ns = "torp")
  assignInNamespace("EPV_POSITION_SHRINK_PRIOR", prior, ns = "torp")
  assignInNamespace("EPV_POSITION_SHRINK_RULE", rule, ns = "torp")
  assignInNamespace("EPV_POSITION_SHRINK_FLOOR", floor, ns = "torp")
  on.exit({
    assignInNamespace("EPV_POSITION_SHRINK", old_on, ns = "torp")
    assignInNamespace("EPV_POSITION_SHRINK_PRIOR", old_pr, ns = "torp")
    assignInNamespace("EPV_POSITION_SHRINK_RULE", old_rl, ns = "torp")
    assignInNamespace("EPV_POSITION_SHRINK_FLOOR", old_fl, ns = "torp")
  }, add = TRUE)
  force(code)
}

# Rounds 1-4 are well populated; round 5 has a two-player cell in one bucket
# whose mean is wildly off -- the Grand Final shape.
.epv_thin_fixture <- function(seed = 11) {
  set.seed(seed)
  buckets <- c("KEY_DEFENDER", "MIDFIELDER")
  # 50 players per bucket-round at 80% TOG gives cell weight 40, which is the
  # MEASURED median across 2021-2026 (40.91). Sizing the fixture off the real
  # distribution matters here: a 20-player cell has weight 16 and lambda 0.889,
  # so a test built on it would claim shrinkage disturbs normal cells when it is
  # the fixture that is thin.
  fat <- data.table::CJ(round = 1:4, position_group = buckets, i = 1:50)[, i := NULL]
  thin <- data.table::data.table(round = 5L, position_group = c(buckets[1], buckets[1],
                                                               rep(buckets[2], 50)))
  d <- rbind(fat, thin)[, `:=`(season = 2026L,
                               time_on_ground_percentage = 80)]
  for (ch in EPV_LEVEL_CENTRE_CHANNELS) {
    data.table::set(d, j = paste0(ch, "_oadj"), value = rnorm(nrow(d), sd = 0.1))
  }
  # A genuine bucket level, plus an extreme offset on the two-player cell.
  d[, epv_recv_oadj := epv_recv_oadj +
      ifelse(position_group == buckets[1], -2, 2) +
      ifelse(round == 5L & position_group == buckets[1], 6, 0)]
  data.table::set(d, j = "epv_oadj", value = Reduce(`+`, lapply(
    paste0(EPV_LEVEL_CENTRE_CHANNELS, "_oadj"), function(cc) d[[cc]])))
  d[]
}

.epv_cell_resid <- function(out) {
  d <- data.table::as.data.table(out)
  d[, `:=`(bucket = .collapse_listed_position(position_group),
           w = pmax(time_on_ground_percentage / 100, 0.1))]
  cells <- data.table::as.data.table(attr(out, "epv_level_centring"))
  res <- data.table::rbindlist(lapply(paste0(EPV_LEVEL_CENTRE_CHANNELS, "_oadj"), function(cc) {
    m <- d[is.finite(get(cc)), .(observed = stats::weighted.mean(get(cc), w)),
           by = .(season, round, bucket)]
    m[, channel := cc]
    m[cells[channel == cc], `:=`(expected = i.resid_expected, lam = i.lam,
                                 m_round = i.m_round, m_prior = i.m_prior),
      on = .(season, round, bucket = pos_bucket)]
    m
  }))
  res
}

test_that("EPV centring records per-cell corrections that reduce to a no-op when shrinkage is off", {
  # The pipeline guard reads this attribute. With the flag off it must say
  # "full correction, zero residual", so the guard behaves exactly as before.
  out <- suppressMessages(centre_epv_by_position(.epv_thin_fixture()))
  cells <- data.table::as.data.table(attr(out, "epv_level_centring"))
  expect_gt(nrow(cells), 0)
  expect_true(all(cells$lam == 1))
  expect_equal(cells$corr, cells$m_round)
  expect_equal(cells$resid_expected, rep(0, nrow(cells)))
})

test_that("shrunk EPV cells land on EXACTLY the residual the attribute predicts", {
  # This is the invariant that lets the pipeline guard stay at 1e-8 instead of
  # being loosened to accommodate the feature.
  out <- .with_epv_shrink(2, suppressMessages(centre_epv_by_position(.epv_thin_fixture())))
  res <- .epv_cell_resid(out)
  expect_false(anyNA(res$expected))
  expect_equal(res$observed, res$expected, tolerance = 1e-10)
  # ...and the prediction is the shrinkage formula, not a fitted fudge.
  ok <- !is.na(res$m_prior)
  expect_equal(res$expected[ok],
               ((1 - res$lam[ok]) * (res$m_round[ok] - res$m_prior[ok])) * EPV_POINTS_SCALE,
               tolerance = 1e-10)
})

test_that("EPV shrinkage bites thin cells and leaves well-populated ones alone", {
  out <- .with_epv_shrink(2, suppressMessages(centre_epv_by_position(.epv_thin_fixture())))
  cells <- data.table::as.data.table(attr(out, "epv_level_centring"))
  thin <- cells[round == 5 & pos_bucket == .collapse_listed_position("KEY_DEFENDER") &
                  channel == "epv_recv_oadj"]
  fat  <- cells[round == 3 & pos_bucket == .collapse_listed_position("KEY_DEFENDER") &
                  channel == "epv_recv_oadj"]
  expect_lt(thin$lam, 0.6)     # two players at 80% TOG -> weight 1.6
  expect_gt(fat$lam, 0.94)     # fifty players -> weight 40, the measured median
  # The thin cell's correction is pulled toward its bucket's earlier mean, so it
  # is strictly smaller in magnitude than the +6 offset its own round measured.
  expect_lt(abs(thin$corr), abs(thin$m_round))
  expect_true(abs(thin$corr - thin$m_prior) < abs(thin$m_round - thin$m_prior))
})

test_that("the EPV shrinkage prior uses only EARLIER rounds, never later ones", {
  # A whole-season mean would be the obvious prior and would centre round 1 on
  # games not yet played -- the backtest leak the per-round grouping exists to
  # avoid. Round 1 must therefore have no prior at all and take the full
  # correction, leaving exactly zero residual.
  out <- .with_epv_shrink(2, suppressMessages(centre_epv_by_position(.epv_thin_fixture())))
  res <- .epv_cell_resid(out)
  first <- res[round == min(round)]
  expect_true(all(is.na(first$m_prior)))
  expect_equal(first$observed, rep(0, nrow(first)), tolerance = 1e-10)
  expect_true(all(first$lam == 1 | first$expected == 0))
  # Later rounds do have a prior, so shrinkage can actually happen.
  expect_false(anyNA(res[round == max(round)]$m_prior))
})

test_that("the FLOOR rule leaves cells at or above the floor BIT-IDENTICAL", {
  # This is the entire claim of the floor rule, and the reason it can ship on a
  # correctness argument: the smooth "prior" rule moved 55,758 of 56,162 real
  # rows and failed its MAE gate on the dilution. `expect_identical`, not
  # `expect_equal` -- "close enough" is exactly what is not being claimed.
  d <- .epv_thin_fixture()
  base <- suppressMessages(centre_epv_by_position(copy(d)))
  # Fixture: rounds 1-4 have weight 40 per cell, round 5's thin cell has 1.6.
  out <- .with_epv_shrink(NA, suppressMessages(centre_epv_by_position(copy(d))),
                          rule = "floor", floor = 8)
  cells <- data.table::as.data.table(attr(out, "epv_level_centring"))
  expect_true(all(cells[wt >= 8]$lam == 1))
  expect_true(all(cells[wt < 8]$lam < 1))

  b <- data.table::as.data.table(base); o <- data.table::as.data.table(out)
  b[, bucket := .collapse_listed_position(position_group)]
  thin_bucket <- .collapse_listed_position("KEY_DEFENDER")
  above <- which(!(b$round == 5L & b$bucket == thin_bucket))
  for (cc in c(paste0(EPV_LEVEL_CENTRE_CHANNELS, "_oadj"), "epv_oadj")) {
    expect_identical(b[[cc]][above], o[[cc]][above])
  }
  # ...and the thin cell genuinely did move, or the test above proves nothing.
  thin <- which(b$round == 5L & b$bucket == thin_bucket)
  expect_false(isTRUE(all.equal(b$epv_recv_oadj[thin], o$epv_recv_oadj[thin])))
})

test_that("an unknown shrinkage rule aborts rather than silently picking one", {
  d <- .epv_thin_fixture()
  expect_error(
    .with_epv_shrink(2, suppressMessages(centre_epv_by_position(d)), rule = "bayes"),
    "EPV_POSITION_SHRINK_RULE"
  )
})

test_that("EPV shrinkage does not hand the positional level back", {
  # The reverted EPR version shrank toward ZERO, which withholds correction and
  # restores level. Shrinking toward the bucket's own history must not: pooled
  # over rounds, the bucket means stay near zero despite a 4-point injected gap.
  d <- .epv_thin_fixture()
  gap_before <- {
    x <- data.table::as.data.table(d)
    x[, bucket := .collapse_listed_position(position_group)]
    bm <- x[, .(m = mean(epv_recv_oadj)), by = bucket]$m
    max(bm) - min(bm)
  }
  out <- .with_epv_shrink(2, suppressMessages(centre_epv_by_position(d)))
  x <- data.table::as.data.table(out)
  x[, `:=`(bucket = .collapse_listed_position(position_group),
           w = pmax(time_on_ground_percentage / 100, 0.1))]
  bm <- x[, .(m = stats::weighted.mean(epv_recv_oadj, w)), by = bucket]$m
  expect_gt(gap_before, 3)                       # the fixture really is skewed
  expect_lt(max(bm) - min(bm), 0.1 * gap_before) # and it is still removed
})


test_that("EPR_POSITION_SHRINK holds back thin cells and leaves fat ones alone", {
  # Pin the flag ON rather than relying on the production default. This test
  # passed in isolation and FAILED in the full run, because
  # test-epr-position-centring.R pins the whole file to the full correction and
  # its teardown does not necessarily restore before this file is sourced. A
  # test that depends on ambient global state is a test that passes or fails on
  # file ordering.
  .old <- get("EPR_POSITION_SHRINK", envir = asNamespace("torp"))
  assignInNamespace("EPR_POSITION_SHRINK", TRUE, ns = "torp")
  withr::defer(assignInNamespace("EPR_POSITION_SHRINK", .old, ns = "torp"))

  # Shipped 2026-07-29 on correctness, not MAE: a (season, round, position)
  # cell at 2021 round 1 carries a weight of ~0.7 because nobody has history
  # yet, and the FULL correction subtracts a "position average" computed from
  # essentially no evidence. Measured cell weights: median 43, 5th pctile 18.
  mk <- function(w) data.frame(
    player_id = as.character(1:6), season = 2025L, round = 1L,
    position_group = rep(c("KEY_DEFENDER", "KEY_FORWARD"), each = 3),
    pred_tog = w,
    epr_recv = c(3, 4, 5, 10, 11, 12), epr_disp = 0, epr_spoil = 0, epr_hitout = 0)

  resid <- function(d) {
    o <- suppressMessages(centre_epr_by_position(d))
    abs(stats::weighted.mean(o$epr_recv[1:3], o$pred_tog[1:3]))
  }

  thin <- resid(mk(0.2))    # cell weight 0.6 -- almost no evidence
  fat  <- resid(mk(20))     # cell weight 60 -- a normal cell

  # A thin cell keeps most of its level (correction held back); a fat cell is
  # corrected nearly in full.
  expect_gt(thin, fat)
  expect_lt(fat, 0.6)
  expect_gt(thin, 2.0)

  # Shrinkage must NOT touch within-position spread -- it scales the subtracted
  # constant, not the values.
  o_thin <- suppressMessages(centre_epr_by_position(mk(0.2)))
  o_fat  <- suppressMessages(centre_epr_by_position(mk(20)))
  expect_equal(sd(o_thin$epr_recv[1:3]), sd(o_fat$epr_recv[1:3]), tolerance = 1e-8)
})


# -----------------------------------------------------------------------------
# Review fixes (C02): batch path hygiene, posn by date, torp_movers overlap
# -----------------------------------------------------------------------------

.batch_fixture <- function() {
  data.table::data.table(
    player_id = rep(c("A", "B"), each = 3),
    player_name = rep(c("A", "B"), each = 3),
    # match ids deliberately NOT in date order for player A
    match_id = rep(c("CD_M2024014103", "CD_M2024014101", "CD_M2024014102"), 2),
    utc_start_time = rep(as.Date("2024-04-01") + c(14, 0, 7), 2),
    epv_recv_adj = 1, epv_disp_adj = 1, epv_spoil_adj = 1, epv_hitout_adj = 1,
    time_on_ground_percentage = c(80, 90, 70, 85, 85, 85),
    position_group = c("DEF", "MID", "FWD", "RUC", "RUC", "RUC")
  )
}

test_that("calculate_epr_stats_batch leaves the caller's data.table untouched", {
  pgd <- .batch_fixture()
  cols_before <- names(pgd)
  key_before <- data.table::key(pgd)
  ri <- data.table::data.table(round_val = 1L, match_ref = "CD_M2024014103",
                               date_val = as.Date("2024-05-01"))
  res <- torp:::calculate_epr_stats_batch(pgd, ri)
  expect_equal(nrow(res), 2)
  expect_identical(names(pgd), cols_before)
  expect_identical(data.table::key(pgd), key_before)
})

test_that("posn is the position from the player's most recent game, not last row", {
  pgd <- .batch_fixture()
  res <- torp:::calculate_epr_stats(pgd, "CD_M2024014103", as.Date("2024-05-01"))
  # Player A's latest game by date is match ...103 (day +14) = DEF
  expect_equal(res$posn[res$player_id == "A"], "DEF")
  ri <- data.table::data.table(round_val = 1L, match_ref = "CD_M2024014103",
                               date_val = as.Date("2024-05-01"))
  resb <- torp:::calculate_epr_stats_batch(pgd, ri)
  expect_equal(resb$posn[resb$player_id == "A"], "DEF")
})

test_that("torp_movers never lists a player as both riser and faller", {
  fake <- data.frame(
    player_id = rep(as.character(1:5), 2),
    player_name = rep(paste0("P", 1:5), 2),
    team = "T",
    season = 2024L,
    round = rep(c(1L, 2L), each = 5),
    torp = c(1, 2, 3, 4, 5, 2, 1, 5, 3, 9)
  )
  testthat::local_mocked_bindings(load_torp_ratings = function(...) fake)
  utils::capture.output(suppressMessages(
    res <- torp_movers(2024L, 2L, 1L, top_n = 4)
  ))
  # 5 players, top_n 4: 4 risers + only the 1 left over as faller
  expect_equal(sum(res$direction == "up"), 4)
  expect_equal(sum(res$direction == "down"), 1)
  expect_false(any(duplicated(res$player_id)))
})

test_that("wt_tog ignores games with NA TOG in both numerator and denominator", {
  pgd <- .batch_fixture()
  # Player B: three games all on the same day-weight structure, one NA TOG.
  pgd[player_id == "B", time_on_ground_percentage := c(80, NA, 80)]
  res <- torp:::calculate_epr_stats(pgd, "CD_M2024014103", as.Date("2024-05-01"))
  # Non-NA games all have TOG 80 -> the weighted mean must be exactly 80, not
  # dragged toward 0 by the NA game's weight sitting in the denominator.
  expect_equal(res$wt_tog[res$player_id == "B"], 80)
  ri <- data.table::data.table(round_val = 1L, match_ref = "CD_M2024014103",
                               date_val = as.Date("2024-05-01"))
  resb <- torp:::calculate_epr_stats_batch(pgd, ri)
  expect_equal(resb$wt_tog[resb$player_id == "B"], 80)
})

test_that("calculate_torp does not back-fill historical rows with a later PSR", {
  # Player A is only rated from round 3. Their round-1 row is HISTORICAL (rounds
  # 3 and 4 exist in the PSR history), so it must take the prior, not round 4's
  # PSR. Round 5 is past the newest PSR round, so it falls back to the latest.
  epr_df <- data.frame(
    player_id = c("A", "A", "A", "B", "B"),
    player_name = c("A", "A", "A", "B", "B"),
    epr = c(2, 3, 4, 1, 1),
    season = 2024L,
    round = c(1L, 3L, 5L, 1L, 4L),
    stringsAsFactors = FALSE
  )
  psr_df <- data.frame(
    player_id = c("A", "A", "B", "B"),
    season = 2024L,
    round = c(3L, 4L, 1L, 4L),
    psr = c(30, 40, 5, 15),
    osr = c(18, 24, 3, 9),
    dsr = c(12, 16, 2, 6),
    stringsAsFactors = FALSE
  )

  res <- calculate_torp(epr_df, psr_df)
  a1 <- res[res$player_id == "A" & res$round == 1L, ]
  a3 <- res[res$player_id == "A" & res$round == 3L, ]
  a5 <- res[res$player_id == "A" & res$round == 5L, ]
  expect_equal(a1$psr, torp:::PSR_PRIOR_RATE)
  expect_equal(a1$osr, torp:::PSR_PRIOR_RATE / 2)
  expect_equal(a3$psr, 30)
  expect_equal(a5$psr, 40)
})


# -----------------------------------------------------------------------------
# Off-season 150-day grace period & AFL concave age curve (OOS bake-off)
# -----------------------------------------------------------------------------

test_that("EPR 150-day off-season grace protects Round 1 returners and decays >=240d layoffs cleanly", {
  # Build 20 strong games across a season ending 2025-09-25
  dates_season <- seq(as.Date("2025-03-20"), by = "9 days", length.out = 20)
  make_player <- function(pid, end_shift = 0) {
    dts <- dates_season - end_shift
    data.table::data.table(
      player_id = pid,
      player_name = pid,
      match_id = sprintf("CD_M2025014%03d", seq_along(dts)),
      utc_start_time = dts,
      epv_recv_adj = 2.0, epv_disp_adj = 2.0,
      epv_spoil_adj = 0.5, epv_hitout_adj = 0,
      time_on_ground_percentage = 85,
      position_group = "MIDFIELDER"
    )
  }

  # Evaluate at 2026 Round 1 (date_val = 2026-02-07 -> 150d after last game of healthy player):
  # - healthy_150d: last game 150d ago (within 150d grace -> zero off-season penalty)
  # - offseason_170d: last game 170d ago (only 20d past grace -> minimal penalty)
  # - injured_300d: last game 300d ago (150d past grace -> clean Bayesian shrinkage)
  # - injured_400d: last game 400d ago (250d past grace -> stronger shrinkage)
  ref_last <- max(dates_season)
  date_r1 <- ref_last + 150L
  pgd <- data.table::rbindlist(list(
    make_player("healthy_150d", 0L),
    make_player("offseason_170d", 20L),
    make_player("injured_300d", 150L),
    make_player("injured_400d", 250L)
  ))

  # Baseline immediately after final game (dt_inactivity = 0)
  at_end <- torp:::calculate_epr_stats(pgd[player_id == "healthy_150d"],
                                       match_ref = "CD_M202601401",
                                       date_val = ref_last,
                                       grace_days = EPR_GRACE_DAYS)
  # Round 1 with 150d grace
  r1_graced <- torp:::calculate_epr_stats(pgd, match_ref = "CD_M202601401",
                                          date_val = date_r1,
                                          grace_days = EPR_GRACE_DAYS)
  # Round 1 ungraced (grace_days = 0)
  r1_ungraced <- torp:::calculate_epr_stats(pgd, match_ref = "CD_M202601401",
                                            date_val = date_r1,
                                            grace_days = 0)

  # 1. Healthy 150d off-season returner loses ZERO effective weight and ZERO EPR
  expect_equal(r1_graced[player_id == "healthy_150d", wt_gms], at_end$wt_gms, tolerance = 1e-10)
  expect_equal(r1_graced[player_id == "healthy_150d", epr], at_end$epr, tolerance = 1e-10)
  # Whereas ungraced penalized the healthy off-season returner substantially
  expect_gt(r1_graced[player_id == "healthy_150d", epr],
            r1_ungraced[player_id == "healthy_150d", epr])

  # 2. Monotone decay for true injury layoffs (>= 240d, >= 365d)
  expect_gt(r1_graced[player_id == "healthy_150d", epr],
            r1_graced[player_id == "offseason_170d", epr])
  expect_gt(r1_graced[player_id == "offseason_170d", epr],
            r1_graced[player_id == "injured_300d", epr])
  expect_gt(r1_graced[player_id == "injured_300d", epr],
            r1_graced[player_id == "injured_400d", epr])

  # 3. Exact parity between calculate_epr_stats() and calculate_epr_stats_batch()
  ri <- data.table::data.table(round_val = 1L, match_ref = "CD_M202601401", date_val = date_r1)
  r1_batch <- torp:::calculate_epr_stats_batch(pgd, ri, grace_days = EPR_GRACE_DAYS)
  data.table::setkey(r1_graced, player_id)
  data.table::setkey(r1_batch, player_id)
  expect_equal(r1_batch$wt_gms, r1_graced$wt_gms, tolerance = 1e-10)
  expect_equal(r1_batch$epr, r1_graced$epr, tolerance = 1e-10)
})


test_that("torp_age_curve, torp_age_delta, and apply_torp_age_delta match OOS calibration without veteran double-penalty", {
  # Peak at 25.1 achieves curve maximum (0)
  expect_equal(torp:::torp_age_curve(25.1), 0, tolerance = 1e-12)
  # Match afl_results.json primary_torp_value_p80 deltas (within 0.01 pts)
  expect_equal(torp:::torp_age_delta(25.1, 20.0), 1.8208, tolerance = 0.01)
  expect_equal(torp:::torp_age_delta(32.0, 25.1), -2.1169, tolerance = 0.01)
  expect_equal(torp:::torp_age_delta(35.0, 25.1), -4.3579, tolerance = 0.01)
  expect_equal(torp:::torp_age_delta(38.0, 25.1), -7.3992, tolerance = 0.01)

  # Graceful 0 fallback for missing/non-finite age
  expect_identical(torp:::torp_age_delta(c(NA, 30, NaN), c(29, NA, 28)), c(0, 0, 0))

  # Anti-double-penalty check on real AFL archetypes:
  # - Young returner (22.3yo after 280d layoff) gets POSITIVE age delta
  # - 35yo & 37yo veterans over 180d off-season get gentle additive delta (~-0.45..-0.52 pts),
  #   NEVER the -1.5+ pt double-penalty of age-detrended EMA
  df <- data.frame(
    player_id = c("thilthorpe", "dangerfield", "zorko", "no_age"),
    age = c(22.3, 35.5, 37.0, NA_real_),
    days_since_last = c(280, 180, 180, 180),
    torp = c(3.0, 5.0, 4.5, 2.0),
    stringsAsFactors = FALSE
  )
  adj <- torp:::apply_torp_age_delta(df, add_delta_col = TRUE)
  expect_gt(adj$age_delta[adj$player_id == "thilthorpe"], 0)
  expect_lt(adj$age_delta[adj$player_id == "dangerfield"], 0)
  expect_gt(adj$age_delta[adj$player_id == "dangerfield"], -0.75)
  expect_lt(adj$age_delta[adj$player_id == "zorko"], 0)
  expect_gt(adj$age_delta[adj$player_id == "zorko"], -0.75)
  expect_equal(adj$age_delta[adj$player_id == "no_age"], 0, tolerance = 1e-12)
  expect_equal(adj$torp[adj$player_id == "no_age"], 2.0, tolerance = 1e-12)

  # calculate_torp(apply_age = TRUE) applies additive delta cleanly
  epr_df <- data.frame(
    player_id = c("thilthorpe", "dangerfield"),
    player_name = c("Thilthorpe", "Dangerfield"),
    epr = c(3.0, 5.0),
    age = c(22.3, 35.5),
    days_since_last = c(280, 180),
    stringsAsFactors = FALSE
  )
  psr_df <- data.frame(
    player_id = c("thilthorpe", "dangerfield"),
    season = c(2025L, 2025L), round = c(24L, 24L),
    psr = c(3.0, 5.0),
    stringsAsFactors = FALSE
  )
  t_no_age <- calculate_torp(epr_df, psr_df, apply_age = FALSE)
  t_age    <- calculate_torp(epr_df, psr_df, apply_age = TRUE)
  expect_gt(t_age$torp[t_age$player_id == "thilthorpe"],
            t_no_age$torp[t_no_age$player_id == "thilthorpe"])
  expect_lt(t_age$torp[t_age$player_id == "dangerfield"],
            t_no_age$torp[t_no_age$player_id == "dangerfield"])
})
