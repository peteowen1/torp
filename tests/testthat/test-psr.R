# Tests for calculate_psr()

# Since 2026-07-29 calculate_psr() centres on the LISTED taxonomy and aborts
# rather than silently falling back (see PSR_CENTRE_ON_LISTED). These fixtures
# use synthetic player_ids that match no real roster, so supply the key here.
# Mapping each distinct pos_group to a distinct listed label preserves the exact
# partition these tests were written against, so every assertion below still
# measures what it originally measured.
.listed_for <- function(skills) {
  lab <- c("MIDFIELDER", "MEDIUM_FORWARD", "MEDIUM_DEFENDER",
           "KEY_FORWARD", "KEY_DEFENDER", "RUCK")
  pos <- if (is.null(skills$pos_group)) {
    # No pos_group: the old code centred these fixtures as ONE global group, so
    # give every player the same listed label to preserve that partition.
    rep(lab[1], length(skills$player_id))
  } else {
    pg <- as.character(skills$pos_group)
    lab[match(pg, unique(pg))]
  }
  data.frame(player_id = skills$player_id, position = pos,
             stringsAsFactors = FALSE)
}

test_that("calculate_psr returns expected structure", {
  skills <- data.table::data.table(
    player_id = c("P1", "P2", "P3"),
    player_name = c("Alice", "Bob", "Carol"),
    season = 2025L,
    round = 1L,
    pos_group = c("mid", "fwd", "def"),
    kicks_rating = c(10, 5, 8),
    handballs_rating = c(6, 3, 7)
  )

  coef_df <- data.frame(
    stat_name = c("kicks", "handballs"),
    beta = c(0.5, 0.3),
    stringsAsFactors = FALSE
  )

  result <- calculate_psr(skills, coef_df, listed_pos = .listed_for(skills))

  expect_s3_class(result, "data.table")
  expect_true("psr" %in% names(result))
  expect_true("psr_raw" %in% names(result))
  expect_true("player_id" %in% names(result))
  expect_equal(nrow(result), 3)
})

test_that("calculate_psr applies coefficients correctly", {
  skills <- data.table::data.table(
    player_id = c("P1", "P2"),
    player_name = c("Alice", "Bob"),
    season = 2025L,
    round = 1L,
    kicks_rating = c(10, 0),
    handballs_rating = c(0, 5)
  )

  coef_df <- data.frame(
    stat_name = c("kicks", "handballs"),
    beta = c(2, 3),
    stringsAsFactors = FALSE
  )

  result <- calculate_psr(skills, coef_df, center = FALSE)

  # P1: 10*2 + 0*3 = 20
  expect_equal(result[player_id == "P1"]$psr, 20 * PSV_POINTS_SCALE)
  # P2: 0*2 + 5*3 = 15
  expect_equal(result[player_id == "P2"]$psr, 15 * PSV_POINTS_SCALE)
})

test_that("calculate_psr centers by default", {
  skills <- data.table::data.table(
    player_id = c("P1", "P2"),
    player_name = c("Alice", "Bob"),
    season = 2025L,
    round = 1L,
    kicks_rating = c(10, 0)
  )

  coef_df <- data.frame(
    stat_name = "kicks",
    beta = 1,
    stringsAsFactors = FALSE
  )

  result <- calculate_psr(skills, coef_df, center = TRUE, listed_pos = .listed_for(skills))

  # Raw: P1=10, P2=0; mean=5; centered: P1=5, P2=-5
  expect_equal(result[player_id == "P1"]$psr, 5 * PSV_POINTS_SCALE)
  expect_equal(result[player_id == "P2"]$psr, -5 * PSV_POINTS_SCALE)
  # psr_raw should be uncentered
  expect_equal(result[player_id == "P1"]$psr_raw, 10 * PSV_POINTS_SCALE)
})

test_that("calculate_psr handles SD normalization", {
  skills <- data.table::data.table(
    player_id = "P1",
    player_name = "Alice",
    season = 2025L,
    round = 1L,
    kicks_rating = 10
  )

  coef_df <- data.frame(
    stat_name = "kicks",
    beta = 2,
    sd = 5,
    stringsAsFactors = FALSE
  )

  result <- calculate_psr(skills, coef_df, center = FALSE)

  # 10/5 * 2 = 4

  expect_equal(result$psr, 4 * PSV_POINTS_SCALE)
})

test_that("calculate_psr handles missing stat rating columns gracefully", {
  skills <- data.table::data.table(
    player_id = "P1",
    player_name = "Alice",
    season = 2025L,
    round = 1L,
    kicks_rating = 10
  )

  coef_df <- data.frame(
    stat_name = c("kicks", "nonexistent"),
    beta = c(1, 1),
    stringsAsFactors = FALSE
  )

  expect_warning(
    result <- calculate_psr(skills, coef_df, center = FALSE),
    "not found"
  )
  # Should still compute for available columns
  expect_equal(result$psr, 10 * PSV_POINTS_SCALE)
})

test_that("calculate_psr errors on missing required coef_df columns", {
  skills <- data.table::data.table(player_id = "P1", kicks_rating = 10)
  bad_coef <- data.frame(stat = "kicks", value = 1)

  expect_error(calculate_psr(skills, bad_coef), "stat_name")
})

test_that("calculate_psr handles all-zero coefficients", {
  skills <- data.table::data.table(
    player_id = "P1",
    player_name = "Alice",
    season = 2025L,
    round = 1L,
    kicks_rating = 10
  )

  coef_df <- data.frame(stat_name = "kicks", beta = 0)

  expect_warning(
    result <- calculate_psr(skills, coef_df, listed_pos = .listed_for(skills)),
    "zero"
  )
  expect_equal(result$psr, 0)
})

test_that("calculate_psr treats NA stat ratings as zero", {
  skills <- data.table::data.table(
    player_id = c("P1", "P2"),
    player_name = c("Alice", "Bob"),
    season = 2025L,
    round = 1L,
    kicks_rating = c(10, NA_real_)
  )

  coef_df <- data.frame(stat_name = "kicks", beta = 1)

  result <- calculate_psr(skills, coef_df, center = FALSE)

  expect_equal(result[player_id == "P1"]$psr, 10 * PSV_POINTS_SCALE)
  expect_equal(result[player_id == "P2"]$psr, 0)
})


# ==========================================================================
# Tests for calculate_psv()

# calculate_psv() aborts since 2026-07-29 when centring is requested but the
# frame has no position_group -- it used to skip centring in silence. These
# fixtures predate that and are about PSV structure/TOG, not positions, so give
# every row the SAME group: one global group reproduces the old global-mean
# fallback exactly, leaving every assertion below measuring what it always did.
.with_pos <- function(d) {
  d <- data.table::copy(data.table::as.data.table(d))
  if (!"position_group" %in% names(d)) d[, position_group := "MIDFIELDER"]
  d
}

# ==========================================================================

test_that("calculate_psv returns expected structure", {
  stats <- data.table::data.table(
    player_id = c("P1", "P2", "P3"),
    player_name = c("Alice", "Bob", "Carol"),
    season = 2025L,
    round = 1L,
    match_id = c("M1", "M2", "M3"),
    team = c("A", "B", "C"),
    tog = c(0.9, 0.8, 0.75),
    kicks = c(12, 8, 10),
    handballs = c(6, 10, 5)
  )

  coef_df <- data.frame(
    stat_name = c("kicks", "handballs"),
    beta = c(0.5, 0.3),
    stringsAsFactors = FALSE
  )

  result <- calculate_psv(.with_pos(stats), coef_df)

  expect_s3_class(result, "data.table")
  expect_true(all(c("psv", "psv_p80", "psv_raw") %in% names(result)))
  expect_true("player_id" %in% names(result))
  expect_equal(nrow(result), 3)
})

test_that("calculate_psv applies TOG adjustment to rate stats", {
  stats <- data.table::data.table(
    player_id = c("P1", "P2"),
    player_name = c("Alice", "Bob"),
    season = 2025L, round = 1L,
    match_id = c("M1", "M2"),
    tog = c(1.0, 0.5),
    kicks = c(10, 10)
  )

  coef_df <- data.frame(stat_name = "kicks", beta = 1, stringsAsFactors = FALSE)

  result <- calculate_psv(stats, coef_df, center = FALSE)

  # psv_p80 is the per-full-game rate: P1: 10/1.0 = 10; P2: 10/0.5 = 20
  expect_equal(result[player_id == "P1"]$psv_p80, 10 * PSV_POINTS_SCALE)
  expect_equal(result[player_id == "P2"]$psv_p80, 20 * PSV_POINTS_SCALE)
  # psv is the per-game value (psv_p80 * tog): P1: 10*1.0 = 10; P2: 20*0.5 = 10
  expect_equal(result[player_id == "P1"]$psv, 10 * PSV_POINTS_SCALE)
  expect_equal(result[player_id == "P2"]$psv, 10 * PSV_POINTS_SCALE)
})

test_that("calculate_psv excludes efficiency stats and bounces", {
  stats <- data.table::data.table(
    player_id = "P1",
    player_name = "Alice",
    season = 2025L, round = 1L,
    match_id = "M1",
    tog = 1.0,
    kicks = 10,
    disposal_efficiency = 70,
    bounces = 5
  )

  coef_df <- data.frame(
    stat_name = c("kicks", "disposal_efficiency", "bounces"),
    beta = c(1, 1, -1),
    stringsAsFactors = FALSE
  )

  result <- calculate_psv(stats, coef_df, center = FALSE)

  # Only kicks should contribute (efficiency + bounces excluded)
  expect_equal(result$psv, 10 * PSV_POINTS_SCALE)
})

test_that("calculate_psv handles SD normalization", {
  stats <- data.table::data.table(
    player_id = "P1",
    player_name = "Alice",
    season = 2025L, round = 1L,
    match_id = "M1",
    tog = 1.0,
    kicks = 10
  )

  coef_df <- data.frame(stat_name = "kicks", beta = 2, sd = 5, stringsAsFactors = FALSE)

  result <- calculate_psv(stats, coef_df, center = FALSE)

  # 10/1.0 (tog adj) / 5 (sd) * 2 (beta) = 4
  expect_equal(result$psv, 4 * PSV_POINTS_SCALE)
})

test_that("calculate_psv centers within round by default", {
  stats <- data.table::data.table(
    player_id = c("P1", "P2"),
    player_name = c("Alice", "Bob"),
    season = 2025L, round = 1L,
    match_id = c("M1", "M2"),
    tog = c(1.0, 1.0),
    kicks = c(10, 0)
  )

  coef_df <- data.frame(stat_name = "kicks", beta = 1, stringsAsFactors = FALSE)

  result <- calculate_psv(.with_pos(stats), coef_df, center = TRUE)

  # Raw: P1=10, P2=0; mean=5; centered: P1=5, P2=-5
  expect_equal(result[player_id == "P1"]$psv, 5 * PSV_POINTS_SCALE)
  expect_equal(result[player_id == "P2"]$psv, -5 * PSV_POINTS_SCALE)
})

test_that("calculate_psv_components ensures osv + dsv = psv", {
  stats <- data.table::data.table(
    player_id = c("P1", "P2", "P3"),
    player_name = c("Alice", "Bob", "Carol"),
    season = 2025L, round = 1L,
    match_id = c("M1", "M2", "M3"),
    tog = c(0.9, 0.8, 1.0),
    kicks = c(12, 8, 10),
    tackles = c(5, 3, 7)
  )

  margin_coef <- data.frame(stat_name = c("kicks", "tackles"), beta = c(0.5, 0.3))
  off_coef <- data.frame(stat_name = c("kicks", "tackles"), beta = c(0.8, 0.1))
  def_coef <- data.frame(stat_name = c("kicks", "tackles"), beta = c(0.1, 0.7))

  result <- calculate_psv_components(stats, margin_coef, off_coef, def_coef,
                                      center = FALSE)

  expect_true(all(c("psv", "osv", "dsv") %in% names(result)))
  expect_equal(result$osv + result$dsv, result$psv, tolerance = 1e-10)
})

test_that("calculate_psv: psv is per-game (psv_p80 * tog) for low- and full-TOG players (issue #80)", {
  # One low-TOG player and one full-TOG player with identical full-game
  # production. psv_p80 (the centered per-80 rate) should be equal for both,
  # while psv (the per-game value) must be scaled down by the low-TOG player's
  # actual time on ground.
  stats <- data.table::data.table(
    player_id = c("LOW", "FULL"),
    player_name = c("LowTog", "FullTog"),
    season = 2025L, round = 1L,
    match_id = c("M1", "M1"),
    lineup_position = c("MID", "MID"),
    tog = c(0.10, 1.00),
    kicks = c(1, 10) # same per-80 rate: 1/0.1 = 10, 10/1.0 = 10
  )

  coef_df <- data.frame(stat_name = "kicks", beta = 1, stringsAsFactors = FALSE)

  result <- calculate_psv(.with_pos(stats), coef_df, center = TRUE)

  low <- result[player_id == "LOW"]
  full <- result[player_id == "FULL"]

  # Identical per-80 rate -> identical centered psv_p80 (both zero after
  # centering within the single MID position group).
  expect_equal(low$psv_p80, full$psv_p80)

  # Per-game psv == psv_p80 * tog for every player.
  expect_equal(result$psv, result$psv_p80 * result$tog, tolerance = 1e-10)

  # The low-TOG per-game value is 10x smaller than its per-80 extrapolation
  # would be (0.10 tog), which is the core of the bug being fixed.
  expect_equal(low$psv, low$psv_p80 * 0.10, tolerance = 1e-10)
})

test_that("calculate_psv_components emits *_p80 columns and osv/dsv per-game (issue #80)", {
  stats <- data.table::data.table(
    player_id = c("P1", "P2"),
    player_name = c("Alice", "Bob"),
    season = 2025L, round = 1L,
    match_id = c("M1", "M1"),
    lineup_position = c("MID", "FWD"),
    tog = c(0.50, 1.00),
    kicks = c(6, 10),
    tackles = c(2, 4)
  )

  margin_coef <- data.frame(stat_name = c("kicks", "tackles"), beta = c(0.5, 0.3))
  off_coef <- data.frame(stat_name = c("kicks", "tackles"), beta = c(0.8, 0.1))
  def_coef <- data.frame(stat_name = c("kicks", "tackles"), beta = c(0.1, 0.7))

  result <- calculate_psv_components(.with_pos(stats), margin_coef, off_coef,
                                     def_coef, center = TRUE)

  expect_true(all(c("psv_p80", "osv_p80", "dsv_p80",
                    "psv", "osv", "dsv") %in% names(result)))
  # Decomposition holds on both scales.
  expect_equal(result$osv_p80 + result$dsv_p80, result$psv_p80, tolerance = 1e-10)
  expect_equal(result$osv + result$dsv, result$psv, tolerance = 1e-10)
  # Per-game columns are *_p80 * tog.
  expect_equal(result$osv, result$osv_p80 * result$tog, tolerance = 1e-10)
  expect_equal(result$dsv, result$dsv_p80 * result$tog, tolerance = 1e-10)
})

test_that("calculate_psv excludes efficiency stats, bounces, and availability stats", {
  stats <- data.table::data.table(
    player_id = "P1",
    player_name = "Alice",
    season = 2025L, round = 1L,
    match_id = "M1",
    tog = 1.0,
    kicks = 10,
    disposal_efficiency = 70,
    goal_accuracy = 50,
    bounces = 5,
    cond_tog = 0.8
  )

  # Coefficients for all stats including excluded ones
  coef_df <- data.frame(
    stat_name = c("kicks", "disposal_efficiency", "goal_accuracy", "bounces", "cond_tog"),
    beta = c(1, 1, 1, -1, 1),
    stringsAsFactors = FALSE
  )

  result <- calculate_psv(stats, coef_df, center = FALSE)

  # Only kicks (10/1.0 = 10) should contribute — all others excluded
  expect_equal(result$psv, 10 * PSV_POINTS_SCALE)
})

test_that("calculate_psv: a missing TOG is treated as a full game, not NA (review B74)", {
  # P3 has NA tog. The rate path already treated that as 1; the centring weight
  # and the per-game multiplier used pmax(NA, 0.1) = NA, which NA'd the whole
  # role group's weighted mean and P3's own psv.
  stats <- data.table::data.table(
    player_id = c("P1", "P2", "P3"),
    player_name = c("A", "B", "C"),
    season = 2025L, round = 1L,
    match_id = c("M1", "M1", "M1"),
    tog = c(1.0, 0.5, NA_real_),
    kicks = c(10, 4, 7)
  )
  coef_df <- data.frame(stat_name = "kicks", beta = 1, stringsAsFactors = FALSE)
  res <- calculate_psv(.with_pos(stats), coef_df, center = TRUE)
  expect_false(anyNA(res$psv_p80))
  expect_false(anyNA(res$psv))
  # NA tog behaves exactly like tog = 1 in rate, weight and multiplier.
  stats1 <- data.table::copy(stats)[player_id == "P3", tog := 1.0]
  res1 <- calculate_psv(.with_pos(stats1), coef_df, center = TRUE)
  expect_equal(res$psv_p80, res1$psv_p80)
  expect_equal(res$psv, res1$psv)
})

test_that(".psv_tog_rate / .psv_tog_mult keep the existing handling of valid and zero TOG", {
  tog <- c(NA, -1, 0, 0.05, 0.5, 1)
  expect_equal(.psv_tog_rate(tog), c(1, 1, 1, 0.05, 0.5, 1))
  # 0 and below keep the 0.1 floor in the multiplier; only NA maps to 1.
  expect_equal(.psv_tog_mult(tog), c(1, 0.1, 0.1, 0.1, 0.5, 1))
})

test_that(".attach_listed_pos takes the LATEST listing by season, whatever the row order (review B75)", {
  dt <- data.table::data.table(player_id = c("P1", "P2"), season = 2026L)
  # P1 was a ruck in 2024 and a midfielder in 2025; the 2025 row comes FIRST.
  lp_shuffled <- data.frame(player_id = c("P1", "P1", "P2"), season = c(2025L, 2024L, 2025L),
                            position_group = c("MIDFIELDER", "RUCK", "KEY_FORWARD"),
                            stringsAsFactors = FALSE)
  lp_sorted <- lp_shuffled[order(lp_shuffled$player_id, lp_shuffled$season), ]
  a <- .attach_listed_pos(data.table::copy(dt), lp_shuffled, center = TRUE, centre_on_listed = TRUE)
  b <- .attach_listed_pos(data.table::copy(dt), lp_sorted,   center = TRUE, centre_on_listed = TRUE)
  expect_equal(a$.listed_bucket, b$.listed_bucket)
  expect_equal(a$.listed_bucket[a$player_id == "P1"], .collapse_listed_position("MIDFIELDER"))
})

test_that("explain_player_plays: match_id actually filters the play-by-play (review B79)", {
  # `dt[dt$match_id %in% match_id]` compared the column with itself and kept
  # every row, so the match_id argument never filtered anything.
  pbp <- data.table::data.table(
    match_id = rep(c("M1", "M2"), each = 4),
    display_order = rep(1:4, 2),
    period = 1L,
    round_week = rep(c("01", "02"), each = 4),
    player_id = "OTHER", lead_player_id = "CD_I1",
    pos_team = 1L, delta_epv = c(0.5, -0.2, 0.3, 0.1, 1, 1, 1, 1),
    lead_desc_tot = "Kick"
  )
  out <- NULL
  suppressMessages(utils::capture.output(
    out <- explain_player_plays("CD_I1", season = 2026L, match_id = "M1",
                                top_n = 1, pbp_data = pbp)
  ))
  expect_equal(unique(out$as_receiver$match_id), "M1")
  expect_equal(nrow(out$as_receiver), 4L)
  expect_error(
    suppressMessages(utils::capture.output(
      explain_player_plays("CD_I1", season = 2026L, match_id = "NOPE", pbp_data = pbp))),
    "No play-by-play rows")
})

test_that("explain_player_game resolves coefficients by comp and warns when the EPV load fails (review B76/B77/B78)", {
  td <- withr::local_tempdir()
  utils::write.csv(data.frame(stat_name = "kicks", beta = 2, sd = 1), file.path(td, "psr_coefficients_aflw.csv"), row.names = FALSE)
  utils::write.csv(data.frame(stat_name = "kicks", beta = 1, sd = 1), file.path(td, "osr_coefficients_aflw.csv"), row.names = FALSE)
  utils::write.csv(data.frame(stat_name = "kicks", beta = 1, sd = 1), file.path(td, "dsr_coefficients_aflw.csv"), row.names = FALSE)
  seen_comp <- NULL
  local_mocked_bindings(
    .find_psr_coef_path = function(coef_file = "psr_coefficients.csv", comp = "AFLM") {
      seen_comp <<- comp
      file.path(td, .comp_coef_filename(coef_file, comp))
    },
    load_player_game_ratings = function(...) stop("release down")
  )
  ps <- data.table::data.table(player_id = "P1", match_id = "CD_M20260140102",
                               player_name = "A", tog = 0.5, kicks = 10)
  warned <- NULL
  out <- withCallingHandlers(
    suppressMessages(utils::capture.output(
      res <- explain_player_game("P1", "CD_M20260140102", player_stats = ps,
                                 season = 2026L, comp = "AFLW"))),
    warning = function(w) { warned <<- c(warned, conditionMessage(w)); invokeRestart("muffleWarning") }
  )
  expect_equal(seen_comp, "AFLW")
  # B76: the swallowed load error is now reported.
  expect_true(any(grepl("failed to load", warned)))
  # AFLW coefficient set was used (beta 2), osv/dsv decomposition found via the
  # comp-qualified filenames. rate = 10 / 0.5 = 20; psv = 20 * 2.
  expect_equal(res$psv$psv, 40)
  expect_true(all(c("osv", "dsv") %in% names(res$psv)))
  # Per-game (not per80) multiplies by the production TOG multiplier (0.5).
  out2 <- suppressWarnings(suppressMessages(utils::capture.output(
    res2 <- explain_player_game("P1", "CD_M20260140102", player_stats = ps,
                                season = 2026L, per80 = FALSE, comp = "AFLW"))))
  expect_equal(res2$psv$psv, 20)
})

test_that("shipped dsr_coefficients.csv restricts DSR to defensive stats with clean signs", {
  dsr_path <- torp:::.find_psr_coef_path("dsr_coefficients.csv", comp = "AFLM")
  expect_true(nzchar(dsr_path) && file.exists(dsr_path))
  dsr <- utils::read.csv(dsr_path, stringsAsFactors = FALSE)
  nz <- dsr[dsr$beta != 0, , drop = FALSE]
  expect_gt(nrow(nz), 0L)
  # Offensive territory/scoring stats must have zero DSR weight
  off_stats <- c("inside50s", "marks_inside50", "goals", "behinds",
                 "shots_at_goal", "score_involvements", "contested_possessions")
  expect_true(all(dsr$beta[dsr$stat_name %in% off_stats] == 0))
  # Positive defensive stats >= 0, negative defensive stats <= 0
  pos_def <- c("intercepts", "intercept_marks", "spoils", "one_percenters", "tackles", "rebound50s")
  neg_def <- c("contest_def_losses", "frees_against")
  expect_true(all(dsr$beta[dsr$stat_name %in% pos_def] >= 0))
  expect_true(all(dsr$beta[dsr$stat_name %in% neg_def] <= 0))
  expect_gt(dsr$beta[dsr$stat_name == "intercepts"], 0)
  expect_gt(dsr$beta[dsr$stat_name == "one_percenters"], 0)
  expect_lt(dsr$beta[dsr$stat_name == "contest_def_losses"], 0)
})

test_that("calculate_psr_components preserves osr + dsr = psr without inflating low-SD component groups", {
  skills <- data.table::data.table(
    player_id = paste0("P", 1:6),
    player_name = paste0("Player", 1:6),
    season = 2026L,
    round = 1L,
    pos_group = c("KEY_FORWARD", "KEY_FORWARD", "KEY_FORWARD",
                  "KEY_DEFENDER", "KEY_DEFENDER", "KEY_DEFENDER"),
    wt_80s = rep(10, 6),
    goals_rating = c(3.0, 2.0, 1.0, 0.2, 0.05, 0.0),
    intercepts_rating = c(0.1, 0.0, 0.0, 8.0, 5.0, 2.0)
  )
  psr_c <- data.frame(stat_name = c("goals", "intercepts"), beta = c(1, 1), sd = c(1, 1))
  osr_c <- data.frame(stat_name = c("goals", "intercepts"), beta = c(1, 0), sd = c(1, 1))
  dsr_c <- data.frame(stat_name = c("goals", "intercepts"), beta = c(0, 1), sd = c(1, 1))
  res <- calculate_psr_components(skills, psr_c, osr_c, dsr_c, center = TRUE, psr_centre = "career")
  expect_equal(res$osr + res$dsr, res$psr, tolerance = 1e-12)
  # P4 (elite defender with 8 intercepts) must outrank P1 (forward with 0.1 intercepts) on DSR
  expect_gt(res[player_id == "P4"]$dsr, res[player_id == "P1"]$dsr)
  # P1 (elite forward with 3 goals) must outrank P4 (defender with 0.2 goals) on OSR
  expect_gt(res[player_id == "P1"]$osr, res[player_id == "P4"]$osr)
})

test_that("shipped psr_coefficients.csv satisfies schema compatibility and exact Home<->Away antisymmetry", {
  psr_path <- torp:::.find_psr_coef_path("psr_coefficients.csv", comp = "AFLM")
  osr_path <- torp:::.find_psr_coef_path("osr_coefficients.csv", comp = "AFLM")
  dsr_path <- torp:::.find_psr_coef_path("dsr_coefficients.csv", comp = "AFLM")
  expect_true(nzchar(psr_path) && file.exists(psr_path))
  expect_true(nzchar(osr_path) && file.exists(osr_path))
  expect_true(nzchar(dsr_path) && file.exists(dsr_path))

  psr_c <- utils::read.csv(psr_path, stringsAsFactors = FALSE)
  osr_c <- utils::read.csv(osr_path, stringsAsFactors = FALSE)
  dsr_c <- utils::read.csv(dsr_path, stringsAsFactors = FALSE)

  # Exact schema compatibility with calculate_psr() and OSR/DSR siblings
  expect_identical(names(psr_c), c("stat_name", "beta", "sd"))
  expect_identical(psr_c$stat_name, osr_c$stat_name)
  expect_identical(psr_c$stat_name, dsr_c$stat_name)
  expect_false("bounces" %in% psr_c$stat_name)
  expect_true(all(is.finite(psr_c$beta)))
  expect_true(all(is.finite(psr_c$sd) & psr_c$sd > 0))
  expect_gt(sum(psr_c$beta != 0), 5L)

  # Exact Home<->Away antisymmetry: swapping home and away lineups negates
  # the team-level PSR margin contribution to machine precision, and pooled
  # single-team SD standardization is invariant to swapping home and away.
  set.seed(123)
  stats_vec <- psr_c$stat_name
  mk_team <- function(prefix, n_players = 22L) {
    dt <- data.table::data.table(
      player_id = paste0(prefix, seq_len(n_players)),
      player_name = paste0(prefix, seq_len(n_players)),
      season = 2026L,
      round = 1L,
      pos_group = rep(c("MIDFIELDER", "KEY_FORWARD", "MEDIUM_FORWARD",
                        "KEY_DEFENDER", "MEDIUM_DEFENDER", "RUCK"),
                      length.out = n_players),
      wt_80s = rep(12, n_players)
    )
    for (st in stats_vec) {
      dt[, (paste0(st, "_rating")) := stats::rnorm(n_players, mean = 0, sd = 1)]
    }
    dt
  }
  home_dt <- mk_team("H")
  away_dt <- mk_team("A")

  # Team margin contribution via calculate_psr(center = FALSE)
  home_sum <- sum(calculate_psr(home_dt, psr_c, center = FALSE)$psr_raw)
  away_sum <- sum(calculate_psr(away_dt, psr_c, center = FALSE)$psr_raw)
  margin_ha <- home_sum - away_sum
  margin_ah <- away_sum - home_sum
  expect_equal(margin_ha, -margin_ah, tolerance = 1e-12)

  # Direct antisymmetric diff matrix (H - A) / sd matches team sum diff * PSV_POINTS_SCALE
  rcols <- paste0(stats_vec, "_rating")
  h_tot <- colSums(as.matrix(home_dt[, rcols, with = FALSE]))
  a_tot <- colSums(as.matrix(away_dt[, rcols, with = FALSE]))
  direct_ha <- sum(((h_tot - a_tot) / psr_c$sd) * psr_c$beta) * PSV_POINTS_SCALE
  direct_ah <- sum(((a_tot - h_tot) / psr_c$sd) * psr_c$beta) * PSV_POINTS_SCALE
  expect_equal(direct_ha, margin_ha, tolerance = 1e-12)
  expect_equal(direct_ha, -direct_ah, tolerance = 1e-12)

  # Pooled single-team SD is strictly symmetric under Home<->Away swap
  H_mat <- matrix(stats::rnorm(100 * 4), nrow = 100)
  A_mat <- matrix(stats::rnorm(100 * 4), nrow = 100)
  sd_ha <- apply(rbind(H_mat, A_mat), 2, stats::sd)
  sd_ah <- apply(rbind(A_mat, H_mat), 2, stats::sd)
  expect_equal(sd_ha, sd_ah, tolerance = 1e-15)

  # Full calculate_psr_components() round-trip with shipped CSVs preserves osr + dsr == psr
  both_dt <- data.table::rbindlist(list(home_dt, away_dt))
  comp <- calculate_psr_components(both_dt, psr_c, osr_c, dsr_c, center = TRUE, psr_centre = "career")
  expect_false(anyNA(comp$psr))
  expect_equal(comp$osr + comp$dsr, comp$psr, tolerance = 1e-12)
})
