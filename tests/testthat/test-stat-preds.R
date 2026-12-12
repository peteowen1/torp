# Tests for forecast_player_stats() in R/stat_preds.R

test_that("forecast_player_stats uses cond_tog_rating with SUB -> 0.33 and supports clearances and inside50s", {
  skills <- data.table::data.table(
    player_id = c("P1", "P2", "P3"),
    player_name = c("Mid Star", "Named Sub", "Emergency"),
    season = 2026L,
    round = 10L,
    pos_group = c("MIDFIELDER", "MEDIUM_FORWARD", "KEY_DEFENDER"),
    cond_tog_rating = c(0.85, 0.78, 0.82),
    pred_tog = c(0.40, 0.20, 0.10), # unconditional pred_tog must be ignored!
    disposals_rating = c(30, 18, 14),
    clearances_rating = c(8.0, 2.0, 0.5),
    inside50s_rating = c(6.0, 4.0, 1.0)
  )
  lineup <- data.table::data.table(
    player_id = c("P1", "P2", "P3"),
    season = 2026L,
    round = 10L,
    lineup_position = c("C", "SUB", "EMERG")
  )

  out <- forecast_player_stats(
    skills,
    stats = c("disposals", "clearances", "inside50s"),
    lineup = lineup
  )

  expect_s3_class(out, "data.table")
  expect_equal(out$exp_tog, c(0.85, 0.33, 0.0))
  # P1 uses cond_tog_rating (0.85), never unconditional pred_tog (0.40)
  expect_equal(out[player_id == "P1"]$pred_disposals, 30 * 0.85)
  expect_equal(out[player_id == "P1"]$pred_clearances, 8.0 * 0.85)
  expect_equal(out[player_id == "P1"]$pred_inside50s, 6.0 * 0.85)
  # P2 (SUB) uses 0.33
  expect_equal(out[player_id == "P2"]$pred_disposals, 18 * 0.33)
  expect_equal(out[player_id == "P2"]$pred_clearances, 2.0 * 0.33)
  expect_equal(out[player_id == "P2"]$pred_inside50s, 4.0 * 0.33)
  # P3 (EMERG) gets 0
  expect_equal(out[player_id == "P3"]$pred_disposals, 0)
  expect_equal(out[player_id == "P3"]$pred_clearances, 0)
  expect_equal(out[player_id == "P3"]$pred_inside50s, 0)
})

test_that("forecast_player_stats refuses unconditional pred_tog without cond_tog_rating", {
  bad_skills <- data.table::data.table(
    player_id = "P1",
    pred_tog = 0.45,
    disposals_rating = 25
  )
  expect_error(
    forecast_player_stats(bad_skills, stats = "disposals"),
    "unconditional.*pred_tog|cond_tog_rating"
  )
})

test_that("STAT_PRED_CORE_STATS includes clearances and inside50s alongside all 12 base stats", {
  expect_equal(length(torp:::STAT_PRED_CORE_STATS), 14L)
  expect_true(all(c("clearances", "inside50s", "disposals", "goals", "tackles") %in% torp:::STAT_PRED_CORE_STATS))
})
