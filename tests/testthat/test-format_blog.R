# --- format_predictions_blog() ---

.mock_preds <- function() {
  tibble::tibble(
    season = c(2026L, 2026L),
    round = c(5L, 5L),
    home_team = c("Carlton Blues", "Essendon Bombers"),
    away_team = c("Essendon Bombers", "Collingwood Magpies"),
    home_epr = c(10.0, 8.0),
    away_epr = c(8.0, 12.0),
    pred_margin = c(5.0, -3.0),
    home_win_prob = c(0.62, 0.38),
    pred_total = c(180.0, 175.0),
    actual_margin = c(NA_real_, NA_real_),
    start_time = as.POSIXct(c("2026-04-20 19:30:00", "2026-04-21 19:30:00"),
                             tz = "UTC"),
    venue = c("M.C.G.", "M.C.G.")
  )
}

test_that("format_predictions_blog outputs the canonical schema in order", {
  out <- format_predictions_blog(.mock_preds())
  expect_identical(names(out), PREDICTIONS_BLOG_COLS)
  expect_equal(nrow(out), 2)
})

test_that("format_predictions_blog aborts on missing core column", {
  bad <- .mock_preds() |> dplyr::select(-home_team)
  expect_error(
    format_predictions_blog(bad),
    regexp = "home_team"
  )
})

test_that("format_predictions_blog NA-fills xscore when xg is NULL", {
  out <- format_predictions_blog(.mock_preds(), xg = NULL)
  expect_true(all(is.na(out$xscore_home)))
  expect_true(all(is.na(out$xscore_away)))
  expect_type(out$xscore_home, "double")
})

test_that("format_predictions_blog warns when xg is non-NULL but empty", {
  empty_xg <- tibble::tibble(
    season = integer(), round = integer(),
    home_team = character(), away_team = character(),
    xscore_home = double(), xscore_away = double()
  )
  expect_warning(
    out <- format_predictions_blog(.mock_preds(), xg = empty_xg),
    regexp = "non-NULL but empty"
  )
  expect_true(all(is.na(out$xscore_home)))
})

test_that("format_predictions_blog joins xscore lookup correctly", {
  xg <- tibble::tibble(
    season = 2026L,
    round = 5L,
    home_team = "Carlton Blues",
    away_team = "Essendon Bombers",
    xscore_home = 91.5,
    xscore_away = 88.0
  )
  expect_warning(out <- format_predictions_blog(.mock_preds(), xg = xg), "no matching xg row")
  joined <- out[out$home_team == "Carlton Blues" &
                  out$away_team == "Essendon Bombers", ]
  expect_equal(joined$xscore_home, 91.5)
  expect_equal(joined$xscore_away, 88.0)
  # Second match had no xg row -> NA
  missing_match <- out[out$home_team == "Essendon Bombers", ]
  expect_true(is.na(missing_match$xscore_home))
})

test_that("format_predictions_blog warns when xg joins zero rows", {
  # Mismatched season -> zero matches join. Should warn rather than silently
  # ship all-NA xscores.
  xg <- tibble::tibble(
    season = 2025L,
    round = 5L,
    home_team = "Carlton Blues",
    away_team = "Essendon Bombers",
    xscore_home = 91.5,
    xscore_away = 88.0
  )
  expect_warning(
    format_predictions_blog(.mock_preds(), xg = xg),
    regexp = "[Zz]ero xg rows joined"
  )
})

test_that("format_predictions_blog fails on xg with missing columns", {
  bad_xg <- tibble::tibble(
    season = 2026L, round = 5L,
    home_team = "Carlton Blues", away_team = "Essendon Bombers",
    xscore_home = 91.5  # missing xscore_away
  )
  expect_error(
    format_predictions_blog(.mock_preds(), xg = bad_xg),
    regexp = "xscore_away"
  )
})


# --- xg_to_blog_lookup() ---

test_that("xg_to_blog_lookup reshapes xg into canonical lookup schema", {
  # Match ID layout: CD_M{YYYY}{CCC}{RR}{XX} — positions 12-13 encode round.
  # CD_M20260140501 = round 05, match 01 of 2026 AFL (comp 014).
  xg <- tibble::tibble(
    match_id = c("CD_M20260140501", "CD_M20260140601"),
    home_team = c("Carlton", "Essendon"),
    away_team = c("Essendon", "Collingwood"),
    home_xscore = c(91.56, 77.12),
    away_xscore = c(88.01, 105.44)
  )
  out <- xg_to_blog_lookup(xg, 2026)
  expect_identical(names(out),
                   c("season", "round", "home_team", "away_team",
                     "xscore_home", "xscore_away"))
  expect_equal(out$season, c(2026L, 2026L))
  expect_equal(out$round, c(5L, 6L))
  # Team names canonicalised via torp_replace_teams()
  expect_equal(out$home_team[1], "Carlton Blues")
  expect_equal(out$away_team[1], "Essendon Bombers")
  # xscore rounded to 1 dp
  expect_equal(out$xscore_home, c(91.6, 77.1))
  expect_equal(out$xscore_away, c(88.0, 105.4))
})

test_that("xg_to_blog_lookup returns NULL on NULL input", {
  expect_null(xg_to_blog_lookup(NULL, 2026))
})

test_that("xg_to_blog_lookup returns NULL with a warning on 0-row input", {
  empty_xg <- tibble::tibble(
    match_id = character(), home_team = character(), away_team = character(),
    home_xscore = double(), away_xscore = double()
  )
  expect_warning(out <- xg_to_blog_lookup(empty_xg, 2026), "0 rows")
  expect_null(out)
})

test_that("xg_to_blog_lookup aborts on missing column", {
  bad_xg <- tibble::tibble(
    match_id = "CD_M20260140501",
    home_team = "Carlton", away_team = "Essendon",
    home_xscore = 91.5  # missing away_xscore
  )
  expect_error(
    xg_to_blog_lookup(bad_xg, 2026),
    regexp = "away_xscore"
  )
})

test_that("xg_to_blog_lookup output joins cleanly against canonical preds", {
  # Short-form team names in xg (as from raw AFL API) should canonicalise so
  # the join against preds (already canonical) succeeds end-to-end.
  xg <- tibble::tibble(
    match_id = "CD_M20260140501",
    home_team = "Carlton",
    away_team = "Essendon",
    home_xscore = 91.5,
    away_xscore = 88.0
  )
  lookup <- xg_to_blog_lookup(xg, 2026)
  expect_warning(out <- format_predictions_blog(.mock_preds(), xg = lookup), "no matching xg row")
  joined <- out[out$home_team == "Carlton Blues", ]
  expect_equal(joined$xscore_home, 91.5)
})

test_that("format_predictions_blog warns on a partial xg join", {
  p <- .mock_preds()
  xg <- tibble::tibble(
    season = p$season[1], round = p$round[1],
    home_team = torp_replace_teams(p$home_team[1]),
    away_team = torp_replace_teams(p$away_team[1]),
    xscore_home = 90, xscore_away = 80
  )
  if (nrow(p) > 1) {
    expect_warning(out <- format_predictions_blog(p, xg = xg), "no matching xg row")
    expect_equal(nrow(out), nrow(p))
  }
})

test_that("format_predictions_blog aborts on duplicated xg keys", {
  p <- .mock_preds()
  xg <- tibble::tibble(
    season = p$season[1], round = p$round[1],
    home_team = torp_replace_teams(p$home_team[1]),
    away_team = torp_replace_teams(p$away_team[1]),
    xscore_home = c(90, 91), xscore_away = c(80, 81)
  )
  expect_error(format_predictions_blog(p, xg = xg), "duplicated")
})

test_that("xg_to_blog_lookup warns on unparseable match_id", {
  xg <- tibble::tibble(
    match_id = "bad", home_team = "Carlton", away_team = "Essendon",
    home_xscore = 91.5, away_xscore = 88.0
  )
  expect_warning(xg_to_blog_lookup(xg, 2026), "round")
})

# --- AFL model_version stamping (2027 lineage contract) ---

test_that("format_predictions_blog stamps AFL_MATCH_MODEL_VERSION by default and preserves explicit values", {
  expect_identical(AFL_MATCH_MODEL_VERSION, "torp_huber_ortho_v7")
  expect_equal(MATCH_BLEND_WEIGHT, 1.0)
  expect_true("model_version" %in% PREDICTIONS_BLOG_COLS)

  # Default stamping when input lacks model_version
  out_default <- format_predictions_blog(.mock_preds())
  expect_identical(out_default$model_version, rep("torp_huber_ortho_v7", nrow(out_default)))

  # Preserves non-empty explicit model_version and fills NA/blank with default
  p_mix <- .mock_preds()
  p_mix$model_version <- c("custom_v7_shadow", NA_character_)
  out_mix <- format_predictions_blog(p_mix)
  expect_identical(out_mix$model_version, c("custom_v7_shadow", "torp_huber_ortho_v7"))

  # Blank string is also filled with default
  p_blank <- .mock_preds()
  p_blank$model_version <- c("", "   ")
  out_blank <- format_predictions_blog(p_blank)
  expect_identical(out_blank$model_version, rep("torp_huber_ortho_v7", 2L))
})

test_that(".format_match_preds stamps model_version on formatted match predictions", {
  mk_row <- function(type, team_x, team_y, margin_sign) {
    tibble::tibble(
      season.x = 2026L, round_number.x = 5L, count.x = 23,
      match_id = "CD_M20260140501",
      team_type_fac.x = type,
      team_name.x = factor(team_x),
      epr.x = if (type == "home") 10 else 8,
      psr.x = if (type == "home") 1.0 else 0.8,
      team_name.y = factor(team_y),
      epr.y = if (type == "home") 8 else 10,
      psr.y = if (type == "home") 0.8 else 1.0,
      pred_tot_xscore = 178,
      pred_score_diff = 12 * margin_sign,
      pred_win = if (type == "home") 0.64 else 0.36,
      score_diff = 10 * margin_sign,
      local_start_time_str = "2026-04-20 19:30:00 AEST",
      utc_start_time = "2026-04-20T09:30:00.000+0000",
      venue.x = "M.C.G."
    )
  }
  df_in <- dplyr::bind_rows(
    mk_row("home", "Carlton Blues", "Essendon Bombers", 1),
    mk_row("away", "Essendon Bombers", "Carlton Blues", -1)
  )
  out <- .format_match_preds(df_in)
  expect_true("model_version" %in% names(out))
  expect_identical(out$model_version, "torp_huber_ortho_v7")
  expect_equal(out$pred_margin, 12)
  expect_equal(out$pred_win, 0.64)
})
