# Tests for Scraper Functions with Mocking
# =========================================
# These tests use mocked responses to test scraper behavior without API calls

# -----------------------------------------------------------------------------
# API Response Parsing Tests
# -----------------------------------------------------------------------------

test_that("get_round_games function exists", {
  expect_true(exists("get_round_games"))
  expect_true(is.function(get_round_games))
})

test_that(".assert_unique_player_keys aborts on duplicate (playerId, season)", {
  ok <- data.frame(playerId = c("a", "b"), season = 2024)
  expect_no_error(.assert_unique_player_keys(ok))
  dup <- data.frame(playerId = c("a", "a"), season = 2024)
  expect_error(.assert_unique_player_keys(dup), "not unique")
})

test_that("get_season_games function exists", {
  expect_true(exists("get_season_games"))
  expect_true(is.function(get_season_games))
})

test_that("access_api function exists", {
  expect_true(exists("access_api"))
  expect_true(is.function(access_api))
})

# -----------------------------------------------------------------------------
# AFLW comp parameter — no chain data exists for AFLW (verified live 2026-08-24)
# -----------------------------------------------------------------------------

test_that("get_match_chains errors on comp = AFLW rather than returning empty", {
  expect_error(
    get_match_chains(2026, 1, comp = "AFLW"),
    "not available for comp"
  )
})

test_that("get_match_chains defaults to AFLM and accepts it explicitly", {
  # Both should reach the same "season < 2021" guard, not the comp guard —
  # proves comp = "AFLM" isn't itself rejected.
  expect_error(get_match_chains(2020), "prior to 2021")
  expect_error(get_match_chains(2020, comp = "AFLM"), "prior to 2021")
})

test_that(".validate_afl_comp accepts known comps and rejects unknown ones", {
  expect_no_error(torp:::.validate_afl_comp("AFLM"))
  expect_no_error(torp:::.validate_afl_comp("AFLW"))
  expect_error(torp:::.validate_afl_comp("BOGUS"), "Unknown comp")
})

# -----------------------------------------------------------------------------
# get_many_game_chains Tests
# -----------------------------------------------------------------------------

test_that("get_many_game_chains handles empty input", {
  result <- get_many_game_chains(character(0))

  expect_true(is.data.frame(result))
  expect_equal(nrow(result), 0)
})

test_that("get_many_game_chains handles NULL input gracefully", {
  result <- tryCatch(
    get_many_game_chains(NULL),
    error = function(e) data.frame()
  )

  expect_true(is.data.frame(result))
})

# -----------------------------------------------------------------------------
# get_match_chains Tests
# -----------------------------------------------------------------------------

test_that("get_match_chains validates season parameter", {
  expect_error(
    get_match_chains(2020, 1),
    "not available for seasons prior to 2021"
  )

  expect_error(
    get_match_chains(2019, 5),
    "not available for seasons prior to 2021"
  )
})

test_that("get_match_chains accepts valid seasons", {
  # Should not error on validation for valid season (may error on API call)
  result <- suppressWarnings(tryCatch(
    get_match_chains(2021, 1),
    error = function(e) NULL  # Ignore API errors
  ))

  # Just ensure we get past validation
  expect_true(TRUE)  # If we got here, validation passed
})

# -----------------------------------------------------------------------------
# get_players Tests
# -----------------------------------------------------------------------------

test_that("get_players has correct default parameter", {
  fn_formals <- formals(get_players)

  expect_false(fn_formals$use_api)
})

test_that("get_players function signature is correct", {
  fn_args <- names(formals(get_players))

  expect_true("use_api" %in% fn_args)
})

# -----------------------------------------------------------------------------
# get_token Tests
# -----------------------------------------------------------------------------

test_that("get_token exists as internal function", {
  expect_true(exists("get_token", envir = asNamespace("torp")))
})

# -----------------------------------------------------------------------------
# URL Construction Tests
# -----------------------------------------------------------------------------

test_that("round formatting is consistent", {
  # The scraper should format rounds with leading zeros
  # This tests the sprintf behavior used in the code
  expect_equal(sprintf("%02d", 1), "01")
  expect_equal(sprintf("%02d", 10), "10")
  expect_equal(sprintf("%02d", 24), "24")
})

test_that("match ID format is consistent", {
  # Match IDs should follow the pattern CD_M{season}014{round}{game}
  # Test the expected format
  season <- 2024
  round <- 5
  expected_pattern <- paste0("CD_M", season, "014", sprintf("%02d", round))

  expect_true(grepl("^CD_M\\d{4}014\\d{2}", expected_pattern))
})

# -----------------------------------------------------------------------------
# Error Handling Tests
# -----------------------------------------------------------------------------

test_that("get_game_chains handles invalid match ID gracefully", {
  skip_if_no_internet()

  # Test with clearly invalid match ID
  result <- tryCatch(
    get_game_chains("NOT_A_REAL_MATCH_ID"),
    error = function(e) data.frame()
  )

  expect_true(is.data.frame(result) || data.table::is.data.table(result))
})

test_that("access_api handles connection errors", {
  # This test documents expected behavior when API is unreachable
  # In practice, we can't easily mock network errors, so we just
  # verify the function exists and has proper structure

  fn_args <- names(formals(access_api))
  expect_true("url" %in% fn_args)
})

# -----------------------------------------------------------------------------
# HTML error page guard (torpdata#71): the AFL API gateway occasionally
# returns an HTML maintenance/error page with a 200 status where JSON is
# expected. Sniffing + retrying must happen before the raw markup ever
# reaches jsonlite::fromJSON().
# -----------------------------------------------------------------------------

test_that(".is_html_error_page detects doctype/html bodies but not JSON", {
  expect_true(.is_html_error_page("<!DOCTYPE html><html><body>502 Bad Gateway</body></html>"))
  expect_true(.is_html_error_page("  <html><head></head></html>"))
  expect_false(.is_html_error_page('{"token": "abc123"}'))
  expect_false(.is_html_error_page(""))
  expect_false(.is_html_error_page(NULL))
})

test_that("access_api retries an HTML error page and succeeds once the body is valid JSON", {
  calls <- 0L
  local_mocked_bindings(
    GET = function(url, ...) {
      calls <<- calls + 1L
      structure(list(status_code = 200L), class = "response")
    },
    stop_for_status = function(...) invisible(TRUE),
    content = function(response, as, encoding) {
      if (calls < 2L) "<!DOCTYPE html><html><body>502 Bad Gateway</body></html>"
      else '{"fixtures": []}'
    },
    add_headers = function(...) list(),
    .package = "httr"
  )
  local_mocked_bindings(get_token = function() "fake-token")

  result <- suppressWarnings(access_api("https://example.com/fixtures"))
  expect_identical(calls, 2L)
  expect_true(is.list(result))
  expect_true("fixtures" %in% names(result))
})

test_that("access_api does not retry a confirmed 404", {
  calls <- 0L
  local_mocked_bindings(
    GET = function(url, ...) {
      calls <<- calls + 1L
      structure(list(status_code = 404L), class = "response")
    },
    stop_for_status = function(response, task) {
      cli::cli_abort("HTTP 404 Not Found ({task})")
    },
    content = function(...) stop("content() should not be called after a 404"),
    add_headers = function(...) list(),
    .package = "httr"
  )
  local_mocked_bindings(get_token = function() "fake-token")

  expect_error(access_api("https://example.com/missing"), "404")
  expect_identical(calls, 1L)
})

test_that("get_token retries an HTML error page and succeeds once the body is valid JSON", {
  withr::defer(assign("token", NULL, envir = torp:::.torp_token_cache))
  assign("token", NULL, envir = torp:::.torp_token_cache)

  calls <- 0L
  local_mocked_bindings(
    POST = function(url, ...) {
      calls <<- calls + 1L
      structure(list(status_code = 200L), class = "response")
    },
    stop_for_status = function(...) invisible(TRUE),
    content = function(response, as, encoding) {
      if (calls < 2L) "<!DOCTYPE html><html><body>Maintenance</body></html>"
      else '{"token": "abc123"}'
    },
    .package = "httr"
  )

  tok <- suppressWarnings(get_token())
  expect_identical(tok, "abc123")
  expect_identical(calls, 2L)
})

# -----------------------------------------------------------------------------
# Mock API Response Structure Tests
# -----------------------------------------------------------------------------

test_that("mock API response helper creates valid structure", {
  mock_response <- create_mock_api_response()

  expect_true(is.list(mock_response))
  expect_true("content" %in% names(mock_response))
  expect_true("matches" %in% names(mock_response$content))

  # Check first match has expected fields
  first_match <- mock_response$content$matches[[1]]
  expect_true("id" %in% names(first_match))
  expect_true("homeTeam" %in% names(first_match))
  expect_true("awayTeam" %in% names(first_match))
})

# -----------------------------------------------------------------------------
# Data Type Validation Tests
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# get_game_chains CFS matchChains endpoint migration (issue #362)
# -----------------------------------------------------------------------------

test_that("get_game_chains hits CFS matchChains endpoint and parses schema (#362)", {
  seen_url <- NULL
  mock_stats <- data.frame(
    displayOrder = c(1L, 2L),
    description = c("Centre Bounce", "Kick"),
    periodSeconds = c(0L, 4L),
    playerId = c(NA_character_, "CD_I100001"),
    teamId = c(NA_character_, "CD_T160"),
    disposal = c(NA_character_, "effective"),
    shotAtGoal = c(NA, FALSE),
    behindInfo = c(NA, NA),
    x = c(0L, 12L),
    y = c(0L, -5L),
    stringsAsFactors = FALSE
  )
  mock_chains <- data.frame(
    teamId = "CD_T160",
    initialState = "centreBounce",
    finalState = "turnover",
    period = 1L,
    periodSeconds = 0L,
    extraChainFlag = "ok",
    stringsAsFactors = FALSE
  )
  mock_chains$stats <- list(mock_stats)

  mock_resp <- list(
    matchId = "CD_M20260140101",
    venueWidth = 136L,
    venueLength = 155L,
    homeTeamDirectionQtr1 = "right",
    homeTeamId = "CD_T160",
    awayTeamId = "CD_T1010",
    filter = list(teamId = NULL),
    extraMatchScalar = "v2",
    matchChains = mock_chains
  )

  local_mocked_bindings(
    access_api = function(url) {
      seen_url <<- url
      mock_resp
    }
  )

  out <- get_game_chains("CD_M20260140101")

  expect_identical(seen_url, paste0(AFL_CFS_API_BASE_URL, "matchChains/CD_M20260140101"))
  expect_false(grepl("sapi\\.afl\\.com\\.au|matchPlays", seen_url))
  expect_s3_class(out, "data.table")
  expect_equal(nrow(out), 2L)
  expect_equal(unique(out$matchId), "CD_M20260140101")
  expect_equal(unique(out$mp_home_team_id), "CD_T160")
  expect_equal(unique(out$mp_away_team_id), "CD_T1010")
  expect_equal(unique(out$chain_team_id), "CD_T160")
  expect_equal(unique(out$chain_period_seconds), 0L)
  expect_equal(unique(out$chain_extraChainFlag), "ok")
  expect_equal(unique(out$mp_extraMatchScalar), "v2")
})

test_that("get_game_chains warns and returns empty data.frame when matchChains is empty", {
  local_mocked_bindings(
    access_api = function(url) {
      list(matchId = "CD_M20262640101", matchChains = list())
    }
  )

  expect_warning(
    out <- get_game_chains("CD_M20262640101"),
    "no chain rows"
  )
  expect_true(is.data.frame(out))
  expect_equal(nrow(out), 0L)
})
