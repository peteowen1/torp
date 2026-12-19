# Tests for next-season and preseason current-season player_details sync (#342)
# Functions live in data-raw/01-data/daily_release.R, parsed selectively into a
# clean test env so sourcing never runs devtools::load_all() or sets env vars.

.load_daily_release_player_details_fns <- function() {
  root <- testthat::test_path("..", "..")
  path <- file.path(root, "data-raw", "01-data", "daily_release.R")
  testthat::skip_if_not(file.exists(path), "source tree not available (installed package)")

  target_fns <- c(
    ".same_schedule",
    ".sync_player_details_season",
    "update_next_season_player_details",
    ".update_next_season_player_details",
    "update_current_season_player_details_if_changed"
  )

  exprs <- parse(file = path, keep.source = FALSE)
  env <- new.env(parent = asNamespace("torp"))
  for (e in exprs) {
    if (is.call(e) && identical(e[[1L]], as.name("<-")) &&
        is.symbol(e[[2L]]) && as.character(e[[2L]]) %in% target_fns) {
      eval(e, envir = env)
    }
  }
  env
}

.make_mock_club_lists <- function(n_clubs = nrow(AFL_TEAMS),
                                  jumper_offset = 0L,
                                  season = 2027L) {
  teams <- AFL_TEAMS$name[seq_len(n_clubs)]
  data.frame(
    player_id = sprintf("CD_I%03d", seq_len(n_clubs)),
    team = teams,
    team_provider_id = sprintf("CD_T%03d", seq_len(n_clubs)),
    jumper_number = seq_len(n_clubs) + jumper_offset,
    position = rep("MIDFIELDER", n_clubs),
    season = rep(as.integer(season), n_clubs),
    stringsAsFactors = FALSE
  )
}

test_that("update_next_season_player_details uploads when published file is missing (#342)", {
  env <- .load_daily_release_player_details_fns()
  uploaded <- list()

  env$get_afl_player_details <- function(season) .make_mock_club_lists(season = season)
  env$parquet_from_url <- function(url) data.frame()
  env$save_to_release <- function(df, file_name, release_tag) {
    uploaded[[length(uploaded) + 1L]] <<- list(
      nrow = nrow(df), file_name = file_name, release_tag = release_tag
    )
    invisible(TRUE)
  }

  res <- suppressMessages(env$update_next_season_player_details(2026L))
  expect_identical(res, character(0))
  expect_equal(length(uploaded), 1L)
  expect_identical(uploaded[[1L]]$file_name, "player_details_2027")
  expect_identical(uploaded[[1L]]$release_tag, "player_details-data")
  expect_equal(uploaded[[1L]]$nrow, nrow(AFL_TEAMS))
})

test_that("update_next_season_player_details skips unchanged lists and uploads on changes (#342)", {
  env <- .load_daily_release_player_details_fns()
  uploads <- 0L
  published_df <- .make_mock_club_lists(season = 2027L)

  env$get_afl_player_details <- function(season) .make_mock_club_lists(season = season)
  env$parquet_from_url <- function(url) published_df
  env$save_to_release <- function(df, file_name, release_tag) {
    uploads <<- uploads + 1L
    invisible(TRUE)
  }

  # Unchanged -> 0 uploads
  res_same <- suppressMessages(env$update_next_season_player_details(2026L))
  expect_identical(res_same, character(0))
  expect_equal(uploads, 0L)

  # Trade / club change -> 1 upload
  traded <- .make_mock_club_lists(season = 2027L)
  traded$team_provider_id[1L] <- "CD_T999"
  env$get_afl_player_details <- function(season) traded

  res_changed <- suppressMessages(env$update_next_season_player_details(2026L))
  expect_identical(res_changed, character(0))
  expect_equal(uploads, 1L)
})

test_that("update_next_season_player_details refuses partial club lists and handles API absence (#342)", {
  env <- .load_daily_release_player_details_fns()
  uploads <- 0L

  env$parquet_from_url <- function(url) data.frame()
  env$save_to_release <- function(df, file_name, release_tag) {
    uploads <<- uploads + 1L
    invisible(TRUE)
  }

  # Partial list (only 12 clubs answered) -> no upload, no failure
  env$get_afl_player_details <- function(season) .make_mock_club_lists(n_clubs = 12L, season = season)
  res_partial <- suppressMessages(env$update_next_season_player_details(2026L))
  expect_identical(res_partial, character(0))
  expect_equal(uploads, 0L)

  # API doesn't have the season yet -> logged, no upload, no failure
  env$get_afl_player_details <- function(season) stop("404 Not Found")
  res_missing <- suppressMessages(env$update_next_season_player_details(2026L))
  expect_identical(res_missing, character(0))
  expect_equal(uploads, 0L)
})

test_that("update_next_season_player_details returns failure label on upload error without throwing (#342)", {
  env <- .load_daily_release_player_details_fns()

  env$get_afl_player_details <- function(season) .make_mock_club_lists(season = season)
  env$parquet_from_url <- function(url) data.frame()
  env$save_to_release <- function(df, file_name, release_tag) stop("upload failed")

  res <- suppressMessages(env$update_next_season_player_details(2026L))
  expect_identical(res, "next_season_player_details")
})

test_that("update_current_season_player_details_if_changed covers Jan-Mar rollover (#342)", {
  env <- .load_daily_release_player_details_fns()
  uploaded <- list()
  published_df <- .make_mock_club_lists(season = 2027L)

  env$parquet_from_url <- function(url) published_df
  env$save_to_release <- function(df, file_name, release_tag) {
    uploaded[[length(uploaded) + 1L]] <<- list(file_name = file_name, release_tag = release_tag)
    invisible(TRUE)
  }

  # Unchanged on 1 Jan 2027 -> no upload
  env$get_afl_player_details <- function(season) .make_mock_club_lists(season = season)
  res_same <- suppressMessages(env$update_current_season_player_details_if_changed(2027L))
  expect_identical(res_same, character(0))
  expect_equal(length(uploaded), 0L)

  # SSP signing / jumper change in Feb 2027 -> uploads player_details_2027
  env$get_afl_player_details <- function(season) .make_mock_club_lists(jumper_offset = 1L, season = season)
  res_ssp <- suppressMessages(env$update_current_season_player_details_if_changed(2027L))
  expect_identical(res_ssp, character(0))
  expect_equal(length(uploaded), 1L)
  expect_identical(uploaded[[1L]]$file_name, "player_details_2027")
  expect_identical(uploaded[[1L]]$release_tag, "player_details-data")

  # Upload failure returns distinct failure label without throwing
  env$save_to_release <- function(df, file_name, release_tag) stop("network timeout")
  res_err <- suppressMessages(env$update_current_season_player_details_if_changed(2027L))
  expect_identical(res_err, "current_season_player_details")
})
