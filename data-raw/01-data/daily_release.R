# Daily Data Release Script for TORP Package
#
# This script is optimized for daily automated runs via GitHub Actions.
# Key features:
# - Only updates current season data (skips historical)
# - Detects if new games have been played before processing
# - Creates/updates aggregated seasonal files for faster bulk loads
# - Modular functions for each data type
# - Comprehensive logging and error handling
#
# Usage:
#   Rscript data-raw/01-data/daily_release.R
#   Or: source("data-raw/01-data/daily_release.R"); run_daily_release()

# Setup ----

library(dplyr)
library(glue)
library(cli)
library(piggyback)

devtools::load_all()

# versebus §1.5: pipeline entry points run strict (abort on ambiguous loader
# failures instead of silently computing against partial data) and disable
# piggyback's asset-list memoisation so a just-uploaded file is never
# invisible to a read later in the same run (torp P6).
Sys.setenv(VERSEBUS_STRICT = "1")
Sys.setenv(piggyback_cache_duration = 1)

# Configuration ----

# Helper Functions ----

# Small, match-keyed outputs of the full release (all four together are under
# 3 MB, against 87 MB for pbp_data_2026_all). xg_data is built from the
# released pbp (calculate_match_xgs() -> load_pbp()), so a match missing from
# pbp is missing from xg too; player_game_ratings sits downstream of
# player_game_data. Steps not covered here: player_season_ratings, psr,
# ep_wp_chart and weather, which carry no per-match key in a small file.
HNG_RELEASED_FILES <- list(
  xg = c("xg_data_{season}", "xg-data"),
  player_stats = c("player_stats_{season}", "player_stats-data"),
  score_events = c("score_events_{season}", "score_events-data"),
  player_game_ratings = c("player_game_ratings_{season}", "player_game_ratings-data")
)

#' Check if New Games Have Been Played
#'
#' Decides full vs not-full for run_daily_release(); the rules live in
#' `.release_decision()` (R/utils.R) so they are unit-tested:
#' 1. A current-round match ended under RELEASE_REPAIR_WINDOW_HOURS (12) ago:
#'    TRUE, even if every file lists it. The late-stats and 2 AM runs exist to
#'    re-fetch stats that were partial first time, inside files that already
#'    list the match.
#' 2. A concluded match missing from any of `HNG_RELEASED_FILES`, ended under
#'    RELEASE_GAP_RETRY_HOURS (48) ago: TRUE. The full release writes pbp first
#'    and only warns when a later step fails, so this is how a failed step for
#'    the last round gets repaired.
#' 3. Past 48 h a match missing from some files but held by at least one
#'    (so a full release did run for it) is reported loudly (message() plus a
#'    GitHub ::warning:: annotation naming the match and file) and does NOT
#'    trigger: some matches never get chains from the AFL API
#'    (CD_M20240142309, 2024 R23: CONCLUDED, 0 pbp rows), and without a bound
#'    the last round would re-release on every scheduled run forever.
#'    A match in NO file never had a full release and keeps triggering.
#'
#' Off-season the Grand Final is long past both windows, so this is FALSE
#' (torpverse ARCHITECTURE.md, "Off-season behavior"). Until 2026-10-25 the
#' rule was "any game in the round has started", which stayed TRUE for good
#' after the Grand Final (run 40121361503, a month after the season).
#'
#' A fixtures failure returns FALSE (do not release stale/partial data when the
#' API is down). A failure to read a release file returns TRUE when the gap
#' rule could still fire, so the release runs and fails loudly.
#'
#' @return Logical indicating if new games are available
has_new_games <- function() {
  tryCatch({
    current_season <- get_afl_season()
    current_round <- get_afl_week()

    fixtures <- get_afl_fixtures(current_season)
    if (nrow(fixtures) == 0) {
      cli::cli_inform("No fixtures found for season {current_season}")
      return(FALSE)
    }

    dec <- .release_decision(fixtures, current_round)
    if (dec$trigger) {
      cli::cli_inform("Repair window: {length(dec$recent)} game(s) in round {current_round} ended under {RELEASE_REPAIR_WINDOW_HOURS}h ago ({paste(dec$recent, collapse = ', ')}) - full release")
      return(TRUE)
    }
    if (!dec$needs_files) {
      cli::cli_inform("No completed games in round {current_round}")
      return(FALSE)
    }

    age <- .concluded_match_age(fixtures, current_round)
    gap_possible <- any(age < RELEASE_GAP_RETRY_HOURS)
    released <- list()
    for (nm in names(HNG_RELEASED_FILES)) {
      spec <- HNG_RELEASED_FILES[[nm]]
      file_name <- as.character(glue::glue(spec[1], season = current_season))
      ids <- tryCatch({
        d <- file_reader(file_name, spec[2])
        if (!"match_id" %in% names(d)) cli::cli_abort("{file_name} has no match_id column")
        unique(as.character(d$match_id))
      },
      vb_error_absent = function(e) {
        cli::cli_inform("No {file_name} released yet - its completed games are all missing")
        character()
      },
      error = function(e) {
        cli::cli_warn("Could not read {file_name} to see which games are released ({conditionMessage(e)})")
        NULL
      })
      if (is.null(ids)) {
        if (gap_possible) return(TRUE)
        next  # every match is past the retry window: nothing this file says could trigger
      }
      released[[file_name]] <- ids
    }

    dec <- .release_decision(fixtures, current_round, released)
    if (nrow(dec$abandoned) > 0) {
      for (i in seq_len(nrow(dec$abandoned))) {
        a <- dec$abandoned[i, ]
        msg <- sprintf("%s is CONCLUDED but missing from %s %.0fh after it ended - past the %dh retry window, so it no longer triggers a full release. Rebuild it by hand (run_daily_release(force = TRUE)) if the source now has it.",
                       a$match_id, a$file, a$hours_since_end, RELEASE_GAP_RETRY_HOURS)
        message("WARNING: ", msg)
        # Workflow commands are read from stdout; GITHUB_OUTPUT is written by
        # file in daily-data-release.yml, so this line cannot pollute it.
        cat("::warning title=has_new_games - unreleased match::", msg, "\n", sep = "")
      }
    }
    if (dec$trigger) {
      cli::cli_inform("Found {length(dec$gaps)} completed game(s) in round {current_round} missing from a release file: {paste(dec$gaps, collapse = ', ')} - full release")
      return(TRUE)
    }

    cli::cli_inform("No completed game in round {current_round} needs a full release")
    return(FALSE)
  }, error = function(e) {
    cli::cli_alert_danger("Error checking for new games: {conditionMessage(e)}")
    # Default to FALSE to avoid releasing stale/partial data when API is down
    return(FALSE)
  })
}

# Module-level cache to avoid double-fetching lineup data within a single run
.release_cache <- new.env(parent = emptyenv())

# Fetch wrappers below keep NULL-as-skip, but a skip caused by an ERROR must be
# visible: log a warning and record it so run_daily_release() lists it in the
# summary and on the result's "skips" attribute.
.record_skip <- function(what, e) {
  msg <- conditionMessage(e)
  cli::cli_warn("Skipping {what} after fetch error: {msg}")
  .release_cache$skips <- c(.release_cache$skips, paste0(what, " (", msg, ")"))
  invisible(NULL)
}

#' Check if New Team/Lineup Data Exists
#'
#' Compares current lineup data from AFL API against the existing torpdata
#' release. Detects both new rows (new round lineups) and changed rows
#' (player swaps within an existing round).
#'
#' Caches fetched lineup data in `.release_cache` so `update_teams()` can
#' reuse it without a second API call.
#'
#' @return Logical indicating if new or changed lineup data is available
has_new_team_data <- function() {
  tryCatch({
    current_season <- get_afl_season()

    # Fetch fresh lineup data from API
    fresh_teams <- get_afl_lineups(current_season)

    if (is.null(fresh_teams) || nrow(fresh_teams) == 0) {
      cli::cli_inform("No lineup data available for {current_season}")
      return(FALSE)
    }

    # Cache for reuse by update_teams() (keyed by season)
    .release_cache$teams <- fresh_teams
    .release_cache$teams_season <- current_season

    # Compare against existing torpdata release
    # Only a confirmed-absent read counts as "new"; a transient error must not
    # (it would trigger an overwrite of teams-data), so it falls to the outer
    # handler and returns FALSE.
    existing_teams <- tryCatch({
      load_teams(current_season)
    }, vb_error_absent = function(e) {
      cli::cli_inform("No existing teams data found — treating as new")
      NULL
    })

    if (is.null(existing_teams) || nrow(existing_teams) == 0) {
      cli::cli_inform("No existing teams data — new lineup data available")
      return(TRUE)
    }

    # Check row count difference (new round lineups added)
    if (nrow(fresh_teams) != nrow(existing_teams)) {
      cli::cli_inform(
        "Team data row count changed: {nrow(existing_teams)} -> {nrow(fresh_teams)}"
      )
      return(TRUE)
    }

    # Check for player swaps (same row count but different row_ids)
    fresh_ids <- sort(fresh_teams$row_id)
    existing_ids <- sort(existing_teams$row_id)
    if (!identical(fresh_ids, existing_ids)) {
      n_diff <- sum(!fresh_ids %in% existing_ids)
      cli::cli_inform("Team data has {n_diff} changed row_id(s) (player swaps)")
      return(TRUE)
    }

    cli::cli_inform("No changes in team/lineup data")
    return(FALSE)
  }, error = function(e) {
    cli::cli_alert_danger("Error checking for new team data: {conditionMessage(e)}")
    return(FALSE)
  })
}

#' Get Maximum Round for a Season
#'
#' Returns the maximum round number to process for a given season.
#'
#' @param season Season year
#' @return Integer round number
get_max_round <- function(season) torp:::.afl_max_round(season)   # fixtures: 28 until 2025, 29 in 2026

#' Get Starting Round for a Season
#'
#' Returns the starting round number for a season (0 for 2024+, 1 for earlier).
#'
#' @param season Season year
#' @return Integer round number
get_start_round <- function(season) torp:::.afl_first_round(season)

# Seasonal Data Update Functions (chains + PBP) ----
# All data stored as _all files (one per season). New rounds are merged into
# the existing _all file and re-uploaded.

#' Update Chains Data for Current Season
#'
#' Fetches new round chains, merges into existing _all file, and re-uploads.
#'
#' @param season Season year
#' @param round Round number
#' @return Invisible NULL
update_season_chains <- function(season, round) {
  cli::cli_h2("Updating chains_data_{season}_all with round {round}")

  # Fetch new round data from AFL API
  new_chains <- tryCatch({
    get_match_chains(season, round)
  }, error = function(e) {
    .record_skip(glue::glue("chains {season} R{round}"), e)
    return(NULL)
  })

  if (is.null(new_chains) || nrow(new_chains) == 0) {
    cli::cli_inform("No chains data for {season} round {round}")
    return(invisible(NULL))
  }

  cli::cli_inform("Fetched {nrow(new_chains)} new chain rows for round {round}")

  # Load existing _all file. A transient read failure must never be treated
  # as "file doesn't exist" (torp P1) -- only a confirmed-absent (404) result
  # is legitimate grounds for starting fresh (.read_accumulating_asset()).
  chains_all_name <- glue::glue("chains_data_{season}_all")
  existing <- .read_accumulating_asset(paste0(chains_all_name, ".parquet"), "chains-data")

  n_existing_before <- if (!is.null(existing)) nrow(existing) else 0L

  if (!is.null(existing) && nrow(existing) > 0) {
    # Remove stale data for this round (handles re-runs)
    # Normalise existing chains columns (old parquets may use camelCase)
    existing <- data.table::as.data.table(existing)
    .normalise_chains_columns(existing)
    round_col <- if ("round_number" %in% names(existing)) {
      "round_number"
    } else {
      NULL
    }
    if (!is.null(round_col)) {
      existing <- existing[is.na(existing[[round_col]]) | existing[[round_col]] != round, ]
    } else {
      cli::cli_warn("No round column found in existing chains data - cannot de-duplicate round {round}")
    }
    cli::cli_inform("Existing data: {nrow(existing)} rows (after removing round {round})")
  }

  # Normalise new chains to match existing schema
  new_chains <- data.table::as.data.table(new_chains)
  .normalise_chains_columns(new_chains)

  # Combine
  combined <- data.table::rbindlist(
    list(existing, new_chains),
    use.names = TRUE, fill = TRUE
  )

  # Floor guard (torp P1): the round we just replaced should be a small slice
  # of the total -- a combined result under 90% of what existed before this
  # round's rows were stripped means the "existing" read was likely partial.
  if (n_existing_before > 0L) {
    vb_guard_accumulate(data.table::data.table(row = seq_len(n_existing_before)), combined, floor = 0.9)
  }

  # The guard above cannot see the failure its own comment describes. It compares
  # `combined` against `n_existing_before`, which is derived from the same read --
  # so if that read came back partial, the baseline is already small and the ratio
  # passes. `prev_rows_floor` checks against bus_manifest.json instead, i.e. what
  # was actually PUBLISHED last run, which is the only baseline a bad local read
  # cannot move. No-ops safely when the manifest is absent or has no row count,
  # and at season rollover (a new asset name has no prior entry).
  save_to_release(df = combined, file_name = chains_all_name, release_tag = "chains-data",
                  prev_rows_floor = 0.9)

  cli::cli_alert_success("Saved {chains_all_name} ({nrow(combined)} rows)")
  invisible(NULL)
}

#' Update Scoring Events for Current Season
#'
#' Fetches every scoring event for the round's matches from the AFL API
#' (get_match_score_events()), replaces those matches in
#' score_events_{season}, and re-uploads it with match_items_{season} (the
#' full match item JSON, one row per match).
#'
#' @param season Season year
#' @param round Round number
#' @return Invisible NULL
update_season_score_events <- function(season, round) {
  cli::cli_h2("Updating score_events_{season} with round {round}")
  new_events <- get_match_score_events(season, round)
  new_items <- attr(new_events, "match_items")
  if (is.null(new_items) || nrow(new_items) == 0) {
    cli::cli_inform("No concluded matches for {season} round {round}")
    return(invisible(NULL))
  }

  # Same 404-vs-transient discipline as update_season_chains(): only a
  # confirmed-absent file is grounds for starting fresh.
  read_existing <- function(name) {
    .read_accumulating_asset(paste0(name, ".parquet"), "score_events-data")
  }
  merge_in <- function(existing, new) {
    if (is.null(existing) || nrow(existing) == 0) return(data.table::as.data.table(new))
    existing <- data.table::as.data.table(existing)
    data.table::rbindlist(list(existing[!match_id %in% new_items$match_id], new), use.names = TRUE, fill = TRUE)
  }

  events_name <- glue::glue("score_events_{season}")
  items_name <- glue::glue("match_items_{season}")
  events <- merge_in(read_existing(events_name), data.table::as.data.table(new_events))
  items <- merge_in(read_existing(items_name), new_items)
  data.table::setorder(events, match_id, event_number)
  data.table::setorder(items, match_id)

  save_to_release(df = events, file_name = events_name, release_tag = "score_events-data", prev_rows_floor = 0.9)
  save_to_release(df = items, file_name = items_name, release_tag = "score_events-data", prev_rows_floor = 0.9)
  cli::cli_alert_success("Saved {events_name} ({nrow(events)} events, {nrow(items)} matches)")
  invisible(NULL)
}

#' Update PBP Data for Current Season
#'
#' Fetches new round chains, processes into PBP, merges into existing _all file.
#'
#' @param season Season year
#' @param round Round number
#' @return Invisible NULL
update_season_pbp <- function(season, round) {
  cli::cli_h2("Updating pbp_data_{season}_all with round {round}")

  # Fetch new round chains and process into PBP
  new_pbp <- tryCatch({
    chains <- get_match_chains(season, round)
    if (is.null(chains) || nrow(chains) == 0) return(NULL)
    .score_pbp(chains)
  }, error = function(e) {
    .record_skip(glue::glue("pbp {season} R{round}"), e)
    return(NULL)
  })

  if (is.null(new_pbp) || nrow(new_pbp) == 0) {
    cli::cli_inform("No PBP data for {season} round {round}")
    return(invisible(NULL))
  }

  cli::cli_inform("Processed {nrow(new_pbp)} new PBP rows for round {round}")

  # Load existing _all file. Same 404-vs-transient discipline as chains above.
  pbp_all_name <- glue::glue("pbp_data_{season}_all")
  existing <- .read_accumulating_asset(paste0(pbp_all_name, ".parquet"), "pbp-data")

  n_existing_before <- if (!is.null(existing)) nrow(existing) else 0L

  if (!is.null(existing) && nrow(existing) > 0) {
    existing <- data.table::as.data.table(existing)
    existing <- existing[is.na(round_number) | round_number != round]
    cli::cli_inform("Existing data: {nrow(existing)} rows (after removing round {round})")
  }

  # Combine
  combined <- data.table::rbindlist(
    list(existing, new_pbp),
    use.names = TRUE, fill = TRUE
  )

  if (n_existing_before > 0L) {
    vb_guard_accumulate(data.table::data.table(row = seq_len(n_existing_before)), combined, floor = 0.9)
  }

  # Manifest-backed second opinion — see the note at the chains-data save above:
  # the in-process guard's baseline comes from the same read it is checking.
  save_to_release(df = combined, file_name = pbp_all_name, release_tag = "pbp-data",
                  prev_rows_floor = 0.9)
  .record_pbp_model_stamps(season, combined)

  cli::cli_alert_success("Saved {pbp_all_name} ({nrow(combined)} rows)")
  invisible(NULL)
}

# Season-Level Data Functions ----

#' Update XG Data
#'
#' @param season Season year
#' @return Invisible NULL
update_xg_data <- function(season) {
  cli::cli_progress_step("Updating xG data for {season}")

  xg_df <- tryCatch({
    match_xgs(season, TRUE)
  }, error = function(e) {
    .record_skip(glue::glue("xg {season}"), e)
    return(NULL)
  })

  if (is.null(xg_df) || nrow(xg_df) == 0) {
    return(invisible(NULL))
  }

  file_name <- glue::glue("xg_data_{season}")
  save_to_release(df = xg_df, file_name = file_name, release_tag = "xg-data")

  cli::cli_inform("Saved xG: {file_name} ({nrow(xg_df)} rows)")
  invisible(NULL)
}

#' Update Fixtures Data
#'
#' @param season Season year
#' @return Invisible NULL
update_fixtures <- function(season) {
  cli::cli_progress_step("Updating fixtures for {season}")

  fixtures <- tryCatch({
    get_afl_fixtures(season)
  }, error = function(e) {
    .record_skip(glue::glue("fixtures {season}"), e)
    return(NULL)
  })

  if (is.null(fixtures) || nrow(fixtures) == 0) {
    return(invisible(NULL))
  }

  # Drop list-columns (nested structs from API) that arrow can't serialize
  list_cols <- names(fixtures)[vapply(fixtures, is.list, logical(1))]
  if (length(list_cols) > 0) {
    fixtures <- fixtures[, !names(fixtures) %in% list_cols, drop = FALSE]
  }

  file_name <- glue::glue("fixtures_{season}")
  save_to_release(df = fixtures, file_name = file_name, release_tag = "fixtures-data")

  cli::cli_inform("Saved fixtures: {file_name} ({nrow(fixtures)} rows)")
  invisible(NULL)
}

#' Publish next season's fixture once the AFL has released it
#'
#' The nightly writes only the current season's fixture, and in the off-season
#' it returns before writing anything, so next season's fixture (out from late
#' October) never reached fixtures-data until get_afl_season() rolled over
#' (fplverse reads its AFL schedule from that release; 2026-11-27). Runs on
#' every nightly, whatever the release mode. A season the API does not have
#' yet is the normal state for most of the year, so it is logged, not failed.
#' Uploads only when the published file is missing or differs on the columns
#' that describe the schedule, so an unchanged fixture is not re-uploaded
#' every night.
#'
#' @param season Current season (from get_afl_season()).
#' @return "next_season_fixtures" if anything failed (fetching the published
#'   copy or uploading), else character(0). Never throws.
update_next_season_fixtures <- function(season) {
  # Optional side publish: whatever goes wrong here becomes a failure label,
  # never an error, so it cannot stop the rest of the nightly (under
  # VERSEBUS_STRICT, parquet_from_url() re-raises a transient CDN error).
  tryCatch(.update_next_season_fixtures(season), error = function(e) {
    cli::cli_alert_danger("Failed: next season's fixture: {conditionMessage(e)}")
    "next_season_fixtures"
  })
}

.update_next_season_fixtures <- function(season) {
  nxt <- as.integer(season) + 1L
  fixtures <- tryCatch(get_afl_fixtures(nxt), error = function(e) {
    cli::cli_inform("No {nxt} fixture from the AFL API yet ({conditionMessage(e)})")
    NULL
  })
  if (is.null(fixtures) || nrow(fixtures) == 0) return(character(0))

  list_cols <- names(fixtures)[vapply(fixtures, is.list, logical(1))]
  if (length(list_cols) > 0) fixtures <- fixtures[, !names(fixtures) %in% list_cols, drop = FALSE]

  # What a schedule change moves: dates, venues, teams, status. Ids, not
  # names, so the name normalisation save_to_release() applies cannot make an
  # unchanged fixture look changed.
  key <- intersect(c("match_id", "round_number", "utc_start_time", "status",
                     "venue_id", "home_team_id", "away_team_id"), names(fixtures))
  url <- generate_urls("fixtures-data", "fixtures", seasons = nxt)
  published <- if (length(url) == 1) suppressWarnings(parquet_from_url(url)) else NULL
  if (.same_schedule(fixtures, published, key)) {
    cli::cli_inform("Next season's fixture ({nxt}) unchanged: {nrow(fixtures)} matches")
    return(character(0))
  }

  tryCatch({
    save_to_release(df = fixtures, file_name = glue::glue("fixtures_{nxt}"), release_tag = "fixtures-data")
    cli::cli_inform("Saved next season's fixture: fixtures_{nxt} ({nrow(fixtures)} matches)")
    character(0)
  }, error = function(e) {
    cli::cli_alert_danger("Failed: next season's fixture ({nxt}): {conditionMessage(e)}")
    "next_season_fixtures"
  })
}

#' TRUE when two fixture frames carry the same schedule on `key`
#'
#' Compared as text, row order ignored. FALSE when `published` is missing,
#' empty or lacks a key column, or when `key` is empty.
#' @keywords internal
.same_schedule <- function(fresh, published, key) {
  if (is.null(published) || nrow(published) == 0 || length(key) == 0 ||
      !all(key %in% names(published)) || nrow(fresh) != nrow(published)) return(FALSE)
  norm <- function(d) {
    d <- as.data.frame(d)[, key, drop = FALSE]
    d[] <- lapply(d, as.character)
    d <- d[do.call(order, unname(d)), , drop = FALSE]
    rownames(d) <- NULL
    d
  }
  identical(norm(fresh), norm(published))
}

#' Update Results Data
#'
#' @param season Season year
#' @return Invisible NULL
update_results <- function(season) {
  cli::cli_progress_step("Updating results for {season}")

  results <- tryCatch({
    get_afl_results(season)
  }, error = function(e) {
    .record_skip(glue::glue("results {season}"), e)
    return(NULL)
  })

  if (is.null(results) || nrow(results) == 0) {
    return(invisible(NULL))
  }

  file_name <- glue::glue("results_{season}")
  save_to_release(df = results, file_name = file_name, release_tag = "results-data")

  cli::cli_inform("Saved results: {file_name} ({nrow(results)} rows)")
  invisible(NULL)
}

#' Update Player Stats Data
#'
#' @param season Season year
#' @return Invisible NULL
update_player_stats <- function(season) {
  cli::cli_progress_step("Updating player stats for {season}")

  player_stats <- tryCatch({
    get_afl_player_stats(season) |>
      janitor::clean_names()
  }, error = function(e) {
    .record_skip(glue::glue("player_stats {season}"), e)
    return(NULL)
  })

  if (is.null(player_stats) || nrow(player_stats) == 0) {
    return(invisible(NULL))
  }

  # Normalise column names (strips v2 stats_ prefix, renames player/match IDs)
  player_stats <- .normalise_player_stats_columns(player_stats)
  # A318: a fixed list, not 'constant in this fetch' (which dropped round_number after Opening Round)
  player_stats <- .drop_unpublished_player_stats_columns(player_stats)

  # Ensure season column exists
  if (!"season" %in% names(player_stats)) {
    player_stats$season <- as.integer(season)
  }

  file_name <- glue::glue("player_stats_{season}")
  save_to_release(df = player_stats, file_name = file_name, release_tag = "player_stats-data")

  cli::cli_inform("Saved player stats: {file_name} ({nrow(player_stats)} rows)")
  invisible(NULL)
}

#' Update Teams/Lineups Data
#'
#' @param season Season year
#' @return Invisible NULL
update_teams <- function(season) {
  cli::cli_progress_step("Updating teams/lineups for {season}")

  # Reuse cached data from has_new_team_data() if available
  teams <- if (!is.null(.release_cache$teams) &&
               identical(.release_cache$teams_season, season)) {
    cli::cli_inform("Using cached lineup data")
    .release_cache$teams
  } else {
    tryCatch({
      get_afl_lineups(season)
    }, error = function(e) {
      .record_skip(glue::glue("teams {season}"), e)
      return(NULL)
    })
  }

  if (is.null(teams) || nrow(teams) == 0) {
    return(invisible(NULL))
  }

  file_name <- glue::glue("teams_{season}")
  save_to_release(df = teams, file_name = file_name, release_tag = "teams-data",
                  prev_rows_floor = 0.9)

  cli::cli_inform("Saved teams: {file_name} ({nrow(teams)} rows)")
  invisible(NULL)
}

#' Update Player Game Data
#'
#' Rebuilds processed player game data from PBP, player stats, and teams data.
#'
#' @param season Season year
#' @return Invisible TRUE once the season fit bundle is published, otherwise
#'   invisible NULL
update_player_game_data <- function(season) {
  cli::cli_progress_step("Updating player game data for {season}")

  pgd <- tryCatch({
    pbp <- load_pbp(season, rounds = TRUE)
    chains <- load_chains(season, rounds = TRUE)
    pstats <- load_player_stats(season)
    teams_data <- load_teams(season)
    # keep_np_fit: the season fit (stoppage baseline, difficulty and contest
    # models) rides back on the frame so it can be published for the live path
    create_player_game_data(pbp, pstats, teams_data, chains = chains,
                            keep_np_fit = identical(EPV_ENGINE, "v4"))
  }, error = function(e) {
    cli::cli_alert_danger("Failed to create player game data: {conditionMessage(e)}")
    return(NULL)
  })

  if (is.null(pgd) || nrow(pgd) == 0) {
    return(invisible(NULL))
  }

  # Net Points by play type, gated inside create_player_game_data() to add up
  # to this frame's net_points. Read before save_to_release() touches pgd.
  np_bd <- attr(pgd, "np_breakdown")

  # The season fit this frame was priced on (torp#250). Taken off the frame
  # before the parquet write -- it holds fitted models, and arrow would try to
  # keep R attributes in the file's metadata.
  # A failure here must not stop the frame itself being saved; it is raised
  # after the saves below.
  np_fit_err <- NULL
  np_fit <- if (identical(EPV_ENGINE, "v4")) {
    tryCatch(.np_fit_bundle(pgd, season), error = function(e) {
      np_fit_err <<- e
      NULL
    })
  }
  attr(pgd, "np_fit") <- NULL

  file_name <- glue::glue("player_game_{season}")
  save_to_release(df = pgd, file_name = file_name, release_tag = "player_game-data")

  cli::cli_inform("Saved player game data: {file_name} ({nrow(pgd)} rows)")

  if (!is.null(np_bd) && nrow(np_bd) > 0) {
    bd_name <- glue::glue("np_breakdown_{season}")
    save_to_release(df = as.data.frame(np_bd), file_name = bd_name, release_tag = "player_game-data")
    cli::cli_inform("Saved Net Points breakdown: {bd_name} ({nrow(np_bd)} rows)")
  } else {
    cli::cli_alert_warning("No Net Points breakdown on the player game data (engine {EPV_ENGINE}); nothing saved.")
  }

  # get_player_game_ratings() prices live matches on this file and refuses to
  # refit on one match, so a failed publish is raised (it lands in
  # seasonal_failures as player_game_data) rather than warned past: the live
  # job would otherwise keep scoring on last night's fit, or none.
  if (!is.null(np_fit_err)) {
    cli::cli_abort("Player game data saved, but the season fit bundle could not be built: {conditionMessage(np_fit_err)}",
                   parent = np_fit_err)
  }
  if (!is.null(np_fit)) {
    tryCatch(.publish_np_fit_bundle(np_fit), error = function(e) {
      cli::cli_abort("Player game data saved, but the season fit bundle was not published: {conditionMessage(e)}",
                     parent = e)
    })
    # .refit_stale_np_fit() needs to know the bundle went out: the frame build
    # above swallows its own errors and returns NULL.
    return(invisible(TRUE))
  }
  invisible(NULL)
}

#' Refit a season whose published fit bundle is behind the code
#'
#' Off-season counterpart of the full release's bundle publish (torp#307):
#' rebuilds that season's player game data, which republishes its
#' `np_fit_<season>.rds` on this code's vintage.
#'
#' @param current_season Season year
#' @return Character vector of failed steps (empty on success or no-op)
.refit_stale_np_fit <- function(current_season) {
  if (!identical(EPV_ENGINE, "v4")) return(character())
  stale <- tryCatch(.stale_np_fit_season(current_season), error = function(e) {
    cli::cli_alert_danger("Could not check the published season fit bundle: {conditionMessage(e)}")
    -1L
  })
  if (identical(stale, -1L)) return("np_fit_check")
  if (is.na(stale)) return(character())
  cli::cli_alert_info("Refitting {stale} to republish its season fit bundle on {RATING_VINTAGE}")
  tryCatch({
    # update_player_game_data() returns TRUE only once the bundle is published;
    # a failed or empty frame build is logged inside it and returns NULL.
    if (isTRUE(update_player_game_data(stale))) {
      character()
    } else {
      cli::cli_alert_danger("Failed: np_fit refit {stale}: no season fit bundle was published")
      "np_fit_refit"
    }
  }, error = function(e) {
    cli::cli_alert_danger("Failed: np_fit refit {stale}: {conditionMessage(e)}")
    "np_fit_refit"
  })
}

#' Update Player Details Data
#'
#' @param season Season year
#' @return Invisible NULL
update_player_details <- function(season) {
  cli::cli_progress_step("Updating player details for {season}")

  player_details <- tryCatch({
    get_afl_player_details(season)
  }, error = function(e) {
    cli::cli_alert_danger("Failed to fetch player details: {conditionMessage(e)}")
    return(NULL)
  })

  if (is.null(player_details) || nrow(player_details) == 0) {
    return(invisible(NULL))
  }

  file_name <- glue::glue("player_details_{season}")
  save_to_release(df = player_details, file_name = file_name, release_tag = "player_details-data")

  cli::cli_inform("Saved player details: {file_name} ({nrow(player_details)} rows)")
  invisible(NULL)
}

#' Publish next season's player details (club lists) once the AFL has them
#'
#' Same shape as [update_next_season_fixtures()] (#340). The nightly writes
#' player details only for `get_afl_season()` and only when it is not skipped
#' (new games or changed lineups), so with no games from October to March
#' `player_details_<next>.parquet` would first appear when round 1 lineups go up,
#' days before fplverse needs it for its round 1 forecast. Runs every night,
#' whatever the release mode. A season the API does not have yet is the normal
#' state for most of the year, so it is logged, not failed. Uploads only when the
#' published file is missing or the lists differ (player, club, jumper,
#' position), so an unchanged list is not re-uploaded every night but trades and
#' delistings are picked up.
#'
#' Note: before the AFL sets up the new lists, its squads endpoint returns the
#' previous season's squads under the new season id (checked 2026-11-27: the
#' 2027 call returned the same 812 players on the same clubs as 2026), so the
#' first file is a copy of the old lists until the AFL changes them.
#'
#' @param season Current season (from get_afl_season()).
#' @return "next_season_player_details" if anything failed (fetching the
#'   published copy or uploading), else character(0). Never throws.
#' Sync a single season's player details if missing or changed
#'
#' Shared core for [update_next_season_player_details()] (off-season next-year
#' lookahead) and [update_current_season_player_details_if_changed()] (preseason
#' Jan-Mar rollover after `get_afl_season()` advances on 1 Jan before Round 1
#' games or lineups trigger a full/team_only release).
#'
#' @param target_season Integer season year to fetch and publish.
#' @param failure_label Character label returned if reading/uploading fails.
#' @param context_label Human-readable label for log lines.
#' @return `failure_label` on error, else `character(0)`. Never throws.
#' @keywords internal
.sync_player_details_season <- function(target_season, failure_label, context_label) {
  target_season <- as.integer(target_season)
  details <- tryCatch(get_afl_player_details(target_season), error = function(e) {
    cli::cli_inform("No {target_season} player details from the AFL API yet ({conditionMessage(e)})")
    NULL
  })
  if (is.null(details) || nrow(details) == 0) return(character(0))

  # get_afl_player_details() only warns, and returns the clubs that did answer,
  # when some squads fail. Do not publish a partial list; the next night retries.
  n_clubs <- length(unique(details$team))
  if (n_clubs < nrow(AFL_TEAMS)) {
    cli::cli_inform("{context_label} player details ({target_season}) cover {n_clubs} of {nrow(AFL_TEAMS)} clubs; not publishing")
    return(character(0))
  }

  key <- intersect(c("player_id", "team_provider_id", "jumper_number", "position"), names(details))
  # Built directly: generate_urls() drops a season after the current one when it
  # cannot list the release, which would make every night look like a change.
  # A missing file reads as an empty frame, which counts as changed.
  url <- paste0("https://github.com/", get_torp_data_repo(),
                "/releases/download/player_details-data/player_details_", target_season, ".parquet")
  published <- suppressWarnings(parquet_from_url(url))
  if (.same_schedule(details, published, key)) {
    cli::cli_inform("{context_label} player details ({target_season}) unchanged: {nrow(details)} players")
    return(character(0))
  }

  tryCatch({
    save_to_release(df = details, file_name = glue::glue("player_details_{target_season}"), release_tag = "player_details-data")
    cli::cli_inform("Saved {tolower(context_label)} player details: player_details_{target_season} ({nrow(details)} players)")
    character(0)
  }, error = function(e) {
    cli::cli_alert_danger("Failed: {tolower(context_label)} player details ({target_season}): {conditionMessage(e)}")
    failure_label
  })
}

update_next_season_player_details <- function(season) {
  tryCatch(.update_next_season_player_details(season), error = function(e) {
    cli::cli_alert_danger("Failed: next season's player details: {conditionMessage(e)}")
    "next_season_player_details"
  })
}

.update_next_season_player_details <- function(season) {
  .sync_player_details_season(
    target_season = as.integer(season) + 1L,
    failure_label = "next_season_player_details",
    context_label = "Next season's"
  )
}

#' Sync current season's player details on otherwise-skipped nights
#'
#' Closes the Jan 1 to Round 1 rollover gap (#342): once `get_afl_season()`
#' flips to the new year on 1 Jan, [update_next_season_player_details()] moves
#' on to `season + 1`, while `has_new_games()` and `has_new_team_data()` stay
#' FALSE until Round 1 lineups drop in mid-March. Calling this on `"none"`
#' nights keeps the current season's club lists fresh through preseason SSP
#' signings, jumper changes, and mid-season drafts without redundant uploads.
#'
#' @param season Current season (from get_afl_season()).
#' @return "current_season_player_details" on failure, else character(0). Never throws.
update_current_season_player_details_if_changed <- function(season) {
  tryCatch(
    .sync_player_details_season(
      target_season = as.integer(season),
      failure_label = "current_season_player_details",
      context_label = "Current season's"
    ),
    error = function(e) {
      cli::cli_alert_danger("Failed: current season's player details: {conditionMessage(e)}")
      "current_season_player_details"
    }
  )
}

# Derived Data Functions ----
# These run after upstream data is updated, computing derived datasets
# from already-released data (PBP, player_game_data, etc.)

#' Update Player Game Ratings
#'
#' Computes per-game TORP ratings for a season and releases to torpdata.
#'
#' @param season Season year
#' @return Invisible NULL
update_player_game_ratings <- function(season) {
  cli::cli_progress_step("Updating player game ratings for {season}")

  ratings <- tryCatch({
    pgd <- load_player_game_data(season)
    start_round <- get_start_round(season)
    max_round <- get_max_round(season)
    pgr <- .compute_player_game_ratings(pgd, season, start_round:max_round)
    # PSV and torp_value, as the ratings pipeline adds them. Without this the
    # release published the file with no PSV until daily-ratings-predictions.yml
    # ran again, and the blog's coverage gate stopped every AFL build meanwhile.
    .add_psv_to_game_ratings(pgr, load_player_stats(season), season)
  }, error = function(e) {
    # Re-raise: the caller records it in derived_failures. Returning NULL here
    # left a stale player_game_ratings file with no alert.
    cli::cli_abort("Failed to compute player game ratings: {conditionMessage(e)}", parent = e)
  })

  if (is.null(ratings) || nrow(ratings) == 0) {
    return(invisible(NULL))
  }
  # Keep the last good file rather than publish one with missing PSV: torpdata's
  # game-logs gate refuses ANY NA psv in the latest season, so it would block all
  # AFL blog data until the next ratings run. A full season has PSV on every row
  # (2026: 10,022 of 10,022), so any gap is a failure. Raised, not returned, so
  # the caller's handler records it in the run's failures and the GitHub issue
  # notification fires -- a quiet skip would keep a stale file with no alert.
  n_na <- if ("psv" %in% names(ratings)) sum(is.na(ratings$psv)) else nrow(ratings)
  if (n_na > 0) {
    cli::cli_abort(c(
      "Player game ratings for {season}: PSV missing on {n_na} of {nrow(ratings)} rows.",
      "x" = "NOT overwriting the released file; it keeps the previous ratings until PSV computes (check load_player_stats({season}))."
    ))
  }

  file_name <- glue::glue("player_game_ratings_{season}")
  save_to_release(df = ratings, file_name = file_name, release_tag = "player_game_ratings-data")

  cli::cli_inform("Saved player game ratings: {file_name} ({nrow(ratings)} rows)")
  invisible(NULL)
}

#' Update Player Season Ratings
#'
#' Computes season-total TORP ratings for a season and releases to torpdata.
#'
#' @param season Season year
#' @return Invisible NULL
update_player_season_ratings <- function(season) {
  cli::cli_progress_step("Updating player season ratings for {season}")

  ratings <- tryCatch({
    pgd <- load_player_game_data(season)
    start_round <- get_start_round(season)
    max_round <- get_max_round(season)
    pgr <- .compute_player_game_ratings(pgd, season, start_round:max_round)
    .compute_player_season_ratings(pgr)
  }, error = function(e) {
    cli::cli_alert_danger("Failed to compute player season ratings: {conditionMessage(e)}")
    return(NULL)
  })

  if (is.null(ratings) || nrow(ratings) == 0) {
    return(invisible(NULL))
  }

  file_name <- glue::glue("player_season_ratings_{season}")
  save_to_release(df = ratings, file_name = file_name, release_tag = "player_season_ratings-data")

  cli::cli_inform("Saved player season ratings: {file_name} ({nrow(ratings)} rows)")
  invisible(NULL)
}

#' Update PSR (Player Stat Ratings)
#'
#' Computes PSR from player stat ratings + coefficients and releases to torpdata.
#'
#' @param season Season year
#' @return Invisible NULL
update_psr <- function(season) {
  cli::cli_progress_step("Updating PSR for {season}")

  psr_data <- tryCatch({
    stat_ratings <- load_player_stat_ratings(season)
    if (nrow(stat_ratings) == 0) {
      cli::cli_warn("No player stat ratings for {season} - skipping PSR update (psr-data stays as is)")
      return(NULL)
    }

    psr_coef_path <- file.path("data-raw", "cache-stat-ratings", "psr_coefficients.csv")
    if (!file.exists(psr_coef_path)) {
      psr_coef_path <- system.file("extdata", "psr_coefficients.csv", package = "torp")
    }
    if (!file.exists(psr_coef_path) || nchar(psr_coef_path) == 0) {
      cli::cli_warn("PSR coefficient file not found - skipping PSR update")
      return(NULL)
    }

    # Published PSR: weekly key (Thread G, 2026-10-11).
    .compute_psr_from_stat_ratings(stat_ratings, psr_coef_path, psr_centre = PSR_PUBLISHED_CENTRE)
  }, error = function(e) {
    cli::cli_alert_danger("Failed to compute PSR: {conditionMessage(e)}")
    return(NULL)
  })

  if (is.null(psr_data) || nrow(psr_data) == 0) {
    return(invisible(NULL))
  }

  file_name <- paste0("psr_", season)
  save_to_release(df = psr_data, file_name = file_name, release_tag = "psr-data")

  cli::cli_inform("Saved PSR: {file_name} ({nrow(psr_data)} rows)")
  invisible(NULL)
}

#' Update EP/WP Chart Data
#'
#' Selects charting-relevant columns from PBP and releases as a lightweight file.
#'
#' @param season Season year
#' @return Invisible NULL
update_ep_wp_chart <- function(season) {
  cli::cli_progress_step("Updating EP/WP chart data for {season}")

  chart_data <- tryCatch({
    chart_cols <- c(
      "match_id", "season", "round_number", "period", "period_seconds",
      "total_seconds", "display_order",
      "home_team_name", "away_team_name", "team", "home",
      "pos_team_points", "opp_team_points", "points_diff",
      "home_points", "away_points",
      "exp_pts", "delta_epv", "wp", "wpa",
      "description", "player_name", "play_type",
      "shot_row", "points_shot"
    )

    # Read only the charting columns (about 25) rather than the whole PBP table
    pbp <- load_pbp(season, rounds = TRUE, columns = chart_cols)
    if (nrow(pbp) == 0) return(NULL)

    # Only keep columns that exist in the data
    available_cols <- intersect(chart_cols, names(pbp))
    missing_cols <- setdiff(chart_cols, names(pbp))
    if (length(missing_cols) > 0) {
      cli::cli_warn("EP/WP chart missing {length(missing_cols)} expected column{?s}: {.val {missing_cols}}")
    }
    pbp[, available_cols, drop = FALSE]
  }, error = function(e) {
    cli::cli_alert_danger("Failed to create EP/WP chart data: {conditionMessage(e)}")
    return(NULL)
  })

  if (is.null(chart_data) || nrow(chart_data) == 0) {
    return(invisible(NULL))
  }

  file_name <- glue::glue("ep_wp_chart_{season}_all")
  save_to_release(df = chart_data, file_name = file_name, release_tag = "ep_wp_chart-data")

  cli::cli_inform("Saved EP/WP chart: {file_name} ({nrow(chart_data)} rows, {ncol(chart_data)} cols)")
  invisible(NULL)
}

#' Update Weather Data
#'
#' Fetches historical weather for recently completed matches not yet in the
#' weather release, merges with existing data, and re-uploads.
#'
#' @return Invisible NULL
#' @keywords internal
update_weather <- function() {
  cli::cli_progress_step("Updating weather data")

  # Load existing weather from release
  existing <- tryCatch(load_weather(), error = function(e) {
    cli::cli_warn("Could not load existing weather: {conditionMessage(e)}")
    NULL
  })
  existing_ids <- if (!is.null(existing)) existing$match_id else character()

  # Find completed matches missing weather
  fixtures <- load_fixtures(all = TRUE) |>
    dplyr::filter(!is.na(utc_start_time)) |>
    dplyr::mutate(
      venue = torp_replace_venues(venue_name),
      utc_start_time = as.POSIXct(utc_start_time, format = "%Y-%m-%dT%H:%M", tz = "UTC")
    ) |>
    dplyr::filter(
      !is.na(utc_start_time),
      utc_start_time < Sys.time(),
      !match_id %in% existing_ids
    )

  if (nrow(fixtures) == 0) {
    cli::cli_alert_info("Weather already up to date - no new matches to backfill")
    return(invisible(NULL))
  }

  cli::cli_inform("Fetching weather for {nrow(fixtures)} new match{?es}")

  all_grounds <- file_reader("stadium_data", "reference-data") |>
    dplyr::select(venue, Latitude, Longitude) |>
    dplyr::distinct(venue, .keep_all = TRUE) |>
    .add_supplementary_grounds()

  fixtures_geo <- fixtures |>
    dplyr::select(match_id, season, round_number,
                  venue_name, venue, venue_timezone, utc_start_time,
                  home_team_name, away_team_name) |>
    dplyr::left_join(all_grounds, by = "venue") |>
    dplyr::mutate(match_date = as.Date(utc_start_time))

  no_geo <- fixtures_geo |> dplyr::filter(is.na(Latitude))
  if (nrow(no_geo) > 0) {
    missing_venues <- unique(no_geo$venue)
    cli::cli_warn("Skipping {nrow(no_geo)} match{?es} at unmapped venue{?s}: {paste(missing_venues, collapse = ', ')}")
  }
  fixtures_geo <- fixtures_geo |> dplyr::filter(!is.na(Latitude))

  # Fetch per venue batch
  venue_groups <- fixtures_geo |>
    dplyr::group_by(venue, Latitude, Longitude) |>
    dplyr::summarise(
      min_date = min(match_date), max_date = max(match_date),
      n_matches = dplyr::n(), .groups = "drop"
    )

  all_hourly <- list()
  for (i in seq_len(nrow(venue_groups))) {
    vg <- venue_groups[i, ]
    hourly <- tryCatch({
      resp <- httr2::request("https://archive-api.open-meteo.com/v1/archive") |>
        httr2::req_url_query(
          latitude = vg$Latitude, longitude = vg$Longitude,
          start_date = format(vg$min_date, "%Y-%m-%d"),
          end_date = format(vg$max_date, "%Y-%m-%d"),
          hourly = "temperature_2m,precipitation,wind_speed_10m,relative_humidity_2m",
          timezone = "UTC"
        ) |>
        httr2::req_retry(max_tries = 3, backoff = ~ 2) |>
        httr2::req_perform() |>
        httr2::resp_body_json()
      tibble::tibble(
        time = as.POSIXct(unlist(resp$hourly$time), format = "%Y-%m-%dT%H:%M", tz = "UTC"),
        temperature_2m = as.numeric(unlist(resp$hourly$temperature_2m)),
        precipitation = as.numeric(unlist(resp$hourly$precipitation)),
        wind_speed_10m = as.numeric(unlist(resp$hourly$wind_speed_10m)),
        relative_humidity_2m = as.numeric(unlist(resp$hourly$relative_humidity_2m)),
        venue = vg$venue
      )
    }, error = function(e) {
      cli::cli_warn("Weather fetch failed for {vg$venue}: {conditionMessage(e)}")
      NULL
    })
    if (!is.null(hourly)) all_hourly[[i]] <- hourly
    Sys.sleep(0.5)
  }

  if (length(all_hourly) == 0) {
    cli::cli_warn("All weather fetches failed - skipping update")
    return(invisible(NULL))
  }

  hourly_df <- dplyr::bind_rows(all_hourly)

  # Aggregate to match-level (3hr window from kickoff)
  new_weather <- fixtures_geo |>
    dplyr::mutate(kickoff_utc = utc_start_time) |>
    dplyr::left_join(hourly_df, by = "venue", relationship = "many-to-many") |>
    dplyr::filter(time >= kickoff_utc, time < kickoff_utc + lubridate::hours(3)) |>
    dplyr::group_by(match_id, season, round_number,
                    venue_name, venue, home_team_name, away_team_name,
                    Latitude, Longitude, kickoff_utc) |>
    dplyr::summarise(
      temp_avg = mean(temperature_2m, na.rm = TRUE),
      precipitation_total = sum(precipitation, na.rm = TRUE),
      wind_avg = mean(wind_speed_10m, na.rm = TRUE),
      humidity_avg = mean(relative_humidity_2m, na.rm = TRUE),
      weather_hours = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      is_rain = precipitation_total > 0.5,
      is_roof = venue == "Docklands"
    )

  # Warn if matches had no hourly data in the kickoff window
  n_no_weather <- nrow(fixtures_geo) - length(unique(new_weather$match_id))
  if (n_no_weather > 0) {
    cli::cli_warn("{n_no_weather} match{?es} had no hourly weather data in the 3hr kickoff window")
  }

  # Merge with existing and upload
  combined <- dplyr::bind_rows(existing, new_weather) |>
    dplyr::distinct(match_id, .keep_all = TRUE) |>
    dplyr::arrange(season, round_number)

  save_to_release(combined, "weather_data", "weather-data")
  cli::cli_alert_success("Weather updated: {nrow(new_weather)} new + {length(existing_ids)} existing = {nrow(combined)} total")
  invisible(NULL)
}

# Main Entry Point ----

#' Run Daily Data Release
#'
#' Update Injury Data
#'
#' Scrapes the current AFL injury list, parses return rounds, and saves
#' a timestamped snapshot to the torpdata injury-data release.
#'
#' @param season Numeric season year.
#' @keywords internal
update_injury_data <- function(season) {
  cli::cli_progress_step("Updating injury data for {season}")
  inj <- get_all_injuries(season)
  if (nrow(inj) == 0) {
    cli::cli_alert_info("No injuries scraped - skipping save")
    return(invisible(NULL))
  }
  current_round <- get_afl_week()
  inj$return_round <- parse_return_round(inj$estimated_return, season, current_round)
  save_injury_data(inj, season)
  cli::cli_alert_success("Saved injury snapshot: {nrow(inj)} injuries")
  invisible(inj)
}


#' Main entry point for daily automated data release.
#' Only processes current season data to minimize runtime.
#'
#' Returns a release mode string:
#' - `"full"`: new games detected (or forced) — all data types updated
#' - `"team_only"`: no new games but lineup changes detected — only teams,
#'   fixtures, results, and player_details updated
#' - `"none"`: nothing new to release
#'
#' @param force Logical. If TRUE, skip the new games check and force full update.
#' @return Character string: `"full"`, `"team_only"`, or `"none"` (invisibly)
#' @export
run_daily_release <- function(force = FALSE) {
  cli::cli_h1("Daily Data Release")

  # torp H3: stale skip markers from a previous run (or a shared torpdata/data/
  # checkout) must not suppress this run's re-check of previously-failed URLs.
  clear_skip_markers()
  .release_cache$skips <- NULL

  # Ensure cache is cleaned up on exit (even on error)
  on.exit({
    rm(list = ls(.release_cache), envir = .release_cache)
  }, add = TRUE)

  tictoc::tic("total")

  current_season <- get_afl_season()
  current_round <- get_afl_week()

  cli::cli_inform("Season: {current_season}, Round: {current_round}")

  # Determine release mode
  refit_failures <- character()
  # Next season's fixture, every night (fplverse reads it; off-season included).
  refit_failures <- c(refit_failures, update_next_season_fixtures(current_season))
  # ...and its club lists (fplverse's round 1 forecast reads them in March).
  refit_failures <- c(refit_failures, update_next_season_player_details(current_season))
  if (force || has_new_games()) {
    release_mode <- "full"
  } else {
    # A full release republishes the season fit bundle; without one, a vintage
    # bump leaves the published bundle on the old vintage and the live path
    # refuses it (torp#307). Refit just that season. Checked before the lineup
    # check so a preseason of daily lineup changes cannot postpone it.
    refit_failures <- c(refit_failures, .refit_stale_np_fit(current_season))
    # Report-only: which seasons' play-by-play is on old EP/WP models
    # (docs/plans/WPA-REFRESH-GUARD.md). Rebuilding 2021-2025 is part of v18.
    refit_failures <- c(refit_failures, .report_stale_pbp_models(current_season))
    if (has_new_team_data()) {
      release_mode <- "team_only"
    } else {
      # Keep current season's club lists fresh across Jan-Mar preseason (after
      # get_afl_season() rolls over on 1 Jan) and quiet in-season nights (#342).
      refit_failures <- c(refit_failures, update_current_season_player_details_if_changed(current_season))
      cli::cli_alert_info("No new games or lineup changes detected - skipping release")
      tictoc::toc(log = TRUE)
      tictoc::tic.clearlog()
      result <- "none"
      attr(result, "failures") <- refit_failures
      return(invisible(result))
    }
  }

  cli::cli_alert_info("Release mode: {release_mode}")

  if (release_mode == "full") {
    # -----------------------------------------------------------------------
    # 1. Update seasonal _all files (chains + pbp) with current round
    # -----------------------------------------------------------------------
    cli::cli_h2("Updating season files with round {current_round}")
    tictoc::tic("season_data")

    update_season_chains(current_season, current_round)
    update_season_pbp(current_season, current_round)

    tictoc::toc(log = TRUE)
  }

  # -------------------------------------------------------------------------
  # 2. Update season-level data files
  # -------------------------------------------------------------------------
  cli::cli_h2("Updating seasonal data")
  tictoc::tic("seasonal_data")

  seasonal_failures <- character()

  if (release_mode == "full") {
    seasonal_fns <- list(
      xg_data = update_xg_data,
      fixtures = update_fixtures,
      results = update_results,
      player_stats = update_player_stats,
      teams = update_teams,
      player_details = update_player_details,
      player_game_data = update_player_game_data,
      # every scoring event, from the AFL API match item (feeds the blog's
      # chain-events running score); a failure lands in seasonal_failures
      score_events = function(s) update_season_score_events(s, current_round)
    )
  } else {
    # team_only: skip heavy data types that haven't changed
    seasonal_fns <- list(
      teams = update_teams,
      fixtures = update_fixtures,
      results = update_results,
      player_details = update_player_details
    )
  }

  for (nm in names(seasonal_fns)) {
    tryCatch(seasonal_fns[[nm]](current_season), error = function(e) {
      seasonal_failures <<- c(seasonal_failures, nm)
      cli::cli_alert_danger("Failed: {nm}: {conditionMessage(e)}")
    })
  }

  tictoc::toc(log = TRUE)

  # -------------------------------------------------------------------------
  # 3. Update derived data (full mode only)
  # -------------------------------------------------------------------------
  derived_failures <- character()

  if (release_mode == "full") {
    cli::cli_h2("Updating derived data")
    tictoc::tic("derived_data")

    tryCatch(update_player_game_ratings(current_season), error = function(e) {
      derived_failures <<- c(derived_failures, "player_game_ratings")
      cli::cli_alert_danger("Failed: player_game_ratings: {conditionMessage(e)}")
    })
    tryCatch(update_player_season_ratings(current_season), error = function(e) {
      derived_failures <<- c(derived_failures, "player_season_ratings")
      cli::cli_alert_danger("Failed: player_season_ratings: {conditionMessage(e)}")
    })
    tryCatch(update_ep_wp_chart(current_season), error = function(e) {
      derived_failures <<- c(derived_failures, "ep_wp_chart")
      cli::cli_alert_danger("Failed: ep_wp_chart: {conditionMessage(e)}")
    })
    tryCatch(update_psr(current_season), error = function(e) {
      derived_failures <<- c(derived_failures, "psr")
      cli::cli_alert_danger("Failed: psr: {conditionMessage(e)}")
    })
    tryCatch(update_weather(), error = function(e) {
      derived_failures <<- c(derived_failures, "weather")
      cli::cli_alert_danger("Failed: weather: {conditionMessage(e)}")
    })

    tictoc::toc(log = TRUE)
  }

  # -------------------------------------------------------------------------
  # 4. Injury snapshot (both modes — injuries change without new games)
  # -------------------------------------------------------------------------
  tryCatch(update_injury_data(current_season), error = function(e) {
    cli::cli_alert_danger("Failed: injury_data: {conditionMessage(e)}")
  })

  # -------------------------------------------------------------------------
  # Summary
  # -------------------------------------------------------------------------
  tictoc::toc(log = TRUE)

  skips <- .release_cache$skips
  if (length(skips) > 0) {
    cli::cli_alert_warning("{length(skips)} fetch(es) skipped after errors: {paste(skips, collapse = '; ')}")
  }

  all_failures <- c(refit_failures, seasonal_failures, derived_failures)
  if (length(all_failures) > 0) {
    cli::cli_alert_warning("Daily release ({release_mode}) complete with {length(all_failures)} failure{?s}: {paste(all_failures, collapse = ', ')}")
  } else {
    cli::cli_alert_success("Daily release ({release_mode}) complete!")
  }

  # Print timing summary
  cli::cli_h3("Timing Summary")
  timings <- tictoc::tic.log(format = TRUE)
  for (t in timings) {
    cli::cli_inform(t)
  }
  tictoc::tic.clearlog()

  result <- release_mode
  attr(result, "failures") <- all_failures
  attr(result, "skips") <- skips
  invisible(result)
}

# Execute if run as script ----

if (sys.nframe() == 0) {
  # Running as a script
  args <- commandArgs(trailingOnly = TRUE)
  force_flag <- "--force" %in% args

  run_daily_release(force = force_flag)
}
