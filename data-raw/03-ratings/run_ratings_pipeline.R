# Ratings Pipeline
#
# End-to-end script for computing all TORP ratings:
#   Stage 1: Refresh upstream data (player_stats, teams) from AFL API
#   Stage 2: Build player game data from PBP + player_stats + teams
#   Stage 3: Compute EPR ratings per season/round and release
#   Stage 4: Compute team ratings
#   Stage 5: Player game & season ratings (EPV + PSV → torp_value)
#   Stage 6: Compute & release PSR
#
# Usage:
#   Rscript data-raw/03-ratings/run_ratings_pipeline.R
#   Or: source("data-raw/03-ratings/run_ratings_pipeline.R")
#
# CI Usage (from GitHub Actions):
#   Set config variables before sourcing:
#     SEASONS <- NULL; REBUILD_PLAYER_GAME <- TRUE
#   Then source this file - it will skip setting defaults if they already exist.

# Setup ----

library(dplyr)
library(cli)
library(tictoc)
library(piggyback)

devtools::load_all()

# versebus §1.5: pipeline entry points run strict + disable piggyback's
# asset-list memoisation (torp P6) + clear negative-cache markers so a
# previous run's transient failure can't suppress this run's re-check.
Sys.setenv(VERSEBUS_STRICT = "1")
Sys.setenv(piggyback_cache_duration = 1)
clear_skip_markers()

# FABLE-VINTAGE-GUARD-PLAN: refuse to write ratings when the deployed code's
# vintage/constants disagree with what the manifest already published as
# canonical (torp 2026-07-27/28 incident 1).
# RATINGS_VINTAGE is read BELOW, so resolve it here just for the guard: a
# candidate write must be judged as a candidate, not as a canonical write.
.vintage_for_guard <- if (exists("RATINGS_VINTAGE", envir = .GlobalEnv)) get("RATINGS_VINTAGE", envir = .GlobalEnv) else NULL
# The EP/WP model id is read ONCE, here, and the same value is checked now and
# recorded by the manifest write at the end, so a retrain published mid-run
# cannot be stamped onto ratings built on the old models.
.pbp_model_id_for_run <- torp:::.lookup_pbp_model_id()
torp:::check_vintage_alignment(strict = TRUE, candidate = .vintage_for_guard,
                               pbp_model_id = .pbp_model_id_for_run)

# Source daily_release.R into a local env to get update_player_stats() and
# update_teams() without leaking .release_cache and other globals.
.daily_release_env <- new.env(parent = globalenv())
source(here::here("data-raw/01-data/daily_release.R"), local = .daily_release_env)
update_player_stats <- .daily_release_env$update_player_stats
update_teams <- .daily_release_env$update_teams
get_start_round <- .daily_release_env$get_start_round
get_max_round <- .daily_release_env$get_max_round

# Configuration ----
# These defaults are only set if not already defined (allows CI to override)

# Which seasons to process:
#   NULL          = current season only
#   numeric vector = specific seasons (e.g. 2024:2025)
#   TRUE          = all seasons 2021+
if (!exists("SEASONS", envir = .GlobalEnv)) SEASONS <- TRUE

# Whether to re-fetch player_stats + teams from AFL API
if (!exists("REFRESH_UPSTREAM", envir = .GlobalEnv)) REFRESH_UPSTREAM <- TRUE

# Whether to rebuild player game tables from PBP
if (!exists("REBUILD_PLAYER_GAME", envir = .GlobalEnv)) REBUILD_PLAYER_GAME <- TRUE

# Full rebuild vs incremental (only configured seasons)
if (!exists("REBUILD_ALL_RATINGS", envir = .GlobalEnv)) REBUILD_ALL_RATINGS <- TRUE

# Which rating vintage this run publishes (decision D-DEF3, see
# docs/plans/RATING-VERSIONING-PLAN.md). NULL = the canonical
# torp_ratings.parquet, i.e. exactly today's behaviour and the safe default.
# Set to a label such as "v2" to publish a CANDIDATE vintage alongside
# canonical without touching it. Promotion is a separate, deliberate act --
# this script must never promote.
if (!exists("RATINGS_VINTAGE", envir = .GlobalEnv)) RATINGS_VINTAGE <- NULL
# NOTE: these must NOT be dot-prefixed. A variable named `.foo` interpolated
# into cli::cli_abort()/cli_warn() collides with cli's own `{.val}`-style
# markup and hard-errors at runtime -- it crashed a real production run once.
vintage_file <- torp:::.rating_vintage_file(RATINGS_VINTAGE)
vintage_stem <- torp:::.rating_vintage_stem(RATINGS_VINTAGE)
if (!is.null(RATINGS_VINTAGE)) {
  cli::cli_alert_info(
    "Publishing CANDIDATE rating vintage {.val {RATINGS_VINTAGE}} to {.file {vintage_file}} -- canonical torp_ratings.parquet is untouched"
  )
}

# Resolve seasons ----

resolve_seasons <- function(seasons) {
  if (is.null(seasons)) return(get_afl_season())
  if (isTRUE(seasons)) return(2021:get_afl_season())
  seasons
}

seasons <- resolve_seasons(SEASONS)

cli::cli_h1("EPR Ratings Pipeline")
cli::cli_inform("Seasons: {paste(seasons, collapse = ', ')}")
cli::cli_inform("Refresh upstream: {REFRESH_UPSTREAM}")
cli::cli_inform("Rebuild player game: {REBUILD_PLAYER_GAME}")
cli::cli_inform("Rebuild all ratings: {REBUILD_ALL_RATINGS}")

# Stage 1: Refresh Upstream Data ----

if (REFRESH_UPSTREAM) {
  cli::cli_h2("Stage 1: Refresh Upstream Data")
  tictoc::tic("stage_1_upstream")

  for (s in seasons) {
    if (s > get_afl_season()) {
      cli::cli_alert_info("Skipping Stage 1 for future preseason year {s} (no played matches yet)")
      next
    }
    tryCatch({
      cli::cli_progress_step("Refreshing player_stats and teams for {s}")
      update_player_stats(s)
      update_teams(s)
    }, error = function(e) {
      cli::cli_alert_danger("Failed to refresh upstream for {s}: {conditionMessage(e)}")
    })
  }

  tictoc::toc(log = TRUE)
} else {
  cli::cli_alert_info("Skipping Stage 1 (REFRESH_UPSTREAM = FALSE)")
}

# Stage 2: Build Player Game Data + Release ----

stage2_failed_seasons <- character()

if (REBUILD_PLAYER_GAME) {
  cli::cli_h2("Stage 2: Build Player Game Data")
  tictoc::tic("stage_2_player_game")

  # Load ONE season at a time, inside the loop.
  #
  # This used to batch-load every season up front to get a parallel curl
  # download, then subset per season. PBP alone is ~0.4 GB per season (348,608
  # rows for 2024) and chains are bigger, so six seasons stayed resident while
  # the loop only ever needed one -- and create_player_game_data() allocates on
  # top of that. On 2026-08-18 it killed Rscript.exe outright partway through
  # 2024: a Windows Application Error with no R-level message, which reads like
  # a crash in the building code rather than memory exhaustion. Each death then
  # orphaned an Rscript still holding 2-3 GB, so every retry began with less
  # headroom than the one before.
  #
  # The batched download is the only thing given up, and it is the cheap half of
  # this stage; peak memory is the half that decides whether the run finishes.
  for (s in seasons) {
    if (s > get_afl_season()) {
      cli::cli_alert_info("Skipping Stage 2 for future preseason year {s} (no played matches yet)")
      next
    }
    tryCatch({
      cli::cli_progress_step("Building player game data for {s}")

      pbp <- load_pbp(s, rounds = TRUE)
      chains <- load_chains(s, rounds = TRUE)
      pstats <- load_player_stats(s)
      teams_data <- load_teams(s)

      cli::cli_inform("  PBP: {nrow(pbp)} rows | chains: {nrow(chains)} rows | player_stats: {nrow(pstats)} rows | teams: {nrow(teams_data)} rows")
      if (nrow(pbp) == 0) {
        cli::cli_alert_danger("No PBP data for {s} - skipping")
        stage2_failed_seasons <- c(stage2_failed_seasons, as.character(s))
        next
      }

      pgd <- create_player_game_data(pbp, pstats, teams_data, chains = chains)
      cli::cli_inform("  Player game data: {nrow(pgd)} rows")

      file_name <- paste0("player_game_", s)
      save_to_release(pgd, torp:::.vintage_asset_stem(file_name, RATINGS_VINTAGE), "player_game-data")
      cli::cli_alert_success("Released {file_name} ({nrow(pgd)} rows)")

      # Hand this season's memory back before the next one loads. Without the
      # explicit gc() R can hold several seasons' worth of freed-but-unreturned
      # pages, which puts back the peak the per-season load just removed.
      rm(pbp, chains, pstats, teams_data, pgd)
      invisible(gc(verbose = FALSE))
    }, error = function(e) {
      cli::cli_alert_danger("Failed to build player game data for {s}: {conditionMessage(e)}")
      stage2_failed_seasons <<- c(stage2_failed_seasons, as.character(s))
    })
  }

  if (length(stage2_failed_seasons) > 0) {
    cli::cli_alert_danger("Stage 2 failed for seasons: {paste(stage2_failed_seasons, collapse = ', ')} - Stage 3 will use stale player game data for these")
  }

  tictoc::toc(log = TRUE)
} else {
  cli::cli_alert_info("Skipping Stage 2 (REBUILD_PLAYER_GAME = FALSE)")
}

# Stage 3: Compute EPR Ratings + Release ----

cli::cli_h2("Stage 3: Compute EPR Ratings")
tictoc::tic("stage_3_ratings")

# Reload player game data fresh (Stage 2 may have uploaded new files with
# additional columns like WPA; the in-memory data from Stage 2's load_pbp
# is stale relative to the new player_game releases)
cli::cli_progress_step("Loading all player game data")
clear_all_cache()

# Stage 2 just wrote these files to the release, so Stage 3 must read what it
# wrote. load_player_game_data() prefers a local torpdata/data sibling when one
# exists (get_local_data_dir()), which on a developer machine can be months
# stale for some seasons -- and a stale season silently destroys its ratings
# (see adjust_epv_for_opponents()'s guard, and the 2026-07-27 incident where
# local 2022/2025 were three months old and both seasons' ratings deflated).
#
# Point the loader at the release for the duration of this stage.
# Wrapped in a function deliberately: on.exit() only attaches to a function
# frame. Registered at script top level it never fires, so an error inside the
# load would leave torp.local_data_dir pointing somewhere wrong for the rest of
# the session -- silently disabling local data for every later call, with
# nothing pointing at the cause. This script is documented as source()-able, so
# that leak is a realistic path.
#
# NA is the explicit disable sentinel (see get_local_data_dir()). Setting a
# non-existent path does NOT work: it falls through to the sibling auto-detect
# and re-finds the same directory.
.load_pgd_from_release <- function() {
  local_dir <- get_local_data_dir()
  if (!is.null(local_dir)) {
    cli::cli_alert_info(
      "Ignoring local data dir {.path {local_dir}} for Stage 3 -- reading the release Stage 2 just wrote")
  }
  withr::local_options(list(torp.local_data_dir = NA))
  stopifnot(is.null(get_local_data_dir()))   # assert the bypass actually took
  load_player_game_data(TRUE, version = RATINGS_VINTAGE)
}
all_pgd <- .load_pgd_from_release()
cli::cli_inform("Player game data loaded: {nrow(all_pgd)} rows, {ncol(all_pgd)} cols")

# Schema-consistency check across seasons: a mixed-vintage load (some seasons
# pre-rename, some post) is exactly what produced the 2026-07-27 incident, and
# it is invisible in row counts.
.adj_cols <- grep("_adj$", names(all_pgd), value = TRUE)
if (length(.adj_cols) > 0 && "season" %in% names(all_pgd)) {
  # Subset to the columns used BEFORE as.data.table() so the copy is of season +
  # the _adj columns, not the whole player-game table.
  .cov <- data.table::as.data.table(as.list(all_pgd)[c("season", .adj_cols)])[
    , lapply(.SD, function(x) mean(!is.na(x))), by = "season", .SDcols = .adj_cols]
  .mixed <- .adj_cols[vapply(.adj_cols, function(cc) {
    v <- .cov[[cc]]; any(v < 0.01) && any(v > 0.99)
  }, logical(1))]
  if (length(.mixed) > 0) {
    # Assumption worth knowing if this ever false-positives: today every
    # _adj-suffixed column is produced together in one mutate() block in
    # create_player_game_data(), so none is legitimately season-limited. If a
    # metric is ever added that only exists from some season onward, this
    # generic threshold would abort every rebuild and needs an allowlist.
    cli::cli_abort(c(
      "Mixed-vintage player game data: column{?s} {.val {.mixed}} {?is/are} populated for some seasons and empty for others.",
      "x" = "Rebuilding on this would silently deflate the empty seasons' ratings.",
      "i" = "Per-season coverage:\n{paste(utils::capture.output(print(.cov)), collapse = '\n')}"
    ), class = c("torp_error_stale_input", "vb_error_integrity"))
  }
}

# Convert to keyed data.table once — avoids full copy on every round call
data.table::setDT(all_pgd)

# Apply EPV opponent adjustment — adds _oadj columns used by EPR
cli::cli_progress_step("Applying EPV opponent adjustment")
all_pgd <- adjust_epv_for_opponents(all_pgd)

# Positional LEVEL correction, applied here and not earlier. It has to run
# after the opponent adjustment (which would otherwise reintroduce a level on
# top of it) and before both consumers -- EPR aggregation below and
# .compute_player_game_ratings() in stage 5 -- so a single call covers the
# published ratings and the per-game displays.
if (isTRUE(EPV_LEVEL_CENTRE)) {
  cli::cli_progress_step("Centring EPV on listed-position levels")
  all_pgd <- centre_epv_by_position(all_pgd)

  # Verify it took. The check itself lives in R/centring_verification.R so
  # CI exercises it -- it ran only in production until 2026-08-11.
  verify_epv_level_centring(all_pgd)
}

data.table::setkey(all_pgd, match_id)

# Pre-load shared data once — avoids ~145 redundant loads per full rebuild
cli::cli_progress_step("Pre-loading shared reference data")
# A failed/empty load is fatal: continuing would feed a constant (or absent)
# squad_selection_rating into pred_tog and publish the changed numbers.
shared_stat_ratings <- tryCatch(get_player_stat_ratings(current = FALSE), error = function(e) {
  cli::cli_abort(c("Could not load stat ratings; refusing to build ratings without them.",
                   "x" = conditionMessage(e)),
                 class = c("torp_error_stat_ratings", "vb_error_integrity"), parent = e)
})
if (is.null(shared_stat_ratings) || nrow(shared_stat_ratings) == 0) {
  cli::cli_abort("Stat ratings came back empty; refusing to build ratings without them.",
                 class = c("torp_error_stat_ratings", "vb_error_integrity"))
}
# Backwards compat: rename time_on_ground_rating → cond_tog_rating if needed
{
  if (!"cond_tog_rating" %in% names(shared_stat_ratings) && "time_on_ground_rating" %in% names(shared_stat_ratings)) {
    shared_stat_ratings$cond_tog_rating <- shared_stat_ratings$time_on_ground_rating
  }
  # Also handle old _skill column names during transition
  if (!"cond_tog_rating" %in% names(shared_stat_ratings) && "cond_tog_skill" %in% names(shared_stat_ratings)) {
    shared_stat_ratings$cond_tog_rating <- shared_stat_ratings$cond_tog_skill
  }
  if (!"squad_selection_rating" %in% names(shared_stat_ratings)) {
    if ("squad_selection_skill" %in% names(shared_stat_ratings)) {
      shared_stat_ratings$squad_selection_rating <- shared_stat_ratings$squad_selection_skill
    } else {
      # No constant-1 fallback: it silently changes pred_tog and so the published ratings.
      cli::cli_abort("Stat ratings are missing squad_selection_rating (and squad_selection_skill); refusing to build ratings.",
                     class = c("torp_error_stat_ratings", "vb_error_integrity"))
    }
  }
}
shared_fixtures <- load_fixtures(unique(c(get_afl_season(TRUE), as.integer(seasons))))

# Stage 3's per-season builder now lives in the package as
# torp:::.build_epr_season() so it can be called WITHOUT publishing --
# see R/ratings_build.R and build_ratings_history(). It was defined here,
# inside a script that writes to GitHub Releases, which meant the only way
# to get a ratings history was to publish one.

torp_season_list <- list()
failed_seasons <- character()
empty_seasons <- character()

for (s in seasons) {
  tryCatch({
    s_fix_rounds <- shared_fixtures$round_number[shared_fixtures$season == s]
    start_round <- if (length(s_fix_rounds) > 0) min(s_fix_rounds, na.rm = TRUE) else get_start_round(s)
    max_round <- if (s == get_afl_season()) {
      get_afl_week(type = "next")
    } else if (s > get_afl_season()) {
      start_round
    } else {
      28
    }

    cli::cli_h3("Computing ratings for {s} (rounds {start_round}-{max_round})")
    tictoc::tic(paste0("ratings_", s))

    torp_df <- torp:::.build_epr_season(s, start_round:max_round, all_pgd, shared_stat_ratings, shared_fixtures)
    cli::cli_inform("  {s}: {nrow(torp_df)} rating rows")

    if (nrow(torp_df) == 0) {
      empty_seasons <<- c(empty_seasons, as.character(s))
    }

    torp_season_list[[as.character(s)]] <- torp_df

    tictoc::toc(log = TRUE)
  }, error = function(e) {
    cli::cli_alert_danger("Failed to compute ratings for {s}: {conditionMessage(e)}")
    failed_seasons <<- c(failed_seasons, as.character(s))
  })
}

torp_new <- dplyr::bind_rows(torp_season_list)
cli::cli_inform("New ratings computed: {nrow(torp_new)} rows")

if (length(failed_seasons) > 0) {
  cli::cli_alert_danger("Failed seasons: {paste(failed_seasons, collapse = ', ')}")
}
if (length(empty_seasons) > 0) {
  cli::cli_alert_info("Empty seasons (no data available yet): {paste(empty_seasons, collapse = ', ')}")
}
if (length(failed_seasons) == length(seasons)) {
  cli::cli_abort("All seasons failed to compute - aborting pipeline")
}
if (nrow(torp_new) == 0 && length(failed_seasons) == 0) {
  cli::cli_alert_info("No new ratings computed (pre-season or no games played yet) - exiting gracefully")
}

if (nrow(torp_new) > 0) {
  # Load existing full-history ratings unconditionally (needed both for the
  # incremental upsert AND as a floor-guard reference when REBUILD_ALL_RATINGS
  # is set). A transient read failure must never be treated as "no existing
  # ratings" -- torp P1/P8: that collapses to overwriting full-history
  # ratings-data with just the seasons computed this run.
  # The fresh-start check is per-VINTAGE, not per-tag: publishing a candidate
  # must neither trip the guard protecting canonical nor bypass its own. A full
  # rebuild replaces the whole file, so it skips that check (as it always has)
  # and is floor-guarded below instead.
  existing <- .read_accumulating_asset(
    vintage_file, "ratings-data",
    read = function() load_torp_ratings(version = RATINGS_VINTAGE),
    empty_is_absent = TRUE,
    confirm = !REBUILD_ALL_RATINGS
  )

  if (!REBUILD_ALL_RATINGS) {
    cli::cli_progress_step("Incremental update: upserting into existing ratings")

    if (!is.null(existing)) {
      # Deduplicate both sides by row_id (keeps first occurrence)
      n_dup_existing <- sum(duplicated(existing$row_id))
      n_dup_new <- sum(duplicated(torp_new$row_id))
      if (n_dup_existing > 0) {
        cli::cli_alert_danger("Existing ratings had {n_dup_existing} duplicate row_id{?s} (keeping first)")
      }
      if (n_dup_new > 0) {
        cli::cli_alert_danger("New ratings had {n_dup_new} duplicate row_id{?s} (keeping first)")
      }
      existing <- dplyr::distinct(existing, row_id, .keep_all = TRUE)
      torp_new <- dplyr::distinct(torp_new, row_id, .keep_all = TRUE)
      torp_df_total <- existing |>
        dplyr::rows_upsert(torp_new, by = "row_id")
      if (nrow(torp_df_total) < nrow(existing)) {
        cli::cli_abort("Row count decreased after upsert ({nrow(existing)} -> {nrow(torp_df_total)}) - possible data corruption")
      }
      cli::cli_inform("Upserted into existing: {nrow(torp_df_total)} total rows (was {nrow(existing)})")
    } else {
      # Confirmed absent (first-ever publish) by .read_accumulating_asset()
      # above -- fresh build is legitimate.
      torp_df_total <- torp_new
    }
  } else {
    # REBUILD_ALL_RATINGS: torp_new REPLACES the whole file, so it must actually
    # cover full history. A run that lost a season to a transient error still
    # reaches here -- only an ALL-seasons failure aborts above -- and would
    # publish a "full history" that silently drops that season's rows.
    #
    # The floor guard below is not sufficient cover for this. It runs only when
    # `existing` loaded, and `existing` is legitimately NULL on the first build
    # of any new vintage: precisely the v3 candidate build this pipeline was
    # just used for. So the one run with no prior file to compare against was
    # also the one with no protection at all. Refuse instead.
    if (length(failed_seasons) > 0) {
      cli::cli_abort(c(
        "Refusing to publish a full rebuild that lost {length(failed_seasons)} season{?s}: {paste(failed_seasons, collapse = ', ')}.",
        "x" = "REBUILD_ALL_RATINGS replaces the entire file, so a partial result publishes as though that history never existed.",
        "i" = "Re-run those seasons, or use the incremental path to upsert what did compute."
      ), class = "torp_error_partial_full_rebuild")
    }
    torp_df_total <- torp_new
  }

  # Floor-guard against the existing release when there is one. On a brand-new
  # vintage there is nothing to compare against, which is why the partial-rebuild
  # refusal above cannot be delegated to this check.
  if (!is.null(existing)) {
    vb_guard_accumulate(existing, torp_df_total, floor = 0.9)
  }

  # Blend PSR into ratings so the release has torp/psr/osr/dsr columns.
  # torp_df_total is always the full historical table (upserted into the
  # existing release above), so PSR must cover ALL seasons too -- otherwise
  # historical rows find no per-round match in calculate_torp() and fall back
  # to the current snapshot, leaving psr/osr/dsr flat across history (#88).
  # Published ratings compare each player with his listed position for that
  # season (Thread G, v16). The match model computes its own career-centred
  # PSR. The listing is loaded ONCE and reused by stage 6, so psr-data and
  # torp_ratings$psr cannot be centred on different loads.
  #
  # A failure here is fatal. It used to warn and publish torp_ratings without
  # psr/torp: save_to_release() checks only row counts, so that release looked
  # fine.
  stat_ratings <- load_player_stat_ratings(TRUE)
  # The stat ratings are rebuilt by hand (data-raw/06-stat-ratings), so check
  # they have kept up with the games before blending them in (torp#289).
  .pgd_round_col <- intersect(c("round", "round_number"), names(all_pgd))[1]
  # Without a round column the latest round is -Inf and the check passes silently.
  stopifnot(!is.na(.pgd_round_col))
  .latest_season <- max(all_pgd$season, na.rm = TRUE)
  torp:::.assert_stat_ratings_fresh(
    stat_ratings, .latest_season,
    latest_round = max(as.integer(all_pgd[[.pgd_round_col]][all_pgd$season == .latest_season]),
                       na.rm = TRUE)
  )
  published_listing <- if (identical(PSR_PUBLISHED_CENTRE, "listed")) {
    .load_season_listing(unique(stat_ratings$season))
  }
  psr_df <- .compute_psr_from_stat_ratings(stat_ratings, psr_centre = PSR_PUBLISHED_CENTRE,
                                           season_listing = published_listing)
  if (is.null(psr_df) || nrow(psr_df) == 0 || !"psr" %in% names(psr_df)) {
    cli::cli_abort("PSR for the ratings release came back empty -- refusing to publish torp_ratings without psr/torp.")
  }
  # Position-centre EPR BEFORE blending, so `torp` is built from the same
  # centred channels it will be published alongside. Centring afterwards would
  # leave torp derived from uncentred EPR and silently inconsistent with it.
  if (isTRUE(EPR_POSITION_CENTRE)) {
    torp_df_total <- centre_epr_by_position(torp_df_total)

    # Verify it took. Lives in R/centring_verification.R so CI exercises it.
    verify_epr_position_centring(torp_df_total)
  }

  # Attach per-(player_id, season, round) days_since_last for additive
  # longitudinal concave age delta (torp#359: peak 25.1, zero veteran double-penalty).
  .fix_ref_dt <- data.table::as.data.table(shared_fixtures)[
    !is.na(round_number),
    .(ref_date = as.Date(min(utc_start_time))),
    by = .(season = as.numeric(season), round = as.integer(round_number))
  ]
  .pgd_dates <- unique(all_pgd[!is.na(utc_start_time),
                               .(player_id = as.character(player_id),
                                 match_date = as.Date(utc_start_time))])
  data.table::setkey(.pgd_dates, player_id, match_date)
  .pgd_dates[, last_match_date := match_date]
  .t_dt <- data.table::as.data.table(torp_df_total)
  .t_dt[, `:=`(.pid = as.character(player_id), .s = as.numeric(season), .r = as.integer(round))]
  .t_dt[.fix_ref_dt, ref_date := i.ref_date, on = c(.s = "season", .r = "round")]
  .t_dt[, .lookup_date := ref_date - 1L]
  .t_dt <- .pgd_dates[.t_dt, on = .(player_id = .pid, match_date = .lookup_date), roll = TRUE]
  .t_dt[, days_since_last := pmax(0, as.numeric(ref_date - last_match_date))]
  .t_dt[, c("match_date", "last_match_date", ".s", ".r") := NULL]

  # PSR presence is guaranteed by the abort above.
  torp_df_total <- calculate_torp(as.data.frame(.t_dt), psr_df, apply_age = TRUE)
  torp_df_total <- dplyr::select(torp_df_total, -dplyr::any_of(c("ref_date", "days_since_last")))
  rm(.fix_ref_dt, .pgd_dates, .t_dt)
  cli::cli_alert_success("Blended PSR + concave age delta into ratings ({sum(!is.na(torp_df_total$torp))} rows with torp)")

  # Manifest-backed second opinion on top of the vb_guard_accumulate() above.
  # That one compares against `existing` as loaded in this process; if the load
  # itself came back partial — the failure mode that corrupted two published
  # rating seasons on 2026-07-27, when a stale local dir shadowed the release —
  # its baseline shrinks with it and the check passes. bus_manifest.json records
  # what was published, so a bad local read cannot move it. Inert (by design)
  # when the vintage stem changes, since a new asset name has no prior entry.
  save_to_release(torp_df_total, vintage_stem, "ratings-data", prev_rows_floor = 0.9)

  uploaded <- tryCatch(load_torp_ratings(version = RATINGS_VINTAGE), error = function(e) NULL)
  if (is.null(uploaded) || nrow(uploaded) != nrow(torp_df_total)) {
    cli::cli_alert_danger("Upload verification failed - piggyback cache delay may be the cause")
    cli::cli_abort(c("Could not read {vintage_stem} back after upload (or the row count differs); not publishing the manifest.",
                     "i" = "Re-run once the release cache has caught up."),
                   class = c("torp_error_upload_verification", "vb_error_integrity"))
  }
  cli::cli_alert_success("Released {vintage_stem} ({nrow(torp_df_total)} rows)")

  # Provenance: record which constants produced this vintage. Never sets
  # `canonical` -- promotion is deliberate and separate.
  tryCatch(
    # For a CANONICAL run the label comes from the CONSTANTS (RATING_VINTAGE),
    # not the filename. Regenerating canonical under new constants writes
    # torp_ratings.parquet while the vintage is "v2" -- deriving the label from
    # the filename would record that file as v1, i.e. label the new data as the
    # data it replaced.
    #
    # A CANDIDATE run records under its OWN label. Using RATING_VINTAGE there
    # overwrites the canonical vintage's entry with the candidate's file and row
    # count, leaving the manifest describing data that canonical is not. Not
    # hypothetical: the v3 candidate build on 2026-08-18 left the published
    # manifest reading v2 -> torp_ratings_v3.parquet, rows 133364, while
    # canonical was still the 08-17 v2 file. The manifest is what licenses a
    # ratings write, so a wrong entry is worse than a missing one.
    #
    # canonical is still set only when this run wrote canonical.
    torp:::publish_ratings_manifest(
      nrow(torp_df_total),
      version = if (is.null(RATINGS_VINTAGE)) torp:::RATING_VINTAGE else RATINGS_VINTAGE,
      file = vintage_file,
      set_canonical = is.null(RATINGS_VINTAGE),
      pbp_model_id = .pbp_model_id_for_run
    ),
    # A failed manifest publish FAILS the run. It used to cli_warn(), which R
    # defers to the end of the script and folds into "There were 35 warnings":
    # on 2026-09-17 the manifest was lost that way and the run reported success.
    # The ratings above are already uploaded; failing here is only the signal.
    error = function(e) cli::cli_abort(c("Could not publish the ratings manifest.",
                                         "x" = conditionMessage(e)), parent = e)
  )
}

tictoc::toc(log = TRUE)

# Stage 4: Compute Team Ratings ----

cli::cli_h2("Stage 4: Compute Team Ratings")
tictoc::tic("stage_4_team_ratings")

tryCatch({
  # Use the just-released torp_ratings (or the one we built above)
  ratings_for_teams <- if (exists("torp_df_total") && nrow(torp_df_total) > 0) {
    torp_df_total
  } else {
    load_torp_ratings(version = RATINGS_VINTAGE)
  }

  cli::cli_inform("Building team ratings from {nrow(ratings_for_teams)} player rating rows")

  # Weighted sum that answers NA when it has nothing to sum, instead of 0.
  # See the team_torp comment below for why that distinction is load-bearing.
  .wsum <- function(x, w) {
    if (is.null(x) || all(is.na(x))) return(NA_real_)
    round(sum(x * w, na.rm = TRUE), 2)
  }

  team_ratings <- ratings_for_teams |>
    dplyr::filter(!is.na(.data$epr)) |>
    dplyr::group_by(.data$season, .data$round, .data$team) |>
    dplyr::mutate(
      # Scale pred_tog to sum to 18 per team (18 full-game equivalents)
      team_tog_sum = sum(.data$pred_tog, na.rm = TRUE),
      tog_wt = dplyr::if_else(.data$team_tog_sum > 0,
                               .data$pred_tog * 18 / .data$team_tog_sum, 0)
    ) |>
    dplyr::summarise(
      # team_torp is the headline team rating: TORP is the composed player
      # metric (0.5*EPR + 0.5*PSR), and on the same pred_tog weighting it beats
      # both components at predicting the next round's margin. Added
      # 2026-08-12; measurement in
      # ../../../docs/reviews/2026-08-12-TEAM-RATING-CALIBRATION.md.
      # season_sim.R prefers it and falls back to team_epr on releases
      # published before this ran.
      #
      # .wsum(), not sum(..., na.rm = TRUE). calculate_torp() -- the only step
      # that adds `torp`/`psr` -- always runs when ratings are published
      # (the PSR gate above aborts otherwise), but a round's rows can still lack
      # it, e.g. when Stage 4 falls back to a previously released table. Those rows carry NA torp (the column survives the
      # rows_upsert from previous rows). `sum(all-NA, na.rm = TRUE)` is 0, NOT
      # NA, so every team's team_torp would publish as exactly 0.00 -- a
      # perfectly-shaped column asserting that all 18 teams are identical.
      # season_sim.R would prefer it over team_epr and simulate a league with
      # no team differentiation at all, silently. NA is the honest answer and
      # lets the consumer fall back.
      #
      # The EPR family below uses .wsum() too, for consistency rather than
      # because it is currently reachable -- and the distinction is worth writing
      # down, because a #148 review finding recorded these as unguarded and that
      # overstated the risk.
      #
      # They are already protected, but by an invariant living in a DIFFERENT
      # FILE, and it is worth naming the RIGHT one -- an earlier version of this
      # comment cited the wrong enforcement point.
      #
      # `epr` is built as the sum of its four channels in player_ratings.R:331
      # and :453, but that is not what guards this stage: line 422 above runs
      # centre_epr_by_position() (EPR_POSITION_CENTRE is TRUE,
      # constants_ratings.R:787), which REBUILDS epr from the centred channels at
      # player_ratings.R:731-735 and sets `epr := NA_real_` on any row where ANY
      # channel is non-finite. That is a stronger invariant than the sum -- not
      # "all four NA" but "any one non-finite" -- and it is the one the
      # `!is.na(epr)` filter above then acts on.
      #
      # So the operative chain is: any channel non-finite -> epr NA -> row
      # filtered out. Change the NA propagation in centre_epr_by_position() and
      # these five columns lose their protection; changing the formula at :331
      # or :453 alone would not, because centring re-enforces it afterwards.
      #
      # Measured 2026-08-15 over all 132,552 player-rounds: the NA masks of
      # epr / epr_recv / epr_disp / epr_spoil / epr_hitout / torp are
      # *identical*, 0 differing rows, and no channel is all-NA in any of the
      # 2,934 team-rounds.
      #
      # So this change is a no-op today -- verified identical() on all five
      # columns across every team-round -- and it is here so the safety of a
      # published column does not rest on that chain holding. If it breaks, the
      # bare sum() would silently publish 0.00, and season_sim.R's degenerate-
      # column demotion inspects only team_torp/team_epr, so a flat channel
      # column would sail straight through.
      team_torp    = .wsum(.data$torp, .data$tog_wt),
      team_psr     = .wsum(.data$psr, .data$tog_wt),
      team_epr     = .wsum(.data$epr, .data$tog_wt),
      team_epr_recv    = .wsum(.data$epr_recv, .data$tog_wt),
      team_epr_disp    = .wsum(.data$epr_disp, .data$tog_wt),
      team_epr_spoil   = .wsum(.data$epr_spoil, .data$tog_wt),
      team_epr_hitout  = .wsum(.data$epr_hitout, .data$tog_wt),
      top_player   = .data$player_name[which.max(.data$epr)],
      top_epr      = round(max(.data$epr, na.rm = TRUE), 2),
      n_players    = sum(.data$pred_tog > 0),
      .groups = "drop"
    ) |>
    dplyr::arrange(.data$season, .data$round, -.data$team_epr)

  save_to_release(team_ratings, torp:::.vintage_asset_stem("team_ratings", RATINGS_VINTAGE), "team_ratings-data")
  cli::cli_alert_success("Released team_ratings ({nrow(team_ratings)} rows)")
}, error = function(e) {
  cli::cli_alert_danger("Failed to compute team ratings: {conditionMessage(e)}")
})

tictoc::toc(log = TRUE)

# Stage 5: Compute Player Game & Season Ratings ----

cli::cli_h2("Stage 5: Player Game & Season Ratings")
tictoc::tic("stage_5_derived_ratings")

# Stage 5 needs every season at once, so it loads them here. Stage 2 used to
# leave an all-seasons player_stats behind that this reused; it now loads one
# season at a time (see its comment), so the exists() check is a no-op today and
# kept only so a caller who does define all_pstats is not overridden.
played_stage5 <- intersect(seasons, unique(all_pgd$season))
if (!exists("all_pstats")) {
  all_pstats <- if (length(played_stage5) > 0) load_player_stats(played_stage5) else data.frame()
}

stage5_failed_seasons <- character()
for (s in seasons) {
  tryCatch({
    start_round <- get_start_round(s)
    max_round <- get_max_round(s)

    pgd <- all_pgd[all_pgd$season == s, ]
    if (nrow(pgd) == 0) next

    # Player game ratings (EPV-based)
    pgr <- .compute_player_game_ratings(pgd, s, start_round:max_round)

    # PSV (box-score value) and per-game TORP value, shared with the daily
    # release so the two writers of player_game_ratings_<season> can't drift.
    # strict: a season whose PSV failed, or left any row NA, is not written, so
    # its existing release (if this vintage has one) stays in place rather than
    # being overwritten EPV-only. The blog's game-logs gate refuses NA psv, so such
    # a file blocks every AFL build; daily_release.R guards the same way. As
    # published on 2026-10-18 every season 2021-2026 had PSV on all rows.
    pstats_season <- data.table::as.data.table(all_pstats[all_pstats$season == s, ])
    # Last season seeds the stat opponent adjustment (A162). Taken from
    # all_pstats when this run loaded it; otherwise NULL makes the helper load
    # it, and under strict a failed load aborts rather than starting cold.
    pstats_prev <- if (any(all_pstats$season == s - 1L)) {
      data.table::as.data.table(all_pstats[all_pstats$season == s - 1L, ])
    } else NULL
    pgr <- .add_psv_to_game_ratings(pgr, pstats_season, s, strict = TRUE,
                                    history_stats = pstats_prev)

    file_name <- paste0("player_game_ratings_", s)
    save_to_release(pgr, torp:::.vintage_asset_stem(file_name, RATINGS_VINTAGE), "player_game_ratings-data")
    cli::cli_alert_success("Released {file_name} ({nrow(pgr)} rows)")

    # Player season ratings
    psr <- .compute_player_season_ratings(pgr)
    file_name <- paste0("player_season_ratings_", s)
    save_to_release(psr, torp:::.vintage_asset_stem(file_name, RATINGS_VINTAGE), "player_season_ratings-data")
    cli::cli_alert_success("Released {file_name} ({nrow(psr)} rows)")
  }, error = function(e) {
    stage5_failed_seasons <<- c(stage5_failed_seasons, as.character(s))
    cli::cli_alert_danger("Failed derived ratings for {s}: {conditionMessage(e)}")
  })
}
if (length(stage5_failed_seasons) > 0) {
  cli::cli_alert_danger("Stage 5 failed for seasons: {paste(stage5_failed_seasons, collapse = ', ')} - their player game/season ratings were not written this run")
}

tictoc::toc(log = TRUE)

# Stage 6: Compute & Release PSR ----

cli::cli_h2("Stage 6: Compute & Release PSR")
tictoc::tic("stage_6_psr")

stage6_failed <- FALSE  # read by rebuild_everything.R Phase 8's failure log
tryCatch({
  stat_ratings <- load_player_stat_ratings(TRUE)
  psr_coef_path <- file.path("data-raw", "cache-stat-ratings", "psr_coefficients.csv")
  if (!file.exists(psr_coef_path)) {
    psr_coef_path <- system.file("extdata", "psr_coefficients.csv", package = "torp")
  }
  if (file.exists(psr_coef_path) && nchar(psr_coef_path) > 0) {
    coef_df <- utils::read.csv(psr_coef_path)
    # Same centring key AND the same listing load as the torp_ratings blend
    # above, so psr-data and torp_ratings$psr agree.
    stat_ratings <- .attach_psr_key(
      stat_ratings, PSR_PUBLISHED_CENTRE,
      season_listing = if (exists("published_listing")) published_listing)
    psr_all <- calculate_psr(stat_ratings, coef_df, psr_centre = PSR_PUBLISHED_CENTRE)
    cli::cli_inform("PSR computed for {nrow(psr_all)} player-rounds across {length(unique(psr_all$season))} seasons")

    for (s in sort(unique(psr_all$season))) {
      psr_season <- psr_all[psr_all$season == s, ]
      file_name <- paste0("psr_", s)
      save_to_release(psr_season, torp:::.vintage_asset_stem(file_name, RATINGS_VINTAGE), "psr-data")
      cli::cli_alert_success("Released {file_name} ({nrow(psr_season)} rows)")
    }
  } else {
    cli::cli_warn("PSR coefficient file not found - skipping PSR release")
  }
}, error = function(e) {
  stage6_failed <<- TRUE
  cli::cli_alert_danger("Failed to compute/release PSR: {conditionMessage(e)}")
})

tictoc::toc(log = TRUE)

# Stage 7: Compute & Release AFLW PSR ----
#
# SCORING only. data-raw/06-stat-ratings/aflw_run_pipeline.R is the TRAINING
# script -- it refits glmnet and rewrites inst/extdata/*_coefficients_aflw.csv,
# i.e. the rating definition. That must NOT run on this cadence; it is the
# AFLW analogue of 06-stat-ratings/ for men's, which likewise runs occasionally
# and separately. Here the coefficients are a frozen input.
#
# Wrapped exactly like Stage 6: an AFLW failure is reported loudly and the
# pipeline continues, so it can never cost the men's ratings and predictions
# that have already published above.

cli::cli_h2("Stage 7: Compute & Release AFLW PSR")
tictoc::tic("stage_7_aflw_psr")

# The result can only change when an AFLW match is played, so skip the ~2 min
# rebuild and upload when the published files already cover the last match
# (R/aflw_psr_gate.R; anything it cannot establish runs). The message below is
# the proof of which way it went. TORP_FORCE_AFLW_PSR=true rebuilds regardless.
aflw_gate <- tryCatch(torp:::.aflw_psr_gate(), error = function(e) {
  list(skip = FALSE, reason = paste("gate unavailable:", conditionMessage(e)))
})
cli::cli_inform("Stage 7 AFLW PSR gate: {if (isTRUE(aflw_gate$skip)) 'SKIP' else 'RUN'} -- {aflw_gate$reason}")

tryCatch({
  aflw_psr_all <- if (isTRUE(aflw_gate$skip)) NULL else torp:::.compute_aflw_psr(TRUE)

  if (isTRUE(aflw_gate$skip)) {
    cli::cli_alert_info("AFLW PSR not rebuilt: published files are current")
  } else if (is.null(aflw_psr_all) || nrow(aflw_psr_all) == 0) {
    cli::cli_warn("AFLW PSR returned no rows - skipping AFLW PSR release")
  } else {
    cli::cli_inform("AFLW PSR computed for {nrow(aflw_psr_all)} player-rounds across {length(unique(aflw_psr_all$season))} seasons")

    # Guard the published artifact, not just the build. .build_aflw_stat_ratings()
    # already restricts to played rounds, but a release is the expensive thing to
    # get wrong: phantom future rounds published once are read by consumers long
    # after the cause is forgotten.
    aflw_played <- data.table::as.data.table(load_results(TRUE, comp = "AFLW"))
    played_max <- aflw_played[, .(max_played = max(as.integer(round_number), na.rm = TRUE)),
                              by = .(season = as.integer(season))]
    chk <- merge(
      data.table::as.data.table(aflw_psr_all)[, .(max_psr = max(as.integer(round), na.rm = TRUE)),
                                              by = .(season = as.integer(season))],
      played_max, by = "season", all.x = TRUE
    )
    bad <- chk[is.na(max_played) | max_psr > max_played]
    if (nrow(bad) > 0) {
      # Pre-formatted: a {?s} plural marker alongside another interpolated
      # value makes cli abort with "Multiple quantities for pluralization",
      # which would mask this check's own message.
      detail <- paste(sprintf("%d (psr max %d vs played max %s)",
                              bad$season, bad$max_psr, bad$max_played), collapse = "; ")
      cli::cli_abort(paste0(
        "AFLW PSR contains rounds beyond the last PLAYED round -- refusing to publish. ",
        "Offending seasons: ", detail))
    }
    cli::cli_alert_success("Played-rounds check passed for {nrow(chk)} AFLW season{?s}")

    for (s in sort(unique(aflw_psr_all$season))) {
      psr_season <- aflw_psr_all[aflw_psr_all$season == s, ]
      file_name <- paste0("aflw_psr_", s)
      # No vintage stem: AFLW is not in the men's RATINGS_VINTAGE system, and
      # .vintage_asset_stem(x, NULL) returns x unchanged anyway.
      save_to_release(psr_season, file_name, "aflw_psr-data")
      cli::cli_alert_success("Released {file_name} ({nrow(psr_season)} rows)")
    }
  }
}, error = function(e) {
  cli::cli_alert_danger("Failed to compute/release AFLW PSR: {conditionMessage(e)}")
})

tictoc::toc(log = TRUE)

# As-of xRAPM snapshots: deliberately NOT a stage here ----
#
# An earlier revision refreshed them as "Stage 8" of this script. Removed
# 2026-08-26, for a structural reason rather than a stylistic one.
#
# The refresh is only cheap when data-raw/cache-team-rapm-asof/ is warm. No
# workflow caches that directory, and every scheduled run gets a fresh
# ephemeral runner -- so in production it was ALWAYS cold: ~13s x 156 AFLM
# checkpoints ~= 34 min, plus AFLW, inside this job's 45-minute budget shared
# with Stages 1-7. And build-predictions has `needs: compute-ratings`, so
# overrunning here does not merely skip the snapshot: it publishes NO
# PREDICTIONS AT ALL. That is the 2026-07-29 failure mode written into
# daily-ratings-predictions.yml's own comments.
#
# Caching the directory would have made the common case fast but left the cold
# case (first run, cache eviction, a key miss) still able to take predictions
# down. An optional feature's refresh must not sit on the critical path at all,
# so it moved to its own workflow: .github/workflows/publish-xrapm-snapshots.yml,
# running data-raw/03-ratings/publish_team_rapm_asof.R with a cold-run-sized
# timeout and its own cache.
#
# That also retired a duplicated, thinner implementation. The inline Stage 8
# re-implemented publish_team_rapm_asof.R's build/validate loop but swallowed
# every per-checkpoint error with no message (100 of 156 could fail and the log
# still read like success) and gated the publish on only
# `anyNA(player_id) || all(is.na(team_rapm_shrunk))` -- no row floor, no
# duplicate-key check, no unplayed-round check. The sibling script has all of
# those. Deleting the copy is the fix; this repo has already been bitten twice
# by two copies of one list drifting apart (match_train.R / matchup_table.R
# base_cols).

# Summary ----

cli::cli_h2("Pipeline Complete")
timings <- tictoc::tic.log(format = TRUE)
for (t in timings) {
  cli::cli_inform(t)
}
tictoc::tic.clearlog()
