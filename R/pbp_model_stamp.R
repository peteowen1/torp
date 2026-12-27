# Which EP/WP models scored a season's play-by-play ----
#
# EP and WP are computed INTO the season play-by-play (`add_epv_vars()`,
# `add_wp_vars()`) when each round is processed, and nothing recomputes them
# when a model is re-uploaded. On 2026-11-17 the 2021-2025 files were found on
# models older than the 2026-07-22 uploads: stored `exp_pts` differed from a
# fresh build on 14,554 of 14,771 rows of 2025 round 10
# (docs/plans/WPA-REFRESH-GUARD.md). WP reads EP output (`xpoints_diff`,
# `pos_lead_prob`), so the two are fingerprinted together.
#
# Each PBP row now carries `pbp_model_id`: a short hash of the sha256s of the
# EP model and structural WP model files the build actually loaded. A small
# `pbp_model_stamps.json` on the pbp-data release lists the distinct ids per
# season, so the nightly can tell a stale season without downloading it.

PBP_MODEL_FILES <- c(ep = "ep_model.rds", wp_structural = "wp_structural_mdl.rds")
PBP_MODEL_STAMPS_ASSET <- "pbp_model_stamps.json"
# Rows written before stamping existed, or by a build that could not say which
# models it loaded.
PBP_MODEL_UNSTAMPED <- "unstamped"

#' Fingerprint of an EP / structural-WP model set
#'
#' @param shas Named character vector of sha256s, names `ep`, `wp_structural`.
#' @return 12-character id, or `NA` when any sha is missing.
#' @keywords internal
.pbp_model_id_from_shas <- function(shas) {
  shas <- shas[names(PBP_MODEL_FILES)]
  if (length(shas) != length(PBP_MODEL_FILES) || anyNA(shas) || any(!nzchar(shas))) {
    return(NA_character_)
  }
  key <- paste(names(PBP_MODEL_FILES), tolower(shas), sep = "=", collapse = ";")
  substr(digest::digest(key, algo = "sha256", serialize = FALSE), 1L, 12L)
}

#' Fingerprint of the EP / WP models this session actually scores with
#'
#' Loads the three models through [load_model_with_fallback()] (the same path
#' [add_epv_vars()] and [add_wp_vars()] use), then hashes the cached files they
#' were read from. When the WP calibration is unavailable (WP is then served
#' uncalibrated) or a file cannot be found, the id is `NA`: a build must not
#' claim models it did not use.
#'
#' @param models_dir Directory holding the cached core model files
#'   (torpmodels' cache when `NULL`).
#' @param load Function `(name) -> model or NULL`; injectable for tests.
#' @return 12-character id, or `NA`.
#' @keywords internal
.loaded_pbp_model_id <- function(models_dir = NULL, load = load_model_with_fallback) {
  loaded <- vapply(names(PBP_MODEL_FILES), function(m) !is.null(load(m)), logical(1))
  if (!all(loaded)) return(NA_character_)
  if (is.null(models_dir)) {
    models_dir <- file.path(utils::getFromNamespace("get_models_dir", "torpmodels")(), "core")
  }
  paths <- file.path(models_dir, PBP_MODEL_FILES)
  shas <- vapply(paths, function(p) if (file.exists(p)) vb_sha256(p) else NA_character_,
                 character(1), USE.NAMES = FALSE)
  names(shas) <- names(PBP_MODEL_FILES)
  .pbp_model_id_from_shas(shas)
}

#' Fingerprint of the EP / WP models currently published
#'
#' @param manifest Parsed torpmodels `core-models` `models_manifest.json`
#'   (fetched when `NULL`).
#' @return 12-character id. Errors when the manifest cannot be read or lacks
#'   one of the three models: an unreadable manifest must never read as
#'   "every season is stale".
#' @keywords internal
.current_pbp_model_id <- function(manifest = NULL) {
  if (is.null(manifest)) {
    manifest <- utils::getFromNamespace(".get_models_manifest", "torpmodels")(
      utils::getFromNamespace("get_torpmodels_repo", "torpmodels")(), "core-models", verbose = FALSE)
  }
  arts <- manifest$artifacts
  if (is.null(arts)) cli::cli_abort("torpmodels core-models manifest is missing or has no artifacts")
  shas <- vapply(PBP_MODEL_FILES, function(f) {
    s <- arts[[f]]$sha256
    if (is.null(s)) NA_character_ else as.character(s)
  }, character(1))
  id <- .pbp_model_id_from_shas(shas)
  if (is.na(id)) {
    cli::cli_abort("torpmodels core-models manifest lacks a sha256 for: {names(shas)[is.na(shas)]}")
  }
  id
}

#' Attach honest pre-match `pred_margin` onto play-by-play for structural WP
#'
#' Uses honest `backfill_predictions_<season>` for seasons prior to
#' `LIVE_LOCK_FIRST_SEASON` and live-locked [load_predictions()] for seasons
#' from `LIVE_LOCK_FIRST_SEASON` onward (matching `torpmodels` training).
#' Never drops rows: warm-up matches (e.g. 2021 or early 2022) without a
#' pre-match prediction receive `NA_real_` and are scored at team-neutral
#' `pred_margin = 0` inside [predict_wp_structural()].
#'
#' @param pbp Play-by-play data frame containing `match_id`.
#' @return `pbp` with numeric `pred_margin` column.
#' @keywords internal
.attach_wp_prematch_margin <- function(pbp) {
  if (!"match_id" %in% names(pbp) || nrow(pbp) == 0L) return(pbp)
  if ("pred_margin" %in% names(pbp) && any(!is.na(pbp$pred_margin))) return(pbp)

  mids <- as.character(pbp$match_id)
  seasons <- if ("season" %in% names(pbp)) {
    suppressWarnings(as.integer(pbp$season))
  } else {
    suppressWarnings(as.integer(substr(mids, 5L, 8L)))
  }
  seasons <- sort(unique(seasons[!is.na(seasons)]))
  bf_seasons <- seasons[seasons < LIVE_LOCK_FIRST_SEASON]
  live_seasons <- seasons[seasons >= LIVE_LOCK_FIRST_SEASON]

  parts <- list()
  if (length(bf_seasons) > 0L) {
    bf <- tryCatch(
      .load_honest_backfill_predictions(columns = c("match_id", "pred_margin")),
      error = function(e) {
        cli::cli_alert_warning("Honest backfill predictions unavailable for WP ({conditionMessage(e)}); scoring pre-{LIVE_LOCK_FIRST_SEASON} matches neutrally.")
        NULL
      }
    )
    if (!is.null(bf) && nrow(bf) > 0L) {
      parts$bf <- data.frame(
        match_id = as.character(bf$match_id),
        pred_margin = as.numeric(bf$pred_margin),
        stringsAsFactors = FALSE
      )
    }
  }
  if (length(live_seasons) > 0L) {
    lp <- tryCatch(
      load_predictions(seasons = live_seasons, rounds = TRUE, columns = c("match_id", "pred_margin")),
      error = function(e) {
        cli::cli_alert_warning("Live predictions unavailable for WP ({conditionMessage(e)}); scoring {paste(live_seasons, collapse = ',')} matches neutrally.")
        NULL
      }
    )
    if (!is.null(lp) && nrow(lp) > 0L) {
      parts$live <- data.frame(
        match_id = as.character(lp$match_id),
        pred_margin = as.numeric(lp$pred_margin),
        stringsAsFactors = FALSE
      )
    }
  }

  if (length(parts) == 0L) {
    pbp$pred_margin <- rep(NA_real_, nrow(pbp))
    return(pbp)
  }
  mp <- do.call(rbind, parts)
  mp <- mp[!is.na(mp$match_id) & !is.na(mp$pred_margin), , drop = FALSE]
  mp <- mp[!duplicated(mp$match_id), , drop = FALSE]
  pbp$pred_margin <- mp$pred_margin[match(mids, mp$match_id)]
  pbp
}

#' Best-effort loader for shot_v2 match weather and player bio context
#'
#' Never fails a build when offline or in mocked unit tests.
#' @param chains Chains data frame (used only to extract seasons for player details).
#' @param weather Optional pre-loaded weather data frame.
#' @param player_details Optional pre-loaded player details data frame.
#' @return List with `weather` and `player_details` (each data frame or `NULL`).
#' @keywords internal
.load_shot_v2_context <- function(chains, weather = NULL, player_details = NULL) {
  if (is.null(weather)) {
    weather <- tryCatch(load_weather(), error = function(e) NULL)
  }
  if (is.null(player_details)) {
    seasons <- if ("season" %in% names(chains)) {
      suppressWarnings(as.integer(chains$season))
    } else if ("match_id" %in% names(chains)) {
      suppressWarnings(as.integer(substr(as.character(chains$match_id), 5L, 8L)))
    } else {
      integer(0)
    }
    seasons <- sort(unique(seasons[!is.na(seasons)]))
    if (length(seasons) > 0L) {
      player_details <- tryCatch(load_player_details(seasons = seasons), error = function(e) NULL)
    }
  }
  list(weather = weather, player_details = player_details)
}

#' Score chains into play-by-play: the one EP / WP scoring chain
#'
#' Every release path (the nightly `update_season_pbp()`, the since-deleted
#' `release_data.R` and `rebuild_all_release_data.R`, both `rebuild_everything.R` phases) and
#' [get_player_game_ratings()] used to write these seven steps out by hand (review W9,
#' 2026-11-15). This is the single copy. It is a pure pipe: callers keep their
#' own empty-input checks, error handling and `.record_pbp_model_stamps()`.
#'
#' @param chains Possession chains (`load_chains()` / `get_match_chains()`).
#' @param stamp Add `pbp_model_id` via [.stamp_pbp_models()]. `TRUE` for
#'   anything published; [get_player_game_ratings()] passes `FALSE`.
#' @param causal_history Optional prior-season prepared shot history passed to
#'   [add_shot_vars()] for strictly causal multi-season historical rebuilds.
#' @param weather,player_details Optional pre-loaded weather / player details
#'   frames for [add_shot_vars()]; auto-loaded best-effort when `NULL`.
#' @return Scored play-by-play.
#' @keywords internal
.score_pbp <- function(chains, stamp = TRUE, causal_history = NULL,
                       weather = NULL, player_details = NULL) {
  ctx <- .load_shot_v2_context(chains, weather = weather, player_details = player_details)
  pbp <- chains |>
    clean_pbp() |>
    clean_model_data_epv() |>
    clean_shots_data() |>
    add_shot_vars(
      chains = chains,
      weather = ctx$weather,
      player_details = ctx$player_details,
      causal_history = causal_history
    ) |>
    add_epv_vars() |>
    clean_model_data_wp() |>
    .attach_wp_prematch_margin() |>
    add_wp_vars(wp_model = "structural", add_neutral = TRUE)
  if (isTRUE(stamp)) pbp <- .stamp_pbp_models(pbp)
  pbp
}

#' Stamp play-by-play rows with the models that scored them
#'
#' @param pbp Play-by-play just built by `add_epv_vars()` / `add_wp_vars()`.
#' @param id Model id (`.loaded_pbp_model_id()` when `NULL`).
#' @return `pbp` with a character `pbp_model_id` column.
#' @keywords internal
.stamp_pbp_models <- function(pbp, id = NULL) {
  if (is.null(id)) {
    # Never let the stamp break a build: any failure just means "unstamped".
    id <- tryCatch(.loaded_pbp_model_id(), error = function(e) {
      cli::cli_alert_warning("Model id lookup failed: {conditionMessage(e)}")
      NA_character_
    })
  }
  if (is.na(id)) {
    cli::cli_alert_warning("Could not tell which EP/WP model files scored this play-by-play; stamping it {.val {PBP_MODEL_UNSTAMPED}}.")
    id <- PBP_MODEL_UNSTAMPED
  }
  pbp$pbp_model_id <- rep(as.character(id), nrow(pbp))
  pbp
}

#' Distinct model ids in a season's play-by-play
#'
#' @param pbp A season's play-by-play.
#' @return Sorted character vector; rows with no stamp count as
#'   `"unstamped"`.
#' @keywords internal
.pbp_model_ids_in <- function(pbp) {
  ids <- if ("pbp_model_id" %in% names(pbp)) as.character(pbp$pbp_model_id) else rep(NA_character_, nrow(pbp))
  ids[is.na(ids) | !nzchar(ids)] <- PBP_MODEL_UNSTAMPED
  sort(unique(ids))
}

#' Seasons whose play-by-play is not wholly on the current models
#'
#' @param current_id Id of the published models ([.current_pbp_model_id()]).
#' @param stamps Named list `season -> character ids` (the stamps file).
#' @param seasons Seasons that should have play-by-play.
#' @return Integer seasons, oldest first. A season missing from `stamps` is
#'   stale.
#' @keywords internal
.stale_pbp_seasons <- function(current_id, stamps, seasons) {
  stale <- vapply(as.character(seasons), function(s) {
    ids <- stamps[[s]]
    is.null(ids) || !identical(sort(unique(as.character(unlist(ids)))), as.character(current_id))
  }, logical(1))
  sort(as.integer(seasons[stale]))
}

#' Read the per-season model stamps file from the pbp-data release
#'
#' @return Named list `season -> character ids`; empty when the file is not
#'   published yet. Errors on any other read failure.
#' @keywords internal
.read_pbp_model_stamps <- function() {
  repo <- get_torp_data_repo()
  if (!PBP_MODEL_STAMPS_ASSET %in% vb_list_assets(repo, "pbp-data")$name) return(list())
  dest <- file.path(tempfile("pbp_stamps_"), PBP_MODEL_STAMPS_ASSET)
  on.exit(unlink(dirname(dest), recursive = TRUE), add = TRUE)
  # The nightly runs with VERSEBUS_STRICT=1, which refuses any asset missing
  # from bus_manifest.json. The writer commits this file to the manifest, but
  # that step is best effort, so a missed commit must not fail every later
  # read (and with it the nightly check and every later stamp write).
  vb_download(repo, "pbp-data", PBP_MODEL_STAMPS_ASSET, dest, require_manifest = FALSE)
  s <- jsonlite::read_json(dest, simplifyVector = TRUE)
  lapply(s, as.character)
}

#' Record one season's model ids in the stamps file
#'
#' Called after a season's `pbp_data_<season>_all` is published. Best effort:
#' a failure warns and leaves the season looking stale, which only makes the
#' nightly check report (later: rebuild) it again.
#'
#' @param season Season year.
#' @param pbp The season's play-by-play exactly as published.
#' @return Invisible `TRUE` when written, `FALSE` otherwise.
#' @keywords internal
.record_pbp_model_stamps <- function(season, pbp) {
  ok <- tryCatch({
    stamps <- .read_pbp_model_stamps()
    stamps[[as.character(season)]] <- .pbp_model_ids_in(pbp)
    stamps <- stamps[order(names(stamps))]
    path <- file.path(tempfile("pbp_stamps_up_"), PBP_MODEL_STAMPS_ASSET)
    dir.create(dirname(path), recursive = TRUE)
    on.exit(unlink(dirname(path), recursive = TRUE), add = TRUE)
    jsonlite::write_json(stamps, path, auto_unbox = FALSE, pretty = TRUE)
    safe_release_upload(path, repo = get_torp_data_repo(), tag = "pbp-data", name = PBP_MODEL_STAMPS_ASSET)
    # Commit it to bus_manifest.json like any save_to_release() asset, so strict
    # readers elsewhere accept it and downloads are checked against its sha256.
    tryCatch(.publish_bus_manifest("pbp-data", PBP_MODEL_STAMPS_ASSET, path),
             error = function(e) cli::cli_warn("Could not add {PBP_MODEL_STAMPS_ASSET} to bus_manifest.json: {conditionMessage(e)}"))
    cli::cli_inform("Recorded {season} play-by-play models: {stamps[[as.character(season)]]}")
    TRUE
  }, error = function(e) {
    cli::cli_alert_warning("Could not record {season} play-by-play model stamps: {conditionMessage(e)}")
    FALSE
  })
  invisible(ok)
}

#' Report seasons whose play-by-play is on old EP / WP models
#'
#' Report only, by design: logs the stale seasons and never rebuilds. A rebuild
#' moves published ratings, so it is a hand step that ends in a new rating
#' vintage (Pete 2026-11-27): `data-raw/03-ratings/rebuild_pbp_on_current_models.R`.
#' The guard that forces it is check 4 of [check_vintage_alignment()].
#'
#' @param current_season Season year; seasons `AFL_MIN_SEASON` to this one are
#'   checked.
#' @param current_id,stamps Injectable for tests (fetched when `NULL`).
#' @return Character vector of failed steps: `"pbp_model_check"` when the
#'   check itself could not run, otherwise empty. Stale seasons are not a
#'   failure here.
#' @keywords internal
.report_stale_pbp_models <- function(current_season, current_id = NULL, stamps = NULL) {
  res <- tryCatch({
    if (is.null(current_id)) current_id <- .current_pbp_model_id()
    if (is.null(stamps)) stamps <- .read_pbp_model_stamps()
    .stale_pbp_seasons(current_id, stamps, seq.int(AFL_MIN_SEASON, as.integer(current_season)))
  }, error = function(e) {
    cli::cli_alert_danger("Could not check which models scored the published play-by-play: {conditionMessage(e)}")
    e
  })
  if (inherits(res, "error")) return("pbp_model_check")
  if (length(res)) {
    cli::cli_alert_warning(
      "Play-by-play not on the current EP/WP models ({current_id}): {res}. Report only; nothing rebuilt. Re-score with data-raw/03-ratings/rebuild_pbp_on_current_models.R, then publish a new rating vintage.")
  } else {
    cli::cli_alert_success("Every season's play-by-play is on the current EP/WP models ({current_id}).")
  }
  character()
}
