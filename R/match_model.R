# Match Model Orchestration
# ========================
# Convenience wrappers and the full predictions pipeline.
# Data prep helpers are in match_data_prep.R; training in match_train.R.

# .margin_slope_ok ----

#' Does a raw out-of-sample margin slope pass the release gate?
#'
#' `is.finite()`, not `is.na()`: the cold-start branch in
#' `run_predictions_pipeline()` is checked first and already handles the
#' legitimate NA slope (too few OOS matches), so a non-finite slope reaching
#' this test is a failed `lm()` fit. That must fail the gate; treating NA as a
#' pass uploaded a sidecar whose slope was never checked.
#'
#' @param slope_raw Raw OOS slope from `fit_match_margin_calibration()`.
#' @param gate Length-2 acceptable range, default `MATCH_MARGIN_SLOPE_GATE`.
#' @return `TRUE` only for a finite slope inside `gate`.
#' @keywords internal
.margin_slope_ok <- function(slope_raw, gate = MATCH_MARGIN_SLOPE_GATE) {
  is.finite(slope_raw) && slope_raw >= gate[1] && slope_raw <= gate[2]
}


# .blend_gam_xgb ----

#' The GAM/XGBoost Input Blend
#'
#' One definition of the blend that produces every published match prediction.
#' Called by `run_predictions_pipeline()` (this file),
#' `fit_match_margin_calibration()` (match_calibration.R) and
#' `build_matchup_table()` (matchup_table.R) -- before 2026-08-11 each wrote the
#' arithmetic out itself, so the sidecar that gates releases and the table that
#' prices finals for the blog scored a copy of production rather than
#' production.
#'
#' @param gam_pred,xgb_pred Numeric vectors of equal length.
#' @param weight GAM weight; the XGBoost weight is `1 - weight`.
#' @return Numeric vector, the blended prediction.
#' @keywords internal
.blend_gam_xgb <- function(gam_pred, xgb_pred, weight = MATCH_BLEND_WEIGHT) {
  weight * gam_pred + (1 - weight) * xgb_pred
}


# shared input checks + rating features ----

#' Log and sanity-check the match model's loaded inputs
#'
#' Shared by [build_team_mdl_df()] and [build_prediction_state()], which load
#' the same inputs in different orders (production refreshes results and has a
#' compute-from-scratch ratings fallback).
#'
#' @param fixtures,results,teams,torp_df The loaded input frames.
#' @return Invisible NULL; aborts when an input is implausibly small.
#' @noRd
.check_match_model_inputs <- function(fixtures, results, teams, torp_df) {
  cli::cli_inform("Loaded: fixtures={nrow(fixtures)}, results={nrow(results)}, teams={nrow(teams)}, ratings={nrow(torp_df)}")
  if (nrow(fixtures) < 100) cli::cli_abort("Fixtures too small ({nrow(fixtures)} rows)")
  if (nrow(torp_df) < 100) cli::cli_abort("Ratings too small ({nrow(torp_df)} rows)")
  if (nrow(teams) < 100) cli::cli_abort("Teams too small ({nrow(teams)} rows)")
  invisible(NULL)
}

#' PSR + xRAPM + team ratings + match features, the one copy
#'
#' This block used to be written out in both [build_team_mdl_df()] and
#' [build_prediction_state()]. xRAPM was once wired into the wrapper alone,
#' which nothing in production calls, leaving xrapm_diff a flat 0 for every
#' match ever served, silently: the NULL path in .join_xrapm_to_lineups() sets
#' 0 and returns without a word. One copy means both callers get every
#' feature and every warning.
#'
#' @param fix_df Output of .build_fixtures_df().
#' @param teams,torp_df,all_grounds Loaded inputs.
#' @param season Season being built.
#' @param target_weeks Rounds being predicted, or NULL (no stale-snapshot check).
#' @param psr_coef_path Optional PSR coefficient path override.
#' @return team_rt_fix_df from .build_match_features().
#' @noRd
.build_rated_match_features <- function(fix_df, teams, torp_df, all_grounds,
                                        season, target_weeks,
                                        psr_coef_path = NULL,
                                        psr_ref_before_season = NULL) {
  cli::cli_h2("Loading PSR")
  psr_df <- NULL

  # Always computed here, career-centred, never read from the psr-data release:
  # the release is the PUBLISHED PSR, which compares each player with his
  # latest named slot (Thread G, 2026-10-11), while the match model keeps the
  # career-modal key (weekly scored dMAE +0.199 as a model input, ws31).
  tryCatch({
    skills <- load_player_stat_ratings(TRUE)
    psr_df <- .compute_psr_from_stat_ratings(skills, psr_coef_path, psr_centre = "career",
                                             ref_before_season = psr_ref_before_season)
    if (!is.null(psr_df)) {
      cli::cli_inform("PSR computed from skills+coefficients (career key): {nrow(psr_df)} player-rounds")
    }
  }, error = function(e) {
    cli::cli_warn("Failed to compute PSR: {e$message}")
  })

  if (is.null(psr_df)) {
    cli::cli_warn("PSR unavailable - predictions will proceed without PSR features")
  }

  cli::cli_h2("Processing lineups")
  # The xRAPM snapshot is published to torpdata (`team_rapm_asof-data`) and
  # refreshed on the prediction pipeline's own cadence, but it is still an
  # OPTIONAL feature: if it cannot be resolved, xrapm_diff stays a flat 0.
  # Deliberately non-fatal -- a missing snapshot must degrade one feature, not
  # break the prediction pipeline -- but said loudly.
  xrapm_df <- tryCatch(
    load_team_rapm_asof(comp = "AFLM"),
    error = function(e) {
      cli::cli_alert_danger("Failed to load as-of xRAPM snapshot ({conditionMessage(e)}) -- xrapm_diff falls back to neutral 0")
      NULL
    }
  )
  if (is.null(xrapm_df)) {
    cli::cli_alert_danger("xRAPM snapshot unavailable -- xrapm_diff is a flat 0 for every match in this run.")
  } else if (!is.null(target_weeks)) {
    # A stale snapshot is the dangerous case: the rolling join keeps succeeding
    # and silently serves a frozen rating. Check it against the round actually
    # being predicted, and say so loudly if it is behind.
    .warn_stale_xrapm_snapshot(
      xrapm_df,
      season = season,
      round_number = max(target_weeks, na.rm = TRUE),
      comp = "AFLM"
    )
  }
  team_rt_df <- .build_team_ratings_df(teams, torp_df, psr_df, xrapm_df)

  cli::cli_h2("Computing features")
  out <- .build_match_features(fix_df, team_rt_df, all_grounds)
  # build_prediction_state() also needs the player-level PSR for its injury-
  # adjusted weekly summary; hand it back rather than recomputing it.
  attr(out, "psr_df") <- psr_df
  out
}


# build_team_mdl_df (convenience wrapper) ----

#' Build complete match model dataset end-to-end
#'
#' Convenience wrapper chaining all internal .build_* functions.
#' Loads data, builds fixtures, ratings, features, weather, and model dataset.
#'
#' @param season Season to build for (default: current via get_afl_season())
#' @param target_weeks Numeric vector of target round numbers (used for weather forecasting)
#' @param psr_coef_path Optional PSR coefficient CSV (osr/dsr read from the same folder).
#' @param psr_ref_before_season Optional season passed to
#'   \code{.compute_psr_from_stat_ratings()} as \code{ref_before_season}: PSR's
#'   cross-round SDs and means then come from earlier seasons only. NULL in
#'   production; set by walk-forward backtests.
#' @return Complete team_mdl_df ready for GAM training
#' @keywords internal
build_team_mdl_df <- function(season = NULL, target_weeks = NULL,
                              psr_coef_path = NULL, psr_ref_before_season = NULL) {
  if (is.null(season)) season <- get_afl_season()

  cli::cli_h2("Loading data")
  all_grounds <- file_reader("stadium_data", "reference-data")
  xg_df <- load_xg(TRUE)
  fix_seasons <- unique(c(get_afl_season(TRUE), as.integer(season)))
  fixtures <- load_fixtures(fix_seasons)
  results <- load_results(TRUE)
  teams <- load_teams(TRUE)
  torp_df <- load_torp_ratings()

  .check_match_model_inputs(fixtures, results, teams, torp_df)

  cli::cli_h2("Building fixture features")
  fix_df <- .build_fixtures_df(fixtures)

  team_rt_fix_df <- .build_rated_match_features(
    fix_df, teams, torp_df, all_grounds,
    season = season, target_weeks = target_weeks, psr_coef_path = psr_coef_path,
    psr_ref_before_season = psr_ref_before_season
  )

  cli::cli_h2("Loading weather")
  weather_df <- .load_match_weather(fixtures, all_grounds, target_weeks, season)

  # Weight anchor: most recent fixture date
  weight_anchor_date <- if (!is.null(target_weeks) && !is.null(season)) {
    target_fix <- fixtures |>
      dplyr::filter(season == .env$season, round_number %in% target_weeks)
    if (nrow(target_fix) > 0) as.Date(min(target_fix$utc_start_time)) else Sys.Date()
  } else {
    max(as.Date(fix_df$utc_start_time), na.rm = TRUE)
  }
  cli::cli_inform("Weight anchor date: {weight_anchor_date}")

  cli::cli_h2("Building model dataset")
  team_mdl_df <- .build_team_mdl_df(
    team_rt_fix_df, results, xg_df, weather_df, weight_anchor_date
  )

  team_mdl_df
}


# get_lineup_ratings ----

#' Get player-level ratings for match lineups
#'
#' Returns individual player EPR, PSR, and TORP ratings for selected lineups,
#' with TOG-weighting applied (same logic as match predictions).
#'
#' @param season Season year (default: current via get_afl_season())
#' @param round Round number (default: next week via get_afl_week("next"))
#' @param match_id Optional match ID to filter to a single match
#' @return Tibble with one row per player, columns: season, round, match_id,
#'   team_name, player_name, lineup_position, position_group, epr, epr_recv,
#'   epr_disp, epr_spoil, epr_hitout, psr, torp (blended EPR+PSR)
#' @export
get_lineup_ratings <- function(season = NULL, round = NULL, match_id = NULL) {
  # Allow positional match_id: get_lineup_ratings("CD_M20260140601")
  if (!is.null(season) && is.character(season) && all(grepl("^CD_M", season))) {
    match_id <- season
    season <- NULL
  }
  if (!is.null(match_id) && any(!grepl("^CD_M\\d+$", match_id))) {
    cli::cli_warn("match_id values should start with {.val CD_M} followed by digits (e.g. {.val CD_M20260140601})")
  }
  if (is.null(season)) season <- get_afl_season()
  if (is.null(round) && is.null(match_id)) round <- get_afl_week("next")

  # Filter teams early to avoid processing all seasons
  if (!is.null(match_id)) {
    # Extract season from match_id (e.g. CD_M20260140601 → 2026)
    target_season <- as.integer(unique(substr(match_id, 5, 8)))
    teams <- load_teams(target_season)
  } else {
    teams <- load_teams(season)
  }
  torp_df <- load_torp_ratings()

  # Load PSR
  psr_df <- tryCatch({
    skills <- load_player_stat_ratings(TRUE)
    # Display table: same weekly key as the published ratings.
    .compute_psr_from_stat_ratings(skills, psr_centre = PSR_PUBLISHED_CENTRE)
  }, error = function(e) {
    cli::cli_warn("Failed to compute PSR: {conditionMessage(e)}")
    NULL
  })

  torp_prior_total <- EPR_PRIOR_RATE_RECV + EPR_PRIOR_RATE_DISP +
    EPR_PRIOR_RATE_SPOIL + EPR_PRIOR_RATE_HITOUT

  # Drop PSR columns from torp_df to avoid collision
  torp_df <- torp_df |> dplyr::select(-dplyr::any_of(c("psr", "osr", "dsr")))

  lineup_df <- teams |>
    dplyr::left_join(
      torp_df,
      by = c("player_id" = "player_id", "season" = "season", "round_number" = "round")
    ) |>
    # Keep every named player bar emergencies -- see the note in
    # match_data_prep.R's .build_team_ratings_df(). These two filters must stay
    # in step: one builds the training frame and the other the serving frame,
    # so a divergence would be a silent train/serve skew.
    dplyr::filter(lineup_position != "EMERG" | is.na(lineup_position))

  # Impute missing EPR with priors
  lineup_df <- lineup_df |>
    dplyr::mutate(
      epr = tidyr::replace_na(epr, torp_prior_total),
      epr_recv = tidyr::replace_na(epr_recv, EPR_PRIOR_RATE_RECV),
      epr_disp = tidyr::replace_na(epr_disp, EPR_PRIOR_RATE_DISP),
      epr_spoil = tidyr::replace_na(epr_spoil, EPR_PRIOR_RATE_SPOIL),
      epr_hitout = tidyr::replace_na(epr_hitout, EPR_PRIOR_RATE_HITOUT),
      lineup_tog = tidyr::replace_na(POSITION_AVG_TOG[lineup_position], POSITION_AVG_TOG_DEFAULT),
      epr = epr * lineup_tog,
      epr_recv = epr_recv * lineup_tog,
      epr_disp = epr_disp * lineup_tog,
      epr_spoil = epr_spoil * lineup_tog,
      epr_hitout = epr_hitout * lineup_tog
    )

  # Join PSR (latest per player)
  if (!is.null(psr_df)) {
    has_osr_dsr <- all(c("osr", "dsr") %in% names(psr_df))
    latest_psr <- psr_df |>
      dplyr::select(dplyr::any_of(c("player_id", "season", "round", "psr", "osr", "dsr"))) |>
      dplyr::arrange(player_id, season, round) |>
      dplyr::group_by(player_id) |>
      dplyr::slice_tail(n = 1) |>
      dplyr::ungroup() |>
      dplyr::select(-season, -round)

    lineup_df <- lineup_df |>
      dplyr::left_join(latest_psr, by = "player_id") |>
      dplyr::mutate(psr = tidyr::replace_na(psr, PSR_PRIOR_RATE) * lineup_tog)

    if (has_osr_dsr) {
      lineup_df <- lineup_df |>
        dplyr::mutate(
          osr = tidyr::replace_na(osr, PSR_PRIOR_RATE / 2) * lineup_tog,
          dsr = tidyr::replace_na(dsr, PSR_PRIOR_RATE / 2) * lineup_tog
        )
    }
  } else {
    # Reached when the PSR load/compute above failed or returned nothing. Every
    # player then gets the flat prior scaled by his position's TOG, so psr and
    # torp in this table are NOT on the same footing as the published ratings.
    cli::cli_warn("No PSR available -- every player's psr is the flat prior {PSR_PRIOR_RATE} x lineup TOG, so psr and torp below are a placeholder, not real ratings.")
    lineup_df$psr <- PSR_PRIOR_RATE * lineup_df$lineup_tog
  }

  # Compute blended TORP
  lineup_df <- lineup_df |>
    dplyr::mutate(
      torp = TORP_EPR_WEIGHT * epr + (1 - TORP_EPR_WEIGHT) * psr,
      player_name = paste(given_name, surname)
    )

  # Filter to requested season/round/match
  if (!is.null(match_id)) {
    lineup_df <- lineup_df |> dplyr::filter(match_id %in% .env$match_id)
  } else {
    lineup_df <- lineup_df |>
      dplyr::filter(season == .env$season, round_number == .env$round)
  }

  if (nrow(lineup_df) == 0) {
    cli::cli_warn("No lineup data found for the requested filters")
    return(tibble::tibble())
  }

  select_cols <- c(
    "season", "round_number", "match_id", "team_name", "player_name",
    "lineup_position", "position_group", "lineup_tog",
    "epr", "epr_recv", "epr_disp", "epr_spoil", "epr_hitout",
    "psr", "torp"
  )
  if ("osr" %in% names(lineup_df)) select_cols <- c(select_cols, "osr", "dsr")

  lineup_df |>
    dplyr::select(dplyr::any_of(select_cols)) |>
    dplyr::arrange(match_id, team_name, dplyr::desc(torp))
}


# run_predictions_pipeline ----

#' Run weekly match predictions pipeline
#'
#' Average home/away rows into one match-level prediction
#'
#' Flips away-team predictions to the home-team perspective, then averages
#' home and (flipped) away predictions per match. Expects columns from
#' \code{.train_match_gams()} output (team_mdl_df).
#'
#' @param df Long-form team_mdl_df with both home and away rows per match
#' @return One-row-per-match tibble with averaged predictions from the home
#'   team perspective
#' @keywords internal
.format_match_preds <- function(df) {
  # `bits` and `pred_xmargin` (pred_xscore_diff) used to be selected here and
  # then silently dropped by the summarise() below, exactly as utc_start_time
  # was. Neither has a consumer -- `bits` is a per-row scoring metric computed
  # against the actual result in .train_match_gams(), not a prediction, and
  # pred_xmargin appears nowhere downstream. Dropping them from the select
  # rather than leaving code that reads as if they were published.
  #
  # NOTE: pred_xmargin is the expected-score margin, and its sibling
  # pred_xtotal IS published. If it should be published too, add it to the
  # group_by/summarise -- selecting it alone never did anything.
  home <- df |>
    dplyr::filter(team_type_fac.x == "home") |>
    dplyr::select(
      season = season.x, round = round_number.x, players = count.x, match_id,
      home_team = team_name.x, home_epr = epr.x, home_psr = psr.x,
      away_team = team_name.y, away_epr = epr.y, away_psr = psr.y,
      pred_xtotal = pred_tot_xscore,
      pred_margin = pred_score_diff, pred_win,
      margin = score_diff, start_time = local_start_time_str,
      utc_start_time, venue = venue.x
    )
  away <- df |>
    dplyr::mutate(
      pred_score_diff = -pred_score_diff,
      pred_win = 1 - pred_win,
      score_diff = -score_diff
    ) |>
    dplyr::filter(team_type_fac.x == "away") |>
    dplyr::select(
      season = season.x, round = round_number.x, players = count.x, match_id,
      home_team = team_name.y, home_epr = epr.y, home_psr = psr.y,
      away_team = team_name.x, away_epr = epr.x, away_psr = psr.x,
      pred_xtotal = pred_tot_xscore,
      pred_margin = pred_score_diff, pred_win,
      margin = score_diff, start_time = local_start_time_str,
      utc_start_time, venue = venue.x
    )
  dplyr::bind_rows(home, away) |>
    # utc_start_time is a GROUPING variable, not a passenger: summarise() keeps
    # only group vars and summarised ones, so anything merely selected above is
    # dropped here. See .warn_post_hoc_predictions() below for what that cost.
    #
    # Grouping on it cannot split a match into two rows. It is fixture-level:
    # .build_fixtures_df() selects it before the pivot_longer that turns one
    # fixture into a home row and an away row, so both rows carry the identical
    # value by construction. Same argument that already holds for start_time,
    # grouped on here since the beginning.
    dplyr::group_by(season, round, match_id, home_team, home_epr, home_psr,
                    away_team, away_epr, away_psr, start_time, utc_start_time,
                    venue) |>
    dplyr::summarise(
      players = mean(players), pred_xtotal = mean(pred_xtotal),
      pred_margin = mean(pred_margin), pred_win = mean(pred_win),
      margin = mean(margin), .groups = "drop"
    ) |>
    dplyr::mutate(
      epr_diff = home_epr - away_epr,
      psr_diff = home_psr - away_psr,
      # team_name.x / team_name.y are factors (set in .build_team_mdl_df for
      # GAM categorical predictors). Coerce here so the predictions parquet
      # stores character columns -- factor home_team / away_team round-trip
      # through arrow and break torp_replace_teams() lookups in any caller
      # that doesn't go through .normalise_team_values(). Do NOT remove.
      home_team = as.character(home_team),
      away_team = as.character(away_team),
      model_version = AFL_MATCH_MODEL_VERSION
    ) |>
    dplyr::select(season, round, match_id:away_psr, start_time, utc_start_time,
                  venue, epr_diff, psr_diff, players:margin, model_version)
}


#' Parse the AFL API's UTC start-time strings
#'
#' The API emits "2026-06-04T09:00:00.000+0000". Base R's default parse of an
#' ISO string containing "T" silently yields MIDNIGHT rather than erroring, so
#' the format has to be explicit or the comparison it feeds is quietly wrong.
#'
#' @param x Character vector of UTC start times.
#' @return POSIXct in UTC; NA where unparseable.
#' @keywords internal
.parse_utc_start <- function(x) {
  x <- as.character(x)
  # Strip fractional seconds and any trailing offset, then parse as UTC.
  cleaned <- sub("\\.[0-9]+", "", x)
  cleaned <- sub("([+-][0-9]{4}|Z)$", "", cleaned)
  cleaned <- trimws(sub("T", " ", cleaned))
  as.POSIXct(cleaned, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
}

#' Flag locked predictions that were computed after their game started
#'
#' The point of the `generated_utc` stamp: a locked prediction whose
#' computation time is after its own game start is a retrodiction sitting in
#' the locked-predictions release, where consumers reasonably assume everything
#' is as-at. Retrodictions have their own release; they do not belong here.
#'
#' Warns rather than aborts. The upload has already been judged safe by the
#' accumulate guard, the offending rows are historical fact by the time this
#' runs, and refusing to publish would discard genuinely-locked rows alongside
#' the bad ones. Loud enough to notice, cheap enough not to block a release.
#'
#' Rows with no stamp (published before stamping existed) are skipped -- absent
#' is not the same as post-hoc, and treating it as such would cry wolf over
#' every pre-2026-07-28 row forever.
#'
#' @param combined The prediction frame about to be uploaded.
#' @return Invisibly, the number of post-hoc rows found.
#' @keywords internal
.warn_post_hoc_predictions <- function(combined) {
  # Compare against utc_start_time, never start_time. The latter is LOCAL venue
  # time carrying a timezone abbreviation ("2026-06-04 19:00:00 ACST"), which
  # varies by venue (ACST/AEST/AWST, plus daylight saving) -- comparing a UTC
  # stamp against it is wrong by up to 11 hours. Worse, as.POSIXct() on an
  # ISO-with-T string silently parses to MIDNIGHT rather than failing, so a
  # naive version of this check flagged almost every legitimate prediction as
  # post-hoc. Both were caught only by testing against the real column values.
  # Say so rather than returning silently. This gate is why the check was dead
  # from the day it was written until 2026-08-12: .format_match_preds() dropped
  # utc_start_time in its summarise(), this line returned 0, and "no post-hoc
  # rows" and "never ran" were indistinguishable in the log. A guard that can
  # stop checking without saying so is not a guard.
  missing_cols <- setdiff(c("generated_utc", "utc_start_time"), names(combined))
  if (length(missing_cols) > 0) {
    cli::cli_inform(
      "Post-hoc prediction check skipped: no {.field {missing_cols}} column{?s} on the prediction frame.")
    return(invisible(0L))
  }
  gen <- suppressWarnings(as.POSIXct(combined$generated_utc,
                                     format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  start <- suppressWarnings(.parse_utc_start(combined$utc_start_time))
  bad <- !is.na(gen) & !is.na(start) & gen > start
  n <- sum(bad)
  if (n > 0) {
    wk <- sort(unique(combined$week[bad]))
    cli::cli_warn(c(
      "{n} locked prediction{?s} {?was/were} computed AFTER {?its/their} game started (round{?s} {.val {as.character(wk)}}).",
      "!" = "Those rows are retrodictions in the locked-predictions release; consumers assume everything here is as-at.",
      "i" = "Check the started-game lock in .build_locked_predictions() -- it should have kept the original rows."
    ))
  }
  invisible(n)
}

#' Flag predictions about to be locked without real team lists
#'
#' `players` is `count.x` -- the number of named players aggregated per team.
#' When the AFL has not yet published team lists for a round, the lineup join
#' produces no rows, `players` is NA, and every player's EPR falls back to the
#' position prior. The prediction is still computed and still published; it is
#' just built on a generic squad rather than the actual 22.
#'
#' This went undetected for three rounds. Rounds 19, 20 and 21 of 2026 were all
#' locked with `players = NA` while rounds 13-18 carried 23, and nothing said so.
#' It surfaced only via a paired audit against Squiggle's record of our submitted
#' tips, weeks later: on rounds 19-20 the served predictions disagreed with a
#' correctly-fed model by a mean of 8.73 points per game (vs 4.15 on rounds where
#' lineups were present) and cost roughly 3.2 MAE.
#'
#' Warns rather than aborts, deliberately. A prior-based prediction beats no
#' prediction -- tips have a submission deadline -- and the started-game lock in
#' [.build_locked_predictions()] already lets a later run replace any match that
#' has not started. The failure mode worth preventing is silence, not publication.
#'
#' @param week_gms The new-week prediction rows about to be merged.
#' @return Invisibly, the number of rows lacking a lineup.
#' @keywords internal
.warn_missing_lineups <- function(week_gms) {
  if (!"players" %in% names(week_gms)) {
    # Say so rather than returning silently. This function exists because a
    # lineup failure went unnoticed for three rounds; a version of it that can
    # stop checking without saying so reintroduces the same blind spot in a new
    # place. `players` has no column_schema.R entry to catch its removal.
    cli::cli_inform("Lineup check skipped: no {.field players} column on the prediction frame.")
    return(invisible(0L))
  }
  if (nrow(week_gms) == 0) return(invisible(0L))

  # NA means the lineup join found nothing at all. But `players` is a COUNT
  # (count.x, named players per team), so a PARTIALLY published team sheet --
  # the AFL sometimes releases ins/outs before the full 22 -- yields a small
  # non-NA number instead. Checking only for NA would miss that, and it degrades
  # predictions the same way: most of the side still on position priors.
  # Published rounds 13-18 of 2026 all carried exactly 23.
  n_named <- suppressWarnings(as.numeric(week_gms$players))
  missing <- is.na(n_named)
  partial <- !missing & n_named < MIN_PLAUSIBLE_LINEUP

  if (any(missing)) {
    wk <- sort(unique(week_gms$week[missing]))
    cli::cli_warn(c(
      "{sum(missing)} prediction{?s} being locked with NO team list (round{?s} {.val {as.character(wk)}}).",
      "!" = "Every player fell back to the position prior, so these are squad-average predictions, not team-specific ones.",
      "i" = "Re-run once the AFL publishes team lists -- the started-game lock replaces any match that has not yet started."
    ))
  }
  if (any(partial)) {
    wk <- sort(unique(week_gms$week[partial]))
    cli::cli_warn(c(
      "{sum(partial)} prediction{?s} being locked with only PART of a team list (round{?s} {.val {as.character(wk)}}; fewest named: {min(n_named[partial])}).",
      "!" = "A full named side is {MIN_PLAUSIBLE_LINEUP}+; the unnamed remainder fell back to the position prior.",
      "i" = "Re-run once the full teams are published."
    ))
  }
  invisible(sum(missing) + sum(partial))
}

#' Merge new-week predictions into the locked full-season predictions file
#'
#' Encapsulates torp C2's overwrite guard (ECOSYSTEM-FIX-PLAN.md T3): a
#' transient read of the existing locked-predictions file (any error other
#' than a confirmed-absent 404) aborts rather than being treated as "no
#' existing file" -- that collapse is exactly what let one week's data
#' silently replace a full season of locked history. A fresh, non-accumulating
#' upload is only permitted after independently confirming via
#' [confirm_fresh_start()] that the release asset really is absent. An
#' accumulating merge is floor-guarded against a >10% shrink via
#' [vb_guard_accumulate()].
#'
#' @param pred_file_name Base file name (no extension), e.g. "predictions_2026".
#' @param season Season year.
#' @param week_gms This run's freshly-computed predictions for `target_weeks`.
#' @param team_mdl_df Full model data frame (used to find already-started matches).
#' @param target_weeks Numeric vector of round numbers being (re)computed.
#' @param completed_margins Data frame of match_id/.actual_margin for completed matches.
#' @return The combined data frame to upload.
#' @keywords internal
.build_locked_predictions <- function(pred_file_name, season, week_gms, team_mdl_df,
                                      target_weeks, completed_margins) {
  # Check the INCOMING rows, before the started-game filter below drops any.
  # A match that has already started keeps its locked prediction, so filtering
  # first would hide exactly the case worth reporting: a round locked without
  # team lists that is now beyond the point where a re-run could fix it.
  .warn_missing_lineups(week_gms)

  # NULL only when the asset is absent (or 0-row) AND confirm_fresh_start()
  # agreed -- the mandatory guard before the "start fresh" branch below.
  existing <- .read_accumulating_asset(
    paste0(pred_file_name, ".parquet"), "predictions",
    empty_is_absent = TRUE
  )

  if (!is.null(existing)) {
    # Backward compat: existing predictions may use old providerId column
    if (!"match_id" %in% names(existing) && "providerId" %in% names(existing)) {
      data.table::setnames(existing, "providerId", "match_id")
    }

    # Backward compat: merge home_rating/away_rating/rating_diff -> home_epr/away_epr/epr_diff
    old_to_new <- c(home_rating = "home_epr", away_rating = "away_epr", rating_diff = "epr_diff")
    for (old_nm in names(old_to_new)) {
      new_nm <- old_to_new[old_nm]
      if (old_nm %in% names(existing)) {
        if (new_nm %in% names(existing)) {
          existing[[new_nm]] <- dplyr::coalesce(existing[[new_nm]], existing[[old_nm]])
          existing[[old_nm]] <- NULL
        } else {
          names(existing)[names(existing) == old_nm] <- new_nm
        }
      }
    }

    n_backfilled <- sum(is.na(existing$margin) & existing$match_id %in% completed_margins$match_id)
    if (n_backfilled > 0) {
      existing <- existing |>
        dplyr::left_join(completed_margins, by = "match_id") |>
        dplyr::mutate(margin = dplyr::coalesce(margin, .actual_margin)) |>
        dplyr::select(-.actual_margin)
      cli::cli_alert_success("Backfilled {n_backfilled} match margin{?s} from results")
    }

    # Only replace predictions for games that haven't started yet
    started_ids <- team_mdl_df |>
      dplyr::filter(
        season.x == season,
        round_number.x %in% target_weeks,
        team_type_fac.x == "home",
        utc_dt <= Sys.time()
      ) |>
      dplyr::pull(match_id)

    week_gms <- week_gms |>
      dplyr::filter(!match_id %in% started_ids)

    if (length(started_ids) > 0) {
      cli::cli_alert_info("Keeping locked predictions for {length(started_ids)} already-started match{?es}")
    }

    # Rows not being replaced keep whatever generated_utc and model_version they
    # already carry; bind_rows fills NA for pre-stamp history, which is honest --
    # those rows genuinely have no recorded computation time or model version.
    if (!"generated_utc" %in% names(existing)) existing$generated_utc <- NA_character_
    if (!"model_version" %in% names(existing)) existing$model_version <- NA_character_

    combined <- existing |>
      dplyr::ungroup() |>
      dplyr::filter(!match_id %in% week_gms$match_id) |>
      dplyr::bind_rows(dplyr::ungroup(week_gms)) |>
      dplyr::arrange(week)

    vb_guard_accumulate(existing, combined, floor = 0.9)
  } else {
    combined <- week_gms
  }

  # On the final frame, outside the branch, so BOTH upload paths are checked.
  # It lived inside the accumulating branch until 2026-08-12, which left the
  # fresh-upload path -- first run of a season, or recovery after the release
  # asset is deleted -- publishing with no post-hoc check and no message saying
  # one had been skipped. That recovery case is exactly when retrodictions are
  # likely, since it is a mid-season rebuild of games already played.
  # .warn_missing_lineups() above has always run before the split for the same
  # reason; this one now matches it.
  .warn_post_hoc_predictions(combined)

  combined
}


# --- Publish history (issue #303) ---------------------------------------------
#
# Each publish of the locked predictions is also written as a NEW dated file on
# PREDICTION_HISTORY_RELEASE_TAG, so a superseded version is never lost. The live
# predictions_<season> asset is still overwritten by design -- consumers read it.
# The history is the record of what was published, and when.
#
# One history file is the full locked frame as published in that run, reshaped
# to one row per team per match (match_winner market). It is a snapshot, not a
# diff, so any single file answers "what did we publish at time T" alone.

.build_prediction_history <- function(combined, published_at, model_version) {
  published_utc <- format(published_at, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  df <- as.data.frame(.normalise_team_values(as.data.frame(combined)))
  n <- nrow(df)

  # Fail loud: a history file missing its match identity or probability would
  # be silently useless to every consumer reading it later.
  required <- c("match_id", "home_team", "away_team", "pred_win")
  missing_cols <- setdiff(required, names(df))
  if (length(missing_cols) > 0) {
    cli::cli_abort("Prediction history needs {.val {missing_cols}} but the published frame lacks {?it/them}.")
  }

  col_or_na <- function(nm) if (nm %in% names(df)) df[[nm]] else rep(NA, n)
  per_match <- data.frame(
    season = col_or_na("season"),
    week = col_or_na("week"),
    match_id = as.character(col_or_na("match_id")),
    home_team = as.character(col_or_na("home_team")),
    away_team = as.character(col_or_na("away_team")),
    utc_start_time = as.character(col_or_na("utc_start_time")),
    # Carried over from the locked frame: the time each row was COMPUTED,
    # which is not the publish time. NA for rows that predate the stamp.
    generated_utc = as.character(col_or_na("generated_utc")),
    stringsAsFactors = FALSE
  )

  # pred_win is the HOME win probability (see .format_match_preds()).
  pred_win <- as.numeric(col_or_na("pred_win"))

  # Interleave home/away so each match's two rows sit together:
  # rows are (home1, away1, home2, away2, ...).
  out <- per_match[rep(seq_len(n), each = 2L), , drop = FALSE]
  out$selection <- as.vector(rbind(per_match$home_team, per_match$away_team))
  out$probability <- as.vector(rbind(pred_win, 1 - pred_win))
  out$verse <- rep("afl", nrow(out))
  out$event <- out$match_id
  out$market <- rep("match_winner", nrow(out))
  out$published_utc <- rep(published_utc, nrow(out))
  out$model_version <- rep(model_version, nrow(out))

  out <- out[, c("verse", "event", "market", "selection", "probability",
                 "published_utc", "model_version", "season", "week",
                 "match_id", "home_team", "away_team", "utc_start_time",
                 "generated_utc")]
  rownames(out) <- NULL
  out
}

# TRUE when f_name is already a listed asset on the tag. An absent tag has no
# assets to collide with. Anything else (transient, auth) is re-raised: without
# a confirmed listing we cannot promise not to overwrite, so the caller must not
# write.
.prediction_history_name_taken <- function(repo, tag, f_name) {
  restore_listing <- .vb_with_fresh_listing()
  on.exit(restore_listing(), add = TRUE)
  listed <- tryCatch(vb_list_assets(repo, tag), error = function(e) {
    if (inherits(e, "vb_error_absent")) return(NULL)
    stop(e)
  })
  !is.null(listed) && f_name %in% listed$name
}

# Writes one publish as a new dated file on PREDICTION_HISTORY_RELEASE_TAG. Refuses to
# write over an existing name. The check and the upload are not atomic, but
# names carry a one-second UTC stamp, so a collision needs two publishes in the
# same second.
.publish_prediction_history <- function(combined, published_at = Sys.time(),
                                        model_version = paste0("epv-", EPV_ENGINE,
                                                               "/rating-", RATING_VINTAGE),
                                        repo = get_torp_data_repo()) {
  stem <- paste0("predictions_", format(published_at, "%Y%m%dT%H%M%SZ", tz = "UTC"))
  f_name <- paste0(stem, ".parquet")
  hist <- .build_prediction_history(combined, published_at, model_version)

  if (nrow(hist) == 0L) {
    cli::cli_alert_warning("No prediction rows to record on {PREDICTION_HISTORY_RELEASE_TAG}; history skipped for this publish")
    return(invisible(NULL))
  }
  if (.prediction_history_name_taken(repo, PREDICTION_HISTORY_RELEASE_TAG, f_name)) {
    cli::cli_abort(c(
      "{.val {f_name}} already exists on {PREDICTION_HISTORY_RELEASE_TAG}.",
      "x" = "Published history files are never overwritten; history NOT written for this publish."
    ))
  }

  save_to_release(hist, stem, PREDICTION_HISTORY_RELEASE_TAG, also_csv = FALSE)
  cli::cli_alert_success("Recorded publish as {.val {f_name}} on {PREDICTION_HISTORY_RELEASE_TAG} ({nrow(hist)} rows)")
  invisible(f_name)
}


#' Build everything a match prediction needs, and publish nothing
#'
#' The whole of `run_predictions_pipeline()` except the uploads: loads data,
#' builds fixture/rating/injury features, trains the GAM + XGBoost chain,
#' generates and validates predictions, and hands the lot back.
#'
#' Split out 2026-08-11. `run_predictions_pipeline()` bundled an upload it
#' could not opt out of, and that single fact caused three separate problems:
#' `build_matchup_table()` re-implemented this sequence rather than call it
#' (see `matchup_table.R`'s own header), the orchestration had no test
#' coverage because exercising it published, and the margin-calibration
#' sidecar scored its own copy of the blend. Callers that want the state
#' without the side effects now have a seam to use.
#'
#' @param week Single target week (auto-detected if NULL)
#' @param weeks Vector of weeks, or "all" for all fixture weeks
#' @param season Season year (default: current via get_afl_season())
#' @param refresh_results If TRUE (production default), refresh the season's
#'   results from the AFL API and publish them to the `results-data` release
#'   before building. This is the ONE side effect inside the state half; pass
#'   FALSE for a read-only build. **Note what FALSE costs:** `results` feeds
#'   `.build_team_mdl_df()` and therefore GAM training, so a read-only build
#'   trains on whatever the release already held, with nothing at runtime
#'   saying it was stale. Fine for a same-day dry run, wrong for anything
#'   whose numbers get compared against production.
#' @return A list with `season`, `target_weeks`, `is_backfill`, `all_preds`,
#'   `week_gms`, `team_mdl_df`, `team_rt_fix_df` (the feature frame *after*
#'   the roster/injury overlay), `all_grounds`, `gam_result`, `xgb_result`,
#'   `validation_errors` and `pipeline_start` — **or `NULL`** when there is
#'   nothing to predict (no TORP ratings for the target week yet: pre-season,
#'   or fixtures not published). Callers MUST handle the `NULL`;
#'   `NULL$anything` is `NULL` in R, so an unchecked caller reads every field
#'   as empty and fails much later somewhere unrelated.
#'
#'   `validation_errors` is non-empty only on an interactive run; a
#'   non-interactive run aborts instead, exactly as the pipeline did before
#'   the split.
#' @keywords internal
build_prediction_state <- function(week = NULL, weeks = NULL, season = NULL,
                                   refresh_results = TRUE) {

  # Assembled in two places (early return on validation failure, and the
  # normal path), so it is built once here to keep them identical.
  .prediction_state <- function(early = FALSE) {
    list(
      season            = season,
      target_weeks      = target_weeks,
      is_backfill       = is_backfill,
      all_preds         = all_preds,
      week_gms          = week_gms,
      team_mdl_df       = team_mdl_df,
      # Two intermediates that only build_matchup_table() needs: the
      # post-roster/injury-overlay feature frame it snapshots per team, and
      # the ground reference table it recomputes venue distances from.
      # Returned rather than rebuilt so the matchup table cannot end up
      # snapshotting a different frame than the one the models were fitted on.
      team_rt_fix_df    = team_rt_fix_df,
      all_grounds       = all_grounds,
      gam_result        = gam_result,
      xgb_result        = xgb_result,
      # The sidecar team_mdl_df$pred_score_diff was calibrated with. Carried so
      # a caller that reuses this state (the matchup step's hand-over) scores
      # with the same one, not whatever is on the release by then.
      margin_calib      = margin_calib,
      # Fitted Pseudo-Huber orthogonal + H3 late-season residual head (NULL on
      # cold-start fallback).
      huber_ortho_head  = huber_ortho_head,
      validation_errors = validation_errors,
      pipeline_start    = .pipeline_start
    )
  }


  if (is.null(season)) season <- get_afl_season()

  if (!is.null(week) && !is.null(weeks)) {
    cli::cli_abort("Specify either {.arg week} or {.arg weeks}, not both")
  }
  if (is.null(week) && is.null(weeks)) week <- get_afl_week(type = "next")

  cli::cli_h1("Match Predictions Pipeline")
  .pipeline_start <- proc.time()

  # Load Data ----
  cli::cli_h2("Loading data")

  all_grounds <- file_reader("stadium_data", "reference-data")
  xg_df <- load_xg(TRUE)
  fix_seasons <- unique(c(get_afl_season(TRUE), as.integer(season)))
  fixtures <- load_fixtures(fix_seasons)
  results <- load_results(TRUE)

  # Refresh current season results from AFL API.
  # cli_progress_done() is REQUIRED here: cli progress steps auto-close only
  # when a sibling progress_step starts in the same frame OR the frame exits.
  # The match_train.R progress_steps live in nested function frames, so they
  # don't supersede this one -- without an explicit done(), this spinner stays
  # alive for the entire pipeline and its line state interleaves with later
  # cli_inform() prints (you see "from AFL API" smeared into other messages).
  if (isTRUE(refresh_results)) tryCatch({
    cli::cli_progress_step("Refreshing {season} results from AFL API")
    fresh_results <- get_afl_results(season)
    if (!is.null(fresh_results) && nrow(fresh_results) > 0) {
      save_to_release(fresh_results, paste0("results_", season), "results-data")
      results <- load_results(TRUE)
      cli::cli_inform("Refreshed results: {nrow(fresh_results)} rows for {season}")
    }
    cli::cli_progress_done()
  }, error = function(e) {
    cli::cli_warn("Could not refresh {season} results: {e$message}")
  })

  teams <- load_teams(TRUE)

  # Load TORP ratings with compute-from-scratch fallback
  torp_df_total <- tryCatch(load_torp_ratings(), error = function(e) {
    cli::cli_warn("Could not load TORP ratings from release: {e$message}")
    NULL
  })
  if (is.null(torp_df_total) || nrow(torp_df_total) < 100) {
    cli::cli_warn("TORP ratings unavailable or too small from release - computing from scratch (this may be slow)")
    # round_val is the as-at round of the ratings (ratings use data before that
    # round), and this fallback returns that ONE round only. get_afl_week("next")
    # follows today's date, not the target week resolved below, so on a backfill
    # or a re-run for an earlier week these are not the as-at ratings for the
    # week being predicted. Not changed here: target_weeks is resolved after
    # this block, and a "weeks = 'all'" backfill has no single round to pass.
    torp_df_total <- tryCatch(
      calculate_epr(season_val = season, round_val = get_afl_week(type = "next")),
      error = function(e) {
        cli::cli_abort("Failed to compute TORP ratings from scratch: {e$message}")
      }
    )
  }

  .check_match_model_inputs(fixtures, results, teams, torp_df_total)

  # Drop placeholder fixtures with TBD/unseeded team labels (e.g. preseason
  # finals placeholders like "1st vs 4th" or "Winner of QF1") before resolving
  # target weeks or building features, so unrated placeholder rows never inject
  # NA margins/win probabilities into prediction validation.
  known_teams <- unique(torp_replace_teams(stats::na.omit(torp_df_total$team)))
  if (length(known_teams) > 0 && all(c("home_team_name", "away_team_name") %in% names(fixtures))) {
    is_real_team_row <- torp_replace_teams(fixtures$home_team_name) %in% known_teams &
      torp_replace_teams(fixtures$away_team_name) %in% known_teams
    n_tbd_fx <- sum(!is_real_team_row, na.rm = TRUE)
    if (n_tbd_fx > 0) {
      cli::cli_inform("Dropping {n_tbd_fx} placeholder fixture{?s} with non-club team labels (e.g. unseeded finals)")
      fixtures <- fixtures[is_real_team_row, , drop = FALSE]
    }
  }

  # Resolve target weeks
  is_backfill <- identical(weeks, "all")
  if (!is.null(weeks)) {
    if (is_backfill) {
      target_weeks <- sort(unique(fixtures$round_number[fixtures$season == season]))
    } else {
      target_weeks <- weeks
    }
  } else {
    target_weeks <- week
  }
  cli::cli_inform("Season: {season}, Week{?s}: {paste(target_weeks, collapse = ', ')}")

  # Weight anchor date (deterministic)
  target_fixtures <- fixtures |>
    dplyr::filter(season == .env$season, round_number %in% target_weeks)
  weight_anchor_date <- if (nrow(target_fixtures) > 0) {
    as.Date(min(target_fixtures$utc_start_time))
  } else {
    Sys.Date()
  }
  cli::cli_inform("Weight anchor date: {weight_anchor_date}")

  # Build Shared Data ----
  cli::cli_h2("Building fixture features")
  fix_df <- .build_fixtures_df(fixtures)

  team_rt_fix_df <- .build_rated_match_features(
    fix_df, teams, torp_df_total, all_grounds,
    season = season, target_weeks = target_weeks
  )
  psr_df <- attr(team_rt_fix_df, "psr_df")

  # Injuries ----
  cli::cli_h2("Loading injuries")
  inj_df <- get_all_injuries(season)
  cli::cli_inform("Injuries loaded: {nrow(inj_df)} rows ({sum(inj_df$source == 'weekly', na.rm = TRUE)} weekly, {sum(inj_df$source == 'preseason', na.rm = TRUE)} preseason)")
  if (nrow(inj_df) == 0 && min(target_weeks) > 1) {
    cli::cli_warn("0 injuries loaded during active season - all players will be treated as available")
  }
  # WEEKLY specifically, not just the total. An absent injury row is treated
  # identically to a confirmed-fit player everywhere downstream (match_injuries
  # merges all.x = TRUE, season_sim only excludes names it can see, and
  # match_data_prep keeps is.na(injury) at full weight), so "no weekly data" is
  # the state where a player hurt in round 22-24 gets priced as fully fit.
  #
  # The total-rows check above cannot see it: preseason long-term injuries
  # linger, so nrow(inj_df) stays non-zero while the weekly list is empty.
  # scrape_injuries() failing closed during finals (it cannot label clubs when
  # afl.com.au drops eliminated teams) makes that the ROUTINE finals state
  # rather than a rare failure, which is why this now needs its own warning.
  weekly_n <- sum(inj_df$source == "weekly", na.rm = TRUE)
  if (weekly_n == 0 && nrow(inj_df) > 0 && min(target_weeks) > 1) {
    cli::cli_warn(c(
      "!" = "No WEEKLY injuries loaded during an active season - only {nrow(inj_df)} preseason row{?s}.",
      "i" = "Anyone injured since the preseason list was curated is being priced as fully fit.",
      "i" = "Expected during finals (scrape_injuries fails closed when afl.com.au lists only surviving clubs); investigate if it happens mid-season."
    ))
  }

  # Parse return rounds and save injury snapshot to torpdata release
  if (nrow(inj_df) > 0) {
    inj_df$return_round <- parse_return_round(
      inj_df$estimated_return, season, min(target_weeks)
    )
    tryCatch(
      save_injury_data(inj_df, season),
      error = function(e) cli::cli_warn("Failed to save injury data: {conditionMessage(e)}")
    )
  }

  tr <- torp_ratings(season, min(target_weeks))
  if (nrow(tr) == 0 || !"player_name" %in% names(tr)) {
    cli::cli_alert_info("No TORP ratings available for {season} R{min(target_weeks)} (pre-season or fixtures not ready) - skipping predictions")
    elapsed <- (proc.time() - .pipeline_start)[["elapsed"]]
    cli::cli_inform("Pipeline aborted after {round(elapsed, 1)}s")
    return(invisible(NULL))
  }
  # torp_ratings() already joins injuries -- drop those columns before re-joining
  # with the pipeline's own injury data (which includes return_round parsing)
  tr[c("injury", "estimated_return")] <- NULL
  tr <- match_injuries(tr, inj_df)
  if (!"estimated_return" %in% names(tr)) tr$estimated_return <- NA_character_
  tr <- dplyr::mutate(tr, estimated_return = tidyr::replace_na(estimated_return, "None"))

  # Join PSR to player-level ratings for injury-adjusted weekly summary
  if (!is.null(psr_df)) {
    tr <- tr |>
      dplyr::select(-dplyr::any_of("psr")) |>
      dplyr::left_join(
        psr_df |> dplyr::select(player_id, season, round, psr),
        by = c("player_id", "season", "round")
      ) |>
      dplyr::mutate(psr = tidyr::replace_na(psr, PSR_PRIOR_RATE))
  } else {
    tr$psr <- PSR_PRIOR_RATE
  }

  # Join return_round from injury data to player ratings
  if (nrow(inj_df) > 0 && "return_round" %in% names(inj_df)) {
    inj_return <- inj_df |>
      dplyr::select(player_norm, return_round) |>
      dplyr::distinct(player_norm, .keep_all = TRUE)
    tr <- tr |>
      dplyr::mutate(player_norm = tolower(trimws(player_name))) |>
      dplyr::left_join(inj_return, by = "player_norm") |>
      dplyr::select(-player_norm)
  } else {
    tr$return_round <- NA_real_
  }

  # Per-week roster ratings -- see .build_week_ratings() in match_data_prep.R
  # for the injury/discount/TOG rules. build_matchup_table() calls the same
  # function, so the two cannot drift.
  tr_week <- purrr::map_dfr(
    target_weeks, function(w) .build_week_ratings(tr, w, target_weeks)
  ) |>
    dplyr::arrange(-epr_week)

  # Overlay injury-adjusted ratings
  # When real lineups exist (count > 0), keep lineup-based ratings.
  # Otherwise use roster + pred_tog + injury-adjusted ratings (epr_week).
  team_rt_fix_df <- team_rt_fix_df |>
    dplyr::left_join(tr_week, by = c("team_name" = "team_name", "season" = "season", "round_number" = "round")) |>
    dplyr::mutate(
      use_roster = !is.na(epr_week) & (is.na(count) | count == 0),
      epr = dplyr::if_else(use_roster, epr_week, epr),
      epr_recv = dplyr::if_else(use_roster, epr_recv_week, epr_recv),
      epr_disp = dplyr::if_else(use_roster, epr_disp_week, epr_disp),
      epr_spoil = dplyr::if_else(use_roster, epr_spoil_week, epr_spoil),
      epr_hitout = dplyr::if_else(use_roster, epr_hitout_week, epr_hitout),
      psr = dplyr::if_else(use_roster, psr_week, psr),
      use_roster = NULL
    )

  # Warn if any prediction-week teams still have NA ratings
  pred_rows <- team_rt_fix_df |>
    dplyr::filter(season == .env$season, round_number %in% target_weeks)
  na_epr <- pred_rows |> dplyr::filter(is.na(epr))
  if (nrow(na_epr) > 0) {
    na_teams <- unique(na_epr$team_name)
    cli::cli_warn("Missing EPR for {length(na_teams)} team{?s} in prediction weeks: {paste(na_teams, collapse = ', ')}")
  }

  # Weather ----
  cli::cli_h2("Loading weather")
  weather_df <- .load_match_weather(fixtures, all_grounds, target_weeks, season)

  # Build Model Dataset ----
  cli::cli_h2("Building model dataset")
  team_mdl_df <- .build_team_mdl_df(team_rt_fix_df, results, xg_df, weather_df, weight_anchor_date)

  # Train GAMs & Predict ----
  cli::cli_h2("Training GAM models on completed matches")
  gam_result <- .train_match_gams(team_mdl_df)
  team_mdl_df <- gam_result$data

  # Train XGBoost & Blend ----
  # Skip expensive 5-stage OOF XGBoost training when MATCH_BLEND_WEIGHT >= 1.0
  # (pure GAM mode: XGBoost gets zero blend weight, saving ~50-65% wall time
  # with bit-identical predictions).
  if (isTRUE(MATCH_BLEND_WEIGHT >= 1.0)) {
    cli::cli_inform("MATCH_BLEND_WEIGHT = {MATCH_BLEND_WEIGHT}; skipping unused XGBoost training (pure GAM mode)")
    xgb_result <- NULL
  } else {
    xgb_result <- tryCatch({
      cli::cli_h2("Training XGBoost models")
      res <- .train_match_xgb(team_mdl_df)
      team_mdl_df <- res$data
      res
    }, error = function(e) {
      cli::cli_warn("XGBoost training failed ({conditionMessage(e)}), using GAM-only predictions")
      NULL
    })
  }

  # Blend GAM + XGBoost if XGBoost succeeded. The bare pred_* columns hold
  # the final values used downstream; gam_pred_* and xgb_pred_* remain on
  # team_mdl_df for inspection. pred_win is re-derived by feeding the blended
  # margin back through the GAM win model (xgb_pred_win is intentionally not
  # used). Kept outside tryCatch so GAM predict failures are not misattributed
  # to XGBoost and data is never left in a half-blended state.
  if (!is.null(xgb_result)) {
    team_mdl_df$pred_tot_xscore  <- .blend_gam_xgb(
      team_mdl_df$gam_pred_tot_xscore,  team_mdl_df$xgb_pred_tot_xscore
    )
    team_mdl_df$pred_xscore_diff <- .blend_gam_xgb(
      team_mdl_df$gam_pred_xscore_diff, team_mdl_df$xgb_pred_xscore_diff
    )
    team_mdl_df$pred_score_diff  <- .blend_gam_xgb(
      team_mdl_df$gam_pred_score_diff,  team_mdl_df$xgb_pred_score_diff
    )
    team_mdl_df$pred_win <- predict(
      gam_result$models$win, newdata = team_mdl_df, type = "response"
    )
    cli::cli_alert_success("Blended GAM + XGBoost inputs, derived WP from GAM model")
  } else {
    team_mdl_df$pred_tot_xscore  <- team_mdl_df$gam_pred_tot_xscore
    team_mdl_df$pred_xscore_diff <- team_mdl_df$gam_pred_xscore_diff
    team_mdl_df$pred_score_diff  <- team_mdl_df$gam_pred_score_diff
    team_mdl_df$pred_win         <- team_mdl_df$gam_pred_win
  }

  # Margin recalibration (2026-07, FABLE-MATCH-MAE-PLAN.md WS1 "V1a"):
  # applied to the FINAL served margin only, AFTER pred_win has already been
  # derived from the raw (uncalibrated) blended margin above -- this exactly
  # mirrors how the "C6" candidate was validated (recalibration never fed
  # back into win-probability). Identity fallback (scale=1) when the sidecar
  # is absent -- see match_calibration.R.
  margin_calib <- load_match_margin_calibration()
  team_mdl_df$pred_score_diff <- apply_match_margin_calibration(team_mdl_df$pred_score_diff, margin_calib)
  team_mdl_df <- .reconcile_win_with_margin(team_mdl_df)

  # Format Predictions ----
  cli::cli_h2("Generating predictions for {length(target_weeks)} week{?s}")

  # All matches (for analysis)
  all_preds <- .format_match_preds(team_mdl_df)
  # Held-out sigma, sized inside only when finals rows exist (torp#252).
  all_preds <- .finals_win_from_margin(all_preds)

  # AFL Pseudo-Huber Orthogonal + H3 Late-Season Residual Head (m2_huber_ortho_v7_epr)
  # Fitted strictly on completed historical matches using season-grouped OOF
  # base GAM win probabilities so training never sees in-sample afl_win_mdl fits.
  # Graceful fallback to base GAM on cold start or missing feature inputs.
  oof_win_map <- NULL
  if ("gam_pred_win_oof" %in% names(team_mdl_df)) {
    oof_h <- team_mdl_df |>
      dplyr::filter(team_type_fac.x == "home") |>
      dplyr::transmute(match_id = as.character(match_id), .oof_w = as.numeric(gam_pred_win_oof))
    oof_a <- team_mdl_df |>
      dplyr::filter(team_type_fac.x == "away") |>
      dplyr::transmute(match_id = as.character(match_id), .oof_w = 1 - as.numeric(gam_pred_win_oof))
    oof_agg <- dplyr::bind_rows(oof_h, oof_a) |>
      dplyr::group_by(match_id) |>
      dplyr::summarise(.oof_w = mean(.oof_w, na.rm = TRUE), .groups = "drop")
    oof_win_map <- stats::setNames(oof_agg$.oof_w, oof_agg$match_id)
  }
  huber_ortho_head <- NULL
  ortho_res <- tryCatch(
    .apply_afl_huber_ortho_pipeline(
      all_preds      = all_preds,
      results_df     = results,
      xg_df          = xg_df,
      teams_df       = teams,
      oof_win_map    = oof_win_map,
      reconcile_sign = TRUE
    ),
    error = function(e) {
      cli::cli_warn("AFL Huber-Ortho residual head failed ({conditionMessage(e)}); serving base GAM predictions.")
      list(preds = all_preds, head = NULL)
    }
  )
  all_preds <- ortho_res$preds
  huber_ortho_head <- ortho_res$head

  # Target week predictions (for upload)
  week_gms <- all_preds |>
    dplyr::filter(season == .env$season, round %in% target_weeks) |>
    dplyr::select(-season)

  # Validate ----
  cli::cli_h2("Validating predictions")
  validation_errors <- character(0)

  if (nrow(week_gms) == 0) cli::cli_abort("No predictions generated for week{?s} {paste(target_weeks, collapse = ', ')}")
  if (any(is.na(week_gms$pred_win))) validation_errors <- c(validation_errors, "NA values in pred_win")
  if (any(week_gms$pred_win < 0 | week_gms$pred_win > 1, na.rm = TRUE)) validation_errors <- c(validation_errors, "pred_win values out of [0,1] range")
  if (any(is.na(week_gms$pred_margin))) validation_errors <- c(validation_errors, "NA values in pred_margin")

  # Margin and win probability must agree in direction
  margin_sign <- sign(week_gms$pred_margin)
  win_sign <- sign(week_gms$pred_win - 0.5)
  # Exclude near-zero margins (< 1 point) and near-50/50 win probs where sign can legitimately differ
  meaningful <- abs(week_gms$pred_margin) > 1 & abs(week_gms$pred_win - 0.5) > 0.02
  disagreements <- meaningful & margin_sign != win_sign
  if (any(disagreements, na.rm = TRUE)) {
    # which(): a logical index containing NA returns an all-NA row, which would
    # be counted as a (blank) disagreement.
    bad <- week_gms[which(disagreements), ]
    validation_errors <- c(validation_errors, paste0(
      "Margin/win probability direction disagreement for ", nrow(bad), " match(es). ",
      "e.g. ", bad$home_team[1], " vs ", bad$away_team[1],
      " (", season, " R", bad$round[1], ", ", bad$match_id[1], ")",
      ": margin=", round(bad$pred_margin[1], 1), ", win=", round(bad$pred_win[1], 3)
    ))
  }

  # Total expected score should be in a plausible range (100-250 points)
  if (any(week_gms$pred_xtotal < 100 | week_gms$pred_xtotal > 250, na.rm = TRUE)) {
    bad_xt <- week_gms[which(week_gms$pred_xtotal < 100 | week_gms$pred_xtotal > 250), ]
    validation_errors <- c(validation_errors, paste0(
      "Implausible pred_xtotal for ", nrow(bad_xt), " match(es) outside 100-250 range. ",
      "e.g. ", bad_xt$home_team[1], " vs ", bad_xt$away_team[1],
      " (", season, " R", bad_xt$round[1], ", ", bad_xt$match_id[1], ")",
      ": pred_xtotal=", round(bad_xt$pred_xtotal[1], 1)
    ))
  }

  if (length(validation_errors) > 0) {
    if (interactive()) {
      cli::cli_warn(c("Prediction validation failed ({length(validation_errors)} issue{?s}):", validation_errors))
      cli::cli_alert_info("Returning models and data for debugging (predictions NOT uploaded)")
      return(.prediction_state(early = TRUE))
    } else {
      cli::cli_abort(c("Prediction validation failed ({length(validation_errors)} issue{?s}):", validation_errors))
    }
  }

  cli::cli_alert_success("Validation passed: {nrow(week_gms)} matches")

  .prediction_state()
}


#' Builds team_mdl_df with injury-adjusted ratings, trains the 5-model sequential
#' GAM pipeline, generates predictions for target weeks, and uploads to torpdata
#' releases.
#'
#' @param week Single target week (auto-detected if NULL)
#' @param weeks Vector of weeks, or "all" for all fixture weeks
#' @param season Season year (default: current via get_afl_season())
#' @return A list (invisibly) with:
#'   \item{predictions}{All match predictions across all seasons (season, round,
#'     providerId, home_team, away_team, pred_margin, pred_win, margin, etc.)}
#'   \item{models}{Named list of 5 GAM models: total_xpoints, xscore_diff,
#'     conv_diff, score_diff, win}
#' @keywords internal
run_predictions_pipeline <- function(week = NULL, weeks = NULL, season = NULL) {

  state <- build_prediction_state(week = week, weeks = weeks, season = season)

  # NULL means there was nothing to predict -- no TORP ratings for the target
  # week yet (pre-season, or fixtures not published). Before the state/upload
  # split this was a bare `return(invisible(NULL))` from the middle of one
  # function; now it has to cross a seam, and without this check `state$x`
  # silently yields NULL for every field (NULL$anything is NULL, and
  # length(NULL) == 0 slips past the validation gate below) until the upload
  # half dies on `NULL |> dplyr::ungroup()` -- an unhandled crash in place of a
  # clean, expected no-op, with the real cause already scrolled past.
  if (is.null(state)) return(invisible(NULL))

  season         <- state$season
  target_weeks   <- state$target_weeks
  is_backfill    <- state$is_backfill
  all_preds      <- state$all_preds
  week_gms       <- state$week_gms
  team_mdl_df    <- state$team_mdl_df
  gam_result     <- state$gam_result
  xgb_result     <- state$xgb_result
  huber_ortho_head <- state$huber_ortho_head
  .pipeline_start <- state$pipeline_start

  # Interactive validation failure: build_prediction_state() returns rather
  # than aborting (a non-interactive run has already aborted inside it), and
  # the caller reports and bails without uploading -- same shape and same
  # order of output as before the split.
  if (length(state$validation_errors) > 0) {
    cli::cli_warn(c("Prediction validation failed ({length(state$validation_errors)} issue{?s}):",
                    state$validation_errors))
    cli::cli_alert_info("Returning models and data for debugging (predictions NOT uploaded)")
    return(invisible(list(
      predictions = all_preds,
      gam_models = gam_result$models,
      xgb_models = if (!is.null(xgb_result)) xgb_result$models else NULL,
      model_data = team_mdl_df,
      validation_errors = state$validation_errors
    )))
  }

  # Saved before the uploads so the matchup step of the same workflow run can
  # reuse this state and skip a second fit. No-op unless
  # TORP_MATCH_STATE_HANDOFF is set; never throws (R/match_state_handoff.R).
  .save_match_state_handoff(state)


  # Upload ----
  cli::cli_h2("Uploading predictions")
  week_gms <- week_gms |> dplyr::ungroup() |> dplyr::rename(week = round) |> dplyr::relocate(week)

  # Stamp when each prediction was actually computed.
  #
  # Without this, "was this row genuinely predicted before the game?" is not
  # answerable from the artifact -- it has to be reconstructed by comparing
  # against Squiggle's submitted tips, which is how three rounds of
  # stored-vs-submitted divergence (13, 19, 20) ended up an open forensic
  # question. With it, the check is `generated_utc < start_time`.
  #
  # Rows carried over from a previous run KEEP their original stamp (see
  # .build_locked_predictions()) -- that is the point. A stamp that updated on
  # every write would record when the file was last touched, not when the
  # prediction was made, and would be worthless for exactly this question.
  week_gms$generated_utc <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

  # --- Locked predictions: frozen at game start, never overwritten ---
  pred_file_name <- paste0("predictions_", season)

  # Actual margins from completed matches (shared by locked preds + retrodictions)
  completed_margins <- team_mdl_df |>
    dplyr::filter(!is.na(score_diff), team_type_fac.x == "home") |>
    dplyr::distinct(match_id, .keep_all = TRUE) |>
    dplyr::transmute(match_id, .actual_margin = score_diff)

  combined <- .build_locked_predictions(
    pred_file_name, season, week_gms, team_mdl_df, target_weeks, completed_margins
  )

  # Stamp of this publish. It names the history file and is written into it as
  # published_utc (issue #303), so both must be taken from the same instant.
  publish_time <- Sys.time()
  locked_ok <- FALSE

  tryCatch(
    {
      save_to_release(combined, pred_file_name, "predictions", also_csv = TRUE)
      cli::cli_alert_success("Uploaded locked predictions ({nrow(combined)} rows, week{?s} {paste(target_weeks, collapse = ', ')} updated)")
      locked_ok <- TRUE
    },
    error = function(e) {
      # cli_alert_danger FIRST, and genuinely first -- these two lines used to
      # sit BELOW the arrow::write_parquet() call despite the comment there
      # claiming otherwise. The write targets a RELATIVE data-raw/ path, so a
      # run whose working directory is not the package root throws inside the
      # error handler and kills it before any diagnostic prints, then escapes
      # run_predictions_pipeline() entirely.
      #
      # Scope that honestly: the scheduled workflow sets no working-directory,
      # so its CWD is the checkout root and the relative path resolves -- this
      # is a live bug for local and interactive runs, NOT an established cause
      # of the 2026-07-29 incident. That one has its own documented account at
      # load_data.R (the verify re-raise, and a deferred cli_warn lost when the
      # job timed out), which requires this handler to have run to completion.
      # The two explanations are not compatible; don't merge them.
      #
      # cli_alert_* print immediately (they go through message()); cli_warn is
      # deferred to end-of-script and can be dropped past nwarnings or lost to
      # a timeout, which is why the ordering matters at all.
      cli::cli_alert_danger(
        "FAILED to upload locked predictions for {pred_file_name}: {conditionMessage(e)}")
      cli::cli_alert_danger(
        "squiggle.com.au may now be serving the PREVIOUS round's tips. Verify predictions_<season>.csv and .parquet timestamps agree before first bounce.")

      # Best-effort local rescue copy, and it must not be able to take the
      # diagnostics down with it.
      #
      # `saved` is NULL when nothing was written, and stays NULL -- it is not
      # defaulted back to the attempted path. Reporting "Saved locally to
      # data-raw/..." when both writes failed sends whoever is investigating a
      # stale-predictions incident hunting for a file that does not exist,
      # which is worse than saying nothing.
      attempted <- file.path("data-raw", paste0(pred_file_name, ".parquet"))
      saved <- tryCatch({
        arrow::write_parquet(combined, attempted)
        attempted
      }, error = function(e2) {
        fallback <- file.path(tempdir(), paste0(pred_file_name, ".parquet"))
        alt <- tryCatch({
          arrow::write_parquet(combined, fallback)
          fallback
        }, error = function(e3) NULL)
        if (is.null(alt)) {
          cli::cli_alert_danger(
            "Could not save the rescue copy to {attempted} ({conditionMessage(e2)}), and the tempdir fallback failed too -- NO local copy of these predictions exists.")
        } else {
          cli::cli_alert_danger(
            "Could not save the rescue copy to {attempted} ({conditionMessage(e2)}) -- wrote it to {alt} instead.")
        }
        alt
      })
      cli::cli_warn(c(
        "Failed to upload locked predictions: {conditionMessage(e)}",
        "i" = if (is.null(saved)) "No local copy was saved -- both the data-raw/ and tempdir writes failed."
              else "Saved locally to {saved}",
        "i" = "Check WORKFLOW_PAT if this is a permissions issue"
      ))
    }
  )

  # Dated history copy of this publish (issue #303). Only once the locked file
  # is up. Its own tryCatch: a failure here must not be reported as a failed
  # locked upload, which would send people down the rescue-copy path while the
  # live predictions are already correct.
  if (locked_ok) {
    tryCatch(
      .publish_prediction_history(combined, published_at = publish_time),
      error = function(e) {
        cli::cli_alert_danger(
          "FAILED to record prediction history on {PREDICTION_HISTORY_RELEASE_TAG}: {conditionMessage(e)}")
        cli::cli_warn(c(
          "Prediction history not written for this publish: {conditionMessage(e)}",
          "i" = "The locked predictions_{season} file was published normally."
        ))
      }
    )
  }

  # --- Retrodictions: current model on all matches, fully overwritten each run ---
  retro_all <- all_preds |>
    dplyr::rename(week = round) |>
    dplyr::relocate(week)

  if (nrow(completed_margins) > 0) {
    retro_all <- retro_all |>
      dplyr::left_join(completed_margins, by = "match_id") |>
      dplyr::mutate(margin = dplyr::coalesce(.actual_margin, margin)) |>
      dplyr::select(-.actual_margin)
  }

  # Daily runs: current season only. Full backfill when weeks = "all"
  retro_seasons <- if (is_backfill) sort(unique(retro_all$season)) else season
  retro_failures <- 0L
  for (retro_s in retro_seasons) {
    retro_preds <- retro_all |> dplyr::filter(season == retro_s)
    if (nrow(retro_preds) == 0) {
      cli::cli_warn("Skipping retrodictions_{retro_s}: 0 rows")
      next
    }
    retro_file_name <- paste0("retrodictions_", retro_s)
    tryCatch(
      {
        save_to_release(retro_preds, retro_file_name, "retrodictions", also_csv = TRUE)
        cli::cli_alert_success("Uploaded retrodictions_{retro_s} ({nrow(retro_preds)} rows)")
      },
      error = function(e) {
        retro_failures <<- retro_failures + 1L
        local_path <- file.path("data-raw", paste0(retro_file_name, ".parquet"))
        # Guarded like the locked-predictions handler above: a failed local
        # write (disk full, locked file, missing data-raw/) must not escape the
        # season loop and skip the remaining seasons and the model upload.
        saved_local <- tryCatch({
          arrow::write_parquet(retro_preds, local_path)
          TRUE
        }, error = function(e2) {
          cli::cli_alert_danger(
            "Could not save retrodictions_{retro_s} locally to {local_path}: {conditionMessage(e2)}")
          FALSE
        })
        cli::cli_warn(c(
          "Failed to upload retrodictions_{retro_s}: {conditionMessage(e)}",
          "i" = if (saved_local) "Saved locally to {local_path}" else "No local copy was saved."
        ))
      }
    )
  }
  if (retro_failures > 0) {
    cli::cli_warn("Retrodictions: {retro_failures}/{length(retro_seasons)} season(s) failed to upload")
  } else {
    cli::cli_alert_success("Retrodictions uploaded for {length(retro_seasons)} season{?s}")
  }

  # Upload models to torpmodels ----
  tryCatch(
    {
      cache_dir <- getOption("torpmodels.cache_dir",
                             file.path(tools::R_user_dir("torpmodels", "cache"), "models"))

      # torpmodels is a Suggests, not a hard dependency (DESCRIPTION:48) --
      # stamp provenance + update the manifest when available, but never let
      # its absence break the daily run: fall back to an unstamped upload.
      # 0.0.7 is the first torpmodels that exports build_model_meta() and
      # stamp_model_meta(); an older install would error at the :: calls below.
      has_torpmodels <- requireNamespace("torpmodels", quietly = TRUE) &&
        utils::packageVersion("torpmodels") >= "0.0.7"
      if (!has_torpmodels) {
        cli::cli_warn("torpmodels (>= 0.0.7) not available -- uploading match_gams/match_xgb_pipeline without a provenance stamp")
      }
      match_seasons <- sort(unique(team_mdl_df$season.x))
      match_seasons_range <- if (length(match_seasons) > 0) paste(range(match_seasons), collapse = "-") else NA_character_
      uploaded_files <- character(0)

      gam_path <- file.path(tempdir(), "match_gams.rds")
      t0 <- proc.time()[["elapsed"]]
      match_gams_out <- .strip_gam_models(gam_result$models)
      if (has_torpmodels) {
        gam_meta <- torpmodels::build_model_meta(
          "match_gams", match_seasons_range, list(), NA_character_,
          n_matches = nrow(team_mdl_df) / 2,
          extra = list(script = "run_predictions_pipeline")
        )
        match_gams_out <- torpmodels::stamp_model_meta(match_gams_out, gam_meta)
      }
      saveRDS(match_gams_out, gam_path)
      t1 <- proc.time()[["elapsed"]]
      gam_size <- file.size(gam_path) / 1e6
      cli::cli_alert_info("match_gams saveRDS: {round(t1 - t0, 1)}s ({round(gam_size, 1)} MB)")
      safe_release_upload(gam_path, repo = "peteowen1/torpmodels", tag = "core-models")
      t2 <- proc.time()[["elapsed"]]
      cli::cli_alert_info("match_gams pb_upload: {round(t2 - t1, 1)}s")
      local_cache <- file.path(cache_dir, "core", "match_gams.rds")
      if (dir.exists(dirname(local_cache))) {
        file.copy(gam_path, local_cache, overwrite = TRUE)
      }
      cli::cli_alert_success("Uploaded match_gams to torpmodels")
      uploaded_files <- c(uploaded_files, "match_gams.rds")

      if (!is.null(xgb_result)) {
        xgb_path <- file.path(tempdir(), "match_xgb_pipeline.rds")
        t3 <- proc.time()[["elapsed"]]
        match_xgb_out <- xgb_result$models
        if (has_torpmodels) {
          xgb_meta <- torpmodels::build_model_meta(
            "match_xgb_pipeline", match_seasons_range, list(), NA_character_,
            n_matches = nrow(team_mdl_df) / 2,
            extra = list(script = "run_predictions_pipeline")
          )
          match_xgb_out <- torpmodels::stamp_model_meta(match_xgb_out, xgb_meta)
        }
        saveRDS(match_xgb_out, xgb_path)
        t4 <- proc.time()[["elapsed"]]
        xgb_size <- file.size(xgb_path) / 1e6
        cli::cli_alert_info("match_xgb saveRDS: {round(t4 - t3, 1)}s ({round(xgb_size, 1)} MB)")
        safe_release_upload(xgb_path, repo = "peteowen1/torpmodels", tag = "core-models")
        t5 <- proc.time()[["elapsed"]]
        cli::cli_alert_info("match_xgb pb_upload: {round(t5 - t4, 1)}s")
        local_cache_xgb <- file.path(cache_dir, "core", "match_xgb_pipeline.rds")
        if (dir.exists(dirname(local_cache_xgb))) {
          file.copy(xgb_path, local_cache_xgb, overwrite = TRUE)
        }
        cli::cli_alert_success("Uploaded match_xgb_pipeline to torpmodels")
        uploaded_files <- c(uploaded_files, "match_xgb_pipeline.rds")
      }

      # Margin calibration sidecar (2026-07, FABLE-MATCH-MAE-PLAN.md WS1) --
      # fit fresh each retrain via a temporal holdout. Release gate (mirrors
      # the WP temporal slope gate): a raw OOS slope outside
      # MATCH_MARGIN_SLOPE_GATE, OR a cold-start identity fit (calib_fit$b
      # forced to 1 because fit_match_margin_calibration()'s n_oos fell below
      # MATCH_RECAL_MIN_N -- a coincidentally in-range slope_raw must NOT
      # count as a pass in that case), skips uploading a new sidecar (keeps
      # whatever was previously published, or identity if none exists yet)
      # rather than aborting the whole pipeline -- weekly predictions still
      # need to ship even when this diagnostic signal is off; graceful
      # degradation matches this function's existing house style (xgb
      # failure -> GAM-only, PSR failure -> warn+continue, etc.), not a
      # hard-fail research gate.
      calib_fit <- tryCatch(
        fit_match_margin_calibration(team_mdl_df),
        error = function(e) {
          cli::cli_warn("Margin calibration fit failed: {conditionMessage(e)}")
          NULL
        }
      )
      if (!is.null(calib_fit)) {
        gate <- MATCH_MARGIN_SLOPE_GATE
        slope_ok <- .margin_slope_ok(calib_fit$slope_raw, gate)
        if (isTRUE(calib_fit$cold_start)) {
          cli::cli_warn(c(
            "Margin calibration cold start: only {calib_fit$n_oos} OOS holdout matches (< {MATCH_RECAL_MIN_N}) -- b was forced to identity.",
            "i" = "Skipping match_margin_calibration upload this run -- serving will fall back to the previously published sidecar (or identity if none exists)."
          ))
        } else if (!slope_ok) {
          cli::cli_warn(c(
            "Margin calibration slope gate breached: raw OOS slope {round(calib_fit$slope_raw, 3)} outside [{gate[1]}, {gate[2]}].",
            "i" = "Skipping match_margin_calibration upload this run -- serving will fall back to the previously published sidecar (or identity if none exists)."
          ))
        } else {
          calib_path <- file.path(tempdir(), "match_margin_calibration.rds")
          calib_out <- calib_fit
          if (has_torpmodels) {
            calib_meta <- torpmodels::build_model_meta(
              "match_margin_calibration", match_seasons_range, list(), NA_character_,
              n_matches = calib_fit$n_oos,
              extra = list(script = "run_predictions_pipeline", holdout_season = calib_fit$holdout_season)
            )
            calib_out <- torpmodels::stamp_model_meta(calib_out, calib_meta)
          }
          saveRDS(calib_out, calib_path)
          safe_release_upload(calib_path, repo = "peteowen1/torpmodels", tag = "core-models")
          local_cache_calib <- file.path(cache_dir, "core", "match_margin_calibration.rds")
          if (dir.exists(dirname(local_cache_calib))) {
            file.copy(calib_path, local_cache_calib, overwrite = TRUE)
          }
          cli::cli_alert_success("Uploaded match_margin_calibration to torpmodels (b={round(calib_fit$b, 3)})")
          uploaded_files <- c(uploaded_files, "match_margin_calibration.rds")
          # Invalidate this session's cached sidecar so the recalibrated
          # margin above (already computed with the PREVIOUS sidecar, or
          # identity) doesn't silently diverge from what just got published --
          # next call in this session picks up the fresh one.
          if (exists("match_margin_calibration", envir = .torp_model_cache)) {
            rm("match_margin_calibration", envir = .torp_model_cache)
          }
        }
      }

      if (!is.null(huber_ortho_head)) {
        ortho_path <- file.path(tempdir(), "match_huber_ortho_head.rds")
        ortho_out <- huber_ortho_head
        if (has_torpmodels) {
          ortho_meta <- torpmodels::build_model_meta(
            "match_huber_ortho_head", match_seasons_range, list(), NA_character_,
            n_matches = huber_ortho_head$n_train_bin,
            extra = list(
              script = "run_predictions_pipeline",
              head_name = huber_ortho_head$name,
              wp_slope = huber_ortho_head$wp_slope,
              logit_scale = huber_ortho_head$logit_scale
            )
          )
          ortho_out <- torpmodels::stamp_model_meta(ortho_out, ortho_meta)
        }
        saveRDS(ortho_out, ortho_path)
        safe_release_upload(ortho_path, repo = "peteowen1/torpmodels", tag = "core-models")
        local_cache_ortho <- file.path(cache_dir, "core", "match_huber_ortho_head.rds")
        if (dir.exists(dirname(local_cache_ortho))) {
          file.copy(ortho_path, local_cache_ortho, overwrite = TRUE)
        }
        cli::cli_alert_success("Uploaded match_huber_ortho_head to torpmodels ({huber_ortho_head$name})")
        uploaded_files <- c(uploaded_files, "match_huber_ortho_head.rds")
      }

      if (has_torpmodels) {
        torpmodels::update_models_manifest(uploaded_files, tempdir(), "peteowen1/torpmodels", "core-models")
      }
    },
    error = function(e) {
      cli::cli_warn("Could not upload models to torpmodels: {conditionMessage(e)}")
    }
  )

  elapsed <- (proc.time() - .pipeline_start)[["elapsed"]]
  cli::cli_h2("Pipeline Complete")
  cli::cli_inform("Total elapsed: {round(elapsed, 1)}s")

  invisible(list(
    predictions = all_preds,
    locked_predictions = combined,
    gam_models = gam_result$models,
    xgb_models = if (!is.null(xgb_result)) xgb_result$models else NULL,
    huber_ortho_head = huber_ortho_head,
    model_data = team_mdl_df
  ))
}


#' Show TORP Match Predictions
#'
#' Display a formatted summary of TORP match predictions for a given round,
#' including predicted margins, win probabilities, and actual results where
#' available.
#'
#' @param season Season year (default: current via `get_afl_season()`)
#' @param week Round number (default: current via `get_afl_week()`)
#' @param refresh If `TRUE`, run `run_predictions_pipeline()` first
#' @return Predictions tibble with results joined (invisibly)
#' @export
#' @examples
#' \dontrun{
#' show_predictions()
#' show_predictions(2025, 10)
#' show_predictions(refresh = TRUE)
#' }
show_predictions <- function(season = get_afl_season(),
                             week = get_afl_week(),
                             refresh = FALSE) {
  if (isTRUE(refresh)) {
    run_predictions_pipeline(week = week, season = season)
  }

  preds <- tryCatch(
    load_predictions(season, week),
    error = function(e) {
      cli::cli_abort(c(
        "Could not load predictions for {season} Round {week}.",
        "i" = "Run {.code show_predictions(refresh = TRUE)} to generate them.",
        "x" = e$message
      ))
    }
  )

  if (is.null(preds) || nrow(preds) == 0) {
    cli::cli_alert_warning("No predictions found for {season} Round {week}")
    return(invisible(preds))
  }

  # Backfill actual margins for completed games missing results
  now <- Sys.time()
  game_duration_hrs <- 3.5
  preds$start_time_utc <- .parse_start_time(preds$start_time)
  preds$is_complete <- !is.na(preds$start_time_utc) &
    (now > preds$start_time_utc + game_duration_hrs * 3600)

  needs_results <- any(preds$is_complete & is.na(preds$margin))
  if (needs_results) {
    tryCatch({
      fresh <- get_afl_results(season)
      if (!is.null(fresh) && nrow(fresh) > 0) {
        result_margins <- fresh |>
          dplyr::transmute(
            match_id = match_id,
            .actual_margin = home_score - away_score
          )
        # Backward compat: preds may use old providerId column
        if (!"match_id" %in% names(preds) && "providerId" %in% names(preds)) {
          data.table::setnames(preds, "providerId", "match_id")
        }
        preds <- preds |>
          dplyr::left_join(result_margins, by = "match_id") |>
          dplyr::mutate(margin = dplyr::coalesce(margin, .actual_margin)) |>
          dplyr::select(-.actual_margin)
      }
    }, error = function(e) {
      cli::cli_warn("Could not fetch results to backfill: {e$message}")
    })
  }

  # Format and print
  cli::cli_h1("TORP Predictions: {season} Round {week}")

  # Column widths
  w_team <- 20
  header <- paste0(
    format("Home", width = w_team),
    format("Away", width = w_team),
    format("Pred", width = 8, justify = "right"),
    format("Win%", width = 8, justify = "right"),
    format("Result", width = 10, justify = "right")
  )
  cli::cli_text("{.strong {header}}")

  tips_correct <- 0
  tips_total <- 0
  abs_errors <- rep(NA_real_, nrow(preds))

  for (i in seq_len(nrow(preds))) {
    row <- preds[i, ]
    pred_str <- sprintf("%+.1f", row$pred_margin)
    win_pct <- sprintf("%.1f%%", row$pred_win * 100)

    if (!is.na(row$margin)) {
      result_str <- sprintf("%+.0f", row$margin)
      # Tip correct: predicted winner matches actual winner (same sign)
      tip_ok <- (row$pred_margin > 0 & row$margin > 0) |
        (row$pred_margin < 0 & row$margin < 0) |
        (row$margin == 0)  # draw counts as correct
      icon <- if (tip_ok) cli::col_green("\u2713") else cli::col_red("\u2717")
      result_display <- paste(result_str, icon)
      tips_total <- tips_total + 1
      tips_correct <- tips_correct + as.integer(tip_ok)
      abs_errors[i] <- abs(row$pred_margin - row$margin)
    } else if (isTRUE(row$is_complete)) {
      result_display <- "?"
    } else {
      result_display <- "-"
    }

    line <- paste0(
      format(row$home_team, width = w_team),
      format(row$away_team, width = w_team),
      format(pred_str, width = 8, justify = "right"),
      format(win_pct, width = 8, justify = "right"),
      format(result_display, width = 10, justify = "right")
    )
    cli::cli_text(line)
  }

  # Summary
  cli::cli_text("")
  parts <- c()
  if (tips_total > 0) {
    parts <- c(parts, paste0("Tips: ", tips_correct, "/", tips_total, " correct"))
    parts <- c(parts, paste0("MAE: ", sprintf("%.1f", mean(abs_errors, na.rm = TRUE))))
  }
  n_complete <- sum(preds$is_complete | !is.na(preds$margin))
  parts <- c(parts, paste0("Completed: ", n_complete, "/", nrow(preds)))
  cli::cli_text(paste(parts, collapse = " | "))

  preds$start_time_utc <- NULL
  preds$is_complete <- NULL
  invisible(preds)
}


#' Add weather to a predictions tibble
#'
#' Joins historical or forecast weather onto an existing predictions tibble
#' by `match_id`. Adds a compact `weather` summary string (e.g.
#' `"18\u00B0C, wind 22kph, rain 2.4mm"`, or `"Indoor"` for roofed games),
#' positioned after `venue`. Optionally also returns raw weather columns.
#'
#' For completed matches, weather comes from the Open-Meteo archive via the
#' torpdata `weather-data` release. For upcoming matches, the Open-Meteo
#' forecast API is queried per venue.
#'
#' @param preds Predictions tibble with `match_id`, `season`, `round` columns
#'   (typically the `$predictions` slot of `run_predictions_pipeline()`, or
#'   the output of `load_predictions()`).
#' @param raw_cols If `TRUE`, also include raw `temp_avg`, `wind_avg`,
#'   `precipitation_total`, `humidity_avg`, and `is_roof` columns.
#' @return `preds` with a `weather` column (and optionally raw weather
#'   columns) joined by `match_id`.
#' @export
#' @examples
#' \dontrun{
#' result <- run_predictions_pipeline()
#' result$predictions |>
#'   dplyr::filter(season == 2026, round == 6) |>
#'   add_weather_to_preds() |>
#'   print()
#' }
add_weather_to_preds <- function(preds, raw_cols = FALSE) {
  required <- c("match_id", "season", "round")
  missing_cols <- setdiff(required, names(preds))
  if (length(missing_cols) > 0) {
    cli::cli_abort("{.arg preds} is missing required column{?s}: {.field {missing_cols}}")
  }
  if (nrow(preds) == 0) return(preds)

  fixtures <- load_fixtures(all = TRUE)
  all_grounds <- file_reader("stadium_data", "reference-data")

  seasons <- unique(preds$season)
  weather_df <- dplyr::bind_rows(lapply(seasons, function(s) {
    rounds_s <- unique(preds$round[preds$season == s])
    .load_match_weather(
      fixtures = fixtures, all_grounds = all_grounds,
      target_weeks = rounds_s, season = s
    )
  }))

  if (nrow(weather_df) == 0) {
    cli::cli_warn("No weather data available -- adding all-NA {.field weather} column")
    preds$weather <- NA_character_
    return(preds)
  }

  # One weather row per match. load_weather() takes no season argument, so the
  # per-season .load_match_weather() calls above each return the WHOLE
  # historical file and bind_rows() stacks the copies: every match_id repeats
  # once per season in `preds`. Left alone, the join below would multiply the
  # predictions rows by that count. Keep the first row per match_id.
  n_dup_weather <- sum(duplicated(weather_df$match_id))
  if (n_dup_weather > 0) {
    weather_df <- dplyr::distinct(weather_df, match_id, .keep_all = TRUE)
  }

  weather_df$weather <- .format_weather_summary(
    weather_df$temp_avg, weather_df$wind_avg,
    weather_df$precipitation_total, weather_df$is_roof
  )

  keep <- c("match_id", "weather")
  if (isTRUE(raw_cols)) {
    keep <- c(keep, "temp_avg", "wind_avg", "precipitation_total",
              "humidity_avg", "is_roof")
  }

  out <- preds |>
    dplyr::left_join(weather_df[, intersect(keep, names(weather_df))], by = "match_id",
                     relationship = "many-to-one")
  if (nrow(out) != nrow(preds)) {
    cli::cli_abort("Joining weather changed the row count ({nrow(preds)} -> {nrow(out)}); refusing to return duplicated predictions.")
  }

  added <- setdiff(keep, "match_id")
  if (length(added) > 0 && "venue" %in% names(out)) {
    out <- dplyr::relocate(out, dplyr::any_of(added), .after = "venue")
  }
  out
}


#' Format weather values into a compact human-readable summary
#'
#' @param temp_avg Numeric vector of avg temperature (degrees C)
#' @param wind_avg Numeric vector of avg wind speed (kph)
#' @param precipitation_total Numeric vector of total precipitation (mm)
#' @param is_roof Logical vector indicating roofed venues
#' @return Character vector of weather summary strings
#' @keywords internal
.format_weather_summary <- function(temp_avg, wind_avg, precipitation_total, is_roof) {
  n <- length(temp_avg)
  out <- character(n)
  for (i in seq_len(n)) {
    if (!is.na(is_roof[i]) && isTRUE(is_roof[i])) {
      out[i] <- "Indoor"
      next
    }
    parts <- character(0)
    if (!is.na(temp_avg[i])) {
      parts <- c(parts, sprintf("%.0f\u00B0C", temp_avg[i]))
    }
    if (!is.na(wind_avg[i])) {
      parts <- c(parts, sprintf("wind %.0fkph", wind_avg[i]))
    }
    if (!is.na(precipitation_total[i]) && precipitation_total[i] >= 0.1) {
      parts <- c(parts, sprintf("rain %.1fmm", precipitation_total[i]))
    }
    out[i] <- if (length(parts) == 0) NA_character_ else paste(parts, collapse = ", ")
  }
  out
}


#' Parse start_time strings to POSIXct
#'
#' Handles the local-time formatted strings stored in predictions data.
#'
#' @param x Character vector of start time strings
#' @return POSIXct vector
#' @keywords internal
.parse_start_time <- function(x) {
  # start_time is formatted as "YYYY-MM-DD HH:MM:SS TZ"
  # Try parsing with timezone, fall back to UTC
  parsed <- suppressWarnings(lubridate::ymd_hms(x, tz = "Australia/Melbourne"))
  if (all(is.na(parsed))) {
    parsed <- suppressWarnings(as.POSIXct(x, format = "%Y-%m-%d %H:%M:%S", tz = "Australia/Melbourne"))
  }
  if (all(is.na(parsed)) && length(x) > 0 && !all(is.na(x))) {
    cli::cli_warn("Could not parse any start_time values. Example: {x[!is.na(x)][1]}")
  }
  parsed
}


#' Derive win probability from the margin where the two models contradict
#'
#' The win model is a separate GAM with a total-score x margin interaction and
#' team-season effects, so it is not bound to agree with the margin model. At an
#' unusually high expected total the interaction flattens the margin's effect
#' and a small team effect can tip a clear underdog past 50%: 2026 R29,
#' Fremantle v Brisbane, margin -10.4 with Fremantle win 0.540 at an expected
#' total of 189 (above the 99th percentile of training). The validation in
#' build_prediction_state() rightly refuses to publish a contradiction, which
#' blocked every prediction that week.
#'
#' For those rows only -- margin more than 1 point from zero, win more than 2
#' points from 50%, opposite directions: the validation's own test -- the win
#' probability is replaced with `pnorm(margin / sigma)`, sigma being the margin
#' model's residual SD on completed matches this run. Everything else is left
#' exactly as the win model gave it. Fitted on 2026: 2 of 2,334 completed rows
#' contradict. A win model that follows the margin by construction is the real
#' fix and a model change in its own right (queued, torpverse NEXT-STEPS).
#'
#' @param df Team-level model frame with `pred_score_diff`, `pred_win`,
#'   `score_diff`.
#' @return `df` with `pred_win` replaced on contradicting rows, and
#'   `pred_win_from_margin` flagging them.
#' @keywords internal
.reconcile_win_with_margin <- function(df) {
  df$pred_win_from_margin <- FALSE
  bad <- abs(df$pred_score_diff) > 1 & abs(df$pred_win - 0.5) > 0.02 &
    sign(df$pred_score_diff) != sign(df$pred_win - 0.5)
  bad <- bad %in% TRUE
  # The validation tests the MATCH, after the two team rows are averaged, so a
  # match with only one contradicting row could still fail it. Treat the match
  # as a unit: if either row contradicts, both are derived from their margins,
  # which keeps them complementary.
  if ("match_id" %in% names(df)) bad <- df$match_id %in% df$match_id[bad]
  if (!any(bad)) return(df)
  sigma <- .margin_residual_sd(df)
  if (is.na(sigma)) {
    n_done <- sum(is.finite(df$score_diff) & is.finite(df$pred_score_diff))
    cli::cli_warn("Cannot size the margin model's spread ({n_done} completed rows); leaving {sum(bad)} contradicting win probabilit{?y/ies} for the validation to catch.")
    return(df)
  }
  df$pred_win[bad] <- stats::pnorm(df$pred_score_diff[bad] / sigma)
  df$pred_win_from_margin[bad] <- TRUE
  who <- if ("team_name.x" %in% names(df)) as.character(df$team_name.x[bad]) else character()
  cli::cli_warn(c(
    "Win probability derived from the margin for {sum(bad)} team-row{?s}: the win model contradicted the margin model.",
    "i" = "sigma {round(sigma, 1)} points; rows: {paste(utils::head(who, 6), collapse = ', ')}."))
  df
}


#' Residual SD of the margin model on completed matches
#'
#' The spread `.reconcile_win_with_margin()` and `.finals_win_from_margin()`
#' use to turn a margin into a win probability: `sd(score_diff -
#' pred_score_diff)` over rows with both values.
#'
#' @param df Team-level model frame with `pred_score_diff` and `score_diff`.
#' @return The SD, or `NA_real_` when it cannot be sized (fewer than 100
#'   completed rows, or a non-positive / non-finite result).
#' @keywords internal
.margin_residual_sd <- function(df, min_n = MARGIN_SIGMA_MIN_N) {
  .residual_sd(df$score_diff, df$pred_score_diff, min_n)
}


#' Fewest completed matches a margin-spread estimate is sized from
#'
#' Shared by `.margin_residual_sd()` and `.heldout_margin_sigma()`, which used
#' to carry the same 100-row floor as separate literals.
#' @keywords internal
#' @noRd
MARGIN_SIGMA_MIN_N <- 100L


#' SD of `actual - pred` over rows where both are finite
#'
#' The single routine behind the margin-spread helpers.
#'
#' @param actual,pred Numeric vectors of equal length.
#' @param min_n Fewest finite pairs to size it from.
#' @return The SD, or `NA_real_` with fewer than `min_n` finite pairs or a
#'   non-finite / non-positive result.
#' @keywords internal
.residual_sd <- function(actual, pred, min_n = MARGIN_SIGMA_MIN_N) {
  done <- is.finite(actual) & is.finite(pred)
  if (sum(done) < min_n) return(NA_real_)
  sigma <- stats::sd(actual[done] - pred[done])
  if (!is.finite(sigma) || sigma <= 0) return(NA_real_)
  sigma
}


#' Derive finals win probabilities from the predicted margin (torp#247)
#'
#' On finals rows the win GAM's non-margin terms (team and team-season
#' effects, the total x margin interaction, travel, familiarity, rest) can
#' outweigh the margin itself, so `pred_win` stopped following
#' `pred_margin`: a home side predicted to lose by 6.6 got 0.496, and +12.1
#' and +18.4 both got about 0.658. The -6.6 row sits inside
#' `.reconcile_win_with_margin()`'s 2-point tolerance, so nothing caught it.
#'
#' For finals rows (round above the season's last home-and-away round,
#' `AFL_REGULAR_SEASON_ROUNDS`) the match-level win probability is replaced
#' with `pnorm(pred_margin / sigma)`. Applied after the home/away rows are
#' averaged, so the result is a strictly increasing function of the published
#' margin and is below 0.5 exactly when the margin is negative. Home-and-away
#' rows are left as the win model gave them.
#'
#' sigma is HELD OUT (torp#252): by default the spread of the locked pre-game
#' predictions' errors, `.heldout_margin_sigma()`, not this run's training
#' residuals, which run small (30.9 against 32.4 held out) and made every
#' finals probability overconfident. When it cannot be sized the documented
#' `FINALS_MARGIN_SIGMA_FALLBACK` is used: never the win model's own value,
#' which is the number this function exists to replace.
#'
#' Seasons after the last mapped one use `AFL_MAX_REGULAR_ROUNDS` (a future
#' season is most likely 24 rounds). Seasons BEFORE the first mapped one are
#' skipped with a warning: 2020 had 17 home-and-away rounds, so a guessed
#' cut-off there would price finals as home-and-away or the reverse.
#'
#' @param preds Match-level predictions from `.format_match_preds()`, with
#'   `season`, `round`, `pred_margin`, `pred_win`.
#' @param sigma Margin spread to use. NULL (default) sizes it with
#'   `.heldout_margin_sigma()`, only when there are finals rows to price.
#' @return `preds` with `pred_win` replaced on finals rows.
#' @keywords internal
.finals_win_from_margin <- function(preds, sigma = NULL) {
  seasons <- as.integer(preds$season)
  first_mapped <- min(as.integer(names(AFL_REGULAR_SEASON_ROUNDS)))
  last_ha <- unname(AFL_REGULAR_SEASON_ROUNDS[as.character(seasons)])
  unmapped_old <- (is.na(last_ha) & seasons < first_mapped) %in% TRUE
  last_ha[is.na(last_ha) & !unmapped_old] <- AFL_MAX_REGULAR_ROUNDS
  if (any(unmapped_old)) {
    cli::cli_warn("No regular-season round count for season{?s} {unique(seasons[unmapped_old])}; leaving their win probabilities as the win model gave them. Add them to {.code AFL_REGULAR_SEASON_ROUNDS}.")
  }
  finals <- (!unmapped_old & as.numeric(preds$round) > last_ha &
               is.finite(preds$pred_margin)) %in% TRUE
  if (!any(finals)) return(preds)
  if (is.null(sigma)) sigma <- .heldout_margin_sigma()
  if (!is.finite(sigma) || sigma <= 0) {
    cli::cli_alert_warning("Could not size the held-out margin spread; using the documented fallback sigma {FINALS_MARGIN_SIGMA_FALLBACK} for {sum(finals)} finals match{?es}.")
    sigma <- FINALS_MARGIN_SIGMA_FALLBACK
  }
  preds$pred_win[finals] <- stats::pnorm(preds$pred_margin[finals] / sigma)
  cli::cli_alert_info("Finals win probability derived from the margin for {sum(finals)} match{?es} (sigma {round(sigma, 1)} points).")
  preds
}


#' Held-out spread of the margin model, from out-of-sample predictions
#'
#' `sd(margin - pred_margin)` over every completed match with an honest
#' pre-game prediction, finals included: the rows locked live at kickoff
#' (seasons from `LIVE_LOCK_FIRST_SEASON` on) plus the honest
#' `backfill_predictions_<season>` rows for earlier seasons, which were
#' regenerated round by round with no future data. Unlike
#' `.margin_residual_sd()`, which measures the residuals of a model trained on
#' the same matches, these errors are out of sample.
#'
#' The 2021-2025 `predictions_<season>` rows are NOT used: they were made on
#' 2026-04-12 by models trained on those seasons, so their errors are hindsight
#' (32.4 over 1,062 matches 2021-2026, against 33.29 over the 828 honest
#' 2022-2025 rows; torpverse `docs/reference/FINALS-SIGMA-DERIVATION.md`). If
#' the backfill files cannot be read, it warns and falls back to every
#' `predictions` row, hindsight included.
#'
#' @param preds Optional frame with `margin` and `pred_margin`, used as is.
#'   When NULL, loaded as described above.
#' @param min_n Fewest completed matches to size it from.
#' @return The SD, or `NA_real_` when the load fails or fewer than `min_n`
#'   completed matches are available.
#' @keywords internal
.heldout_margin_sigma <- function(preds = NULL, min_n = MARGIN_SIGMA_MIN_N) {
  if (is.null(preds)) preds <- .load_heldout_margin_rows()
  if (is.null(preds) || !all(c("margin", "pred_margin") %in% names(preds))) return(NA_real_)
  .residual_sd(preds$margin, preds$pred_margin, min_n)
}


#' Load the out-of-sample margin rows behind `.heldout_margin_sigma()`
#'
#' Live-locked `predictions` rows from `LIVE_LOCK_FIRST_SEASON` on, plus the
#' honest backfill rows for earlier seasons. When the backfill cannot be read,
#' warns and returns every `predictions` row (the pre-backfill behaviour).
#' @return A data frame with `margin` and `pred_margin`, or NULL when the
#'   predictions themselves fail to load.
#' @keywords internal
#' @noRd
.load_heldout_margin_rows <- function() {
  cols <- c("margin", "pred_margin")
  honest <- tryCatch(.load_honest_backfill_predictions(cols), error = function(e) {
    cli::cli_warn(c(
      "Honest backfill predictions could not be read: {conditionMessage(e)}",
      "!" = "Sizing the finals margin sigma from every {.val predictions} row instead, including the hindsight 2021-{LIVE_LOCK_FIRST_SEASON - 1L} rows."
    ))
    NULL
  })
  live_seasons <- if (is.null(honest)) TRUE else seq(LIVE_LOCK_FIRST_SEASON, max(LIVE_LOCK_FIRST_SEASON, get_afl_season()))
  locked <- tryCatch(load_predictions(live_seasons, rounds = TRUE, columns = cols),
                     error = function(e) {
                       cli::cli_alert_warning("Locked predictions failed to load: {conditionMessage(e)}")
                       NULL
                     })
  if (is.null(locked)) return(NULL)
  if (is.null(honest)) return(locked)
  if (!all(cols %in% names(locked))) return(NULL)
  rbind(as.data.frame(locked)[, cols], as.data.frame(honest)[, cols])
}


#' Read the honest `backfill_predictions_<season>` files
#'
#' One file per season before `LIVE_LOCK_FIRST_SEASON`, on the `predictions`
#' release; which seasons exist is read from the release listing.
#' @param columns Columns to read.
#' @return A data frame of the backfill rows. Errors when the listing fails,
#'   no backfill file is listed, or the files load empty or without `columns`.
#' @keywords internal
#' @noRd
.load_honest_backfill_predictions <- function(columns = c("margin", "pred_margin")) {
  assets <- get_release_assets("predictions")
  if (is.null(assets)) cli::cli_abort("the {.val predictions} release listing could not be fetched")
  files <- grep("^backfill_predictions_[0-9]{4}[.]parquet$", assets, value = TRUE)
  file_season <- as.integer(gsub("[^0-9]", "", files))
  files <- files[file_season < LIVE_LOCK_FIRST_SEASON]
  if (length(files) == 0) cli::cli_abort("no {.file backfill_predictions_<season>.parquet} files on the {.val predictions} release")
  urls <- paste0(.release_download_base(), "/predictions/", sort(files))
  out <- load_from_url(urls, columns = columns)
  if (nrow(out) == 0 || !all(columns %in% names(out))) {
    cli::cli_abort("the backfill files loaded empty or without {.field {columns}}")
  }
  out
}
