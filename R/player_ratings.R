#' Load player details with previous-season fallback
#'
#' @param season_val Season year to load.
#' @return A data frame of player details.
#' @keywords internal
.load_player_details_with_fallback <- function(season_val) {
  plyr_tm_df <- load_player_details(season_val)
  if (nrow(plyr_tm_df) == 0 || !"season" %in% names(plyr_tm_df)) {
    plyr_tm_df <- load_player_details(season_val - 1)
  }
  plyr_tm_df
}

#' Normalise skills column names for backwards compatibility
#'
#' Remaps legacy `_skill` suffixed columns to canonical `_rating` names.
#' When `strict = TRUE` (user-supplied data), aborts on missing columns.
#' When `strict = FALSE` (auto-loaded), warns and returns NULL.
#'
#' @param skills A data.frame or NULL.
#' @param strict Logical. If TRUE, abort on missing required columns.
#' @return The normalised data.frame, or NULL if unusable.
#' @keywords internal
.normalise_skills_columns <- function(skills, strict = FALSE) {
  if (is.null(skills)) return(NULL)

  # cond_tog_rating: try _skill and time_on_ground_skill as fallbacks

  if (!"cond_tog_rating" %in% names(skills)) {
    if ("cond_tog_skill" %in% names(skills)) {
      skills$cond_tog_rating <- skills$cond_tog_skill
    } else if ("time_on_ground_skill" %in% names(skills)) {
      skills$cond_tog_rating <- skills$time_on_ground_skill
    } else if (strict) {
      cli::cli_abort("{.arg skills} must contain a {.field cond_tog_rating} column.")
    } else {
      cli::cli_warn("Skills data missing {.field cond_tog_rating} column, skipping TOG adjustment.")
      return(NULL)
    }
  }

  # squad_selection_rating: try _skill as fallback
  if (!"squad_selection_rating" %in% names(skills)) {
    if ("squad_selection_skill" %in% names(skills)) {
      skills$squad_selection_rating <- skills$squad_selection_skill
    }
  }

  skills
}

#' Calculate EPR (Expected Possession Rating)
#'
#' Calculates EPR ratings for players based on their EPV credit contributions,
#' with exponential decay weighting and Bayesian shrinkage.
#'
#' @param season_val The season to calculate ratings for. Default is the current season.
#' @param round_val The round to calculate ratings for. Default is the next round.
#' @param decay_recv Decay factor (days) for receiving component. Default is \code{EPR_DECAY_RECV}.
#' @param decay_disp Decay factor (days) for disposal component. Default is \code{EPR_DECAY_DISP}.
#' @param decay_spoil Decay factor (days) for spoil component. Default is \code{EPR_DECAY_SPOIL}.
#' @param decay_hitout Decay factor (days) for hitout component. Default is \code{EPR_DECAY_HITOUT}.
#' @param loading The loading factor for EPR calculations. Default is \code{EPR_LOADING_DEFAULT}.
#' @param prior_games_recv The number of prior games to consider for receiving. Default is \code{EPR_PRIOR_GAMES_RECV}.
#' @param prior_games_disp The number of prior games to consider for disposal. Default is \code{EPR_PRIOR_GAMES_DISP}.
#' @param plyr_tm_df Optional pre-loaded player team data. If NULL, will load automatically.
#' @param player_game_data Optional pre-loaded player game data. If NULL, will load automatically.
#' @param prior_games_spoil Prior games for spoil shrinkage. Default is \code{EPR_PRIOR_GAMES_SPOIL}.
#' @param prior_games_hitout Prior games for hitout shrinkage. Default is \code{EPR_PRIOR_GAMES_HITOUT}.
#' @param fixtures Optional pre-loaded fixtures data. If NULL, will load automatically.
#' @param prior_rate_recv Prior rate for receiving shrinkage target. Default is \code{EPR_PRIOR_RATE_RECV}.
#' @param prior_rate_disp Prior rate for disposal shrinkage target. Default is \code{EPR_PRIOR_RATE_DISP}.
#' @param prior_rate_spoil Prior rate for spoil shrinkage target. Default is \code{EPR_PRIOR_RATE_SPOIL}.
#' @param prior_rate_hitout Prior rate for hitout shrinkage target. Default is \code{EPR_PRIOR_RATE_HITOUT}.
#' @param grace_days Off-season inactivity grace period in days applied to each
#'   player's gap since their most recent match before inactivity decay begins.
#'   Default is \code{EPR_GRACE_DAYS} (150). Set to \code{0} for legacy ungraced
#'   decay.
#' @param skills Controls TOG-weighted average adjustment. When active, EPR
#'   components are re-centered to "above TOG-weighted average" by subtracting
#'   the weighted mean of each component (weighted by pred_tog =
#'   \code{squad_selection_rating * cond_tog_rating}). Accepts:
#'   \itemize{
#'     \item \code{TRUE} (default): auto-loads stat ratings via
#'       \code{get_player_stat_ratings(current = FALSE)}.
#'     \item A data.frame with \code{player_id},
#'       \code{cond_tog_rating}, and \code{squad_selection_rating} columns.
#'     \item \code{FALSE} or \code{NULL}: skip adjustment.
#'   }
#'   Players not in \code{skills} default to weight 0 (excluded from the
#'   average, but still have the average subtracted).
#'
#' @return A data frame containing player EPR ratings.
#' @export
#'
#' @importFrom dplyr filter summarise pull ungroup mutate group_by n_distinct arrange left_join select
#' @importFrom lubridate as_date decimal_date
#' @importFrom cli cli_abort
#' @importFrom utils data
calculate_epr <- function(season_val = get_afl_season(type = "current"),
                         round_val = get_afl_week(type = "next"),
                         decay_recv = EPR_DECAY_RECV,
                         decay_disp = EPR_DECAY_DISP,
                         decay_spoil = EPR_DECAY_SPOIL,
                         decay_hitout = EPR_DECAY_HITOUT,
                         loading = EPR_LOADING_DEFAULT,
                         prior_games_recv = EPR_PRIOR_GAMES_RECV,
                         prior_games_disp = EPR_PRIOR_GAMES_DISP,
                         plyr_tm_df = NULL,
                         player_game_data = NULL,
                         prior_games_spoil = EPR_PRIOR_GAMES_SPOIL,
                         prior_games_hitout = EPR_PRIOR_GAMES_HITOUT,
                         fixtures = NULL,
                         skills = TRUE,
                         prior_rate_recv = EPR_PRIOR_RATE_RECV,
                         prior_rate_disp = EPR_PRIOR_RATE_DISP,
                         prior_rate_spoil = EPR_PRIOR_RATE_SPOIL,
                         prior_rate_hitout = EPR_PRIOR_RATE_HITOUT,
                         grace_days = EPR_GRACE_DAYS) {


  # Resolve skills: TRUE → auto-load, FALSE/NULL → skip, data.frame → validate
  skills_fallback <- FALSE
  if (isTRUE(skills)) {
    skills <- tryCatch(
      get_player_stat_ratings(current = FALSE),
      error = function(e) {
        cli::cli_warn(c(
          "Could not load skills data, skipping TOG adjustment: {conditionMessage(e)}",
          "!" = "Ratings from this run are NOT comparable with published ones (no pred_tog centring)."
        ))
        NULL
      }
    )
    skills_fallback <- is.null(skills)
    skills <- .normalise_skills_columns(skills, strict = FALSE)
  } else if (isFALSE(skills)) {
    skills <- NULL
  } else if (!is.null(skills)) {
    skills <- .normalise_skills_columns(skills, strict = TRUE)
  }

  # Load player team details if not provided
  if (is.null(plyr_tm_df)) {
    plyr_tm_df <- .load_player_details_with_fallback(season_val)
  }

  # Load player game data if not provided
  if (is.null(player_game_data)) {
    player_game_data <- load_player_game_data(TRUE)
  }

  # Load fixtures if not provided (include target season_val for preseason rollover)
  if (is.null(fixtures)) {
    fix_seasons <- unique(c(get_afl_season(TRUE), as.integer(season_val)))
    fixtures <- load_fixtures(fix_seasons)
  }

  gwk <- sprintf("%02d", round_val)
  match_ref <- paste0("CD_M", season_val, "014", gwk)

  date_val <- fixtures |>
    dplyr::filter(.data$season == season_val, .data$round_number == round_val) |>
    dplyr::summarise(lubridate::as_date(min(.data$utc_start_time))) |>
    dplyr::pull()

  if (is.na(date_val)) {
    cli::cli_warn("Fixtures for this date not available yet")
    return(data.frame())
  } else {
    plyr_gm_df_rnd <- calculate_epr_stats(player_game_data, match_ref, date_val, decay_recv = decay_recv, decay_disp = decay_disp, decay_spoil = decay_spoil, decay_hitout = decay_hitout, loading = loading, prior_games_recv = prior_games_recv, prior_games_disp = prior_games_disp, prior_games_spoil = prior_games_spoil, prior_games_hitout = prior_games_hitout, prior_rate_recv = prior_rate_recv, prior_rate_disp = prior_rate_disp, prior_rate_spoil = prior_rate_spoil, prior_rate_hitout = prior_rate_hitout, grace_days = grace_days)

    # Ensure decomposed TOG columns exist (needed by .prepare_final_dataframe)
    plyr_gm_df_rnd[, pred_tog := NA_real_]
    plyr_gm_df_rnd[, pred_selection := NA_real_]
    plyr_gm_df_rnd[, pred_cond_tog := NA_real_]

    # Attach decomposed TOG from skills (centering happens after roster filter)
    if (!is.null(skills)) {
      skills_dt <- data.table::as.data.table(skills)
      plyr_gm_df_rnd[skills_dt, `:=`(
        pred_selection = i.squad_selection_rating,
        pred_cond_tog = i.cond_tog_rating
      ), on = "player_id"]
      plyr_gm_df_rnd[is.na(pred_selection), pred_selection := 0]
      plyr_gm_df_rnd[is.na(pred_cond_tog), pred_cond_tog := 0]
      plyr_gm_df_rnd[, pred_tog := pred_selection * pred_cond_tog]
    }

    final_df <- .prepare_final_dataframe(plyr_tm_df, plyr_gm_df_rnd, season_val, round_val, fixtures)

    # TOG-weighted centering: scale pred_tog to n_teams * 18 (full-game equivalents)
    # across rostered players, then re-center each TORP component to "above/below average"
    if (!is.null(skills) && nrow(final_df) > 0) {
      final_df$pred_tog[is.na(final_df$pred_tog)] <- 0
      tot_tog <- sum(final_df$pred_tog)
      if (tot_tog > 0) {
        n_teams <- length(unique(final_df$team))
        target_tog <- n_teams * 18L
        final_df$pred_tog <- final_df$pred_tog * (target_tog / tot_tog)

        comps <- c("epr_recv", "epr_disp", "epr_spoil", "epr_hitout")
        for (comp in comps) {
          avg_val <- sum(final_df[[comp]] * final_df$pred_tog, na.rm = TRUE) / sum(final_df$pred_tog)
          final_df[[comp]] <- final_df[[comp]] - avg_val
        }
        final_df$epr <- round(final_df$epr_recv + final_df$epr_disp + final_df$epr_spoil + final_df$epr_hitout, 2)
        for (comp in comps) {
          final_df[[comp]] <- round(final_df[[comp]], 2)
        }
      } else {
        cli::cli_warn("Total predicted TOG is zero -- TOG-weighted centering skipped. Check skills data alignment.")
      }
    }

    # Record the fallback on the output so a published vintage can be checked
    if (skills_fallback) attr(final_df, "skills_fallback") <- TRUE

    cli::cli_inform("EPR ratings as at {season_val} round {round_val}")
    return(final_df)
  }
}

#' Bayesian shrinkage formula
#'
#' Computes the posterior mean for a single EPR component:
#' \code{(loading * sum_val + prior_games * prior_rate) / (wt_gms + prior_games)}.
#'
#' @param sum_val Numeric vector of weighted sums.
#' @param wt_gms Numeric vector of weighted games.
#' @param loading Loading factor.
#' @param prior_games Prior games shrinkage strength.
#' @param prior_rate Prior rate (shrinkage target).
#' @return Numeric vector of posterior means.
#' @keywords internal
.bayesian_shrink <- function(sum_val, wt_gms, loading, prior_games, prior_rate) {
  (loading * sum_val + prior_games * prior_rate) / (wt_gms + prior_games)
}

#' Calculate EPR statistics per player
#'
#' @param player_game_data Player game data frame
#' @param match_ref Match reference
#' @param date_val Date value
#' @param decay_recv Decay factor (days) for receiving component
#' @param decay_disp Decay factor (days) for disposal component
#' @param decay_spoil Decay factor (days) for spoil component
#' @param decay_hitout Decay factor (days) for hitout component
#' @param loading Loading factor
#' @param prior_games_recv Prior games for receiving
#' @param prior_games_disp Prior games for disposal
#' @param prior_games_spoil Prior games for spoil shrinkage. Default is \code{EPR_PRIOR_GAMES_SPOIL}.
#' @param prior_games_hitout Prior games for hitout shrinkage. Default is \code{EPR_PRIOR_GAMES_HITOUT}.
#' @param prior_rate_recv Prior rate for receiving shrinkage target. Default is \code{EPR_PRIOR_RATE_RECV}.
#' @param prior_rate_disp Prior rate for disposal shrinkage target. Default is \code{EPR_PRIOR_RATE_DISP}.
#' @param prior_rate_spoil Prior rate for spoil shrinkage target. Default is \code{EPR_PRIOR_RATE_SPOIL}.
#' @param prior_rate_hitout Prior rate for hitout shrinkage target. Default is \code{EPR_PRIOR_RATE_HITOUT}.
#' @param grace_days Off-season inactivity grace period in days applied to each
#'   player's gap since their most recent match. Default is \code{EPR_GRACE_DAYS} (150).
#' @param ... Additional arguments (currently unused, reserved for future parameters).
#'
#' @return A data frame with calculated EPR statistics per player
#'
#' @importFrom data.table as.data.table uniqueN setDT
calculate_epr_stats <- function(player_game_data = NULL, match_ref, date_val, decay_recv = EPR_DECAY_RECV, decay_disp = EPR_DECAY_DISP, decay_spoil = EPR_DECAY_SPOIL, decay_hitout = EPR_DECAY_HITOUT, loading = EPR_LOADING_DEFAULT, prior_games_recv = EPR_PRIOR_GAMES_RECV, prior_games_disp = EPR_PRIOR_GAMES_DISP, prior_games_spoil = EPR_PRIOR_GAMES_SPOIL, prior_games_hitout = EPR_PRIOR_GAMES_HITOUT, prior_rate_recv = EPR_PRIOR_RATE_RECV, prior_rate_disp = EPR_PRIOR_RATE_DISP, prior_rate_spoil = EPR_PRIOR_RATE_SPOIL, prior_rate_hitout = EPR_PRIOR_RATE_HITOUT, grace_days = EPR_GRACE_DAYS, ...) {
  if (is.null(player_game_data)) {
    player_game_data <- load_player_game_data(TRUE)
  }

  # Use _oadj (opponent-adjusted) columns when available, fall back to _adj
  avail_names <- names(player_game_data)
  has_oadj <- all(c("epv_recv_oadj", "epv_disp_oadj",
                     "epv_spoil_oadj", "epv_hitout_oadj") %in% avail_names)
  if (has_oadj) {
    epv_recv_col <- "epv_recv_oadj"
    epv_disp_col <- "epv_disp_oadj"
    epv_spoil_col <- "epv_spoil_oadj"
    epv_hitout_col <- "epv_hitout_oadj"
  } else {
    epv_recv_col <- "epv_recv_adj"
    epv_disp_col <- "epv_disp_adj"
    epv_spoil_col <- "epv_spoil_adj"
    epv_hitout_col <- "epv_hitout_adj"
  }

  # Zero-copy row filter + column projection (avoids deep-copying & sorting wide player_game_data)
  keep_row <- player_game_data[["match_id"]] <= match_ref
  keep_row[is.na(keep_row)] <- FALSE
  idx_k <- which(keep_row)

  has_pname <- "player_name" %in% avail_names
  dt <- data.table::data.table(
    player_id = player_game_data[["player_id"]][idx_k],
    player_name = if (has_pname) {
      player_game_data[["player_name"]][idx_k]
    } else {
      paste(player_game_data[["player_given_name"]][idx_k],
            player_game_data[["player_surname"]][idx_k])
    },
    utc_start_time = player_game_data[["utc_start_time"]][idx_k],
    time_on_ground_percentage = player_game_data[["time_on_ground_percentage"]][idx_k],
    position_group = player_game_data[["position_group"]][idx_k],
    .epv_recv = player_game_data[[epv_recv_col]][idx_k],
    .epv_disp = player_game_data[[epv_disp_col]][idx_k],
    .epv_spoil = player_game_data[[epv_spoil_col]][idx_k],
    .epv_hitout = player_game_data[[epv_hitout_col]][idx_k]
  )

  # Parse match dates on unique timestamps (~1,200 matches instead of 60k+ player rows)
  ref_d <- as.Date(date_val)
  ut <- dt$utc_start_time
  if (inherits(ut, "Date")) {
    d_vec <- ut
  } else if (inherits(ut, "POSIXt")) {
    d_vec <- as.Date(ut)
  } else {
    u_ut <- unique(ut)
    d_map <- as.Date(u_ut)
    d_vec <- d_map[match(ut, u_ut)]
  }
  dt[, days_diff := as.numeric(ref_d - d_vec)]
  n_future <- sum(dt$days_diff < 0, na.rm = TRUE)
  if (n_future > 0) {
    cli::cli_warn("Filtering {n_future} row{?s} with future dates (days_diff < 0)")
    dt <- dt[days_diff >= 0]
  }
  # Apply off-season grace period to each player's inactivity gap since their
  # most recent game: days_eff = (t_last - t_j) + max(0, (date_val - t_last) - grace_days)
  # = days_diff - min(last_days_diff, grace_days). This preserves within-career
  # recency decay while protecting healthy Round 1 returners (<= grace_days) and
  # decaying true injury layoffs (>= 240d) smoothly toward the prior.
  if (is.numeric(grace_days) && length(grace_days) == 1L &&
      is.finite(grace_days) && grace_days > 0) {
    dt[, .last_days := min(days_diff, na.rm = TRUE), by = player_id]
    dt[, days_eff := pmax(0, days_diff - pmin(.last_days, grace_days))]
    dt[, .last_days := NULL]
  } else {
    dt[, days_eff := days_diff]
  }
  dt[, `:=`(
    wt_recv   = exp(-days_eff / decay_recv),
    wt_disp   = exp(-days_eff / decay_disp),
    wt_spoil  = exp(-days_eff / decay_spoil),
    wt_hitout = exp(-days_eff / decay_hitout),
    tog_safe  = .tog_weight(time_on_ground_percentage)
  )]

  # Pre-sort by (player_id, utc_start_time) once so last(position_group) is O(1)
  # without per-player R-level order(utc_start_time) inside by = player_id
  data.table::setorder(dt, player_id, utc_start_time, na.last = TRUE)

  result <- dt[, .(
    player_name = max(player_name),
    gms = .N,
    wt_gms_recv   = sum(wt_recv * tog_safe, na.rm = TRUE),
    wt_gms_disp   = sum(wt_disp * tog_safe, na.rm = TRUE),
    wt_gms_spoil  = sum(wt_spoil * tog_safe, na.rm = TRUE),
    wt_gms_hitout = sum(wt_hitout * tog_safe, na.rm = TRUE),
    tog_sum    = sum(time_on_ground_percentage * wt_recv, na.rm = TRUE),
    wt_gms_raw = sum(wt_recv[!is.na(time_on_ground_percentage)]),
    recv_sum   = sum(.epv_recv * tog_safe * wt_recv, na.rm = TRUE),
    disp_sum   = sum(.epv_disp * tog_safe * wt_disp, na.rm = TRUE),
    spoil_sum  = sum(.epv_spoil * tog_safe * wt_spoil, na.rm = TRUE),
    hitout_sum = sum(.epv_hitout * tog_safe * wt_hitout, na.rm = TRUE),
    posn = position_group[.N]
  ), by = player_id]

  # Derive per-component EPR with TOG-weighted games
  result[, `:=`(
    wt_gms = wt_gms_recv,  # backwards-compat alias; per-component cols are canonical
    wt_tog = round(tog_sum / pmax(wt_gms_raw, 1e-10), 1),
    epr_recv   = .bayesian_shrink(recv_sum,   wt_gms_recv,   loading, prior_games_recv,   prior_rate_recv),
    epr_disp   = .bayesian_shrink(disp_sum,   wt_gms_disp,   loading, prior_games_disp,   prior_rate_disp),
    epr_spoil  = .bayesian_shrink(spoil_sum,  wt_gms_spoil,  loading, prior_games_spoil,  prior_rate_spoil),
    epr_hitout = .bayesian_shrink(hitout_sum, wt_gms_hitout, loading, prior_games_hitout, prior_rate_hitout)
  )]

  # Compute final epr
  # v4 units: see EPR_UNITS_SCALE_V4. Applied to the finished channels so the
  # shrink (which the gate chose) is untouched and only the scale moves.
  for (.ch in c("epr_recv", "epr_disp", "epr_spoil", "epr_hitout")) {
    data.table::set(result, j = .ch, value = result[[.ch]] * EPR_UNITS_SCALE_V4)
  }
  result[, epr := round(epr_recv + epr_disp + epr_spoil + epr_hitout, 2)]

  # Remove intermediate columns
  result[, c("tog_sum", "wt_gms_raw", "recv_sum", "disp_sum", "spoil_sum", "hitout_sum") := NULL]

  return(result)
}

#' Batch calculate EPR statistics for multiple rounds
#'
#' Vectorized version of \code{\link{calculate_epr_stats}} that processes
#' all rounds in a single data.table non-equi join operation. This avoids
#' repeated subset + aggregate calls per round.
#'
#' @param player_game_data Keyed data.table of player game data (keyed on match_id).
#' @param round_info data.table with columns: \code{round_val} (integer round
#'   number), \code{match_ref} (character match ID cutoff), \code{date_val}
#'   (Date for decay weight reference).
#' @inheritParams calculate_epr_stats
#'
#' @return A data.table with a \code{round_val} column and the same per-player
#'   columns as \code{calculate_epr_stats} output.
#' @keywords internal
calculate_epr_stats_batch <- function(player_game_data = NULL,
                                         round_info,
                                         decay_recv = EPR_DECAY_RECV,
                                         decay_disp = EPR_DECAY_DISP,
                                         decay_spoil = EPR_DECAY_SPOIL,
                                         decay_hitout = EPR_DECAY_HITOUT,
                                         loading = EPR_LOADING_DEFAULT,
                                         prior_games_recv = EPR_PRIOR_GAMES_RECV,
                                         prior_games_disp = EPR_PRIOR_GAMES_DISP,
                                         prior_games_spoil = EPR_PRIOR_GAMES_SPOIL,
                                         prior_games_hitout = EPR_PRIOR_GAMES_HITOUT,
                                         prior_rate_recv = EPR_PRIOR_RATE_RECV,
                                         prior_rate_disp = EPR_PRIOR_RATE_DISP,
                                         prior_rate_spoil = EPR_PRIOR_RATE_SPOIL,
                                         prior_rate_hitout = EPR_PRIOR_RATE_HITOUT,
                                         grace_days = EPR_GRACE_DAYS) {
  if (is.null(player_game_data)) {
    player_game_data <- load_player_game_data(TRUE)
  }

  # Copy on the data.table branch: setkey() and the match_idx assignment below
  # modify by reference, which would otherwise change the caller's key and add a
  # column to their object. as.data.table() on a data.frame already copies.
  dt <- if (data.table::is.data.table(player_game_data)) {
    data.table::copy(player_game_data)
  } else {
    data.table::as.data.table(player_game_data)
  }

  if (!identical(data.table::key(dt), "match_id")) {
    data.table::setkey(dt, match_id)
  }

  ri <- data.table::as.data.table(round_info)

  # data.table non-equi joins require numeric columns for <= operator,
  # so map character match_ids to integer indices for the join
  all_mids <- unique(dt$match_id)  # already sorted (dt is keyed)
  if (!"match_idx" %in% names(dt)) {
    dt[, match_idx := match(match_id, all_mids)]
  }
  ri[, match_idx_max := vapply(match_ref, function(ref) sum(all_mids <= ref), integer(1))]

  # Non-equi join on numeric index: for each round, get all games
  # where match_idx <= match_idx_max (equivalent to match_id <= match_ref).
  cross <- dt[ri, on = .(match_idx <= match_idx_max), allow.cartesian = TRUE, nomatch = NULL]

  cross[, days_diff := as.numeric(as.Date(date_val) - as.Date(utc_start_time))]
  cross <- cross[days_diff >= 0]

  if (is.numeric(grace_days) && length(grace_days) == 1L &&
      is.finite(grace_days) && grace_days > 0) {
    cross[, .last_days := min(days_diff, na.rm = TRUE), by = .(round_val, player_id)]
    cross[, days_eff := pmax(0, days_diff - pmin(.last_days, grace_days))]
    cross[, .last_days := NULL]
  } else {
    cross[, days_eff := days_diff]
  }

  cross[, `:=`(
    wt_recv   = exp(-days_eff / decay_recv),
    wt_disp   = exp(-days_eff / decay_disp),
    wt_spoil  = exp(-days_eff / decay_spoil),
    wt_hitout = exp(-days_eff / decay_hitout)
  )]

  if (!"player_name" %in% names(cross)) {
    cross[, player_name := paste(player_given_name, player_surname)]
  }

  # Use _oadj (opponent-adjusted) columns when available, fall back to _adj
  has_oadj <- all(c("epv_recv_oadj", "epv_disp_oadj",
                     "epv_spoil_oadj", "epv_hitout_oadj") %in% names(cross))
  if (has_oadj) {
    epv_recv_col <- "epv_recv_oadj"
    epv_disp_col <- "epv_disp_oadj"
    epv_spoil_col <- "epv_spoil_oadj"
    epv_hitout_col <- "epv_hitout_oadj"
  } else {
    epv_recv_col <- "epv_recv_adj"
    epv_disp_col <- "epv_disp_adj"
    epv_spoil_col <- "epv_spoil_adj"
    epv_hitout_col <- "epv_hitout_adj"
  }
  # Aggregate by (round_val, player_id) — all rounds in one pass
  # Weight by TOG so low-TOG games contribute proportionally less
  cross[, tog_safe := .tog_weight(time_on_ground_percentage)]
  result <- cross[, .(
    player_name = max(player_name),
    gms = .N,
    wt_gms_recv    = sum(wt_recv * tog_safe, na.rm = TRUE),
    wt_gms_disp    = sum(wt_disp * tog_safe, na.rm = TRUE),
    wt_gms_spoil   = sum(wt_spoil * tog_safe, na.rm = TRUE),
    wt_gms_hitout  = sum(wt_hitout * tog_safe, na.rm = TRUE),
    # Same rows in numerator and denominator (see calculate_epr_stats)
    tog_sum    = sum(time_on_ground_percentage * wt_recv, na.rm = TRUE),
    wt_gms_raw = sum(wt_recv[!is.na(time_on_ground_percentage)]),
    recv_sum    =sum(get(epv_recv_col) * tog_safe * wt_recv, na.rm = TRUE),
    disp_sum    = sum(get(epv_disp_col) * tog_safe * wt_disp, na.rm = TRUE),
    spoil_sum   = sum(get(epv_spoil_col) * tog_safe * wt_spoil, na.rm = TRUE),
    hitout_sum  = sum(get(epv_hitout_col) * tog_safe * wt_hitout, na.rm = TRUE),
    posn = data.table::last(position_group[order(utc_start_time)])
  ), by = .(round_val, player_id)]

  result[, `:=`(
    wt_gms = wt_gms_recv,
    wt_tog = round(tog_sum / pmax(wt_gms_raw, 1e-10), 1),
    epr_recv    = .bayesian_shrink(recv_sum,    wt_gms_recv,    loading, prior_games_recv,    prior_rate_recv),
    epr_disp    = .bayesian_shrink(disp_sum,    wt_gms_disp,    loading, prior_games_disp,    prior_rate_disp),
    epr_spoil   = .bayesian_shrink(spoil_sum,   wt_gms_spoil,   loading, prior_games_spoil,   prior_rate_spoil),
    epr_hitout  = .bayesian_shrink(hitout_sum,  wt_gms_hitout,  loading, prior_games_hitout,  prior_rate_hitout)
  )]

  # v4 units: see EPR_UNITS_SCALE_V4. Applied to the finished channels so the
  # shrink (which the gate chose) is untouched and only the scale moves.
  for (.ch in c("epr_recv", "epr_disp", "epr_spoil", "epr_hitout")) {
    data.table::set(result, j = .ch, value = result[[.ch]] * EPR_UNITS_SCALE_V4)
  }
  result[, epr := round(epr_recv + epr_disp + epr_spoil + epr_hitout, 2)]
  result[, c("tog_sum", "wt_gms_raw", "recv_sum", "disp_sum", "spoil_sum", "hitout_sum") := NULL]

  return(result)
}

#' Prepare final dataframe
#'
#' @param plyr_tm_df Player team database
#' @param player_game_data Player statistics dataframe (aggregated from calculate_epr_stats)
#' @param season_val Season value
#' @param round_val Round value
#' @param fixtures Optional pre-loaded fixtures data. If NULL, will load automatically.
#' @param fix_summary Optional pre-computed fixtures summary (season, round, ref_date).
#'   If NULL, computed from \code{fixtures} each call. Pass this when calling in a loop
#'   to avoid redundant summarisation.
#'
#' @return A final dataframe with player ratings
#' @keywords internal
#'
#' @importFrom dplyr filter left_join ungroup mutate select arrange
#' @importFrom utils data
.prepare_final_dataframe <- function(plyr_tm_df = NULL, player_game_data = NULL, season_val, round_val, fixtures = NULL, fix_summary = NULL) {
  if (is.null(plyr_tm_df)) {
    plyr_tm_df <- .load_player_details_with_fallback(season_val)
    season_val_details <- if ("season" %in% names(plyr_tm_df)) {
      plyr_tm_df$season[1]
    } else {
      season_val
    }
  } else {
    if ("season" %in% names(plyr_tm_df) && !season_val %in% plyr_tm_df$season) {
      season_val_details <- max(plyr_tm_df$season)
    } else {
      season_val_details <- season_val
    }
  }

  if (is.null(player_game_data)) {
    player_game_data <- load_player_game_data(season_val)
  }

  # Load fixtures if not provided (include target season_val for preseason rollover)
  if (is.null(fixtures)) {
    fix_seasons <- unique(c(get_afl_season(TRUE), as.integer(season_val)))
    fixtures <- load_fixtures(fix_seasons)
  }

  # Pre-compute fixtures summary if not provided (avoids redundant summarise in loops)
  if (is.null(fix_summary)) {
    fix_summary <- fixtures |>
      dplyr::group_by(season = .data$season, round = .data$round_number) |>
      dplyr::summarise(ref_date = lubridate::as_date(min(.data$utc_start_time)), .groups = "drop")
  }

  plyr_tm_df |>
    dplyr::filter(.data$season == season_val_details) |>
    dplyr::left_join(player_game_data, by = c("player_id")) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      round = .env$round_val,
      season = .env$season_val
    ) |>
    dplyr::left_join(fix_summary, by = c("season", "round")) |>
    dplyr::mutate(
      age = lubridate::decimal_date(lubridate::as_date(.data$ref_date)) -
        lubridate::decimal_date(lubridate::as_date(.data$date_of_birth)),
      # Collapse 7-level player_details position to the 6-level canonical
      # position_group taxonomy (docs/reference/POSITIONS.md), matching
      # player_game_data and player_game_ratings and eliminating the
      # MIDFIELDER_FORWARD mean PSR anomaly.
      position_group = dplyr::if_else(.data$position == "MIDFIELDER_FORWARD",
                                      "MEDIUM_FORWARD",
                                      .data$position)
    ) |>
    dplyr::select(
      player_id = "player_id", player_name = "player_name.x", age = "age", team = "team",
      epr = "epr", epr_recv = "epr_recv", epr_disp = "epr_disp",
      epr_spoil = "epr_spoil", epr_hitout = "epr_hitout",
      position_group = "position_group", season = "season", round = "round", gms = "gms", wt_gms = "wt_gms", wt_tog = "wt_tog",
      wt_gms_recv = "wt_gms_recv", wt_gms_disp = "wt_gms_disp",
      wt_gms_spoil = "wt_gms_spoil", wt_gms_hitout = "wt_gms_hitout",
      pred_tog = "pred_tog",
      pred_selection = "pred_selection",
      pred_cond_tog = "pred_cond_tog"
    ) |>
    dplyr::arrange(-.data$epr)
}

#' Compute PSR inline from raw data (fallback when pre-computed not available)
#'
#' Loads player_game_data and player_stats, prepares stat rating data,
#' estimates ratings for the target round, then applies PSR coefficients.
#'
#' @param season_val Season year.
#' @param round_val Round number.
#' @return A data.table with PSR columns, or NULL on failure.
#' @keywords internal
.compute_psr_inline <- function(season_val, round_val) {
  # Load raw data
  pgd <- load_player_game_data(TRUE)
  ps <- load_player_stats(TRUE)
  fixtures <- load_fixtures(TRUE)

  # Get ref_date for this round
  fix_dt <- data.table::as.data.table(fixtures)
  ref_date <- fix_dt[season == season_val & round_number == round_val,
                      min(as.Date(utc_start_time), na.rm = TRUE)]
  if (is.na(ref_date) || !is.finite(ref_date)) {
    cli::cli_warn("Cannot determine ref_date for {season_val} round {round_val}")
    return(NULL)
  }

  # Prepare stat rating data
  stat_data <- .prepare_stat_rating_data(pgd, ps)

  # Estimate ratings for this single ref_date
  skills <- estimate_player_stat_ratings(stat_data, ref_date = ref_date, compute_ci = FALSE)
  if (nrow(skills) == 0) return(NULL)

  skills[, season := season_val]
  skills[, round := round_val]

  cli::cli_inform("Inline stat ratings: {nrow(skills)} players")

  .compute_psr_from_stat_ratings(skills, psr_centre = PSR_PUBLISHED_CENTRE)
}


#' Centre each EPR channel on its position's TOG-weighted mean
#'
#' Subtracts, within every \code{(season, round, position bucket)} cell, that
#' cell's TOG-weighted mean of each channel in \code{EPR_CENTRE_CHANNELS}, then
#' rebuilds \code{epr} as the sum of the centred channels. A published rating
#' then reads "points above the average player in your position".
#'
#' Grouped by \code{(season, round)} and never across rounds: the group mean is
#' a contemporaneous cross-sectional statistic, so a rating for round r uses only
#' ratings as they stood entering round r. Centring against a full-history mean
#' would leak later rounds into earlier ones.
#'
#' Keyed on \code{position_group} (season-constant listed position) rather than
#' \code{lineup_position} (weekly role). Three reasons: the weekly taxonomy has
#' zero count variation between teams so nothing about it is estimable; ~26% of
#' players have no modal on-field role and would need a fallback, making it a
#' hybrid; and a season-constant key keeps a player's baseline stable week to
#' week. The two agree closely in practice (r = 0.985) but the key-defender
#' correction differs by ~75%, so it is a real choice.
#'
#' The 7 \code{position_group} values are collapsed to the 6 buckets of
#' \code{MATCH_LISTED_POS_MAP} via \code{.collapse_listed_position()} -- the
#' same taxonomy the match model's position features use. Do not swap in the raw
#' column: centring on 7 groups while the model differences 6 means
#' \code{med_fwd_diff} pools two groups that were separated upstream, which is
#' how it shipped on 2026-07-28.
#'
#' Rows with a missing or unmapped \code{position_group} are left untouched -- there is no
#' defensible group mean to subtract, and silently lumping them together would
#' invent one.
#'
#' @param epr_df Ratings frame with EPR channels, \code{position_group}, and a
#'   TOG weight column.
#' @param channels Channels to centre. Defaults to \code{EPR_CENTRE_CHANNELS}.
#' @param weight_col TOG weight column name.
#' @return \code{epr_df} with centred channels and a rebuilt \code{epr}.
#' @keywords internal
centre_epr_by_position <- function(epr_df,
                                   channels = EPR_CENTRE_CHANNELS,
                                   weight_col = "pred_tog") {
  dt <- data.table::as.data.table(epr_df)
  have <- intersect(channels, names(dt))

  # ABORT, never warn-and-continue, when the inputs are not what centring needs.
  # Both of these used to return quietly, and the pipeline's publish guard could
  # not catch either: with no position_group its own filter leaves zero rows to
  # check, so it passed and shipped uncentred ratings under a commit claiming
  # they were centred.
  if (!"position_group" %in% names(dt)) {
    cli::cli_abort(c(
      "Cannot position-centre EPR: no {.field position_group} column.",
      "x" = "Refusing to return uncentred ratings that callers will treat as centred."
    ))
  }
  missing_ch <- setdiff(channels, have)
  if (length(missing_ch) > 0) {
    # A partial channel set is worse than none: `epr` gets rebuilt as the sum of
    # only the channels found, silently dropping a whole rating dimension for
    # EVERY player while still looking self-consistent (mean-zero per position,
    # summing to itself). Nothing downstream could detect it.
    cli::cli_abort(c(
      "Cannot position-centre EPR: {length(missing_ch)} channel{?s} absent: {.val {missing_ch}}",
      "x" = "Rebuilding {.field epr} from a partial channel set would silently redefine it."
    ))
  }

  if (weight_col %in% names(dt)) {
    # NA weights are set to 0 (excluded), NOT left as NA. weighted.mean()'s
    # na.rm drops NA *values* but not NA *weights* -- one NA weight makes the
    # whole group's mean NA, so a single player missing pred_tog would blank an
    # entire (season, round, position) cell rather than just themselves.
    # Verified: weighted.mean(c(1,2,3), c(1,NA,1), na.rm = TRUE) is NA, and
    # pmax(NA, 0.01) is NA so the usual floor does not rescue it.
    w <- as.numeric(dt[[weight_col]])
    n_na_w <- sum(!is.finite(w))
    if (n_na_w > 0) {
      cli::cli_warn("EPR position centring: {n_na_w} row{?s} {?has/have} no {.field {weight_col}}; excluded from the position means (not poisoning them).")
    }
    w <- ifelse(is.finite(w), pmax(w, 0.01), 0)
  } else {
    # Say so. The whole point is a TOG-WEIGHTED mean; degrading to a flat
    # positional average changes every published number with no other trace.
    cli::cli_warn(c(
      "EPR position centring: {.field {weight_col}} absent -- using UNWEIGHTED position means.",
      "!" = "Published ratings will differ from a TOG-weighted centring."
    ))
    w <- rep(1, nrow(dt))
  }
  dt[, .cw := w]
  # Collapse to the shared 6-way taxonomy BEFORE grouping. `.cpg`, not
  # `position_group`, is the centring key from here down.
  dt[, .cpg := .collapse_listed_position(position_group)]

  # Two very different populations end up ungrouped, and folding them into one
  # count hides the dangerous one inside a routine one. A missing
  # position_group is pre-existing, understood, and ~18% of rows. A *mapped*
  # taxonomy that suddenly does not recognise a label means a whole position is
  # being published uncentred -- and it would show only as this number ticking
  # from 23,480 to 23,530 inside a success message nobody baselines.
  #
  # cli_alert_danger, not just the warning .collapse_listed_position() already
  # raised: R defers warnings to the end of an Rscript run and drops the text
  # entirely past getOption("nwarnings") (50), which a full-history rebuild can
  # exceed from unrelated sources. An alert prints immediately.
  n_missing  <- sum(is.na(dt$position_group))
  n_unmapped <- sum(!is.na(dt$position_group) & is.na(dt$.cpg))
  if (n_unmapped > 0) {
    cli::cli_alert_danger(
      "{n_unmapped} row{?s} carr{?ies/y} an UNMAPPED {.field position_group} and {?was/were} published UNCENTRED.")
    cli::cli_alert_danger(
      "Add the missing label to {.code MATCH_LISTED_POS_MAP} -- until then those players are not comparable to their position.")
  }
  n_ungrouped <- n_missing + n_unmapped

  # A cell where every row has zero weight falls back to the unweighted mean
  # rather than returning NaN -- better to centre a small cell imperfectly than
  # to blank it.
  .wmean_cell <- function(x, w) {
    ok <- is.finite(x)
    if (!any(ok)) return(NA_real_)
    xx <- x[ok]; ww <- w[ok]
    ww[!is.finite(ww) | ww < 0] <- 0
    if (sum(ww) <= 0) return(mean(xx))
    sum(xx * ww) / sum(ww)
  }
  # Optionally SHRINK the correction instead of applying it in full.
  #
  # Under the value/rating split the value layer has already removed the role
  # effect, so a full second correction at the rating layer over-fits thin
  # cells -- a (season, round, position) cell with three players has a "position
  # mean" that is mostly those three players' noise, and subtracting it in full
  # writes that noise into everyone's rating.
  #
  # Shrinkage factor n / (n + prior) on the cell's own WEIGHT, not its row
  # count: a cell of 20 fringe players carrying almost no TOG should be trusted
  # about as much as a cell of two regulars, and weight says that where a row
  # count does not. FALSE reproduces the full correction exactly (factor 1).
  .shrink_cell <- function(w) {
    if (!isTRUE(EPR_POSITION_SHRINK)) return(1)
    ww <- w[is.finite(w) & w > 0]
    n <- sum(ww)
    if (!is.finite(n) || n <= 0) return(0)   # no weight -> no evidence -> no adjustment
    n / (n + EPR_POSITION_SHRINK_PRIOR)
  }
  for (cc in have) {
    dt[!is.na(.cpg),
       (cc) := get(cc) - .shrink_cell(.cw) * .wmean_cell(get(cc), .cw),
       by = .(season, round, .cpg)]
  }

  # Rebuild the total from its parts so epr and its channels cannot disagree.
  #
  # rowSums(na.rm = TRUE) alone would make a row with one missing channel equal
  # the sum of the other three -- so a player with no data comes out looking
  # exactly average, which is the worst possible way to represent "unknown".
  # Keep the sum for complete rows and propagate NA for incomplete ones, so
  # consumers can still tell the two apart.
  finite_all <- Reduce(`&`, lapply(have, function(cc) is.finite(dt[[cc]])))
  dt[, epr := rowSums(as.matrix(.SD), na.rm = TRUE), .SDcols = have]
  n_incomplete <- sum(!finite_all)
  if (n_incomplete > 0) {
    dt[!finite_all, epr := NA_real_]
    cli::cli_warn(
      "EPR position centring: {n_incomplete} row{?s} {?has/have} a non-finite channel; {.field epr} set to NA rather than a partial sum.")
  }
  dt[, c(".cw", ".cpg") := NULL]

  cli::cli_alert_success(
    "Centred {length(have)} EPR channel{?s} on position means ({nrow(dt)} rows; {n_missing} with no position group, {n_unmapped} unmapped, left as-is)")
  if (is.data.frame(epr_df) && !data.table::is.data.table(epr_df)) as.data.frame(dt) else dt[]
}

#' AFL longitudinal concave age curve
#'
#' Evaluates the C1-smooth piecewise-quadratic concave age curve fitted strictly
#' leak-free within-player on 2021-2023 AFL data (\code{torp_value_p80}) and
#' validated OOS on 2024-2026:
#' \deqn{\mu_{\text{age}}(a) = -c_{\text{young}} \max(0, a_{\text{peak}} - a)^2
#'   - c_{\text{old}} \max(0, a - a_{\text{peak}})^2}
#'
#' Only differences \code{mu_age(a_now) - mu_age(a_last)} enter rating updates
#' (see \code{\link{torp_age_delta}}). Never subtract \code{mu_age(a)} inside
#' Bayesian shrinkage, which double-penalizes 35+ veterans by +1.44..+1.58 pts.
#'
#' @param age Numeric vector of player ages in years.
#' @param a_peak Peak age in years (default \code{TORP_AGE_PEAK} = 25.1).
#' @param c_young Pre-peak quadratic curvature (default \code{TORP_AGE_C_YOUNG}).
#' @param c_old Post-peak quadratic curvature (default \code{TORP_AGE_C_OLD}).
#' @return Numeric vector of curve values (\code{NA_real_} for non-finite age).
#' @keywords internal
torp_age_curve <- function(age,
                           a_peak = TORP_AGE_PEAK,
                           c_young = TORP_AGE_C_YOUNG,
                           c_old = TORP_AGE_C_OLD) {
  a <- as.numeric(age)
  out <- -c_young * pmax(0, a_peak - a)^2 - c_old * pmax(0, a - a_peak)^2
  out[!is.finite(a)] <- NA_real_
  out
}


#' Additive AFL longitudinal age-curve delta
#'
#' Computes \code{torp_age_curve(age_now) - torp_age_curve(age_last)}, returning
#' \code{0} gracefully whenever either age is missing or non-finite.
#'
#' Strictly additive: always add this delta on top of Bayesian-shrunk ratings
#' rather than detrending observations inside Bayesian shrinkage.
#'
#' @param age_now Numeric vector of target/as-of ages in years.
#' @param age_last Numeric vector of ages at the player's last match in years.
#' @inheritParams torp_age_curve
#' @return Numeric vector of additive age deltas (0 where age is missing).
#' @keywords internal
torp_age_delta <- function(age_now,
                           age_last,
                           a_peak = TORP_AGE_PEAK,
                           c_young = TORP_AGE_C_YOUNG,
                           c_old = TORP_AGE_C_OLD) {
  an <- as.numeric(age_now)
  al <- as.numeric(age_last)
  delta <- torp_age_curve(an, a_peak = a_peak, c_young = c_young, c_old = c_old) -
    torp_age_curve(al, a_peak = a_peak, c_young = c_young, c_old = c_old)
  delta[!is.finite(delta)] <- 0
  delta
}


#' Apply additive AFL longitudinal age-curve delta to ratings
#'
#' Adds \code{torp_age_delta(age_now, age_last)} to \code{rating_col} (default
#' \code{"torp"}), without mutating the input and without Bayesian double-penalty
#' on 35+ veterans. Players with missing age or missing elapsed-gap information
#' gracefully receive a \code{0} delta.
#'
#' @param ratings Data frame or data.table containing \code{player_id} and
#'   \code{rating_col} (plus \code{age} or \code{date_of_birth}, and optionally
#'   \code{days_since_last} or \code{age_last} or \code{last_match_date}).
#' @param last_dates Optional named \code{Date} vector keyed by \code{player_id}
#'   or data.frame with \code{player_id} and \code{last_match_date}.
#' @param ref_date Optional reference \code{Date} (used with \code{last_dates}
#'   or \code{date_of_birth} when \code{age}/\code{days_since_last} are not
#'   already present).
#' @inheritParams torp_age_curve
#' @param rating_col Rating column to adjust additively (default \code{"torp"}).
#' @param add_delta_col Logical; if \code{TRUE}, attach an \code{age_delta}
#'   column (default \code{FALSE}).
#' @return Copy of \code{ratings} (preserving data.frame vs data.table class)
#'   with additive age delta applied.
#' @keywords internal
apply_torp_age_delta <- function(ratings,
                                 last_dates = NULL,
                                 ref_date = NULL,
                                 a_peak = TORP_AGE_PEAK,
                                 c_young = TORP_AGE_C_YOUNG,
                                 c_old = TORP_AGE_C_OLD,
                                 rating_col = "torp",
                                 add_delta_col = FALSE) {
  was_dt <- data.table::is.data.table(ratings)
  dt <- data.table::copy(data.table::as.data.table(ratings))
  if (!nrow(dt)) return(if (was_dt) dt else as.data.frame(dt))
  if (!rating_col %in% names(dt)) {
    cli::cli_abort("{.arg ratings} is missing {.field {rating_col}}.")
  }

  n <- nrow(dt)
  ref_d <- if (!is.null(ref_date)) {
    rep(as.Date(ref_date), length.out = n)
  } else if ("ref_date" %in% names(dt)) {
    as.Date(dt$ref_date)
  } else {
    rep(as.Date(NA), n)
  }

  # Resolve age_now
  age_now <- if ("age" %in% names(dt)) {
    as.numeric(dt$age)
  } else if ("date_of_birth" %in% names(dt)) {
    as.numeric(ref_d - as.Date(dt$date_of_birth)) / 365.25
  } else {
    rep(NA_real_, n)
  }

  # Resolve age_last
  age_last <- rep(NA_real_, n)
  if ("age_last" %in% names(dt)) {
    age_last <- as.numeric(dt$age_last)
  } else if ("days_since_last" %in% names(dt)) {
    gap <- pmax(0, as.numeric(dt$days_since_last))
    age_last <- age_now - gap / 365.25
  } else {
    last_d <- rep(as.Date(NA), n)
    if (!is.null(last_dates)) {
      if (is.data.frame(last_dates)) {
        ld <- data.table::as.data.table(last_dates)
        lcol <- intersect(c("last_match_date", "last_date"), names(ld))[1L]
        if (!"player_id" %in% names(ld) || is.na(lcol)) {
          cli::cli_abort("{.arg last_dates} must contain {.field player_id} and {.field last_match_date}.")
        }
        lmap <- stats::setNames(as.Date(ld[[lcol]]), as.character(ld$player_id))
      } else {
        lmap <- as.Date(last_dates)
        names(lmap) <- names(last_dates)
      }
      last_d <- unname(lmap[match(as.character(dt$player_id), names(lmap))])
    } else if ("last_match_date" %in% names(dt)) {
      last_d <- as.Date(dt$last_match_date)
    }
    gap <- pmax(0, as.numeric(ref_d - last_d))
    age_last <- age_now - gap / 365.25
  }

  delta <- torp_age_delta(age_now, age_last,
                          a_peak = a_peak, c_young = c_young, c_old = c_old)
  data.table::set(dt, j = rating_col, value = round(as.numeric(dt[[rating_col]]) + delta, 2))
  if (isTRUE(add_delta_col)) {
    dt[, age_delta := round(delta, 4)]
  }
  if (was_dt) dt[] else as.data.frame(dt)
}


#' Calculate TORP (Total Over Replacement Predictive-value)
#'
#' Blends EPR (Expected Possession Rating) with PSR (Player Skill Rating)
#' to produce the final TORP rating. TORP = w * epr + (1 - w) * psr.
#'
#' @param epr_df Data frame with EPR ratings (must contain \code{player_id}, \code{epr}).
#' @param psr_df Data frame with PSR ratings (must contain \code{player_id}, \code{psr}).
#' @param epr_weight Weight for EPR in the blend. Default is \code{TORP_EPR_WEIGHT} (0.5).
#' @param apply_age Logical. If \code{TRUE}, applies the OOS-validated additive
#'   AFL longitudinal concave age delta (\code{\link{torp_age_delta}},
#'   \code{peak = 25.1}) on top of the blended \code{torp} rating when age and
#'   inactivity gap (\code{days_since_last}, \code{age_last}, or
#'   \code{last_dates} + \code{ref_date}) are available. Default \code{FALSE}
#'   for backwards compatibility.
#' @param last_dates Optional last-match-date lookup forwarded to
#'   \code{\link{apply_torp_age_delta}} when \code{apply_age = TRUE}.
#' @param ref_date Optional reference \code{Date} forwarded to
#'   \code{\link{apply_torp_age_delta}} when \code{apply_age = TRUE}.
#'
#' @details When both \code{epr_df} and \code{psr_df} carry \code{season} and
#'   \code{round} columns, PSR/OSR/DSR are joined per
#'   \code{(player_id, season, round)} so each historical rating row receives the
#'   PSR as it stood at that point in time. Rows with no matching PSR that are
#'   dated AFTER the newest round in the PSR history (e.g. the current round in
#'   live computation) fall back to the player's latest available PSR snapshot.
#'   Earlier unmatched rows (a player not yet rated that round, or seasons
#'   before the PSR history) are NOT back-filled, since the latest snapshot
#'   would leak later information into them; they take the prior rate. When
#'   either frame lacks season/round, the latest-per-player snapshot is used for
#'   all rows.
#'

#' @return A data frame with all EPR columns plus \code{psr} and \code{torp} (blended).
#' @export
calculate_torp <- function(epr_df, psr_df, epr_weight = TORP_EPR_WEIGHT,
                           apply_age = FALSE, last_dates = NULL, ref_date = NULL) {
  # Coerce to plain data.frame: data.table `[` has non-standard column-subset
  # semantics that silently mangle the stale-column strip / joins below.
  if (data.table::is.data.table(epr_df)) epr_df <- as.data.frame(epr_df)

  psr_cols <- intersect(c("player_id", "season", "round", "psr", "osr", "dsr"), names(psr_df))
  val_cols <- intersect(c("psr", "osr", "dsr"), psr_cols)

  # Remove pre-existing psr/osr/dsr/torp columns (and any .x/.y suffixed
  # duplicates from prior joins) to prevent column name collisions when
  # epr_df was loaded from a previous pipeline run that already blended PSR
  stale_cols <- grep("^(psr|osr|dsr|torp)(\\.|$)", names(epr_df), value = TRUE)
  if (length(stale_cols) > 0) {
    epr_df <- epr_df[, setdiff(names(epr_df), stale_cols), drop = FALSE]
  }

  # Latest PSR per player (snapshot fallback for rows with no matching
  # (player_id, season, round) — e.g. the current-round live case, or rows
  # outside the PSR history's season coverage).
  latest_psr <- psr_df |>
    dplyr::select(dplyr::all_of(psr_cols)) |>
    dplyr::arrange(player_id, season, round) |>
    dplyr::group_by(player_id) |>
    dplyr::slice_tail(n = 1) |>
    dplyr::ungroup() |>
    dplyr::select(-dplyr::any_of(c("season", "round")))

  # Historical join: when both frames carry (season, round), join PSR per
  # (player_id, season, round) so each historical rating row gets the PSR as
  # it stood at that point in time (issue #88). Fall back to the per-player
  # latest snapshot only for rows that don't match a historical PSR row.
  can_join_historical <- all(c("season", "round") %in% psr_cols) &&
    all(c("season", "round") %in% names(epr_df))

  if (can_join_historical) {
    hist_psr <- psr_df |>
      as.data.frame() |>
      dplyr::select(dplyr::all_of(psr_cols)) |>
      dplyr::distinct(player_id, season, round, .keep_all = TRUE)

    # Align join-key types (epr_df$season may be numeric, psr_df$season integer)
    join_epr <- epr_df
    join_epr$season <- as.integer(join_epr$season)
    join_epr$round <- as.integer(join_epr$round)
    hist_psr$season <- as.integer(hist_psr$season)
    hist_psr$round <- as.integer(hist_psr$round)

    result <- dplyr::left_join(join_epr, hist_psr,
                               by = c("player_id", "season", "round"))
    result$season <- epr_df$season
    result$round <- epr_df$round

    # Backfill unmatched rows with the latest snapshot -- but ONLY rows dated
    # after the newest PSR in the history (the live current round, or a round
    # not yet scored). The latest snapshot is "as of" that newest round, so
    # handing it to an earlier row would leak later information into it: a
    # player first rated in round 10 would carry his round-10+ PSR back into
    # rounds 0-9. Earlier unmatched rows stay NA and take the prior below.
    psr_key <- hist_psr$season * 1000L + hist_psr$round
    psr_newest <- suppressWarnings(max(psr_key, na.rm = TRUE))
    row_key <- result$season * 1000L + result$round
    unmatched <- is.na(result$psr) & !is.na(row_key) & row_key > psr_newest
    if (any(unmatched)) {
      fb_keys <- data.frame(player_id = result$player_id[unmatched],
                            stringsAsFactors = FALSE)
      fb <- dplyr::left_join(fb_keys, as.data.frame(latest_psr), by = "player_id")
      for (vc in val_cols) result[[vc]][unmatched] <- fb[[vc]]
    }
  } else {
    result <- dplyr::left_join(epr_df, latest_psr, by = "player_id")
  }

  # Ensure psr column exists even if join didn't add it
  if (!"psr" %in% names(result)) {
    cli::cli_warn("PSR column missing after join \u2014 defaulting all players to prior rate")
    result$psr <- PSR_PRIOR_RATE
  }
  result$psr[is.na(result$psr)] <- PSR_PRIOR_RATE
  if ("osr" %in% names(result)) result$osr[is.na(result$osr)] <- PSR_PRIOR_RATE / 2
  if ("dsr" %in% names(result)) result$dsr[is.na(result$dsr)] <- PSR_PRIOR_RATE / 2
  result$torp <- round(epr_weight * result$epr + (1 - epr_weight) * result$psr, 2)
  if (isTRUE(apply_age)) {
    result <- apply_torp_age_delta(result, last_dates = last_dates, ref_date = ref_date,
                                   rating_col = "torp")
  }
  dplyr::arrange(result, -.data$torp)
}



#' EPR Ratings (Expected Possession Rating)
#'
#' Convenience alias for \code{\link{calculate_epr}}. Returns possession-value
#' based ratings only (no PSR or TORP blend).
#'
#' @inheritParams calculate_epr
#'
#' @return A data frame with columns: \code{player_id}, \code{player_name},
#'   \code{epr}, \code{epr_recv}, \code{epr_disp}, \code{epr_spoil},
#'   \code{epr_hitout}, plus metadata columns.
#'
#' @seealso \code{\link{torp_ratings}} for the full blended rating,
#'   \code{\link{psr_ratings}} for skill ratings only.
#'
#' @examples
#' \dontrun{
#'   epr_df <- epr_ratings(2026, 1)
#' }
#'
#' @export
epr_ratings <- calculate_epr


#' PSR Ratings (Player Skill Rating)
#'
#' Computes skill-based ratings for each player-round: \code{psr} (margin-based
#' total), plus \code{osr} (offensive) and \code{dsr} (defensive) components
#' that sum to \code{psr}.
#'
#' @param season_val Season to compute PSR for. Default is current season.
#' @param round_val Round to filter to. If NULL (default), returns all rounds.
#' @param psr_coef_path Optional path to the margin PSR coefficient CSV.
#'   If NULL, uses the bundled \code{inst/extdata/psr_coefficients.csv}.
#'
#' @return A data.table with columns: \code{player_id}, \code{player_name},
#'   \code{season}, \code{round}, \code{pos_group}, \code{psr_raw},
#'   \code{psr}, \code{osr}, \code{dsr}.
#'
#' @seealso \code{\link{torp_ratings}} for the full blended rating,
#'   \code{\link{epr_ratings}} for possession-value ratings only.
#'
#' @examples
#' \dontrun{
#'   psr_df <- psr_ratings(2026, 1)
#'   psr_df <- psr_ratings(2026)      # all rounds
#' }
#'
#' @export
psr_ratings <- function(season_val = get_afl_season(type = "current"),
                        round_val = get_afl_week(type = "next"),
                        psr_coef_path = NULL) {
  skills <- load_player_stat_ratings(TRUE)
  result <- .compute_psr_from_stat_ratings(skills, psr_coef_path, psr_centre = PSR_PUBLISHED_CENTRE)
  if (is.null(result)) {
    return(data.table::data.table(
      player_id = character(), player_name = character(),
      season = integer(), round = integer(),
      pos_group = character(), psr = numeric(), osr = numeric(), dsr = numeric()
    ))
  }
  if (!is.null(season_val)) {
    result <- result[result$season == season_val, ]
  }
  if (!is.null(round_val)) {
    result <- result[result$round == round_val, ]
  }
  result[, psr_raw := NULL]
  result[order(-psr)]
}


#' TORP Ratings (Total Over Replacement Predictive-value)
#'
#' High-level convenience function that computes the full TORP rating for
#' each player: EPR (possession-value rating) + PSR (skill rating) blended
#' together. Returns \code{epr}, \code{psr}, \code{osr}, \code{dsr}, and
#' \code{torp} columns.
#'
#' @param season_val Season to calculate ratings for.
#' @param round_val Round to calculate ratings for.
#' @param injuries Optional injury data frame (from [scrape_injuries()]) used
#'   for downstream predictions. Passed through but not used in rating computation.
#' @param ... Additional arguments passed to \code{\link{calculate_epr}}.
#'
#' @return A data frame with columns: \code{player_id}, \code{player_name},
#'   \code{epr}, \code{epr_recv}, \code{epr_disp}, \code{epr_spoil},
#'   \code{epr_hitout}, \code{psr}, \code{osr}, \code{dsr}, \code{torp},
#'   plus metadata columns.
#'
#' @seealso \code{\link{epr_ratings}} for possession-value ratings only,
#'   \code{\link{psr_ratings}} for skill ratings only.
#'
#' @examples
#' \dontrun{
#'   tr <- torp_ratings(2026, 1)
#' }
#'
#' @export
torp_ratings <- function(season_val = get_afl_season(type = "current"),
                         round_val = get_afl_week(type = "next"),
                         injuries = NULL, ...) {
  # Step 1: EPR
  epr_df <- suppressMessages(calculate_epr(season_val, round_val, ...))

  # Step 2: PSR with osr/dsr decomposition
  # Try pre-computed stat ratings first (fast); fall back to inline estimation
  psr_df <- tryCatch({
    skills <- load_player_stat_ratings(TRUE)
    .compute_psr_from_stat_ratings(skills, psr_centre = PSR_PUBLISHED_CENTRE)
  }, error = function(e) {
    cli::cli_warn("Pre-computed stat ratings not available ({conditionMessage(e)}), trying inline computation...")
    tryCatch({
      .compute_psr_inline(season_val, round_val)
    }, error = function(e2) {
      cli::cli_warn("Could not compute PSR: {e2$message} -- returning EPR-only ratings (no TORP blend)")
      NULL
    })
  })

  if (is.null(psr_df)) {
    epr_df$torp <- epr_df$epr
    epr_df$psr <- PSR_PRIOR_RATE
    epr_df$has_psr <- FALSE
    return(epr_df)
  }

  # Step 3: Blend and reorder columns so torp is visible
  cli::cli_inform("TORP ratings as at {season_val} round {round_val}")
  result <- calculate_torp(epr_df, psr_df)

  # Step 4: Join current injuries (skip scrape if caller already provided them)
  if (is.null(injuries)) {
    injuries <- tryCatch(get_all_injuries(season_val, scrape = TRUE), error = function(e) {
      cli::cli_warn("Could not load injury data: {conditionMessage(e)}")
      NULL
    })
  }
  result <- match_injuries(result, injuries)

  front_cols <- c("player_id", "player_name", "age", "team", "torp", "epr", "psr",
                  "osr", "dsr", "injury", "estimated_return")
  front_cols <- intersect(front_cols, names(result))
  other_cols <- setdiff(names(result), front_cols)
  result <- result[order(-result$torp), c(front_cols, other_cols)]
  result
}


#' TORP Movers: Biggest Round-Over-Round Rating Changes
#'
#' Compares TORP ratings between two rounds and shows which players moved
#' the most. Uses pre-computed ratings from torpdata releases for speed.
#'
#' @param season_val Season year. Default is current season.
#' @param round_val The "current" round. Default is the latest round.
#' @param prev_round The "previous" round to compare against. Default is
#'   \code{round_val - 1}.
#' @param top_n Number of biggest movers to show in each direction. Default 10.
#' @param metric Column to compare. Default \code{"torp"}. Can also be
#'   \code{"epr"}, \code{"psr"}, \code{"epr_recv"}, etc.
#'
#' @return A data.table with columns: \code{player_name}, \code{team},
#'   \code{prev} (previous round value), \code{curr} (current round value),
#'   \code{change}, \code{direction} ("up" or "down").
#'
#' @export
torp_movers <- function(season_val = get_afl_season(),
                         round_val = get_afl_week(),
                         prev_round = round_val - 1L,
                         top_n = 10,
                         metric = "torp") {
  ratings <- data.table::as.data.table(load_torp_ratings())

  curr <- ratings[season == season_val & round == round_val]
  prev <- ratings[season == season_val & round == prev_round]

  if (nrow(curr) == 0) cli::cli_abort("No ratings found for {season_val} round {round_val}")
  if (nrow(prev) == 0) cli::cli_abort("No ratings found for {season_val} round {prev_round}")

  if (!metric %in% names(curr)) {
    cli::cli_abort("Column {.val {metric}} not found in ratings. Available: {paste(names(curr), collapse = ', ')}")
  }

  merged <- merge(
    prev[, .(player_id, player_name, team, prev = get(metric))],
    curr[, .(player_id, curr = get(metric))],
    by = "player_id"
  )
  merged <- merged[!is.na(prev) & !is.na(curr)]
  merged[, change := round(curr - prev, 2)]
  data.table::setorderv(merged, "change", order = -1L)

  risers <- head(merged, top_n)
  risers[, direction := "up"]
  # Exclude anyone already listed as a riser: with fewer than 2 * top_n players
  # the head and tail overlap and one row would be both up and down.
  fallers <- tail(merged[!player_id %in% risers$player_id], top_n)
  fallers[, direction := "down"]
  data.table::setorderv(fallers, "change", order = 1L)

  result <- data.table::rbindlist(list(risers, fallers))

  cli::cli_h2("{metric} movers: Round {prev_round} -> {round_val} ({season_val})")
  cli::cli_h3("Biggest risers")
  print(risers[, .(player_name, team, prev = round(prev, 2), curr = round(curr, 2), change)],
        row.names = FALSE)
  cli::cli_h3("Biggest fallers")
  print(fallers[, .(player_name, team, prev = round(prev, 2), curr = round(curr, 2), change)],
        row.names = FALSE)

  invisible(result)
}
