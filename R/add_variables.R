# Note: Model cache (.torp_model_cache) is defined in R/cache.R

#' Add Expected Points Value (EPV) Variables
#'
#' This function adds EPV-related variables to the input dataframe.
#'
#' @section What frame \code{exp_pts}/\code{delta_epv} are expressed in (torp#217):
#' Every row's \code{exp_pts} is in \strong{\code{team_id_mdl}'s frame} -- the
#' team in possession, which for a stoppage row (Centre Bounce, Ball Up Call)
#' is already whichever side ends up winning it, not whichever side's chain
#' just ended. This was found confusing twice in one session because
#' \code{chain_team_id} (a different column, marking the chain that just
#' ENDED) looks like it should answer this and does not.
#'
#' \code{team_id_mdl} already IS the frame indicator and needs no new column:
#' verified across the full 2026 season (358,646 rows, 215 matches), scoping
#' "next row" within \code{(match_id, period)} so a stoppage at the end of a
#' quarter is never compared against the unrelated bounce that opens the
#' next one -- 100% agreement, 12,238 of 12,238 usable rows (matching
#' \emph{match_id} alone without the period scope still gives 12,250 of
#' 12,267 (99.86%), and every one of those 17 "disagreements" turns out to
#' be that exact cross-quarter artifact, not a real one). Reproduces the
#' worked example that surfaced this (\code{CD_M20260140608}, \code{Ball Up
#' Call} then \code{Gather From Hitout}): \code{team_id_mdl} is Brisbane's
#' on both, \code{exp_pts} -0.532 then -0.524, i.e. one consistent frame
#' throughout, not a sign flip mid-stoppage.
#'
#' Considered and rejected: normalising every row to one declared frame
#' (e.g. always home-team). Costed at prohibitive blast radius -- 20+ raw
#' consumers of \code{delta_epv}/\code{exp_pts} across torp, torpmodels,
#' torpdata and inthegame-blog, PLUS the (still-draft) "How EPV works" post,
#' which explicitly teaches readers \code{delta_epv} is "in the kicking
#' team's frame" -- against zero benefit, since \code{team_id_mdl} already
#' answers the question this issue was about.
#'
#' @param df A dataframe containing play-by-play data.
#' @param reference_date Date used for computing game recency weights.
#'   Defaults to \code{Sys.Date()}. Set explicitly for reproducible historical analysis.
#' @param prior_shift Optional causal Bayes prior-shift calibration passed to
#'   \code{get_epv_preds()}: \code{NULL} (default, legacy bit-identical output),
#'   \code{TRUE} (computes strictly causal priors from \code{df} via
#'   \code{\link{compute_ep_causal_priors}}), a length-5 named prior vector, or
#'   a match-level table from \code{\link{compute_ep_causal_priors}}.
#' @param train_prior Named length-5 training-window class prior vector used
#'   when \code{prior_shift} is active (default \code{EP_PRIOR_SHIFT_TRAIN_DEFAULT}).
#'
#' @return A dataframe with additional EPV-related variables.
#' @export
#' @importFrom dplyr mutate case_when if_else lead lag group_by ungroup bind_cols
#' @importFrom lubridate as_date
#' @importFrom cli cli_abort
add_epv_vars <- function(df,
                         reference_date = Sys.Date(),
                         prior_shift = NULL,
                         train_prior = EP_PRIOR_SHIFT_TRAIN_DEFAULT) {
  # Input validation
  if (!is.data.frame(df)) {
    cli::cli_abort("Input 'df' must be a data frame.")
  }
  
  if (nrow(df) == 0) {
    cli::cli_abort("Input data frame cannot be empty.")
  }
  
  base_ep_preds <- get_epv_preds(df, prior_shift = prior_shift, train_prior = train_prior)

  if (nrow(base_ep_preds) != nrow(df)) {
    cli::cli_abort("EP prediction count mismatch: expected {nrow(df)}, got {nrow(base_ep_preds)}")
  }

  pbp_final <- dplyr::bind_cols(df, base_ep_preds)

  pbp_final <- pbp_final |>
    dplyr::group_by(.data$match_id, .data$period) |>
    dplyr::mutate(
      exp_pts = round(dplyr::case_when(
        .data$description == "Centre Bounce" ~ 0,
        TRUE ~ -6 * .data$opp_goal - .data$opp_behind + .data$behind + 6 * .data$goal
      ), 5),
      exp_pts = dplyr::if_else(.data$description == "Out On Full After Kick", -dplyr::lead(.data$exp_pts, default = 0), .data$exp_pts),
      kick_points = dplyr::case_when(
        (.data$shot_at_goal == TRUE & .data$disposal == "clanger") ~ 0,
        TRUE ~ .data$points_shot
      ),
      player_name = paste(.data$player_name_given_name, .data$player_name_surname),
      pos_team = dplyr::case_when(
        !is.na(.data$points_shot) ~ 1,
        dplyr::lead(.data$team_id_mdl) == .data$team_id_mdl ~ 1,
        is.na(dplyr::lead(.data$team_id_mdl)) ~ 1,
        TRUE ~ -1
      ),
      team_change = dplyr::case_when(
        dplyr::lead(.data$team_id_mdl) == .data$team_id_mdl ~ 1,
        is.na(dplyr::lead(.data$team_id_mdl)) ~ 1,
        TRUE ~ -1
      ),
      lead_points = dplyr::if_else(is.na(.data$points_shot), dplyr::lead(.data$exp_pts, default = 0), (.data$points_shot - dplyr::lead(.data$exp_pts, default = 0))),
      lead_player = dplyr::if_else(!is.na(.data$points_shot) | .data$lead_desc == "Out of Bounds" | .data$description == "Out On Full After Kick",
        .data$player_name, dplyr::lead(.data$player_name)
      ),
      lead_player_id = dplyr::if_else(!is.na(.data$points_shot) | .data$lead_desc == "Out of Bounds" | .data$description == "Out On Full After Kick",
        .data$player_id, dplyr::lead(.data$player_id)
      ),
      lead_team = dplyr::if_else(is.na(.data$points_shot), dplyr::lead(.data$team), .data$team),
      xpoints_diff = .data$points_diff + .data$exp_pts,
      # last row of each (match, period) falls back to the realised points_diff
      delta_epv = dplyr::lead(.data$xpoints_diff, default = dplyr::last(.data$points_diff)) * .data$team_change - .data$xpoints_diff,
      weight_gm = exp(as.numeric(-(lubridate::as_date(reference_date) - lubridate::as_date(.data$utc_start_time))) / EPV_WEIGHT_DECAY_DAYS),
      round_week = sprintf("%02d", .data$round_number)
    ) |>
    dplyr::ungroup()

  # Sanity checks on derived columns
  if (any(!pbp_final$pos_team %in% c(-1L, 1L), na.rm = TRUE)) {
    cli::cli_warn("Unexpected pos_team values detected (expected -1 or 1)")
  }
  if (any(!pbp_final$team_change %in% c(-1L, 1L), na.rm = TRUE)) {
    cli::cli_warn("Unexpected team_change values detected (expected -1 or 1)")
  }
  n_na_weight <- sum(is.na(pbp_final$weight_gm))
  if (n_na_weight > 0) {
    cli::cli_warn("{n_na_weight} row{?s} with NA weight_gm (missing utc_start_time)")
  }

  return(pbp_final)
}

#' Add Win Probability Variables
#'
#' Adds win probability (WP) and win probability added (WPA) variables using
#' either the legacy XGBoost WP model (default, \code{wp_model = NULL}) or a
#' structural home-frame WP model from \code{\link{train_wp_structural}}.
#'
#' @param df A dataframe containing play-by-play data.
#' @param wp_model Optional \code{torp_wp_structural} object returned by
#'   \code{\link{train_wp_structural}}, or the string \code{"structural"} to
#'   load the published \code{wp_structural} model from \code{torpmodels}. When
#'   \code{NULL} (default), loads the default \code{"wp"} model via
#'   \code{load_model_with_fallback("wp")} (using \code{get_wp_preds(df)} for
#'   legacy XGBoost, or auto-dispatching to structural WP if \code{"wp"} is a
#'   \code{torp_wp_structural} object).
#' @param threat_mode How live ball threat enters when \code{wp_model} is a
#'   \code{torp_wp_structural} model: \code{"epv_shift"} (default),
#'   \code{"exact5"}, or \code{"board_only"}. Ignored for legacy XGBoost WP.
#' @param add_neutral Logical, default \code{FALSE}. When \code{TRUE} and using
#'   a \code{torp_wp_structural} model, also adds team-agnostic
#'   \code{wp_neutral} and exact-conserving \code{wpa_neutral} (evaluated at
#'   \code{pred_margin = 0}). Warns and skips when used with legacy XGBoost WP.
#' @param anchor_result Logical, default \code{TRUE}. When \code{TRUE} and
#'   \code{label_wp} is present and non-missing on the final row of a match,
#'   anchors that row's \code{wp_next} (and \code{wpn_next} when
#'   \code{add_neutral = TRUE}) to the realised match outcome (\code{1},
#'   \code{0}, or \code{0.5} in \code{team_id_mdl}'s frame) so match-ending /
#'   after-the-siren kicks receive their true closing WPA instead of \code{0}.
#'   Partial or live frames without \code{label_wp} fall back to \code{last(wp)}.
#'
#' @return A dataframe with additional win probability-related variables.
#' @export
#' @importFrom dplyr mutate case_when lead group_by ungroup bind_cols arrange
#' @importFrom cli cli_abort cli_warn
add_wp_vars <- function(df,
                        wp_model = NULL,
                        threat_mode = c("epv_shift", "exact5", "board_only"),
                        add_neutral = FALSE,
                        anchor_result = TRUE) {
  if (!is.data.frame(df)) {
    cli::cli_abort("Input 'df' must be a data frame.")
  }

  if (nrow(df) == 0) {
    cli::cli_abort("Input data frame cannot be empty.")
  }

  if (identical(wp_model, "structural")) {
    wp_model <- load_model_with_fallback("wp_structural")
  } else if (is.null(wp_model)) {
    loaded_wp <- tryCatch(load_model_with_fallback("wp"), error = function(e) NULL)
    if (inherits(loaded_wp, "torp_wp_structural")) {
      wp_model <- loaded_wp
    }
  }

  use_structural <- inherits(wp_model, "torp_wp_structural")
  if (!is.null(wp_model) && !use_structural) {
    cli::cli_abort("{.arg wp_model} must be NULL, {.val structural}, or a {.cls torp_wp_structural} object.")
  }

  pbp_final <- df
  if (use_structural) {
    threat_mode <- match.arg(threat_mode)
    has_pm <- "pred_margin" %in% names(pbp_final)
    if (!has_pm) {
      cli::cli_warn("{.val pred_margin} not found in {.arg df}; scoring structural WP with {.code team_agnostic = TRUE}.")
    }
    pbp_final$wp <- predict_wp_structural(
      wp_model, pbp_final, threat_mode = threat_mode, team_agnostic = !has_pm
    )
    if (isTRUE(add_neutral)) {
      pbp_final$wp_neutral <- predict_wp_structural(
        wp_model, pbp_final, threat_mode = threat_mode, team_agnostic = TRUE
      )
    }
  } else {
    if (isTRUE(add_neutral)) {
      cli::cli_warn("{.code add_neutral = TRUE} requires a {.cls torp_wp_structural} model; skipping {.val wp_neutral}/{.val wpa_neutral} for legacy WP.")
    }
    wp_preds <- get_wp_preds(df)
    colnames(wp_preds) <- "wp"

    if (nrow(wp_preds) != nrow(df)) {
      cli::cli_abort("Prediction count mismatch: expected {nrow(df)}, got {nrow(wp_preds)}")
    }
    if ("wp" %in% names(pbp_final)) pbp_final$wp <- NULL
    pbp_final <- dplyr::bind_cols(pbp_final, wp_preds)
  }

  has_order <- "display_order" %in% names(pbp_final)
  has_label_wp <- isTRUE(anchor_result) && "label_wp" %in% names(pbp_final)
  pbp_final <- pbp_final |>
    dplyr::group_by(.data$match_id) |>
    dplyr::arrange(
      .data$period, .data$period_seconds,
      if (has_order) .data$display_order else dplyr::row_number()
    ) |>
    dplyr::mutate(
      wp = if (use_structural) {
        pmax(0.001, pmin(0.999, .data$wp))
      } else {
        round(pmax(0.001, pmin(0.999, .data$wp)), 5)
      },

      # Anchor the final row of each completed match to its realised outcome
      # (label_wp in team_id_mdl's frame) when present; otherwise fall back to
      # last(wp) for partial/live frames so its wpa is 0 by construction.
      wp_next = dplyr::lead(.data$wp),
      wp_next = dplyr::if_else(
        is.na(.data$wp_next),
        if (has_label_wp && !is.na(dplyr::last(.data$label_wp))) {
          as.numeric(dplyr::last(.data$label_wp))
        } else {
          dplyr::last(.data$wp)
        },
        .data$wp_next
      ),
      team_id_next = dplyr::lead(.data$team_id_mdl, default = dplyr::last(.data$team_id_mdl)),

      wpa = {
        raw_wpa <- dplyr::case_when(
          .data$team_id_next == .data$team_id_mdl ~ .data$wp_next - .data$wp,
          .data$team_id_next != .data$team_id_mdl ~ (1 - .data$wp_next) - .data$wp,
          TRUE ~ 0
        )
        if (use_structural) raw_wpa else round(raw_wpa, 5)
      },

      wp_category = dplyr::case_when(
        .data$wp >= 0.8 ~ "very_likely",
        .data$wp >= 0.6 ~ "likely",
        .data$wp >= 0.4 ~ "toss_up",
        .data$wp >= 0.2 ~ "unlikely",
        TRUE ~ "very_unlikely"
      ),

      high_leverage = abs(.data$wpa) >= 0.05 |
                     (.data$wp >= 0.2 & .data$wp <= 0.8)
    )

  if (use_structural && isTRUE(add_neutral)) {
    pbp_final <- pbp_final |>
      dplyr::mutate(
        wp_neutral = pmax(0.001, pmin(0.999, .data$wp_neutral)),
        wpn_next = dplyr::lead(.data$wp_neutral),
        wpn_next = dplyr::if_else(
          is.na(.data$wpn_next),
          if (has_label_wp && !is.na(dplyr::last(.data$label_wp))) {
            as.numeric(dplyr::last(.data$label_wp))
          } else {
            dplyr::last(.data$wp_neutral)
          },
          .data$wpn_next
        ),
        wpa_neutral = dplyr::case_when(
          .data$team_id_next == .data$team_id_mdl ~ .data$wpn_next - .data$wp_neutral,
          .data$team_id_next != .data$team_id_mdl ~ (1 - .data$wpn_next) - .data$wp_neutral,
          TRUE ~ 0
        ),
        wpn_next = NULL
      )
  }

  pbp_final <- pbp_final |>
    dplyr::mutate(
      wp_next = NULL,
      team_id_next = NULL
    ) |>
    dplyr::ungroup()

  return(pbp_final)
}

#' Add Shot Variables
#'
#' This function adds dual-track shot expected-score variables to the input
#' dataframe.
#'
#' By default (`model = "v2"`), uses the published Dual-Track Shot Model v2
#' (`shot_v2` in `torpmodels`, falling back seamlessly to legacy `shot_ocat_mdl`
#' if `shot_v2` is unavailable):
#' - **Track B (Full-Info Causal Kicker-Aware):** `clanger_prob`, `behind_prob`,
#'   `goal_prob`, `on_target_prob`, `xscore` (plus `kicker_skill_goal`,
#'   `kicker_skill_sd`, `player_n_shots_prior`).
#' - **Track A (Kicker-Agnostic "Shot Quality", when `include_geo = TRUE`):**
#'   `clanger_prob_geo`, `behind_prob_geo`, `goal_prob_geo`, `xscore_geo`
#'   (100% player-invariant — use `GOAE = pts - xscore_geo` for player/club
#'   finishing skill).
#'
#' @param df A dataframe containing play-by-play data.
#' @param include_geo Logical; if `TRUE` (default), also append player-blind
#'   Track A geometry/context predictions (`*_geo`).
#' @param model Character; `"v2"` (default, Dual-Track Shot Model v2 with
#'   graceful fallback to legacy `"shot"`) or `"legacy"` (`shot_ocat_mdl` GAM).
#' @param chains Optional raw chains data frame passed to
#'   [prepare_shot_v2_features()] when `model = "v2"`.
#' @param weather Optional match weather data frame passed to
#'   [prepare_shot_v2_features()] when `model = "v2"`.
#' @param player_details Optional player details data frame passed to
#'   [prepare_shot_v2_features()] when `model = "v2"`.
#' @param causal_history Optional prior-shots data frame passed to
#'   [predict_shot_model_v2()] for multi-round sequential causal updating.
#'
#' @return A dataframe with additional shot-related variables.
#' @export
#' @importFrom dplyr mutate bind_cols
#' @importFrom cli cli_abort
add_shot_vars <- function(df,
                          include_geo = TRUE,
                          model = c("v2", "legacy"),
                          chains = NULL,
                          weather = NULL,
                          player_details = NULL,
                          causal_history = NULL) {
  # Input validation
  if (!is.data.frame(df)) {
    cli::cli_abort("Input 'df' must be a data frame.")
  }

  if (nrow(df) == 0) {
    cli::cli_abort("Input data frame cannot be empty.")
  }

  model <- match.arg(model)

  if (identical(model, "v2")) {
    mdl_v2 <- tryCatch(load_model_with_fallback("shot_v2"), error = function(e) NULL)
    if (inherits(mdl_v2, "torp_shot_model_v2")) {
      feats <- prepare_shot_v2_features(
        df, chains = chains, weather = weather,
        player_details = player_details, shots_only = FALSE
      )
      if (!is.null(causal_history) && "shot_row" %in% names(df)) {
        shot_idx <- which(!is.na(df$shot_row) & df$shot_row == 1)
        non_idx  <- setdiff(seq_len(nrow(df)), shot_idx)
        pr <- data.table::data.table(
          clanger_prob_geo = numeric(nrow(df)), behind_prob_geo = numeric(nrow(df)),
          goal_prob_geo = numeric(nrow(df)), xscore_geo = numeric(nrow(df)),
          clanger_prob_full = numeric(nrow(df)), behind_prob_full = numeric(nrow(df)),
          goal_prob_full = numeric(nrow(df)), xscore_full = numeric(nrow(df)),
          kicker_skill_goal = numeric(nrow(df)), kicker_skill_sd = numeric(nrow(df)),
          player_n_shots_prior = numeric(nrow(df))
        )
        if (length(shot_idx) > 0L) {
          pr_s <- predict_shot_model_v2(mdl_v2, feats[shot_idx], causal_history = causal_history)
          for (nm in names(pr)) pr[[nm]][shot_idx] <- pr_s[[nm]]
        }
        if (length(non_idx) > 0L) {
          pr_n <- predict_shot_model_v2(mdl_v2, feats[non_idx], causal_history = NULL)
          for (nm in names(pr)) pr[[nm]][non_idx] <- pr_n[[nm]]
        }
      } else {
        pr <- predict_shot_model_v2(mdl_v2, feats, causal_history = causal_history)
      }
      out_cols <- data.frame(
        clanger_prob         = pr$clanger_prob_full,
        behind_prob          = pr$behind_prob_full,
        goal_prob            = pr$goal_prob_full,
        on_target_prob       = pr$goal_prob_full + pr$behind_prob_full,
        xscore               = pr$xscore_full,
        kicker_skill_goal    = pr$kicker_skill_goal,
        kicker_skill_sd      = pr$kicker_skill_sd,
        player_n_shots_prior = pr$player_n_shots_prior
      )
      if (isTRUE(include_geo)) {
        out_cols$clanger_prob_geo <- pr$clanger_prob_geo
        out_cols$behind_prob_geo  <- pr$behind_prob_geo
        out_cols$goal_prob_geo    <- pr$goal_prob_geo
        out_cols$xscore_geo       <- pr$xscore_geo
      }
      # Drop any pre-existing shot prediction columns safely across data.frame/tibble/data.table
      df_clean <- dplyr::select(df, -dplyr::any_of(names(out_cols)))
      pbp_final <- dplyr::bind_cols(df_clean, out_cols) |> dplyr::ungroup()
      return(pbp_final)
    }
  }

  ocat_shot_result_preds <- as.data.frame(get_shot_result_preds(df, exclude_player = FALSE))
  colnames(ocat_shot_result_preds) <- c("clanger_prob", "behind_prob", "goal_prob")

  pbp_final <- dplyr::bind_cols(df, ocat_shot_result_preds) |>
    dplyr::mutate(
      on_target_prob = .data$goal_prob + .data$behind_prob,
      xscore = .data$goal_prob * 6 + .data$behind_prob
    )

  if (isTRUE(include_geo)) {
    geo_preds <- as.data.frame(get_shot_result_preds(df, exclude_player = TRUE))
    colnames(geo_preds) <- c("clanger_prob_geo", "behind_prob_geo", "goal_prob_geo")
    pbp_final <- dplyr::bind_cols(pbp_final, geo_preds) |>
      dplyr::mutate(
        xscore_geo = .data$goal_prob_geo * 6 + .data$behind_prob_geo
      )
  }

  pbp_final <- pbp_final |>
    dplyr::ungroup()

  return(pbp_final)
}

#' Get Expected Points Value Predictions
#'
#' This function generates EPV predictions for the input data.
#'
#' @param df A dataframe containing play-by-play data.
#' @param prior_shift Optional causal Bayes prior-shift calibration: \code{NULL}
#'   (default, identity), \code{TRUE} (derive strictly causal priors from
#'   \code{df} via [compute_ep_causal_priors()]), a length-5 named vector, or a
#'   match-level table from [compute_ep_causal_priors()].
#' @param train_prior Named length-5 training-window class prior vector used
#'   when \code{prior_shift} is active.
#'
#' @return A dataframe with EPV predictions.
#' @keywords internal
#' @importFrom stats predict model.matrix
#' @importFrom utils data
get_epv_preds <- function(df,
                          prior_shift = NULL,
                          train_prior = EP_PRIOR_SHIFT_TRAIN_DEFAULT) {
  ep_model <- load_model_with_fallback("ep")

  # Log prediction event
  input_hash <- paste0("ep_", nrow(df), "_", ncol(df))
  log_prediction_event("ep_model", input_hash, nrow(df))

  tryCatch({
    # Detect model type and use appropriate prediction method
    model_data <- df |> select_epv_model_vars()

    if (inherits(ep_model, "xgb.Booster")) {
      # XGBoost model - use xgboost::predict
      if (!requireNamespace("xgboost", quietly = TRUE)) {
        cli::cli_abort("xgboost package required but not available")
      }
      model_matrix <- stats::model.matrix(~ . + 0, data = model_data)
      preds_raw <- predict(ep_model, model_matrix)
    } else {
      # GAM or other model types - use stats::predict with original data frame
      preds_raw <- stats::predict(ep_model, newdata = model_data)
    }

    # Convert to proper format
    # xgboost 3.x returns a matrix directly; older versions return a flat vector
    if (is.matrix(preds_raw)) {
      preds <- as.data.frame(preds_raw)
    } else {
      if (length(preds_raw) != 5L * nrow(df)) {
        cli::cli_abort("EP model returned {length(preds_raw)} values for {nrow(df)} rows (expected 5 per row)")
      }
      preds <- as.data.frame(matrix(preds_raw, ncol = 5, byrow = TRUE))
    }
    colnames(preds) <- c("opp_goal", "opp_behind", "behind", "goal", "no_score")

    # Optional strictly causal Bayes prior-shift calibration (R/ep_prior_shift.R)
    if (!is.null(prior_shift) && !isFALSE(prior_shift)) {
      cp <- if (isTRUE(prior_shift)) {
        compute_ep_causal_priors(df, train_prior = train_prior)
      } else {
        prior_shift
      }
      mids <- if ("match_id" %in% names(df)) df$match_id else NULL
      preds <- apply_ep_prior_shift(
        preds,
        causal_priors = cp,
        train_prior   = train_prior,
        match_ids     = mids
      )
    }

    # Log successful prediction. The summary is only built when debug logging
    # is on, so production runs skip the full-frame rowSums.
    if (.should_log("DEBUG")) {
      pred_totals <- rowSums(preds)
      pred_summary <- list(
        min = min(pred_totals),
        max = max(pred_totals),
        mean = mean(pred_totals)
      )
      log_prediction_event("ep_model", input_hash, nrow(df), pred_summary)
    }

    return(preds)

  }, error = function(e) {
    cli::cli_abort("EP model prediction failed: {e$message}")
  })
}

#' Get Win Probability Predictions
#'
#' This function generates win probability predictions for the input data.
#' Applies the WP recalibration sidecar (`wp_calibration`) immediately after
#' the raw model prediction, so every caller of this function -- not just
#' [add_wp_vars()] -- serves calibrated WP: `add_wp_vars()`'s downstream
#' `wp`/`wpa`, `create_wp_credit()`, `player_credit.R`,
#' `player_game_ratings.R`, released parquets. If the sidecar is unavailable
#' (old deployment, not yet published, network down),
#' [load_model_with_fallback()] returns `NULL` and this degrades to the
#' identity function -- never an error.
#'
#' Form dispatch (FABLE-RECAL-PLAN.md Section 7): the sidecar's `$form` field
#' selects the calibration formula. Missing `$form` or `"global_v1"` --
#' the legacy 2-param Platt-on-logit, `plogis(a + b * qlogis(p))`.
#' `"leverage_interaction_v1"` (Section 7 Path B, current as of 2026-07-21) --
#' `plogis(a + (b + c*w) * qlogis(p))`, where `w` is the continuous leverage
#' weight `pmax(0, 1 - minutes_remaining/ramp_mins) * pmax(0, 1 -
#' abs(points_diff)/margin_cap)`, `minutes_remaining = est_match_remaining /
#' 60` (`est_match_remaining` is a `WP_MODEL_FEATURES` column, the same
#' match-time-remaining variable the WP model itself trains on;
#' `ramp_mins`/`margin_cap` come from the sidecar, defaulting to 20/18 if
#' absent). Any OTHER `$form` value aborts loudly -- an applier that can't
#' interpret a sidecar's schema must fail the load, never silently serve
#' uncalibrated or misapplied WP. Within a recognized form, missing/
#' non-finite numeric fields (`a`/`b`/`c`/etc.) still degrade gracefully to
#' identity (transient corruption, not a schema mismatch).
#'
#' @param df A dataframe containing play-by-play data.
#'
#' @return A dataframe with win probability predictions.
#' @keywords internal
#' @importFrom stats predict model.matrix qlogis plogis
#' @importFrom utils data
get_wp_preds <- function(df) {
  wp_model <- load_model_with_fallback("wp")

  if (inherits(wp_model, "torp_wp_structural")) {
    has_pm <- "pred_margin" %in% names(df)
    if (!has_pm) {
      cli::cli_warn("{.val pred_margin} not found in {.arg df}; scoring structural WP with {.code team_agnostic = TRUE}.")
    }
    preds_raw <- predict_wp_structural(
      wp_model, df, threat_mode = "epv_shift", team_agnostic = !has_pm
    )
    return(data.frame(wp = preds_raw))
  }

  if (inherits(wp_model, "xgb.Booster") && !requireNamespace("xgboost", quietly = TRUE)) {
    cli::cli_abort("xgboost package required but not available")
  }

  model_data <- df |> select_wp_model_vars()
  model_matrix <- stats::model.matrix(~ . + 0, data = model_data)
  preds_raw <- stats::predict(wp_model, model_matrix)

  # xgboost 3.x may return a matrix; flatten to vector for binary prediction
  if (is.matrix(preds_raw)) {
    preds_raw <- as.vector(preds_raw)
  }

  # Platt-on-logit recalibration, identity fallback when the sidecar is
  # absent (load_model_with_fallback() has already warn-once'd in that
  # case). Form dispatch per FABLE-RECAL-PLAN.md Section 7 -- see roxygen above.
  calib <- load_model_with_fallback("wp_calibration")
  if (!is.null(calib)) {
    form <- calib$form
    calib_a <- calib$a
    calib_b <- calib$b
    calib_a_ok <- is.numeric(calib_a) && length(calib_a) == 1 && is.finite(calib_a)
    calib_b_ok <- is.numeric(calib_b) && length(calib_b) == 1 && is.finite(calib_b)

    if (is.null(form) || identical(form, "global_v1")) {
      if (calib_a_ok && calib_b_ok) {
        preds_raw <- stats::plogis(calib_a + calib_b * stats::qlogis(preds_raw))
      }
    } else if (identical(form, "leverage_interaction_v1")) {
      if (calib_a_ok && calib_b_ok) {
        calib_c <- calib$c
        if (!is.numeric(calib_c) || length(calib_c) != 1 || !is.finite(calib_c)) calib_c <- 0
        ramp_mins <- calib$ramp_mins
        if (is.null(ramp_mins) || length(ramp_mins) != 1 || !is.finite(ramp_mins)) ramp_mins <- 20
        margin_cap <- calib$margin_cap
        if (is.null(margin_cap) || length(margin_cap) != 1 || !is.finite(margin_cap)) margin_cap <- 18

        # w per row: needs est_match_remaining + points_diff on df (both are
        # WP_MODEL_FEATURES, so guaranteed present whenever model_matrix
        # above succeeded) -- missing columns fall back to w = 0 (global
        # arm), same defensive style as the retired q4close_interaction cell
        # flag.
        w <- rep(0, length(preds_raw))
        if (all(c("est_match_remaining", "points_diff") %in% names(df))) {
          minutes_remaining <- df$est_match_remaining / 60
          w <- pmax(0, 1 - minutes_remaining / ramp_mins) * pmax(0, 1 - abs(df$points_diff) / margin_cap)
          w[is.na(w)] <- 0
        }

        preds_raw <- stats::plogis(calib_a + (calib_b + calib_c * w) * stats::qlogis(preds_raw))
      }
    } else {
      cli::cli_abort(c(
        "wp_calibration sidecar has an unrecognized form: {.val {form}}",
        "i" = "Known forms: missing/\"global_v1\" (legacy a + b*qlogis(p)) and \"leverage_interaction_v1\" (FABLE-RECAL-PLAN.md Section 7 Path B). Refusing to silently serve uncalibrated or misapplied WP -- update torp's applier (get_wp_preds()) or check the published sidecar."
      ))
    }
  }

  preds <- data.frame(wp = preds_raw)

  return(preds)
}

#' Get Shot Result Predictions
#'
#' This function generates shot result predictions for the input data.
#'
#' @param df A dataframe containing play-by-play data.
#' @param exclude_player Logical; if `TRUE`, zero out the `s(player_id_shot)`
#'   random effect in `mgcv` GAM/BAM models to produce player-blind geometry-only
#'   shot probabilities. Note that `discrete = FALSE` is required for `bam`
#'   models because `mgcv::predict.bam(..., discrete = TRUE)` silently ignores
#'   `exclude`.
#'
#' @return A dataframe or matrix with 3-class shot result predictions
#'   (`clanger`, `behind`, `goal`).
#' @keywords internal
#' @importFrom stats predict
#' @importFrom utils data
get_shot_result_preds <- function(df, exclude_player = FALSE) {
  shot_ocat_mdl <- load_model_with_fallback("shot")

  # mgcv must be attached (not just loaded) for GAM/BAM predict() -- its
  # internal Xbd C function is only available on the search path when attached.
  # Attachment is done once in .onLoad(); this guard handles edge cases where
  # the package is loaded outside the normal path.
  if (inherits(shot_ocat_mdl, c("gam", "bam")) && !"mgcv" %in% .packages()) {
    if (!requireNamespace("mgcv", quietly = TRUE)) {
      cli::cli_abort("mgcv package required for shot model predictions but not available")
    }
    attachNamespace("mgcv")
  }

  if (isTRUE(exclude_player) && inherits(shot_ocat_mdl, c("gam", "bam"))) {
    # predict.bam(discrete = TRUE) silently ignores `exclude`; force discrete = FALSE
    # so s(player_id_shot) is genuinely zeroed out for player-blind xscore_geo.
    smooth_labels <- vapply(shot_ocat_mdl$smooth, function(s) s$label, character(1))
    if ("s(player_id_shot)" %in% smooth_labels) {
      return(stats::predict(
        shot_ocat_mdl, df, type = "response",
        discrete = FALSE, exclude = "s(player_id_shot)"
      ))
    }
  }

  preds <- stats::predict(shot_ocat_mdl, df, type = "response")
  return(preds)
}

#' Load Model from torpmodels
#'
#' Loads a model from the torpmodels package with in-memory caching.
#' Install torpmodels via `devtools::install_github("peteowen1/torpmodels")`.
#'
#' `"wp_calibration"` is the one exception to the usual abort-on-failure
#' contract: it's an optional sidecar (torpverse/docs/plans/FABLE-RECAL-PLAN.md D3/D4), so a
#' 404/absence/network failure degrades to a `cli_warn()` and `NULL` --
#' never an error. Unlike a successful load, a failed load is deliberately
#' NOT written to the model cache slot, so the next call retries the real
#' load instead of a one-off transient failure permanently downgrading the
#' rest of the session to uncalibrated WP; the warning itself is still
#' deduped to once per session via a separate cache key so retries don't
#' spam the log. Every other model name keeps the hard-abort contract.
#'
#' @param model_name Short model name: "ep", "wp", "wp_calibration", "shot",
#'   "match_gams", or "xgb_win"
#' @return The loaded model object, or `NULL` for `"wp_calibration"` when
#'   unavailable.
#' @keywords internal
load_model_with_fallback <- function(model_name) {
  # Check cache first
  if (exists(model_name, envir = .torp_model_cache)) {
    return(get(model_name, envir = .torp_model_cache))
  }

  valid_models <- c("ep", "wp", "wp_calibration", "wp_structural",
                    "shot", "shot_v2", "shot_v2_kicker_ratings",
                    "xgb_win", "match_gams", "shot_player_df")
  if (!model_name %in% valid_models) {
    cli::cli_abort("Unknown model name: {model_name}. Must be one of: {paste(valid_models, collapse = ', ')}")
  }

  is_optional_calibration <- identical(model_name, "wp_calibration")

  # Warn-once dedup lives on its own key, separate from the model cache slot
  # itself -- a failed load must NEVER populate `model_name`'s cache slot
  # (see below), so gating the warning on that slot would silently
  # reintroduce the "one transient failure permanently serves uncalibrated
  # WP" bug it's meant to avoid. Deliberately NOT dot-prefixed: ls()
  # (used by clear_model_cache()/get_model_cache_info()) defaults to
  # all.names = FALSE and would silently skip a dot-prefixed key, leaking
  # warn-once state across a clear_model_cache() call.
  warned_key <- paste0(model_name, "__warned")
  warn_once <- function(msg) {
    if (!exists(warned_key, envir = .torp_model_cache)) {
      cli::cli_warn(msg)
      assign(warned_key, TRUE, envir = .torp_model_cache)
    }
  }

  if (!requireNamespace("torpmodels", quietly = TRUE)) {
    if (is_optional_calibration) {
      warn_once("torpmodels package not available -- serving uncalibrated WP (wp_calibration unavailable)")
      return(NULL)
    }
    cli::cli_abort(c(
      "torpmodels package is required but not installed.",
      "i" = 'Install with: devtools::install_github("peteowen1/torpmodels")'
    ))
  }

  model <- tryCatch(
    torpmodels::load_torp_model(model_name, verbose = FALSE),
    error = function(e) {
      if (is_optional_calibration) {
        warn_once(c(
          "wp_calibration unavailable -- serving uncalibrated WP",
          "x" = e$message
        ))
        return(NULL)
      }
      cli::cli_abort(c(
        "Failed to load {model_name} model from torpmodels.",
        "x" = e$message,
        "i" = "Try: torpmodels::clear_model_cache(); then retry."
      ))
    }
  )

  # Only cache a successful load. A failed optional-calibration load returns
  # NULL here without ever being written to `model_name`'s cache slot, so
  # the NEXT get_wp_preds() call retries the real load instead of a single
  # transient network blip permanently downgrading the whole session to
  # uncalibrated WP.
  if (!is.null(model)) {
    assign(model_name, model, envir = .torp_model_cache)
  }
  model
}
