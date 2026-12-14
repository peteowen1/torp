# Player Stat Rating Estimation
# ==============================
# Bayesian conjugate prior estimation of per-stat player ratings,
# with exponential time decay and position-specific priors.
#
# Rate stats use Gamma-Poisson conjugate model (counts per game).
# Efficiency stats use Beta-Binomial conjugate model (proportions).
#
# Data prep is in player_skills_data.R; profiles in player_skills_profile.R.

# ============================================================================
# Shared helpers (used by both the single-date and the batch estimator)
# ============================================================================

#' An independent data.table copy of the input, copied exactly once
#'
#' \code{as.data.table()} on a table that is already a data.table still deep
#' copies it, so \code{copy(as.data.table(x))} copied twice. A data.frame input
#' is converted into a fresh table by \code{as.data.table()} itself.
#' @param x A data.frame or data.table.
#' @return A data.table that is safe to modify by reference.
#' @keywords internal
#' @noRd
.fresh_data_table <- function(x) {
  if (data.table::is.data.table(x)) data.table::copy(x) else data.table::as.data.table(x)
}

#' Resolve the decay rate and prior strength for a rate stat
#'
#' Precedence: \code{params$stat_params} > \code{params$category_params} >
#' the global \code{lambda_rate} / \code{prior_games}.
#' @param params Hyperparameter list from \code{default_stat_rating_params()}.
#' @param stat_name,category Stat name and its category.
#' @return list(lambda, prior).
#' @keywords internal
#' @noRd
.stat_rate_params <- function(params, stat_name, category) {
  stat_params <- params$stat_params
  cat_params <- params$category_params
  if (!is.null(stat_params) && stat_name %in% names(stat_params)) {
    sp <- stat_params[[stat_name]]
    return(list(lambda = sp$lambda, prior = sp$prior_strength))
  }
  if (!is.null(cat_params) && category %in% names(cat_params)) {
    cp <- cat_params[[category]]
    return(list(lambda = cp$lambda, prior = cp$prior_strength))
  }
  list(lambda = params$lambda_rate, prior = params$prior_games)
}

#' Resolve the decay rate and prior strength for an efficiency stat
#' @inheritParams .stat_rate_params
#' @return list(lambda, prior).
#' @keywords internal
#' @noRd
.stat_eff_params <- function(params, stat_name) {
  stat_params <- params$stat_params
  if (!is.null(stat_params) && stat_name %in% names(stat_params)) {
    sp <- stat_params[[stat_name]]
    return(list(lambda = sp$lambda, prior = sp$prior_strength))
  }
  list(lambda = params$lambda_efficiency, prior = params$prior_attempts)
}

#' (id x ref_date) lookup skeleton for the rolling joins
#'
#' \code{join_d} is \code{ref_date - 1} so a rolling join on
#' \code{match_date_rating} gives strict "before ref_date" semantics (Dates are
#' integer days).
#' @param ids Vector of group ids (player ids, position groups, ...).
#' @param ref_dates_sorted Sorted Date vector of reference dates.
#' @param id_col Name for the id column.
#' @return data.table with \code{id_col}, \code{ref_idx}, \code{join_d}.
#' @keywords internal
#' @noRd
.ref_lookup_skeleton <- function(ids, ref_dates_sorted, id_col = "grp") {
  lookup <- data.table::CJ(ids, seq_along(ref_dates_sorted))
  data.table::setnames(lookup, c(id_col, "ref_idx"))
  lookup[, join_d := ref_dates_sorted[ref_idx] - 1L]
  lookup
}

#' Exposure per row for a rate stat that is not TOG-adjusted
#'
#' dream_team_points and rating_points use one unit of exposure per row instead
#' of TOG. Availability-only rows (rostered but not selected, \code{tog = 0})
#' reach that path with no numerator. Finding B69
#' (docs/reviews/CODEBASE-REVIEW-2026-10-17.md in the torpverse repo) is that
#' counting each of those unplayed rounds as a full unit of exposure deflates
#' the per-game rate. Whether to count them is set by
#' \code{STAT_RATE_NONTOG_EXCLUDE_UNPLAYED}: \code{FALSE} (published up to
#' v17) counts every row, \code{TRUE} (from v18) counts played rows only.
#'
#' @param avail_only Logical vector, \code{TRUE} on availability-only rows.
#' @param exclude_unplayed Whether unplayed rows get zero exposure.
#' @return Numeric vector of per-row exposure, same length as \code{avail_only}.
#' @keywords internal
#' @noRd
.nontog_exposure <- function(avail_only,
                             exclude_unplayed = STAT_RATE_NONTOG_EXCLUDE_UNPLAYED) {
  if (isTRUE(exclude_unplayed)) as.numeric(!avail_only) else rep(1, length(avail_only))
}

#' Warn about rate-stat source values that were NA on played rows
#'
#' Such rows are excluded from both the numerator and the exposure (they are
#' unrecorded, not zero), so say how many there were.
#' @param na_src_rows Named integer vector: stat name -> played rows with an NA source.
#' @keywords internal
#' @noRd
.warn_na_rate_source <- function(na_src_rows) {
  if (length(na_src_rows) == 0) return(invisible(NULL))
  cli::cli_warn(c(
    "{length(na_src_rows)} rate stat(s) had NA source values on played rows ({sum(na_src_rows)} stat-rows in total); those rows were excluded from the numerator and the exposure.",
    "i" = "Per stat: {paste(names(na_src_rows), na_src_rows, sep = ' = ', collapse = ', ')}"
  ))
}

#' Warn about efficiency-stat successes that were NA on played rows
#'
#' Such rows are excluded from both successes and attempts (the outcome was not
#' recorded; it is not a failure), so say how many there were.
#' @param na_succ_rows Named integer vector: stat name -> played rows with NA successes.
#' @keywords internal
#' @noRd
.warn_na_efficiency_success <- function(na_succ_rows) {
  if (length(na_succ_rows) == 0) return(invisible(NULL))
  cli::cli_warn(c(
    "{length(na_succ_rows)} efficiency stat(s) had NA successes on played rows ({sum(na_succ_rows)} stat-rows in total); those rows were excluded from successes and attempts.",
    "i" = "Per stat: {paste(names(na_succ_rows), na_succ_rows, sep = ' = ', collapse = ', ')}"
  ))
}

# ============================================================================
# Core stat rating estimation
# ============================================================================

#' Estimate player stat ratings using Bayesian conjugate priors
#'
#' For each player, estimates "true stat rating" at a reference date using all prior
#' matches. Uses conjugate Bayesian updating with exponential time decay.
#'
#' \strong{Rate stats (per-game):} Gamma-Poisson model. Raw event counts are
#' decay-weighted; the Gamma prior is centered on the position mean with
#' strength controlled by \code{prior_games}. Posterior mean gives the
#' estimated per-game rate (full-TOG adjusted).
#'
#' \strong{Efficiency stats (proportions):} Beta-Binomial model. Successes
#' and attempts are decay-weighted; the Beta prior is centered on the
#' position mean with strength controlled by \code{prior_attempts}.
#'
#' @param stat_rating_data A data.table from \code{.prepare_stat_rating_data()}.
#' @param ref_date Date to estimate skills as of. Only matches before this
#'   date are used. If NULL, includes all available matches (sets ref_date
#'   to one day after the latest match in the data).
#' @param params Named list of hyperparameters from \code{default_stat_rating_params()}.
#' @param stat_defs Output of \code{stat_rating_definitions()}. If NULL, uses default.
#' @param compute_ci Logical. If TRUE (default), compute credible intervals
#'   (\code{_lower}/\code{_upper} columns) using qgamma/qbeta. Set to FALSE
#'   to skip interval computation for faster batch processing.
#' @param adjust_opponents Logical. If TRUE, applies opponent quality adjustment
#'   via \code{\link{adjust_stat_ratings_for_opponents}} after estimation,
#'   adding \code{{stat}_adj_rating} columns. Default FALSE.
#'
#' @return A data.table with one row per player containing:
#'   \code{player_id}, \code{player_name}, \code{pos_group},
#'   \code{lineup_pos_group} (the 6-way group of the role he was NAMED in for
#'   his most recent match, when the input carries \code{lineup_position};
#'   \code{NA} for bench codes), \code{n_games}, \code{wt_games},
#'   \code{ref_date},
#'   and for each stat: \code{{stat}_rating}, \code{{stat}_rating_lower}, \code{{stat}_rating_upper}.
#'
#' @importFrom data.table as.data.table copy
#' @importFrom stats qgamma qbeta
#' @export
estimate_player_stat_ratings <- function(stat_rating_data, ref_date = NULL,
                                    params = NULL, stat_defs = NULL,
                                    compute_ci = TRUE,
                                    adjust_opponents = FALSE) {
  if (is.null(params)) params <- default_stat_rating_params()
  if (is.null(stat_defs)) stat_defs <- stat_rating_definitions()

  # Zero-copy date filter before reading stat columns (avoids copying wide table)
  raw_dates <- stat_rating_data[["match_date_rating"]]
  if (!inherits(raw_dates, "Date")) raw_dates <- as.Date(raw_dates)

  # Determine reference date
  if (is.null(ref_date)) {
    ref_date <- max(raw_dates, na.rm = TRUE) + 1L
  }
  ref_date <- as.Date(ref_date)

  keep_idx <- which(!is.na(raw_dates) & raw_dates < ref_date)
  if (length(keep_idx) == 0L) {
    cli::cli_warn("No match data available before ref_date.")
    return(data.table::data.table())
  }

  avail_names <- names(stat_rating_data)
  dates_k <- raw_dates[keep_idx]
  days_since <- as.numeric(ref_date - dates_k)
  pid_k <- stat_rating_data[["player_id"]][keep_idx]
  pname_k <- stat_rating_data[["player_name"]][keep_idx]
  pos_k <- stat_rating_data[["pos_group"]][keep_idx]
  mid_k <- stat_rating_data[["match_id"]][keep_idx]
  tog_raw_k <- as.numeric(stat_rating_data[["tog"]][keep_idx])
  tog_safe_k <- data.table::fifelse(is.na(tog_raw_k), 0, tog_raw_k)
  avail_k <- if ("avail_only" %in% avail_names) {
    av <- stat_rating_data[["avail_only"]][keep_idx]
    av[is.na(av)] <- FALSE
    as.logical(av)
  } else {
    rep(FALSE, length(keep_idx))
  }
  has_lineup <- "lineup_position" %in% avail_names
  lp_k <- if (has_lineup) stat_rating_data[["lineup_position"]][keep_idx] else NULL

  # Player metadata and game counts: exclude availability-only rows
  pl_mask <- !avail_k
  w_rate_pl <- exp(-params$lambda_rate * days_since[pl_mask])
  dt_pl_meta <- data.table::data.table(
    player_id = pid_k[pl_mask],
    player_name = pname_k[pl_mask],
    pos_group = pos_k[pl_mask],
    match_id = mid_k[pl_mask],
    match_date_rating = dates_k[pl_mask],
    .w_rate = w_rate_pl,
    .tog_safe = tog_safe_k[pl_mask]
  )
  if (has_lineup) dt_pl_meta[, lineup_position := lp_k[pl_mask]]

  # Most recent name/lineup_position by date (branch outside `[` for GForce efficiency)
  if (has_lineup) {
    player_meta <- dt_pl_meta[, {
      imax <- which.max(match_date_rating)
      list(player_name = player_name[imax], lineup_position = lineup_position[imax])
    }, by = player_id]
  } else {
    player_meta <- dt_pl_meta[, .(player_name = player_name[which.max(match_date_rating)]), by = player_id]
  }

  # Fast modal pos_group with alphabetical tie-breaking (exact match to table()/which.max())
  pos_counts <- dt_pl_meta[!is.na(pos_group), .N, by = .(player_id, pos_group)]
  if (nrow(pos_counts) > 0L) {
    data.table::setorder(pos_counts, player_id, -N, pos_group)
    modal_pos <- pos_counts[!duplicated(player_id), .(player_id, pos_group)]
    player_meta[modal_pos, pos_group := i.pos_group, on = "player_id"]
  } else {
    player_meta[, pos_group := NA_character_]
  }
  .fill_pos_from_listing(player_meta, .listed_pos_lookup(stat_rating_data),
                         rep(as.integer(format(ref_date, "%Y")), nrow(player_meta)))
  if (has_lineup) {
    player_meta <- .add_lineup_pos_group(player_meta)
    player_meta[, lineup_position := NULL]
  }

  # Game counts (deduplicated per player_id + match_id)
  dt_pl_uniq <- dt_pl_meta[!duplicated(dt_pl_meta, by = c("player_id", "match_id"))]
  game_counts <- dt_pl_uniq[, .(
    n_games = .N,
    wt_games = sum(.w_rate, na.rm = TRUE),
    n_80s = sum(.tog_safe, na.rm = TRUE),
    wt_80s = sum(.w_rate * .tog_safe, na.rm = TRUE)
  ), by = player_id]
  rm(dt_pl_meta, dt_pl_uniq)

  # Precompute integer group indices and cached decay vectors (zero wide-table mutation)
  pos_groups <- names(stat_rating_position_map())
  pid_all_u <- unique(pid_k)
  pid_all_int <- match(pid_k, pid_all_u)
  pos_meta_map <- stats::setNames(player_meta$pos_group, player_meta$player_id)
  pid_all_pos <- unname(pos_meta_map[pid_all_u])
  pos_int_k <- match(pos_k, pos_groups)
  n_pid_all <- length(pid_all_u)
  n_pos_g <- length(pos_groups)

  # Played-only integer indices for played_only efficiency stats
  pl_sub <- which(pl_mask)
  pid_pl_u <- unique(pid_k[pl_sub])
  pid_pl_int <- match(pid_k[pl_sub], pid_pl_u)
  pid_pl_pos <- unname(pos_meta_map[pid_pl_u])
  pos_int_pl <- match(pos_k[pl_sub], pos_groups)
  n_pid_pl <- length(pid_pl_u)
  days_since_pl <- days_since[pl_sub]

  # Single-pass 4-column GForce sum helper (bit-exact 0.00e+00 with original data.table)
  .sum4_by_int <- function(a, b, c_v, d, grp, n_grp) {
    agg <- data.table::data.table(g = grp, a = a, b = b, c = c_v, d = d)[
      , .(a = sum(a, na.rm = TRUE), b = sum(b, na.rm = TRUE),
          c = sum(c, na.rm = TRUE), d = sum(d, na.rm = TRUE)), by = g
    ]
    oa <- numeric(n_grp); ob <- numeric(n_grp); oc <- numeric(n_grp); od <- numeric(n_grp)
    idx <- agg$g
    oa[idx] <- agg$a; ob[idx] <- agg$b; oc[idx] <- agg$c; od[idx] <- agg$d
    list(a = oa, b = ob, c = oc, d = od)
  }
  .sum2_by_int <- function(a, b, grp, n_grp) {
    ok <- !is.na(grp)
    oa <- numeric(n_grp); ob <- numeric(n_grp)
    if (any(ok)) {
      agg <- data.table::data.table(g = grp[ok], a = a[ok], b = b[ok])[
        , .(a = base::sum(a, na.rm = TRUE), b = base::sum(b, na.rm = TRUE)), by = g
      ]
      oa[agg$g] <- agg$a; ob[agg$g] <- agg$b
    }
    list(a = oa, b = ob)
  }

  # Cache exp(-lambda * days_since) per unique lambda (full 17-digit double key)
  w_cache_all <- new.env(parent = emptyenv())
  w_cache_pl  <- new.env(parent = emptyenv())
  .get_w <- function(lam, played_only = FALSE) {
    key <- sprintf("%.17g", lam)
    env <- if (played_only) w_cache_pl else w_cache_all
    if (!exists(key, envir = env, inherits = FALSE)) {
      assign(key, exp(-lam * if (played_only) days_since_pl else days_since), envir = env)
    }
    get(key, envir = env, inherits = FALSE)
  }

  .slice_denom_idx <- function(denom_spec, idx) {
    parts <- strsplit(denom_spec, "\\+")[[1]]
    absent <- setdiff(parts, avail_names)
    if (length(absent) > 0) {
      cli::cli_warn(c(
        "Efficiency column spec {.val {denom_spec}}: column(s) {.val {absent}} not found in the stat-rating data.",
        "i" = "Absent column(s) count as 0, so the stat will rest on its prior for every affected row."
      ))
    }
    res_v <- numeric(length(idx))
    for (p in intersect(parts, avail_names)) {
      v <- as.numeric(stat_rating_data[[p]][idx])
      v[is.na(v)] <- 0
      res_v <- res_v + v
    }
    res_v
  }

  ci_alpha <- (1 - params$credible_level) / 2
  rate_defs <- stat_defs[stat_defs$type == "rate", ]
  eff_defs <- stat_defs[stat_defs$type == "efficiency", ]

  skill_results <- list()
  skipped_stats <- character(0)
  na_src_rows <- integer(0)
  na_succ_rows <- integer(0)

  tog_adj_base <- tog_raw_k
  tog_adj_base[is.na(tog_adj_base)] <- 1
  nontog_base <- .nontog_exposure(avail_k)

  # --- Rate stats (Gamma-Poisson) ---
  for (i in seq_len(nrow(rate_defs))) {
    stat_nm <- rate_defs$stat_name[i]
    src_col <- rate_defs$source_col[i]
    stat_cat <- rate_defs$category[i]

    if (!src_col %in% avail_names) {
      skipped_stats <- c(skipped_stats, stat_nm)
      next
    }

    oadj_col <- paste0(src_col, "_oadj")
    use_col <- if (oadj_col %in% avail_names) oadj_col else src_col

    rp <- .stat_rate_params(params, stat_nm, stat_cat)
    stat_lambda <- rp$lambda
    prior_str <- rp$prior

    vals <- as.numeric(stat_rating_data[[use_col]][keep_idx])
    na_src <- is.na(vals)
    vals[na_src] <- 0
    n_na_played <- sum(na_src & pl_mask)
    if (n_na_played > 0) na_src_rows[stat_nm] <- n_na_played

    is_tog_adj <- is.na(rate_defs$tog_adjusted[i]) || isTRUE(rate_defs$tog_adjusted[i])
    tog_vals <- if (is_tog_adj) tog_adj_base else nontog_base
    if (n_na_played > 0) tog_vals[na_src & pl_mask] <- 0

    w_vec <- .get_w(stat_lambda, played_only = FALSE)
    wnum <- w_vec * vals
    wden <- w_vec * tog_vals

    s4 <- .sum4_by_int(wnum, wden, vals, tog_vals, pid_all_int, n_pid_all)
    w_num_p <- s4$a; w_den_p <- s4$b; r_num_p <- s4$c; r_den_p <- s4$d

    total_exposure <- sum(wden, na.rm = TRUE)
    grand_mean <- if (total_exposure > 0) sum(wnum, na.rm = TRUE) / total_exposure else 0

    s2p <- .sum2_by_int(wnum, wden, pos_int_k, n_pos_g)
    pos_means <- stats::setNames(ifelse(s2p$b > 0, s2p$a / s2p$b, grand_mean), pos_groups)

    mu <- pos_means[pid_all_pos]
    mu[is.na(mu)] <- grand_mean
    alpha_post <- mu * prior_str + w_num_p
    beta_post <- prior_str + w_den_p

    rating_col <- paste0(stat_nm, "_rating")
    raw_col <- paste0(stat_nm, "_raw")
    n80_col <- paste0(stat_nm, "_n80s")
    wt80_col <- paste0(stat_nm, "_wt80s")

    sr_list <- list(
      player_id = pid_all_u,
      rating = alpha_post / beta_post,
      raw = data.table::fifelse(r_den_p > 0, r_num_p / r_den_p, NA_real_),
      n80s = r_den_p,
      wt80s = w_den_p
    )
    names(sr_list) <- c("player_id", rating_col, raw_col, n80_col, wt80_col)
    if (compute_ci) {
      sr_list[[paste0(stat_nm, "_rating_lower")]] <- stats::qgamma(ci_alpha, shape = alpha_post, rate = beta_post)
      sr_list[[paste0(stat_nm, "_rating_upper")]] <- stats::qgamma(1 - ci_alpha, shape = alpha_post, rate = beta_post)
    }
    skill_results[[stat_nm]] <- data.table::as.data.table(sr_list)
  }

  # --- Efficiency stats (Beta-Binomial) ---
  for (i in seq_len(nrow(eff_defs))) {
    stat_nm <- eff_defs$stat_name[i]
    success_spec <- eff_defs$success_col[i]
    attempts_spec <- eff_defs$attempts_col[i]

    if (is.na(success_spec) || is.na(attempts_spec)) {
      skipped_stats <- c(skipped_stats, stat_nm)
      next
    }

    use_played_only <- !is.na(eff_defs$played_only[i]) && isTRUE(eff_defs$played_only[i])
    row_idx <- if (use_played_only) keep_idx[pl_sub] else keep_idx
    av_eff  <- if (use_played_only) rep(FALSE, length(pl_sub)) else avail_k
    p_int   <- if (use_played_only) pid_pl_int else pid_all_int
    p_u     <- if (use_played_only) pid_pl_u else pid_all_u
    p_pos   <- if (use_played_only) pid_pl_pos else pid_all_pos
    n_p     <- if (use_played_only) n_pid_pl else n_pid_all
    pos_i   <- if (use_played_only) pos_int_pl else pos_int_k

    ep <- .stat_eff_params(params, stat_nm)
    stat_lambda <- ep$lambda
    prior_str <- ep$prior

    successes <- if (success_spec %in% avail_names) {
      as.numeric(stat_rating_data[[success_spec]][row_idx])
    } else {
      .slice_denom_idx(success_spec, row_idx)
    }
    na_succ <- is.na(successes)
    successes[na_succ] <- 0

    attempts <- .slice_denom_idx(attempts_spec, row_idx)
    attempts[is.na(attempts)] <- 0
    attempts[na_succ] <- 0
    n_na_played <- sum(na_succ & !av_eff)
    if (n_na_played > 0) na_succ_rows[stat_nm] <- n_na_played
    successes <- pmin(successes, attempts)

    w_vec <- .get_w(stat_lambda, played_only = use_played_only)
    wnum <- w_vec * successes
    wden <- w_vec * attempts

    s4 <- .sum4_by_int(wnum, wden, successes, attempts, p_int, n_p)
    w_num_p <- s4$a; w_den_p <- s4$b; r_succ_p <- s4$c; r_att_p <- s4$d

    tot_att <- sum(wden, na.rm = TRUE)
    grand_prop <- if (tot_att > 0) sum(wnum, na.rm = TRUE) / tot_att else 0.5
    grand_prop <- max(min(grand_prop, 1 - 1e-6), 1e-6)

    use_pos <- is.na(eff_defs$pos_adjusted[i]) || isTRUE(eff_defs$pos_adjusted[i])
    if (use_pos) {
      s2p <- .sum2_by_int(wnum, wden, pos_i, n_pos_g)
      pp <- ifelse(s2p$b > 0, s2p$a / s2p$b, grand_prop)
      pos_props <- stats::setNames(pmax(pmin(pp, 1 - 1e-6), 1e-6), pos_groups)
      mu0 <- pos_props[p_pos]
      mu0[is.na(mu0)] <- grand_prop
    } else {
      mu0 <- rep(grand_prop, n_p)
    }

    alpha_post <- mu0 * prior_str + w_num_p
    beta_post <- (1 - mu0) * prior_str + w_den_p - w_num_p

    n_clamped <- sum(alpha_post <= 0 | beta_post <= 0, na.rm = TRUE)
    if (n_clamped > 0) {
      cli::cli_warn("Efficiency stat {.val {stat_nm}}: {n_clamped} player(s) had invalid Beta parameters, clamping to 1e-4")
    }
    alpha_post[alpha_post <= 0] <- 1e-4
    beta_post[beta_post <= 0] <- 1e-4

    rating_col <- paste0(stat_nm, "_rating")
    raw_col <- paste0(stat_nm, "_raw")
    att_col <- paste0(stat_nm, "_attempts")
    wt_att_col <- paste0(stat_nm, "_wt_attempts")

    sr_list <- list(
      player_id = p_u,
      rating = alpha_post / (alpha_post + beta_post),
      raw = data.table::fifelse(r_att_p > 0, r_succ_p / r_att_p, NA_real_),
      att = r_att_p,
      wt_att = w_den_p
    )
    names(sr_list) <- c("player_id", rating_col, raw_col, att_col, wt_att_col)
    if (compute_ci) {
      sr_list[[paste0(stat_nm, "_rating_lower")]] <- stats::qbeta(ci_alpha, alpha_post, beta_post)
      sr_list[[paste0(stat_nm, "_rating_upper")]] <- stats::qbeta(1 - ci_alpha, alpha_post, beta_post)
    }
    skill_results[[stat_nm]] <- data.table::as.data.table(sr_list)
  }

  if (length(skipped_stats) > 0) {
    cli::cli_warn("Skipped {length(skipped_stats)} stat(s) due to missing columns: {paste(skipped_stats, collapse = ', ')}")
  }
  .warn_na_rate_source(na_src_rows)
  .warn_na_efficiency_success(na_succ_rows)

  # Assemble result
  result <- data.table::copy(player_meta)
  result[game_counts, `:=`(n_games = i.n_games, wt_games = i.wt_games,
                            n_80s = i.n_80s, wt_80s = i.wt_80s), on = "player_id"]
  result[, ref_date := ref_date]

  for (stat_nm in names(skill_results)) {
    sr <- skill_results[[stat_nm]]
    idx <- match(result$player_id, sr$player_id)
    cols <- setdiff(names(sr), "player_id")
    for (col in cols) data.table::set(result, j = col, value = sr[[col]][idx])
  }

  # Filter to min games
  result <- result[wt_games >= params$min_games]

  # Opponent quality adjustment (post-processing on finished ratings)
  if (isTRUE(adjust_opponents)) {
    result <- adjust_stat_ratings_for_opponents(
      result, stat_rating_data, ref_date,
      stat_defs = stat_defs
    )
  }

  data.table::setorder(result, -wt_games)
  result
}


# ============================================================================
# Stat rating checkpoint dates
# ============================================================================

#' Per-round reference dates for stat-rating checkpoints (PLAYED rounds only)
#'
#' Builds the season/round -> ref_date map the stat-rating pipelines estimate
#' at, where \code{ref_date} is the first match of that round.
#'
#' \strong{Only rounds that have actually been played are valid checkpoints.}
#' \code{load_fixtures()} returns the whole scheduled fixture list, so building
#' this map from it unfiltered yields checkpoints at dates in the future. Those
#' rows are not harmless duplicates of the last real round: the underlying
#' match data is identical but the extra weeks of time decay make the estimates
#' drift monotonically, so anything reading the artifact and taking
#' \code{max(round)} as "current" gets a materially reordered leaderboard.
#' Measured 2026-08-25: AFLW 2026 had 108 fixtures scheduled but 18 played (10
#' phantom rounds, the furthest 9 weeks out); AFLM 2026 had 5 (scheduled finals).
#'
#' Filters on a recorded score rather than \code{ref_date <= Sys.Date()} so a
#' match that was scheduled in the past but postponed is excluded too, matching
#' the idiom already used in \code{05_compare_psr_models.R} and
#' \code{06_train_psr_model.R}.
#'
#' \strong{Scope of the historical check, stated precisely:} a one-off
#' comparison over all seasons in both comps (2026-08-25) found this filter
#' shifts zero \emph{existing} round ref_dates and only drops unplayed rounds.
#' That check covers settled history only, where the fixture and player-stat
#' feeds have long since agreed. It says nothing about the live case where the
#' two feeds disagree transiently -- see
#' \code{\link{.assert_ref_date_coverage}}, which is the guard for that.
#'
#' @param fixtures Fixture table from \code{load_fixtures()} (data.frame or
#'   data.table) with \code{season}, \code{round_number}, \code{utc_start_time},
#'   \code{home_score} and \code{away_score}.
#' @param seasons Optional vector of seasons to restrict to. \code{NULL} keeps
#'   all.
#' @param verbose Logical. Report how many fixture rows and rounds were dropped
#'   as unplayed. Default \code{TRUE} -- the bug this function exists to fix was
#'   invisible precisely because nothing logged what was being included, so
#'   over-filtering must not be silent either.
#'
#' @return data.table with \code{season}, \code{round}, \code{ref_date}, ordered
#'   by \code{ref_date}. Zero rows if no round has been played.
#' @keywords internal
.played_round_ref_dates <- function(fixtures, seasons = NULL, verbose = TRUE) {
  fx <- data.table::as.data.table(fixtures)
  required <- c("season", "round_number", "utc_start_time", "home_score", "away_score")
  missing_cols <- setdiff(required, names(fx))
  if (length(missing_cols) > 0) {
    cli::cli_abort("fixtures is missing required column{?s}: {.val {missing_cols}}")
  }

  if (!is.null(seasons)) fx <- fx[season %in% seasons]
  n_before <- nrow(fx)
  rounds_before <- nrow(unique(fx[, .(season, round_number)]))

  fx <- fx[!is.na(home_score) & !is.na(away_score)]

  if (isTRUE(verbose)) {
    n_dropped <- n_before - nrow(fx)
    rounds_after <- nrow(unique(fx[, .(season, round_number)]))
    cli::cli_inform(paste0(
      "Played-round filter: kept {nrow(fx)}/{n_before} fixture rows ",
      "({rounds_after}/{rounds_before} season-rounds); dropped {n_dropped} ",
      "unplayed/scoreless row{?s}."
    ))
  }

  if (nrow(fx) == 0) {
    return(data.table::data.table(
      season = numeric(0), round = integer(0), ref_date = as.Date(character(0))
    ))
  }

  ref_date_map <- fx[
    ,
    .(ref_date = min(as.Date(utc_start_time), na.rm = TRUE)),
    by = .(season, round = round_number)
  ]
  ref_date_map <- ref_date_map[!is.na(ref_date) & is.finite(ref_date)]
  data.table::setorder(ref_date_map, ref_date)
  ref_date_map[]
}


#' Assert the checkpoint map covers every played round present in the data
#'
#' \code{.played_round_ref_dates()} decides "played" from the \emph{fixtures}
#' feed, but the rows actually being checkpointed (\code{stat_rating_data})
#' come from an independent feed -- \code{load_player_game_data()} plus
#' \code{load_player_stats()}. The two can disagree transiently: if the
#' fixtures/results API posts final scores later than the player-stats feed
#' (a realistic race for a pipeline run shortly after full-time), the newest
#' round exists in \code{stat_rating_data} while its fixture score is still
#' \code{NA}, and the checkpoint map silently omits it.
#'
#' That failure is invisible from inside the pipeline: every subsequent count
#' is derived from the already-filtered map, so the logs read as complete
#' success while the published artifact is missing its newest round. This
#' function is the cross-feed check that catches it -- the one comparison the
#' pipeline could not otherwise make.
#'
#' \strong{Aborts rather than warns.} A gap means real, rated-eligible match
#' data is being silently excluded from a published artifact, which is the same
#' class of quietly-wrong output the phantom-round bug produced in the opposite
#' direction. Set \code{strict = FALSE} for a loud warning instead when a caller
#' genuinely wants to proceed on partial coverage.
#'
#' @param ref_date_map Output of \code{.played_round_ref_dates()}.
#' @param stat_rating_data The per-match data being checkpointed. Needs
#'   \code{season} and a round column (\code{round} or \code{round_number}).
#' @param strict Logical. \code{TRUE} (default) aborts on a coverage gap;
#'   \code{FALSE} warns.
#' @param label Character. Context prefix for the message (e.g. "AFLW").
#'
#' @return \code{ref_date_map}, invisibly, when coverage is complete.
#' @keywords internal
.assert_ref_date_coverage <- function(ref_date_map, stat_rating_data,
                                      strict = TRUE, label = NULL) {
  srd <- data.table::as.data.table(stat_rating_data)
  round_col <- intersect(c("round", "round_number"), names(srd))[1]
  if (is.na(round_col) || !"season" %in% names(srd)) {
    cli::cli_warn(paste0(
      "Cannot verify checkpoint coverage: stat_rating_data lacks a season ",
      "and/or round column. Skipping the cross-feed check."
    ))
    return(invisible(ref_date_map))
  }

  have <- unique(data.table::as.data.table(ref_date_map)[, .(
    season = as.numeric(season), round = as.integer(round)
  )])
  want <- unique(srd[!is.na(season) & !is.na(get(round_col)), .(
    season = as.numeric(season), round = as.integer(get(round_col))
  )])

  missing <- want[!have, on = .(season, round)]
  if (nrow(missing) == 0) return(invisible(ref_date_map))

  data.table::setorder(missing, season, round)
  gaps <- paste0(missing$season, " R", missing$round)
  prefix <- if (is.null(label)) "" else paste0(label, ": ")
  msg <- c(
    paste0(
      prefix, "{nrow(missing)} played season-round{?s} present in the rating ",
      "data {?is/are} missing from the checkpoint map: {.val {gaps}}."
    ),
    "i" = paste0(
      "The checkpoint map is built from fixture scores; these rounds have ",
      "match data but no recorded fixture score yet. Most likely the results ",
      "feed lags the player-stats feed -- re-run once scores post."
    ),
    "x" = "Proceeding would publish an artifact silently missing those rounds."
  )
  if (isTRUE(strict)) cli::cli_abort(msg) else cli::cli_warn(msg)
  invisible(ref_date_map)
}

#' Abort when released stat ratings have stopped taking in new games
#'
#' The stat ratings are built by a manual script, not the daily pipeline, so
#' they can fall behind without anything failing. Once they do, every later
#' round still gets a row (the checkpoint just decays), so row counts and
#' round coverage look fine while PSR quietly stops responding to form. In
#' 2026 the release stopped at round 6 and published PSR ignored rounds 7-29
#' (torp#289).
#'
#' The tell is that total \code{n_games} stops growing. This finds the last
#' round of \code{season} where it grew and compares it with the latest
#' played round.
#'
#' @param stat_ratings Stat ratings with \code{season}, \code{round} and
#'   \code{n_games}.
#' @param season Season to check (normally the current one).
#' @param latest_round Latest played round of \code{season}.
#' @param max_lag Rounds the stat ratings may trail by before aborting.
#' @param strict Logical. \code{TRUE} (default) aborts; \code{FALSE} warns.
#'
#' @return \code{stat_ratings}, invisibly, when fresh.
#' @keywords internal
.assert_stat_ratings_fresh <- function(stat_ratings, season, latest_round,
                                       max_lag = 1L, strict = TRUE) {
  sr <- data.table::as.data.table(stat_ratings)
  if (!all(c("season", "round", "n_games") %in% names(sr))) {
    cli::cli_warn("Cannot check stat-rating freshness: need season, round and n_games columns.")
    return(invisible(stat_ratings))
  }
  szn <- season
  totals <- sr[season == szn, .(games = sum(n_games, na.rm = TRUE)), by = round]
  data.table::setorder(totals, round)

  last_growth <- if (nrow(totals) == 0) NA_integer_ else {
    grew <- c(TRUE, diff(totals$games) > 0)
    as.integer(max(totals$round[grew]))
  }
  if (!is.na(last_growth) && latest_round - last_growth <= max_lag) {
    return(invisible(stat_ratings))
  }

  msg <- c(
    if (is.na(last_growth)) {
      "Stat ratings have no rows for {szn}, but round {latest_round} has been played."
    } else {
      "Stat ratings stopped taking in games after {szn} round {last_growth}, but round {latest_round} has been played."
    },
    "i" = "Rebuild them: data-raw/06-stat-ratings/01_compute_match_stats.R, 03_estimate_stat_ratings.R, then 04_export_stat_ratings.R.",
    "x" = "Publishing now would freeze PSR (half of TORP) at that round."
  )
  if (isTRUE(strict)) cli::cli_abort(msg) else cli::cli_warn(msg)
  invisible(stat_ratings)
}

# ============================================================================
# Batch stat rating estimation
# ============================================================================

#' Estimate player stat ratings for multiple reference dates efficiently
#'
#' Uses cumulative-sum factorisation to avoid redundant aggregation across
#' dates.  Decay weight \code{exp(-lambda * (ref - match))} is split into
#' \code{exp(-lambda * ref) * exp(lambda * match)}.  The match-side factor
#' is fixed per row, so we pre-multiply values by it and take per-player
#' cumulative sums (sorted by date).
#' A data.table rolling join then looks up each ref_date in O(log n), and
#' the ref-side scalar completes the product.
#'
#' Complexity drops from O(dates * stats * rows) to O(stats * rows) for
#' the cumsums plus O(stats * players * dates) for the lookups.
#'
#' @param stat_rating_data A data.table from \code{.prepare_stat_rating_data()}.
#' @param ref_dates Date vector of reference dates.
#' @param params Named list of hyperparameters from \code{default_stat_rating_params()}.
#' @param stat_defs Output of \code{stat_rating_definitions()}. If NULL, uses default.
#' @param compute_ci Logical. If FALSE (default), skip credible interval computation.
#'
#' @return Named list of data.tables (keyed by ref_date as character), one per date.
#' @keywords internal
.estimate_stat_ratings_batch <- function(stat_rating_data, ref_dates, params = NULL,
                                   stat_defs = NULL, compute_ci = FALSE) {
  if (is.null(params)) params <- default_stat_rating_params()
  if (is.null(stat_defs)) stat_defs <- stat_rating_definitions()

  # === One-time zero-copy setup (no deep-copy of wide stat_rating_data) ===
  t_batch_start <- proc.time()
  avail_names <- names(stat_rating_data)
  raw_dates <- stat_rating_data[["match_date_rating"]]
  if (!inherits(raw_dates, "Date")) raw_dates <- as.Date(raw_dates)
  ord_d <- order(raw_dates, na.last = FALSE)
  dates_all <- raw_dates[ord_d]
  rm(raw_dates)

  pid_all <- stat_rating_data[["player_id"]][ord_d]
  pname_all <- stat_rating_data[["player_name"]][ord_d]
  pos_all <- stat_rating_data[["pos_group"]][ord_d]
  mid_all <- stat_rating_data[["match_id"]][ord_d]
  tog_raw_all <- as.numeric(stat_rating_data[["tog"]][ord_d])
  avail_all <- if ("avail_only" %in% avail_names) {
    av <- stat_rating_data[["avail_only"]][ord_d]
    av[is.na(av)] <- FALSE
    as.logical(av)
  } else {
    rep(FALSE, length(ord_d))
  }

  ref_dates_sorted <- sort(unique(as.Date(ref_dates)))
  n_dates <- length(ref_dates_sorted)

  # Numeric day offsets relative to earliest match (keeps exp() stable)
  d0 <- as.numeric(min(dates_all))
  d_all <- as.numeric(dates_all) - d0
  ref_d <- as.numeric(ref_dates_sorted) - d0

  # Player metadata from played rows
  pl_sub <- which(!avail_all)
  dt_pl <- data.table::data.table(
    player_id = pid_all[pl_sub],
    player_name = pname_all[pl_sub],
    pos_group = pos_all[pl_sub],
    match_id = mid_all[pl_sub],
    match_date_rating = dates_all[pl_sub],
    tog = tog_raw_all[pl_sub],
    .d = d_all[pl_sub]
  )
  player_meta <- dt_pl[, .(player_name = data.table::last(player_name)), by = player_id]

  all_pids <- sort(unique(player_meta$player_id))
  pos_groups_alpha <- sort(names(stat_rating_position_map()))

  # Per-(player, ref_date) modal position via cumulative position counts.
  pos_track <- dt_pl[!is.na(pos_group), .(player_id, match_date_rating, pos_group)]
  for (pg in pos_groups_alpha)
    pos_track[, (pg) := as.integer(pos_group == pg)]
  data.table::setorder(pos_track, player_id, match_date_rating)
  for (pg in pos_groups_alpha)
    pos_track[, (pg) := cumsum(.SD[[1L]]), by = player_id, .SDcols = pg]
  pos_cum <- pos_track[, c("player_id", "match_date_rating", pos_groups_alpha), with = FALSE]

  p_lookup <- .ref_lookup_skeleton(all_pids, ref_dates_sorted, id_col = "player_id")
  data.table::setkeyv(pos_cum, c("player_id", "match_date_rating"))
  pos_joined <- pos_cum[p_lookup,
    on = .(player_id, match_date_rating = join_d), roll = TRUE]
  pos_vals <- as.matrix(pos_joined[, pos_groups_alpha, with = FALSE])
  pos_vals[is.na(pos_vals)] <- 0L
  has_any <- rowSums(pos_vals) > 0
  modal_idx <- max.col(pos_vals, ties.method = "first")
  pos_joined[, `:=`(pos_group = NA_character_, ref_idx = p_lookup$ref_idx)]
  pos_joined[has_any, pos_group := pos_groups_alpha[modal_idx[has_any]]]
  pos_meta <- pos_joined[, .(player_id, ref_idx, pos_group)]
  .fill_pos_from_listing(pos_meta, .listed_pos_lookup(stat_rating_data),
                         as.integer(format(ref_dates_sorted[pos_meta$ref_idx], "%Y")))

  # === Precompute O(1) rolling-join index maps ONCE for all stats ===
  # Eliminates 220+ redundant sorts, CJ() allocations, and rolling joins inside loops.
  .build_roll_plan <- function(sub_pos_in_ord_d) {
    p_vec <- pid_all[sub_pos_in_ord_d]
    d_vec <- dates_all[sub_pos_in_ord_d]
    pos_vec <- pos_all[sub_pos_in_ord_d]

    ord_p <- order(p_vec, d_vec, method = "radix")
    p_idx_dt <- data.table::data.table(grp = p_vec[ord_p], match_date_rating = d_vec[ord_p], .r = seq_along(ord_p))
    data.table::setkeyv(p_idx_dt, c("grp", "match_date_rating"))
    p_roll <- p_idx_dt[p_lookup, x..r, on = .(grp = player_id, match_date_rating = join_d), roll = TRUE]
    g_p <- data.table::rleid(p_vec[ord_p])

    pos_nn <- which(!is.na(pos_vec))
    pos_lookup <- .ref_lookup_skeleton(pos_groups_alpha, ref_dates_sorted)
    if (length(pos_nn) > 0L) {
      ord_pos_rel <- order(pos_vec[pos_nn], d_vec[pos_nn], method = "radix")
      ord_pos <- pos_nn[ord_pos_rel]
      pos_idx_dt <- data.table::data.table(grp = pos_vec[ord_pos], match_date_rating = d_vec[ord_pos], .r = seq_along(ord_pos))
      data.table::setkeyv(pos_idx_dt, c("grp", "match_date_rating"))
      pos_roll <- pos_idx_dt[pos_lookup, x..r, on = .(grp, match_date_rating = join_d), roll = TRUE]
      g_pos <- data.table::rleid(pos_vec[ord_pos])
    } else {
      ord_pos <- integer(0)
      pos_roll <- rep(NA_integer_, nrow(pos_lookup))
      g_pos <- integer(0)
    }

    glob_roll <- findInterval(as.numeric(ref_dates_sorted - 1L), as.numeric(d_vec))

    list(
      ord_p = ord_p, g_p = g_p, p_roll = p_roll, p_na = is.na(p_roll),
      ord_pos = ord_pos, g_pos = g_pos, pos_roll = pos_roll, pos_na = is.na(pos_roll),
      glob_roll = glob_roll, glob_zero = glob_roll == 0L
    )
  }

  plan_all <- .build_roll_plan(seq_along(ord_d))
  plan_pl  <- if (length(pl_sub) == length(ord_d)) plan_all else .build_roll_plan(pl_sub)

  # Build skeleton result: (player x ref_date) in exact p_lookup order
  res <- data.table::CJ(player_id = all_pids, ref_idx = seq_len(n_dates))
  res[player_meta, player_name := i.player_name, on = "player_id"]
  res[, pos_group := pos_meta$pos_group]
  res[, ref_date := ref_dates_sorted[ref_idx]]
  res_ref_idx <- res$ref_idx
  res_pos_idx <- match(res$pos_group, pos_groups_alpha)
  res_pos_flat <- ifelse(is.na(res_pos_idx), NA_integer_, (res_pos_idx - 1L) * n_dates + res_ref_idx)

  # === Game counts via cumsum (deduplicated per player, match) ===
  dt_match <- dt_pl[!duplicated(dt_pl, by = c("player_id", "match_id"))]
  tog_m <- data.table::fifelse(is.na(dt_match$tog), 0, as.numeric(dt_match$tog))
  lam_rate <- params$lambda_rate
  bw_m <- exp(lam_rate * dt_match$.d)
  ord_m <- order(dt_match$player_id, dt_match$match_date_rating, method = "radix")
  gm_dt <- data.table::data.table(
    grp = dt_match$player_id[ord_m],
    match_date_rating = dt_match$match_date_rating[ord_m],
    wn = bw_m[ord_m], wd = (bw_m * tog_m)[ord_m], rn = 1, rd = tog_m[ord_m]
  )
  gm_dt[, `:=`(wn = cumsum(wn), wd = cumsum(wd), rn = cumsum(rn), rd = cumsum(rd)), by = grp]
  data.table::setkeyv(gm_dt, c("grp", "match_date_rating"))
  gc_j <- gm_dt[p_lookup, .(wn = x.wn, wd = x.wd, rn = x.rn, rd = x.rd),
                on = .(grp = player_id, match_date_rating = join_d), roll = TRUE]
  ref_dec_rate <- exp(-lam_rate * ref_d)[res_ref_idx]
  res[, `:=`(
    wt_games = data.table::fifelse(is.na(gc_j$wn), 0, gc_j$wn * ref_dec_rate),
    wt_80s   = data.table::fifelse(is.na(gc_j$wd), 0, gc_j$wd * ref_dec_rate),
    n_games  = data.table::fifelse(is.na(gc_j$rn), 0, gc_j$rn),
    n_80s    = data.table::fifelse(is.na(gc_j$rd), 0, gc_j$rd)
  )]
  rm(dt_pl, dt_match, gm_dt, gc_j, pos_track, pos_cum, pos_joined, pos_vals)

  # Cache exp(lam * d) and exp(-lam * ref_d) by lambda
  bw_cache_all <- new.env(parent = emptyenv())
  bw_cache_pl  <- new.env(parent = emptyenv())
  dec_cache    <- new.env(parent = emptyenv())
  d_pl <- d_all[pl_sub]
  .get_bw <- function(lam, played_only = FALSE) {
    key <- sprintf("%.17g", lam)
    env <- if (played_only) bw_cache_pl else bw_cache_all
    if (!exists(key, envir = env, inherits = FALSE)) {
      assign(key, exp(lam * if (played_only) d_pl else d_all), envir = env)
    }
    get(key, envir = env, inherits = FALSE)
  }
  .get_dec <- function(lam) {
    key <- sprintf("%.17g", lam)
    if (!exists(key, envir = dec_cache, inherits = FALSE)) {
      assign(key, exp(-lam * ref_d)[res_ref_idx], envir = dec_cache)
    }
    get(key, envir = dec_cache, inherits = FALSE)
  }
  .slice_denom_ord <- function(denom_spec, idx) {
    parts <- strsplit(denom_spec, "\\+")[[1]]
    absent <- setdiff(parts, avail_names)
    if (length(absent) > 0) {
      cli::cli_warn(c(
        "Efficiency column spec {.val {denom_spec}}: column(s) {.val {absent}} not found in the stat-rating data.",
        "i" = "Absent column(s) count as 0, so the stat will rest on its prior for every affected row."
      ))
    }
    res_v <- numeric(length(idx))
    for (p in intersect(parts, avail_names)) {
      v <- as.numeric(stat_rating_data[[p]][idx])
      v[is.na(v)] <- 0
      res_v <- res_v + v
    }
    res_v
  }

  tog_adj_base <- tog_raw_all
  tog_adj_base[is.na(tog_adj_base)] <- 1
  nontog_base <- .nontog_exposure(avail_all)
  ord_d_pl <- ord_d[pl_sub]

  ci_alpha <- (1 - params$credible_level) / 2
  rate_defs <- stat_defs[stat_defs$type == "rate", ]
  eff_defs  <- stat_defs[stat_defs$type == "efficiency", ]
  skipped_stats <- character(0)
  na_src_rows <- integer(0)
  na_succ_rows <- integer(0)
  t_stats <- proc.time()

  n_total_stats <- nrow(rate_defs) + nrow(eff_defs)
  cli::cli_progress_bar("Estimating stat ratings", total = n_total_stats,
                        format = "{cli::pb_bar} {cli::pb_current}/{cli::pb_total} stats [{cli::pb_elapsed}]")

  # === Rate stats (Gamma-Poisson) via pre-indexed O(1) cumsums ===
  for (i in seq_len(nrow(rate_defs))) {
    stat_nm  <- rate_defs$stat_name[i]
    src_col  <- rate_defs$source_col[i]
    stat_cat <- rate_defs$category[i]

    if (!src_col %in% avail_names) {
      skipped_stats <- c(skipped_stats, stat_nm)
      cli::cli_progress_update()
      next
    }

    rp <- .stat_rate_params(params, stat_nm, stat_cat)
    lam <- rp$lambda
    prior_str <- rp$prior

    vals <- as.numeric(stat_rating_data[[src_col]][ord_d])
    na_src <- is.na(vals)
    vals[na_src] <- 0
    n_na_played <- sum(na_src & !avail_all)
    if (n_na_played > 0) na_src_rows[stat_nm] <- n_na_played
    is_tog_adj <- is.na(rate_defs$tog_adjusted[i]) || isTRUE(rate_defs$tog_adjusted[i])
    tog_vals <- if (is_tog_adj) tog_adj_base else nontog_base
    if (n_na_played > 0) tog_vals[na_src & !avail_all] <- 0

    base_w <- .get_bw(lam, played_only = FALSE)
    ref_dec <- .get_dec(lam)
    wn <- base_w * vals
    wd <- base_w * tog_vals

    # 1. Single-pass 4-column per-player cumsum + O(1) lookup
    cs_p <- data.table::data.table(
      g = plan_all$g_p,
      a = wn[plan_all$ord_p], b = wd[plan_all$ord_p],
      c = vals[plan_all$ord_p], d = tog_vals[plan_all$ord_p]
    )
    cs_p[, `:=`(a = cumsum(a), b = cumsum(b), c = cumsum(c), d = cumsum(d)), by = g]
    w_num <- cs_p$a[plan_all$p_roll] * ref_dec; w_num[plan_all$p_na] <- 0
    w_den <- cs_p$b[plan_all$p_roll] * ref_dec; w_den[plan_all$p_na] <- 0
    r_num <- cs_p$c[plan_all$p_roll];           r_num[plan_all$p_na] <- 0
    r_den <- cs_p$d[plan_all$p_roll];           r_den[plan_all$p_na] <- 0

    # 2. Global grand mean via O(1) findInterval
    g_wn <- cumsum(wn); g_wd <- cumsum(wd)
    g_num <- numeric(n_dates); g_den <- numeric(n_dates)
    nz_g <- !plan_all$glob_zero
    if (any(nz_g)) {
      g_num[nz_g] <- g_wn[plan_all$glob_roll[nz_g]]
      g_den[nz_g] <- g_wd[plan_all$glob_roll[nz_g]]
    }
    grand_mean_d <- data.table::fifelse(g_den > 0, g_num / g_den, 0)
    grand_mean_res <- grand_mean_d[res_ref_idx]

    # 3. Per-position prior via single integer-grouped cumsum + O(1) flat index
    if (length(plan_all$ord_pos) > 0L) {
      cs_pos <- data.table::data.table(
        g = plan_all$g_pos, a = wn[plan_all$ord_pos], b = wd[plan_all$ord_pos]
      )
      cs_pos[, `:=`(a = cumsum(a), b = cumsum(b)), by = g]
      pm_num <- cs_pos$a[plan_all$pos_roll]; pm_num[plan_all$pos_na] <- 0
      pm_den <- cs_pos$b[plan_all$pos_roll]; pm_den[plan_all$pos_na] <- 0
      pos_mean_flat <- data.table::fifelse(pm_den > 0, pm_num / pm_den, NA_real_)
      pos_mean_res <- pos_mean_flat[res_pos_flat]
      pos_mean_res[is.na(pos_mean_res)] <- grand_mean_res[is.na(pos_mean_res)]
    } else {
      pos_mean_res <- grand_mean_res
    }

    # 4. Posterior & direct zero-join write into `res`
    alpha_post <- pos_mean_res * prior_str + w_num
    beta_post  <- prior_str + w_den

    data.table::set(res, j = paste0(stat_nm, "_rating"), value = alpha_post / beta_post)
    data.table::set(res, j = paste0(stat_nm, "_raw"),    value = data.table::fifelse(r_den > 0, r_num / r_den, NA_real_))
    data.table::set(res, j = paste0(stat_nm, "_n80s"),   value = r_den)
    data.table::set(res, j = paste0(stat_nm, "_wt80s"),  value = w_den)
    if (compute_ci) {
      data.table::set(res, j = paste0(stat_nm, "_rating_lower"), value = stats::qgamma(ci_alpha, shape = alpha_post, rate = beta_post))
      data.table::set(res, j = paste0(stat_nm, "_rating_upper"), value = stats::qgamma(1 - ci_alpha, shape = alpha_post, rate = beta_post))
    }
    cli::cli_progress_update()
  }

  # === Efficiency stats (Beta-Binomial) via pre-indexed O(1) cumsums ===
  for (i in seq_len(nrow(eff_defs))) {
    stat_nm       <- eff_defs$stat_name[i]
    success_spec  <- eff_defs$success_col[i]
    attempts_spec <- eff_defs$attempts_col[i]
    if (is.na(success_spec) || is.na(attempts_spec)) {
      skipped_stats <- c(skipped_stats, stat_nm)
      cli::cli_progress_update()
      next
    }

    use_played_only <- !is.na(eff_defs$played_only[i]) && isTRUE(eff_defs$played_only[i])
    plan <- if (use_played_only) plan_pl else plan_all
    row_idx <- if (use_played_only) ord_d_pl else ord_d
    av_eff  <- if (use_played_only) rep(FALSE, length(ord_d_pl)) else avail_all

    ep <- .stat_eff_params(params, stat_nm)
    lam <- ep$lambda
    prior_str <- ep$prior

    successes <- if (success_spec %in% avail_names) {
      as.numeric(stat_rating_data[[success_spec]][row_idx])
    } else {
      .slice_denom_ord(success_spec, row_idx)
    }
    na_succ <- is.na(successes)
    successes[na_succ] <- 0

    attempts <- .slice_denom_ord(attempts_spec, row_idx)
    attempts[is.na(attempts)] <- 0
    attempts[na_succ] <- 0
    n_na_played <- sum(na_succ & !av_eff)
    if (n_na_played > 0) na_succ_rows[stat_nm] <- n_na_played
    successes <- pmin(successes, attempts)

    base_w <- .get_bw(lam, played_only = use_played_only)
    ref_dec <- .get_dec(lam)
    wn <- base_w * successes
    wd <- base_w * attempts

    # 1. Single-pass 4-column per-player cumsum + O(1) lookup
    cs_p <- data.table::data.table(
      g = plan$g_p,
      a = wn[plan$ord_p], b = wd[plan$ord_p],
      c = successes[plan$ord_p], d = attempts[plan$ord_p]
    )
    cs_p[, `:=`(a = cumsum(a), b = cumsum(b), c = cumsum(c), d = cumsum(d)), by = g]
    w_num <- cs_p$a[plan$p_roll] * ref_dec; w_num[plan$p_na] <- 0
    w_den <- cs_p$b[plan$p_roll] * ref_dec; w_den[plan$p_na] <- 0
    r_succ <- cs_p$c[plan$p_roll];          r_succ[plan$p_na] <- 0
    r_att  <- cs_p$d[plan$p_roll];          r_att[plan$p_na] <- 0

    # 2. Global grand proportion
    g_wn <- cumsum(wn); g_wd <- cumsum(wd)
    g_num <- numeric(n_dates); g_den <- numeric(n_dates)
    nz_g <- !plan$glob_zero
    if (any(nz_g)) {
      g_num[nz_g] <- g_wn[plan$glob_roll[nz_g]]
      g_den[nz_g] <- g_wd[plan$glob_roll[nz_g]]
    }
    gp_d <- data.table::fifelse(g_den > 0, g_num / g_den, 0.5)
    gp_d <- pmax(pmin(gp_d, 1 - 1e-6), 1e-6)
    grand_prop_res <- gp_d[res_ref_idx]

    # 3. Position priors
    use_pos <- is.na(eff_defs$pos_adjusted[i]) || isTRUE(eff_defs$pos_adjusted[i])
    if (use_pos && length(plan$ord_pos) > 0L) {
      cs_pos <- data.table::data.table(
        g = plan$g_pos, a = wn[plan$ord_pos], b = wd[plan$ord_pos]
      )
      cs_pos[, `:=`(a = cumsum(a), b = cumsum(b)), by = g]
      pm_num <- cs_pos$a[plan$pos_roll]; pm_num[plan$pos_na] <- 0
      pm_den <- cs_pos$b[plan$pos_roll]; pm_den[plan$pos_na] <- 0
      pp_flat <- pmax(pmin(data.table::fifelse(pm_den > 0, pm_num / pm_den, NA_real_), 1 - 1e-6), 1e-6)
      mu0 <- pp_flat[res_pos_flat]
      mu0[is.na(mu0)] <- grand_prop_res[is.na(mu0)]
    } else {
      mu0 <- grand_prop_res
    }
    mu0[is.na(mu0)] <- 0.5

    # 4. Posterior & direct zero-join write into `res`
    alpha_post <- mu0 * prior_str + w_num
    beta_post  <- (1 - mu0) * prior_str + w_den - w_num
    alpha_post[alpha_post <= 0] <- 1e-4
    beta_post[beta_post <= 0]   <- 1e-4

    data.table::set(res, j = paste0(stat_nm, "_rating"),      value = alpha_post / (alpha_post + beta_post))
    data.table::set(res, j = paste0(stat_nm, "_raw"),         value = data.table::fifelse(r_att > 0, r_succ / r_att, NA_real_))
    data.table::set(res, j = paste0(stat_nm, "_attempts"),    value = r_att)
    data.table::set(res, j = paste0(stat_nm, "_wt_attempts"), value = w_den)
    if (compute_ci) {
      data.table::set(res, j = paste0(stat_nm, "_rating_lower"), value = stats::qbeta(ci_alpha, alpha_post, beta_post))
      data.table::set(res, j = paste0(stat_nm, "_rating_upper"), value = stats::qbeta(1 - ci_alpha, alpha_post, beta_post))
    }
    cli::cli_progress_update()
  }

  cli::cli_progress_done()
  stats_elapsed <- (proc.time() - t_stats)[["elapsed"]]

  if (length(skipped_stats) > 0)
    cli::cli_warn("Skipped {length(skipped_stats)} stat(s) due to missing columns: {paste(skipped_stats, collapse = ', ')}")
  .warn_na_rate_source(na_src_rows)
  .warn_na_efficiency_success(na_succ_rows)

  # === Filter and split into per-ref_date results ===
  res <- res[wt_games >= params$min_games]
  data.table::setorder(res, ref_idx, -wt_games)
  res[, ref_idx := NULL]

  # Split into named list keyed by ref_date as character (same format as before)
  if (nrow(res) == 0) return(list())
  result_list <- split(res, by = "ref_date", keep.by = TRUE)
  # split() names by ref_date character values — matches original output format
  result_list <- result_list[vapply(result_list, function(x) nrow(x) > 0, logical(1))]

  total_elapsed <- (proc.time() - t_batch_start)[["elapsed"]]
  setup_elapsed <- total_elapsed - stats_elapsed
  cli::cli_inform(paste0(
    "Batch estimation: {length(result_list)} ref_dates, ",
    "{n_total_stats - length(skipped_stats)} of {n_total_stats} stats in {round(total_elapsed, 1)}s ",
    "(setup {round(setup_elapsed, 1)}s + stats {round(stats_elapsed, 1)}s)"
  ))
  result_list
}


# Backward compatibility aliases
#' @rdname estimate_player_stat_ratings
#' @export
estimate_player_skills <- estimate_player_stat_ratings
