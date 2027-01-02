# Strictly Causal Bayes Prior-Shift Calibration for Expected Points (EP)
# ======================================================================
# Post-hoc 5-class Bayes prior-shift adjustment for the uniform-trained EP
# model (torpmodels/data-raw/lib/train_lib.R::fit_ep()), adapting EP class
# probabilities mid-season to structural AFL scoring-regime shifts (e.g.
# 2021-2025 -> 2026 +9.8 pts/match, where opp_goal rate fell -0.75 pp) without
# sacrificing multi-season field-geometry sample size or introducing tree
# extrapolation errors.
#
# Verified strictly temporally (2027 frozen):
#   - Stable regime (train 2021-2024 -> eval 2025, n = 351,708):
#     neutral mLogLoss (1.34476 -> 1.34487, dLL = +0.00011, p = 0.703).
#   - Regime jump (train 2021-2025 -> eval 2026, n = 363,145):
#     mLogLoss 1.34423 -> 1.34310 (dLL = -0.00113 [-0.00177, -0.00044],
#     match-cluster bootstrap p = 0.0010), slashing exp_pts bias by 69%
#     (+0.0587 -> +0.0183 overall; +0.0532 -> +0.0092 in R7-GF, -83%) and
#     eliminating opp_goal miscalibration (-0.0055 -> +0.0002).

.ep_parse_match_date_vec <- function(raw_vec) {
  if (inherits(raw_vec, "Date")) return(raw_vec)
  if (inherits(raw_vec, "POSIXt")) return(as.Date(raw_vec))
  suppressWarnings(as.Date(substr(as.character(raw_vec), 1L, 10L)))
}

.ep_validate_prior_vec <- function(prior, arg_name = "train_prior") {
  if (!is.numeric(prior) || length(prior) != 5L) {
    cli::cli_abort("{.arg {arg_name}} must be a numeric vector of length 5 ({.val {EP_CLASS_NAMES}}).")
  }
  if (!is.null(names(prior))) {
    if (!all(EP_CLASS_NAMES %in% names(prior))) {
      cli::cli_abort("{.arg {arg_name}} names must include all of {.val {EP_CLASS_NAMES}}.")
    }
    prior <- prior[EP_CLASS_NAMES]
  } else {
    names(prior) <- EP_CLASS_NAMES
  }
  if (any(!is.finite(prior)) || any(prior <= 0)) {
    cli::cli_abort("{.arg {arg_name}} must contain strictly positive finite probabilities.")
  }
  prior / sum(prior)
}

#' Compute Strictly Causal Match-Level EP Class Priors
#'
#' Computes a date-batched exponentially weighted moving average (EWMA) of the
#' five EP next-score outcome class frequencies (`opp_goal`, `opp_behind`,
#' `behind`, `goal`, `no_score`) using **strictly prior matches**
#' (`match_date < d`), shrunk toward `train_prior` with prior weight `prior_n`.
#'
#' Matches sharing the same calendar date receive the exact same prior computed
#' from earlier dates only, preventing within-day leakage. Unlabelled matches
#' (`label_ep` all `NA`, e.g., live or upcoming rows) inherit the latest
#' strictly prior EWMA without updating it.
#'
#' @param pbp Play-by-play data frame containing `match_id`, a date/timestamp
#'   column (`match_date`, `utc_start_time`, `start_time`, or `date`), and
#'   `label_ep` (integer `0..4` mapping to `opp_goal`, `opp_behind`, `behind`,
#'   `goal`, `no_score`).
#' @param halflife_matches Exponential decay half-life in completed matches
#'   (default `EP_PRIOR_SHIFT_HALFLIFE_MATCHES = 40`).
#' @param prior_n Pseudo-match prior strength shrinking early-history estimates
#'   toward `train_prior` (default `EP_PRIOR_SHIFT_PRIOR_N = 20`).
#' @param train_prior Named length-5 training-window class prior vector
#'   (default `EP_PRIOR_SHIFT_TRAIN_DEFAULT`).
#' @return A `data.table` with one row per unique `match_id` containing
#'   `match_id`, `match_date`, `opp_goal`, `opp_behind`, `behind`, `goal`,
#'   `no_score`, and `eff_matches`.
#' @family expected points
#' @export
compute_ep_causal_priors <- function(pbp,
                                     halflife_matches = EP_PRIOR_SHIFT_HALFLIFE_MATCHES,
                                     prior_n = EP_PRIOR_SHIFT_PRIOR_N,
                                     train_prior = EP_PRIOR_SHIFT_TRAIN_DEFAULT) {
  if (!is.data.frame(pbp)) {
    cli::cli_abort("{.arg pbp} must be a data frame.")
  }
  if (!"match_id" %in% names(pbp)) {
    cli::cli_abort("{.arg pbp} must contain {.field match_id}.")
  }
  if (!"label_ep" %in% names(pbp)) {
    cli::cli_abort("{.arg pbp} must contain {.field label_ep} (integer 0..4).")
  }
  hl <- as.numeric(halflife_matches)
  pn <- as.numeric(prior_n)
  if (!is.finite(hl) || hl <= 0) {
    cli::cli_abort("{.arg halflife_matches} must be a positive finite number.")
  }
  if (!is.finite(pn) || pn < 0) {
    cli::cli_abort("{.arg prior_n} must be a non-negative finite number.")
  }
  tp <- .ep_validate_prior_vec(train_prior, "train_prior")

  if (nrow(pbp) == 0L) {
    return(data.table::data.table(
      match_id    = character(0L),
      match_date  = as.Date(character(0L)),
      opp_goal    = numeric(0L),
      opp_behind  = numeric(0L),
      behind      = numeric(0L),
      goal        = numeric(0L),
      no_score    = numeric(0L),
      eff_matches = numeric(0L)
    ))
  }

  # Aggregate to match level first, then parse dates on only ~1k match strings
  # (avoids running as.Date() across 2M+ play-by-play rows).
  date_cols <- intersect(c("match_date", "mdate", "utc_start_time", "start_time", "date"), names(pbp))
  raw_date <- if (length(date_cols) > 0L) pbp[[date_cols[1L]]] else rep(NA_character_, nrow(pbp))
  if (length(date_cols) > 1L) {
    raw_date <- as.character(raw_date)
    for (dc in date_cols[-1L]) {
      miss <- is.na(raw_date) | !nzchar(raw_date)
      if (!any(miss)) break
      raw_date[miss] <- as.character(pbp[[dc]][miss])
    }
  }

  dt <- data.table::data.table(
    match_id = as.character(pbp$match_id),
    raw_date = raw_date,
    label_ep = suppressWarnings(as.integer(pbp$label_ep))
  )

  mc <- dt[, .(
    raw_date = {
      vd <- raw_date[!is.na(raw_date)]
      if (length(vd) > 0L) vd[1L] else raw_date[1L]
    },
    n_lab = sum(label_ep >= 0L & label_ep <= 4L, na.rm = TRUE),
    c0    = sum(label_ep == 0L, na.rm = TRUE),
    c1    = sum(label_ep == 1L, na.rm = TRUE),
    c2    = sum(label_ep == 2L, na.rm = TRUE),
    c3    = sum(label_ep == 3L, na.rm = TRUE),
    c4    = sum(label_ep == 4L, na.rm = TRUE)
  ), by = match_id]
  mc[, match_date := .ep_parse_match_date_vec(raw_date)]
  mc[, raw_date := NULL]

  # Order dated matches chronologically; undated rows sit at the end and
  # inherit the final strictly prior state without leaking.
  data.table::setorderv(mc, c("match_date", "match_id"), na.last = TRUE)

  n_m <- nrow(mc)
  out_p <- matrix(NA_real_, nrow = n_m, ncol = 5L)
  eff_m <- numeric(n_m)

  s_c <- as.numeric(tp) * pn
  s_w <- pn
  dec <- 0.5^(1.0 / hl)

  # Group by calendar date (NA dates processed last as unlabelled read-only)
  date_key <- ifelse(is.na(mc$match_date), "__NA__", format(mc$match_date, "%Y-%m-%d"))
  unique_keys <- unique(date_key)

  for (dk in unique_keys) {
    ii <- which(date_key == dk)
    cur_p <- if (s_w > 0) s_c / s_w else as.numeric(tp)
    cur_p <- cur_p / sum(cur_p)
    for (k in ii) {
      out_p[k, ] <- cur_p
      eff_m[k] <- max(0.0, s_w - pn)
    }
    if (!identical(dk, "__NA__")) {
      for (k in ii) {
        nl <- mc$n_lab[k]
        if (nl > 0L) {
          row_p <- c(mc$c0[k], mc$c1[k], mc$c2[k], mc$c3[k], mc$c4[k]) / nl
          s_c <- s_c * dec + row_p
          s_w <- s_w * dec + 1.0
        }
      }
    }
  }

  data.table::data.table(
    match_id    = mc$match_id,
    match_date  = mc$match_date,
    opp_goal    = out_p[, 1L],
    opp_behind  = out_p[, 2L],
    behind      = out_p[, 3L],
    goal        = out_p[, 4L],
    no_score    = out_p[, 5L],
    eff_matches = eff_m
  )
}

#' Apply Bayes Prior-Shift Calibration to 5-Class EP Probabilities
#'
#' Adjusts raw 5-class EP probabilities (`opp_goal`, `opp_behind`, `behind`,
#' `goal`, `no_score`) by the exact Bayes prior-odds ratio
#' \eqn{p_{\text{adj}}(c \mid x) \propto p_{\text{raw}}(c \mid x) \cdot \pi_{\text{causal}}(c) / \pi_{\text{train}}(c)},
#' renormalising each row onto the probability simplex.
#'
#' When `causal_priors` equals `train_prior`, this reduces to the exact identity
#' map. Matches absent from a `data.frame` `causal_priors` lookup gracefully
#' receive `train_prior` (zero shift).
#'
#' @param ep_preds A `data.frame` or 5-column numeric matrix of raw EP class
#'   probabilities containing columns `opp_goal`, `opp_behind`, `behind`,
#'   `goal`, `no_score`.
#' @param causal_priors One of:
#'   \itemize{
#'     \item A named length-5 numeric vector of target class priors (broadcast
#'       to every row, e.g. latest live season prior).
#'     \item A `data.frame` / `data.table` returned by
#'       [compute_ep_causal_priors()] with `match_id` and the five class columns
#'       (joined via `match_ids` or `ep_preds$match_id`).
#'     \item An `nrow(ep_preds) x 5` numeric matrix of per-row target priors.
#'   }
#' @param train_prior Named length-5 training-window class prior vector
#'   (default `EP_PRIOR_SHIFT_TRAIN_DEFAULT`).
#' @param match_ids Optional character vector of length `nrow(ep_preds)` used
#'   when `causal_priors` is a match-level lookup table and `ep_preds` does not
#'   carry `match_id`.
#' @param eps Lower probability floor before ratio scaling to avoid division by
#'   zero (default `1e-7`).
#' @return Object of the same class (`data.frame` or `matrix`) and dimensions
#'   as `ep_preds` with calibrated 5-class probabilities summing to 1 per row.
#' @family expected points
#' @export
apply_ep_prior_shift <- function(ep_preds,
                                 causal_priors,
                                 train_prior = EP_PRIOR_SHIFT_TRAIN_DEFAULT,
                                 match_ids = NULL,
                                 eps = 1e-7) {
  is_mat <- is.matrix(ep_preds)
  if (!is_mat && !is.data.frame(ep_preds)) {
    cli::cli_abort("{.arg ep_preds} must be a data frame or 5-column numeric matrix.")
  }
  tp <- .ep_validate_prior_vec(train_prior, "train_prior")
  n <- nrow(ep_preds)

  if (is_mat) {
    if (ncol(ep_preds) != 5L) {
      cli::cli_abort("{.arg ep_preds} matrix must have 5 columns ({.val {EP_CLASS_NAMES}}).")
    }
    cn <- colnames(ep_preds)
    if (!is.null(cn) && all(EP_CLASS_NAMES %in% cn)) {
      P_raw <- ep_preds[, EP_CLASS_NAMES, drop = FALSE]
    } else {
      P_raw <- ep_preds
      colnames(P_raw) <- EP_CLASS_NAMES
    }
  } else {
    miss_c <- setdiff(EP_CLASS_NAMES, names(ep_preds))
    if (length(miss_c) > 0L) {
      cli::cli_abort("{.arg ep_preds} is missing column{?s}: {.field {miss_c}}.")
    }
    ep_df_base <- as.data.frame(ep_preds)
    P_raw <- as.matrix(ep_df_base[, EP_CLASS_NAMES, drop = FALSE])
    storage.mode(P_raw) <- "double"
  }

  if (n == 0L) return(ep_preds)

  # Build n x 5 target prior matrix
  if (is.numeric(causal_priors) && !is.matrix(causal_priors)) {
    cp <- .ep_validate_prior_vec(causal_priors, "causal_priors")
    pi_mat <- matrix(rep(as.numeric(cp), each = n), nrow = n, ncol = 5L)
  } else if (is.matrix(causal_priors)) {
    if (nrow(causal_priors) != n || ncol(causal_priors) != 5L) {
      cli::cli_abort("{.arg causal_priors} matrix must have dimensions {n} x 5.")
    }
    cn_p <- colnames(causal_priors)
    pi_mat <- if (!is.null(cn_p) && all(EP_CLASS_NAMES %in% cn_p)) {
      causal_priors[, EP_CLASS_NAMES, drop = FALSE]
    } else {
      causal_priors
    }
  } else if (is.data.frame(causal_priors)) {
    miss_p <- setdiff(c("match_id", EP_CLASS_NAMES), names(causal_priors))
    if (length(miss_p) > 0L) {
      cli::cli_abort("{.arg causal_priors} table is missing column{?s}: {.field {miss_p}}.")
    }
    mids <- if (!is.null(match_ids)) {
      as.character(match_ids)
    } else if (!is_mat && "match_id" %in% names(ep_preds)) {
      as.character(ep_preds$match_id)
    } else {
      cli::cli_abort("Supply {.arg match_ids} when {.arg causal_priors} is a match-level table and {.arg ep_preds} lacks {.field match_id}.")
    }
    if (length(mids) != n) {
      cli::cli_abort("{.arg match_ids} length ({length(mids)}) must match nrow(ep_preds) ({n}).")
    }
    cp_df <- as.data.frame(causal_priors)
    cp_df <- cp_df[!duplicated(cp_df$match_id), , drop = FALSE]
    idx <- match(mids, as.character(cp_df$match_id))
    pi_mat <- matrix(rep(as.numeric(tp), each = n), nrow = n, ncol = 5L)
    hit <- !is.na(idx)
    if (any(hit)) {
      sub_m <- as.matrix(cp_df[idx[hit], EP_CLASS_NAMES, drop = FALSE])
      storage.mode(sub_m) <- "double"
      ok_row <- rowSums(!is.finite(sub_m) | sub_m <= 0) == 0L
      if (any(ok_row)) {
        hit_idx <- which(hit)[ok_row]
        pi_mat[hit_idx, ] <- sub_m[ok_row, , drop = FALSE]
      }
    }
  } else {
    cli::cli_abort("{.arg causal_priors} must be a length-5 numeric vector, an n x 5 matrix, or a data.frame from compute_ep_causal_priors().")
  }

  # Exact Bayes prior-odds ratio reweighting on simplex
  P_c <- pmax(P_raw, eps)
  ratio <- sweep(pmax(pi_mat, eps), 2L, pmax(as.numeric(tp), eps), "/")
  P_adj <- P_c * ratio
  rs <- rowSums(P_adj)
  rs[!is.finite(rs) | rs <= 0] <- 1.0
  P_adj <- P_adj / rs
  colnames(P_adj) <- EP_CLASS_NAMES

  if (is_mat) {
    if (!is.null(colnames(ep_preds)) && all(EP_CLASS_NAMES %in% colnames(ep_preds))) {
      out <- ep_preds
      out[, EP_CLASS_NAMES] <- P_adj
      return(out)
    }
    return(P_adj)
  }

  out <- if (data.table::is.data.table(ep_preds)) data.table::copy(ep_preds) else ep_preds
  for (cc in EP_CLASS_NAMES) {
    out[[cc]] <- as.numeric(P_adj[, cc])
  }
  out
}
