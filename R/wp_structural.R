# Structural (home-frame) win probability model for AFL.
#
# Separates scoreboard + clock + pre-match team strength H(m_home, t_rem, pred_margin)
# from live ball threat, which enters post-hoc via expected next-score EPV shift
# H(m_home + exp_pts * sgn) or the exact 5-outcome next-score EPV mixture
# (no_score, goal +6, behind +1, opp_behind -1, opp_goal -6).
#
# Mirrors panna/R/wp_structural.R (home-frame scoreboard + pre-match strength +
# post-hoc EPV threat) adapted for AFL's 6/1 scoring and 80-minute playing clock.

.WP_STRUCTURAL_AFL_STRENGTH <- c("pred_margin")

#' Join pre-match team strength onto AFL play-by-play data
#'
#' Adds \code{pred_margin} (expected pre-match home margin in points, home minus
#' away, computed BEFORE the match) to \code{pbp} by \code{match_id}, for
#' \code{\link{train_wp_structural}} and \code{\link{predict_wp_structural}}.
#' Matches with no pre-match prediction are reported and, by default, dropped
#' rather than silently filled with 0.
#'
#' @param pbp Play-by-play data frame or data.table containing \code{match_id}.
#' @param match_preds Data frame with \code{match_id} and \code{pred_margin}
#'   (or \code{pred_score_diff}).
#' @param min_coverage Abort when fewer than this fraction of matches have a
#'   pre-match margin (default 0.95).
#' @param drop_missing Drop rows with missing \code{pred_margin} (default
#'   \code{TRUE}).
#'
#' @return \code{pbp} as a data.table with a numeric \code{pred_margin} column.
#' @family win probability
#' @export
add_wp_prematch_strength <- function(pbp, match_preds, min_coverage = 0.95,
                                     drop_missing = TRUE) {
  dt <- data.table::copy(data.table::as.data.table(pbp))
  mp <- data.table::as.data.table(match_preds)

  if (!"match_id" %in% names(dt)) {
    cli::cli_abort("{.arg pbp} must contain {.val match_id}.")
  }
  if (!"match_id" %in% names(mp)) {
    cli::cli_abort("{.arg match_preds} must contain {.val match_id}.")
  }

  mcol <- intersect(c("pred_margin", "pred_score_diff"), names(mp))[1]
  if (is.na(mcol)) {
    cli::cli_abort("{.arg match_preds} needs {.val pred_margin} or {.val pred_score_diff}.")
  }

  mp_clean <- unique(
    mp[!is.na(get(mcol)), .(match_id = as.character(match_id),
                            pred_margin = as.numeric(get(mcol)))],
    by = "match_id"
  )
  dt[, .mid_chr := as.character(match_id)]
  if ("pred_margin" %in% names(dt)) dt[, pred_margin := NULL]
  dt[mp_clean, pred_margin := i.pred_margin, on = c(".mid_chr" = "match_id")]
  dt[, .mid_chr := NULL]

  n_m <- data.table::uniqueN(dt$match_id)
  miss <- unique(dt$match_id[is.na(dt$pred_margin)])
  cov <- if (n_m > 0L) 1 - length(miss) / n_m else 0
  if (length(miss) > 0L) {
    cli::cli_alert_warning(
      "No pre-match strength for {length(miss)} of {n_m} match{?es} ({round(100 * cov, 1)}% covered){if (drop_missing) '; their rows are dropped' else ''}."
    )
  }
  if (cov < min_coverage) {
    cli::cli_abort(
      "Pre-match strength covers only {round(100 * cov, 1)}% of matches (need {round(100 * min_coverage)}%)."
    )
  }
  if (isTRUE(drop_missing)) dt <- dt[!is.na(pred_margin)]
  dt
}

# Build physics-informed home-frame feature matrix for XGBoost structural WP.
.wp_structural_afl_matrix <- function(m_home, rem_sec, period, pred_margin,
                                      home_has_ball = NULL) {
  rem_min <- pmax(as.numeric(rem_sec) / 60, 0.25)
  frac_rem <- pmin(pmax(as.numeric(rem_sec) / AFL_PLAY_GAME_SECONDS, 0), 1)
  exp_final <- as.numeric(m_home) + as.numeric(pred_margin) * frac_rem
  score_z <- as.numeric(m_home) / sqrt(rem_min)
  margin_z <- exp_final / sqrt(rem_min)
  X <- cbind(
    est_match_remaining = as.numeric(rem_sec),
    m_home = as.numeric(m_home),
    period = as.numeric(period),
    pred_margin = as.numeric(pred_margin),
    exp_final_margin = exp_final,
    score_z = score_z,
    margin_z = margin_z
  )
  if (!is.null(home_has_ball)) {
    X <- cbind(X, home_has_ball = as.numeric(home_has_ball))
  }
  X
}

# Smooth Brownian-motion logistic probability H(m_home, rem_sec, pred_margin).
.wp_brownian_eval <- function(par, m_home, rem_sec, pred_margin, home_has_ball = NULL) {
  b0 <- par[["b0"]]
  b1 <- exp(par[["log_b1"]])
  c_pm <- exp(par[["log_c_pm"]])
  eps <- exp(par[["log_eps"]])
  alpha <- stats::plogis(par[["logit_alpha"]])
  pm_pow <- exp(par[["log_pm_pow"]])

  rem_min <- pmax(as.numeric(rem_sec) / 60, 0)
  frac_rem <- pmin(pmax(as.numeric(rem_sec) / AFL_PLAY_GAME_SECONDS, 1e-6), 1)
  denom <- (rem_min + eps)^alpha
  num <- as.numeric(m_home) + c_pm * as.numeric(pred_margin) * (frac_rem^pm_pow)
  eta <- b0 + b1 * (num / denom)
  if (!is.null(home_has_ball) && "b_poss" %in% names(par)) {
    eta <- eta + par[["b_poss"]] * (2 * as.numeric(home_has_ball) - 1)
  }
  stats::plogis(eta)
}

# Fit Brownian-motion logistic parameters via BFGS with analytical gradient.
# For >max_fit_rows, deterministically thins rows evenly across the match-ordered
# dataset (6 parameters are identified to <1e-3 SE on 200k rows).
.fit_wp_brownian <- function(y_home, m_home, rem_sec, pred_margin,
                             home_has_ball = NULL, use_possession = FALSE,
                             max_fit_rows = 200000L) {
  n_all <- length(y_home)
  if (!is.null(max_fit_rows) && is.finite(max_fit_rows) && n_all > max_fit_rows) {
    idx <- unique(as.integer(round(seq(1, n_all, length.out = as.integer(max_fit_rows)))))
    y_home <- y_home[idx]
    m_home <- m_home[idx]
    rem_sec <- rem_sec[idx]
    pred_margin <- pred_margin[idx]
    if (!is.null(home_has_ball)) home_has_ball <- home_has_ball[idx]
  }
  rem_min <- pmax(as.numeric(rem_sec) / 60, 0)
  frac_rem <- pmin(pmax(as.numeric(rem_sec) / AFL_PLAY_GAME_SECONDS, 1e-6), 1)
  log_frac <- log(frac_rem)
  m_h <- as.numeric(m_home)
  pm <- as.numeric(pred_margin)
  y <- as.numeric(y_home)
  n <- length(y)
  poss_sgn <- if (isTRUE(use_possession)) 2 * as.numeric(home_has_ball) - 1 else NULL

  fn <- function(theta) {
    b0 <- theta[1]; b1 <- exp(theta[2]); c_pm <- exp(theta[3])
    eps <- exp(theta[4]); alpha <- stats::plogis(theta[5]); pm_pow <- exp(theta[6])
    fp <- frac_rem^pm_pow
    num <- m_h + c_pm * pm * fp
    denom <- (rem_min + eps)^alpha
    eta <- b0 + b1 * (num / denom)
    if (isTRUE(use_possession)) eta <- eta + theta[7] * poss_sgn
    # Numerically stable binary cross-entropy: mean(log1p(exp(eta)) - y * eta)
    mean(pmax(eta, 0) + log1p(exp(-abs(eta))) - y * eta)
  }

  gr <- function(theta) {
    b0 <- theta[1]; b1 <- exp(theta[2]); c_pm <- exp(theta[3])
    eps <- exp(theta[4]); alpha <- stats::plogis(theta[5]); pm_pow <- exp(theta[6])
    fp <- frac_rem^pm_pow
    pm_term <- c_pm * pm * fp
    num <- m_h + pm_term
    base <- rem_min + eps
    denom <- base^alpha
    z <- num / denom
    eta <- b0 + b1 * z
    if (isTRUE(use_possession)) eta <- eta + theta[7] * poss_sgn
    r <- (stats::plogis(eta) - y) / n

    g_b0 <- sum(r)
    g_log_b1 <- sum(r * b1 * z)
    g_log_c_pm <- sum(r * b1 * (pm_term / denom))
    g_log_eps <- sum(r * b1 * z * (-alpha * eps / base))
    g_logit_alpha <- sum(r * b1 * z * (-log(base) * alpha * (1 - alpha)))
    g_log_pm_pow <- sum(r * b1 * (pm_term * log_frac * pm_pow / denom))
    g <- c(g_b0, g_log_b1, g_log_c_pm, g_log_eps, g_logit_alpha, g_log_pm_pow)
    if (isTRUE(use_possession)) g <- c(g, sum(r * poss_sgn))
    g
  }

  init <- c(0.1, log(0.7), log(1.0), log(0.5), stats::qlogis(0.6), log(1.0))
  pnames <- c("b0", "log_b1", "log_c_pm", "log_eps", "logit_alpha", "log_pm_pow")
  if (isTRUE(use_possession)) {
    init <- c(init, 0)
    pnames <- c(pnames, "b_poss")
  }
  opt <- stats::optim(init, fn = fn, gr = gr, method = "BFGS",
                      control = list(maxit = 100L, reltol = 1e-7))
  par <- stats::setNames(opt$par, pnames)
  list(par = par, train_logloss = opt$value, convergence = opt$convergence)
}

#' Train the AFL structural (home-frame) win probability model
#'
#' Fits \eqn{H = P(\text{home team wins}; \text{draw} = 0.5)} from home score
#' margin, estimated playing time remaining, and pre-match expected home margin
#' (\code{pred_margin}), optionally plus possession indicator
#' (\code{home_has_ball}). Live ball threat is deliberately excluded from the
#' base scoreboard model and applied post-hoc in
#' \code{\link{predict_wp_structural}} via EPV shift or the exact 5-outcome
#' next-score mixture.
#'
#' Two backends are supported:
#' \describe{
#'   \item{\code{"brownian"}}{(Default) Smooth 6-parameter Brownian-motion
#'     logistic model, strictly monotone in both home score margin and pre-match
#'     expected margin with zero tree stair-steps.}
#'   \item{\code{"xgboost"}}{Monotone-constrained gradient boosted trees using
#'     physics-informed scoreboard features (\code{est_match_remaining},
#'     \code{m_home}, \code{period}, \code{pred_margin}, \code{exp_final_margin},
#'     \code{score_z}, \code{margin_z}).}
#' }
#'
#' @param pbp Play-by-play data frame with \code{match_id}, \code{label_wp},
#'   \code{home}, \code{home_points}, \code{away_points},
#'   \code{est_match_remaining}, \code{period}, and \code{pred_margin} (joined
#'   via \code{\link{add_wp_prematch_strength}}).
#' @param method Backend: \code{"brownian"} (default) or \code{"xgboost"}.
#' @param use_possession Logical, whether to include \code{home_has_ball} as a
#'   model feature (default \code{FALSE}).
#' @param nfolds Number of match-grouped cross-validation folds (default 5).
#' @param nrounds,max_depth,eta,min_child_weight,early_stopping_rounds XGBoost
#'   hyperparameters (used only when \code{method = "xgboost"}).
#' @param seed Random seed for match-grouped fold assignment (default 42).
#'
#' @return A list of class \code{torp_wp_structural}.
#' @family win probability
#' @export
train_wp_structural <- function(pbp,
                                method = c("brownian", "xgboost"),
                                use_possession = FALSE,
                                nfolds = 5L,
                                nrounds = 500L,
                                max_depth = 4L,
                                eta = 0.05,
                                min_child_weight = 50L,
                                early_stopping_rounds = 25L,
                                seed = 42L) {
  method <- match.arg(method)
  dt <- data.table::as.data.table(pbp)
  need <- c("match_id", "label_wp", "home", "home_points", "away_points",
            "est_match_remaining", "period", "pred_margin")
  miss <- setdiff(need, names(dt))
  if (length(miss) > 0L) {
    cli::cli_abort("pbp is missing required column{?s} for structural WP: {.val {miss}}.")
  }

  keep <- dt$label_wp %in% c(0, 1) &
    !is.na(dt$pred_margin) &
    !is.na(dt$est_match_remaining) &
    !is.na(dt$home_points) &
    !is.na(dt$away_points) &
    !is.na(dt$home)
  dt <- dt[keep]
  if (nrow(dt) == 0L) {
    cli::cli_abort("No valid labelled rows available to train structural WP.")
  }

  m_home <- as.numeric(dt$home_points - dt$away_points)
  hhb <- as.integer(dt$home == 1L)
  y_home <- data.table::fifelse(hhb == 1L, dt$label_wp, 1 - dt$label_wp)

  um <- unique(dt$match_id)
  nfolds_eff <- min(as.integer(nfolds), length(um))
  set.seed(seed)
  fold_of <- stats::setNames(sample(rep(seq_len(nfolds_eff), length.out = length(um))), um)
  row_fold <- fold_of[as.character(dt$match_id)]
  folds <- lapply(seq_len(nfolds_eff), function(k) which(row_fold == k))

  if (method == "brownian") {
    # 5-fold match-grouped CV logloss
    oof_p <- rep(NA_real_, nrow(dt))
    for (k in seq_len(nfolds_eff)) {
      val_idx <- folds[[k]]
      tr_idx <- which(row_fold != k)
      fit_k <- .fit_wp_brownian(
        y_home[tr_idx], m_home[tr_idx], dt$est_match_remaining[tr_idx],
        dt$pred_margin[tr_idx], if (isTRUE(use_possession)) hhb[tr_idx] else NULL,
        use_possession = use_possession
      )
      oof_p[val_idx] <- .wp_brownian_eval(
        fit_k$par, m_home[val_idx], dt$est_match_remaining[val_idx],
        dt$pred_margin[val_idx], if (isTRUE(use_possession)) hhb[val_idx] else NULL
      )
    }
    oof_c <- pmin(pmax(oof_p, 1e-7), 1 - 1e-7)
    cv_ll <- -mean(y_home * log(oof_c) + (1 - y_home) * log(1 - oof_c))

    fit_full <- .fit_wp_brownian(
      y_home, m_home, dt$est_match_remaining, dt$pred_margin,
      if (isTRUE(use_possession)) hhb else NULL, use_possession = use_possession
    )
    cli::cli_alert_success(
      "AFL structural WP (brownian, use_possession={use_possession}): {nrow(dt)} rows, {length(um)} matches, CV logloss {round(cv_ll, 5)}"
    )
    return(structure(
      list(
        method = "brownian",
        par = fit_full$par,
        use_possession = isTRUE(use_possession),
        cv_logloss = cv_ll,
        train_logloss = fit_full$train_logloss,
        n_rows = nrow(dt),
        n_matches = length(um),
        type = "structural"
      ),
      class = c("torp_wp_structural", "list")
    ))
  }

  # XGBoost backend
  if (!requireNamespace("xgboost", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg xgboost} required for method = 'xgboost'.")
  }
  X <- .wp_structural_afl_matrix(
    m_home, dt$est_match_remaining, dt$period, dt$pred_margin,
    if (isTRUE(use_possession)) hhb else NULL
  )
  mono <- if (isTRUE(use_possession)) "(0,1,0,1,1,1,1,0)" else "(0,1,0,1,1,1,1)"
  params <- list(
    booster = "gbtree",
    objective = "binary:logistic",
    eval_metric = "logloss",
    tree_method = "hist",
    max_depth = max_depth,
    eta = eta,
    subsample = 0.8,
    colsample_bytree = 0.8,
    min_child_weight = min_child_weight,
    monotone_constraints = mono
  )
  dtrain <- xgboost::xgb.DMatrix(X, label = y_home)
  set.seed(seed)
  cv <- xgboost::xgb.cv(
    params = params, data = dtrain, nrounds = nrounds, folds = folds,
    early_stopping_rounds = early_stopping_rounds, verbose = 0
  )
  ll <- cv$evaluation_log[["test_logloss_mean"]]
  best <- which.min(ll)
  set.seed(seed)
  model <- xgboost::xgb.train(params = params, data = dtrain, nrounds = best, verbose = 0)
  cli::cli_alert_success(
    "AFL structural WP (xgboost, use_possession={use_possession}): {nrow(dt)} rows, {length(um)} matches, nrounds {best}, CV logloss {round(min(ll), 5)}"
  )
  structure(
    list(
      method = "xgboost",
      model = model,
      feature_names = colnames(X),
      use_possession = isTRUE(use_possession),
      cv_logloss = min(ll),
      optimal_nrounds = best,
      n_rows = nrow(dt),
      n_matches = length(um),
      type = "structural"
    ),
    class = c("torp_wp_structural", "list")
  )
}

#' Predict possession-team win probability from a structural WP model
#'
#' Evaluates the home-frame scoreboard + pre-match strength model and layers
#' live ball threat post-hoc, returning win probability from the possession
#' team's perspective.
#'
#' @param wp_model A model returned by \code{\link{train_wp_structural}}.
#' @param pbp Play-by-play data frame with \code{home}, \code{home_points},
#'   \code{away_points}, \code{est_match_remaining}, \code{period},
#'   \code{pred_margin}, plus EPV columns required by \code{threat_mode}.
#' @param threat_mode How live ball threat enters:
#'   \describe{
#'     \item{\code{"epv_shift"}}{(Default) Evaluates \eqn{H(m + \text{exp\_pts} \cdot s)}
#'       where \eqn{s = +1} if home has possession and \eqn{-1} if away.}
#'     \item{\code{"exact5"}}{Exact 5-outcome next-score EPV mixture over
#'       \code{no_score}, \code{goal} (+6), \code{behind} (+1),
#'       \code{opp_behind} (-1), and \code{opp_goal} (-6).}
#'     \item{\code{"board_only"}}{Scoreboard + clock + pre-match strength only.}
#'   }
#' @param team_agnostic Logical, default \code{FALSE}. When \code{TRUE}, sets
#'   \code{pred_margin = 0} (even-strength teams view for neutral WPA).
#'
#' @return Numeric vector of possession-team win probabilities between 0 and 1.
#' @family win probability
#' @export
predict_wp_structural <- function(wp_model,
                                  pbp,
                                  threat_mode = c("epv_shift", "exact5", "board_only"),
                                  team_agnostic = FALSE) {
  if (!inherits(wp_model, "torp_wp_structural")) {
    cli::cli_abort("{.arg wp_model} must be a {.cls torp_wp_structural} object.")
  }
  threat_mode <- match.arg(threat_mode)
  dt <- data.table::as.data.table(pbp)

  need <- c("home", "home_points", "away_points", "est_match_remaining", "period")
  if (!isTRUE(team_agnostic)) need <- c(need, "pred_margin")
  miss <- setdiff(need, names(dt))
  if (length(miss) > 0L) {
    cli::cli_abort("pbp is missing required column{?s}: {.val {miss}}.")
  }

  m_home <- as.numeric(dt$home_points - dt$away_points)
  rem_sec <- as.numeric(dt$est_match_remaining)
  per <- as.numeric(dt$period)
  hhb <- as.integer(dt$home == 1L)
  pm <- if (isTRUE(team_agnostic)) rep(0, nrow(dt)) else as.numeric(dt$pred_margin)
  if (!isTRUE(team_agnostic)) {
    n_na_pm <- sum(is.na(pm))
    if (n_na_pm > 0L) {
      cli::cli_alert_warning("{n_na_pm} row{?s} with NA pred_margin scored at team-neutral pred_margin = 0.")
      pm[is.na(pm)] <- 0
    }
  }
  sgn <- data.table::fifelse(hhb == 1L, 1, -1)

  eval_H <- function(m_vec) {
    if (identical(wp_model$method, "brownian")) {
      .wp_brownian_eval(
        wp_model$par, m_vec, rem_sec, pm,
        if (isTRUE(wp_model$use_possession)) hhb else NULL
      )
    } else {
      X <- .wp_structural_afl_matrix(
        m_vec, rem_sec, per, pm,
        if (isTRUE(wp_model$use_possession)) hhb else NULL
      )
      as.vector(stats::predict(wp_model$model, X))
    }
  }

  to_poss <- function(h) data.table::fifelse(hhb == 1L, h, 1 - h)

  if (threat_mode == "board_only") {
    p <- to_poss(eval_H(m_home))
  } else if (threat_mode == "epv_shift") {
    if (!"exp_pts" %in% names(dt)) {
      cli::cli_abort("threat_mode = 'epv_shift' requires {.val exp_pts} in {.arg pbp}.")
    }
    e <- as.numeric(dt$exp_pts)
    n_na <- sum(is.na(e))
    if (n_na > 0L) {
      cli::cli_alert_warning("{n_na} row{?s} with NA exp_pts scored on scoreboard alone.")
      e[is.na(e)] <- 0
    }
    p <- to_poss(eval_H(m_home + e * sgn))
  } else {
    ep_cols <- c("no_score", "goal", "behind", "opp_behind", "opp_goal")
    miss_ep <- setdiff(ep_cols, names(dt))
    if (length(miss_ep) > 0L) {
      cli::cli_abort("threat_mode = 'exact5' requires EPV probability column{?s}: {.val {miss_ep}}.")
    }
    h0 <- to_poss(eval_H(m_home))
    hg <- to_poss(eval_H(m_home + 6 * sgn))
    hb <- to_poss(eval_H(m_home + 1 * sgn))
    hob <- to_poss(eval_H(m_home - 1 * sgn))
    hog <- to_poss(eval_H(m_home - 6 * sgn))
    p <- dt$no_score * h0 + dt$goal * hg + dt$behind * hb +
      dt$opp_behind * hob + dt$opp_goal * hog
  }

  pmax(pmin(p, 1), 0)
}
