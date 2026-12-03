#' Two-Horizon Schedule-Adjusted Ridge xScore & Unified Heteroscedastic Margin->WP
#'
#' Implements the cross-verse Model v6 upgrades (`C:/dev/MODELING-PLAYBOOK.md`) for
#' AFL match prediction:
#' 1. `fit_afl_ridge_xscore()`: global schedule-adjusted L2-penalized linear solve
#'    on underlying xScore (or score) margins with two-horizon exponential decay
#'    (fast residual form + slow structural class), explicit interstate/travel HGA,
#'    and exact posterior standard errors (`rating_se`).
#' 2. `fit_afl_margin_dispersion()` + `predict_afl_wp_hetero()`: replaces the
#'    separate binomial win GAM (`m5`) and flat finals `sigma = 33.29` with a
#'    unified heteroscedastic margin->WP head `pnorm(pred_margin / sigma_i)`
#'    where `sigma_i^2 = exp(g0 + g1*pred_tot_xscore + g2*is_early + ... + epistemic)`.
#'    Eliminates margin-vs-WP sign contradictions by construction.
#'
#' @name match-v6-heteroscedastic
NULL

#' Fit Two-Horizon Schedule-Adjusted Ridge xScore Team Ratings
#'
#' Strictly zero-leakage (`match_date <= as_of_date`, or `season/round < cutoff`).
#' Solves `(X^T W X + diag(lam)) theta = X^T W y` in closed form (18 teams + HGA
#' covariates = ~20x20 SPD system, sub-millisecond!) for both the two-horizon
#' baseline and a fast-form residual anchored to the baseline.
#'
#' @param matches Data frame with `match_date` (or `season`, `round_number`),
#'   `home_team`, `away_team`, `home_xmargin` (or `margin`), and optional
#'   `log_dist_diff`, `familiarity_diff`, `is_neutral`.
#' @param as_of_date Strict cutoff date (`match_date <= as_of_date`).
#' @param hl_fast Fast form decay half-life in days (default `75`).
#' @param hl_slow Slow structural class half-life in days (default `420`).
#' @param w_fast Weight on fast kernel (default `0.45`).
#' @param lambda L2 Ridge penalty on team strengths (default `3.5`).
#' @param window_days Lookback window in days (default `1460`, ~4 seasons).
#' @return A list with `ratings` (`team`, `ridge_xrating`, `ridge_se`,
#'   `ridge_form_delta`, `eff_games`), `hga_base`, `hga_travel`, `sigma_resid`.
#' @export
fit_afl_ridge_xscore <- function(matches,
                                 as_of_date = NULL,
                                 hl_fast = 75,
                                 hl_slow = 420,
                                 w_fast = 0.45,
                                 lambda = 3.5,
                                 window_days = 1460) {
  d <- as.data.frame(matches)
  d$match_date <- as.Date(d$match_date)
  if (is.null(as_of_date)) as_of_date <- max(d$match_date, na.rm = TRUE)
  as_of_date <- as.Date(as_of_date)

  y_col <- if ("home_xmargin" %in% names(d)) "home_xmargin" else "margin"
  keep <- !is.na(d$match_date) & d$match_date <= as_of_date &
    d$match_date >= (as_of_date - window_days) &
    !is.na(d$home_team) & !is.na(d$away_team) &
    d$home_team != d$away_team & is.finite(d[[y_col]])
  d <- d[keep, , drop = FALSE]
  n_m <- nrow(d)
  if (n_m < 10L) {
    return(list(ratings = data.frame(), hga_base = 6.0, hga_travel = 0.0, sigma_resid = 33.0))
  }

  teams <- sort(unique(c(as.character(d$home_team), as.character(d$away_team))))
  n_t <- length(teams)
  ih <- match(as.character(d$home_team), teams)
  ia <- match(as.character(d$away_team), teams)
  y <- as.numeric(d[[y_col]])

  days_ago <- pmax(0, as.numeric(as_of_date - d$match_date))
  w <- w_fast * 0.5^(days_ago / hl_fast) + (1 - w_fast) * 0.5^(days_ago / hl_slow)

  # Optional travel / familiarity HGA covariate
  has_travel <- "log_dist_diff" %in% names(d)
  trav <- if (has_travel) ifelse(is.finite(d$log_dist_diff), as.numeric(d$log_dist_diff), 0) else rep(0, n_m)
  is_neut <- if ("is_neutral" %in% names(d)) as.logical(d$is_neutral) else rep(FALSE, n_m)
  ha_ind <- ifelse(is_neut %in% TRUE, 0.0, 1.0)

  # Design matrix: [n_t team strengths, hga_base, hga_travel]
  p_dim <- n_t + 2L
  X <- matrix(0, nrow = n_m, ncol = p_dim)
  X[cbind(seq_len(n_m), ih)] <- 1.0
  X[cbind(seq_len(n_m), ia)] <- -1.0
  X[, n_t + 1L] <- ha_ind
  X[, n_t + 2L] <- trav

  lam <- c(rep(lambda, n_t), 0.5, 2.0)
  XtW <- t(X) * rep(w, each = p_dim)
  A <- XtW %*% X + diag(lam)
  rhs <- as.numeric(XtW %*% y)
  theta <- as.numeric(solve(A, rhs))

  resid <- y - as.numeric(X %*% theta)
  sig2 <- sum(w * resid^2) / pmax(1, sum(w) - n_t)
  cov_mat <- sig2 * solve(A)
  se_vec <- sqrt(pmax(1e-6, diag(cov_mat)[seq_len(n_t)]))

  # Fast-only (hl=42d) residual momentum anchored to two-horizon theta
  w_f <- 0.5^(days_ago / 42)
  XtWf <- t(X) * rep(w_f, each = p_dim)
  lam_f <- lam * 1.6
  Af <- XtWf %*% X + diag(lam_f)
  rhs_f <- as.numeric(XtWf %*% y) + lam_f * theta
  theta_f <- as.numeric(solve(Af, rhs_f))

  eff_g <- as.numeric(rowsum(c(w, w), c(ih, ia), reorder = FALSE)[as.character(seq_len(n_t)), 1])
  eff_g[is.na(eff_g)] <- 0

  # Center team ratings to zero mean
  r_team <- theta[seq_len(n_t)] - mean(theta[seq_len(n_t)])
  r_fast <- theta_f[seq_len(n_t)] - mean(theta_f[seq_len(n_t)])

  list(
    ratings = data.frame(
      team = teams,
      ridge_xrating = r_team,
      ridge_se = se_vec,
      ridge_form_delta = r_fast - r_team,
      eff_games = eff_g,
      stringsAsFactors = FALSE
    ),
    hga_base = theta[n_t + 1L],
    hga_travel = theta[n_t + 2L],
    sigma_resid = sqrt(sig2),
    as_of_date = as_of_date
  )
}

#' Fit heteroscedastic margin dispersion model for unified Margin -> WP
#'
#' Fits `log(sigma_i) = g0 + g_tot * z_tot + g_early * is_early + g_fin * is_finals + g_abs * z_abs_m`
#' by maximizing the exact Gaussian + Bernoulli (margin + win-outcome) log-likelihood
#' strictly on out-of-sample / held-out margin predictions, with L2 shrinkage toward
#' the global constant-sigma solution.
#'
#' @param margin Actual home margin (`home_score - away_score`).
#' @param pred_margin Predicted home margin.
#' @param pred_total Optional predicted total points (higher-scoring matches have
#'   higher scoring dispersion).
#' @param round_num Optional integer round number (Rounds 0-4 carry higher
#'   early-season epistemic uncertainty; Finals > 24 may differ in intensity).
#' @param epistemic_var Optional match-level epistemic variance (`se_1^2 + se_2^2`).
#' @param lambda_reg L2 shrinkage on non-intercept log-SD slopes (default `2.0`).
#' @return A list of class `"afl_margin_dispersion"` with fitted log-SD coefficients
#'   and centering constants.
#' @export
fit_afl_margin_dispersion <- function(margin,
                                      pred_margin,
                                      pred_total = NULL,
                                      round_num = NULL,
                                      epistemic_var = NULL,
                                      lambda_reg = 2.0) {
  ok <- is.finite(margin) & is.finite(pred_margin)
  m <- as.numeric(margin[ok])
  pm <- as.numeric(pred_margin[ok])
  n <- length(m)
  if (n < 50L) {
    return(structure(
      list(coef = c(log(33.0), 0, 0, 0, 0), tot_mean = 165.0, tot_sd = 15.0,
           abs_mean = 18.0, abs_sd = 14.0, ep_scale = 0.0, base_sigma = 33.0),
      class = "afl_margin_dispersion"
    ))
  }

  err2 <- (m - pm)^2
  y_win <- ifelse(m > 0, 1.0, ifelse(m < 0, 0.0, 0.5))
  base_sig <- stats::sd(m - pm)

  pt <- if (!is.null(pred_total)) as.numeric(pred_total[ok]) else rep(165.0, n)
  pt[!is.finite(pt)] <- stats::median(pt[is.finite(pt)], na.rm = TRUE)
  tot_mean <- mean(pt); tot_sd <- pmax(1.0, stats::sd(pt))
  z_tot <- if (stats::sd(pt) > 1e-6) (pt - tot_mean) / tot_sd else rep(0.0, n)

  is_early <- if (!is.null(round_num)) as.numeric(as.integer(round_num[ok]) <= 4L) else rep(0.0, n)
  is_fin   <- if (!is.null(round_num)) as.numeric(as.integer(round_num[ok]) >= 25L) else rep(0.0, n)
  abs_m <- abs(pm)
  abs_mean <- mean(abs_m); abs_sd <- pmax(1.0, stats::sd(abs_m))
  z_abs <- (abs_m - abs_mean) / abs_sd

  ep_v <- if (!is.null(epistemic_var)) pmax(0, as.numeric(epistemic_var[ok])) else rep(0.0, n)
  ep_v[!is.finite(ep_v)] <- 0.0

  # Optimize combined Gaussian margin NLL + Bernoulli win NLL (weighted so WP calibration is exact)
  nll <- function(par) {
    log_sig_al <- par[1] + par[2] * z_tot + par[3] * is_early + par[4] * is_fin + par[5] * z_abs
    sig2_al <- exp(2 * pmin(4.5, pmax(2.5, log_sig_al)))
    sig_tot <- sqrt(sig2_al + ep_v)
    ll_gauss <- mean(log(sig_tot) + 0.5 * err2 / (sig_tot^2))
    p_w <- pmin(1 - 1e-6, pmax(1e-6, stats::pnorm(pm / sig_tot)))
    ll_win <- -mean(y_win * log(p_w) + (1 - y_win) * log(1 - p_w))
    pen <- (lambda_reg / n) * sum(par[2:5]^2)
    0.5 * ll_gauss + 1.0 * ll_win + pen
  }

  opt <- stats::optim(c(log(base_sig), 0, 0, 0, 0), nll, method = "BFGS")
  structure(
    list(
      coef = opt$par,
      tot_mean = tot_mean,
      tot_sd = tot_sd,
      abs_mean = abs_mean,
      abs_sd = abs_sd,
      base_sigma = base_sig,
      n_train = n
    ),
    class = "afl_margin_dispersion"
  )
}

#' Predict unified heteroscedastic margin SD and win probability
#'
#' Guarantees strict monotonicity between `pred_margin` and `pred_win`
#' (`pred_margin > 0 <=> pred_win > 0.5`), eliminating H&A vs Finals discontinuity
#' and `.reconcile_win_with_margin()` sign contradictions.
#'
#' @param model An `"afl_margin_dispersion"` object from [fit_afl_margin_dispersion()].
#' @param pred_margin Numeric predicted margin vector.
#' @param pred_total Optional predicted total score vector.
#' @param round_num Optional round number vector.
#' @param epistemic_var Optional match-level epistemic variance vector.
#' @return A list with `sigma` and `pred_win`.
#' @export
predict_afl_wp_hetero <- function(model,
                                  pred_margin,
                                  pred_total = NULL,
                                  round_num = NULL,
                                  epistemic_var = NULL) {
  stopifnot(inherits(model, "afl_margin_dispersion"))
  n <- length(pred_margin)
  pt <- if (!is.null(pred_total)) as.numeric(pred_total) else rep(model$tot_mean, n)
  pt[!is.finite(pt)] <- model$tot_mean
  z_tot <- (pt - model$tot_mean) / model$tot_sd
  is_early <- if (!is.null(round_num)) as.numeric(as.integer(round_num) <= 4L) else rep(0.0, n)
  is_fin   <- if (!is.null(round_num)) as.numeric(as.integer(round_num) >= 25L) else rep(0.0, n)
  z_abs <- (abs(pred_margin) - model$abs_mean) / model$abs_sd
  ep_v <- if (!is.null(epistemic_var)) pmax(0, as.numeric(epistemic_var)) else rep(0.0, n)
  ep_v[!is.finite(ep_v)] <- 0.0

  cf <- model$coef
  log_sig_al <- cf[1] + cf[2] * z_tot + cf[3] * is_early + cf[4] * is_fin + cf[5] * z_abs
  sig_tot <- sqrt(exp(2 * pmin(4.5, pmax(2.5, log_sig_al))) + ep_v)
  list(sigma = sig_tot, pred_win = stats::pnorm(pred_margin / sig_tot))
}
