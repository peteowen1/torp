# ==============================================================================
# candidate.R (EDITABLE during overnight autoresearch)
# H3: Late-Season (R17-R24) Shrinkage & Dead-Rubber Uncertainty
#   eta = lgt + c1 * (is_late * lgt) + c2 * (is_late * cont4_z) + c3 * (is_late * rook_z)
#   L2-regularized strictly via 2022-2024 leave-one-season-out CV.
# ==============================================================================

fit_candidate <- function(train_df) {
  clip_p <- function(p) pmin(1 - 1e-6, pmax(1e-6, as.numeric(p)))
  df <- data.table::as.data.table(train_df)

  resid <- df$actual_margin - df$pred_margin
  margin_sd <- stats::sd(resid, na.rm = TRUE)
  if (!is.finite(margin_sd) || margin_sd <= 1.0) margin_sd <- 33.0

  c4_mu <- mean(df$cont4_diff, na.rm = TRUE); if (!is.finite(c4_mu)) c4_mu <- 0.0
  c4_sd <- stats::sd(df$cont4_diff, na.rm = TRUE); if (!is.finite(c4_sd) || c4_sd < 1e-6) c4_sd <- 1.0
  rk_mu <- mean(df$rook_diff, na.rm = TRUE);  if (!is.finite(rk_mu)) rk_mu <- 0.0
  rk_sd <- stats::sd(df$rook_diff, na.rm = TRUE);  if (!is.finite(rk_sd) || rk_sd < 1e-6) rk_sd <- 1.0

  build_X <- function(d) {
    lgt <- stats::qlogis(clip_p(d$pred_win))
    rn  <- as.numeric(d$round_num)
    is_late <- as.numeric(is.finite(rn) & rn >= 17 & rn <= 24)
    c4 <- as.numeric(d$cont4_diff); c4[!is.finite(c4)] <- c4_mu
    rk <- as.numeric(d$rook_diff);  rk[!is.finite(rk)] <- rk_mu
    c4_z <- (c4 - c4_mu) / c4_sd
    rk_z <- (rk - rk_mu) / rk_sd
    list(
      lgt = lgt,
      X = cbind(is_late * lgt, is_late * c4_z, is_late * rk_z)
    )
  }

  bin <- df[y %in% c(0, 1) & is.finite(pred_win)]
  yb  <- as.numeric(bin$y)
  bx  <- build_X(bin)
  seasons <- sort(unique(bin$season))

  fit_beta <- function(lgt_tr, X_tr, y_tr, lam) {
    n <- length(y_tr)
    obj <- function(b) {
      eta <- lgt_tr + as.numeric(X_tr %*% b)
      mean(log1p(exp(eta)) - y_tr * eta) + (lam / n) * sum(b^2)
    }
    grad <- function(b) {
      eta <- lgt_tr + as.numeric(X_tr %*% b)
      r <- (stats::plogis(eta) - y_tr) / n
      as.numeric(crossprod(X_tr, r)) + 2.0 * (lam / n) * b
    }
    stats::optim(rep(0, ncol(X_tr)), obj, grad, method = "BFGS")$par
  }

  lam_grid <- c(0.5, 2, 5, 12, 30, 80, 200, 500)
  cv_ll <- vapply(lam_grid, function(lam) {
    oof_p <- numeric(nrow(bin))
    for (s in seasons) {
      tr <- bin$season != s
      va <- bin$season == s
      b  <- fit_beta(bx$lgt[tr], bx$X[tr, , drop = FALSE], yb[tr], lam)
      oof_p[va] <- clip_p(stats::plogis(bx$lgt[va] + as.numeric(bx$X[va, , drop = FALSE] %*% b)))
    }
    mean(-(yb * log(oof_p) + (1 - yb) * log(1 - oof_p)))
  }, numeric(1L))

  best_idx <- which.min(cv_ll)
  best_lam <- lam_grid[best_idx]
  beta_full <- fit_beta(bx$lgt, bx$X, yb, best_lam)

  base_cv_ll <- mean(-(yb * log(clip_p(bin$pred_win)) + (1 - yb) * log(1 - clip_p(bin$pred_win))))
  cat(sprintf("[H3 CV 2022-2024] best_lam=%.1f | cv_ll=%.5f (base=%.5f, d=%.5f) | beta=(late_lgt=%.4f, late_c4=%.4f, late_rk=%.4f)\n",
              best_lam, cv_ll[best_idx], base_cv_ll, cv_ll[best_idx] - base_cv_ll,
              beta_full[1], beta_full[2], beta_full[3]))

  list(
    name      = "h3_late_season_shrink",
    margin_sd = margin_sd,
    c4_mu = c4_mu, c4_sd = c4_sd,
    rk_mu = rk_mu, rk_sd = rk_sd,
    beta = beta_full,
    best_lam = best_lam
  )
}

predict_candidate <- function(model, test_x) {
  clip_p <- function(p) pmin(1 - 1e-6, pmax(1e-6, as.numeric(p)))
  lgt <- stats::qlogis(clip_p(test_x$pred_win))
  rn  <- as.numeric(test_x$round_num)
  is_late <- as.numeric(is.finite(rn) & rn >= 17 & rn <= 24)
  c4 <- as.numeric(test_x$cont4_diff); c4[!is.finite(c4)] <- model$c4_mu
  rk <- as.numeric(test_x$rook_diff);  rk[!is.finite(rk)] <- model$rk_mu
  c4_z <- (c4 - model$c4_mu) / model$c4_sd
  rk_z <- (rk - model$rk_mu) / model$rk_sd
  X <- cbind(is_late * lgt, is_late * c4_z, is_late * rk_z)
  p <- clip_p(stats::plogis(lgt + as.numeric(X %*% model$beta)))
  m <- as.numeric(test_x$pred_margin)
  data.table::data.table(
    match_id    = as.character(test_x$match_id),
    pred_win    = p,
    pred_margin = m,
    margin_sd   = rep(as.numeric(model$margin_sd), nrow(test_x))
  )
}
