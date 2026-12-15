# ==============================================================================
# candidate.R (EDITABLE during overnight autoresearch)
# Move-37 #2 (m2_huber_ortho_v7_epr):
#   Pseudo-Huber Robust Orthogonal Margin-Projected WP Head (H3+H4+H5+H7+v7)
#   - 7 physics-verified orthogonal features: ridge_resid, ridge_fast_diff,
#     tanh(conv_luck_diff), cont4_diff, rook_diff, exp_diff, (epr_diff - psr_diff)
#   - Pseudo-Huber L2 loss (delta=35 pts) downweights 80-120pt AFL junk-time
#     blowouts; lambda tuned strictly via 2022-2024 LOSO CV.
#   - Projects denoised dm / sigma_base into WP logit on top of H3 with
#     (wp_slope, logit_scale) tuned strictly via 2022-2024 LOSO CV.
#   - Conservative shrunk margin head (tanh cap 6 pts) preserves Handicap edge.
# ==============================================================================

fit_candidate <- function(train_df) {
  clip_p <- function(p) pmin(1 - 1e-6, pmax(1e-6, as.numeric(p)))
  df <- data.table::as.data.table(train_df)
  seasons <- sort(unique(df$season))

  df[, epr_psr_diff := as.numeric(epr_diff) - as.numeric(psr_diff)]

  base_cols <- c("ridge_resid", "ridge_fast_diff", "conv_luck_diff",
                 "cont4_diff", "rook_diff", "exp_diff", "epr_psr_diff")
  mu  <- stats::setNames(numeric(length(base_cols)), base_cols)
  sdv <- stats::setNames(rep(1.0, length(base_cols)), base_cols)
  for (cc in base_cols) {
    v <- as.numeric(df[[cc]])
    m <- mean(v, na.rm = TRUE); s <- stats::sd(v, na.rm = TRUE)
    mu[[cc]]  <- if (is.finite(m)) m else 0.0
    sdv[[cc]] <- if (is.finite(s) && s > 1e-6) s else 1.0
  }

  get_z <- function(d, cc) {
    v <- if (cc == "epr_psr_diff") {
      as.numeric(d$epr_diff) - as.numeric(d$psr_diff)
    } else {
      as.numeric(d[[cc]])
    }
    v[!is.finite(v)] <- mu[[cc]]
    (v - mu[[cc]]) / sdv[[cc]]
  }

  build_X_ortho <- function(d) {
    cbind(
      ridge_resid = get_z(d, "ridge_resid"),
      ridge_fast  = get_z(d, "ridge_fast_diff"),
      conv_clip   = 2.0 * tanh(get_z(d, "conv_luck_diff") / 2.0),
      cont4       = get_z(d, "cont4_diff"),
      rook        = get_z(d, "rook_diff"),
      exp         = get_z(d, "exp_diff"),
      epr_psr     = get_z(d, "epr_psr_diff")
    )
  }

  build_h3 <- function(d) {
    lgt <- stats::qlogis(clip_p(d$pred_win))
    rn  <- as.numeric(d$round_num)
    is_late <- as.numeric(is.finite(rn) & rn >= 17 & rn <= 24)
    list(lgt = lgt, X = cbind(is_late * lgt, is_late * get_z(d, "cont4_diff"), is_late * get_z(d, "rook_diff")))
  }

  fit_huber_l2 <- function(X_tr, r_tr, lam, delta = 35.0) {
    n <- length(r_tr)
    obj <- function(b) {
      e <- r_tr - as.numeric(X_tr %*% b)
      mean(delta^2 * (sqrt(1.0 + (e / delta)^2) - 1.0)) + (lam / (2.0 * n)) * sum(b^2)
    }
    grad <- function(b) {
      e <- r_tr - as.numeric(X_tr %*% b)
      g <- e / sqrt(1.0 + (e / delta)^2)
      -as.numeric(crossprod(X_tr, g)) / n + (lam / n) * b
    }
    stats::optim(rep(0, ncol(X_tr)), obj, grad, method = "BFGS")$par
  }

  fit_logit_l2 <- function(lgt_tr, X_tr, y_tr, lam) {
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

  # 1. Pseudo-Huber L2 continuous margin head
  m_ok <- is.finite(df$actual_margin) & is.finite(df$pred_margin)
  df_m <- df[m_ok]
  res_m <- as.numeric(df_m$actual_margin) - as.numeric(df_m$pred_margin)
  Xm <- build_X_ortho(df_m)
  delta_h <- 35.0

  lam_m_grid <- c(150, 250, 400, 650, 1000, 1600)
  cv_huber <- vapply(lam_m_grid, function(lam) {
    oof <- numeric(nrow(df_m))
    for (s in seasons) {
      tr <- df_m$season != s; va <- df_m$season == s
      b  <- fit_huber_l2(Xm[tr, , drop = FALSE], res_m[tr], lam, delta_h)
      oof[va] <- as.numeric(Xm[va, , drop = FALSE] %*% b)
    }
    e <- res_m - oof
    mean(delta_h^2 * (sqrt(1.0 + (e / delta_h)^2) - 1.0))
  }, numeric(1L))
  best_lam_m <- lam_m_grid[which.min(cv_huber)]
  beta_m <- fit_huber_l2(Xm, res_m, best_lam_m, delta_h)

  # Conservative Handicap margin head (heavy shrinkage + 6pt tanh cap)
  lam_hc <- max(best_lam_m * 3.0, 900.0)
  beta_hc <- fit_huber_l2(Xm, res_m, lam_hc, delta_h)
  oof_dm_hc <- numeric(nrow(df_m))
  for (s in seasons) {
    tr <- df_m$season != s; va <- df_m$season == s
    b  <- fit_huber_l2(Xm[tr, , drop = FALSE], res_m[tr], lam_hc, delta_h)
    oof_dm_hc[va] <- 6.0 * tanh(as.numeric(Xm[va, , drop = FALSE] %*% b) / 6.0)
  }
  margin_sd <- stats::sd(res_m - oof_dm_hc, na.rm = TRUE)
  if (!is.finite(margin_sd) || margin_sd <= 1.0) margin_sd <- 33.0
  sigma_base <- stats::sd(res_m, na.rm = TRUE)
  if (!is.finite(sigma_base) || sigma_base <= 1.0) sigma_base <- 33.0

  # 2. H3 Late-Season Layer
  bin <- df[y %in% c(0, 1) & is.finite(pred_win)]
  yb  <- as.numeric(bin$y)
  bh3 <- build_h3(bin)
  lam_h3_grid <- c(0.5, 2, 5, 12, 30, 80, 200, 500)
  cv_h3 <- vapply(lam_h3_grid, function(lam) {
    oof_p <- numeric(nrow(bin))
    for (s in seasons) {
      tr <- bin$season != s; va <- bin$season == s
      b  <- fit_logit_l2(bh3$lgt[tr], bh3$X[tr, , drop = FALSE], yb[tr], lam)
      oof_p[va] <- clip_p(stats::plogis(bh3$lgt[va] + as.numeric(bh3$X[va, , drop = FALSE] %*% b)))
    }
    mean(-(yb * log(oof_p) + (1 - yb) * log(1 - oof_p)))
  }, numeric(1L))
  best_lam_h3 <- lam_h3_grid[which.min(cv_h3)]
  beta_h3 <- fit_logit_l2(bh3$lgt, bh3$X, yb, best_lam_h3)

  lgt_h3_oof <- numeric(nrow(bin))
  for (s in seasons) {
    tr <- bin$season != s; va <- bin$season == s
    b  <- fit_logit_l2(bh3$lgt[tr], bh3$X[tr, , drop = FALSE], yb[tr], best_lam_h3)
    lgt_h3_oof[va] <- bh3$lgt[va] + as.numeric(bh3$X[va, , drop = FALSE] %*% b)
  }

  # 3. Project continuous OOF margin delta -> WP logit
  X_bin <- build_X_ortho(bin)
  dm_oof_bin <- numeric(nrow(bin))
  for (s in seasons) {
    tr_m <- df_m$season != s
    va_b <- bin$season == s
    b <- fit_huber_l2(Xm[tr_m, , drop = FALSE], res_m[tr_m], best_lam_m, delta_h)
    dm_oof_bin[va_b] <- as.numeric(X_bin[va_b, , drop = FALSE] %*% b)
  }
  dm_z_oof <- dm_oof_bin / sigma_base

  # Tune (wp_slope, logit_scale) jointly on 2022-2024 LOSO CV
  slope_grid <- seq(0.6, 2.4, by = 0.2)
  scale_grid <- c(0.95, 1.00, 1.05, 1.10)
  best_ll <- Inf; best_slope <- 1.6; best_scale <- 1.00
  for (sl in slope_grid) {
    for (ls in scale_grid) {
      p <- clip_p(stats::plogis(ls * (lgt_h3_oof + sl * dm_z_oof)))
      val <- mean(-(yb * log(p) + (1 - yb) * log(1 - p)))
      if (val < best_ll) {
        best_ll <- val; best_slope <- sl; best_scale <- ls
      }
    }
  }

  base_cv_ll <- mean(-(yb * log(clip_p(bin$pred_win)) + (1 - yb) * log(1 - clip_p(bin$pred_win))))
  cat(sprintf("[M2 CV 2022-2024] lam_m=%.0f lam_hc=%.0f | slope=%.2f scale=%.2f | cv_ll=%.5f (base=%.5f, d=%.5f)\n",
              best_lam_m, lam_hc, best_slope, best_scale, best_ll, base_cv_ll, best_ll - base_cv_ll))
  cat(sprintf("[M2 beta_m] %s\n", paste(sprintf("%s=%.2f", colnames(Xm), beta_m), collapse = " ")))

  list(
    name        = "m2_huber_ortho_v7_epr",
    mu          = mu,
    sdv         = sdv,
    beta_m      = beta_m,
    beta_hc     = beta_hc,
    beta_h3     = beta_h3,
    wp_slope    = best_slope,
    logit_scale = best_scale,
    sigma_base  = sigma_base,
    margin_sd   = margin_sd
  )
}

predict_candidate <- function(model, test_x) {
  clip_p <- function(p) pmin(1 - 1e-6, pmax(1e-6, as.numeric(p)))
  get_z <- function(d, cc) {
    v <- if (cc == "epr_psr_diff") {
      as.numeric(d$epr_diff) - as.numeric(d$psr_diff)
    } else {
      as.numeric(d[[cc]])
    }
    v[!is.finite(v)] <- model$mu[[cc]]
    (v - model$mu[[cc]]) / model$sdv[[cc]]
  }

  c4_z <- get_z(test_x, "cont4_diff")
  rk_z <- get_z(test_x, "rook_diff")
  X_ortho <- cbind(
    get_z(test_x, "ridge_resid"),
    get_z(test_x, "ridge_fast_diff"),
    2.0 * tanh(get_z(test_x, "conv_luck_diff") / 2.0),
    c4_z,
    rk_z,
    get_z(test_x, "exp_diff"),
    get_z(test_x, "epr_psr_diff")
  )

  dm_wp <- as.numeric(X_ortho %*% model$beta_m)
  dm_hc <- 6.0 * tanh(as.numeric(X_ortho %*% model$beta_hc) / 6.0)

  lgt <- stats::qlogis(clip_p(test_x$pred_win))
  rn  <- as.numeric(test_x$round_num)
  is_late <- as.numeric(is.finite(rn) & rn >= 17 & rn <= 24)
  X_h3 <- cbind(is_late * lgt, is_late * c4_z, is_late * rk_z)

  eta <- model$logit_scale * (lgt + as.numeric(X_h3 %*% model$beta_h3) + model$wp_slope * (dm_wp / model$sigma_base))
  p <- clip_p(stats::plogis(eta))
  m <- as.numeric(test_x$pred_margin) + dm_hc

  data.table::data.table(
    match_id    = as.character(test_x$match_id),
    pred_win    = p,
    pred_margin = m,
    margin_sd   = rep(as.numeric(model$margin_sd), nrow(test_x))
  )
}
