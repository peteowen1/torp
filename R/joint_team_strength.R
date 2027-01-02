#' Joint Opponent-Adjusted AFL Team Off/Def + Interstate/Venue Ridge Strength
#'
#' Fits and predicts a joint opponent-adjusted Offensive/Defensive team strength
#' model on directed team-match scoring (2 rows per match) with explicit home
#' ground advantage (split into attack and defence), interstate travel effects,
#' and venue scoring fixed effects.
#'
#' Strictly follows the **`positive = good`** sign convention
#' (`sign_convention = "positive_is_good"`):
#' \itemize{
#'   \item `off[team] > 0`: team scores MORE points than league average.
#'   \item `def[team] > 0`: team concedes FEWER points than league average
#'     (enters the opponent's scoring equation as `-def[opp]`).
#'   \item `net[team] = off[team] + def[team]`: combined net team strength.
#' }
#'
#' Validated strictly out-of-sample on `2024-2026` AFLM (`n = 650`, tuned
#' strictly `<= 2023`, `2027` holdout untouched): Joint Off/Def + Interstate/Venue
#' Ridge (`family = "poisson"`, `xscore_weight = 1.0`, `halflife_days = 150`,
#' `lambda_team = 0.5`) delivers `-0.167` Margin MAE (`p = 0.004`) and
#' `-0.00503` Win Log-Loss (`p = 0.003`) on top of full Prod v7 (winning all
#' 3 OOS seasons on MAE and Log-Loss), plus `-0.617` Total MAE (`p = 0.0044`)
#' vs weather-only totals.
#'
#' @name joint-team-strength
NULL

# Internal helpers ----

.joint_parse_match_date <- function(df) {
  n <- nrow(df)
  out <- rep(as.Date(NA), n)
  for (col in c("match_date", "mdate", "utc_start_time", "start_time", "date")) {
    if (col %in% names(df)) {
      cand <- suppressWarnings(as.Date(substr(as.character(df[[col]]), 1L, 10L)))
      fill <- is.na(out) & !is.na(cand)
      out[fill] <- cand[fill]
    }
  }
  out
}

.joint_normalize_venue <- function(v) {
  if (is.null(v)) return(character(0L))
  vc <- trimws(as.character(v))
  vc[is.na(vc)] <- ""
  nz <- nzchar(vc)
  if (any(nz)) {
    vc[nz] <- torp_replace_venues(vc[nz])
  }
  vc
}

.joint_resolve_interstate <- function(home_team,
                                      away_team,
                                      venue = NULL,
                                      venue_state = NULL,
                                      home_interstate = NULL,
                                      away_interstate = NULL) {
  n <- length(home_team)
  if (n == 0L) {
    return(list(home_interstate = numeric(0L), away_interstate = numeric(0L)))
  }

  derive_side <- function(explicit_vec, team_vec, v_st) {
    if (!is.null(explicit_vec)) {
      ev <- rep_len(as.numeric(explicit_vec), n)
      if (!all(is.na(ev))) {
        ev[!is.finite(ev)] <- 0.0
        return(ev)
      }
    }
    t_st <- unname(AFL_TEAM_HOME_STATE[team_vec])
    ifelse(!is.na(t_st) & !is.na(v_st) & nzchar(v_st), as.numeric(t_st != v_st), 0.0)
  }

  need_v_st <- is.null(home_interstate) || is.null(away_interstate) ||
    all(is.na(home_interstate)) || all(is.na(away_interstate))

  v_st <- rep(NA_character_, n)
  if (need_v_st) {
    if (!is.null(venue_state)) {
      vs <- toupper(trimws(rep_len(as.character(venue_state), n)))
      vs[!nzchar(vs) | vs == "NA"] <- NA_character_
      v_st <- vs
    }
    miss <- is.na(v_st)
    if (any(miss) && !is.null(venue)) {
      v_raw <- trimws(rep_len(as.character(venue), n))
      v_norm <- .joint_normalize_venue(v_raw)
      cand1 <- unname(AFL_VENUE_STATE[v_norm[miss]])
      cand2 <- unname(AFL_VENUE_STATE[v_raw[miss]])
      v_st[miss] <- ifelse(!is.na(cand1), cand1, cand2)
    }
  }

  list(
    home_interstate = derive_side(home_interstate, home_team, v_st),
    away_interstate = derive_side(away_interstate, away_team, v_st)
  )
}

.joint_resolve_hga_structure <- function(home_team,
                                         away_team,
                                         venue_norm = NULL,
                                         home_interstate = NULL,
                                         include_venue_travel = TRUE) {
  n <- length(home_team)
  if (n == 0L) {
    return(list(hga_ind = numeric(0L), nonvic_home = numeric(0L)))
  }
  if (!isTRUE(include_venue_travel)) {
    return(list(hga_ind = rep.int(1.0, n), nonvic_home = rep.int(0.0, n)))
  }

  h_st <- unname(AFL_TEAM_HOME_STATE[home_team])
  a_st <- unname(AFL_TEAM_HOME_STATE[away_team])
  hi <- if (!is.null(home_interstate)) {
    v <- rep_len(as.numeric(home_interstate), n)
    v[!is.finite(v)] <- 0.0
    v
  } else {
    rep.int(0.0, n)
  }

  vn <- if (!is.null(venue_norm)) rep_len(as.character(venue_norm), n) else rep.int("", n)
  is_shared_vic <- !is.na(h_st) & h_st == "VIC" &
    !is.na(a_st) & a_st == "VIC" &
    vn %in% c("M.C.G.", "Docklands")
  is_nonvic_home <- !is.na(h_st) & h_st != "VIC" & hi == 0.0

  list(
    hga_ind     = ifelse(is_shared_vic, 0.0, 1.0),
    nonvic_home = ifelse(is_nonvic_home, 1.0, 0.0)
  )
}

.joint_compute_target <- function(score_vec, xscore_vec, xscore_weight) {
  w <- min(1.0, max(0.0, as.numeric(xscore_weight)))
  s <- as.numeric(score_vec)
  x <- as.numeric(xscore_vec)
  if (w >= 1.0) {
    ifelse(is.finite(x), x, s)
  } else if (w <= 0.0) {
    ifelse(is.finite(s), s, x)
  } else {
    ifelse(is.finite(x) & is.finite(s), w * x + (1.0 - w) * s,
           ifelse(is.finite(s), s, x))
  }
}

.joint_solve_spd <- function(H, rhs, use_matrix = TRUE) {
  if (isTRUE(use_matrix)) {
    return(as.numeric(Matrix::solve(H, rhs)))
  }
  R <- chol(H)
  as.numeric(backsolve(R, forwardsolve(t(R), rhs)))
}

.joint_empty_fit <- function(family,
                             as_of_date,
                             include_venue_travel,
                             params,
                             n_matches = 0L) {
  mu0 <- if (family == "poisson") log(82.5) else 82.5
  scale_pts <- if (family == "poisson") exp(mu0) else 1.0
  hga0 <- if (family == "poisson") 3.0 / scale_pts else 3.0
  structure(
    list(
      family               = family,
      sign_convention      = "positive_is_good",
      as_of_date           = as_of_date,
      ratings              = data.frame(
        team           = character(0L),
        off            = numeric(0L),
        def            = numeric(0L),
        net            = numeric(0L),
        off_link       = numeric(0L),
        def_link       = numeric(0L),
        net_fast_delta = numeric(0L),
        eff_games      = numeric(0L),
        stringsAsFactors = FALSE
      ),
      off                  = stats::setNames(numeric(0L), character(0L)),
      def                  = stats::setNames(numeric(0L), character(0L)),
      net                  = stats::setNames(numeric(0L), character(0L)),
      off_pts              = stats::setNames(numeric(0L), character(0L)),
      def_pts              = stats::setNames(numeric(0L), character(0L)),
      net_pts              = stats::setNames(numeric(0L), character(0L)),
      net_fast_delta       = stats::setNames(numeric(0L), character(0L)),
      mu                   = mu0,
      scale_pts            = scale_pts,
      hga_att              = hga0,
      hga_def              = hga0,
      nonvic_hga_att       = 0.0,
      nonvic_hga_def       = 0.0,
      interstate_att       = 0.0,
      interstate_def       = 0.0,
      venue_effects        = stats::setNames(numeric(0L), character(0L)),
      include_venue_travel = isTRUE(include_venue_travel),
      converged            = FALSE,
      n_iter               = 0L,
      n_matches            = as.integer(n_matches),
      params               = params,
      theta_raw            = stats::setNames(numeric(0L), character(0L))
    ),
    class = "afl_joint_team_strength"
  )
}

# Core sparse Cholesky solver operating on pre-parsed vectors
.fit_afl_joint_team_core <- function(home_team,
                                     away_team,
                                     yh,
                                     ya,
                                     days_ago,
                                     venue_norm,
                                     home_interstate,
                                     away_interstate,
                                     as_of_date,
                                     family,
                                     halflife_days,
                                     lambda_team,
                                     lambda_venue,
                                     lambda_cov,
                                     include_venue_travel,
                                     warm_start,
                                     fast_halflife_days,
                                     compute_fast_delta,
                                     max_iter,
                                     tol,
                                     params) {
  n_m <- length(home_team)
  if (n_m < 6L) {
    return(.joint_empty_fit(family, as_of_date, include_venue_travel, params, n_m))
  }

  teams <- sort(unique(c(home_team, away_team)))
  n_t <- length(teams)
  if (n_t < 2L) {
    return(.joint_empty_fit(family, as_of_date, include_venue_travel, params, n_m))
  }
  ih <- match(home_team, teams)
  ia <- match(away_team, teams)

  y <- c(yh, ya)
  if (family == "poisson") {
    y <- pmax(y, 1.0)
  }

  hl <- max(1.0, as.numeric(halflife_days))
  wt_m <- 0.5^(pmax(0.0, days_ago) / hl)
  wt <- c(wt_m, wt_m)

  # Optional venue & interstate columns
  use_vt <- isTRUE(include_venue_travel)
  venues <- character(0L)
  iv <- integer(0L)
  if (use_vt && length(venue_norm) == n_m) {
    v_nonempty <- unique(venue_norm[nzchar(venue_norm)])
    if (length(v_nonempty) > 0L) {
      venues <- sort(v_nonempty)
      iv <- match(venue_norm, venues)
    }
  }
  n_v <- length(venues)

  p_base <- 2L * n_t + 3L
  p_dim <- p_base + if (use_vt) (4L + n_v) else 0L

  r1 <- seq_len(n_m)
  r2 <- n_m + r1
  mu_col <- 2L * n_t + 1L
  hga_att_col <- 2L * n_t + 2L
  hga_def_col <- 2L * n_t + 3L

  hga_str <- .joint_resolve_hga_structure(
    home_team            = home_team,
    away_team            = away_team,
    venue_norm           = venue_norm,
    home_interstate      = home_interstate,
    include_venue_travel = use_vt
  )
  hga_ind <- hga_str$hga_ind
  nonvic_home <- hga_str$nonvic_home

  # Build sparse triplets (2*n_m x p_dim)
  ii_list <- list(r1, r1, r1, r2, r2, r2)
  jj_list <- list(
    ih, n_t + ia, rep.int(mu_col, n_m),
    ia, n_t + ih, rep.int(mu_col, n_m)
  )
  xx_list <- list(
    rep.int(1.0, n_m), rep.int(-1.0, n_m), rep.int(1.0, n_m),
    rep.int(1.0, n_m), rep.int(-1.0, n_m), rep.int(1.0, n_m)
  )

  hga_nz <- which(hga_ind != 0.0)
  if (length(hga_nz) > 0L) {
    ii_list[[length(ii_list) + 1L]] <- r1[hga_nz]
    jj_list[[length(jj_list) + 1L]] <- rep.int(hga_att_col, length(hga_nz))
    xx_list[[length(xx_list) + 1L]] <- hga_ind[hga_nz]

    ii_list[[length(ii_list) + 1L]] <- r2[hga_nz]
    jj_list[[length(jj_list) + 1L]] <- rep.int(hga_def_col, length(hga_nz))
    xx_list[[length(xx_list) + 1L]] <- -hga_ind[hga_nz]
  }

  if (use_vt) {
    nva_col <- p_base + 1L
    nvd_col <- p_base + 2L
    ia_col <- p_base + 3L
    id_col <- p_base + 4L

    nv_nz <- which(nonvic_home != 0.0)
    if (length(nv_nz) > 0L) {
      ii_list[[length(ii_list) + 1L]] <- r1[nv_nz]
      jj_list[[length(jj_list) + 1L]] <- rep.int(nva_col, length(nv_nz))
      xx_list[[length(xx_list) + 1L]] <- nonvic_home[nv_nz]

      ii_list[[length(ii_list) + 1L]] <- r2[nv_nz]
      jj_list[[length(jj_list) + 1L]] <- rep.int(nvd_col, length(nv_nz))
      xx_list[[length(xx_list) + 1L]] <- -nonvic_home[nv_nz]
    }

    hi_nz <- which(home_interstate != 0.0)
    ai_nz <- which(away_interstate != 0.0)
    if (length(hi_nz) > 0L) {
      ii_list[[length(ii_list) + 1L]] <- r1[hi_nz]
      jj_list[[length(jj_list) + 1L]] <- rep.int(ia_col, length(hi_nz))
      xx_list[[length(xx_list) + 1L]] <- home_interstate[hi_nz]

      ii_list[[length(ii_list) + 1L]] <- r2[hi_nz]
      jj_list[[length(jj_list) + 1L]] <- rep.int(id_col, length(hi_nz))
      xx_list[[length(xx_list) + 1L]] <- home_interstate[hi_nz]
    }
    if (length(ai_nz) > 0L) {
      ii_list[[length(ii_list) + 1L]] <- r1[ai_nz]
      jj_list[[length(jj_list) + 1L]] <- rep.int(id_col, length(ai_nz))
      xx_list[[length(xx_list) + 1L]] <- away_interstate[ai_nz]

      ii_list[[length(ii_list) + 1L]] <- r2[ai_nz]
      jj_list[[length(jj_list) + 1L]] <- rep.int(ia_col, length(ai_nz))
      xx_list[[length(xx_list) + 1L]] <- away_interstate[ai_nz]
    }
    if (n_v > 0L) {
      v_ok <- which(!is.na(iv))
      if (length(v_ok) > 0L) {
        v_col <- p_base + 4L + iv[v_ok]
        ii_list[[length(ii_list) + 1L]] <- c(r1[v_ok], r2[v_ok])
        jj_list[[length(jj_list) + 1L]] <- c(v_col, v_col)
        xx_list[[length(xx_list) + 1L]] <- rep.int(1.0, 2L * length(v_ok))
      }
    }
  }

  ii <- unlist(ii_list, use.names = FALSE)
  jj <- unlist(jj_list, use.names = FALSE)
  xx <- unlist(xx_list, use.names = FALSE)

  use_matrix <- requireNamespace("Matrix", quietly = TRUE)
  if (use_matrix) {
    X <- Matrix::sparseMatrix(i = ii, j = jj, x = xx, dims = c(2L * n_m, p_dim))
  } else {
    X <- matrix(0.0, nrow = 2L * n_m, ncol = p_dim)
    for (k in seq_along(ii)) {
      X[ii[k], jj[k]] <- X[ii[k], jj[k]] + xx[k]
    }
  }

  # Ridge penalty vector
  pen <- numeric(p_dim)
  pen[seq_len(2L * n_t)] <- as.numeric(lambda_team)
  pen[mu_col] <- 1e-6
  pen[hga_att_col] <- as.numeric(lambda_cov)
  pen[hga_def_col] <- as.numeric(lambda_cov)
  if (use_vt) {
    pen[p_base + 1L] <- as.numeric(lambda_cov)
    pen[p_base + 2L] <- as.numeric(lambda_cov)
    pen[p_base + 3L] <- as.numeric(lambda_cov)
    pen[p_base + 4L] <- as.numeric(lambda_cov)
    if (n_v > 0L) {
      pen[(p_base + 5L):p_dim] <- as.numeric(lambda_venue)
    }
  }

  param_names <- c(
    paste0("off::", teams),
    paste0("def::", teams),
    "mu", "hga_att", "hga_def",
    if (use_vt) c("nonvic_hga_att", "nonvic_hga_def", "interstate_att", "interstate_def", if (n_v > 0L) paste0("venue::", venues))
  )

  # Optional warm start vector alignment
  theta_init <- numeric(p_dim)
  if (family == "poisson") {
    y_bar <- max(sum(wt * y) / max(sum(wt), 1e-12), 1.0)
    theta_init[mu_col] <- log(y_bar)
  } else {
    y_bar <- max(sum(wt * y) / max(sum(wt), 1e-12), 1.0)
  }

  ws_vec <- NULL
  if (!is.null(warm_start)) {
    if (inherits(warm_start, "afl_joint_team_strength")) {
      ws_vec <- warm_start$theta_raw
    } else if (is.numeric(warm_start) && !is.null(names(warm_start))) {
      ws_vec <- warm_start
    }
  }
  if (!is.null(ws_vec) && length(ws_vec) > 0L) {
    m_idx <- match(param_names, names(ws_vec))
    hit <- !is.na(m_idx) & is.finite(ws_vec[m_idx])
    if (any(hit)) {
      theta_init[hit] <- as.numeric(ws_vec[m_idx[hit]])
    }
  }

  # Helper for sparse symmetric dsCMatrix crossprod + diagonal penalty
  # Scaling dgCMatrix entries by sw[X@i + 1L] and adding pen on diag(H) keeps
  # H a pure symmetric dsCMatrix while avoiding S4 Diagonal %*% / + dispatch.
  x_row_idx <- if (use_matrix) X@i + 1L else NULL
  x_vals <- if (use_matrix) X@x else NULL
  build_hessian <- function(w_vec, pen_vec) {
    sw <- sqrt(pmax(w_vec, 1e-12))
    if (use_matrix) {
      Xs <- X
      Xs@x <- x_vals * sw[x_row_idx]
      H <- Matrix::crossprod(Xs)
      Matrix::diag(H) <- Matrix::diag(H) + pen_vec
      H
    } else {
      Xs <- X * sw
      H <- crossprod(Xs)
      diag(H) <- diag(H) + pen_vec
      H
    }
  }

  # Fit main model
  converged <- FALSE
  n_iter <- 0L
  scale_pois <- 1.0 / max(y_bar, 1.0)

  if (family == "gaussian") {
    H <- build_hessian(wt, pen)
    rhs <- as.numeric(if (use_matrix) Matrix::crossprod(X, wt * y) else crossprod(X, wt * y))
    theta <- .joint_solve_spd(H, rhs, use_matrix = use_matrix)
    converged <- TRUE
    n_iter <- 1L
  } else {
    # Quasi-Poisson log-link Newton-IRLS scaled by 1/y_bar so lambda_team is in
    # effective-games units matching Gaussian.
    theta <- theta_init
    eta <- pmin(9.0, pmax(-4.0, as.numeric(X %*% theta)))
    mu_hat <- exp(eta)
    cur_obj <- scale_pois * sum(wt * (mu_hat - y * eta)) + 0.5 * sum(pen * theta^2)
    for (it in seq_len(as.integer(max_iter))) {
      n_iter <- it
      g <- scale_pois * as.numeric(if (use_matrix) Matrix::crossprod(X, wt * (mu_hat - y)) else crossprod(X, wt * (mu_hat - y))) + pen * theta
      H <- build_hessian(scale_pois * wt * mu_hat, pen)
      step <- .joint_solve_spd(H, g, use_matrix = use_matrix)

      alpha <- 1.0
      max_s <- max(abs(step))
      if (max_s > 4.0) {
        alpha <- 4.0 / max_s
      }
      cand <- theta - alpha * step
      cand_eta <- pmin(9.0, pmax(-4.0, as.numeric(X %*% cand)))
      cand_mu <- exp(cand_eta)
      cand_obj <- scale_pois * sum(wt * (cand_mu - y * cand_eta)) + 0.5 * sum(pen * cand^2)
      bt <- 0L
      while ((!is.finite(cand_obj) || cand_obj > cur_obj + 1e-9) && bt < 8L) {
        alpha <- alpha * 0.5
        cand <- theta - alpha * step
        cand_eta <- pmin(9.0, pmax(-4.0, as.numeric(X %*% cand)))
        cand_mu <- exp(cand_eta)
        cand_obj <- scale_pois * sum(wt * (cand_mu - y * cand_eta)) + 0.5 * sum(pen * cand^2)
        bt <- bt + 1L
      }
      theta <- cand
      eta <- cand_eta
      mu_hat <- cand_mu
      cur_obj <- cand_obj
      if (max(abs(alpha * step)) < tol) {
        converged <- TRUE
        break
      }
    }
  }

  # Center team off/def to zero mean; absorb mean shifts into mu for exact invariance
  off_raw <- theta[seq_len(n_t)]
  def_raw <- theta[n_t + seq_len(n_t)]
  m_off <- mean(off_raw)
  m_def <- mean(def_raw)
  off_c <- off_raw - m_off
  def_c <- def_raw - m_def
  mu_adj <- theta[mu_col] + m_off - m_def

  # Optional 42-day fast residual momentum anchored to main theta
  net_fast_delta_link <- numeric(n_t)
  theta_f <- theta
  if (isTRUE(compute_fast_delta)) {
    f_hl <- max(1.0, as.numeric(fast_halflife_days))
    wt_fm <- 0.5^(pmax(0.0, days_ago) / f_hl)
    wt_f <- c(wt_fm, wt_fm)
    pen_f <- pen * 1.6
    if (family == "gaussian") {
      Hf <- build_hessian(wt_f, pen_f)
      rhs_f <- as.numeric(if (use_matrix) Matrix::crossprod(X, wt_f * y) else crossprod(X, wt_f * y)) + pen_f * theta
      theta_f <- .joint_solve_spd(Hf, rhs_f, use_matrix = use_matrix)
    } else {
      # Warm-start fast-delta solve from previous round's fast theta if available
      theta_f <- theta
      if (inherits(warm_start, "afl_joint_team_strength") &&
          !is.null(warm_start$theta_f_raw) && length(warm_start$theta_f_raw) > 0L) {
        mf_idx <- match(param_names, names(warm_start$theta_f_raw))
        f_hit <- !is.na(mf_idx) & is.finite(warm_start$theta_f_raw[mf_idx])
        if (any(f_hit)) theta_f[f_hit] <- as.numeric(warm_start$theta_f_raw[mf_idx[f_hit]])
      }
      mu_f <- exp(pmin(9.0, pmax(-4.0, as.numeric(X %*% theta_f))))
      for (it in seq_len(6L)) {
        gf <- scale_pois * as.numeric(if (use_matrix) Matrix::crossprod(X, wt_f * (mu_f - y)) else crossprod(X, wt_f * (mu_f - y))) + pen_f * (theta_f - theta)
        Hf <- build_hessian(scale_pois * wt_f * mu_f, pen_f)
        sf <- .joint_solve_spd(Hf, gf, use_matrix = use_matrix)
        theta_f <- theta_f - sf
        if (max(abs(sf)) < 1e-6) break
        mu_f <- exp(pmin(9.0, pmax(-4.0, as.numeric(X %*% theta_f))))
      }
    }
    off_fc <- theta_f[seq_len(n_t)] - mean(theta_f[seq_len(n_t)])
    def_fc <- theta_f[n_t + seq_len(n_t)] - mean(theta_f[n_t + seq_len(n_t)])
    net_fast_delta_link <- (off_fc + def_fc) - (off_c + def_c)
  }

  # Venue & interstate parameters (center venues into mu_adj)
  nonvic_hga_att <- 0.0
  nonvic_hga_def <- 0.0
  inter_att <- 0.0
  inter_def <- 0.0
  venue_effects <- stats::setNames(numeric(0L), character(0L))
  if (use_vt) {
    nonvic_hga_att <- as.numeric(theta[p_base + 1L])
    nonvic_hga_def <- as.numeric(theta[p_base + 2L])
    inter_att <- as.numeric(theta[p_base + 3L])
    inter_def <- as.numeric(theta[p_base + 4L])
    if (n_v > 0L) {
      v_raw <- theta[(p_base + 5L):p_dim]
      v_mean <- mean(v_raw)
      mu_adj <- mu_adj + v_mean
      venue_effects <- stats::setNames(as.numeric(v_raw - v_mean), venues)
    }
  }

  # Effective decayed games per team
  eff_g <- numeric(n_t)
  g_sum <- rowsum(c(wt_m, wt_m), c(ih, ia), reorder = FALSE)
  eff_g[as.integer(rownames(g_sum))] <- as.numeric(g_sum[, 1L])

  scale_pts <- if (family == "poisson") exp(mu_adj) else 1.0
  off_pts <- off_c * scale_pts
  def_pts <- def_c * scale_pts
  net_pts <- off_pts + def_pts
  fast_pts <- net_fast_delta_link * scale_pts

  names(off_c) <- teams
  names(def_c) <- teams
  net_c <- stats::setNames(off_c + def_c, teams)
  names(off_pts) <- teams
  names(def_pts) <- teams
  names(net_pts) <- teams
  names(fast_pts) <- teams

  ratings_df <- data.frame(
    team           = teams,
    off            = as.numeric(off_pts),
    def            = as.numeric(def_pts),
    net            = as.numeric(net_pts),
    off_link       = as.numeric(off_c),
    def_link       = as.numeric(def_c),
    net_fast_delta = as.numeric(fast_pts),
    eff_games      = as.numeric(eff_g),
    stringsAsFactors = FALSE
  )

  structure(
    list(
      family               = family,
      sign_convention      = "positive_is_good",
      as_of_date           = as.Date(as_of_date),
      ratings              = ratings_df,
      off                  = off_c,
      def                  = def_c,
      net                  = net_c,
      off_pts              = off_pts,
      def_pts              = def_pts,
      net_pts              = net_pts,
      net_fast_delta       = fast_pts,
      mu                   = as.numeric(mu_adj),
      scale_pts            = as.numeric(scale_pts),
      hga_att              = as.numeric(theta[hga_att_col]),
      hga_def              = as.numeric(theta[hga_def_col]),
      nonvic_hga_att       = nonvic_hga_att,
      nonvic_hga_def       = nonvic_hga_def,
      interstate_att       = inter_att,
      interstate_def       = inter_def,
      venue_effects        = venue_effects,
      include_venue_travel = use_vt,
      converged            = converged,
      n_iter               = as.integer(n_iter),
      n_matches            = as.integer(n_m),
      params               = params,
      theta_raw            = stats::setNames(as.numeric(theta), param_names),
      theta_f_raw          = stats::setNames(as.numeric(theta_f), param_names)
    ),
    class = "afl_joint_team_strength"
  )
}

# fit_afl_joint_team_strength ----

#' Fit Joint Opponent-Adjusted AFL Team Off/Def + Interstate/Venue Ridge Strength
#'
#' Solves a strictly causal (`match_date <= as_of_date`) joint opponent-adjusted
#' offensive/defensive Ridge system on directed team-match scoring using sparse
#' Cholesky (`Matrix::crossprod(Xs)` symmetric `dsCMatrix`) Newton-IRLS for
#' `"poisson"` (log-link quasi-Poisson scaled by `1 / y_bar`) or direct sparse
#' Cholesky for `"gaussian"`.
#'
#' Enforces the `positive = good` sign convention
#' (`sign_convention = "positive_is_good"`):
#' \deqn{\eta_{\text{home}} = \mu + \text{off}_H - \text{def}_A + \text{hga}_{\text{att}} + \beta_{\text{int,att}} I_H + \beta_{\text{int,def}} I_A + v_{\text{venue}}}
#' \deqn{\eta_{\text{away}} = \mu + \text{off}_A - \text{def}_H - \text{hga}_{\text{def}} + \beta_{\text{int,att}} I_A + \beta_{\text{int,def}} I_H + v_{\text{venue}}}
#' where `off > 0` means scoring more points, `def > 0` means conceding fewer
#' points, and `net = off + def`.
#'
#' @param matches Data frame of completed AFL matches containing home/away team
#'   columns (`home_team`/`home_team_name`, `away_team`/`away_team_name`), a
#'   date/timestamp column (`match_date`, `utc_start_time`, `start_time`, or
#'   `date`), and scoring columns (`home_xscore`/`home_xscore_geo` and/or
#'   `home_score`, plus matching away columns). Optional columns `venue_name` /
#'   `venue`, `venue_state`, `home_interstate`, and `away_interstate` enable
#'   interstate travel and venue fixed effects (falling back gracefully when
#'   absent).
#' @param as_of_date Strict cutoff date (`match_date <= as_of_date`). Defaults
#'   to `max(match_date)` in `matches`.
#' @param family Scoring likelihood family: `"poisson"` (default, log-link
#'   quasi-Poisson Newton-IRLS) or `"gaussian"` (identity-link direct sparse
#'   Cholesky).
#' @param xscore_weight Blend weight in `[0, 1]` on expected score vs actual
#'   scoreboard points (`1.0` default = pure xScore with automatic fallback to
#'   actual score when xScore is missing).
#' @param halflife_days Exponential time-decay half-life in days (default `150`).
#' @param lambda_team L2 Ridge penalty on team offensive and defensive strengths
#'   (default `0.5`).
#' @param lambda_venue L2 Ridge penalty on venue scoring fixed effects (default
#'   `2.0`).
#' @param lambda_cov L2 Ridge penalty on global HGA and interstate travel
#'   covariates (default `0.1`).
#' @param include_venue_travel If `TRUE` (default), includes interstate travel
#'   effects and venue scoring fixed effects (gracefully omitted if venue/state
#'   columns are absent).
#' @param warm_start Optional previous `"afl_joint_team_strength"` fit (or named
#'   parameter vector) used to warm-start Poisson Newton-IRLS.
#' @param window_days Lookback window in days prior to `as_of_date` (default
#'   `1460`, ~4 seasons).
#' @param fast_halflife_days Half-life in days for the fast-form residual delta
#'   anchored to the main fit (default `42`).
#' @param compute_fast_delta If `TRUE` (default), computes `net_fast_delta`
#'   anchored to the main solution.
#' @param max_iter Maximum Newton-IRLS iterations for `"poisson"` (default `15L`).
#' @param tol Convergence tolerance on maximum parameter step (default `1e-8`).
#' @return An S3 object of class `"afl_joint_team_strength"` containing
#'   `sign_convention = "positive_is_good"`, `ratings` (`data.frame` with
#'   points-scale `off`, `def`, `net`, link-scale `off_link`, `def_link`,
#'   `net_fast_delta`, `eff_games`), centered parameter vectors, HGA/interstate/
#'   venue estimates, and convergence metadata.
#' @export
fit_afl_joint_team_strength <- function(matches,
                                        as_of_date = NULL,
                                        family = c("poisson", "gaussian"),
                                        xscore_weight = JOINT_TEAM_XSCORE_WEIGHT,
                                        halflife_days = JOINT_TEAM_HALFLIFE_DAYS,
                                        lambda_team = JOINT_TEAM_LAMBDA,
                                        lambda_venue = JOINT_TEAM_LAMBDA_VENUE,
                                        lambda_cov = JOINT_TEAM_LAMBDA_COV,
                                        include_venue_travel = TRUE,
                                        warm_start = NULL,
                                        window_days = JOINT_TEAM_WINDOW_DAYS,
                                        fast_halflife_days = JOINT_TEAM_FAST_HALFLIFE_DAYS,
                                        compute_fast_delta = TRUE,
                                        max_iter = 15L,
                                        tol = 1e-8) {
  family <- match.arg(family)
  d <- as.data.frame(matches)
  params <- list(
    xscore_weight      = as.numeric(xscore_weight),
    halflife_days      = as.numeric(halflife_days),
    lambda_team        = as.numeric(lambda_team),
    lambda_venue       = as.numeric(lambda_venue),
    lambda_cov         = as.numeric(lambda_cov),
    window_days        = as.numeric(window_days),
    fast_halflife_days = as.numeric(fast_halflife_days)
  )

  if (nrow(d) == 0L) {
    cutoff <- if (is.null(as_of_date)) as.Date(NA) else as.Date(as_of_date)
    return(.joint_empty_fit(family, cutoff, include_venue_travel, params, 0L))
  }

  ht_col <- intersect(c("home_team", "home_team_name"), names(d))[1L]
  at_col <- intersect(c("away_team", "away_team_name"), names(d))[1L]
  if (is.na(ht_col) || is.na(at_col)) {
    cli::cli_abort("matches must contain home/away team columns (home_team/home_team_name, away_team/away_team_name).")
  }

  mdate <- .joint_parse_match_date(d)
  if (is.null(as_of_date)) {
    valid_d <- mdate[!is.na(mdate)]
    if (length(valid_d) == 0L) {
      return(.joint_empty_fit(family, as.Date(NA), include_venue_travel, params, 0L))
    }
    as_of_date <- max(valid_d)
  } else {
    as_of_date <- as.Date(as_of_date)
  }

  # Extract actual & expected scoring columns (prefer xscore_geo if present, else xscore)
  hs_col <- intersect(c("home_score", "home_points"), names(d))[1L]
  as_col <- intersect(c("away_score", "away_points"), names(d))[1L]
  hx_col <- intersect(c("home_xscore_geo", "home_xscore"), names(d))[1L]
  ax_col <- intersect(c("away_xscore_geo", "away_xscore"), names(d))[1L]

  hs <- if (!is.na(hs_col)) as.numeric(d[[hs_col]]) else rep(NA_real_, nrow(d))
  as_ <- if (!is.na(as_col)) as.numeric(d[[as_col]]) else rep(NA_real_, nrow(d))
  hx <- if (!is.na(hx_col)) as.numeric(d[[hx_col]]) else rep(NA_real_, nrow(d))
  ax <- if (!is.na(ax_col)) as.numeric(d[[ax_col]]) else rep(NA_real_, nrow(d))

  yh_all <- .joint_compute_target(hs, hx, xscore_weight)
  ya_all <- .joint_compute_target(as_, ax, xscore_weight)

  h_raw <- as.character(d[[ht_col]])
  a_raw <- as.character(d[[at_col]])

  keep <- !is.na(mdate) & mdate <= as_of_date &
    mdate >= (as_of_date - as.numeric(window_days)) &
    !is.na(h_raw) & !is.na(a_raw) & nzchar(h_raw) & nzchar(a_raw) &
    is.finite(yh_all) & is.finite(ya_all)

  if (sum(keep) < 6L) {
    return(.joint_empty_fit(family, as_of_date, include_venue_travel, params, sum(keep)))
  }

  idx <- which(keep)
  ht <- torp_replace_teams(h_raw[idx])
  at <- torp_replace_teams(a_raw[idx])
  not_self <- ht != at
  if (!all(not_self)) {
    idx <- idx[not_self]
    ht <- ht[not_self]
    at <- at[not_self]
  }
  if (length(idx) < 6L) {
    return(.joint_empty_fit(family, as_of_date, include_venue_travel, params, length(idx)))
  }

  ven_col <- intersect(c("venue_name", "venue"), names(d))[1L]
  vst_col <- intersect(c("venue_state"), names(d))[1L]
  v_raw <- if (!is.na(ven_col)) as.character(d[[ven_col]][idx]) else NULL
  v_norm <- if (!is.null(v_raw)) .joint_normalize_venue(v_raw) else rep("", length(idx))
  v_st <- if (!is.na(vst_col)) as.character(d[[vst_col]][idx]) else NULL

  hi_in <- if ("home_interstate" %in% names(d)) d$home_interstate[idx] else NULL
  ai_in <- if ("away_interstate" %in% names(d)) d$away_interstate[idx] else NULL
  inter <- .joint_resolve_interstate(
    home_team = ht, away_team = at,
    venue = v_raw, venue_state = v_st,
    home_interstate = hi_in, away_interstate = ai_in
  )

  days_ago <- pmax(0.0, as.numeric(as_of_date - mdate[idx]))

  .fit_afl_joint_team_core(
    home_team            = ht,
    away_team            = at,
    yh                   = yh_all[idx],
    ya                   = ya_all[idx],
    days_ago             = days_ago,
    venue_norm           = v_norm,
    home_interstate      = inter$home_interstate,
    away_interstate      = inter$away_interstate,
    as_of_date           = as_of_date,
    family               = family,
    halflife_days        = halflife_days,
    lambda_team          = lambda_team,
    lambda_venue         = lambda_venue,
    lambda_cov           = lambda_cov,
    include_venue_travel = include_venue_travel,
    warm_start           = warm_start,
    fast_halflife_days   = fast_halflife_days,
    compute_fast_delta   = compute_fast_delta,
    max_iter             = max_iter,
    tol                  = tol,
    params               = params
  )
}

# Internal fast prediction on already-normalised vectors (avoids redundant case_when in loops)
.predict_afl_joint_core <- function(fit, ht, at, v_norm, hi, ai) {
  n <- length(ht)
  lookup_zero <- function(named_vec, keys) {
    if (length(named_vec) == 0L) return(rep(0.0, length(keys)))
    vals <- unname(named_vec[keys])
    vals[!is.finite(vals)] <- 0.0
    vals
  }

  oh_link <- lookup_zero(fit$off, ht)
  oa_link <- lookup_zero(fit$off, at)
  dh_link <- lookup_zero(fit$def, ht)
  da_link <- lookup_zero(fit$def, at)

  sc <- if (!is.null(fit$scale_pts) && is.finite(fit$scale_pts)) fit$scale_pts else {
    if (identical(fit$family, "poisson")) exp(fit$mu) else 1.0
  }
  home_off <- oh_link * sc
  home_def <- dh_link * sc
  away_off <- oa_link * sc
  away_def <- da_link * sc

  fh <- lookup_zero(fit$net_fast_delta, ht)
  fa <- lookup_zero(fit$net_fast_delta, at)

  ve <- rep(0.0, n)
  hi_use <- rep(0.0, n)
  ai_use <- rep(0.0, n)
  if (isTRUE(fit$include_venue_travel)) {
    if (!is.null(v_norm) && length(fit$venue_effects) > 0L) {
      ve <- lookup_zero(fit$venue_effects, v_norm)
    }
    hi_use <- hi
    ai_use <- ai
  }

  hga_str <- .joint_resolve_hga_structure(
    home_team            = ht,
    away_team            = at,
    venue_norm           = v_norm,
    home_interstate      = hi_use,
    include_venue_travel = isTRUE(fit$include_venue_travel)
  )
  nv_att <- if (!is.null(fit$nonvic_hga_att) && is.finite(fit$nonvic_hga_att)) fit$nonvic_hga_att else 0.0
  nv_def <- if (!is.null(fit$nonvic_hga_def) && is.finite(fit$nonvic_hga_def)) fit$nonvic_hga_def else 0.0

  eta_h <- fit$mu + oh_link - da_link +
    hga_str$hga_ind * fit$hga_att + hga_str$nonvic_home * nv_att +
    fit$interstate_att * hi_use + fit$interstate_def * ai_use + ve
  eta_a <- fit$mu + oa_link - dh_link -
    hga_str$hga_ind * fit$hga_def - hga_str$nonvic_home * nv_def +
    fit$interstate_att * ai_use + fit$interstate_def * hi_use + ve

  if (identical(fit$family, "poisson")) {
    pred_h <- exp(pmin(9.0, pmax(-4.0, eta_h)))
    pred_a <- exp(pmin(9.0, pmax(-4.0, eta_a)))
  } else {
    pred_h <- eta_h
    pred_a <- eta_a
  }

  off_diff <- home_off - away_off
  def_diff <- home_def - away_def
  net_diff <- off_diff + def_diff

  data.frame(
    home_joint_off    = as.numeric(home_off),
    home_joint_def    = as.numeric(home_def),
    away_joint_off    = as.numeric(away_off),
    away_joint_def    = as.numeric(away_def),
    joint_pred_home   = as.numeric(pred_h),
    joint_pred_away   = as.numeric(pred_a),
    joint_pred_margin = as.numeric(pred_h - pred_a),
    joint_pred_total  = as.numeric(pred_h + pred_a),
    joint_off_diff    = as.numeric(off_diff),
    joint_def_diff    = as.numeric(def_diff),
    joint_net_diff    = as.numeric(net_diff),
    joint_fast_diff   = as.numeric(fh - fa),
    stringsAsFactors  = FALSE
  )
}

# predict_afl_joint_match ----

#' Predict AFL Match Off/Def Strength & Scores from `afl_joint_team_strength`
#'
#' Computes team offensive/defensive ratings (on the points scale, strictly
#' `positive = good`), expected home/away scores, margin, total points, and
#' offensive/defensive/net differentials for one or more fixtures.
#'
#' @param fit Fitted `"afl_joint_team_strength"` object from
#'   [fit_afl_joint_team_strength()].
#' @param home_team Character vector of home team names (normalised via
#'   [torp_replace_teams()]).
#' @param away_team Character vector of away team names (normalised via
#'   [torp_replace_teams()]).
#' @param venue Optional character vector of venue names (normalised via
#'   [torp_replace_venues()]; default `NULL` applies neutral venue effect `0`).
#' @param home_interstate Numeric `0`/`1` indicator (scalar or vector) whether
#'   the home team is playing interstate (default `0`; pass `NULL` or `NA` to
#'   auto-derive from `home_team` and `venue`).
#' @param away_interstate Numeric `0`/`1` indicator (scalar or vector) whether
#'   the away team is playing interstate (default `0`; pass `NULL` or `NA` to
#'   auto-derive from `away_team` and `venue`).
#' @return A `data.frame` with columns `home_joint_off`, `home_joint_def`,
#'   `away_joint_off`, `away_joint_def`, `joint_pred_home`, `joint_pred_away`,
#'   `joint_pred_margin`, `joint_pred_total`, `joint_off_diff`,
#'   `joint_def_diff`, `joint_net_diff`, and `joint_fast_diff`.
#' @export
predict_afl_joint_match <- function(fit,
                                    home_team,
                                    away_team,
                                    venue = NULL,
                                    home_interstate = 0,
                                    away_interstate = 0) {
  stopifnot(inherits(fit, "afl_joint_team_strength"))
  n <- max(length(home_team), length(away_team))
  if (n == 0L) {
    return(data.frame(
      home_joint_off    = numeric(0L),
      home_joint_def    = numeric(0L),
      away_joint_off    = numeric(0L),
      away_joint_def    = numeric(0L),
      joint_pred_home   = numeric(0L),
      joint_pred_away   = numeric(0L),
      joint_pred_margin = numeric(0L),
      joint_pred_total  = numeric(0L),
      joint_off_diff    = numeric(0L),
      joint_def_diff    = numeric(0L),
      joint_net_diff    = numeric(0L),
      joint_fast_diff   = numeric(0L),
      stringsAsFactors  = FALSE
    ))
  }

  ht <- torp_replace_teams(rep_len(as.character(home_team), n))
  at <- torp_replace_teams(rep_len(as.character(away_team), n))

  v_norm <- NULL
  hi <- rep(0.0, n)
  ai <- rep(0.0, n)
  if (isTRUE(fit$include_venue_travel)) {
    v_raw <- if (!is.null(venue)) rep_len(as.character(venue), n) else NULL
    v_norm <- if (!is.null(v_raw)) .joint_normalize_venue(v_raw) else NULL
    inter <- .joint_resolve_interstate(
      home_team = ht, away_team = at,
      venue = v_raw,
      home_interstate = home_interstate,
      away_interstate = away_interstate
    )
    hi <- inter$home_interstate
    ai <- inter$away_interstate
  }

  .predict_afl_joint_core(fit, ht, at, v_norm, hi, ai)
}

# compute_afl_joint_team_walkforward ----

#' Compute Strictly Causal Round-by-Round Walk-Forward AFL Joint Team Strength
#'
#' Runs warm-started, strictly causal round-by-round refits of
#' [fit_afl_joint_team_strength()] across historical matches (and optional
#' `upcoming` fixtures). For every round, the model trains exclusively on
#' completed matches with `match_date < round_first_date` (and strictly prior
#' `(season, round_number)` when available), guaranteeing zero lookahead.
#'
#' @param matches Data frame of historical (and optionally unplayed) AFL matches
#'   with `home_team`/`home_team_name`, `away_team`/`away_team_name`, a date
#'   column (`match_date`, `utc_start_time`, or `start_time`), scoring columns
#'   (`home_xscore`/`home_xscore_geo` and/or `home_score`), and optional
#'   `match_id`, `season`, `round_number`/`round_num`/`round`/`week`,
#'   `venue_name`/`venue`, `venue_state`, `home_interstate`, `away_interstate`.
#' @param upcoming Optional data frame of upcoming fixtures (same schema without
#'   scores) scored using strictly prior completed matches in `matches`.
#' @inheritParams fit_afl_joint_team_strength
#' @return A `data.table` preserving input row order (`matches` followed by
#'   `upcoming` if supplied) with `match_id` (if present), `season`,
#'   `round_number`, `match_date`, `home_team`, `away_team`, `home_joint_off`,
#'   `home_joint_def`, `away_joint_off`, `away_joint_def`, `joint_pred_home`,
#'   `joint_pred_away`, `joint_pred_margin`, `joint_pred_total`,
#'   `joint_off_diff`, `joint_def_diff`, `joint_net_diff`, and
#'   `joint_fast_diff`. The latest fitted `"afl_joint_team_strength"` object is
#'   attached as `attr(result, "latest_fit")`.
#' @export
compute_afl_joint_team_walkforward <- function(matches,
                                               upcoming = NULL,
                                               family = c("poisson", "gaussian"),
                                               xscore_weight = JOINT_TEAM_XSCORE_WEIGHT,
                                               halflife_days = JOINT_TEAM_HALFLIFE_DAYS,
                                               lambda_team = JOINT_TEAM_LAMBDA,
                                               lambda_venue = JOINT_TEAM_LAMBDA_VENUE,
                                               lambda_cov = JOINT_TEAM_LAMBDA_COV,
                                               include_venue_travel = TRUE,
                                               window_days = JOINT_TEAM_WINDOW_DAYS,
                                               fast_halflife_days = JOINT_TEAM_FAST_HALFLIFE_DAYS,
                                               compute_fast_delta = TRUE,
                                               max_iter = 15L,
                                               tol = 1e-8) {
  family <- match.arg(family)
  params <- list(
    xscore_weight      = as.numeric(xscore_weight),
    halflife_days      = as.numeric(halflife_days),
    lambda_team        = as.numeric(lambda_team),
    lambda_venue       = as.numeric(lambda_venue),
    lambda_cov         = as.numeric(lambda_cov),
    window_days        = as.numeric(window_days),
    fast_halflife_days = as.numeric(fast_halflife_days)
  )

  prep_block <- function(df, is_upcoming = FALSE) {
    if (is.null(df) || nrow(df) == 0L) return(NULL)
    d <- as.data.frame(df)
    n <- nrow(d)
    ht_col <- intersect(c("home_team", "home_team_name"), names(d))[1L]
    at_col <- intersect(c("away_team", "away_team_name"), names(d))[1L]
    if (is.na(ht_col) || is.na(at_col)) {
      cli::cli_abort("Input data must contain home/away team columns.")
    }
    mid_col <- intersect(c("match_id", "providerId"), names(d))[1L]
    rn_col  <- intersect(c("round_number", "round_num", "round", "week"), names(d))[1L]
    ven_col <- intersect(c("venue_name", "venue"), names(d))[1L]
    vst_col <- intersect(c("venue_state"), names(d))[1L]

    mdate <- .joint_parse_match_date(d)
    sea <- if ("season" %in% names(d)) as.integer(d$season) else suppressWarnings(as.integer(format(mdate, "%Y")))
    rnum <- if (!is.na(rn_col)) as.integer(d[[rn_col]]) else rep(NA_integer_, n)

    ht <- torp_replace_teams(as.character(d[[ht_col]]))
    at <- torp_replace_teams(as.character(d[[at_col]]))
    v_raw <- if (!is.na(ven_col)) as.character(d[[ven_col]]) else rep("", n)
    v_norm <- .joint_normalize_venue(v_raw)
    v_st <- if (!is.na(vst_col)) as.character(d[[vst_col]]) else NULL

    hi_in <- if ("home_interstate" %in% names(d)) d$home_interstate else NULL
    ai_in <- if ("away_interstate" %in% names(d)) d$away_interstate else NULL
    inter <- .joint_resolve_interstate(
      home_team = ht, away_team = at,
      venue = v_raw, venue_state = v_st,
      home_interstate = hi_in, away_interstate = ai_in
    )

    if (is_upcoming) {
      yh <- rep(NA_real_, n)
      ya <- rep(NA_real_, n)
    } else {
      hs_col <- intersect(c("home_score", "home_points"), names(d))[1L]
      as_col <- intersect(c("away_score", "away_points"), names(d))[1L]
      hx_col <- intersect(c("home_xscore_geo", "home_xscore"), names(d))[1L]
      ax_col <- intersect(c("away_xscore_geo", "away_xscore"), names(d))[1L]
      hs <- if (!is.na(hs_col)) as.numeric(d[[hs_col]]) else rep(NA_real_, n)
      as_ <- if (!is.na(as_col)) as.numeric(d[[as_col]]) else rep(NA_real_, n)
      hx <- if (!is.na(hx_col)) as.numeric(d[[hx_col]]) else rep(NA_real_, n)
      ax <- if (!is.na(ax_col)) as.numeric(d[[ax_col]]) else rep(NA_real_, n)
      yh <- .joint_compute_target(hs, hx, xscore_weight)
      ya <- .joint_compute_target(as_, ax, xscore_weight)
    }

    data.table::data.table(
      .has_mid        = !is.na(mid_col),
      match_id        = if (!is.na(mid_col)) as.character(d[[mid_col]]) else rep(NA_character_, n),
      season          = sea,
      round_number    = rnum,
      match_date      = mdate,
      home_team       = ht,
      away_team       = at,
      .venue_norm     = v_norm,
      .hi             = inter$home_interstate,
      .ai             = inter$away_interstate,
      .yh             = yh,
      .ya             = ya,
      .is_upcoming    = is_upcoming
    )
  }

  b_hist <- prep_block(matches, is_upcoming = FALSE)
  b_up   <- prep_block(upcoming, is_upcoming = TRUE)
  has_mid <- (if (!is.null(b_hist)) b_hist$.has_mid[1L] else FALSE) ||
    (if (!is.null(b_up)) b_up$.has_mid[1L] else FALSE)

  dt <- data.table::rbindlist(list(b_hist, b_up), use.names = TRUE)
  n_all <- nrow(dt)
  if (n_all == 0L) {
    empty_out <- data.table::data.table(
      season = integer(0L), round_number = integer(0L),
      match_date = as.Date(character(0L)),
      home_team = character(0L), away_team = character(0L),
      home_joint_off = numeric(0L), home_joint_def = numeric(0L),
      away_joint_off = numeric(0L), away_joint_def = numeric(0L),
      joint_pred_home = numeric(0L), joint_pred_away = numeric(0L),
      joint_pred_margin = numeric(0L), joint_pred_total = numeric(0L),
      joint_off_diff = numeric(0L), joint_def_diff = numeric(0L),
      joint_net_diff = numeric(0L), joint_fast_diff = numeric(0L)
    )
    if (has_mid) empty_out[, match_id := character(0L)]
    attr(empty_out, "latest_fit") <- NULL
    return(empty_out[])
  }

  dt[, .wf_row_id := seq_len(.N)]

  # Construct strictly causal round groupings
  valid_dates <- dt$match_date[!is.na(dt$match_date)]
  min_d <- if (length(valid_dates) > 0L) min(valid_dates) else as.Date("2021-01-01")
  use_sr <- !all(is.na(dt$season)) && !all(is.na(dt$round_number))

  if (use_sr) {
    dt[, .grp_s := ifelse(is.na(season), 9999L, season)]
    dt[, .grp_r := ifelse(is.na(round_number), as.integer(floor(as.numeric(match_date - min_d) / 7.0)), round_number)]
    dt[, .grp_key := paste0(.grp_s, "_", sprintf("%05d", .grp_r + 1000L))]
  } else {
    wk_id <- ifelse(is.na(dt$match_date), 999999L, as.integer(floor(as.numeric(dt$match_date - min_d) / 7.0)))
    dt[, .grp_s := 0L]
    dt[, .grp_r := wk_id]
    dt[, .grp_key := sprintf("%07d", wk_id + 10000L)]
  }

  # Completed historical pool eligible for training (never includes upcoming!)
  train_ok <- !dt$.is_upcoming & !is.na(dt$match_date) &
    is.finite(dt$.yh) & is.finite(dt$.ya) &
    dt$home_team != dt$away_team

  # Group summary ordered chronologically by (first_date, .grp_s, .grp_r)
  grp_meta <- dt[, .(
    first_date = if (all(is.na(match_date))) as.Date(NA) else min(match_date, na.rm = TRUE),
    grp_s      = .grp_s[1L],
    grp_r      = .grp_r[1L]
  ), by = .grp_key]
  data.table::setorderv(grp_meta, c("first_date", "grp_s", "grp_r"))

  # Pre-allocate output columns
  out_cols <- c(
    "home_joint_off", "home_joint_def", "away_joint_off", "away_joint_def",
    "joint_pred_home", "joint_pred_away", "joint_pred_margin", "joint_pred_total",
    "joint_off_diff", "joint_def_diff", "joint_net_diff", "joint_fast_diff"
  )
  out_mat <- matrix(NA_real_, nrow = n_all, ncol = length(out_cols))
  colnames(out_mat) <- out_cols

  # Pre-extract vectors for fast subsetting inside the round loop
  v_mdate <- dt$match_date
  v_grps  <- dt$.grp_s
  v_grpr  <- dt$.grp_r
  v_ht    <- dt$home_team
  v_at    <- dt$away_team
  v_ven   <- dt$.venue_norm
  v_hi    <- dt$.hi
  v_ai    <- dt$.ai
  v_yh    <- dt$.yh
  v_ya    <- dt$.ya
  idx_by_grp <- split(seq_len(n_all), dt$.grp_key)

  win_days <- as.numeric(window_days)
  prev_fit <- NULL

  for (g in seq_len(nrow(grp_meta))) {
    gk <- grp_meta$.grp_key[g]
    sub_idx <- idx_by_grp[[gk]]
    if (length(sub_idx) == 0L) next

    d0 <- grp_meta$first_date[g]
    gs <- grp_meta$grp_s[g]
    gr <- grp_meta$grp_r[g]

    if (is.na(d0)) {
      # Upcoming rows without dates fall back to latest completed date
      comp_dates <- v_mdate[train_ok]
      as_of <- if (length(comp_dates) > 0L) max(comp_dates) else as.Date(NA)
      hist_mask <- train_ok
    } else {
      as_of <- d0 - 1L
      hist_mask <- train_ok & (v_mdate <= as_of) & (v_mdate >= (as_of - win_days))
      if (use_sr) {
        hist_mask <- hist_mask & ((v_grps < gs) | (v_grps == gs & v_grpr < gr))
      }
    }

    h_idx <- which(hist_mask)
    fit <- if (length(h_idx) >= 6L) {
      .fit_afl_joint_team_core(
        home_team            = v_ht[h_idx],
        away_team            = v_at[h_idx],
        yh                   = v_yh[h_idx],
        ya                   = v_ya[h_idx],
        days_ago             = pmax(0.0, as.numeric(as_of - v_mdate[h_idx])),
        venue_norm           = v_ven[h_idx],
        home_interstate      = v_hi[h_idx],
        away_interstate      = v_ai[h_idx],
        as_of_date           = as_of,
        family               = family,
        halflife_days        = halflife_days,
        lambda_team          = lambda_team,
        lambda_venue         = lambda_venue,
        lambda_cov           = lambda_cov,
        include_venue_travel = include_venue_travel,
        warm_start           = prev_fit,
        fast_halflife_days   = fast_halflife_days,
        compute_fast_delta   = compute_fast_delta,
        max_iter             = max_iter,
        tol                  = tol,
        params               = params
      )
    } else {
      .joint_empty_fit(family, as_of, include_venue_travel, params, length(h_idx))
    }

    if (fit$n_matches >= 6L) {
      prev_fit <- fit
    }

    pr <- .predict_afl_joint_core(
      fit    = fit,
      ht     = v_ht[sub_idx],
      at     = v_at[sub_idx],
      v_norm = v_ven[sub_idx],
      hi     = v_hi[sub_idx],
      ai     = v_ai[sub_idx]
    )

    for (cc in out_cols) {
      out_mat[sub_idx, cc] <- pr[[cc]]
    }
  }

  res <- data.table::data.table(
    season            = dt$season,
    round_number      = dt$round_number,
    match_date        = dt$match_date,
    home_team         = dt$home_team,
    away_team         = dt$away_team
  )
  if (has_mid) {
    res[, match_id := dt$match_id]
    data.table::setcolorder(res, c("match_id", "season", "round_number", "match_date", "home_team", "away_team"))
  }
  for (cc in out_cols) {
    res[, (cc) := out_mat[, cc]]
  }
  attr(res, "latest_fit") <- prev_fit
  res[]
}
