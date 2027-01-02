# Tests for R/joint_team_strength.R (Joint Off/Def + Interstate/Venue Ridge)

.make_synthetic_joint_league <- function(n_rounds = 12L, seed = 20261231L) {
  set.seed(seed)
  teams <- c(
    "Brisbane Lions",       # QLD — elite offense (+18)
    "Carlton Blues",        # VIC — elite defense (+18)
    "Sydney Swans",         # NSW — balanced strong (+8 off, +8 def)
    "West Coast Eagles",    # WA  — weak offense (-14) & weak defense (-12)
    "Adelaide Crows",       # SA  — average (0, 0)
    "Geelong Cats"          # VIC — average (-12 off, -14 def? keep near zero)
  )
  off_true <- c(
    "Brisbane Lions"    =  18.0,
    "Carlton Blues"     =   0.0,
    "Sydney Swans"      =   8.0,
    "West Coast Eagles" = -16.0,
    "Adelaide Crows"    =  -4.0,
    "Geelong Cats"      =  -6.0
  )
  def_true <- c(
    "Brisbane Lions"    =   0.0,
    "Carlton Blues"     =  18.0,
    "Sydney Swans"      =   8.0,
    "West Coast Eagles" = -14.0,
    "Adelaide Crows"    =  -6.0,
    "Geelong Cats"      =  -6.0
  )
  # Home venues with clear scoring environments:
  # Docklands (+14 high-scoring), Kardinia Park (-12 low-scoring), others neutral
  home_venue <- c(
    "Brisbane Lions"    = "Gabba",
    "Carlton Blues"     = "Marvel Stadium",
    "Sydney Swans"      = "SCG",
    "West Coast Eagles" = "Optus Stadium",
    "Adelaide Crows"    = "Adelaide Oval",
    "Geelong Cats"      = "GMHBA Stadium"
  )
  venue_boost <- c(
    "Gabba"          =   0.0,
    "Marvel Stadium" =  14.0,
    "SCG"            =   0.0,
    "Optus Stadium"  =   0.0,
    "Adelaide Oval"  =   0.0,
    "GMHBA Stadium"  = -12.0
  )
  team_state <- c(
    "Brisbane Lions"    = "QLD",
    "Carlton Blues"     = "VIC",
    "Sydney Swans"      = "NSW",
    "West Coast Eagles" = "WA",
    "Adelaide Crows"    = "SA",
    "Geelong Cats"      = "VIC"
  )
  venue_state_map <- c(
    "Gabba"          = "QLD",
    "Marvel Stadium" = "VIC",
    "SCG"            = "NSW",
    "Optus Stadium"  = "WA",
    "Adelaide Oval"  = "SA",
    "GMHBA Stadium"  = "VIC"
  )

  # All ordered home-away pairs (30 pairs -> cycle across rounds, 3 games/round)
  all_pairs <- expand.grid(h = teams, a = teams, stringsAsFactors = FALSE)
  all_pairs <- all_pairs[all_pairs$h != all_pairs$a, , drop = FALSE]
  n_pairs <- nrow(all_pairs)

  d0 <- as.Date("2025-03-14")
  rows <- vector("list", n_rounds * 3L)
  k <- 0L
  for (r in seq_len(n_rounds)) {
    for (g in 1:3) {
      k <- k + 1L
      p_idx <- ((k - 1L) %% n_pairs) + 1L
      ht <- all_pairs$h[p_idx]
      at <- all_pairs$a[p_idx]
      ven <- home_venue[[ht]]
      vst <- venue_state_map[[ven]]
      hi <- as.numeric(team_state[[ht]] != vst)
      ai <- as.numeric(team_state[[at]] != vst)

      # True DGP: positive = good (off adds to own score, def subtracts from opp score)
      # Interstate travel penalizes traveler scoring by -8 pts and defense by +4 conceded
      yh <- 84.0 + off_true[[ht]] - def_true[[at]] + 4.0 - 8.0 * hi + 4.0 * ai +
        venue_boost[[ven]] + stats::rnorm(1L, 0, 2.0)
      ya <- 84.0 + off_true[[at]] - def_true[[ht]] - 3.0 - 8.0 * ai + 4.0 * hi +
        venue_boost[[ven]] + stats::rnorm(1L, 0, 2.0)

      rows[[k]] <- data.frame(
        match_id     = sprintf("SYN_%02d_%d", r, g),
        season       = 2025L,
        round_number = as.integer(r),
        match_date   = d0 + (r - 1L) * 7L + (g - 1L),
        home_team    = ht,
        away_team    = at,
        venue_name   = ven,
        venue_state  = vst,
        home_score   = round(yh),
        away_score   = round(ya),
        home_xscore  = yh,
        away_xscore  = ya,
        stringsAsFactors = FALSE
      )
    }
  }
  do.call(rbind, rows)
}

test_that("fit_afl_joint_team_strength converges and enforces positive=good sign convention for both families", {
  df <- .make_synthetic_joint_league(n_rounds = 14L, seed = 101L)

  for (fam in c("poisson", "gaussian")) {
    fit <- fit_afl_joint_team_strength(df, family = fam, xscore_weight = 1.0, lambda_team = 0.5)
    expect_s3_class(fit, "afl_joint_team_strength")
    expect_identical(fit$family, fam)
    expect_identical(fit$sign_convention, "positive_is_good")
    expect_true(isTRUE(fit$converged))
    expect_equal(fit$n_matches, nrow(df))

    rt <- fit$ratings
    expect_equal(nrow(rt), 6L)
    expect_equal(mean(rt$off), 0.0, tolerance = 1e-10)
    expect_equal(mean(rt$def), 0.0, tolerance = 1e-10)
    expect_equal(rt$net, rt$off + rt$def, tolerance = 1e-12)

    # Elite offense -> Brisbane Lions; elite defense -> Carlton Blues; weakest net -> West Coast
    expect_identical(rt$team[which.max(rt$off)], "Brisbane Lions")
    expect_identical(rt$team[which.max(rt$def)], "Carlton Blues")
    expect_identical(rt$team[which.min(rt$net)], "West Coast Eagles")

    # Warm-start from converged fit returns the exact same convex optimum
    fit_ws <- fit_afl_joint_team_strength(df, family = fam, xscore_weight = 1.0, lambda_team = 0.5, warm_start = fit)
    expect_true(isTRUE(fit_ws$converged))
    expect_equal(fit_ws$ratings$off, fit$ratings$off, tolerance = 1e-6)
    expect_equal(fit_ws$ratings$def, fit$ratings$def, tolerance = 1e-6)
    if (fam == "poisson") {
      expect_lte(fit_ws$n_iter, 2L)
    }
  }
})

test_that("fit_afl_joint_team_strength recovers interstate travel and venue fixed effects and falls back gracefully", {
  df <- .make_synthetic_joint_league(n_rounds = 18L, seed = 202L)
  # Add explicit interstate home games (neutral venues) so both home_interstate & away_interstate vary
  df_extra <- df[1:12, ]
  df_extra$match_id <- paste0("NEUT_", seq_len(12L))
  df_extra$venue_name <- "TIO Stadium"
  df_extra$venue_state <- "NT"
  df_extra$home_xscore <- df_extra$home_xscore - 8.0
  df_extra$away_xscore <- df_extra$away_xscore - 8.0
  df_all <- rbind(df, df_extra)

  for (fam in c("poisson", "gaussian")) {
    fit <- fit_afl_joint_team_strength(
      df_all, family = fam, xscore_weight = 1.0,
      lambda_team = 0.5, lambda_venue = 1.0, lambda_cov = 0.1,
      include_venue_travel = TRUE
    )
    expect_true(isTRUE(fit$converged))
    # High-scoring Docklands > Low-scoring Kardinia Park
    expect_true(all(c("Docklands", "Kardinia Park") %in% names(fit$venue_effects)))
    expect_gt(fit$venue_effects[["Docklands"]], fit$venue_effects[["Kardinia Park"]])
    # Interstate travelers score fewer points (interstate_att < 0)
    expect_lt(fit$interstate_att, 0.0)
  }

  # Graceful fallback when venue and state columns are completely absent
  df_minimal <- df[, c("match_date", "home_team", "away_team", "home_score", "away_score")]
  fit_min <- fit_afl_joint_team_strength(df_minimal, family = "poisson", include_venue_travel = TRUE)
  expect_true(isTRUE(fit_min$converged))
  expect_length(fit_min$venue_effects, 0L)
  expect_equal(fit_min$interstate_att, 0.0)
  expect_equal(fit_min$interstate_def, 0.0)

  # Predict returns all 12 expected columns, handles scalar/vector/0-row and auto-interstate
  pr <- predict_afl_joint_match(
    fit,
    home_team = c("Brisbane Lions", "Carlton Blues"),
    away_team = c("West Coast Eagles", "Geelong Cats"),
    venue = c("Gabba", "Marvel Stadium"),
    home_interstate = c(0, 0),
    away_interstate = c(1, 0)
  )
  expected_cols <- c(
    "home_joint_off", "home_joint_def", "away_joint_off", "away_joint_def",
    "joint_pred_home", "joint_pred_away", "joint_pred_margin", "joint_pred_total",
    "joint_off_diff", "joint_def_diff", "joint_net_diff", "joint_fast_diff"
  )
  expect_true(all(expected_cols %in% names(pr)))
  expect_equal(nrow(pr), 2L)
  expect_equal(pr$joint_pred_margin, pr$joint_pred_home - pr$joint_pred_away, tolerance = 1e-12)
  expect_equal(pr$joint_pred_total, pr$joint_pred_home + pr$joint_pred_away, tolerance = 1e-12)
  expect_equal(pr$joint_off_diff, pr$home_joint_off - pr$away_joint_off, tolerance = 1e-12)
  expect_equal(pr$joint_def_diff, pr$home_joint_def - pr$away_joint_def, tolerance = 1e-12)
  expect_equal(pr$joint_net_diff, pr$joint_off_diff + pr$joint_def_diff, tolerance = 1e-12)
  # Strong Brisbane at home vs weak interstate West Coast must predict big positive margin
  expect_gt(pr$joint_pred_margin[1L], 25.0)

  # Auto-derived interstate (passing NA) matches explicit (0, 1) and (0, 0)
  pr_auto <- predict_afl_joint_match(
    fit,
    home_team = c("Brisbane Lions", "Carlton Blues"),
    away_team = c("West Coast Eagles", "Geelong Cats"),
    venue = c("Gabba", "Marvel Stadium"),
    home_interstate = NA,
    away_interstate = NA
  )
  expect_equal(pr_auto$joint_pred_margin, pr$joint_pred_margin, tolerance = 1e-12)

  # 0-row prediction & cold-start fit edge cases
  pr0 <- predict_afl_joint_match(fit, character(0L), character(0L))
  expect_equal(nrow(pr0), 0L)
  expect_true(all(expected_cols %in% names(pr0)))

  fit_cold <- fit_afl_joint_team_strength(df[1:3, ])
  expect_s3_class(fit_cold, "afl_joint_team_strength")
  expect_identical(fit_cold$sign_convention, "positive_is_good")
  expect_false(isTRUE(fit_cold$converged))
})

test_that("compute_afl_joint_team_walkforward is strictly zero-leakage (bit-for-bit on future mutation)", {
  df <- .make_synthetic_joint_league(n_rounds = 10L, seed = 303L)
  upcoming <- data.frame(
    match_id     = c("UP_1", "UP_2"),
    season       = c(2025L, 2025L),
    round_number = c(11L, 11L),
    match_date   = max(df$match_date) + c(7L, 8L),
    home_team    = c("Brisbane Lions", "Carlton Blues"),
    away_team    = c("West Coast Eagles", "Adelaide Crows"),
    venue_name   = c("Gabba", "Marvel Stadium"),
    venue_state  = c("QLD", "VIC"),
    stringsAsFactors = FALSE
  )

  wf1 <- compute_afl_joint_team_walkforward(df, upcoming = upcoming, family = "poisson")
  expect_equal(nrow(wf1), nrow(df) + nrow(upcoming))
  expect_identical(wf1$match_id, c(df$match_id, upcoming$match_id))
  expect_s3_class(attr(wf1, "latest_fit"), "afl_joint_team_strength")
  expect_true(all(is.finite(wf1$joint_pred_margin)))
  expect_true(all(is.finite(wf1$joint_pred_total)))

  # Massively mutate rounds 7-10 -> rounds 1-6 MUST be bit-for-bit identical!
  df_mut <- df
  fut <- df_mut$round_number >= 7L
  df_mut$home_score[fut] <- 400
  df_mut$away_score[fut] <- 5
  df_mut$home_xscore[fut] <- 400
  df_mut$away_xscore[fut] <- 5

  wf2 <- compute_afl_joint_team_walkforward(df_mut, upcoming = upcoming, family = "poisson")
  early <- which(wf1$round_number <= 6L)

  for (col in c("home_joint_off", "home_joint_def", "away_joint_off", "away_joint_def",
                "joint_pred_home", "joint_pred_away", "joint_pred_margin", "joint_pred_total",
                "joint_off_diff", "joint_def_diff", "joint_net_diff", "joint_fast_diff")) {
    expect_identical(wf2[[col]][early], wf1[[col]][early], info = col)
  }
  # Meanwhile upcoming round 11 MUST reflect the mutated rounds 7-10
  expect_false(isTRUE(all.equal(wf2$joint_pred_margin[wf2$match_id == "UP_1"],
                                wf1$joint_pred_margin[wf1$match_id == "UP_1"])))
})

test_that("opt-in use_joint_ridge wiring works cleanly in huber-ortho and total-points builders", {
  df <- .make_synthetic_joint_league(n_rounds = 8L, seed = 404L)
  results_df <- data.frame(
    match_id       = df$match_id,
    utc_start_time = paste0(format(df$match_date, "%Y-%m-%d"), "T09:00:00.000+0000"),
    home_team_name = df$home_team,
    away_team_name = df$away_team,
    venue_name     = df$venue_name,
    venue_state    = df$venue_state,
    home_score     = df$home_score,
    away_score     = df$away_score,
    stringsAsFactors = FALSE
  )
  xg_df <- data.frame(
    match_id    = df$match_id,
    home_xscore = df$home_xscore,
    away_xscore = df$away_xscore,
    xscore_diff = df$home_xscore - df$away_xscore,
    stringsAsFactors = FALSE
  )
  preds_df <- data.frame(
    match_id       = df$match_id,
    season         = df$season,
    round          = df$round_number,
    home_team      = df$home_team,
    away_team      = df$away_team,
    venue_name     = df$venue_name,
    utc_start_time = results_df$utc_start_time,
    epr_diff       = 0, psr_diff = 0, pred_margin = 5, pred_win = 0.55,
    margin         = df$home_score - df$away_score,
    stringsAsFactors = FALSE
  )

  # Huber-Ortho opt-in
  ho_jt <- build_afl_huber_ortho_features(preds_df, results_df, xg_df = xg_df, use_joint_ridge = TRUE)
  expect_true(all(c("ridge_margin", "ridge_resid", "ridge_fast_diff",
                    "joint_off_diff", "joint_def_diff", "joint_net_diff", "joint_pred_total") %in% names(ho_jt)))
  expect_true(all(is.finite(ho_jt$ridge_margin)))

  # Total points opt-in
  tot_matches <- data.frame(
    match_id       = df$match_id,
    season         = df$season,
    round_number   = df$round_number,
    utc_start_time = results_df$utc_start_time,
    home_team_name = df$home_team,
    away_team_name = df$away_team,
    venue_name     = df$venue_name,
    venue_state    = df$venue_state,
    home_score     = df$home_score,
    away_score     = df$away_score,
    stringsAsFactors = FALSE
  )
  tp_jt <- build_afl_total_points_features(tot_matches, xg_df = xg_df, use_joint_ridge = TRUE)
  expect_true(all(c("blend_team_del", "joint_pred_total", "joint_pred_margin",
                    "joint_off_diff", "joint_def_diff") %in% names(tp_jt)))
  expect_true(all(is.finite(tp_jt$joint_pred_total)))
})

test_that("real-data 2021-2026 AFL smoke test runs in < 3s and rates all 18 clubs cleanly", {
  data_dir <- "C:/dev/torpverse/torpdata/data"
  res_files <- sprintf("%s/results_%d.parquet", data_dir, 2021:2026)
  xg_files  <- sprintf("%s/xg_data_%d.parquet", data_dir, 2021:2026)
  skip_if_not(all(file.exists(c(res_files, xg_files))), "Local 2021-2026 torpdata parquets not available")
  skip_if_not_installed("arrow")

  res <- data.table::rbindlist(lapply(res_files, arrow::read_parquet), fill = TRUE)
  xg  <- data.table::rbindlist(lapply(xg_files, arrow::read_parquet), fill = TRUE)
  res <- res[season <= 2026L]
  m <- merge(
    unique(res[, .(match_id = as.character(match_id), season = as.integer(season),
                   round_number = as.integer(round_number), utc_start_time,
                   home_team_name, away_team_name, venue_name, venue_state,
                   home_score, away_score)], by = "match_id"),
    unique(xg[, .(match_id = as.character(match_id), home_xscore, away_xscore)], by = "match_id"),
    by = "match_id", all.x = TRUE
  )

  t0 <- proc.time()[["elapsed"]]
  wf <- compute_afl_joint_team_walkforward(m, family = "poisson")
  elapsed <- proc.time()[["elapsed"]] - t0

  expect_lt(elapsed, 3.0)
  expect_equal(nrow(wf), nrow(m))
  expect_true(all(is.finite(wf$joint_pred_margin)))
  expect_true(all(is.finite(wf$joint_pred_total)))

  fit26 <- fit_afl_joint_team_strength(m, family = "poisson")
  expect_true(isTRUE(fit26$converged))
  expect_identical(fit26$sign_convention, "positive_is_good")
  expect_equal(nrow(fit26$ratings), 18L)
  expect_equal(mean(fit26$ratings$off), 0.0, tolerance = 1e-10)
  expect_equal(mean(fit26$ratings$def), 0.0, tolerance = 1e-10)
  expect_true(is.finite(fit26$nonvic_hga_att))
  expect_true(is.finite(fit26$nonvic_hga_def))
})

test_that("shared Melbourne Vic-v-Vic derbies carry zero HGA and non-VIC home learns fortress covariates", {
  # Resolve structure helper directly
  hga_s <- torp:::.joint_resolve_hga_structure(
    home_team       = c("Carlton Blues", "Carlton Blues", "Geelong Cats", "West Coast Eagles", "West Coast Eagles"),
    away_team       = c("Collingwood Magpies", "Brisbane Lions", "Carlton Blues", "Carlton Blues", "Carlton Blues"),
    venue_norm      = c("M.C.G.", "M.C.G.", "Kardinia Park", "Perth Stadium", "M.C.G."),
    home_interstate = c(0, 0, 0, 0, 1),
    include_venue_travel = TRUE
  )
  # Carlton vs Collingwood at MCG: shared Vic derby -> hga_ind=0, nonvic_home=0
  # Carlton vs Brisbane at MCG: Vic hosts Interstate -> hga_ind=1, nonvic_home=0
  # Geelong vs Carlton at Kardinia Park: non-shared Vic fortress -> hga_ind=1, nonvic_home=0
  # West Coast vs Carlton at Perth Stadium: non-VIC fortress -> hga_ind=1, nonvic_home=1
  # West Coast vs Carlton at MCG (home_interstate=1): neutral/away -> hga_ind=1, nonvic_home=0
  expect_equal(hga_s$hga_ind,     c(0, 1, 1, 1, 1))
  expect_equal(hga_s$nonvic_home, c(0, 0, 0, 1, 0))

  # With include_venue_travel = FALSE, legacy flat HGA applies
  hga_off <- torp:::.joint_resolve_hga_structure(
    home_team = c("Carlton Blues", "West Coast Eagles"),
    away_team = c("Collingwood Magpies", "Carlton Blues"),
    venue_norm = c("M.C.G.", "Perth Stadium"),
    home_interstate = c(0, 0),
    include_venue_travel = FALSE
  )
  expect_equal(hga_off$hga_ind,     c(1, 1))
  expect_equal(hga_off$nonvic_home, c(0, 0))

  # Equal-strength Vic teams playing at MCG/Docklands must have exact 0 predicted margin
  df <- .make_synthetic_joint_league(n_rounds = 12L, seed = 2027L)
  fit <- fit_afl_joint_team_strength(df, family = "poisson", xscore_weight = 1.0)
  fit_eq <- fit
  fit_eq$off[] <- 0.0
  fit_eq$def[] <- 0.0
  pr_derby <- predict_afl_joint_match(
    fit_eq,
    home_team = c("Carlton Blues", "Collingwood Magpies"),
    away_team = c("Collingwood Magpies", "Carlton Blues"),
    venue     = c("MCG", "Marvel Stadium"),
    home_interstate = c(0, 0),
    away_interstate = c(0, 0)
  )
  expect_equal(pr_derby$joint_pred_margin, c(0.0, 0.0), tolerance = 1e-10)
  expect_true(all(c("nonvic_hga_att", "nonvic_hga_def") %in% names(fit$theta_raw)))
})
