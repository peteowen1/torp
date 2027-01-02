test_that("compute_ep_causal_priors is strictly causal and date-batched", {
  # 4 matches across 3 dates: M1 (day 1), M2 & M3 (day 2), M4 (day 3)
  mk_match <- function(mid, dt_str, labels) {
    data.frame(
      match_id       = rep(mid, length(labels)),
      utc_start_time = rep(dt_str, length(labels)),
      label_ep       = labels,
      stringsAsFactors = FALSE
    )
  }

  pbp <- rbind(
    mk_match("M1", "2026-03-10T09:00:00Z", c(0L, 1L, 2L, 3L, 3L, 3L, 4L)),
    mk_match("M2", "2026-03-17T09:00:00Z", rep(3L, 10L)),
    mk_match("M3", "2026-03-17T11:00:00Z", rep(0L, 10L)),
    mk_match("M4", "2026-03-24T09:00:00Z", rep(2L, 10L))
  )

  p1 <- compute_ep_causal_priors(pbp, halflife_matches = 40, prior_n = 20)
  expect_equal(nrow(p1), 4L)
  expect_equal(p1$match_id, c("M1", "M2", "M3", "M4"))

  # Every row sums to 1 and stays strictly inside (0, 1)
  cls <- c("opp_goal", "opp_behind", "behind", "goal", "no_score")
  rs <- rowSums(as.matrix(p1[, ..cls]))
  expect_equal(rs, rep(1.0, 4L), tolerance = 1e-12)
  expect_true(all(as.matrix(p1[, ..cls]) > 0 & as.matrix(p1[, ..cls]) < 1))

  # First match has zero prior matches -> equals train_prior exactly
  tp <- torp:::EP_PRIOR_SHIFT_TRAIN_DEFAULT
  tp <- tp / sum(tp)
  expect_equal(as.numeric(p1[match_id == "M1", ..cls]), as.numeric(tp), tolerance = 1e-12)
  expect_equal(p1[match_id == "M1"]$eff_matches, 0.0, tolerance = 1e-12)

  # Same-day matches M2 & M3 MUST share the exact same prior (computed strictly from M1)
  expect_equal(
    as.numeric(p1[match_id == "M2", ..cls]),
    as.numeric(p1[match_id == "M3", ..cls]),
    tolerance = 1e-12
  )

  # Strict causality: mutating M4 (future) MUST NOT alter M1, M2, or M3
  pbp_mut <- pbp
  pbp_mut$label_ep[pbp_mut$match_id == "M4"] <- 0L
  p2 <- compute_ep_causal_priors(pbp_mut, halflife_matches = 40, prior_n = 20)
  expect_equal(
    as.matrix(p2[match_id %in% c("M1", "M2", "M3"), ..cls]),
    as.matrix(p1[match_id %in% c("M1", "M2", "M3"), ..cls]),
    tolerance = 1e-12
  )

  # Unlabelled upcoming match inherits latest strictly prior EWMA without updating it
  pbp_live <- rbind(
    pbp,
    mk_match("M5_LIVE", "2026-03-31T09:00:00Z", c(NA_integer_, NA_integer_)),
    mk_match("M6_NEXT", "2026-04-07T09:00:00Z", c(NA_integer_, NA_integer_))
  )
  p_live <- compute_ep_causal_priors(pbp_live, halflife_matches = 40, prior_n = 20)
  expect_equal(
    as.numeric(p_live[match_id == "M5_LIVE", ..cls]),
    as.numeric(p_live[match_id == "M6_NEXT", ..cls]),
    tolerance = 1e-12
  )
})

test_that("apply_ep_prior_shift preserves identity, simplex, and Bayes monotonicity", {
  tp <- torp:::EP_PRIOR_SHIFT_TRAIN_DEFAULT
  raw_df <- data.frame(
    match_id   = c("M1", "M1", "M2", "M_UNKNOWN"),
    opp_goal   = c(0.20, 0.05, 0.30, 0.18),
    opp_behind = c(0.18, 0.05, 0.20, 0.17),
    behind     = c(0.25, 0.30, 0.20, 0.26),
    goal       = c(0.31, 0.55, 0.24, 0.32),
    no_score   = c(0.06, 0.05, 0.06, 0.07),
    stringsAsFactors = FALSE
  )
  cls <- c("opp_goal", "opp_behind", "behind", "goal", "no_score")

  # 1. Exact identity when causal_priors == train_prior (vector input)
  id_out <- apply_ep_prior_shift(raw_df, causal_priors = tp, train_prior = tp)
  expect_equal(as.matrix(id_out[, cls]), as.matrix(raw_df[, cls]), tolerance = 1e-12)

  # 2. Regime jump: lower opp_goal prior shifts opp_goal down & exp_pts up
  shifted_prior <- c(opp_goal = 0.15, opp_behind = 0.18, behind = 0.28, goal = 0.33, no_score = 0.06)
  adj_df <- apply_ep_prior_shift(raw_df, causal_priors = shifted_prior, train_prior = tp)
  expect_equal(rowSums(as.matrix(adj_df[, cls])), rep(1.0, nrow(raw_df)), tolerance = 1e-12)
  expect_true(all(adj_df$opp_goal < raw_df$opp_goal))
  ep_raw <- -6 * raw_df$opp_goal - raw_df$opp_behind + raw_df$behind + 6 * raw_df$goal
  ep_adj <- -6 * adj_df$opp_goal - adj_df$opp_behind + adj_df$behind + 6 * adj_df$goal
  expect_true(all(ep_adj > ep_raw))

  # 3. Match-level lookup table (data.frame AND data.table): matched rows shift, unknown falls back
  cp_tbl <- data.frame(
    match_id   = c("M1", "M2"),
    opp_goal   = c(0.15, tp[["opp_goal"]]),
    opp_behind = c(0.18, tp[["opp_behind"]]),
    behind     = c(0.28, tp[["behind"]]),
    goal       = c(0.33, tp[["goal"]]),
    no_score   = c(0.06, tp[["no_score"]]),
    stringsAsFactors = FALSE
  )
  tbl_out <- apply_ep_prior_shift(raw_df, causal_priors = cp_tbl, train_prior = tp)
  expect_equal(as.numeric(tbl_out[1, cls]), as.numeric(adj_df[1, cls]), tolerance = 1e-12)
  expect_equal(as.numeric(tbl_out[3, cls]), as.numeric(raw_df[3, cls]), tolerance = 1e-12)
  expect_equal(as.numeric(tbl_out[4, cls]), as.numeric(raw_df[4, cls]), tolerance = 1e-12)

  # data.table inputs on both ep_preds and causal_priors work identically
  dt_out <- apply_ep_prior_shift(
    data.table::as.data.table(raw_df),
    causal_priors = data.table::as.data.table(cp_tbl),
    train_prior = tp
  )
  expect_equal(as.matrix(dt_out[, ..cls]), as.matrix(tbl_out[, cls]), tolerance = 1e-12)

  # 4. Matrix input preserves matrix class and handles 0-row frames cleanly
  raw_mat <- as.matrix(raw_df[, cls])
  adj_mat <- apply_ep_prior_shift(raw_mat, causal_priors = shifted_prior, train_prior = tp)
  expect_true(is.matrix(adj_mat))
  expect_equal(adj_mat, as.matrix(adj_df[, cls]), tolerance = 1e-12)
  expect_equal(nrow(apply_ep_prior_shift(raw_df[0, ], causal_priors = tp)), 0L)
})

test_that("compute_ep_causal_priors and apply_ep_prior_shift validate malformed inputs", {
  expect_error(compute_ep_causal_priors("bad"), "data frame")
  expect_error(compute_ep_causal_priors(data.frame(a = 1)), "match_id")
  expect_error(compute_ep_causal_priors(data.frame(match_id = "M1")), "label_ep")
  expect_error(compute_ep_causal_priors(data.frame(match_id = "M1", label_ep = 1L), halflife_matches = 0), "positive")

  ok_df <- data.frame(opp_goal = 0.2, opp_behind = 0.2, behind = 0.2, goal = 0.3, no_score = 0.1)
  expect_error(apply_ep_prior_shift(ok_df, causal_priors = c(0.5, 0.5)), "length 5")
  expect_error(apply_ep_prior_shift(ok_df, causal_priors = c(-0.1, 0.2, 0.3, 0.4, 0.2)), "strictly positive")
  expect_error(apply_ep_prior_shift(data.frame(goal = 0.5), causal_priors = torp:::EP_PRIOR_SHIFT_TRAIN_DEFAULT), "missing")
})

test_that("get_epv_preds and add_epv_vars apply opt-in prior_shift consistently", {
  mock_ep <- structure(list(), class = "mock_ep_prior_mdl")
  local_mocked_bindings(
    load_model_with_fallback = function(name) {
      if (identical(name, "ep")) return(mock_ep)
      stop("unexpected model: ", name)
    }
  )
  local_mocked_bindings(
    predict = function(object, newdata, ...) {
      matrix(rep(c(0.20, 0.18, 0.25, 0.31, 0.06), each = nrow(newdata)), ncol = 5L)
    },
    .package = "stats"
  )

  # Build minimal valid frame carrying all EPV_MODEL_FEATURES + add_epv_vars cols
  n <- 4L
  df <- data.frame(
    match_id = rep("M1", n),
    period = rep(1L, n),
    description = c("Kick", "Mark", "Handball", "Kick"),
    shot_at_goal = rep(FALSE, n),
    disposal = rep("effective", n),
    points_shot = rep(NA_real_, n),
    player_name_given_name = rep("Test", n),
    player_name_surname = rep("Player", n),
    player_id = rep("P1", n),
    team_id_mdl = rep("T1", n),
    team = rep("Team1", n),
    lead_desc = c("Mark", "Handball", "Kick", "Out of Bounds"),
    points_diff = rep(0, n),
    utc_start_time = rep("2026-06-01T09:00:00Z", n),
    round_number = rep(10L, n),
    label_ep = c(3L, 3L, 2L, 0L),
    stringsAsFactors = FALSE
  )
  for (f in torp:::EPV_MODEL_FEATURES) {
    if (!f %in% names(df)) df[[f]] <- 0
  }

  # Default prior_shift = NULL is raw baseline
  base_out <- add_epv_vars(df)
  # Passing train_prior as causal_priors is exact identity
  tp <- torp:::EP_PRIOR_SHIFT_TRAIN_DEFAULT
  id_out <- add_epv_vars(df, prior_shift = tp, train_prior = tp)
  expect_equal(id_out$exp_pts, base_out$exp_pts, tolerance = 1e-5)
  expect_equal(id_out$opp_goal, base_out$opp_goal, tolerance = 1e-12)

  # Lower opp_goal prior shifts opp_goal down and exp_pts strictly up
  shifted <- c(opp_goal = 0.14, opp_behind = 0.18, behind = 0.28, goal = 0.34, no_score = 0.06)
  sh_out <- add_epv_vars(df, prior_shift = shifted, train_prior = tp)
  expect_true(all(sh_out$opp_goal < base_out$opp_goal))
  expect_true(all(sh_out$exp_pts > base_out$exp_pts))
  expect_equal(
    sh_out$opp_goal + sh_out$opp_behind + sh_out$behind + sh_out$goal + sh_out$no_score,
    rep(1.0, n),
    tolerance = 1e-12
  )
})
