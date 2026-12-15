test_that("score_torp_causal_ep_onnx scores AFL chains and blends 61/39 with torp XGBoost", {
  model_path <- .resolve_torp_onnx_path()
  skip_if_not(file.exists(model_path), "TorpCausalEP v2 ONNX model not cached locally")
  py_ok <- tryCatch({
    res <- system2("python", c("-c", shQuote("import onnxruntime, numpy, pandas")), stdout = TRUE, stderr = TRUE)
    is.null(attr(res, "status"))
  }, error = function(e) FALSE)
  skip_if_not(py_ok, "Python onnxruntime/numpy/pandas not available")

  pbp <- data.frame(
    match_id = c("CD_M202601", "CD_M202601", "CD_M202601", "CD_M202601"),
    chain_number = c(1L, 1L, 1L, 2L),
    display_order = c(1L, 2L, 3L, 1L),
    x = c(0, 35, 62, -40),
    y = c(0, 12, -8, 15),
    goal_x = c(80, 45, 18, 120),
    period = c(1L, 1L, 1L, 1L),
    period_seconds = c(10, 15, 22, 65),
    points_diff = c(0, 0, 0, 6),
    description = c("Centre Bounce", "Kick", "Mark", "Kick In"),
    player_position = c("MID", "MID", "FWD", "DEF"),
    disposal = c("UNK", "effective", "UNK", "effective"),
    shot_at_goal = c(0, 0, 1, 0),
    throw_in = c(0, 0, 0, 0),
    team_id = c("T1", "T1", "T1", "T2"),
    chain_team_id = c("T1", "T1", "T1", "T2"),
    opp_goal = c(0.12, 0.08, 0.03, 0.20),
    opp_behind = c(0.08, 0.06, 0.02, 0.12),
    behind = c(0.10, 0.14, 0.25, 0.08),
    goal = c(0.18, 0.28, 0.58, 0.10),
    no_score = c(0.52, 0.44, 0.12, 0.50),
    stringsAsFactors = FALSE
  )

  scored <- score_torp_causal_ep_onnx(pbp, model_path = model_path)
  expect_equal(nrow(scored), nrow(pbp))
  p_cols <- c("causal_opp_goal", "causal_opp_behind", "causal_behind", "causal_goal", "causal_no_score")
  expect_true(all(p_cols %in% names(scored)))
  row_sums <- rowSums(as.matrix(scored[, ..p_cols]))
  expect_equal(row_sums, rep(1, nrow(pbp)), tolerance = 1e-4)
  expect_true(all(is.finite(scored$causal_exp_pts)))
  expect_true(all(scored$causal_exp_pts >= -6 & scored$causal_exp_pts <= 6))
  # Shot near goal (row 3) should have higher EP than deep defensive kick-in (row 4)
  expect_gt(scored$causal_exp_pts[3], scored$causal_exp_pts[4])
  expect_true("blend_exp_pts" %in% names(scored))
  expect_true(all(is.finite(scored$blend_exp_pts)))
})
