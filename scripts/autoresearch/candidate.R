# ==============================================================================
# candidate.R (EDITABLE during overnight autoresearch)
#
# Contract:
#   fit_candidate(train_df) -> returns an arbitrary fitted model object.
#     - train_df contains ONLY strictly pre-holdout AFLM seasons (2022-2024).
#     - ZERO market/odds columns are present (Principle 0: market-free).
#     - Available targets: y (1=home win, 0=away win, 0.5=draw), actual_margin.
#
#   predict_candidate(model, test_x) -> returns data.table with columns:
#     match_id, pred_win (numeric in (0,1)), pred_margin (numeric),
#     margin_sd (positive numeric, used for Handicap derivative evaluation).
#     - test_x has ALL outcome and odds columns stripped.
#     - MUST be strictly row-independent (no transductive test-set peeking;
#       eval_oos.R verifies slice invariance to 1e-9).
#
# Baseline v0: Frozen torp_base_gam_v6 predictions (identity passthrough on
# pred_win and pred_margin, with Gaussian residual SD estimated on <=2024).
# ==============================================================================

fit_candidate <- function(train_df) {
  resid <- train_df$actual_margin - train_df$pred_margin
  margin_sd <- stats::sd(resid, na.rm = TRUE)
  if (!is.finite(margin_sd) || margin_sd <= 1.0) margin_sd <- 33.0
  list(
    name = "baseline_v0_torp_base_gam_v6",
    margin_sd = margin_sd
  )
}

predict_candidate <- function(model, test_x) {
  p <- pmin(1 - 1e-6, pmax(1e-6, as.numeric(test_x$pred_win)))
  m <- as.numeric(test_x$pred_margin)
  data.table::data.table(
    match_id    = as.character(test_x$match_id),
    pred_win    = p,
    pred_margin = m,
    margin_sd   = rep(as.numeric(model$margin_sd), nrow(test_x))
  )
}
