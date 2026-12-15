# TORP (AFL) Autoresearch Protocol

Autonomous overnight model-improvement protocol for `torp` (AFL), modeled on Karpathy's `autoresearch` loop.

## 1. Locked Evaluation Contract

- **Branch**: `dev` ONLY (never commit to `main`).
- **Editable file**: `scripts/autoresearch/candidate.R` ONLY (`fit_candidate(train_df)` and `predict_candidate(model, test_x)`).
- **Locked harness**: `scripts/autoresearch/eval_oos.R` (DO NOT EDIT during search).
- **Training / Tuning Split**: `2022-2024` AFLM seasons (`season <= 2024`).
- **Locked Holdout**: `2025-2026` AFLM seasons (`season %in% 2025:2026`).
- **Strictly Frozen Future**: `2027+` AFLM season (never loaded).
- **Primary Metric**: Holdout binary win-probability `log_loss` (`y %in% c(0, 1)`), paired against frozen `torp_base_gam_v6` baseline (`baseline_v0`).
- **Secondary Metrics**: `brier`, `margin_mae`, `rmse`, `delta_ll_vs_market` (Betfair AFL Closing Match Odds), and `hc_delta_ll_vs_market` (Betfair AFL Closing Handicap).
- **Cluster Bootstrap Unit**: `season_round` (4,000 deterministic cluster resamples, seed `20261215`).
- **Strict Acceptance Gate**: `gate_pass == true` ONLY IF:
  1. All 5 leakage checks pass (`temporal`, `no_targets`, `no_odds`, `slice_inv`, `valid_out`).
  2. `delta_ll_vs_baseline < 0` (strictly lower holdout log loss than `baseline_v0`).
  3. `cluster_bootstrap_p_value < 0.05`.
  4. Market-free Principle 0 holds: ZERO market odds or closing-line inputs are ever used in training or prediction.
  5. Do NOT peek at holdout residuals or tune hyperparameters on `2025-2026`; do all CV / regularization tuning strictly inside `fit_candidate(train_df)` using `2022-2024` expanding or season-blocked folds.

## 2. Exact Run Commands

Run a quick check without logging:
```powershell
Rscript C:/dev/torpverse/torp/scripts/autoresearch/eval_oos.R
```

Run and log a candidate experiment to `scripts/autoresearch/experiments.tsv`:
```powershell
Rscript C:/dev/torpverse/torp/scripts/autoresearch/eval_oos.R --tag <exp_tag> --log "<concise hypothesis>"
```

## 3. Keep / Revert Loop

For each hypothesis in the queue:
1. Formulate a crisp, market-free hypothesis grounded in AFL physics or a known weakness from `model-card.json`.
2. Edit `scripts/autoresearch/candidate.R` (keep all hyperparameter selection strictly inside `fit_candidate(train_df)` via `2022-2024` CV).
3. Run `Rscript scripts/autoresearch/eval_oos.R --tag <exp_tag> --log "<hypothesis>"`.
4. Parse the `AUTORESEARCH_RESULT: {...}` JSON line:
   - If `gate_pass == true` AND `hc_delta_ll_vs_market` does not materially degrade (verify both Match Odds and Handicap):
     - Stage explicitly: `git add scripts/autoresearch/candidate.R scripts/autoresearch/experiments.tsv`
     - Commit on `dev` with the exact `delta_ll_vs_baseline` and `cluster_bootstrap_p_value`.
     - Update the baseline reference note in your loop summary and move to the next hypothesis.
   - Else (`gate_pass == false`):
     - Revert candidate immediately: `git checkout -- scripts/autoresearch/candidate.R`
     - Keep the logged `DISCARD` row in `scripts/autoresearch/experiments.tsv` so dead ends are never retried.
5. Never modify production models, `predictions.parquet`, or `eval_oos.R`.

## 4. High-ROI AFL Research Hypotheses Queue

1. **Heavy-Favorite & Away-Favorite Tail Calibration (`0.80+` bucket)**: `model-card.json` flags overconfidence on heavy favorites (`>= 0.80`) and away favorites. Fit an L2-regularized asymmetric logit temperature + away-favorite intercept shift strictly on `2022-2024` CV (`logit(p) = a * lgt(pred_win) + b * I(pred_win < 0.5) * lgt(pred_win)`).
2. **Student-t / Heavy-Tailed Margin-to-WP Link**: AFL blowouts and late-game junk-time scoring produce heavier margin tails than Gaussian. Test fitting a Student-t CDF link (`pt(pred_margin / sigma, df = nu)`) blended with `pred_win`, with `(sigma, nu, blend_w)` tuned strictly on `2022-2024` season-blocked CV.
3. **Late-Season (`R17-R24`) Shrinkage & Dead-Rubber Uncertainty**: `model-card.json` identifies R17-R24 (`+0.0328` LL gap) as a primary weakness (resting players, finals locks, tanking). Test round-dependent logit temperature compression for `round_num >= 17` and interaction with `cont4_diff` / `rook_diff`.
4. **Ridge xScore Residual Head with Dual Margin/WP Shrinkage**: Combine `ridge_resid` (`ridge_margin - pred_margin`) and `ridge_fast_diff` via heavily penalized L2 ridge (`lambda` chosen by `2022-2024` leave-one-season-out CV) with separate shrinkage caps for Match Odds vs Handicap margin so Handicap LL does not regress.
5. **EPR vs PSR Round-Dynamic Weighting**: Early in the season (`R01-R06`), player-skill ratings (`psr_diff`) may carry cleaner signal than noisy early-season team `epr_diff` (and vice versa mid-season). Test an L2 residual term `(epr_diff - psr_diff) * exp(-round_num / tau)` fitted strictly on `2022-2024`.
6. **Heteroscedastic Margin Dispersion (`margin_sd`) for Handicap Pricing**: Model `log(abs(actual_margin - pred_margin))` as a function of `abs(pred_margin)`, `eff_rain_mm`, `eff_wind_kmh`, `eff_roof`, and `round_num >= 17` on `2022-2024` to sharpen Handicap cover probabilities without touching point-estimate margins.
7. **Shot-Accuracy Mean Reversion (`conv_luck_diff`) Non-Linear Clipping**: Extreme goal/behind conversion luck reverts strongly over 3-5 weeks, while small noise does not. Test Huber/tanh-clipped `conv_luck_diff` as a penalized residual on `pred_margin` and `logit(pred_win)`.
8. **Lineup Continuity x Favorite Compression**: When a heavy favorite (`abs(pred_margin) > 20`) suffers sudden lineup churn (`cont4_diff` negative or `rook_diff` elevated), upset probability increases non-linearly. Test `pred_margin * cont4_diff` and `pred_margin * rook_diff` interaction terms.
9. **Venue-State & Interstate Rest Interaction with Non-Linear Decay**: Earlier linear weather/travel terms were falsified globally, but severe compounding fatigue (`short_break_diff * interstate_diff` and `h_prev_inter`/`a_prev_inter` 5-day backup off WA/QLD trips) may isolate a cleaner tail effect when strongly L2-shrunk.
