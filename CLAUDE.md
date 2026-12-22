# CLAUDE.md: torp R package

Core AFL analytics package: EP/WP/xG models, TORP/EPR/PSR player ratings, match prediction, simulations and the in-house AFL data scraper. Loaded by inthegame-blog and daisychain. Pipeline and module detail: [`ARCHITECTURE.md`](ARCHITECTURE.md); AFL API endpoints and fields: [`AFL-API-REFERENCE.md`](AFL-API-REFERENCE.md); cross-repo workflows: `../CLAUDE.md`.

File and export counts are deliberately not written here (every figure put in this file went stale within weeks). Run `ls R/*.R | wc -l` and `grep -c '^export' NAMESPACE`.

## Odd things in the code that reading it does not explain

- **Match model.** The GAM + XGBoost blend runs at `MATCH_BLEND_WEIGHT = 1.0` (`R/constants_match.R`), so the blend is the GAM side only. The served margin is that GAM output with a fitted Pseudo-Huber orthogonal + H3 late-season residual head on top (`.apply_afl_huber_ortho_pipeline()`, `R/match_huber_ortho.R`, called from `build_prediction_state()` in `match_model.R`; falls back to the base GAM on cold start or error), then a post-hoc recalibration sidecar (`match_calibration.R`, mirrors `wp_calibration`; identity fallback when the sidecar is absent). `xelo_diff` (the xScore team rating) replaced the sequential team-Elo `elo_diff` on 2026-07-28 (FABLE-MATCH-FEATURES-PLAN.md WS1b). Evaluation is a rolling week-by-week out-of-sample run (`torpmodels/data-raw/04-match-model/train_match_models.R`, `experiments/rolling_lib.R`), not a fixed `HOLDOUT_SEASON`.
- **AFLW.** Separate Elo + PSR + match-win-prob pipeline with its own constants (`constants_aflw.R`). `aflw-season-stats-weekly.yml` only takes a weekly dated snapshot of cumulative season stats (statspro) for differencing into per-round figures. AFLW Elo/PSR (`data-raw/06-stat-ratings/aflw_run_pipeline.R`) have no scheduled workflow, and the match model (`aflw_match_model.R`) is experimental and wired into no workflow (as of 2026-10).
- **Constants.** All tunables live in the `constants_*.R` files (no magic numbers in functions). Rating blend weights and decay parameters (`TORP_EPR_WEIGHT`, `EPR_DECAY_*`, `EPR_PRIOR_GAMES_*`, `EPV_WEIGHT_DECAY_DAYS`) are in `R/constants_ratings.R`; read the values there.
- **Logging** is silent unless `console_output = TRUE` (`setup_torp_logging()`).
- **EP/WP/shot training is not in this package**: it lives in `torpmodels/data-raw/train_models.R`. `data-raw/02-models/` holds the match-prediction builders only. `data-raw/07-stat-models/wt_av_modelling.R` is the canonical per-stat GAM trainer (released via torpmodels' `stat-models` tag; `data-raw/stat-models/` is only a local cache). `data-raw/rebuild_everything.R` re-runs the whole pipeline end to end.

### EPV v4 (Net Points) has been the published engine since 2026-09-07

**`EPV_ENGINE` and `RATING_VINTAGE` are different things and do not move together.** `EPV_ENGINE` names the method and is `"v4"`. `RATING_VINTAGE` names the published batch: it advances whenever the numbers change, method or not (read the current value in `R/constants_ratings.R`; none is written here). Reading the pair as one version once produced a wrong explanation, so say which one you mean. What must stay aligned is `RATING_VINTAGE` against the manifest's canonical vintage: `check_vintage_alignment(strict = TRUE)` aborts every nightly run when they differ, which is why a promotion is applied to the manifest BEFORE the new `RATING_VINTAGE` reaches `main`.

v4 allocates the actual match margin rather than fitting a scale to it: rules D1-D18 and worked examples are in [`../docs/plans/EPV-V4-CREDIT-RULES.md`](../docs/plans/EPV-V4-CREDIT-RULES.md); the ledger is `R/epv_net_points.R`.

Two things that trip people up on the published frame:

- **`epv_hitout` is identically zero.** Stoppage value lives in `epv_recv` now, and `epv` is exactly `epv_recv + epv_disp + epv_spoil`. A design carrying the total beside its parts is rank-deficient; a constant-zero column is a second, different defect that is easy to confuse with collinearity.
- **The published `epv*` columns are position- and opponent-adjusted, mean zero.** They do not sum to the match margin (2026: correlation 0.953, mean gap 10.3 points). The conservation identity holds on the raw ledger only. For a final score use `load_results()`.

`"v2"` and `"v3"` were removed on 2026-11-16 (review decision D2); git history keeps them, and `create_player_game_data()` refuses any engine but `"v4"`. v4 still uses v3's aerial contest model (`build_aerial_contests()`, `fit_contest_models()`, `score_contests()` in `R/epv_v3.R`) and the disposal model in `R/epv_difficulty.R`. Three constants are read by nothing but stay because they are in `.rating_defining_constants()` (removing them changes the published manifest): `EPV3_CHANNELS`, `EPV_CONT_LOSS_ALLOC`, `EPV_DIFFICULTY_SPLIT`. They were not removed in v18 (2026-11-27), so they go in a later rating vintage.

**Before touching anything EPV- or contest-related, read** [`../docs/reference/EPV-V3-CHANNELS.md`](../docs/reference/EPV-V3-CHANNELS.md) (formula by formula, what is in each channel) **and** [`../docs/reference/EPV-VALUE-ANATOMY.md`](../docs/reference/EPV-VALUE-ANATOMY.md) (where the value comes from, measured over 2.05M PBP rows). Read the anatomy doc before proposing any credit weight change: two live constants were refuted by it in one session despite converging evidence behind them, and both looked like noise reduction and were signal deletion. When a change improves a summary statistic, ask what events it removed before banking it. Game-to-game reliability and year-over-year repeatability can move in opposite directions; quote which one you mean (the second separates ability from noise). Full incident: `../docs/reference/claude-md-detail.md`.

- **The channel names are aliases and they lie.** Under v4 `epv_spoil` / `epr_spoil` hold the team-pool share (under v3 aerial contest value) and contain no spoil weight; `epv_hitout` / `epr_hitout` are zero (under v3 stoppage value). Same for `EPR_DECAY_SPOIL`, `EPR_PRIOR_GAMES_SPOIL`, `EPR_PRIOR_RATE_SPOIL` and the hitout twins. Renaming touches 18 R files and two released artifacts, so it needs its own rating vintage.
- **Two contest coefficients exist and both are valid.** At the EPV layer (value accrued in a match, to that match's margin) v2 reads -0.41 and v3 +0.27; at the EPR layer (historical rating, to margin) v2 reads +3.2 to +4.05 and v3 -0.02. They answer different questions; quote which layer you mean.
- **`player_game_data` is lineup-correct by construction** (22.79 players per team-match) and `epv_*_adj` is already TOG-scaled. Summing it per (match, team) needs no lineup filter and no `POSITION_AVG_TOG` weighting; adding either double-counts. Summing EPR ratings per team-round is the opposite: those exist for every listed player, so that path must go through `.build_team_ratings_df()`.

Design, gates and dead ends not to re-open: [`../docs/plans/EPV-V3-CHAIN-NATIVE.md`](../docs/plans/EPV-V3-CHAIN-NATIVE.md).

WPA is intentionally not folded into `torp_value`; it is a parallel metric. The old "WP gradient too steep in close/late" reason was measured false in 2026-07 (WP is flat there; [`../docs/reviews/FABLE-WP-EXPERIMENTS.md`](../docs/reviews/FABLE-WP-EXPERIMENTS.md) §7). The recalibration layer and temporal slope release gate shipped 2026-07-12 ([`../docs/plans/FABLE-RECAL-PLAN.md`](../docs/plans/FABLE-RECAL-PLAN.md): `get_wp_preds()` applies `wp_calibration`, `torpmodels::train_core_models()` gates every WP release on the calibrated temporal slope). WPA reinstatement now waits on that plan's §2 Step 6 bias re-measurement (its own cross-reference to "§5" is stale). History: `../docs/reference/claude-md-detail.md`.

## Data loaders

All `load_*()` functions default to fetching from GitHub Releases on `peteowen1/torpdata`. They auto-detect a local `torpdata/data/` sibling via `get_local_data_dir()` and prefer it when present (zero-network dev), with no freshness check. Full list: `?load_data`.

- `load_results()`, `load_fixtures()`, `load_player_stats()` and `load_teams()` fetch live from the AFL API (via `.load_with_cache()`), not from a torpdata release, despite older roxygen implying otherwise.
- `save_to_release()` (internal) handles uploads from `data-raw/01-data/` scripts, using `piggyback` with a 404 retry for concurrent-upload races. It also calls `.normalise_team_values()` before writing; outside that path you may see raw API names (Footscray, GWS) rather than full names (Western Bulldogs, GWS Giants). Use `AFL_TEAM_ALIASES` to translate.
- Caches: in-memory (`cache.R`) and disk (`~/.torp/cache`, `disk_cache.R`). Only `load_player_stats()`, `load_teams()` and `load_player_details()` expose `refresh = TRUE` to bypass them; most other loaders have no bypass argument.

## Validators

What actually guards a release: column schema enforcement (`column_schema.R`, every public dataset declares its expected columns), the `save_to_release()` guards (e.g. the `prev_rows_floor` row-count floor) plus the inline nrow / unique-key asserts in the data-raw scripts, and standalone checks in `data-raw/05-validation/`. When changing a column or release, update the schema declaration alongside the data so downstream consumers fail loud.

## Live model exports (inthegame-blog Worker)

Live EP/WP/xG models are trained in torpmodels (one script per artifact; see `../torpmodels/CLAUDE.md`) and exported as JSON; the Worker tree-walk is `inthegame-blog/worker/src/ep-model.js`. torp itself exports only the xG lookup grid (`scripts/live-model-export.R`).

## Positions: read the reference first

**Anything that groups, centres or adjusts by position: read [`../docs/reference/POSITIONS.md`](../docs/reference/POSITIONS.md) before writing code.** Getting this wrong has cost real MAE more than once.

- There are two real things: `lineup_position` (where he lined up this match, 21 slots) and the club's listing (what he is listed as, season-stable).
- **`position_group` means two different things depending on the frame.** In `torp_ratings` it is the season listing (7 levels, has `MIDFIELDER_FORWARD`); in `player_game_data` it is the per-match listing (6 levels, never has it). Count the levels to tell which you hold.
- **`pos_group` (stat ratings / psr) is not "playstyle"**, despite the comment in `player_skills_data.R`. It is the same AFL-registered position aggregated to a career modal, and it is 20% NA.
- Never trust a position variable name or a comment about positions. Trace to source.

## Gotchas

- **Every new exported function must be added to `_pkgdown.yml`'s `reference:` index.** `pkgdown::check_pkgdown()` runs in `test-package.yml` and fails the build otherwise (bit on 2026-07-21, #111, fixed by #112). Put this in the brief when asking a subagent to add exports.
- **Arrow + Git Bash R = segfault**: run R as `powershell.exe -Command 'Rscript "path/to/script.R"'`.
- **Weather imputation:** `add_weather_to_preds()` uses median imputation for missing weather; the `total_xpoints` GAM expects this neutral fallback, not NA.
- **Shot distance:** `add_shot_geometry_variables()` folds negative x onto the attacked end (`goal_x_near`; test in `test-clean-pbp-pipeline.R`), so the published `shots.parquet` distance is correct: to the goal line in front of the mouth, otherwise to the nearer post. inthegame-blog shows that distance as is (its client-side override was removed 2026-11-04, inthegame-blog#1129) and its fallback recompute uses the same definition, so changing the definition here changes what the site shows.
- **Off-season `run_daily_release()` returns `'none'`** by design, so the workflow can skip release/dispatch steps. Do not treat it as an error.
- **`load_*()` loaders default to the current season** (`seasons = get_afl_season()`); `seasons = TRUE` means all seasons (`AFL_MIN_SEASON:current`). But `torp_ratings.parquet` (`ratings-data`) is full-history, upserted into the existing release each run, so any stage that blends per-round data into the full table must pass `TRUE`, or historical rows silently fall back to a current-season snapshot (the #88 PSR/OSR/DSR "flat across history" bug: `run_ratings_pipeline.R` fed `calculate_torp()` a current-season-only PSR frame).
- `run_predictions_pipeline()` has no single test file; it is exercised by `test-prediction-state.R`, `test-post-hoc-guard.R`, `test-predictions-overwrite.R` and `test-team-rapm-match-feature.R`.

## GitHub Actions

Run `ls .github/workflows/` for the list (a table here drifted before). Two facts the files do not state:

- `daily-ratings-predictions.yml` (repository dispatch from torpdata, pre-game schedule, or manual) rebuilds the stat ratings then ratings and match predictions. The stat ratings were hand-built until 2026-10-28, which froze PSR from round 6 (#289). `train-stat-models.yml` is manual only.
- **The pre-game schedule on `daily-ratings-predictions.yml` is load-bearing; do not remove it.** Without it the only trigger is torpdata's `repository_dispatch`, which fires only after a data release, which happens only when there are new games, so the pipeline could never run between team-naming and first bounce and every round would be predicted on the previous round's lineup state, silently (nothing fails; predictions are just worse). This happened in 2026 rounds 19-21 before the schedule was added 2026-07-28; incident and MAE cost in `../docs/reference/claude-md-detail.md`. GitHub fires `schedule` only from the default branch, so the crons are inert on any other ref.

Two guards back it up: `.warn_missing_lineups()` reports at write time, and `data-raw/05-validation/check_prediction_lineups.R` answers on demand whether the upcoming round is safe, how long until first bounce, and whether a re-run would help (exit 1 = action needed). Both check lineup completeness, not mere presence: `players` is a count, so a partially published team sheet yields a small non-NA number that a presence-only check misses (`MIN_PLAUSIBLE_LINEUP`).
