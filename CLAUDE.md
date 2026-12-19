# CLAUDE.md — torp R package

Core AFL analytics package: EP/WP/xG models, TORP/EPR/PSR player ratings, match prediction, simulations, and the AFL data scraper. Loaded by inthegame-blog and the AFLW-adjacent daisychain.

See [`ARCHITECTURE.md`](ARCHITECTURE.md) for full pipeline and module details. For the verse-level overview and cross-repo workflows, see `../CLAUDE.md`.

## Code Organization

The package is large; run `ls R/*.R | wc -l` and `grep -c '^export' NAMESPACE`
for the current file and export counts. Deliberately not stated here — every
figure previously written into this file (141 exports/~65 files, then 158/77)
was stale within weeks; as of 2026-09-27 it's 170 exports across 94 R files,
and that too will drift.

What `ls R/` does not give you is which files belong together. Grouped by domain:

| Domain | Key files | Purpose |
|--------|-----------|---------|
| **Data loading** | `load_data.R`, `load_utils.R`, `load_engines.R`, `local_data.R` | `load_*()` family (load_pbp, load_results, load_torp_ratings, ...) — fetch from GitHub Releases or `get_local_data_dir()` |
| **Scraping** | `afl_api.R`, `scraper.R`, `injuries_scrape.R` | In-house AFL API (replaced fitzRoy), injury scraping — see [`AFL-API-REFERENCE.md`](AFL-API-REFERENCE.md) for the full endpoint/field dictionary |
| **EP / WP / xG** | `add_variables.R`, `wp_credit.R`, `xg.R` | `add_epv_vars()`, `add_wp_vars()`, `add_shot_vars()`: feature engineering and credit assignment |
| **TORP / EPR / PSR** | `player_ratings.R`, `player_skills.R`, `psr.R`, `player_credit.R` | Core rating composition. `TORP_EPR_WEIGHT = 0.5` blends EPV+PSV; WPA tracked separately |
| **Per-game ratings** | `player_game_ratings.R`, `player_skills_data.R`, `player_skills_profile.R` | `get_player_game_ratings()` returns EPV+WPA+PSV per game |
| **Match model** | `match_model.R`, `match_train.R`, `match_data_prep.R`, `team_elo.R`, `match_calibration.R` | 5-GAM + XGBoost sequential match prediction (`run_predictions_pipeline()`), blended at `MATCH_BLEND_WEIGHT = 1.0` (in `constants_match.R`), so the blend itself is the GAM side. The served margin is that GAM output with the fitted Pseudo-Huber orthogonal + H3 late-season residual head applied on top (`.apply_afl_huber_ortho_pipeline()` in `match_huber_ortho.R`, called from `build_prediction_state()` in `match_model.R`; falls back to the base GAM on cold start or error). Features: player-rating diffs (EPR/PSR/TORP) + `xelo_diff` (the xScore team rating, built by `.add_xelo_diff()` in `match_data_prep.R` and listed in the `base_cols` block of `match_train.R`; it replaced the sequential team-Elo `elo_diff` from `team_elo.R` on 2026-07-28, FABLE-MATCH-FEATURES-PLAN.md WS1b). Final margin passes through a post-hoc recalibration sidecar (`match_calibration.R`, mirrors `wp_calibration`) before serving; identity fallback when the sidecar is absent. Rolling week-by-week OOS eval (not a fixed `HOLDOUT_SEASON`) lives in `torpmodels/data-raw/04-match-model/train_match_models.R` / `experiments/rolling_lib.R`. |
| **Simulation** | `simulate.R`, `simulate_match.R`, `season_sim.R`, `finals_sim.R`, `ladder.R` | Monte Carlo ladder and finals |
| **Opponent adj** | `opponent_adjustment.R`, `epv_opponent_adjustment.R` | EPV opponent strength adjustment in daily pipeline |
| **Validation** | `column_schema.R`, `injuries_validation.R` | Column schema enforcement; injury-return accuracy checks. Release guards live in `save_to_release()` (`load_data.R`) |
| **Caching** | `cache.R`, `disk_cache.R` | In-memory + disk caches for loaded data and models |
| **Constants** | `constants_afl.R`, `constants_data.R`, `constants_match.R`, `constants_ratings.R`, `constants_sim.R` | All tunables live here — no magic numbers in functions |
| **Plotting** | `plot_*.R` | ggplot2 visualizations (game, player, team, shots, simulation) |
| **Profiles** | `player_profile.R`, `team_profile.R`, `player_skills_profile.R` | S3 print methods for `torp_*` objects |
| **Format** | `format_blog.R` | Blog parquet shapes consumed by torpdata `build_blog_data.R` |
| **Logging** | `logging.R` | `setup_torp_logging()` debug switch + `log_prediction_event()`; silent unless `console_output = TRUE` |
| **Team RAPM/SPM** | `team_rapm.R`, `team_rapm_asof.R`, `team_rapm_asof_cache.R`, `team_rapm_match_feature.R`, `team_spm.R`, `matchup_table.R`, `constants_team_rapm.R` | Team-level ridge-regularised APM (`build_team_rapm_net()`) shrunk toward an SPM prior (`fit_team_spm()` / `shrink_team_rapm()`); `matchup_table.R` builds the per-match feature table consumed by the match model |
| **AFLW** | `aflw_elo.R`, `aflw_match_model.R`, `aflw_psr.R`, `aflw_season_snapshots.R`, `constants_aflw.R` | Separate AFLW Elo + PSR + match-win-prob pipeline (`fit_aflw_match_model()` / `predict_aflw_win_prob()`), independent constants. `aflw-season-stats-weekly.yml` only takes a weekly dated snapshot of AFLW cumulative season stats (statspro), for differencing into per-round figures; AFLW Elo/PSR (`data-raw/06-stat-ratings/aflw_run_pipeline.R`) have no scheduled workflow; the match model (`aflw_match_model.R`) is experimental and NOT wired into any workflow (no production caller as of 2026-10) |

## Key Constants

All rating-blend weights and decay parameters (`TORP_EPR_WEIGHT`, `EPR_DECAY_RECV`, `EPR_DECAY_DISP`, `EPR_DECAY_SPOIL`, `EPR_DECAY_HITOUT`, `EPR_PRIOR_GAMES_RECV`, `EPV_WEIGHT_DECAY_DAYS`) live in `R/constants_ratings.R` — see the source for current values.

### EPV v4 (Net Points) is the published engine since 2026-09-07

**`EPV_ENGINE` and `RATING_VINTAGE` are two different things and they do NOT move
together.** `EPV_ENGINE` names the METHOD and is `"v4"`. `RATING_VINTAGE` names the
PUBLISHED BATCH: check `R/constants_ratings.R` for the current value (it advances
often, so no value is written here), it advances every time the numbers change, whether or
not the method did. Reading the pair as one version cost a wrong explanation once, so
quote which one you mean. What must stay aligned is `RATING_VINTAGE` against the
manifest's canonical vintage: `check_vintage_alignment(strict = TRUE)` aborts every
nightly run when they differ, which is why a promotion is applied to the manifest
BEFORE the new `RATING_VINTAGE` reaches `main`.

v4 allocates the actual match margin rather than fitting a scale to it — see
[`../docs/plans/EPV-V4-CREDIT-RULES.md`](../docs/plans/EPV-V4-CREDIT-RULES.md) for the
rules D1-D18 and worked examples, and `R/epv_net_points.R` for the ledger.

Two things that trip people up on the published frame:

- **`epv_hitout` is identically zero.** Stoppage value lives in `epv_recv` now, and
  `epv` is exactly `epv_recv + epv_disp + epv_spoil`. A design carrying the total
  beside its parts is rank-deficient, and a constant-zero column is a second,
  different defect that is easy to confuse with collinearity.
- **The published `epv*` columns are position- and opponent-adjusted, mean zero.**
  They do NOT sum to the match margin (2026: correlation 0.953, mean gap 10.3
  points). The conservation identity holds on the raw ledger only. For a final
  score use `load_results()`.

**`"v2"` and `"v3"` were removed on 2026-11-16** (review decision D2); git
history keeps them. `create_player_game_data()` refuses any engine but `"v4"`.
v4 still uses v3's aerial contest model (`build_aerial_contests()`,
`fit_contest_models()`, `score_contests()` in `R/epv_v3.R`) and the disposal
model in `R/epv_difficulty.R`, which is why the v3 material below still matters.
Three constants are now read by nothing but stay because they are in
`.rating_defining_constants()` (removing them would change the published
manifest): `EPV3_CHANNELS`, `EPV_CONT_LOSS_ALLOC`, `EPV_DIFFICULTY_SPLIT`. They were not removed in v18 (2026-11-27), so they go
in a later rating vintage.

**Before touching anything EPV- or contest-related, read
[`../docs/reference/EPV-V3-CHANNELS.md`](../docs/reference/EPV-V3-CHANNELS.md)**
(formula by formula, what is in each channel) **and
[`../docs/reference/EPV-VALUE-ANATOMY.md`](../docs/reference/EPV-VALUE-ANATOMY.md)**
(where the value actually comes from, measured over 2.05M PBP rows).

**Read the anatomy doc before proposing any credit weight change.** Two live
constants were refuted by it in one session despite converging evidence behind
them beforehand — both looked like noise reduction and were signal deletion.
The general shape: **when a change improves a summary statistic, ask what events
it removed before banking it.** Also note game-to-game reliability and
year-over-year repeatability can move in *opposite* directions — quote which one
you mean; the second is the one that separates ability from noise. Full
incident (which two constants, the numbers): `../docs/reference/claude-md-detail.md`.

- **The channel names are ALIASES and they lie.** Under v4 `epv_spoil` /
  `epr_spoil` hold the team-pool share (under v3 they held aerial contest
  value) and contain no spoil weight; `epv_hitout` / `epr_hitout` are zero
  (under v3 they held stoppage value). Same for `EPR_DECAY_SPOIL`,
  `EPR_PRIOR_GAMES_SPOIL`, `EPR_PRIOR_RATE_SPOIL` and their hitout twins.
  Renaming touches 18 R files and two released artifacts, so it needs its own
  rating vintage.
- **Two different contest coefficients exist and both are valid.** At the EPV
  layer (value accrued *in* a match → that match's margin) v2 reads −0.41 and v3
  +0.27; at the EPR layer (historical rating → margin) v2 reads +3.2 to +4.05 and
  v3 −0.02. They answer different questions. Quote which layer you mean.
- **`player_game_data` is lineup-correct by construction** (22.79 players per
  team-match) and `epv_*_adj` is already TOG-scaled. Summing it per (match, team)
  needs no lineup filter and no `POSITION_AVG_TOG` weighting — adding either
  double-counts. Summing EPR *ratings* per team-round is the opposite: those exist
  for every listed player, so that path must go through
  `.build_team_ratings_df()`.

Design, gates and the dead ends not to re-open:
[`../docs/plans/EPV-V3-CHAIN-NATIVE.md`](../docs/plans/EPV-V3-CHAIN-NATIVE.md).

WPA is intentionally **not** folded into `torp_value` — surfaced as a parallel
metric. The original "WP gradient too steep in close/late" rationale was
measured **false** in 2026-07 (WP is actually *flat* there —
[`../docs/reviews/FABLE-WP-EXPERIMENTS.md`](../docs/reviews/FABLE-WP-EXPERIMENTS.md)
§7). The recalibration layer + temporal slope release gate that were gating
reinstatement shipped 2026-07-12
([`../docs/plans/FABLE-RECAL-PLAN.md`](../docs/plans/FABLE-RECAL-PLAN.md) —
`get_wp_preds()` applies `wp_calibration`, `torpmodels::train_core_models()`
gates every WP release on the calibrated temporal slope). WPA reinstatement is
now pending that plan's §2 Step 6 bias re-measurement (its own cross-reference
to "§5" for this protocol is stale — Step 6 is where it lives), not a separate
design decision. Full history: `../docs/reference/claude-md-detail.md`.

## Data Loaders

All `load_*()` functions default to fetching from GitHub Releases on `peteowen1/torpdata`. They auto-detect a local `torpdata/data/` sibling via `get_local_data_dir()` and prefer it when available (zero-network dev).

Common loaders (see `?load_data` for the full list):

| Function | Release tag | Returns |
|----------|-------------|---------|
| `load_pbp()` | `pbp-data` | Play-by-play |
| `load_chains()` | `chains-data` | Possession chains |
| `load_results()` | API (not a release)* | Match results |
| `load_fixtures()` | API (not a release)* | Upcoming fixtures |
| `load_torp_ratings()` | `ratings-data` | Player ratings |
| `load_team_ratings()` | `team_ratings-data` | Team ratings |
| `load_predictions()` | `predictions` | Match predictions |
| `load_player_game_ratings()` | `player_game_ratings-data` | Per-game EPV/WPA/PSV |
| `load_player_skills()` | `player_skills-data` | Per-stat skill ratings |
| `load_player_stats()` | API (not a release)* | Box-score stats |
| `load_weather()` | `weather-data` | Historical weather features |

\* `load_results()`, `load_fixtures()`, `load_player_stats()`, and `load_teams()` fetch live from the AFL API (via `.load_with_cache()`), not from a torpdata release — despite their roxygen historically implying otherwise.

`save_to_release()` (internal) handles uploads from `data-raw/01-data/` scripts; uses `piggyback` with a 404 retry for concurrent-upload races.

## data-raw/ Pipeline

```
01-data/        # Scraping + daily release (daily_release.R is the GHA entry point — calls run_daily_release())
02-models/      # match-prediction builders (build_match_predictions*.R, push_predictions_to_r2.R) —
                #   EP/WP/shot training lives in torpmodels/data-raw/train_models.R, not here
03-ratings/     # TORP/EPR/PSR computation
04-analysis/    # Ad-hoc analysis
05-validation/  # Cross-release sanity checks
06-stat-ratings/ # Per-stat Bayesian rating training (PSR)
07-stat-models/ # wt_av_modelling.R — canonical trainer for the per-stat GAMs (stat-models release tag)
08-trade-value/ # Draft-pick and trade valuation and grading scripts (numbered 01_ onward, shared constants in trade_constants.R)
09-stat-preds/  # Next-game player stat model (feature table, GAM/XGB fits, blend, backtest; numbered 01_ to 12_)
stat-models/    # Local cache of the trained per-stat .rds files (one per stat) + README, the per-stat GAMs are released via torpmodels' stat-models tag, not committed here
```

`rebuild_everything.R` re-runs the full data-raw pipeline end-to-end.

## Validators

What actually guards a release:
- Column schema enforcement (`column_schema.R`) — every public dataset declares its expected columns
- `save_to_release()` guards (`load_data.R`, e.g. the `prev_rows_floor` row-count floor), plus the inline nrow / unique-key asserts in the data-raw scripts before they call it
- `data-raw/05-validation/` — standalone check scripts (prediction CSVs, lineups, ratings-build fidelity, WP model)

When changing a column or release, update the schema declaration alongside the data so downstream consumers fail loud.

## Caching

Two layers:
- **In-memory** (`cache.R`): Loaded data + models kept in a package-level env. Inspect with `get_cache_info()` / `get_model_cache_info()`.
- **Disk** (`disk_cache.R`): Persistent cache at `~/.torp/cache`. Use `get_disk_cache_info()` / `get_disk_cache_size()`. Survives session restarts.

Pass `refresh = TRUE` to bypass caches and re-fetch — only `load_player_stats()`, `load_teams()`, and `load_player_details()` currently expose it; most other loaders have no cache-bypass argument.

## Live Model Exports (for inthegame-blog Worker)

Live EP/WP/xG models are trained in **torpmodels** — one script per artifact: `data-raw/01-ep-model/train_ep_model_live_v2.R` (EP), `data-raw/05-live-wp-model/train_live_wp_chain_v4.R` and `train_live_wp_model.R` (WP) — and exported as JSON. Worker tree-walk lives in `inthegame-blog/worker/src/ep-model.js`. torp itself does not export these — `torp/scripts/live-model-export.R` only handles xG lookup grid generation.

## Positions — read the reference first

**Anything that groups, centres or adjusts by position: read
[`../docs/reference/POSITIONS.md`](../docs/reference/POSITIONS.md) BEFORE writing code.**

The short version, because getting this wrong has cost real MAE more than once:

- There are two real things — `lineup_position` (where he lined up this match, 21 slots) and
  the club's listing (what he's listed as, season-stable).
- **`position_group` means two different things depending on the frame.** In `torp_ratings`
  it is the season listing (7 levels, has `MIDFIELDER_FORWARD`). In `player_game_data` it is
  the per-match listing (6 levels, never has it). Same name, different source. **Count the
  levels to tell which one you're holding.**
- **`pos_group` (stat ratings / psr) is NOT "playstyle"**, despite the comment in
  `player_skills_data.R` saying so. It is the same AFL-registered position, aggregated to a
  career modal, and it is 20% NA.
- Never trust a position variable name or a comment about positions. Trace to source.

## Gotchas

- **Every new exported function MUST be added to `_pkgdown.yml`'s `reference:` index** — `pkgdown::check_pkgdown()` runs in `test-package.yml` (not `pkgdown.yml`, which just deploys) and fails the build otherwise (bit on 2026-07-21: #111, fixed by PR #112).
- **EP must be trained before WP** — WP uses EP predictions as features. Same for live variants.
- **Arrow + Git Bash R = segfault**: run R as `powershell.exe -Command 'Rscript "path/to/script.R"'` (global `~/.claude/CLAUDE.md`, Windows Gotchas).
- **Weather imputation** — `add_weather_to_preds()` uses median imputation for missing weather; the `total_xpoints` GAM expects this neutral fallback rather than NA.
- **Shot distance (fixed)** — `add_shot_geometry_variables()` folds negative x onto the attacked end (`goal_x_near`; test in `test-clean-pbp-pipeline.R`), so the published `shots.parquet` distance is correct: to the goal line in front of the mouth, otherwise to the nearer post. inthegame-blog now shows that published distance as is (its client-side override was removed 2026-11-04, inthegame-blog#1129) and its fallback recompute uses the same definition, so changing the definition here changes what the site shows.
- **Team name canonicalisation** — `save_to_release()` calls `.normalise_team_values()` before write; outside that path you may see raw API names (Footscray, GWS) vs full names (Western Bulldogs, GWS Giants). Use `AFL_TEAM_ALIASES` to translate.
- **Off-season `run_daily_release()` returns `'none'`** — by design, so the GHA workflow can skip release/dispatch steps (`release_done <- result != 'none'`). Don't treat `'none'` as an error.
- **`load_*()` loaders default to the *current* season** — `load_player_stat_ratings()`, `load_player_stats()`, etc. default `seasons = get_afl_season()`, and `seasons = TRUE` means *all* seasons (`AFL_MIN_SEASON:current`). But `torp_ratings.parquet` (`ratings-data`) is **full-history** — it's upserted into the existing release each run. So any pipeline stage that blends per-round data into the full table must pass `TRUE`, or historical rows silently fall back to a current-season snapshot. This was the #88 PSR/OSR/DSR "flat across history" bug: `run_ratings_pipeline.R` fed `calculate_torp()` a current-season-only PSR frame.

## Tests

- `match_model.R`'s `run_predictions_pipeline()` has no single dedicated test
  file, but is exercised by `test-prediction-state.R`, `test-post-hoc-guard.R`,
  `test-predictions-overwrite.R`, and `test-team-rapm-match-feature.R`

## GitHub Actions (this repo)

| Workflow | Trigger | Purpose |
|----------|---------|---------|
| `daily-ratings-predictions.yml` | Repository dispatch (from torpdata), **pre-game schedule**, or manual | Rebuild the stat ratings (`data-raw/06-stat-ratings/` 01, 03, 04; current season uploaded, all seasons when `seasons = TRUE`), then compute ratings + match predictions, upload to `player_stat_ratings-data` / `ratings-data` / `predictions`. The stat ratings were hand-built until 2026-10-28 and froze PSR from round 6 (#289) |
| `aflw-season-stats-weekly.yml` | Scheduled, weekly | Weekly dated snapshot of AFLW cumulative season stats (statspro), for differencing into per-round figures. Does NOT refresh AFLW Elo/PSR (`data-raw/06-stat-ratings/aflw_run_pipeline.R`), which has no scheduled workflow |
| `publish-xrapm-snapshots.yml` | Scheduled or manual | Publishes team RAPM/SPM snapshots |
| `train-stat-models.yml` | Manual only | Retrains the per-stat GAMs (`wt_av_modelling.R`) and publishes to torpmodels `stat-models` |
| `test-package.yml` | Push/PR | R CMD check + coverage |
| `pkgdown.yml` | Push to main | Deploy docs to GitHub Pages |

(run `ls .github/workflows/` for the current list — this table has drifted before)

**The pre-game schedule on `daily-ratings-predictions.yml` is load-bearing — do not remove it.**
Without it, the only trigger is torpdata's `repository_dispatch`, which fires only after a data
release, which happens only when there are new games — so the pipeline could never run in the
window between team-naming and first bounce, and every round would be predicted on the previous
round's lineup state, silently (nothing fails; the predictions are just worse). This happened for
real in 2026 (rounds 19-21) before the schedule was added 2026-07-28 — see
`../docs/reference/claude-md-detail.md` for the incident and the MAE cost. Note GitHub only fires
`schedule` from the **default branch**, so the crons are inert on any other ref.

Two guards back it up: `.warn_missing_lineups()` reports at write time, and
`data-raw/05-validation/check_prediction_lineups.R` answers on demand whether the upcoming round
is safe, how long until first bounce, and whether a re-run would help (exit 1 = action needed).
Both check lineup **completeness**, not mere presence — `players` is a *count*, so a partially
published team sheet yields a small non-`NA` number that a presence-only check misses
(`MIN_PLAUSIBLE_LINEUP`).
