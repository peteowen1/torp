# CLAUDE.md: torp R package

Core AFL analytics package (EP/WP/xG, TORP/EPR/PSR ratings, match predictions, sims, AFL scraper). Loaded by `inthegame-blog` and `daisychain`. Detail: [`ARCHITECTURE.md`](ARCHITECTURE.md), [`AFL-API-REFERENCE.md`](AFL-API-REFERENCE.md), `../CLAUDE.md`, and `../docs/reference/claude-md-detail.md`.

## Core invariants & oddities

- **Constants:** All tunables live in `R/constants_*.R` (never hard-code magic numbers). Match model runs `MATCH_BLEND_WEIGHT = 1.0` (GAM + Pseudo-Huber ortho residual + recalibration sidecar); EP/WP/shot training lives in `torpmodels/data-raw/train_models.R`.
- **`EPV_ENGINE` (`"v4"`) != `RATING_VINTAGE`:** `EPV_ENGINE` is the method; `RATING_VINTAGE` (`R/constants_ratings.R`) names the published batch and must match the manifest before `main` (`check_vintage_alignment(strict = TRUE)` aborts nightly runs on mismatch). Rules: [`../docs/plans/EPV-V4-CREDIT-RULES.md`](../docs/plans/EPV-V4-CREDIT-RULES.md).
- **Published EPV frame traps:**
  - `epv_hitout` is identically zero (`epv = epv_recv + epv_disp + epv_spoil`); channel names are legacy aliases (`epv_spoil` holds team-pool share, no spoil weight).
  - Published `epv*` columns are position/opponent-adjusted (mean zero) and do not sum to match margin (conservation holds on raw ledger only; use `load_results()` for final scores).
  - **Before touching EPV/contests, read** [`../docs/reference/EPV-V3-CHANNELS.md`](../docs/reference/EPV-V3-CHANNELS.md) and [`../docs/reference/EPV-VALUE-ANATOMY.md`](../docs/reference/EPV-VALUE-ANATOMY.md).
  - WPA is intentionally parallel to `torp_value` (recalibration gate shipped 2026-07-12; pending [`../docs/plans/FABLE-RECAL-PLAN.md`](../docs/plans/FABLE-RECAL-PLAN.md) §2 Step 6).

## Positions: read [`../docs/reference/POSITIONS.md`](../docs/reference/POSITIONS.md) first

- Never trust a position column name or comment; trace to source.
- `position_group` has **7 levels** in `torp_ratings` (season listing, includes `MIDFIELDER_FORWARD`) vs **6 levels** in `player_game_data` (per-match listing). `pos_group` (stat ratings/PSR) is career modal AFL-registered position (~20% NA), NOT playstyle.

## Data loaders, workflows & gotchas

- **Every new exported function MUST be added to `_pkgdown.yml`'s `reference:` index** (`pkgdown::check_pkgdown()` fails `test-package.yml` otherwise).
- **Arrow + Git Bash R segfaults:** run R via `powershell.exe -Command 'Rscript "path/to/script.R"'`.
- **`load_*()` defaults to current season** (`seasons = get_afl_season()`); pass `seasons = TRUE` for full-history upserts into `torp_ratings.parquet` (or historical rows silently revert to a current-season snapshot). Local `torpdata/data/` overrides releases with no freshness check.
- **Schema guards:** update `column_schema.R` alongside any column/release change.
- **Pre-game schedule on `daily-ratings-predictions.yml` is load-bearing — never remove it** (without it, rounds predict on stale previous-round lineups between team-naming and first bounce; incident & extra details in `../docs/reference/claude-md-detail.md`).
