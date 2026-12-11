# data-raw/

This folder contains scripts for generating package data, training models, and computing player ratings. The numbered folders indicate the general workflow order.

## Folder Structure

```
data-raw/
├── 01-data/        # Data collection & preparation
├── 02-models/      # Match-prediction builders (EP/WP/shot training lives in torpmodels)
├── 03-ratings/     # Player rating systems
├── 04-analysis/    # Analysis & simulation
├── 05-validation/  # Model validation & comparison
├── 06-stat-ratings/ # Per-stat Bayesian rating training
├── 07-stat-models/ # Per-stat GAM trainer (wt_av_modelling.R)
├── 08-trade-value/ # Draft-pick and trade valuation and grading
├── 09-stat-preds/  # Next-game player stat model
├── outputs/        # Generated data files (gitignored)
├── stat-models/    # Pre-trained GAM models
└── utils/          # Helper scripts
```

## Workflow

### 1. Data Collection (`01-data/`)

| Script | Purpose |
|--------|---------|
| `get_stadium_data.R` | Scrape and process AFL stadium information |
| `update_fixture_table.R` | Update fixture data from fitzRoy |

### 2. Match Predictions (`02-models/`)

EP/WP/shot model training lives in torpmodels, not here.

| Script | Purpose |
|--------|---------|
| `build_match_predictions.R` | Build GAM-based match predictions |
| `build_match_predictions_xgb.R` | Build XGBoost match predictions |

### 3. Player Ratings (`03-ratings/`)

| Script | Purpose |
|--------|---------|
| `bayes_rapm.R` | Bayesian Regularized Adjusted Plus-Minus |
| `build_player_ratings.R` | Calculate TORP player ratings |

### 4. Analysis (`04-analysis/`)

| Script | Purpose |
|--------|---------|
| `rankings.R` | Team and player rankings |
| `simming_seasons.R` | Season simulation scripts |

### 5. Validation (`05-validation/`)

| Script | Purpose |
|--------|---------|
| `validate_wp_model.R` | Validate win probability model |
| `compare_model_performance.R` | Compare model performance metrics |

### 7. Stat Models (`07-stat-models/`)

| Script | Purpose |
|--------|---------|
| `wt_av_modelling.R` | Trains + publishes the ~50 per-stat GAMs (`stat-models` release tag) — weighted-average features, temporal-holdout CV metric, provenance-stamped via `stamp_model_meta()`/`publish_stat_models()` |

## Running Scripts

Use `rebuild_everything.R` for a full end-to-end rebuild. It supports CLI flags to run specific phases:

```bash
# Full rebuild
powershell.exe -Command 'Rscript "torp/data-raw/rebuild_everything.R"'

# Specific season range
Rscript rebuild_everything.R 2024 2026

# Only retrain models
Rscript rebuild_everything.R --models-only

# Skip API scraping and simulation
Rscript rebuild_everything.R --skip-api --skip-sim
```

Most scripts assume:

1. The torp package is loaded via `devtools::load_all()`
2. Required data is available from torpdata releases
3. Previous steps in the workflow have been completed

## Output Files

Large generated files are stored in `outputs/` and gitignored:

- `bayes_od_rapm_*.rds` - RAPM model outputs (RDS format required for R model objects that cannot be serialized to Parquet)
- `stadium_data.parquet` - Stadium information
- `stat_pred_df.parquet` - Statistical prediction data

**Note on file formats:**
- **Parquet** (`.parquet`): Used for all data frames and tabular data. This is the primary data format for the package, providing better compression and cross-language compatibility (Python, etc.).
- **RDS** (`.rds`): Used only for R-specific model objects (GAM, brms, glmnet) that cannot be serialized to Parquet format. These are stored in `stat-models/` and `outputs/`.

## Archive

One-off analysis and debug scripts were deleted on 2026-11-17 (torpverse review W11). They are kept at the git tag `archive-2026-11`: read one with `git show archive-2026-11:<path>`, restore one with `git checkout archive-2026-11 -- <path>`. Comments in `R/` that cite a script not in this folder (for example `epv3_calibrate_4ch.R`) mean the copy at that tag.

## Notes

- Scripts use snake_case naming convention
- Pre-trained GAM models are in `stat-models/` (70+ models)
- Shiny deployment config is in `rsconnect/`
