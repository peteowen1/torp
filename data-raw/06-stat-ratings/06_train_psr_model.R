# 06_train_psr_model.R
# ====================
# Train PSR model:
#   - Margin (PSR) model: strictly antisymmetric `home - away` stat rating
#     differences (48 features, standardized by symmetric pooled single-team
#     training SD, intercept = HGA). Halves parameter count vs 96 separate
#     home/away features, guarantees exact Home<->Away antisymmetry
#     (`margin(H, A) - HGA == -(margin(A, H) - HGA)`), avoids inflating
#     between-season correlated stats (where diff_sd << team_sd), and maps
#     1-to-1 onto `inst/extdata/psr_coefficients.csv` (`beta`, `sd = team_sd`).
#   - OSR model: home_score ~ home_ratings + away_ratings (excl. defensive stats)
#   - DSR model: stacked symmetric opp_score ~ sign-constrained own_def + opp_all
#
# Player attribution:
#   PSR = Σ β_margin × rating/team_sd
#   OSR = Σ β_own_off × rating/sd  (your ratings → your team scores more)
#   DSR = -Σ β_opp_def × rating/sd (your ratings → opponent scores less)
#
# Train: 2021-2024, Test: 2025 (the default; see the cutoff setting below)
#
# Training cutoff (added 2026-10-25 for the honest backfill,
# torpverse/docs/plans/HONEST-BACKFILL-2021-2025.md). Two environment variables:
#   PSR_TRAIN_THROUGH  last season in training (default 2024 = today's split,
#                      season < 2025). Test season(s) are everything after it.
#   PSR_OUT_DIR        where to write the three coefficient CSVs and
#                      psr_model.rds. Default unset = today's behaviour
#                      (data-raw/cache-stat-ratings/ AND inst/extdata/, which
#                      is what production reads). When set, ONLY this folder is
#                      written, so a historical refit can never replace the
#                      shipped coefficients.
# With PSR_TRAIN_THROUGH unset, every number this script produces is unchanged.
# When it is set, three more things move with the cutoff so nothing after it
# leaks in: the weight anchor (31 Dec of the cutoff season, as 2024-12-31 is
# today), the position means used to impute missing ratings (training seasons
# only), and -- when fewer than 3 training seasons exist, which cv.glmnet's
# 3-fold minimum cannot season-block -- the CV folds become 5 chronological
# blocks of matches instead of one fold per season.

# Setup ----
# Skip the reload when torp is already loaded, so a caller can seed caches
# (e.g. local fixtures/lineups) before sourcing this script.
if (!"torp" %in% loadedNamespaces()) devtools::load_all()
library(glmnet)
library(data.table)

cache_dir <- file.path("data-raw", "cache-stat-ratings")

psr_cutoff_env <- Sys.getenv("PSR_TRAIN_THROUGH", unset = "")
psr_cutoff_set <- nzchar(psr_cutoff_env)
psr_train_through <- if (psr_cutoff_set) as.integer(psr_cutoff_env) else 2024L
if (is.na(psr_train_through)) stop("PSR_TRAIN_THROUGH must be a season, e.g. 2023")
psr_out_dir <- Sys.getenv("PSR_OUT_DIR", unset = "")
if (psr_cutoff_set && !nzchar(psr_out_dir)) {
  stop("PSR_TRAIN_THROUGH is set but PSR_OUT_DIR is not: a historical refit would overwrite ",
       "inst/extdata/*_coefficients.csv, which production reads. Set PSR_OUT_DIR.")
}
if (nzchar(psr_out_dir)) dir.create(psr_out_dir, recursive = TRUE, showWarnings = FALSE)
message(sprintf("PSR training through %d (%s); output: %s", psr_train_through,
                if (psr_cutoff_set) "PSR_TRAIN_THROUGH" else "default",
                if (nzchar(psr_out_dir)) psr_out_dir else "cache-stat-ratings + inst/extdata (production)"))

rmse <- function(a, p) sqrt(mean((a - p)^2))
mae <- function(a, p) mean(abs(a - p))
r2 <- function(a, p) 1 - sum((a - p)^2) / sum((a - mean(a))^2)

# 1. Load & prep data ----
cli::cli_h1("Loading data")

stat_ratings <- as.data.table(load_player_stat_ratings(TRUE))
teams <- as.data.table(load_teams(TRUE))
fixtures <- as.data.table(load_fixtures(all = TRUE))

fixtures_margin <- fixtures[
  !is.na(home_score) & !is.na(away_score),
  .(match_id,
    season = as.integer(season),
    round = as.integer(round_number),
    home_score = as.numeric(home_score),
    away_score = as.numeric(away_score),
    home_margin = home_score - away_score,
    match_date = as.Date(substr(utc_start_time, 1, 10)))
]

teams <- teams[is.na(lineup_position) | (lineup_position != "EMERG" & lineup_position != "SUB")]
teams[, round := as.integer(round_number)]
teams[, player_id := as.character(player_id)]
teams[, season := as.integer(season)]
stat_ratings[, player_id := as.character(player_id)]
stat_ratings[, season := as.integer(season)]
stat_ratings[, round := as.integer(round)]

stat_defs <- stat_rating_definitions()
exclude_stats <- c("cond_tog", "squad_selection", "dream_team_points", "rating_points",
                    "centre_bounce_attendances", "ruck_contests", "kickins",  # role/selection, not skill
                    "bounces")  # non-causal: correlated with transition/losing teams, overfits as large negative coef
all_rating_names <- setdiff(stat_defs$stat_name, exclude_stats)

# Prefer _adj_rating (opponent-adjusted) when available, fall back to _rating
adj_rating_cols <- intersect(paste0(all_rating_names, "_adj_rating"), names(stat_ratings))
raw_rating_cols <- intersect(paste0(all_rating_names, "_rating"), names(stat_ratings))

if (length(adj_rating_cols) >= length(raw_rating_cols) * 0.8) {
  # Use adjusted ratings — copy _adj_rating into _rating columns for
  # downstream compatibility (glmnet coef names, PSR coefficient export)
  for (i in seq_along(adj_rating_cols)) {
    raw_col <- sub("_adj_rating$", "_rating", adj_rating_cols[i])
    if (raw_col %in% names(stat_ratings)) {
      stat_ratings[, (raw_col) := get(adj_rating_cols[i])]
    }
  }
  cli::cli_inform("Using opponent-adjusted stat ratings ({length(adj_rating_cols)} stats, copied into _rating columns)")
}
rating_cols <- intersect(paste0(all_rating_names, "_rating"), names(stat_ratings))
cli::cli_inform("{length(rating_cols)} stat rating columns for PSR training")

ratings_join <- stat_ratings[, c("player_id", "season", "round", "pos_group", rating_cols), with = FALSE]
merged <- merge(teams, ratings_join, by = c("player_id", "season", "round"), all.x = TRUE)

# Impute missing stat ratings using strictly training-season means (no future leakage).
impute_src <- merged[season <= psr_train_through]
pos_means <- impute_src[!is.na(pos_group), lapply(.SD, mean, na.rm = TRUE),
                        by = pos_group, .SDcols = rating_cols]
global_means <- impute_src[, lapply(.SD, mean, na.rm = TRUE), .SDcols = rating_cols]
for (sc in rating_cols) {
  na_idx <- which(is.na(merged[[sc]]))
  if (length(na_idx) > 0) {
    for (pg in unique(pos_means$pos_group)) {
      pg_idx <- na_idx[merged$pos_group[na_idx] == pg & !is.na(merged$pos_group[na_idx])]
      if (length(pg_idx) > 0) merged[pg_idx, (sc) := pos_means[pos_group == pg, get(sc)]]
    }
    still_na <- which(is.na(merged[[sc]]))
    if (length(still_na) > 0) merged[still_na, (sc) := global_means[[sc]]]
  }
}

# Aggregate to team level
merged[, .total_rating := rowSums(.SD, na.rm = TRUE), .SDcols = rating_cols]
team_ratings <- merged[order(-.total_rating)][
  , head(.SD, 22), by = .(match_id, team_id)
][, {
  out <- list(n_players = .N)
  for (sc in rating_cols) out[[sc]] <- sum(get(sc), na.rm = TRUE)
  out
}, by = .(match_id, team_id, season, round)]

team_ratings <- merge(team_ratings,
  fixtures[, .(match_id, home_team_id, away_team_id)],
  by = "match_id", all.x = TRUE)
team_ratings[, team_type := fifelse(team_id == home_team_id, "home", "away")]

# 2. Build separate home/away feature matrix ----
cli::cli_h1("Building separate home/away feature matrix")

home <- team_ratings[team_type == "home"]
away <- team_ratings[team_type == "away"]

home_cols <- paste0("home_", rating_cols)
away_cols <- paste0("away_", rating_cols)

setnames(home, rating_cols, home_cols)
setnames(away, rating_cols, away_cols)

match_df <- merge(
  home[, c("match_id", "season", "round", home_cols), with = FALSE],
  away[, c("match_id", away_cols), with = FALSE],
  by = "match_id"
)

match_df <- merge(match_df,
  fixtures_margin[, .(match_id, home_score, away_score, home_margin, match_date)],
  by = "match_id")

cli::cli_inform("Match rows: {nrow(match_df)}, Features: {length(home_cols) + length(away_cols)} (52 home + 52 away)")

# Weights
anchor_date <- as.Date(sprintf("%d-12-31", psr_train_through))
match_df[, weightz := exp(as.numeric(-(anchor_date - match_date)) / MATCH_WEIGHT_DECAY_DAYS)]
match_df[, weightz := weightz / mean(weightz, na.rm = TRUE)]

# Train/test split
train_idx <- which(match_df$season <= psr_train_through)
test_idx <- which(match_df$season > psr_train_through)

# Standardize by training SD (home/away matrix for OSR & DSR)
all_feat_cols <- c(home_cols, away_cols)
X_raw <- as.matrix(match_df[, all_feat_cols, with = FALSE])
train_sds <- apply(X_raw[train_idx, , drop = FALSE], 2, sd)
train_sds[train_sds == 0] <- 1
X <- sweep(X_raw, 2, train_sds, "/")

X_train <- X[train_idx, , drop = FALSE]
X_test <- X[test_idx, , drop = FALSE]

# Antisymmetric margin feature matrix: (home - away) / pooled_team_sd
# Uses symmetric pooled single-team SD across home & away training rows so
# swapping home<->away leaves team_sds identical and negates X_margin exactly,
# without inflating stats with high home-away correlation (diff_sd << team_sd).
H_raw <- as.matrix(match_df[, home_cols, with = FALSE])
A_raw <- as.matrix(match_df[, away_cols, with = FALSE])
D_raw <- H_raw - A_raw
colnames(D_raw) <- rating_cols
team_sds <- apply(rbind(H_raw[train_idx, , drop = FALSE], A_raw[train_idx, , drop = FALSE]), 2, sd)
team_sds[team_sds == 0] <- 1
X_margin <- sweep(D_raw, 2, team_sds, "/")
X_train_margin <- X_margin[train_idx, , drop = FALSE]
X_test_margin <- X_margin[test_idx, , drop = FALSE]

w_train <- match_df$weightz[train_idx]

y_margin_train <- match_df$home_margin[train_idx]
y_margin_test <- match_df$home_margin[test_idx]
y_off_train <- match_df$home_score[train_idx]
y_off_test <- match_df$home_score[test_idx]
y_def_train <- match_df$away_score[train_idx]
y_def_test <- match_df$away_score[test_idx]

cli::cli_inform("Train: {length(train_idx)}, Test: {length(test_idx)}")

# CV folds
train_seasons <- match_df$season[train_idx]
foldid <- as.integer(factor(train_seasons, levels = sort(unique(train_seasons))))
if (length(unique(train_seasons)) < 3) {
  # cv.glmnet needs >= 3 folds; with 1-2 training seasons, block by date.
  ord_dates <- match_df$match_date[train_idx]
  foldid <- as.integer(cut(rank(ord_dates, ties.method = "first"), 5, labels = FALSE))
  cli::cli_alert_warning("Only {length(unique(train_seasons))} training season{?s}: CV uses 5 chronological blocks instead of season folds")
}

# 3. Fit models ----

# Define stats for OSR and sign-constrained DSR BEFORE training.
# OSR should not see defensive stats; DSR is restricted to defensive, pressure,
# and turnover/discipline stats with football-consistent signs (so offensive
# territory stats like inside50s/marks_inside50 cannot leak into DSR).
scoring_stats <- c("goals", "behinds", "shots_at_goal", "score_involvements",
                    "goal_assists", "goal_accuracy", "score_launches")
defensive_stats <- c("tackles", "spoils", "intercepts", "one_percenters",
                      "intercept_marks", "tackles_inside50")
dsr_pos_stats <- intersect(c(
  "intercepts", "intercept_marks", "spoils", "one_percenters",
  "tackles", "rebound50s", "pressure_acts", "def_half_pressure_acts",
  "contest_def_one_on_ones"
), sub("_rating$", "", rating_cols))
dsr_neg_stats <- intersect(c(
  "contest_def_losses", "frees_against"
), sub("_rating$", "", rating_cols))
dsr_def_stats <- c(dsr_pos_stats, dsr_neg_stats)

# Build excluded column indices for OSR
osr_exclude_cols <- which(colnames(X) %in% c(
  paste0("home_", defensive_stats, "_rating"),
  paste0("away_", defensive_stats, "_rating")
))

# Separate feature matrix for OSR
X_train_osr <- X_train[, -osr_exclude_cols, drop = FALSE]
X_test_osr <- X_test[, -osr_exclude_cols, drop = FALSE]

# Stacked team-defense matrix for DSR: predict opponent score from own defensive
# stats (sign-constrained) controlling for all opponent ratings and home ground.
# Predicts opp_score, so positive defensive stats have coef <= 0 (DSR beta >= 0)
# and negative defensive stats have coef >= 0 (DSR beta <= 0).
stat_names_all <- sub("_rating$", "", rating_cols)
build_dsr_stacked <- function(idx) {
  h_def <- X[idx, paste0("home_", dsr_def_stats, "_rating"), drop = FALSE]
  a_def <- X[idx, paste0("away_", dsr_def_stats, "_rating"), drop = FALSE]
  colnames(h_def) <- colnames(a_def) <- paste0("own_", dsr_def_stats)
  h_all <- X[idx, paste0("home_", stat_names_all, "_rating"), drop = FALSE]
  a_all <- X[idx, paste0("away_", stat_names_all, "_rating"), drop = FALSE]
  colnames(h_all) <- colnames(a_all) <- paste0("opp_", stat_names_all)
  list(
    X = rbind(cbind(is_home = 1, h_def, a_all), cbind(is_home = 0, a_def, h_all)),
    y = c(match_df$away_score[idx], match_df$home_score[idx]),
    w = c(match_df$weightz[idx], match_df$weightz[idx]),
    foldid = c(foldid, foldid)
  )
}
dsr_st_tr <- build_dsr_stacked(train_idx)
dsr_st_te <- list(
  X = rbind(
    cbind(is_home = 1,
          setNames(as.data.frame(X[test_idx, paste0("home_", dsr_def_stats, "_rating"), drop = FALSE]), paste0("own_", dsr_def_stats)),
          setNames(as.data.frame(X[test_idx, paste0("away_", stat_names_all, "_rating"), drop = FALSE]), paste0("opp_", stat_names_all))),
    cbind(is_home = 0,
          setNames(as.data.frame(X[test_idx, paste0("away_", dsr_def_stats, "_rating"), drop = FALSE]), paste0("own_", dsr_def_stats)),
          setNames(as.data.frame(X[test_idx, paste0("home_", stat_names_all, "_rating"), drop = FALSE]), paste0("opp_", stat_names_all)))
  ),
  y = c(match_df$away_score[test_idx], match_df$home_score[test_idx])
)
dsr_st_te$X <- as.matrix(dsr_st_te$X)
dsr_lower <- rep(-Inf, ncol(dsr_st_tr$X))
dsr_upper <- rep(Inf, ncol(dsr_st_tr$X))
names(dsr_lower) <- names(dsr_upper) <- colnames(dsr_st_tr$X)
dsr_upper[paste0("own_", dsr_pos_stats)] <- 0
dsr_lower[paste0("own_", dsr_neg_stats)] <- 0

cli::cli_h1("Fitting models")
cli::cli_inform("Margin (antisymmetric diff): {ncol(X_train_margin)} features | OSR: {ncol(X_train_osr)} features (excl {length(osr_exclude_cols)} defensive) | DSR: {length(dsr_def_stats)} constrained defensive features + {length(stat_names_all)} opp controls")

alpha_grid <- c(0, 0.25, 0.5, 0.75, 1)

fit_model <- function(X_tr, X_te, y_tr, y_te, label,
                      w_tr = w_train, fid = foldid,
                      lower_lim = -Inf, upper_lim = Inf) {
  best_cvm <- Inf
  best_fit <- NULL
  best_a <- NULL

  for (a in alpha_grid) {
    set.seed(42)
    cv_f <- cv.glmnet(X_tr, y_tr, weights = w_tr, alpha = a,
                       foldid = fid, type.measure = "mse", standardize = FALSE,
                       lower.limits = lower_lim, upper.limits = upper_lim)
    if (min(cv_f$cvm) < best_cvm) {
      best_cvm <- min(cv_f$cvm)
      best_fit <- cv_f
      best_a <- a
    }
  }

  mdl <- glmnet(X_tr, y_tr, weights = w_tr, alpha = best_a,
                 lambda = best_fit$lambda.min, standardize = FALSE,
                 lower.limits = lower_lim, upper.limits = upper_lim)

  p_tr <- as.numeric(predict(mdl, X_tr))
  if (nrow(X_te) > 0) {
    p_te <- as.numeric(predict(mdl, X_te))
    te_rmse <- rmse(y_te, p_te)
    te_r2 <- r2(y_te, p_te)
    cli::cli_inform("{label}: alpha={best_a}, CV RMSE={round(sqrt(best_cvm), 2)}, Train RMSE={round(rmse(y_tr, p_tr), 2)}, Test RMSE={round(te_rmse, 2)}, Test R2={round(te_r2, 3)}")
  } else {
    p_te <- numeric(0)
    te_rmse <- NA_real_
    cli::cli_inform("{label}: alpha={best_a}, CV RMSE={round(sqrt(best_cvm), 2)}, Train RMSE={round(rmse(y_tr, p_tr), 2)}, Test: none")
  }

  cs <- as.matrix(coef(mdl))

  list(model = mdl, coefs = cs, best_alpha = best_a, pred_test = p_te,
       test_rmse = te_rmse, feature_cols = colnames(X_tr))
}

margin_fit <- fit_model(X_train_margin, X_test_margin, y_margin_train, y_margin_test, "Margin (PSR antisymmetric)")
off_fit <- fit_model(X_train_osr, X_test_osr, y_off_train, y_off_test, "Offense (OSR)")
def_fit <- fit_model(dsr_st_tr$X, dsr_st_te$X, dsr_st_tr$y, dsr_st_te$y, "Defense (DSR constrained)",
                     w_tr = dsr_st_tr$w, fid = dsr_st_tr$foldid,
                     lower_lim = dsr_lower, upper_lim = dsr_upper)

# PSR match prediction (off - def as margin proxy, using away_score rows of def_fit)
if (length(test_idx) > 0) {
  pred_psr_combined <- off_fit$pred_test - def_fit$pred_test[seq_along(test_idx)]
  cat(sprintf("\nPSR (off - def): Test RMSE=%.2f, MAE=%.2f, R2=%.3f\n",
    rmse(y_margin_test, pred_psr_combined), mae(y_margin_test, pred_psr_combined),
    r2(y_margin_test, pred_psr_combined)))
} else {
  pred_psr_combined <- numeric(0)
}

# 4. Extract offense/defense coefficients ----
cli::cli_h1("Extracting player-level coefficients")

# Helper: extract coefficients from a model, returning 0 for stats not in the model
extract_betas <- function(coefs, prefix, rating_cols) {
  full_names <- paste0(prefix, rating_cols)
  coef_names <- rownames(coefs)
  betas <- numeric(length(full_names))
  names(betas) <- full_names
  for (i in seq_along(full_names)) {
    if (full_names[i] %in% coef_names) {
      betas[i] <- coefs[full_names[i], 1]
    }
  }
  betas
}

# Offensive model coefficients (home perspective from off_fit)
off_cs <- off_fit$coefs
off_home_beta <- extract_betas(off_cs, "home_", rating_cols)
osr_beta <- off_home_beta
osr_beta[paste0("home_", defensive_stats, "_rating")] <- 0

# Defensive model coefficients (already symmetric via stacked home+away fit;
# negate because def_fit predicts opponent points conceded)
def_cs <- def_fit$coefs
dsr_beta <- setNames(numeric(length(rating_cols)), paste0("home_", rating_cols))
for (st in dsr_def_stats) {
  nm <- paste0("own_", st)
  if (nm %in% rownames(def_cs)) {
    dsr_beta[paste0("home_", st, "_rating")] <- -def_cs[nm, 1]
  }
}

# SDs for the home_ columns (player stat ratings get divided by these)
home_sds <- train_sds[paste0("home_", rating_cols)]

# Build coef_dfs for calculate_psr()
osr_coef_df <- data.frame(
  stat_name = sub("_rating$", "", rating_cols),
  beta = as.numeric(osr_beta),
  sd = as.numeric(home_sds),
  stringsAsFactors = FALSE
)

dsr_coef_df <- data.frame(
  stat_name = sub("_rating$", "", rating_cols),
  beta = as.numeric(dsr_beta),
  sd = as.numeric(home_sds),
  stringsAsFactors = FALSE
)

# Margin model: strictly antisymmetric (home - away) / team_sds fit maps
# 1-to-1 onto psr_coefficients.csv without post-hoc home/away averaging.
margin_cs <- margin_fit$coefs
psr_beta <- margin_cs[rating_cols, 1]

psr_coef_df <- data.frame(
  stat_name = sub("_rating$", "", rating_cols),
  beta = as.numeric(psr_beta),
  sd = as.numeric(team_sds),
  stringsAsFactors = FALSE
)

cat("\n--- OSR Top 10 Coefficients ---\n")
print(head(osr_coef_df[order(-abs(osr_coef_df$beta)), c("stat_name", "beta")], 10), row.names = FALSE)

cat("\n--- DSR Top 10 Coefficients ---\n")
print(head(dsr_coef_df[order(-abs(dsr_coef_df$beta)), c("stat_name", "beta")], 10), row.names = FALSE)

cat("\n--- PSR Top 10 Coefficients ---\n")
print(head(psr_coef_df[order(-abs(psr_coef_df$beta)), c("stat_name", "beta")], 10), row.names = FALSE)

# 5. Calculate player ratings (matching production: calculate_psr_components) ----
cli::cli_h1("Player ratings")

# Use calculate_psr_components() — same as production pipeline.
# PSR = margin model (gold standard total), OSR/DSR reconciled so osr + dsr = psr.
all_ratings <- calculate_psr_components(stat_ratings, psr_coef_df, osr_coef_df, dsr_coef_df, center = TRUE)

latest <- as.data.table(all_ratings)
latest <- latest[, .SD[round == max(round)], by = season]
latest <- latest[season == max(season)]

# Filter low-sample players from leaderboards: wt_80s < 5 (fewer than ~5
# full-TOG games of decayed exposure) produces high-variance ratings that
# aren't meaningful signal. Doesn't change the model — just display.
LEADERBOARD_MIN_WT80S <- 5
if ("wt_80s" %in% names(latest)) {
  n_filtered <- sum(latest$wt_80s < LEADERBOARD_MIN_WT80S, na.rm = TRUE)
  cat(sprintf("Leaderboard filter: wt_80s >= %d (excludes %d low-sample players)\n",
              LEADERBOARD_MIN_WT80S, n_filtered))
  latest_lb <- latest[wt_80s >= LEADERBOARD_MIN_WT80S]
} else {
  latest_lb <- latest
}

cat("\n--- Top 20 by PSR (osr + dsr = psr, reconciled to margin model) ---\n")
print(head(latest_lb[order(-psr),
  .(player_name, pos_group, osr = round(osr, 2), dsr = round(dsr, 2),
    psr = round(psr, 2))], 20), row.names = FALSE)

cat("\n--- Bottom 20 by PSR ---\n")
print(tail(latest_lb[order(-psr),
  .(player_name, pos_group, osr = round(osr, 2), dsr = round(dsr, 2),
    psr = round(psr, 2))], 20), row.names = FALSE)

cat(sprintf("\nOSR vs DSR correlation: %.3f\n",
  cor(latest$osr, latest$dsr, use = "complete.obs")))

# Best offensive players
cat("\n--- Top 10 by OSR ---\n")
print(head(latest_lb[order(-osr),
  .(player_name, pos_group, osr = round(osr, 2), dsr = round(dsr, 2))], 10),
  row.names = FALSE)

# Best defensive players
cat("\n--- Top 10 by DSR ---\n")
print(head(latest_lb[order(-dsr),
  .(player_name, pos_group, osr = round(osr, 2), dsr = round(dsr, 2))], 10),
  row.names = FALSE)

# Position centering check: weighted mean by pos_group should be ~0
cat("\n--- Position centering check (wt_80s-weighted mean by pos_group) ---\n")
if ("wt_80s" %in% names(latest)) {
  pos_check <- latest[!is.na(pos_group), .(
    n = .N,
    mean_psr = round(weighted.mean(psr, wt_80s, na.rm = TRUE), 6),
    mean_osr = round(weighted.mean(osr, wt_80s, na.rm = TRUE), 6),
    mean_dsr = round(weighted.mean(dsr, wt_80s, na.rm = TRUE), 6)
  ), by = pos_group][order(-n)]
  print(pos_check)
} else {
  cat("wt_80s not available in stat_ratings — centering uses unweighted mean\n")
}

# 6. Save outputs ----
cli::cli_h1("Saving outputs")

# Save to cache (development) and inst/extdata (production — used by calculate_psr())
# With PSR_OUT_DIR set, that folder alone is written.
coef_dirs <- if (nzchar(psr_out_dir)) psr_out_dir else c(cache_dir, "inst/extdata")
for (d in coef_dirs) {
  write.csv(osr_coef_df, file.path(d, "osr_coefficients.csv"), row.names = FALSE)
  write.csv(dsr_coef_df, file.path(d, "dsr_coefficients.csv"), row.names = FALSE)
  write.csv(psr_coef_df, file.path(d, "psr_coefficients.csv"), row.names = FALSE)
}

model_out <- list(
  margin_model = margin_fit$model, off_model = off_fit$model, def_model = def_fit$model,
  psr_coef_df = psr_coef_df, osr_coef_df = osr_coef_df, dsr_coef_df = dsr_coef_df,
  margin_intercept = margin_fit$coefs[1, 1],
  off_intercept = off_fit$coefs[1, 1], def_intercept = def_fit$coefs[1, 1],
  train_sds = train_sds, home_sds = home_sds, team_sds = team_sds,
  rating_cols = rating_cols,
  train_seasons = sort(unique(train_seasons)),
  test_rmse_margin = margin_fit$test_rmse,
  test_rmse_psr = if (length(test_idx) > 0) rmse(y_margin_test, pred_psr_combined) else NA_real_
)
saveRDS(model_out, file.path(if (nzchar(psr_out_dir)) psr_out_dir else cache_dir, "psr_model.rds"))

cli::cli_alert_success("Saved outputs")
cli::cli_alert_success("Done!")
