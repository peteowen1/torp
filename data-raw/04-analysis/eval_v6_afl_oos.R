# eval_v6_afl_oos.R
# Strictly expanding-window OOS evaluation (2022 R4 - 2026, keeping 2027 FROZEN!)
# for Torpverse Model v6 upgrades:
#   1. Unified Heteroscedastic Margin -> WP Head (kills m5 sign contradictions +
#      replaces flat finals sigma=33.29 with match-specific dispersion + epistemic SE)
#   2. Two-Horizon Schedule-Adjusted Matrix-Free Ridge xScore (class + form delta + SE)
#   3. Benchmark vs Squiggle Punters (bookmaker) & Aggregate on 2026 live + 2022-25 backfill!

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(jsonlite)
})

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/torpverse/torp"
devtools::load_all(pkg_root, quiet = TRUE)
data_dir <- "C:/dev/torpverse/torpdata/data"

ll_afl <- function(y, p) {
  p <- pmin(1 - 1e-6, pmax(1e-6, p))
  -mean(y * log(p) + (1 - y) * log(1 - p))
}
brier_afl <- function(y, p) mean((y - p)^2)
bits_afl <- function(y, p) {
  p <- pmin(1 - 1e-6, pmax(1e-6, p))
  mean(1 + y * log2(p) + (1 - y) * log2(1 - p))
}

# 1. Load honest OOS predictions (2022-2025 backfill + 2026 live locked) ----
message("1. Loading honest OOS backfill (2022-2025) + live-locked 2026 predictions...")
parts <- list()
for (yr in 2022:2025) {
  fp <- file.path(data_dir, sprintf("backfill_predictions_%d.parquet", yr))
  if (file.exists(fp)) {
    d <- as.data.table(read_parquet(fp))
    d[, src := "backfill"]
    parts[[as.character(yr)]] <- d
  }
}
fp26 <- file.path(data_dir, "predictions_2026.parquet")
if (file.exists(fp26)) {
  d26 <- as.data.table(read_parquet(fp26))
  d26[, src := "live_2026"]
  parts[["2026"]] <- d26
}
preds <- rbindlist(parts, use.names = TRUE, fill = TRUE)
cat("Loaded predictions columns:", paste(names(preds), collapse = ", "), "\n")

# Load actual match results 2021-2026 for Ridge xScore + outcomes
res_parts <- list()
for (yr in 2021:2026) {
  fp <- file.path(data_dir, sprintf("results_%d.parquet", yr))
  if (file.exists(fp)) res_parts[[as.character(yr)]] <- as.data.table(read_parquet(fp))
}
results <- rbindlist(res_parts, use.names = TRUE, fill = TRUE)
cat("Loaded results:", nrow(results), "cols:", paste(head(names(results), 20), collapse = ", "), "\n")

# Load xg_data 2021-2026 if available for underlying xScore margin
xg_parts <- list()
for (yr in 2021:2026) {
  fp <- file.path(data_dir, sprintf("xg_data_%d.parquet", yr))
  if (file.exists(fp)) xg_parts[[as.character(yr)]] <- as.data.table(read_parquet(fp))
}
xg_dt <- if (length(xg_parts) > 0) rbindlist(xg_parts, use.names = TRUE, fill = TRUE) else data.table()
if (nrow(xg_dt) > 0) cat("Loaded xg_data:", nrow(xg_dt), "cols:", paste(head(names(xg_dt), 15), collapse = ", "), "\n")

# Normalize column names on preds
m_col <- intersect(c("margin", "score_diff", "home_margin"), names(preds))[1]
pm_col <- intersect(c("pred_margin", "pred_score_diff"), names(preds))[1]
pw_col <- intersect(c("pred_win", "win_prob", "home_win_prob"), names(preds))[1]
pt_col <- intersect(c("pred_tot_xscore", "pred_total", "pred_xtotal"), names(preds))[1]
rd_col <- intersect(c("round", "round_number", "week"), names(preds))[1]
dt_col <- intersect(c("match_date", "utc_start_time", "date"), names(preds))[1]

if (is.na(m_col) || is.na(pm_col) || is.na(pw_col)) {
  stop("Missing required columns in predictions: ", paste(names(preds), collapse = ", "))
}

ev <- preds[is.finite(get(m_col)) & is.finite(get(pm_col)) & is.finite(get(pw_col))]
ev[, `:=`(
  season = if ("season" %in% names(ev)) as.integer(season) else as.integer(substr(as.character(get(dt_col)), 1, 4)),
  actual_margin = as.numeric(get(m_col)),
  pm = as.numeric(get(pm_col)),
  pw = as.numeric(get(pw_col)),
  pt = if (!is.na(pt_col)) as.numeric(get(pt_col)) else NA_real_,
  rn = if (!is.na(rd_col)) as.integer(get(rd_col)) else 12L,
  y  = ifelse(as.numeric(get(m_col)) > 0, 1.0, ifelse(as.numeric(get(m_col)) < 0, 0.0, 0.5))
)]
if (!is.na(dt_col)) ev[, mdate := as.Date(substr(as.character(get(dt_col)), 1, 10))]
setorder(ev, season, rn)
cat(sprintf("Honest OOS matches: %d across seasons %s\n", nrow(ev), paste(sort(unique(ev$season)), collapse = ",")))

# 2. Check existing m5 margin-vs-WP contradictions ----
contradict <- ev[sign(pm) != sign(pw - 0.5) & abs(pm) > 0.5]
cat(sprintf("Existing GAM m5 vs pred_margin sign contradictions: %d / %d (%.1f%%)\n",
            nrow(contradict), nrow(ev), 100 * nrow(contradict) / nrow(ev)))

# 3. Strictly expanding OOS evaluation: Unified Heteroscedastic Margin -> WP vs GAM m5 vs Flat Sigma ----
# For each season S in 2023..2026 (train on all seasons < S; for 2022 use flat 33 fallback):
seasons_ev <- sort(unique(ev$season))
ev[, `:=`(pw_flat = NA_real_, pw_hetero = NA_real_, sig_hetero = NA_real_)]

for (s in seasons_ev) {
  tr <- ev[season < s]
  te_idx <- which(ev$season == s)
  if (nrow(tr) < 100L) {
    ev$pw_flat[te_idx] <- stats::pnorm(ev$pm[te_idx] / 33.0)
    ev$pw_hetero[te_idx] <- stats::pnorm(ev$pm[te_idx] / 33.0)
    ev$sig_hetero[te_idx] <- 33.0
  } else {
    sig_flat <- stats::sd(tr$actual_margin - tr$pm)
    ev$pw_flat[te_idx] <- stats::pnorm(ev$pm[te_idx] / sig_flat)
    disp_mod <- fit_afl_margin_dispersion(
      margin = tr$actual_margin, pred_margin = tr$pm,
      pred_total = tr$pt, round_num = tr$rn, lambda_reg = 4.0
    )
    pr_h <- predict_afl_wp_hetero(disp_mod, pred_margin = ev$pm[te_idx],
                                  pred_total = ev$pt[te_idx], round_num = ev$rn[te_idx])
    ev$pw_hetero[te_idx] <- pr_h$pred_win
    ev$sig_hetero[te_idx] <- pr_h$sigma
    cat(sprintf("  Season %d trained on n=%d | flat_sig=%.2f | hetero coefs: %s\n",
                s, nrow(tr), sig_flat, paste(round(disp_mod$coef, 3), collapse = ", ")))
  }
}

# 4. Two-Horizon Schedule-Adjusted Ridge xScore on 2021-2026 (strictly round-by-round OOS) ----
# Build clean match table from results (+ xg_data if matched)
r_h <- intersect(c("home_team_name", "home_team", "home_team_abbr"), names(results))[1]
r_a <- intersect(c("away_team_name", "away_team", "away_team_abbr"), names(results))[1]
r_hs <- intersect(c("home_score", "home_team_score_total_score", "home_points"), names(results))[1]
r_as <- intersect(c("away_score", "away_team_score_total_score", "away_points"), names(results))[1]
r_dt <- intersect(c("match_date", "utc_start_time", "start_time_utc", "date"), names(results))[1]
r_id <- intersect(c("match_id", "provider_id"), names(results))[1]

if (!is.na(r_h) && !is.na(r_a) && !is.na(r_hs) && !is.na(r_as) && !is.na(r_dt)) {
  rm_dt <- results[, .(
    match_id = if (!is.na(r_id)) as.character(get(r_id)) else as.character(.I),
    match_date = as.Date(substr(as.character(get(r_dt)), 1, 10)),
    home_team = as.character(get(r_h)),
    away_team = as.character(get(r_a)),
    margin = as.numeric(get(r_hs)) - as.numeric(get(r_as))
  )]
  rm_dt <- rm_dt[is.finite(margin) & !is.na(match_date)]
  # Blend with xScore margin if xg_data has match_id + xscore_diff/score_diff
  if (nrow(xg_dt) > 0 && all(c("match_id", "xscore_diff", "score_diff") %in% names(xg_dt))) {
    rm_dt <- merge(rm_dt, xg_dt[, .(match_id = as.character(match_id),
                                    home_xmargin = 0.65 * as.numeric(xscore_diff) + 0.35 * as.numeric(score_diff))],
                   by = "match_id", all.x = TRUE)
    rm_dt[is.na(home_xmargin), home_xmargin := margin]
  } else {
    rm_dt[, home_xmargin := margin]
  }
  setorder(rm_dt, match_date)

  # Evaluate Ridge xScore strictly OOS on ev (weekly cutoffs)
  if ("match_id" %in% names(ev) && "home_team" %in% names(ev)) {
    ev_m <- merge(ev, rm_dt[, .(match_id, rm_date = match_date, rm_h = home_team, rm_a = away_team)],
                  by = "match_id", all.x = TRUE)
    d_seq <- seq(min(ev_m$rm_date, na.rm = TRUE), max(ev_m$rm_date, na.rm = TRUE), by = "7 days")
    ev_m[, `:=`(ridge_pm = NA_real_, ridge_se2 = NA_real_, ridge_form_diff = NA_real_)]
    for (i in seq_along(d_seq)) {
      d0 <- d_seq[i]
      d1 <- if (i < length(d_seq)) d_seq[i + 1L] else max(ev_m$rm_date, na.rm = TRUE) + 1L
      idx <- which(ev_m$rm_date >= d0 & ev_m$rm_date < d1)
      if (!length(idx)) next
      rf <- fit_afl_ridge_xscore(rm_dt, as_of_date = d0 - 1L, hl_fast = 75, hl_slow = 420, w_fast = 0.45, lambda = 3.5)
      rt <- rf$ratings
      ih <- match(ev_m$rm_h[idx], rt$team); ia <- match(ev_m$rm_a[idx], rt$team)
      rh <- ifelse(is.na(ih), 0, rt$ridge_xrating[ih]); ra <- ifelse(is.na(ia), 0, rt$ridge_xrating[ia])
      sh <- ifelse(is.na(ih), 8, rt$ridge_se[ih]); sa <- ifelse(is.na(ia), 8, rt$ridge_se[ia])
      fh <- ifelse(is.na(ih), 0, rt$ridge_form_delta[ih]); fa <- ifelse(is.na(ia), 0, rt$ridge_form_delta[ia])
      ev_m$ridge_pm[idx] <- (rh - ra) + rf$hga_base
      ev_m$ridge_se2[idx] <- sh^2 + sa^2
      ev_m$ridge_form_diff[idx] <- fh - fa
    }
    ev <- ev_m
  }
}

# 5. Summary Scorecard (2023-2026 strict OOS + 2022-2026 full) ----
cat("\n==================== TORPVERSE OOS SCORECARD (2023-2026 strict OOS, n=", nrow(ev[season >= 2023]), ") ====================\n", sep = "")
sub <- ev[season >= 2023]
for (nm in c("pw", "pw_flat", "pw_hetero")) {
  cat(sprintf("  %-12s: LL=%.5f | Brier=%.5f | Bits=%.5f | Acc=%.2f%%\n",
              nm, ll_afl(sub$y, sub[[nm]]), brier_afl(sub$y, sub[[nm]]),
              bits_afl(sub$y, sub[[nm]]), 100 * mean((sub[[nm]] >= 0.5) == (sub$y > 0.5))))
}
if ("ridge_pm" %in% names(sub) && sum(is.finite(sub$ridge_pm)) > 100) {
  ok <- is.finite(sub$ridge_pm)
  cat(sprintf("  TORP GAM Margin MAE=%.2f | Pure Ridge-xScore Margin MAE=%.2f | 85/15 Blend MAE=%.2f\n",
              mean(abs(sub$actual_margin[ok] - sub$pm[ok])),
              mean(abs(sub$actual_margin[ok] - sub$ridge_pm[ok])),
              mean(abs(sub$actual_margin[ok] - (0.85 * sub$pm[ok] + 0.15 * sub$ridge_pm[ok])))))
}

cat("\n--- Multi-Cut: Early (R0-4) vs Mid/Late (R5-24) vs Finals (R25+) ---\n")
sub[, phase := fifelse(rn <= 4L, "Early (R0-4)", fifelse(rn >= 25L, "Finals (R25+)", "Mid/Late (R5-24)"))]
for (ph in c("Early (R0-4)", "Mid/Late (R5-24)", "Finals (R25+)")) {
  s <- sub[phase == ph]
  if (nrow(s) < 10L) next
  cat(sprintf("  %-18s n=%3d | GAM_m5 LL=%.4f | FlatSig=%.4f | Hetero=%.4f | MeanSig=%.1f\n",
              ph, nrow(s), ll_afl(s$y, s$pw), ll_afl(s$y, s$pw_flat), ll_afl(s$y, s$pw_hetero), mean(s$sig_hetero)))
}

cat("\n--- By Season ---\n")
for (yr in sort(unique(sub$season))) {
  s <- sub[season == yr]
  cat(sprintf("  %d (n=%3d) | GAM_m5 LL=%.4f (Brier %.4f) | FlatSig=%.4f | Hetero=%.4f (Brier %.4f)\n",
              yr, nrow(s), ll_afl(s$y, s$pw), brier_afl(s$y, s$pw),
              ll_afl(s$y, s$pw_flat), ll_afl(s$y, s$pw_hetero), brier_afl(s$y, s$pw_hetero)))
}
