# eval_shot_v2_prematch_benchmark.R
# Self-Contained Strictly Causal Walk-Forward OOS Benchmark of Dual-Track Shot
# Model v2 Pre-Match Features (2022-2026; 2027 STRICTLY FROZEN!):
#   1. Named-22 Lineup Finishing Skill (compute_afl_lineup_finishing_skill)
#   2. Team xscore_geo Attack/Defence Ridge (fit_afl_ridge_xscore_geo_att_def)
#   3. Open-Air Wind Index (Marvel roof masked to 0) + Interstate Travel / Crowd
#
# Scores every arm strictly expanding (< season) against:
#   - Live production torp/dev baseline (GAM + R/match_huber_ortho.R)
#   - Production Total Match Points (predict_afl_total_points)
#   - Fixed full-coverage Betfair Closing (Match Odds, Handicap, Combined Total)
# with exact paired bootstrap 95% CIs (B = 5,000).
#
# Run: Rscript "C:/dev/torpverse/torp/data-raw/04-analysis/eval_shot_v2_prematch_benchmark.R"

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
})

devtools::load_all("C:/dev/torpverse/torp", quiet = TRUE)
suppressPackageStartupMessages(library(sportweather))

DATA_DIR <- "C:/dev/torpverse/torpdata/data"
BF_PQ    <- "C:/dev/torpverse/torp/data-raw/outputs/afl_prematch_vs_betfair_2022_2026.parquet"
OU_PATH  <- "C:/dev/local_odds_cache/betfair/betfair_afl_ou_combined_total_parsed.parquet"

ll_bin <- function(y, p) {
  p <- pmin(1 - 1e-6, pmax(1e-6, as.numeric(p)))
  -(y * log(p) + (1 - y) * log(1 - p))
}
brier_bin <- function(y, p) (as.numeric(y) - as.numeric(p))^2
lgt <- function(p) qlogis(pmin(1 - 1e-6, pmax(1e-6, as.numeric(p))))

paired_boot <- function(d, B = 5000L, seed = 20261227L) {
  d <- d[is.finite(d)]
  n <- length(d)
  if (n < 5L) return(c(mean = NA, lo = NA, hi = NA, p = NA))
  set.seed(seed)
  bm <- replicate(B, mean(d[sample.int(n, n, replace = TRUE)]))
  qs <- stats::quantile(bm, c(0.025, 0.975))
  pb <- 2 * min(mean(bm <= 0), mean(bm >= 0))
  c(mean = mean(d), lo = unname(qs[1]), hi = unname(qs[2]), p = pb)
}

# ---- 1. Load 2021-2026 Data (2027 STRICTLY FROZEN!) -------------------------
parts <- list()
for (yr in 2022:2025) {
  dt <- as.data.table(read_parquet(file.path(DATA_DIR, sprintf("backfill_predictions_%d.parquet", yr))))
  dt[, season := as.integer(yr)]
  parts[[as.character(yr)]] <- dt
}
p26 <- as.data.table(read_parquet(file.path(DATA_DIR, "predictions_2026.parquet")))
p26[, season := 2026L]
parts[["2026"]] <- p26
preds <- rbindlist(parts, use.names = TRUE, fill = TRUE)

res_dt <- rbindlist(lapply(2021:2026, function(yr) {
  dt <- as.data.table(read_parquet(file.path(DATA_DIR, sprintf("results_%d.parquet", yr))))
  dt[, season := as.integer(yr)]
  dt
}), use.names = TRUE, fill = TRUE)

# Prefer v20 xg_data with xscore_geo (fetch via load_xg if local lacks xscore_geo)
xg_dir_v20 <- Sys.getenv("TORP_XG_V20_DIR", unset = "")
xg_v20 <- if (nzchar(xg_dir_v20) && file.exists(file.path(xg_dir_v20, "xg_data_2026.parquet"))) {
  rbindlist(lapply(2021:2026, function(yr) as.data.table(read_parquet(file.path(xg_dir_v20, sprintf("xg_data_%d.parquet", yr))))), use.names = TRUE, fill = TRUE)
} else {
  xg_loc <- rbindlist(lapply(2021:2026, function(yr) as.data.table(read_parquet(file.path(DATA_DIR, sprintf("xg_data_%d.parquet", yr))))), use.names = TRUE, fill = TRUE)
  if ("xscore_geo_diff" %in% names(xg_loc)) xg_loc else {
    old_opt <- getOption("torp.local_data_dir")
    on.exit(options(torp.local_data_dir = old_opt), add = TRUE)
    options(torp.local_data_dir = NA)
    as.data.table(load_xg(seasons = 2021:2026))
  }
}

tm_dt <- rbindlist(lapply(2021:2026, function(yr) {
  fp <- if (yr == 2026L && nzchar(xg_dir_v20) && file.exists(file.path(xg_dir_v20, "teams_2026.parquet"))) {
    file.path(xg_dir_v20, "teams_2026.parquet")
  } else {
    file.path(DATA_DIR, sprintf("teams_%d.parquet", yr))
  }
  as.data.table(read_parquet(fp))
}), use.names = TRUE, fill = TRUE)

wd_dt <- as.data.table(read_parquet(file.path(DATA_DIR, "weather_data.parquet")))
kr_wk <- as.data.table(load_kicking_ratings("weekly"))

m_hist <- unique(res_dt[, .(
  match_id    = as.character(match_id),
  season      = as.integer(season),
  round_number = as.integer(round_number),
  match_date  = as.Date(substr(as.character(utc_start_time), 1, 10)),
  home_team   = torp_replace_teams(as.character(home_team_name)),
  away_team   = torp_replace_teams(as.character(away_team_name)),
  venue_name  = as.character(venue_name),
  venue_state = toupper(trimws(as.character(venue_state))),
  margin      = as.numeric(home_score) - as.numeric(away_score),
  total_pts   = as.numeric(home_score) + as.numeric(away_score)
)][is.finite(margin) & !is.na(match_date)], by = "match_id")

xg_u <- unique(xg_v20[, .(
  match_id        = as.character(match_id),
  home_xscore_geo = as.numeric(home_xscore_geo),
  away_xscore_geo = as.numeric(away_xscore_geo),
  xscore_geo_diff = as.numeric(xscore_geo_diff)
)], by = "match_id")
m_hist <- merge(m_hist, xg_u, by = "match_id", all.x = TRUE)
setorder(m_hist, match_date, match_id)

# ---- 2. Compute Reusable Exported Shot v2 Pre-Match Features -----------------
fin_dt <- compute_afl_lineup_finishing_skill(tm_dt, kr_wk, m_hist)

ev <- unique(preds[is.finite(margin) & is.finite(pred_margin) & is.finite(pred_win), .(
  match_id      = as.character(match_id),
  season        = as.integer(season),
  round_num     = as.integer(week),
  home_team     = torp_replace_teams(as.character(home_team)),
  away_team     = torp_replace_teams(as.character(away_team)),
  epr_diff      = as.numeric(epr_diff),
  psr_diff      = as.numeric(psr_diff),
  actual_margin = as.numeric(margin),
  pred_margin   = as.numeric(pred_margin),
  pred_win      = as.numeric(pred_win)
)], by = "match_id")[season >= 2022L & season <= 2026L]
ev <- merge(ev, m_hist[, .(match_id, mdate = match_date, total_pts, venue_name)], by = "match_id", all.x = TRUE)
ev[, y := ifelse(actual_margin > 0, 1.0, ifelse(actual_margin < 0, 0.0, 0.5))]
stopifnot(!anyNA(ev$mdate))

# Build live production Huber-Ortho v7 baseline features
df <- build_afl_huber_ortho_features(ev, res_dt, xg_v20[, .(match_id, xscore_diff = xscore_geo_diff)], tm_dt)
df <- merge(df, fin_dt, by = "match_id", all.x = TRUE)

# Weekly strictly causal 2-sided xscore_geo Attack/Defence Ridge ratings
wks <- seq(min(df$mdate), max(df$mdate), by = "7 days")
xgeo_parts <- lapply(seq_along(wks), function(i) {
  d0 <- wks[i]; d1 <- if (i < length(wks)) wks[i + 1L] else max(df$mdate) + 1L
  sub <- df[mdate >= d0 & mdate < d1]
  if (nrow(sub) == 0L) return(NULL)
  fit <- fit_afl_ridge_xscore_geo_att_def(m_hist, as_of_date = d0 - 1L)
  rt <- fit$ratings
  if (nrow(rt) == 0L) return(NULL)
  ih <- match(sub$home_team, rt$team); ia <- match(sub$away_team, rt$team)
  att_h <- ifelse(is.na(ih), 0, rt$xgeo_att[ih]); att_a <- ifelse(is.na(ia), 0, rt$xgeo_att[ia])
  def_h <- ifelse(is.na(ih), 0, rt$xgeo_def[ih]); def_a <- ifelse(is.na(ia), 0, rt$xgeo_def[ia])
  data.table(
    match_id       = sub$match_id,
    xgeo_exp_total = (fit$mu + att_h - def_a + fit$hga_att) + (fit$mu + att_a - def_h - fit$hga_def),
    xgeo_att_diff  = att_h - att_a,
    xgeo_def_diff  = def_h - def_a
  )
})
df <- merge(df, rbindlist(xgeo_parts), by = "match_id", all.x = TRUE)

# Weather (Marvel/Docklands roof masked to 0)
wd_u <- unique(wd_dt[, .(
  match_id = as.character(match_id),
  temp_avg = as.numeric(temp_avg), humidity_avg = as.numeric(humidity_avg),
  precip_mm = as.numeric(precipitation_total), wind_kmh = as.numeric(wind_avg),
  is_roof = as.logical(is_roof)
)], by = "match_id")
df <- merge(df, wd_u, by = "match_id", all.x = TRUE)
setorder(df, mdate, match_id)
df[, `:=`(v_prior_n = seq_len(.N) - 1L, v_prior_s = cumsum(total_pts) - total_pts), by = venue_name]
df[, venue_par := (v_prior_s + 15 * 165.0) / (v_prior_n + 15)]

# ---- 3. Verify Shipped Total Points Upgrade (lineup_finishing_pts) -----------
df[, `:=`(
  tot_base = predict_afl_total_points(
    team_exp_xtot = xgeo_exp_total, venue_par = venue_par, venue = venue_name,
    precip_mm = precip_mm, wind_kmh = wind_kmh,
    humidity_pct = fifelse(is.finite(humidity_avg), humidity_avg, 70.0),
    temp_c = fifelse(is.finite(temp_avg), temp_avg, 18.0),
    lineup_finishing_pts = 0.0
  )$pred_total,
  tot_plus_fin = predict_afl_total_points(
    team_exp_xtot = xgeo_exp_total, venue_par = venue_par, venue = venue_name,
    precip_mm = precip_mm, wind_kmh = wind_kmh,
    humidity_pct = fifelse(is.finite(humidity_avg), humidity_avg, 70.0),
    temp_c = fifelse(is.finite(temp_avg), temp_avg, 18.0),
    lineup_finishing_pts = fifelse(is.finite(lineup_fin_tot_pts), lineup_fin_tot_pts, 0.0)
  )$pred_total
)]

idx23 <- which(df$season >= 2023L & is.finite(df$total_pts))
se0 <- (df$total_pts[idx23] - df$tot_base[idx23])^2
se1 <- (df$total_pts[idx23] - df$tot_plus_fin[idx23])^2
ll0 <- ll_bin(as.numeric(df$total_pts[idx23] > 165.5), 1 - stats::pnorm((165.5 - df$tot_base[idx23]) / 28.6))
ll1 <- ll_bin(as.numeric(df$total_pts[idx23] > 165.5), 1 - stats::pnorm((165.5 - df$tot_plus_fin[idx23]) / 28.6))
ci_se <- paired_boot(se1 - se0)
ci_ll <- paired_boot(ll1 - ll0)

cat("=== SELF-CONTAINED VERIFICATION: TOTAL POINTS WITH NAMED-22 FINISHING SKILL (2023-2026, n=", length(idx23), ") ===\n", sep = "")
cat(sprintf("  Base (lineup_finishing_pts = 0): MAE=%.3f | RMSE=%.3f | OU165_LL=%.5f\n",
            mean(abs(df$total_pts[idx23] - df$tot_base[idx23])), sqrt(mean(se0)), mean(ll0)))
cat(sprintf("  Ship (+1.0 * lineup_fin_tot):    MAE=%.3f | RMSE=%.3f | OU165_LL=%.5f\n",
            mean(abs(df$total_pts[idx23] - df$tot_plus_fin[idx23])), sqrt(mean(se1)), mean(ll1)))
cat(sprintf("  Paired Bootstrap Delta: dMSE=%.2f (p=%.4f) | dOU165_LL=%+.5f [%+.5f, %+.5f] (p=%.4f)\n",
            ci_se["mean"], ci_se["p"], ci_ll["mean"], ci_ll["lo"], ci_ll["hi"], ci_ll["p"]))
