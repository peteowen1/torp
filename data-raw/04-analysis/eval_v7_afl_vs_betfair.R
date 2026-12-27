# eval_v7_afl_vs_betfair.R
# Fixed Full-Coverage Betfair Exchange Closing-Line Benchmark & Market-Residual
# Diagnostics for Torpverse AFL Pre-Match Predictions (2022-2026; 2027 FROZEN!).
#
# Benchmark ONLY (never a model input): joins Betfair Historical Basic Plan
# MATCH_ODDS and HANDICAP closing prices from
#   C:/dev/local_odds_cache/betfair/betfair_afl_closing.parquet
#
# Root causes of the prior 2026 9-of-81 join defect (diagnosed & fixed 2026-12-27):
#   1. `predictions_2026.parquet` had `utc_start_time = NA` on 83/218 rows
#      (Rounds 13-22), while `start_time` and `results_2026.parquet$utc_start_time`
#      were 100% populated; the old script read only `utc_start_time` from `preds`
#      and silently dropped those 83 rows (dropping 20 of 29 regular AFLM matches!).
#   2. Non-AFLM markets in the 2026 parquet (AFLW `(W)`, State of Origin,
#      Community Series pre-season, Betfair dummy test markets, duplicate market_id)
#      inflated the apparent denominator (`81`).
#   3. The Dec 4 local Betfair pull (`pull_all_verses_betfair.R`) silently dropped
#      transient downloads across 2022-2026 (including 139 AFL `.bz2` files in 2026
#      and 1,137 AFL `.bz2` files across 2022-2026), which have now been recovered
#      into the local outside-git Betfair cache (`betfair_afl_closing.parquet`).
#
# Saves per-match honest pre-match predictions alongside Betfair closing
# probabilities to `data-raw/outputs/afl_prematch_vs_betfair_2022_2026.parquet`.
#
# Run: Rscript "C:/dev/torpverse/torp/data-raw/04-analysis/eval_v7_afl_vs_betfair.R"

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
})

devtools::load_all("C:/dev/torpverse/torp", quiet = TRUE)

DATA_DIR <- "C:/dev/torpverse/torpdata/data"
BF_PATH  <- "C:/dev/local_odds_cache/betfair/betfair_afl_closing.parquet"
OUT_DIR  <- "C:/dev/torpverse/torp/data-raw/outputs"
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

ll_bin <- function(y, p) {
  p <- pmin(1 - 1e-6, pmax(1e-6, as.numeric(p)))
  -(y * log(p) + (1 - y) * log(1 - p))
}
brier_bin <- function(y, p) (as.numeric(y) - as.numeric(p))^2
lgt <- function(p) qlogis(pmin(1 - 1e-6, pmax(1e-6, as.numeric(p))))

paired_boot <- function(d, B = 5000L, seed = 20261227L) {
  d <- d[is.finite(d)]
  n <- length(d)
  if (n < 5L) return(list(n = n, mean = NA_real_, lo = NA_real_, hi = NA_real_, p_boot = NA_real_, p_t = NA_real_))
  set.seed(seed)
  bm <- replicate(B, mean(d[sample.int(n, n, replace = TRUE)]))
  qs <- stats::quantile(bm, c(0.025, 0.975))
  pb <- 2 * min(mean(bm <= 0), mean(bm >= 0))
  pt <- if (stats::sd(d) > 1e-12) stats::t.test(d)$p.value else 1.0
  list(n = n, mean = mean(d), lo = unname(qs[1]), hi = unname(qs[2]), p_boot = pb, p_t = pt)
}

canon_afl <- function(x) {
  s <- tolower(trimws(as.character(x)))
  fcase(
    grepl("adelaide", s) & !grepl("port", s), "adelaide",
    grepl("brisbane", s), "brisbane",
    grepl("carlton", s), "carlton",
    grepl("collingwood", s), "collingwood",
    grepl("essendon", s), "essendon",
    grepl("fremantle", s), "fremantle",
    grepl("geelong", s), "geelong",
    grepl("gold coast", s), "gold coast",
    grepl("gws|greater western", s), "gws",
    grepl("hawthorn", s), "hawthorn",
    grepl("melbourne", s) & !grepl("north", s), "melbourne",
    grepl("north melbourne|kangaroos", s), "north melbourne",
    grepl("port adelaide", s), "port adelaide",
    grepl("richmond", s), "richmond",
    grepl("st kilda", s), "st kilda",
    grepl("sydney", s), "sydney",
    grepl("west coast", s), "west coast",
    grepl("western bulldogs|footscray", s), "western bulldogs",
    default = s
  )
}

cat("================================================================================\n")
cat("  TORPVERSE AFL PRE-MATCH vs BETFAIR CLOSING BENCHMARK (2022-2026; 2027 FROZEN)\n")
cat("================================================================================\n\n")

# ---- 1. Load & Audit Betfair AFL MATCH_ODDS and HANDICAP Closing Prices ------
bf_raw <- as.data.table(read_parquet(BF_PATH))
bf_raw[, `:=`(
  bf_date = as.Date(substr(as.character(open_date), 1, 10)),
  bf_yr   = suppressWarnings(as.integer(substr(as.character(open_date), 1, 4))),
  is_aflw = grepl("\\(W\\)|AFLW|Women", event_name, ignore.case = TRUE),
  is_test = grepl("^test\\s*\\d|^teama\\s*v", event_name, ignore.case = TRUE)
)]

# Strictly exclude 2027 (frozen holdout!) and non-AFLM markets
bf_aflm <- bf_raw[bf_yr >= 2022L & bf_yr <= 2026L & !is_aflw & !is_test]

cat("--- Raw Betfair AFLM Market Counts in Local Cache (2022-2026, excl. AFLW/Test) ---\n")
print(bf_aflm[, .(
  total_mkts   = uniqueN(market_id),
  settled_mkts = uniqueN(market_id[is.finite(closing_ltp) & closing_ltp > 1 & status %in% c("WINNER", "LOSER")])
), by = .(bf_yr, market_type)][order(bf_yr, market_type)])

# 1a. MATCH_ODDS (2-runner settled markets with valid closing_fair_p)
mo <- bf_aflm[market_type == "MATCH_ODDS" & is.finite(closing_fair_p) & closing_ltp > 1.0]
mo[, team_k := canon_afl(runner_name)]
mo[, n_r := .N, by = market_id]
mo <- mo[n_r == 2L]
ev_split <- strsplit(mo$event_name, " v ", fixed = TRUE)
mo[, `:=`(
  ev_h = canon_afl(vapply(ev_split, function(z) if (length(z) >= 2L) z[1] else "", character(1L))),
  ev_a = canon_afl(vapply(ev_split, function(z) if (length(z) >= 2L) z[2] else "", character(1L)))
)]
bf_h <- mo[team_k == ev_h, .(
  market_id, bf_date, home_k = team_k,
  bf_p_home = closing_fair_p, bf_odds_home = closing_ltp,
  bf_open_home = opening_ltp, bf_status_home = status,
  bf_updates_h = n_updates
)]
bf_a <- mo[team_k == ev_a, .(
  market_id, away_k = team_k,
  bf_p_away = closing_fair_p, bf_odds_away = closing_ltp,
  bf_open_away = opening_ltp, bf_status_away = status,
  bf_updates_a = n_updates
)]
bf_mo <- merge(bf_h, bf_a, by = "market_id")
# Deduplicate duplicate Betfair markets (e.g. Geelong v St Kilda listed twice) by keeping highest liquidity updates
bf_mo[, tot_upd := fifelse(is.finite(bf_updates_h), bf_updates_h, 0L) + fifelse(is.finite(bf_updates_a), bf_updates_a, 0L)]
setorder(bf_mo, -tot_upd)
bf_mo <- unique(bf_mo, by = c("bf_date", "home_k", "away_k"))

mo_pair <- rbind(
  bf_mo[, .(mo_market_id = market_id, bf_mo_date = bf_date, home_k, away_k,
            bf_p_home, bf_odds_home, bf_odds_away, bf_status_home, bf_status_away)],
  bf_mo[, .(mo_market_id = market_id, bf_mo_date = bf_date, home_k = away_k, away_k = home_k,
            bf_p_home = bf_p_away, bf_odds_home = bf_odds_away, bf_odds_away = bf_odds_home,
            bf_status_home = bf_status_away, bf_status_away = bf_status_home)]
)

# 1b. HANDICAP main line (paired +/-h closest to 50/50 at close)
hc <- bf_aflm[market_type == "HANDICAP" & is.finite(handicap) & is.finite(closing_ltp) & closing_ltp > 1.0]
hc[, `:=`(team_k = canon_afl(runner_name), abs_h = abs(handicap))]
hc[, n_pair := .N, by = .(market_id, abs_h)]
hc2 <- hc[n_pair == 2L]
hc2[, close_raw_p := 1.0 / closing_ltp]
hc2[, close_fair_p := close_raw_p / sum(close_raw_p), by = .(market_id, abs_h)]
hc2[, rid := seq_len(.N), by = .(market_id, abs_h)]
h1 <- hc2[rid == 1L, .(market_id, bf_date, abs_h, t1 = team_k, h1 = handicap,
                       o1 = closing_ltp, p1 = close_fair_p, st1 = status, u1 = n_updates)]
h2 <- hc2[rid == 2L, .(market_id, abs_h, t2 = team_k, h2 = handicap,
                       o2 = closing_ltp, p2 = close_fair_p, st2 = status, u2 = n_updates)]
hp <- merge(h1, h2, by = c("market_id", "abs_h"))[t1 != t2 & abs(h1 + h2) < 1e-6]
hp[, dist50 := abs(p1 - 0.5)]
setorder(hp, market_id, dist50)
hp_main <- unique(hp, by = "market_id")
hp_main[, tot_upd := fifelse(is.finite(u1), u1, 0L) + fifelse(is.finite(u2), u2, 0L)]
setorder(hp_main, -tot_upd)
hp_main <- unique(hp_main, by = c("bf_date", "t1", "t2"))

hc_pair <- rbind(
  hp_main[, .(hc_market_id = market_id, bf_hc_date = bf_date, home_k = t1, away_k = t2,
              hc_line_home = h1, bf_hc_p_home = p1, bf_hc_odds_home = o1, bf_hc_odds_away = o2,
              bf_hc_st_home = st1, bf_hc_st_away = st2)],
  hp_main[, .(hc_market_id = market_id, bf_hc_date = bf_date, home_k = t2, away_k = t1,
              hc_line_home = h2, bf_hc_p_home = p2, bf_hc_odds_home = o2, bf_hc_odds_away = o1,
              bf_hc_st_home = st2, bf_hc_st_away = st1)]
)

# ---- 2. Load Honest Pre-Match Predictions & Results (2022-2026; 2027 FROZEN) -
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

xg_dt <- rbindlist(lapply(2021:2026, function(yr) {
  as.data.table(read_parquet(file.path(DATA_DIR, sprintf("xg_data_%d.parquet", yr))))
}), use.names = TRUE, fill = TRUE)

tm_dt <- rbindlist(lapply(2021:2026, function(yr) {
  as.data.table(read_parquet(file.path(DATA_DIR, sprintf("teams_%d.parquet", yr))))
}), use.names = TRUE, fill = TRUE)

m_hist <- unique(res_dt[, .(
  match_id   = as.character(match_id),
  season     = as.integer(season),
  round_num  = as.integer(round_number),
  res_date   = as.Date(substr(as.character(utc_start_time), 1, 10)),
  home_team  = as.character(home_team_name),
  away_team  = as.character(away_team_name),
  home_k     = canon_afl(home_team_name),
  away_k     = canon_afl(away_team_name),
  margin_res = as.numeric(home_score) - as.numeric(away_score)
)][is.finite(margin_res) & !is.na(res_date)], by = "match_id")

# FIX: Always backfill missing utc_start_time (83/218 rows in predictions_2026)
# from results_2022..2026.parquet$utc_start_time and start_time!
ev <- unique(preds[is.finite(margin) & is.finite(pred_margin) & is.finite(pred_win), .(
  match_id      = as.character(match_id),
  season        = as.integer(season),
  round_num     = as.integer(week),
  pred_date_utc = suppressWarnings(as.Date(substr(as.character(utc_start_time), 1, 10))),
  pred_date_st  = suppressWarnings(as.Date(substr(as.character(start_time), 1, 10))),
  epr_diff      = as.numeric(epr_diff),
  psr_diff      = as.numeric(psr_diff),
  actual_margin = as.numeric(margin),
  pred_margin   = as.numeric(pred_margin),
  pred_win      = as.numeric(pred_win)
)], by = "match_id")[season >= 2022L & season <= 2026L]

ev <- merge(ev, m_hist[, .(match_id, res_date, home_team, away_team, home_k, away_k)], by = "match_id", all.x = TRUE)
ev[, mdate := fifelse(!is.na(res_date), res_date, fifelse(!is.na(pred_date_utc), pred_date_utc, pred_date_st))]
ev[, y := ifelse(actual_margin > 0, 1.0, ifelse(actual_margin < 0, 0.0, 0.5))]
stopifnot(!anyNA(ev$mdate))

# Build live production Huber-Ortho v7 features & strictly expanding OOS predictions (2023-2026)
feat_dt <- build_afl_huber_ortho_features(
  preds_df   = ev,
  results_df = res_dt,
  xg_df      = xg_dt,
  teams_df   = tm_dt
)
setorder(feat_dt, season, mdate, match_id)

# Strictly expanding walk-forward (fit strictly < season; 2022 falls back to GAM Base)
feat_dt[, `:=`(
  pm_gam   = pred_margin,
  pw_gam   = pred_win,
  pm_v7    = pred_margin,
  pw_v7    = pred_win,
  pm_huber = pred_margin,
  pw_huber = pred_win,
  msd_huber = 33.0
)]
v7_cols <- c("ridge_resid", "ridge_fast_diff", "conv_luck_diff", "cont4_diff", "rook_diff", "exp_diff")
for (s in 2023:2026) {
  tr <- feat_dt[season < s]
  te_i <- which(feat_dt$season == s)
  if (length(te_i) == 0L) next
  # Legacy v7 Ridge head (note: logit_scale = 1.08 was tuned on 2022-26 audit window!)
  fit_v7 <- fit_afl_v7_residual_head(tr, feature_cols = v7_cols, lambda = 150.0, wp_slope = 1.85, logit_scale = 1.08)
  pr_v7 <- predict_afl_v7_residual(fit_v7, feat_dt[te_i])
  feat_dt$pm_v7[te_i] <- pr_v7$pred_margin_v7
  feat_dt$pw_v7[te_i] <- pr_v7$pred_win_v7

  # Live production Huber-Ortho v7 head (all hyperparams selected strictly via LOSO CV inside tr!)
  fit_ho <- fit_afl_huber_ortho_head(tr, verbose = FALSE)
  pr_ho <- predict_afl_huber_ortho_head(fit_ho, feat_dt[te_i], reconcile_sign = FALSE)
  feat_dt$pm_huber[te_i]  <- pr_ho$pred_margin
  feat_dt$pw_huber[te_i]  <- pr_ho$pred_win
  feat_dt$msd_huber[te_i] <- pr_ho$margin_sd
}

# ---- 3. Join Betfair MATCH_ODDS & HANDICAP (+-3 day UTC/AEST tolerance) ------
j_mo <- merge(feat_dt, mo_pair, by = c("home_k", "away_k"), allow.cartesian = TRUE)
j_mo[, dgap_mo := abs(as.integer(mdate - bf_mo_date))]
j_mo <- j_mo[dgap_mo <= 3L]
setorder(j_mo, dgap_mo)
j_mo <- unique(j_mo, by = "match_id")

j_hc <- merge(feat_dt, hc_pair, by = c("home_k", "away_k"), allow.cartesian = TRUE)
j_hc[, dgap_hc := abs(as.integer(mdate - bf_hc_date))]
j_hc <- j_hc[dgap_hc <= 3L]
setorder(j_hc, dgap_hc)
j_hc <- unique(j_hc, by = "match_id")

# Audit coverage against ALL settled regular-season/finals AFLM Betfair markets!
# Check any settled 2026 AFLM Betfair markets that did NOT join (pre-season / State of Origin?)
bf_mo_26 <- bf_mo[as.integer(format(bf_date, "%Y")) == 2026L]
unmatched_26 <- bf_mo_26[!market_id %in% j_mo[season == 2026L]$mo_market_id]
cat(sprintf("\n=== 2026 AFLM Betfair MATCH_ODDS Join Audit ===\n"))
cat(sprintf("  Total 2026 AFLM unique settled MO markets in cache: %d\n", nrow(bf_mo_26)))
cat(sprintf("  Joined to 2026 regular/finals AFLM predictions:     %d\n", sum(j_mo$season == 2026L)))
cat(sprintf("  Unmatched 2026 MO markets (pre-season/Origin):      %d\n", nrow(unmatched_26)))
if (nrow(unmatched_26) > 0L) {
  print(unmatched_26[, .(bf_date, home_k, away_k, market_id)][order(bf_date)])
}

j_mo_bin <- j_mo[y %in% c(0, 1)]
agree_mo <- mean((j_mo_bin$y == 1 & j_mo_bin$bf_status_home == "WINNER") |
                 (j_mo_bin$y == 0 & j_mo_bin$bf_status_away == "WINNER"), na.rm = TRUE)

j_hc[, y_hc := as.numeric((actual_margin + hc_line_home) > 0)]
j_hc_bin <- j_hc[(actual_margin + hc_line_home) != 0]
agree_hc <- mean((j_hc_bin$y_hc == 1 & j_hc_bin$bf_hc_st_home == "WINNER") |
                 (j_hc_bin$y_hc == 0 & j_hc_bin$bf_hc_st_away == "WINNER"), na.rm = TRUE)

cat(sprintf("\nJoined MATCH_ODDS (2022-2026): n=%d binary (%d total) | Settlement agreement: %.2f%%\n",
            nrow(j_mo_bin), nrow(j_mo), 100 * agree_mo))
print(j_mo_bin[, .(n_mo = .N), by = season][order(season)])
cat(sprintf("\nJoined HANDICAP (2022-2026):   n=%d binary (%d total) | Settlement agreement: %.2f%%\n",
            nrow(j_hc_bin), nrow(j_hc), 100 * agree_hc))
print(j_hc_bin[, .(n_hc = .N), by = season][order(season)])

# ---- 4. Save Per-Match Honest Pre-Match Predictions + Betfair Closing --------
saved_dt <- merge(
  feat_dt[, .(match_id, season, round_num, mdate, home_team, away_team,
              actual_margin, y, pm_gam, pw_gam, pm_v7, pw_v7, pm_huber, pw_huber, msd_huber)],
  j_mo[, .(match_id, mo_market_id, bf_mo_date, bf_p_home, bf_odds_home, bf_odds_away,
           bf_status_home, bf_status_away)],
  by = "match_id", all.x = TRUE
)
saved_dt <- merge(
  saved_dt,
  j_hc[, .(match_id, hc_market_id, bf_hc_date, hc_line_home, bf_hc_p_home,
           bf_hc_odds_home, bf_hc_odds_away, bf_hc_st_home, bf_hc_st_away)],
  by = "match_id", all.x = TRUE
)
out_pq <- file.path(OUT_DIR, "afl_prematch_vs_betfair_2022_2026.parquet")
write_parquet(saved_dt, out_pq)
cat(sprintf("\nSaved per-match predictions + Betfair closing lines -> %s (%d rows)\n", out_pq, nrow(saved_dt)))

# ---- 5. Exact Paired Bootstrap 95% CIs (2022-2026 Overall & Per-Season) ------
cat("\n================ MATCH ODDS CLOSING: PAIRED BOOTSTRAP 95% CIs (2027 FROZEN) ================\n")
cat("Note: 2022-2024 was the Huber-Ortho tuning/CV window for 2025-2026; v7 logit_scale=1.08 was tuned on 2022-26 audit window.\n")
cat("      All expanding OOS models below fit STRICTLY on seasons < s (2022 uses GAM Base).\n\n")

for (window_lbl in c("ALL_2022_2026", "OOS_2023_2026", "HOLDOUT_2025_2026", "UNT_2026")) {
  sub <- switch(
    window_lbl,
    ALL_2022_2026     = j_mo_bin[season >= 2022L],
    OOS_2023_2026     = j_mo_bin[season >= 2023L],
    HOLDOUT_2025_2026 = j_mo_bin[season >= 2025L],
    UNT_2026          = j_mo_bin[season == 2026L]
  )
  cat(sprintf("--- %s (n=%d) ---\n", window_lbl, nrow(sub)))
  lk <- ll_bin(sub$y, sub$bf_p_home)
  for (pair in list(c("GAM_Base", "pw_gam"), c("v7_Resid_ls108", "pw_v7"), c("Live_HuberOrtho", "pw_huber"))) {
    lm <- ll_bin(sub$y, sub[[pair[2]]])
    b <- paired_boot(lm - lk)
    cat(sprintf("  %-16s | Mod=%.5f | BF=%.5f | dLL=%+.5f | 95%% CI [%+.5f, %+.5f] | p_boot=%.4f | Brier=%.5f (BF=%.5f)\n",
                pair[1], mean(lm), mean(lk), b$mean, b$lo, b$hi, b$p_boot,
                mean(brier_bin(sub$y, sub[[pair[2]]])), mean(brier_bin(sub$y, sub$bf_p_home))))
  }
}

cat("\n--- Per-Season MATCH_ODDS Breakdown (2022-2026) with Paired 95% CI (HuberOrtho vs Betfair) ---\n")
for (s in 2022:2026) {
  g <- j_mo_bin[season == s]
  if (nrow(g) == 0L) next
  lg <- ll_bin(g$y, g$pw_gam); lh <- ll_bin(g$y, g$pw_huber); lk <- ll_bin(g$y, g$bf_p_home)
  b <- paired_boot(lh - lk)
  cat(sprintf("  %d (n=%3d): GAM=%.5f | Huber=%.5f | BF=%.5f | Huber-BF=%+.5f [%+.5f, %+.5f] (p=%.4f)\n",
              s, nrow(g), mean(lg), mean(lh), mean(lk), b$mean, b$lo, b$hi, b$p_boot))
}

cat("\n================ HANDICAP CLOSING: PAIRED BOOTSTRAP 95% CIs (2027 FROZEN) ================\n")
for (window_lbl in c("ALL_2022_2026", "OOS_2023_2026", "HOLDOUT_2025_2026", "UNT_2026")) {
  sub <- switch(
    window_lbl,
    ALL_2022_2026     = j_hc_bin[season >= 2022L],
    OOS_2023_2026     = j_hc_bin[season >= 2023L],
    HOLDOUT_2025_2026 = j_hc_bin[season >= 2025L],
    UNT_2026          = j_hc_bin[season == 2026L]
  )
  cat(sprintf("--- %s (n=%d) ---\n", window_lbl, nrow(sub)))
  lk <- ll_bin(sub$y_hc, sub$bf_hc_p_home)
  p_gam_hc   <- 1.0 - stats::pnorm((-sub$hc_line_home - sub$pm_gam) / 33.5)
  p_huber_hc <- 1.0 - stats::pnorm((-sub$hc_line_home - sub$pm_huber) / sub$msd_huber)
  p_huber36  <- 1.0 - stats::pnorm((-sub$hc_line_home - sub$pm_huber) / 36.0)
  for (pair in list(list("GAM_Base_sd33.5", p_gam_hc), list("Live_Huber_msd", p_huber_hc), list("Live_Huber_sd36", p_huber36))) {
    lm <- ll_bin(sub$y_hc, pair[[2]])
    b <- paired_boot(lm - lk)
    cat(sprintf("  %-16s | Mod=%.5f | BF=%.5f | dLL=%+.5f | 95%% CI [%+.5f, %+.5f] | p_boot=%.4f\n",
                pair[[1]], mean(lm), mean(lk), b$mean, b$lo, b$hi, b$p_boot))
  }
}

cat("\n--- Per-Season HANDICAP Breakdown (2022-2026, Live_Huber_msd vs Betfair) ---\n")
for (s in 2022:2026) {
  g <- j_hc_bin[season == s]
  if (nrow(g) == 0L) next
  ph <- 1.0 - stats::pnorm((-g$hc_line_home - g$pm_huber) / g$msd_huber)
  lh <- ll_bin(g$y_hc, ph); lk <- ll_bin(g$y_hc, g$bf_hc_p_home)
  b <- paired_boot(lh - lk)
  cat(sprintf("  %d (n=%3d): Huber=%.5f | BF=%.5f | Huber-BF=%+.5f [%+.5f, %+.5f] (p=%.4f)\n",
              s, nrow(g), mean(lh), mean(lk), b$mean, b$lo, b$hi, b$p_boot))
}
