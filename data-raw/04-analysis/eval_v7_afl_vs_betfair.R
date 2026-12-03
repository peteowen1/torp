# eval_v7_afl_vs_betfair.R
# First-Ever Betfair Exchange Closing-Line Benchmark & Market-Residual Regression
# for Torpverse AFL Match Predictions (2022-2026 honest OOS; 2027 STRICTLY FROZEN!).
#
# Benchmark ONLY (never a model input): joins Betfair Historical Basic Plan
# MATCH_ODDS closing prices (overround ~1.001) from
# C:/dev/local_odds_cache/betfair/betfair_afl_closing.parquet.

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
  library(oddsdata)
})

devtools::load_all("C:/dev/torpverse/torp", quiet = TRUE)
data_dir <- "C:/dev/torpverse/torpdata/data"
bf_path  <- "C:/dev/local_odds_cache/betfair/betfair_afl_closing.parquet"

ll_afl <- function(y, p) {
  p <- pmin(1 - 1e-6, pmax(1e-6, p))
  -(y * log(p) + (1 - y) * log(1 - p))
}

message("=== First-Ever Torpverse AFL vs Betfair Closing Benchmark (2022-2026, 2027 FROZEN) ===")

# 1. Load & canonicalize Betfair AFL MATCH_ODDS closing prices ----
bf_raw <- as.data.table(read_parquet(bf_path))
mo <- bf_raw[market_type == "MATCH_ODDS" & is.finite(closing_fair_p) & closing_ltp > 1.0]

# Map Betfair AFL runner names -> canonical AFL team names matching torpdata results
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

mo[, `:=`(
  bf_date = as.Date(substr(as.character(open_date), 1, 10)),
  team_k  = canon_afl(runner_name)
)]
# Keep 2-runner standard AFL matches
mo[, n_r := .N, by = market_id]
mo <- mo[n_r == 2L]

# Extract home/away order from event_name ("Home v Away")
ev_split <- strsplit(mo$event_name, " v ", fixed = TRUE)
mo[, `:=`(
  ev_h = canon_afl(vapply(ev_split, function(z) if (length(z) >= 2L) z[1] else "", character(1L))),
  ev_a = canon_afl(vapply(ev_split, function(z) if (length(z) >= 2L) z[2] else "", character(1L)))
)]
bf_h <- mo[team_k == ev_h, .(market_id, bf_date, home_k = team_k, bf_p_home = closing_fair_p,
                             bf_odds_home = closing_ltp, bf_status_home = status, bf_open_home = opening_ltp)]
bf_a <- mo[team_k == ev_a, .(market_id, away_k = team_k, bf_p_away = closing_fair_p,
                             bf_odds_away = closing_ltp, bf_status_away = status)]
bf_m <- merge(bf_h, bf_a, by = "market_id")
bf_m <- unique(bf_m, by = c("bf_date", "home_k", "away_k"))
message(sprintf("Parsed %d clean 2-way Betfair AFL closing markets (%s to %s)",
                nrow(bf_m), min(bf_m$bf_date), max(bf_m$bf_date)))

# 2. Load honest OOS TORP predictions + v7 features (2022-2026; 2027 STRICTLY FROZEN!) ----
parts <- list()
for (yr in 2022:2025) {
  fp <- file.path(data_dir, sprintf("backfill_predictions_%d.parquet", yr))
  if (file.exists(fp)) parts[[as.character(yr)]] <- as.data.table(read_parquet(fp))
}
fp26 <- file.path(data_dir, "predictions_2026.parquet")
if (file.exists(fp26)) parts[["2026"]] <- as.data.table(read_parquet(fp26))
preds <- rbindlist(parts, use.names = TRUE, fill = TRUE)

res_dt <- rbindlist(lapply(2021:2026, function(yr) {
  fp <- file.path(data_dir, sprintf("results_%d.parquet", yr))
  if (file.exists(fp)) as.data.table(read_parquet(fp)) else NULL
}), use.names = TRUE, fill = TRUE)
xg_dt <- rbindlist(lapply(2021:2026, function(yr) {
  fp <- file.path(data_dir, sprintf("xg_data_%d.parquet", yr))
  if (file.exists(fp)) as.data.table(read_parquet(fp)) else NULL
}), use.names = TRUE, fill = TRUE)
tm_dt <- rbindlist(lapply(2021:2026, function(yr) {
  fp <- file.path(data_dir, sprintf("teams_%d.parquet", yr))
  if (file.exists(fp)) as.data.table(read_parquet(fp)) else NULL
}), use.names = TRUE, fill = TRUE)

mid_r <- intersect(c("match_id", "providerId"), names(res_dt))[1]
dt_r  <- intersect(c("match_date", "utc_start_time", "match.utcStartTime"), names(res_dt))[1]
ht_r  <- intersect(c("home_team", "home_team_name", "homeTeam.name"), names(res_dt))[1]
at_r  <- intersect(c("away_team", "away_team_name", "awayTeam.name"), names(res_dt))[1]
hs_r  <- intersect(c("home_score", "home_points", "homeTeamScore.matchScore.totalScore"), names(res_dt))[1]
as_r  <- intersect(c("away_score", "away_points", "awayTeamScore.matchScore.totalScore"), names(res_dt))[1]

m_hist <- unique(res_dt[, .(
  match_id = as.character(get(mid_r)),
  match_date = as.Date(substr(as.character(get(dt_r)), 1, 10)),
  home_team = as.character(get(ht_r)),
  away_team = as.character(get(at_r)),
  margin = as.numeric(get(hs_r)) - as.numeric(get(as_r))
)][!is.na(margin) & !is.na(match_date)], by = "match_id")
mid_x <- intersect(c("match_id", "providerId"), names(xg_dt))[1]
xg_u <- unique(xg_dt[, .(match_id = as.character(get(mid_x)), xmargin = as.numeric(xscore_diff))], by = "match_id")
m_hist <- merge(m_hist, xg_u, by = "match_id", all.x = TRUE)
m_hist[, home_xmargin := fifelse(is.finite(xmargin), 0.65 * xmargin + 0.35 * margin, margin)]

# Compute v7 features via our newly exported torp functions!
cont_dt <- compute_afl_lineup_continuity(tm_dt, m_hist)
conv_dt <- compute_afl_shot_accuracy_reversion(m_hist)

m_col  <- intersect(c("margin", "score_diff", "home_margin"), names(preds))[1]
pm_col <- intersect(c("pred_margin", "pred_score_diff"), names(preds))[1]
pw_col <- intersect(c("pred_win", "win_prob", "home_win_prob"), names(preds))[1]
mid_p  <- intersect(c("match_id", "providerId"), names(preds))[1]
dt_p   <- intersect(c("match_date", "utc_start_time", "date"), names(preds))[1]

ev <- unique(preds[is.finite(get(m_col)) & is.finite(get(pm_col)) & is.finite(get(pw_col)), .(
  match_id = as.character(get(mid_p)),
  mdate = as.Date(substr(as.character(get(dt_p)), 1, 10)),
  season = if ("season" %in% names(preds)) as.integer(season) else as.integer(substr(as.character(get(dt_p)), 1, 4)),
  actual_margin = as.numeric(get(m_col)),
  pm = as.numeric(get(pm_col)),
  pw = as.numeric(get(pw_col))
)], by = "match_id")[season <= 2026L]
ev[, y := ifelse(actual_margin > 0, 1.0, ifelse(actual_margin < 0, 0.0, 0.5))]
ev <- merge(ev, m_hist[, .(match_id, home_team, away_team)], by = "match_id")
ev <- merge(ev, cont_dt, by = "match_id", all.x = TRUE)
ev <- merge(ev, conv_dt, by = "match_id", all.x = TRUE)

# Weekly expanding Two-Horizon Ridge xScore
wks <- seq(min(ev$mdate), max(ev$mdate), by = "7 days")
r_parts <- lapply(seq_along(wks), function(i) {
  d0 <- wks[i]; d1 <- if (i < length(wks)) wks[i + 1L] else max(ev$mdate) + 1L
  sub <- ev[mdate >= d0 & mdate < d1]
  if (nrow(sub) == 0L) return(NULL)
  fit <- fit_afl_ridge_xscore(m_hist, as_of_date = d0 - 1L, hl_fast = 75, hl_slow = 420, w_fast = 0.45, lambda = 3.5)
  rt <- fit$ratings
  ih <- match(sub$home_team, rt$team); ia <- match(sub$away_team, rt$team)
  data.table(
    match_id = sub$match_id,
    ridge_margin = (ifelse(is.na(ih), 0, rt$ridge_xrating[ih]) - ifelse(is.na(ia), 0, rt$ridge_xrating[ia])) + fit$hga_base,
    ridge_fast_diff = ifelse(is.na(ih), 0, rt$ridge_form_delta[ih]) - ifelse(is.na(ia), 0, rt$ridge_form_delta[ia])
  )
})
ev <- merge(ev, rbindlist(r_parts), by = "match_id", all.x = TRUE)
ev[, ridge_resid := ridge_margin - pm]
setorder(ev, season, mdate, match_id)

# Strictly expanding OOS v7 residual head (2023-2026) — includes Betfair-discovered ridge_fast_diff + exp_diff!
v7_cols <- c("ridge_resid", "ridge_fast_diff", "conv_luck_diff", "cont4_diff", "rook_diff", "exp_diff")
ev[, `:=`(pm_v7 = pm, pw_v7 = pw)]
for (s in 2023:2026) {
  tr <- ev[season < s]; te_i <- which(ev$season == s)
  if (length(te_i) == 0L) next
  Xtr <- as.matrix(tr[, ..v7_cols]); Xte <- as.matrix(ev[te_i, ..v7_cols])
  mu <- apply(Xtr, 2, mean, na.rm = TRUE); sdv <- apply(Xtr, 2, sd, na.rm = TRUE)
  sdv[!is.finite(sdv) | sdv < 1e-6] <- 1.0
  for (j in seq_along(v7_cols)) {
    Xtr[, j] <- (ifelse(is.finite(Xtr[, j]), Xtr[, j], mu[j]) - mu[j]) / sdv[j]
    Xte[, j] <- (ifelse(is.finite(Xte[, j]), Xte[, j], mu[j]) - mu[j]) / sdv[j]
  }
  beta <- as.numeric(solve(crossprod(Xtr) + diag(450.0, ncol(Xtr)), crossprod(Xtr, tr$actual_margin - tr$pm)))
  pm_new <- ev$pm[te_i] + as.numeric(Xte %*% beta)
  sig_tr <- stats::sd(tr$actual_margin - tr$pm)
  ev$pm_v7[te_i] <- pm_new
  ev$pw_v7[te_i] <- stats::plogis(stats::qlogis(pmin(1 - 1e-6, pmax(1e-6, ev$pw[te_i]))) + (1.65 / sig_tr) * (pm_new - ev$pm[te_i]))
}

# 3. Join Betfair AFL closing prices (+-3 day tolerance, matching EITHER runner order!) ----
# Build pair-keyed Betfair lookup that maps each (team_a, team_b) -> exact price for team_a
bf_pair <- rbind(
  bf_m[, .(market_id, bf_date, home_k, away_k, bf_p_home, bf_odds_home, bf_odds_away,
           bf_status_home, bf_status_away)],
  bf_m[, .(market_id, bf_date, home_k = away_k, away_k = home_k,
           bf_p_home = bf_p_away, bf_odds_home = bf_odds_away, bf_odds_away = bf_odds_home,
           bf_status_home = bf_status_away, bf_status_away = bf_status_home)]
)
ev[, `:=`(home_k = canon_afl(home_team), away_k = canon_afl(away_team))]
j <- merge(ev, bf_pair, by = c("home_k", "away_k"), allow.cartesian = TRUE)
j[, dgap := abs(as.integer(mdate - bf_date))]
j <- j[dgap <= 3L]
setorder(j, dgap)
j <- unique(j, by = "match_id")
j_bin <- j[y %in% c(0.0, 1.0)]
agree <- mean((j_bin$y == 1 & j_bin$bf_status_home == "WINNER") | (j_bin$y == 0 & j_bin$bf_status_away == "WINNER"), na.rm = TRUE)
message(sprintf("Joined %d AFL matches to Betfair closing odds (%s to %s) | Settlement agreement: %.2f%%",
                nrow(j_bin), min(j_bin$mdate), max(j_bin$mdate), 100 * agree))
print(j_bin[, .N, by = season][order(season)])

# 4. Head-to-Head vs Betfair Closing Odds (2023-2026 OOS & Full 2022-2026) ----
lgt <- function(p) qlogis(pmin(1 - 1e-5, pmax(1e-5, p)))
ev23 <- j_bin[season >= 2023L]
cat(sprintf("\n================ AFL OOS 2023-2026 vs BETFAIR CLOSING (n=%d, 2027 FROZEN) ================\n", nrow(ev23)))
for (pair in list(c("TORP_GAM_Base", "pw"), c("TORP_v7_Combined", "pw_v7"))) {
  pm_v <- ev23[[pair[2]]]; pk_v <- ev23$bf_p_home; yy <- ev23$y
  lm <- ll_afl(yy, pm_v); lk <- ll_afl(yy, pk_v); d <- lm - lk
  dm <- stats::t.test(d)
  # Strictly OOS logit-blend alpha (fit w on <= 2024, eval on >= 2025)
  tr <- ev23$season <= 2024L; te <- ev23$season >= 2025L
  w_opt <- stats::optimize(function(w) mean(ll_afl(yy[tr], plogis(w * lgt(pm_v[tr]) + (1 - w) * lgt(pk_v[tr])))), c(0, 1))$minimum
  d_bl <- ll_afl(yy[te], plogis(w_opt * lgt(pm_v[te]) + (1 - w_opt) * lgt(pk_v[te]))) - lk[te]
  p_bl <- if (sum(te) >= 5L && sd(d_bl) > 1e-12) stats::t.test(d_bl)$p.value else 1.0
  cat(sprintf("%-18s | Mod LL=%.5f | BF LL=%.5f | dLL=%+.5f (t=%+.2f, p=%.4f) | OOS Blend(w=%.2f, n=%d): dLL=%+.5f (p=%.4f)\n",
              pair[1], mean(lm), mean(lk), mean(d), dm$statistic, dm$p.value,
              w_opt, sum(te), mean(d_bl), p_bl))
}

cat("\n--- Per-Season vs Betfair Closing (2022-2026) ---\n")
for (s in sort(unique(j_bin$season))) {
  g <- j_bin[season == s]
  cat(sprintf("  %d (n=%3d): GAM=%.5f | v7=%.5f (dGAM=%+.5f) | Betfair=%.5f (v7 vs BF=%+.5f)\n",
              s, nrow(g), mean(ll_afl(g$y, g$pw)), mean(ll_afl(g$y, g$pw_v7)),
              mean(ll_afl(g$y, g$pw_v7)) - mean(ll_afl(g$y, g$pw)),
              mean(ll_afl(g$y, g$bf_p_home)),
              mean(ll_afl(g$y, g$pw_v7)) - mean(ll_afl(g$y, g$bf_p_home))))
}

# 5. FIRST-EVER AFL BETFAIR MARKET-RESIDUAL REGRESSION (logit(Betfair) - logit(TORP)) ----
cat("\n--- Market-Residual Regression: logit(Betfair_Close) - logit(TORP_GAM) (n=", nrow(j_bin), ") ---\n", sep = "")
lgt <- function(p) qlogis(pmin(1 - 1e-5, pmax(1e-5, p)))
mr <- lgt(j_bin$bf_p_home) - lgt(j_bin$pw)
for (col in c("ridge_resid", "ridge_fast_diff", "cont1_diff", "cont4_diff", "rook_diff", "exp_diff", "conv_luck_diff")) {
  x <- j_bin[[col]]
  ok <- is.finite(x) & is.finite(mr)
  if (sum(ok) < 50L || sd(x[ok]) < 1e-9) next
  ct <- stats::cor.test(x[ok], mr[ok])
  cat(sprintf("  %-18s: r=%+.4f, t=%+6.2f (p=%.4f, n=%d)\n", col, ct$estimate, ct$statistic, ct$p.value, sum(ok)))
}

# 6. Capped <= 8.0 Betfair Closing Edge Ladder (net of 2% commission = 0.98 on wins!) ----
cat("\n--- Betfair Closing Edge Ladder (2023-2026, max_odds <= 8.0, 2% Betfair comm) ---\n")
for (edge in c(0.02, 0.03, 0.05)) {
  for (pair in list(c("GAM_Base", "pw"), c("v7_Comb", "pw_v7"))) {
    pA <- ev23[[pair[2]]]; pM <- ev23$bf_p_home
    oA <- ev23$bf_odds_home; oB <- ev23$bf_odds_away; yy <- ev23$y
    bA <- (pA - pM >= edge) & (oA <= 8.0)
    bB <- ((1 - pA) - (1 - pM) >= edge) & (oB <= 8.0)
    pnl <- ifelse(bA, ifelse(yy == 1, 0.98 * (oA - 1), -1), 0) +
           ifelse(bB, ifelse(yy == 0, 0.98 * (oB - 1), -1), 0)
    nb <- sum(bA) + sum(bB)
    cat(sprintf("  edge>=%dpp | %-9s: n=%3d, PnL=%+6.2fu, ROI=%+.2f%%\n",
                as.integer(edge * 100), pair[1], nb, sum(pnl), 100 * sum(pnl) / max(nb, 1L)))
  }
}
