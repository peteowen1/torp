# eval_v7_afl_creative.R
# Round 2 Torpverse AFL v7 Creative Features Evaluation
# Strictly expanding-window OOS (2023-2026; 2027 STRICTLY FROZEN!).
# Tests orthogonal outside-the-box AFL signals on top of TORP's production GAM margin & WP:
#   1. Two-Horizon Schedule-Adjusted Matrix-Free Ridge xScore (round 1 winner: -0.12 MAE)
#   2. Shot-Accuracy Mean-Reversion: lagged EWMA(actual_margin - xscore_margin)
#   3. Named-23 Lineup Continuity & Cohesion: week-over-week overlap + 4-game stability
#      + low-experience player share from teams_2021..2026.parquet
#   4. Short-Break Recovery (<= 5 days) & Rest-Days Differential from results_2021..2026.parquet
# Evaluates strictly OOS via regularized ridge/linear residual meta-head on (margin, WP),
# plus per-season checks and Squiggle market comparison where available.

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
})

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/torpverse/torp"
devtools::load_all(pkg_root, quiet = TRUE)
data_dir <- "C:/dev/torpverse/torpdata/data"

ll_afl <- function(y, p) {
  p <- pmin(1 - 1e-6, pmax(1e-6, p))
  -mean(y * log(p) + (1 - y) * log(1 - p))
}
bits_afl <- function(y, p) {
  p <- pmin(1 - 1e-6, pmax(1e-6, p))
  mean(1 + y * log2(p) + (1 - y) * log2(1 - p))
}

message("=== Round 2 Torpverse AFL v7 Creative Features Evaluation (2027 FROZEN) ===")

# 1. Load honest OOS predictions (2022-2025 backfill + 2026 live locked) ----
parts <- list()
for (yr in 2022:2025) {
  fp <- file.path(data_dir, sprintf("backfill_predictions_%d.parquet", yr))
  if (file.exists(fp)) parts[[as.character(yr)]] <- as.data.table(read_parquet(fp))
}
fp26 <- file.path(data_dir, "predictions_2026.parquet")
if (file.exists(fp26)) parts[["2026"]] <- as.data.table(read_parquet(fp26))
preds <- rbindlist(parts, use.names = TRUE, fill = TRUE)

# Load results (2021-2026), xg_data (2021-2026), and named-23 teams (2021-2026)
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

# Normalize match table from results + xg_data
mid_r <- intersect(c("match_id", "providerId"), names(res_dt))[1]
dt_r  <- intersect(c("match_date", "utc_start_time", "match.utcStartTime"), names(res_dt))[1]
ht_r  <- intersect(c("home_team", "home_team_name", "homeTeam.name"), names(res_dt))[1]
at_r  <- intersect(c("away_team", "away_team_name", "awayTeam.name"), names(res_dt))[1]
hs_r  <- intersect(c("home_score", "home_points", "homeTeamScore.matchScore.totalScore"), names(res_dt))[1]
as_r  <- intersect(c("away_score", "away_points", "awayTeamScore.matchScore.totalScore"), names(res_dt))[1]

m_hist <- res_dt[, .(
  match_id   = as.character(get(mid_r)),
  match_date = as.Date(substr(as.character(get(dt_r)), 1, 10)),
  home_team  = as.character(get(ht_r)),
  away_team  = as.character(get(at_r)),
  margin     = as.numeric(get(hs_r)) - as.numeric(get(as_r))
)]
m_hist <- unique(m_hist[!is.na(margin) & !is.na(match_date)], by = "match_id")
m_hist[, season := as.integer(format(match_date, "%Y"))]

# Join xscore_diff from xg_data
mid_x <- intersect(c("match_id", "providerId"), names(xg_dt))[1]
if (!is.na(mid_x) && "xscore_diff" %in% names(xg_dt)) {
  xg_u <- unique(xg_dt[, .(match_id = as.character(get(mid_x)), xmargin = as.numeric(xscore_diff))], by = "match_id")
  m_hist <- merge(m_hist, xg_u, by = "match_id", all.x = TRUE)
} else {
  m_hist[, xmargin := NA_real_]
}
setorder(m_hist, match_date, match_id)

# 2. Creative Feature Family A: Shot-Accuracy Mean-Reversion & Short-Break Rest ----
message("1. Computing Shot-Accuracy Mean-Reversion & Rest/Short-Break features...")
tm_long <- rbind(
  m_hist[, .(match_id, match_date, team = home_team, is_home = 1L, m = margin, xm = xmargin)],
  m_hist[, .(match_id, match_date, team = away_team, is_home = 0L, m = -margin, xm = -xmargin)]
)
setorder(tm_long, team, match_date, match_id)
tm_long[, conv_res := fifelse(is.finite(xm) & is.finite(m), m - xm, NA_real_)]

ewma_lag <- function(x, alpha = 0.22) {
  n <- length(x); out <- rep(NA_real_, n); acc <- 0; cnt <- 0L
  for (i in seq_len(n)) {
    if (cnt >= 3L) out[i] <- acc
    v <- x[i]
    if (is.finite(v)) {
      cnt <- cnt + 1L
      a <- if (cnt < 5L) 1 / cnt else alpha
      acc <- if (cnt == 1L) v else (1 - a) * acc + a * v
    }
  }
  out
}

tm_long[, `:=`(
  rest_days  = pmin(21, pmax(4, as.numeric(match_date - shift(match_date, 1L)))),
  conv_luck  = ewma_lag(conv_res, 0.22),
  xg_form    = ewma_lag(xm, 0.22)
), by = team]
tm_long[, short_break := as.numeric(!is.na(rest_days) & rest_days <= 5.5)]

h_f <- tm_long[is_home == 1L, .(match_id, h_rest = rest_days, h_sb = short_break, h_cluck = conv_luck, h_xgf = xg_form)]
a_f <- tm_long[is_home == 0L, .(match_id, a_rest = rest_days, a_sb = short_break, a_cluck = conv_luck, a_xgf = xg_form)]

# 3. Creative Feature Family B: Named-23 Lineup Continuity & Debutant Share ----
message("2. Computing Named-23 Lineup Continuity, 4-Match Stability & Rookie Share...")
tm_u <- unique(tm_dt[, .(match_id = as.character(match_id), team_name = as.character(team_name),
                         team_type = tolower(as.character(team_type)), player_id = as.character(player_id))])
tm_u <- merge(tm_u, m_hist[, .(match_id, match_date)], by = "match_id", all.x = FALSE)
setorder(tm_u, team_name, match_date, match_id)

# Compute strictly causal per-team lineup continuity + player experience
# First: strictly prior appearances per player
p_apps <- unique(tm_u[, .(player_id, match_date, match_id)])
setorder(p_apps, player_id, match_date, match_id)
p_apps[, prior_games := seq_len(.N) - 1L, by = player_id]
tm_u <- merge(tm_u, p_apps[, .(player_id, match_id, prior_games)], by = c("player_id", "match_id"), all.x = TRUE)

# Per (team_name, match_id) ordered by match_date: overlap with prev 1 match & prev 4 matches
team_matches <- unique(tm_u[, .(team_name, match_date, match_id, team_type)])
setorder(team_matches, team_name, match_date, match_id)
roster_map <- split(tm_u$player_id, paste(tm_u$team_name, tm_u$match_id, sep = "|"))
rk_agg <- tm_u[, .(rookie_share = mean(prior_games < 10L), med_exp = stats::median(as.numeric(prior_games))),
               by = .(team_name, match_id)]

cont_list <- lapply(split(team_matches, team_matches$team_name), function(sub) {
  n <- nrow(sub)
  c1 <- rep(NA_real_, n)
  c4 <- rep(NA_real_, n)
  prev_sets <- vector("list", n)
  for (i in seq_len(n)) {
    key <- paste(sub$team_name[i], sub$match_id[i], sep = "|")
    cur <- roster_map[[key]]
    prev_sets[[i]] <- cur
    if (i >= 2L && length(cur) > 0L) {
      c1[i] <- mean(cur %in% prev_sets[[i - 1L]])
      w_idx <- max(1L, i - 4L):(i - 1L)
      c4[i] <- mean(vapply(w_idx, function(j) mean(cur %in% prev_sets[[j]]), numeric(1L)))
    }
  }
  data.table(match_id = sub$match_id, team_name = sub$team_name, team_type = sub$team_type,
             cont1 = c1, cont4 = c4)
})
cont_dt <- merge(rbindlist(cont_list), rk_agg, by = c("team_name", "match_id"), all.x = TRUE)
h_c <- cont_dt[team_type == "home", .(match_id, h_cont1 = cont1, h_cont4 = cont4, h_rook = rookie_share, h_exp = med_exp)]
a_c <- cont_dt[team_type == "away", .(match_id, a_cont1 = cont1, a_cont4 = cont4, a_rook = rookie_share, a_exp = med_exp)]

# 4. Two-Horizon Schedule-Adjusted Ridge xScore (weekly expanding) ----
message("3. Computing Two-Horizon Schedule-Adjusted Ridge xScore (2022-2026)...")
m_col  <- intersect(c("margin", "score_diff", "home_margin"), names(preds))[1]
pm_col <- intersect(c("pred_margin", "pred_score_diff"), names(preds))[1]
pw_col <- intersect(c("pred_win", "win_prob", "home_win_prob"), names(preds))[1]
mid_p  <- intersect(c("match_id", "providerId"), names(preds))[1]
dt_p   <- intersect(c("match_date", "utc_start_time", "date"), names(preds))[1]

ev <- preds[is.finite(get(m_col)) & is.finite(get(pm_col)) & is.finite(get(pw_col))]
ev[, `:=`(
  match_id = as.character(get(mid_p)),
  mdate    = as.Date(substr(as.character(get(dt_p)), 1, 10)),
  season   = if ("season" %in% names(ev)) as.integer(season) else as.integer(substr(as.character(get(dt_p)), 1, 4)),
  actual_margin = as.numeric(get(m_col)),
  pm = as.numeric(get(pm_col)),
  pw = as.numeric(get(pw_col)),
  y  = ifelse(as.numeric(get(m_col)) > 0, 1.0, ifelse(as.numeric(get(m_col)) < 0, 0.0, 0.5))
)]
# Strict 2027 freeze guard!
ev <- ev[season <= 2026L]
ev <- unique(ev, by = "match_id")
for (cc in intersect(c("home_team", "away_team"), names(ev))) ev[, (cc) := NULL]
ev <- merge(ev, m_hist[, .(match_id, home_team, away_team)], by = "match_id", all.x = TRUE)
ev <- merge(ev, h_f, by = "match_id", all.x = TRUE)
ev <- merge(ev, a_f, by = "match_id", all.x = TRUE)
ev <- merge(ev, h_c, by = "match_id", all.x = TRUE)
ev <- merge(ev, a_c, by = "match_id", all.x = TRUE)

# Blend 65% xScore + 35% actual margin as home_xmargin for Ridge xScore
m_hist[, home_xmargin := fifelse(is.finite(xmargin), 0.65 * xmargin + 0.35 * margin, margin)]

# Weekly expanding Ridge xScore
d_min <- min(ev$mdate, na.rm = TRUE); d_max <- max(ev$mdate, na.rm = TRUE)
wks <- seq(d_min, d_max, by = "7 days")
r_parts <- vector("list", length(wks))
for (i in seq_along(wks)) {
  d0 <- wks[i]; d1 <- if (i < length(wks)) wks[i + 1L] else d_max + 1L
  sub <- ev[mdate >= d0 & mdate < d1]
  if (nrow(sub) == 0L) next
  fit <- fit_afl_ridge_xscore(m_hist, as_of_date = d0 - 1L,
                              hl_fast = 75, hl_slow = 420, w_fast = 0.45, lambda = 3.5)
  rt <- fit$ratings
  ih <- match(sub$home_team, rt$team); ia <- match(sub$away_team, rt$team)
  th_h <- ifelse(is.na(ih), 0, rt$ridge_xrating[ih]); th_a <- ifelse(is.na(ia), 0, rt$ridge_xrating[ia])
  fd_h <- ifelse(is.na(ih), 0, rt$ridge_form_delta[ih]); fd_a <- ifelse(is.na(ia), 0, rt$ridge_form_delta[ia])
  r_parts[[i]] <- data.table(
    match_id = sub$match_id,
    ridge_margin = (th_h - th_a) + fit$hga_base,
    ridge_fast_diff = fd_h - fd_a
  )
}
ev <- merge(ev, rbindlist(r_parts), by = "match_id", all.x = TRUE)

ev[, `:=`(
  rest_diff   = h_rest - a_rest,
  sb_diff     = h_sb - a_sb,
  cluck_diff  = h_cluck - a_cluck,
  cont1_diff  = h_cont1 - a_cont1,
  cont4_diff  = h_cont4 - a_cont4,
  rook_diff   = h_rook - a_rook,
  exp_diff    = log1p(pmax(0, h_exp)) - log1p(pmax(0, a_exp)),
  ridge_resid = ridge_margin - pm
)]
setorder(ev, season, mdate, match_id)

# 5. Strictly Expanding Residual Diagnostics & OOS Ablation (2023-2026, n=783) ----
cat("\n--- Univariate Residual Correlations vs (actual_margin - TORP_GAM_pm) on 2022-2026 (n=", nrow(ev), ") ---\n", sep = "")
m_res <- ev$actual_margin - ev$pm
for (col in c("ridge_resid", "ridge_fast_diff", "cluck_diff", "rest_diff", "sb_diff",
              "cont1_diff", "cont4_diff", "rook_diff", "exp_diff")) {
  x <- ev[[col]]
  ok <- is.finite(x) & is.finite(m_res)
  if (sum(ok) < 100L || sd(x[ok]) < 1e-9) next
  ct <- stats::cor.test(x[ok], m_res[ok])
  cat(sprintf("  %-18s: r=%+.4f, t=%+5.2f (p=%.4f, n=%d)\n", col, ct$estimate, ct$statistic, ct$p.value, sum(ok)))
}

# Strictly expanding OOS ridge-regularized linear residual correction (seasons 2023..2026)
eval_ridge_residual <- function(cols, lam_r = 200.0, label = "arm") {
  p_m <- rep(NA_real_, nrow(ev))
  p_w <- rep(NA_real_, nrow(ev))
  for (s in 2023:2026) {
    tr <- ev[season < s]
    te_i <- which(ev$season == s)
    if (length(te_i) == 0L) next
    if (length(cols) == 0L) {
      p_m[te_i] <- ev$pm[te_i]
      p_w[te_i] <- ev$pw[te_i]
      next
    }
    Xtr <- as.matrix(tr[, ..cols])
    Xte <- as.matrix(ev[te_i, ..cols])
    # Zero-mean standardize using train-only stats; impute NA with 0 (neutral diff)
    mu <- apply(Xtr, 2, function(z) mean(z, na.rm = TRUE))
    sdv <- apply(Xtr, 2, function(z) sd(z, na.rm = TRUE))
    sdv[!is.finite(sdv) | sdv < 1e-6] <- 1.0
    for (j in seq_along(cols)) {
      Xtr[, j] <- (ifelse(is.finite(Xtr[, j]), Xtr[, j], mu[j]) - mu[j]) / sdv[j]
      Xte[, j] <- (ifelse(is.finite(Xte[, j]), Xte[, j], mu[j]) - mu[j]) / sdv[j]
    }
    y_res <- tr$actual_margin - tr$pm
    beta <- as.numeric(solve(crossprod(Xtr) + diag(lam_r, ncol(Xtr)), crossprod(Xtr, y_res)))
    pm_new <- ev$pm[te_i] + as.numeric(Xte %*% beta)
    p_m[te_i] <- pm_new

    # Map margin shift cleanly onto GAM log-odds (preserving GAM m5 baseline + delta!)
    sig_tr <- stats::sd(tr$actual_margin - tr$pm)
    # Logistic slope ~ 1.65 / sig_tr
    slope <- 1.65 / sig_tr
    eta_gam <- stats::qlogis(pmin(1 - 1e-6, pmax(1e-6, ev$pw[te_i])))
    p_w[te_i] <- stats::plogis(eta_gam + slope * (pm_new - ev$pm[te_i]))
  }
  idx <- which(ev$season >= 2023L)
  mae <- mean(abs(ev$actual_margin[idx] - p_m[idx]))
  rmse <- sqrt(mean((ev$actual_margin[idx] - p_m[idx])^2))
  ll <- ll_afl(ev$y[idx], p_w[idx])
  bts <- bits_afl(ev$y[idx], p_w[idx])
  d_mae <- mae - mean(abs(ev$actual_margin[idx] - ev$pm[idx]))
  d_ll  <- ll - ll_afl(ev$y[idx], ev$pw[idx])
  cat(sprintf("%-28s (n=%3d) | MAE=%.3f (%+.3f) | RMSE=%.3f | LL=%.5f (%+.5f) | Bits=%.4f\n",
              label, length(idx), mae, d_mae, rmse, ll, d_ll, bts))
  invisible(list(pm = p_m, pw = p_w))
}

cat("\n================ AFL OOS 2023-2026 ABLATION (2027 FROZEN) ================\n")
r0 <- eval_ridge_residual(character(0), label = "T0_TORP_GAM_Baseline")
r1 <- eval_ridge_residual(c("ridge_resid"), lam_r = 250, label = "T1_Plus_Ridge_xScore")
r2 <- eval_ridge_residual(c("cluck_diff"), lam_r = 250, label = "T2_Plus_ShotAcc_Reversion")
r3 <- eval_ridge_residual(c("cont1_diff", "cont4_diff", "rook_diff"), lam_r = 350, label = "T3_Plus_Lineup_Continuity")
r4 <- eval_ridge_residual(c("rest_diff", "sb_diff"), lam_r = 350, label = "T4_Plus_ShortBreak_Rest")
r5 <- eval_ridge_residual(c("ridge_resid", "cluck_diff", "cont1_diff", "rook_diff", "sb_diff"), lam_r = 400, label = "T5_Combined_v7_AFL")

# Per-season check on T0 vs T1 vs T5
cat("\n--- Per-Season Check (MAE & LogLoss): T0_Base vs T1_Ridge vs T5_Combined ---\n")
for (s in 2023:2026) {
  ii <- which(ev$season == s)
  cat(sprintf("  %d (n=%3d): MAE Base=%.2f | Ridge=%.2f | v7=%.2f || LL Base=%.4f | Ridge=%.4f | v7=%.4f\n",
              s, length(ii),
              mean(abs(ev$actual_margin[ii] - ev$pm[ii])),
              mean(abs(ev$actual_margin[ii] - r1$pm[ii])),
              mean(abs(ev$actual_margin[ii] - r5$pm[ii])),
              ll_afl(ev$y[ii], ev$pw[ii]),
              ll_afl(ev$y[ii], r1$pw[ii]),
              ll_afl(ev$y[ii], r5$pw[ii])))
}
