# Stat preds T3: time on ground (TOG) given he plays, walked forward by round.
#
# Plan: docs/plans/STAT-PREDS-PLAN.md (T3). Charter: docs/plans/STAT-PREDS-CHARTER.md.
# Rows walked with Pete first: docs/reviews/STAT-PREDS-T3-WALK-2026-11-28.md.
#
# The model, per row, is a mixture (Pete, 28 Nov: a separate early-exit chance):
#   - exit:   with chance p_exit he plays under EXIT_T of the game (injury,
#             concussion, subbed out). Learned by named slot and history band.
#             Its TOG is a normal truncated to [0, EXIT_T], one mean/sd pooled.
#   - normal: otherwise a normal truncated to [EXIT_T, 1], mean from a linear
#             model on the stat rating's expected TOG, his last game and last 3
#             games' TOG, slot and history; sd per slot.
#   - the named medical sub (arm "sub" only) has his own normal on [0, 1] and
#     no exit part: a low TOG is what a sub does.
#
# Two arms, identical except for one input:
#   - "sub":   named slot as on the final team sheet, SUB its own slot.
#   - "nosub": SUB folded into BENCH. Whether the sub is named by the decision
#              time T (0-4 days out) is NOT confirmed (looked: R/lineup_snapshots.R,
#              the match-model files; nothing either way). This arm is also the
#              only one that can run in 2026, which has no part-game sub coded.
# Baseline "rating": the stat rating's expected TOG as the mean, one pooled sd.
#
# Walk-forward (charter section 2): for each round reference date d, train on
# every row with match_date < d, predict that round. 2022-2025 are predicted
# (T4 trains on them and needs out-of-sample TOG on its training rows too);
# 2021 has no earlier season to train on and gets the rating fallback, flagged.
# 2026 is the untouched holdout: not loaded.
# Nothing here is tuned: EXIT_T = 0.5 is the walk's "under half the game", and
# the feature set is the one in the plan. Scores are reported for 2025 (the
# development season) and, for information only, 2022-2024.
#
# Output: data-raw/cache-stat-preds/tog_preds.parquet (one row per player-match,
# both arms' mixture parameters + the rating baseline) and tog_scores.csv,
# tog_calibration.csv. Nothing is published.
#
# Run: powershell.exe -Command 'Rscript "data-raw/09-stat-preds/03_fit_tog.R"'

suppressPackageStartupMessages({
  library(data.table)
})
say <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")
t_start <- Sys.time()

EXIT_T <- 0.5
# Evaluation season (charter: 2025 development, 2026 the holdout scored once with everything frozen).
# STATPREDS_EVAL=2026 loads 2026, walks forward into it, writes to cache-stat-preds-2026/ and refuses to retune.
EVAL <- as.integer(Sys.getenv("STATPREDS_EVAL", "2025")); stopifnot(EVAL %in% c(2025L, 2026L))
N_EVAL <- c(`2025` = 9931L, `2026` = 10028L)[[as.character(EVAL)]]
in_dir <- file.path("data-raw", "cache-stat-preds")
out_dir <- if (EVAL == 2025L) in_dir else file.path("data-raw", "cache-stat-preds-2026")
dir.create(out_dir, showWarnings = FALSE)
N_UPTO <- 48452L + if (EVAL == 2026L) 10028L else 0L   # rows in seasons 2021..EVAL
N_FROM23 <- 2L * 9931L + (EVAL == 2026L) * 9931L + N_EVAL   # rows in seasons 2023..EVAL
HOLDOUT <- EVAL + 1L
GRID <- seq(0, 1, by = 0.005)

ft <- as.data.table(arrow::read_parquet(file.path(in_dir, "features.parquet"),
  col_select = c("match_id", "player_id", "team", "season", "round", "match_date", "sr_ref_date",
                 "tog", "sr_cond_tog_rating", "lineup_position", "named_pos_group", "is_sub",
                 "games_before", "tog_last1", "tog_last3_mean")))
say("loaded features: ", nrow(ft), " rows")
ft <- ft[season < HOLDOUT]
stopifnot(nrow(ft) > 0, max(ft$season) < HOLDOUT)
say("after dropping the ", HOLDOUT, " holdout: ", nrow(ft), " rows, seasons ",
    paste(sort(unique(ft$season)), collapse = " "))

# Inputs ----
stopifnot(!anyNA(ft$tog), all(ft$tog >= 0 & ft$tog <= 1))
n_no_rating <- ft[is.na(sr_cond_tog_rating) | is.na(sr_ref_date), .N]
say("rows with no stat rating / reference date: ", n_no_rating)
stopifnot(n_no_rating == 0)
n_no_slot <- ft[is.na(named_pos_group), .N]
say("rows with no named slot: ", n_no_slot, " (given slot BENCH)")
ft[is.na(named_pos_group), named_pos_group := "BENCH"]
stopifnot(ft[, all(sr_ref_date <= match_date)])
refs_per_round <- ft[, .(n_ref = uniqueN(sr_ref_date)), by = .(season, round)]
say("rounds with more than one reference date: ", refs_per_round[n_ref > 1, .N],
    " (training rows are cut by date, so this is fine)")

ft[, hist_band := fcase(games_before == 0L, "0", games_before <= 4L, "1-4", default = "5+")]
ft[, `:=`(r  = sr_cond_tog_rating,
          l1 = fifelse(games_before == 0L | is.na(tog_last1), sr_cond_tog_rating, tog_last1),
          l3 = fifelse(games_before == 0L | !is.finite(tog_last3_mean), sr_cond_tog_rating, tog_last3_mean))]
stopifnot(!anyNA(ft$l1), !anyNA(ft$l3))
# Sub-rule era (AFL rules): medical-only sub 2021-2022 (came on in 39-55% of
# team-matches), tactical sub 2023-2025 (~98%), no sub from 2026 (23 named, 5 on
# the interchange). Bench exits rose from 2.4-3.4% to 4.4-5.6% across the switch,
# so the arm "subera" lets the exit chance, the TOG level and the sub's own TOG
# differ by era. An era with no training rows yet (2023 round 1, 2026 round 1)
# takes the latest era in training, and the row is flagged era_fallback.
ft[, era := fcase(season <= 2022L, "medical", season <= 2025L, "tactical", default = "none")]
ft[, slot_sub := named_pos_group]
ft[, slot_nosub := fifelse(named_pos_group == "SUB", "BENCH", named_pos_group)]

# Anchors (written before any fit): the T3 walk's 2025 numbers ----
a25 <- ft[season == 2025]
anchor <- list(n = nrow(a25), cor = cor(a25$r, a25$tog), mean_r = mean(a25$r), mean_tog = mean(a25$tog),
               sub_tog = a25[named_pos_group == "SUB", mean(tog)],
               starter_exit = a25[!named_pos_group %in% c("SUB", "BENCH"), mean(tog < EXIT_T)])
say(sprintf("anchor 2025: n %d, rating vs actual cor %.3f (walk 0.529), mean %.3f vs %.3f (walk 0.788 vs 0.783), sub TOG %.3f (walk 0.325), starters under half %.4f (walk 136/7776 = 0.0175)",
            anchor$n, anchor$cor, anchor$mean_r, anchor$mean_tog, anchor$sub_tog, anchor$starter_exit))
stopifnot(anchor$n == 9931L, abs(anchor$cor - 0.529) < 0.005, abs(anchor$mean_r - 0.788) < 0.002,
          abs(anchor$mean_tog - 0.783) < 0.002, abs(anchor$sub_tog - 0.325) < 0.002,
          abs(anchor$starter_exit - 136 / 7776) < 0.001)

# Truncated normal helpers ----
tn_mean <- function(mu, s, a, b) {
  al <- (a - mu) / s; be <- (b - mu) / s
  z <- pmax(pnorm(be) - pnorm(al), 1e-12)
  mu + s * (dnorm(al) - dnorm(be)) / z
}
tn_cdf <- function(x, mu, s, a, b) {  # x vector (grid), scalars mu/s
  pa <- pnorm(a, mu, s); pb <- pnorm(b, mu, s)
  pmin(pmax((pnorm(pmin(pmax(x, a), b), mu, s) - pa) / max(pb - pa, 1e-12), 0), 1)
}

# One fit + predict for one arm ----
fit_predict <- function(train, test, slot_col, with_sub, use_era = FALSE) {
  train <- copy(train); test <- copy(test)
  eras_tr <- unique(train$era)
  latest_era <- train$era[which.max(train$match_date)]
  test[, era_fallback := !era %in% eras_tr]
  test[era_fallback == TRUE, era := latest_era]
  multi_era <- use_era && length(eras_tr) >= 2
  train[, era := factor(era)]; test[, era := factor(era, levels = levels(train$era))]
  stopifnot(!anyNA(test$era))
  train[, slot := factor(get(slot_col))]; test[, slot := factor(get(slot_col), levels = levels(train$slot))]
  stopifnot(!anyNA(test$slot))
  is_s_tr <- if (with_sub) train$slot == "SUB" else rep(FALSE, nrow(train))
  is_s_te <- if (with_sub) test$slot == "SUB" else rep(FALSE, nrow(test))
  tr <- train[!is_s_tr]
  tr[, exit := as.integer(tog < EXIT_T)]
  tr[, slot := droplevels(slot)]
  te <- test[!is_s_te]
  te[, slot := factor(as.character(slot), levels = levels(tr$slot))]
  stopifnot(!anyNA(te$slot))

  # History band: with the 2021 training-row rule the earliest folds can hold only "5+"; a band the fit
  # has not seen goes to the nearest one it has, and a one-level band drops out of the formulas.
  hb_order <- c("0", "1-4", "5+")
  hb_seen <- intersect(hb_order, unique(tr$hist_band))
  near <- function(h) hb_seen[which.min(abs(match(hb_seen, hb_order) - match(h, hb_order)))]
  te[!hist_band %in% hb_seen, hist_band := vapply(hist_band, near, character(1))]
  hb_term <- if (length(hb_seen) >= 2) " + hist_band" else ""
  slot_term <- if (multi_era) "slot * era" else "slot"
  f_exit <- as.formula(paste0("exit ~ ", slot_term, hb_term))
  f_norm <- as.formula(paste0("tog ~ ", slot_term, hb_term, " + r + l1 + l3"))
  g_exit <- glm(f_exit, family = binomial(), data = tr)
  m_norm <- lm(f_norm, data = tr[exit == 0L])
  tn_rows <- tr[exit == 0L]
  tn_rows[, resid := tog - predict(m_norm, tn_rows)]
  sd_slot <- tn_rows[, .(sd_n = sd(resid)), by = slot]
  era_of <- function(dt) if (use_era) as.character(dt$era) else rep("all", nrow(dt))
  tr[, era_k := era_of(tr)]; te[, era_k := era_of(te)]
  ex <- tr[exit == 1L, .(mu = mean(tog), s = sd(tog)), by = era_k]
  stopifnot(all(te$era_k %in% ex$era_k))

  out <- data.table(row_id = te$row_id,
                    p_exit = as.numeric(predict(g_exit, te, type = "response")),
                    mu_exit = ex$mu[match(te$era_k, ex$era_k)], sd_exit = ex$s[match(te$era_k, ex$era_k)],
                    mu_norm = as.numeric(predict(m_norm, te)))
  out[, sd_norm := sd_slot$sd_n[match(as.character(te$slot), as.character(sd_slot$slot))]]
  out[, `:=`(lo_norm = EXIT_T, hi_norm = 1)]
  if (with_sub && any(is_s_te)) {
    trs <- train[is_s_tr]; tes <- test[is_s_te]
    sb <- trs[, .(mu = mean(tog), s = sd(tog)), by = .(era_k = era_of(trs))]
    k <- match(era_of(tes), sb$era_k)
    stopifnot(!anyNA(k))
    out <- rbind(out, data.table(row_id = tes$row_id, p_exit = 0, mu_exit = NA_real_, sd_exit = NA_real_,
                                 mu_norm = sb$mu[k], sd_norm = sb$s[k], lo_norm = 0, hi_norm = 1))
  }
  stopifnot(nrow(out) == nrow(test), !anyNA(out[, .(p_exit, mu_norm, sd_norm)]))
  out[, era_fallback := test$era_fallback[match(row_id, test$row_id)]]
  out
}

# Training-row rule (30 Nov): the table and the stat ratings both start in 2021, so a 2021 row with few
# "earlier games" is usually an established player seen for the first time (673 rows with none, averaging
# 14.5 disposals against 9.6 for real debutants in 2022-2025). Training rows must be from 2022 on or have
# at least 5 earlier games. Scored rows are never filtered.
# Walk forward ----
ft[, row_id := .I]
refs <- sort(unique(ft[season >= 2022L, sr_ref_date]))
say("walking forward over ", length(refs), " reference dates, 2022-2025")
preds <- vector("list", length(refs))
for (i in seq_along(refs)) {
  d <- refs[i]
  train <- ft[match_date < d & (season >= 2022L | games_before >= 5L)]
  test <- ft[sr_ref_date == d]
  stopifnot(nrow(train) > 5000, all(train$match_date < min(test$match_date)))
  pa <- fit_predict(train, test, "slot_sub", TRUE)
  pb <- fit_predict(train, test, "slot_nosub", FALSE)
  pc <- fit_predict(train, test, "slot_sub", TRUE, use_era = TRUE)
  sd_r <- sd(train$tog - train$r)
  setnames(pa, setdiff(names(pa), "row_id"), paste0("sub_", setdiff(names(pa), "row_id")))
  setnames(pb, setdiff(names(pb), "row_id"), paste0("nosub_", setdiff(names(pb), "row_id")))
  setnames(pc, setdiff(names(pc), "row_id"), paste0("subera_", setdiff(names(pc), "row_id")))
  pa[, sub_era_fallback := NULL]; pb[, nosub_era_fallback := NULL]
  preds[[i]] <- merge(merge(merge(pa, pb, by = "row_id"), pc, by = "row_id"), data.table(row_id = test$row_id, rating_sd = sd_r), by = "row_id")
  preds[[i]][, n_train := nrow(train)]
}
pr <- rbindlist(preds)
stopifnot(!anyDuplicated(pr$row_id))
say("predicted rows: ", nrow(pr), " of ", ft[season >= 2022L, .N], " in 2022-2025")
stopifnot(nrow(pr) == ft[season >= 2022L, .N])

res <- merge(ft[, .(row_id, match_id, player_id, team, season, round, match_date, sr_ref_date, tog, r,
                    named_pos_group, hist_band, games_before)], pr, by = "row_id", all.x = TRUE)
res[, t3_source := fifelse(season == 2021L, "rating_fallback", "walk_forward")]
# 2021: rating mean, sd pooled from 2021 itself (in sample; flagged, never scored)
sd21 <- res[season == 2021L, sd(tog - r)]
res[season == 2021L, rating_sd := sd21]

# Mixture mean and CRPS on a grid ----
mix_stats <- function(dt, arm) {
  p <- dt[[paste0(arm, "_p_exit")]]
  m_e <- tn_mean(dt[[paste0(arm, "_mu_exit")]], dt[[paste0(arm, "_sd_exit")]], 0, EXIT_T)
  m_e[p == 0] <- 0
  m_n <- tn_mean(dt[[paste0(arm, "_mu_norm")]], dt[[paste0(arm, "_sd_norm")]],
                 dt[[paste0(arm, "_lo_norm")]], dt[[paste0(arm, "_hi_norm")]])
  mean_ <- p * m_e + (1 - p) * m_n
  crps <- vapply(seq_len(nrow(dt)), function(k) {
    Fn <- tn_cdf(GRID, dt[[paste0(arm, "_mu_norm")]][k], dt[[paste0(arm, "_sd_norm")]][k],
                 dt[[paste0(arm, "_lo_norm")]][k], dt[[paste0(arm, "_hi_norm")]][k])
    Fe <- if (p[k] > 0) tn_cdf(GRID, dt[[paste0(arm, "_mu_exit")]][k], dt[[paste0(arm, "_sd_exit")]][k], 0, EXIT_T) else 0
    Fm <- p[k] * Fe + (1 - p[k]) * Fn
    sum((Fm - (GRID >= dt$tog[k]))^2) * diff(GRID)[1]
  }, numeric(1))
  list(mean = mean_, crps = crps)
}
sc <- res[t3_source == "walk_forward"]
say("scoring ", nrow(sc), " walk-forward rows")
for (arm in c("sub", "nosub", "subera")) {
  ms <- mix_stats(sc, arm)
  sc[, (paste0(arm, "_mean")) := ms$mean]; sc[, (paste0(arm, "_crps")) := ms$crps]
}
# Baseline: the rating itself is the mean; its distribution is a normal centred
# on it, censored to [0, 1] (mass outside piles on the ends), so it is not
# pulled off the rating the way truncation would pull it.
sc[, rating_mean := pmin(pmax(r, 0), 1)]
sc[, rating_crps := vapply(seq_len(.N), function(k) {
  Fr <- pnorm(GRID, r[k], rating_sd[k]); Fr[length(GRID)] <- 1
  sum((Fr - (GRID >= tog[k]))^2) * diff(GRID)[1]
}, numeric(1))]
stopifnot(!anyNA(sc[, .(sub_mean, nosub_mean, subera_mean, rating_mean, sub_crps, nosub_crps, subera_crps, rating_crps)]))
say("subera rows on the era fallback: ", sc[subera_era_fallback == TRUE, .N], " (", paste(sc[subera_era_fallback == TRUE, .N, by = season][, paste0(season, ": ", N)], collapse = ", "), ")")
res <- merge(res, sc[, .(row_id, sub_mean, nosub_mean, subera_mean, rating_mean)], by = "row_id", all.x = TRUE)
# One expected-TOG column on every row for T4 (2021: the rating, flagged by t3_source)
res[, `:=`(exp_tog_sub = fifelse(t3_source == "rating_fallback", pmin(pmax(r, 0), 1), sub_mean),
           exp_tog_nosub = fifelse(t3_source == "rating_fallback", pmin(pmax(r, 0), 1), nosub_mean),
           exp_tog_subera = fifelse(t3_source == "rating_fallback", pmin(pmax(r, 0), 1), subera_mean))]
stopifnot(!anyNA(res$exp_tog_sub), !anyNA(res$exp_tog_nosub), !anyNA(res$exp_tog_subera))

# Scores: MAE of the mean and CRPS (both lower is better), with n ----
sc[, sub_row := fifelse(named_pos_group == "SUB", "sub", "not sub")]
score_by <- function(by) {
  sc[, .(n = .N,
         mae_rating = mean(abs(rating_mean - tog)), mae_sub = mean(abs(sub_mean - tog)),
         mae_nosub = mean(abs(nosub_mean - tog)), mae_subera = mean(abs(subera_mean - tog)),
         crps_rating = mean(rating_crps), crps_sub = mean(sub_crps), crps_nosub = mean(nosub_crps), crps_subera = mean(subera_crps)),
     by = by]
}
scores <- rbind(score_by("season")[, cut := "all"],
                score_by(c("season", "sub_row"))[, cut := "sub_row"],
                score_by(c("season", "hist_band"))[, cut := "history"],
                score_by(c("season", "named_pos_group"))[, cut := "slot"], fill = TRUE)
setcolorder(scores, c("cut", "season", "sub_row", "hist_band", "named_pos_group"))
fwrite(scores, file.path(out_dir, "tog_scores.csv"))

# Paired 95% interval on the 2025 CRPS difference vs the rating, match bootstrap ----
set.seed(20261129)
boot_diff <- function(dt, col) {
  per_match <- dt[, .(d = sum(get(col) - rating_crps), n = .N), by = match_id]
  b <- replicate(2000, { k <- sample.int(nrow(per_match), replace = TRUE); sum(per_match$d[k]) / sum(per_match$n[k]) })
  c(est = sum(per_match$d) / sum(per_match$n), quantile(b, c(0.025, 0.975)))
}
s25 <- sc[season == EVAL]
for (arm in c("sub", "nosub", "subera")) for (grp in c("all", "not sub")) {
  dd <- if (grp == "all") s25 else s25[sub_row == "not sub"]
  bd <- boot_diff(dd, paste0(arm, "_crps"))
  say(sprintf("2025 CRPS, arm %s minus rating, %s rows (n %d): %+.5f [%+.5f, %+.5f]",
              arm, grp, nrow(dd), bd[1], bd[2], bd[3]))
}

for (grp in c("all", "not sub")) {
  dd <- if (grp == "all") s25 else s25[sub_row == "not sub"]
  per_match <- dd[, .(d = sum(subera_crps - sub_crps), n = .N), by = match_id]
  b <- replicate(2000, { k <- sample.int(nrow(per_match), replace = TRUE); sum(per_match$d[k]) / sum(per_match$n[k]) })
  say(sprintf("2025 CRPS, arm subera minus arm sub, %s rows (n %d): %+.5f [%+.5f, %+.5f]", grp, nrow(dd),
              sum(per_match$d) / sum(per_match$n), quantile(b, 0.025), quantile(b, 0.975)))
}

# Calibration: predicted mean vs actual by slot, history and predicted TOG band ----
s25[, band := cut(nosub_mean, c(0, 0.6, 0.8, 1), labels = c("under 60%", "60-80%", "over 80%"), include.lowest = TRUE)]
cal_by <- function(cut_name, lev) {
  s25[, level := as.character(lev)]
  s25[, .(n = .N, actual = mean(tog), rating = mean(rating_mean), sub = mean(sub_mean), nosub = mean(nosub_mean),
          actual_exit = mean(tog < EXIT_T), actual_exit_not_sub = mean(tog[named_pos_group != "SUB"] < EXIT_T),
          n_exit_not_sub = sum(tog[named_pos_group != "SUB"] < EXIT_T), sub_p_exit = mean(sub_p_exit[named_pos_group != "SUB"]), nosub_p_exit = mean(nosub_p_exit), subera_p_exit = mean(subera_p_exit[named_pos_group != "SUB"]),
          subera = mean(subera_mean)),
      by = level][, cut := cut_name][order(level)]
}
cal <- rbind(cal_by("slot", s25$named_pos_group), cal_by("history", s25$hist_band),
             cal_by("nosub band", s25$band))
setcolorder(cal, "cut")
fwrite(cal, file.path(out_dir, "tog_calibration.csv"))

# Write ----
stopifnot(nrow(res) == nrow(ft), res[t3_source == "walk_forward", !anyNA(nosub_mean)])
arrow::write_parquet(res, file.path(out_dir, "tog_preds.parquet"))
say("wrote ", file.path(out_dir, "tog_preds.parquet"), " (", nrow(res), " rows x ", ncol(res), " cols)")

options(width = 200)
cat("\nScores (MAE of the predicted mean and CRPS, both in share of the game; lower is better)\n")
print(scores[cut %in% c("all", "sub_row")], digits = 4)
cat("\n2025 calibration (mean TOG, share of the game)\n")
print(cal, digits = 3)
say("done in ", round(as.numeric(difftime(Sys.time(), t_start, units = "mins")), 1), " min")
