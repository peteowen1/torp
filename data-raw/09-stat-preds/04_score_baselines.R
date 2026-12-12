# Stat preds T4 step 1: baselines 1 and 2, walked forward, scored per the charter.
#
# Charter: docs/plans/STAT-PREDS-CHARTER.md (sections 3-4). Plan: STAT-PREDS-PLAN.md (T4).
#   Baseline 1: his last 5 games' rate per full game x expected TOG, Poisson ladder. Under 5 games: the
#               games he has; none: baseline 2's ladder (Pete, P4).
#   Baseline 2: stat rating (v19, per full game) x expected TOG, negative binomial ladder, the NB size
#               fitted by maximum likelihood on the training rows, per stat and listed position.
# Expected TOG is T3's `exp_tog_subera` in every candidate (charter section 4), so the comparison is
# about the stat, not the exposure. It knows the named sub in 2021-2025 (named about an hour before the
# bounce, after T): Pete's call, 30 Nov, stated wherever these scores are quoted.
#
# Walk-forward: for each round reference date d in 2022-2025, the NB sizes are fitted on rows with
# match_date < d. Baseline 1 needs no fit. 2026 (holdout) is not loaded.
# Scores (lower is better): RPS over the full ladder, log-loss of P(count >= L) at the charter's lines,
# MAE of the predicted mean. Every score split by history (0, 1-4, 5+ games before T) with n.
#
# Output: data-raw/cache-stat-preds/baselines_<stat>.parquet (per row: both means, NB size, source),
#         baseline_scores.csv, baseline_calibration.csv. Nothing is published.
# Run: powershell.exe -Command 'Rscript "data-raw/09-stat-preds/04_score_baselines.R" disposals'

suppressPackageStartupMessages(library(data.table))
say <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")
t_start <- Sys.time()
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

# Charter section 3 lines (count >= L) and 2021-2024 anchors (mean, share zero)
LINES <- list(disposals = c(10, 15, 20, 25, 30), kicks = c(6, 9, 12), handballs = c(3, 6, 9),
              marks = c(2, 4, 6), tackles = c(1, 2, 4), goals = c(1, 2, 3), behinds = c(1, 2),
              hitouts = c(1, 20, 30), frees_for = c(1, 2), frees_against = c(1, 2),
              clangers = c(1, 2, 4), turnovers = c(1, 3, 4),
              clearances = c(1, 3, 5), inside50s = c(1, 3, 5))
ANCHOR <- list(disposals = c(15.83, 0.002), kicks = c(9.45, 0.007), handballs = c(6.38, 0.024),
               marks = c(4.06, 0.053), tackles = c(2.60, 0.144), goals = c(0.53, 0.672),
               behinds = c(0.37, 0.724), hitouts = c(1.60, 0.888), frees_for = c(0.82, 0.466),
               frees_against = c(0.82, 0.467), clangers = c(2.53, 0.112), turnovers = c(2.98, 0.085),
               clearances = c(1.61, 0.449), inside50s = c(2.29, 0.184))
args <- commandArgs(trailingOnly = TRUE)
stats <- if (length(args)) args else "disposals"
stopifnot(all(stats %in% names(LINES)))

ft <- as.data.table(arrow::read_parquet(file.path(in_dir, "features.parquet")))
ft <- ft[season < HOLDOUT]
stopifnot(nrow(ft) > 0, max(ft$season) < HOLDOUT)
tg <- as.data.table(arrow::read_parquet(file.path(out_dir, "tog_preds.parquet"),
                                        col_select = c("match_id", "player_id", "exp_tog_subera", "t3_source")))
stopifnot(!anyDuplicated(tg[, .(match_id, player_id)]))
n0 <- nrow(ft)
ft <- merge(ft, tg, by = c("match_id", "player_id"))
say("rows: ", nrow(ft), " (", n0, " before the T3 join; seasons ", paste(range(ft$season), collapse = "-"), ")")
stopifnot(nrow(ft) == n0, !anyNA(ft$exp_tog_subera))
ft[, hist_band := fcase(games_before == 0L, "0", games_before <= 4L, "1-4", default = "5+")]
ft[, tog_band := cut(exp_tog_subera, c(-Inf, 0.6, 0.8, Inf), labels = c("under 60%", "60-80%", "over 80%"))]

N_WORKERS <- 4L
cl <- parallel::makeCluster(N_WORKERS)
invisible(parallel::clusterEvalQ(cl, suppressPackageStartupMessages(library(data.table))))
# Training-row rule (30 Nov): the table and the stat ratings both start in 2021, so a 2021 row with few
# "earlier games" is usually an established player seen for the first time (673 rows with none, averaging
# 14.5 disposals against 9.6 for real debutants in 2022-2025). Training rows must be from 2022 on or have
# at least 5 earlier games. Scored rows are never filtered.
nb_size_ml <- function(y, mu) {
  ok <- mu > 0
  f <- function(ls) -sum(dnbinom(y[ok], size = exp(ls), mu = mu[ok], log = TRUE))
  exp(optimize(f, c(-3, 9))$minimum)
}

score_one <- function(stat) {
  say("== ", stat); t0 <- Sys.time(); lap <- function(what) { say(sprintf("  %s: %.1f s", what, as.numeric(difftime(Sys.time(), t0, units = "secs")))); t0 <<- Sys.time() }
  rcol <- paste0("sr_", stat, "_rating"); lcol <- paste0(stat, "_last5")
  stopifnot(all(c(stat, rcol, lcol) %in% names(ft)))
  d <- ft[, .(match_id, player_id, season, round, match_date, sr_ref_date, sr_pos_group, hist_band, tog_band,
              games_before, t3_source, y = get(stat), rate_r = get(rcol), rate_5 = get(lcol), exp_tog = exp_tog_subera)]
  stopifnot(!anyNA(d$y), !anyNA(d$rate_r), d[games_before > 0, !anyNA(rate_5)], d[games_before == 0, all(is.na(rate_5))])

  # Anchors (before scoring): charter's 2021-2024 mean and share zero; rating x actual TOG reproduces the mean
  a <- d[season <= 2024]
  am <- mean(a$y); az <- mean(a$y == 0)
  rm_ <- mean(a$rate_r * ft[season <= 2024, tog])
  say(sprintf("anchor 2021-24: n %d, mean %.2f (charter %.2f), share zero %.3f (charter %.3f), rating x actual TOG %.2f",
              nrow(a), am, ANCHOR[[stat]][1], az, ANCHOR[[stat]][2], rm_))
  stopifnot(nrow(a) == 38521L, abs(am - ANCHOR[[stat]][1]) < 0.01, abs(az - ANCHOR[[stat]][2]) < 0.0015,
            abs(rm_ / am - 1) < 0.05)

  d[, mu2 := rate_r * exp_tog]
  d[, mu1 := fifelse(games_before == 0L, NA_real_, rate_5 * exp_tog)]
  d[, b1_source := fifelse(games_before == 0L, "baseline 2 (no games)", fifelse(games_before < 5L, "games he has", "last 5"))]

  # NB size per listed position, walked forward
  refs <- sort(unique(d[season >= 2022L, sr_ref_date]))
  dl <- d[season >= 2022L | games_before >= 5L, .(match_date, sr_pos_group, y, mu2)]
  parallel::clusterExport(cl, c("dl", "nb_size_ml"), envir = environment())
  sizes <- rbindlist(parallel::parLapply(cl, as.list(refs), function(r) {
    tr <- dl[match_date < r]
    tr[, .(size = nb_size_ml(y, mu2), n_train = .N), by = sr_pos_group][, sr_ref_date := r]
  }))
  lap("NB sizes")
  d <- merge(d, sizes, by = c("sr_ref_date", "sr_pos_group"), all.x = TRUE)
  sc <- d[season >= 2022L]
  stopifnot(!anyNA(sc$size), !anyNA(sc$mu2))
  say("scored rows 2022-2025: ", nrow(sc), "; 2025 NB size by position (last round): ",
      paste(sizes[sr_ref_date == max(sr_ref_date), sprintf("%s %.1f", sr_pos_group, size)], collapse = ", "))

  # Ladders on 0..K, the last bin taking the tail; K covers every row's 1 - 1e-7 quantile
  K <- max(qnbinom(1 - 1e-7, size = sc$size, mu = sc$mu2), qpois(1 - 1e-7, sc$mu1), sc$y, na.rm = TRUE) + 1L
  ks <- 0:K; n <- nrow(sc)
  cdf2 <- matrix(pnbinom(rep(ks, each = n), size = rep(sc$size, K + 1), mu = rep(sc$mu2, K + 1)), n)
  cdf1 <- cdf2
  has1 <- !is.na(sc$mu1)
  cdf1[has1, ] <- matrix(ppois(rep(ks, each = sum(has1)), rep(sc$mu1[has1], K + 1)), sum(has1))
  cdf1[, K + 1] <- 1; cdf2[, K + 1] <- 1
  obs <- outer(sc$y, ks, "<=") * 1
  sc[, `:=`(rps_b1 = rowSums((cdf1 - obs)^2), rps_b2 = rowSums((cdf2 - obs)^2),
            mean_b1 = fifelse(has1, mu1, mu2), mean_b2 = mu2)]
  # Log-loss of P(count >= L) at each line
  eps <- 1e-6
  for (L in LINES[[stat]]) {
    o <- as.numeric(sc$y >= L)
    for (b in c("b1", "b2")) {
      cm <- if (b == "b1") cdf1 else cdf2
      p <- pmin(pmax(1 - cm[, L], eps), 1 - eps)  # column L is k = L - 1
      sc[, (sprintf("ll_%s_%d", b, L)) := -(o * log(p) + (1 - o) * log(1 - p))]
      sc[, (sprintf("p_%s_%d", b, L)) := p]
    }
  }
  sc[, stat := stat]
  lap(sprintf("ladders and scores (K = %d)", K))
  arrow::write_parquet(sc[, !grepl("^ll_", names(sc)), with = FALSE], file.path(out_dir, paste0("baselines_", stat, ".parquet")))
  sc
}

stat_scores <- function(sc) {
  ll_cols <- grep("^ll_", names(sc), value = TRUE)
  f <- function(by) sc[, c(list(n = .N, rps_b1 = mean(rps_b1), rps_b2 = mean(rps_b2),
                                mae_b1 = mean(abs(mean_b1 - y)), mae_b2 = mean(abs(mean_b2 - y))),
                           lapply(.SD, mean)), by = by, .SDcols = ll_cols]
  rbind(f(c("stat", "season"))[, cut := "all"], f(c("stat", "season", "hist_band"))[, cut := "history"], fill = TRUE)
}
# Each stat's scores are written as soon as it finishes, so a stopped run keeps the stats it did
res <- list()
for (s in stats) {
  res[[s]] <- score_one(s)
  fwrite(stat_scores(res[[s]]), file.path(out_dir, paste0("baseline_scores_", s, ".csv")))
}
parallel::stopCluster(cl)

# Scores ----
scores <- rbindlist(lapply(res, stat_scores), fill = TRUE)
setcolorder(scores, c("cut", "stat", "season", "hist_band"))
fwrite(scores, file.path(out_dir, "baseline_scores.csv"))

# Paired 2025 RPS difference, baseline 1 minus baseline 2, match bootstrap ----
set.seed(20261130)
for (s in stats) {
  s25 <- res[[s]][season == EVAL]
  for (hb in c("all", "0", "1-4", "5+")) {
    dd <- if (hb == "all") s25 else s25[hist_band == hb]
    pm <- dd[, .(d = sum(rps_b1 - rps_b2), n = .N), by = match_id]
    b <- replicate(2000, { k <- sample.int(nrow(pm), replace = TRUE); sum(pm$d[k]) / sum(pm$n[k]) })
    say(sprintf("%s 2025 RPS baseline 1 minus baseline 2, history %s (n %d): %+.4f [%+.4f, %+.4f]",
                s, hb, nrow(dd), sum(pm$d) / sum(pm$n), quantile(b, 0.025), quantile(b, 0.975)))
  }
}

# Calibration 2025: predicted mean and P(count >= L) vs actual, by position, TOG band, history ----
cal <- rbindlist(lapply(res, function(sc) {
  s25 <- sc[season == EVAL]
  pcols <- grep("^p_b[12]_", names(s25), value = TRUE)
  rbindlist(lapply(c("sr_pos_group", "tog_band", "hist_band"), function(g) {
    s25[, level := as.character(get(g))]
    out <- s25[, c(list(n = .N, actual = mean(y), mean_b1 = mean(mean_b1), mean_b2 = mean(mean_b2)),
                   setNames(lapply(LINES[[s25$stat[1]]], function(L) mean(y >= L)), paste0("act_", LINES[[s25$stat[1]]])),
                   lapply(.SD, mean)), by = level, .SDcols = pcols]
    out[, `:=`(stat = s25$stat[1], cut = g)][order(level)]
  }))
}), fill = TRUE)
setcolorder(cal, c("stat", "cut", "level"))
fwrite(cal, file.path(out_dir, "baseline_calibration.csv"))

options(width = 220)
cat("\nScores (RPS over the full ladder, MAE of the mean, log-loss at each line; lower is better)\n")
print(scores, digits = 4)
cat("\n2025 calibration: mean count and share at or above each line, actual vs each baseline\n")
print(cal[, !grepl("^p_b1_", names(cal)), with = FALSE], digits = 3)
say("done in ", round(as.numeric(difftime(Sys.time(), t_start, units = "mins")), 1), " min")
