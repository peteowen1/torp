# Stat preds T4 step 2: baseline 2b, the July per-stat GAMs, refitted walk-forward (Pete, P3).
#
# Charter: docs/plans/STAT-PREDS-CHARTER.md (section 4, item 3). Plan: STAT-PREDS-PLAN.md (T4).
# The model is the July one, unchanged: data-raw/07-stat-models/wt_av_modelling.R's Poisson `bam`
# formula and features, with select = TRUE, discrete = TRUE. Its inputs, as of each round:
#   - his decay-weighted average count (365-day decay) over every earlier game, and the summed weight
#     (`wt_gms`); his team's and his opponent's (conceded) weighted average per player-game;
#   - lineup slot (first two letters, so SUB / INT are their own levels), home or away, venue, round,
#     date, kickoff day and hour.
# Faithful to July in one respect worth stating: it does NOT use T3's expected TOG (charter section 4
# says every candidate shares it). The GAM conditions on the named slot instead, and the slot knows the
# medical sub, which in 2021-2025 was named about an hour before the bounce (after T).
# Rows with no earlier game (no weighted average) take baseline 2's ladder, as baseline 1 does.
# The weighted averages are computed with cumulative sums, which is algebraically the same as July's
# per-round re-aggregation (the exp(-D/365) factor cancels in the average).
#
# Refit cadence: set by REFIT_EVERY (rounds). Profile first:
#   Rscript data-raw/09-stat-preds/05_score_gam_baseline.R --profile disposals
# Run: powershell.exe -Command 'Rscript "data-raw/09-stat-preds/05_score_gam_baseline.R" disposals ...'
# Output per stat: data-raw/cache-stat-preds/gam_<stat>.parquet (written as each stat finishes),
#                  gam_scores_<stat>.csv. 2026 (holdout) is not loaded. Nothing is published.

suppressPackageStartupMessages({ library(data.table); library(mgcv) })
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
DECAY <- 365
REFIT_EVERY <- as.integer(Sys.getenv("REFIT_EVERY", "1"))
SCORE_FROM <- as.integer(Sys.getenv("SCORE_FROM", "2022"))

args <- commandArgs(trailingOnly = TRUE)
profile <- "--profile" %in% args
stats <- setdiff(args, "--profile")
if (!length(stats)) stats <- "disposals"

ft <- as.data.table(arrow::read_parquet(file.path(in_dir, "features.parquet")))
ft <- ft[season < HOLDOUT]
stopifnot(nrow(ft) == N_UPTO, max(ft$season) < HOLDOUT)

# Kickoff time, from the same source the feature table was built from
suppressMessages(devtools::load_all(".", quiet = TRUE))
ko <- unique(rbindlist(lapply(sort(unique(ft$season)), function(s)
  as.data.table(load_player_stats(s))[, .(match_id, utc_start_time)])), by = "match_id")
ft <- merge(ft, ko, by = "match_id", all.x = TRUE)
stopifnot(nrow(ft) == N_UPTO, !anyNA(ft$utc_start_time))
ft[, aest_start := lubridate::with_tz(lubridate::as_datetime(utc_start_time), "Australia/Brisbane")]
ft[, `:=`(date_numeric = as.numeric(aest_start),
          aest_hour = (lubridate::hour(aest_start) * 60 + lubridate::minute(aest_start)) / 60,
          aest_day = factor(as.character(lubridate::wday(aest_start, label = TRUE))),
          position = factor(substr(lineup_position, 1, 2)),
          home_away = factor(fifelse(home == 1L, "home", "away")),
          venue = factor(venue_name),
          rkey = season * 100L + round)]
stopifnot(!anyNA(ft[, .(date_numeric, aest_hour, aest_day, position, home_away, venue)]))

# Baseline 2 (from step 1) for the rows with no history and for the paired comparison
read_b2 <- function(stat) {
  f <- file.path(out_dir, paste0("baselines_", stat, ".parquet"))
  stopifnot(file.exists(f))
  as.data.table(arrow::read_parquet(f, col_select = c("match_id", "player_id", "mu2", "size", "rps_b2", "y")))
}

build_feats <- function(stat) {
  d <- ft[, .(match_id, player_id, team, opp, season, round, rkey, match_date, sr_ref_date, games_before,
              sr_pos_group, x = get(stat), position, home_away, venue, date_numeric, aest_day, aest_hour)]
  d[, w := exp(as.numeric(match_date - as.Date("2021-01-01")) / DECAY)]
  setorder(d, player_id, match_date)
  d[, `:=`(cs_wx = shift(cumsum(w * x), fill = NA), cs_w = shift(cumsum(w), fill = NA)), by = player_id]
  # D: latest league game date before the round (July's max(utc_start_time) over df_old)
  rd <- d[, .(dmax = max(match_date)), by = rkey][order(rkey)]
  rd[, D := shift(cummax(as.numeric(dmax)), fill = NA)]
  d <- merge(d, rd[, .(rkey, D)], by = "rkey")
  d[, `:=`(wt_avg = round(cs_wx / cs_w, 3), wt_gms = exp(-(D - as.numeric(as.Date("2021-01-01"))) / DECAY) * cs_w)]
  d[, log_wt_avg := log(wt_avg + 1)]
  # Team (for) and opponent (conceded) weighted averages per player-game, earlier rounds only
  agg <- function(key) {
    a <- d[, .(swx = sum(w * x), sw = sum(w)), by = c(key, "rkey")][order(get(key), rkey)]
    a[, `:=`(cswx = shift(cumsum(swx), fill = NA), csw = shift(cumsum(sw), fill = NA)), by = key]
    a[, .(k = get(key), rkey, avg = round(cswx / csw, 3))]
  }
  tm <- agg("team"); op <- agg("opp")
  d <- merge(d, tm[, .(team = k, rkey, wt_avg_team = avg)], by = c("team", "rkey"), all.x = TRUE)
  d <- merge(d, op[, .(opp = k, rkey, wt_avg_opp = avg)], by = c("opp", "rkey"), all.x = TRUE)
  d[, `:=`(log_wt_avg_team = log(wt_avg_team + 1), log_wt_avg_opp = log(wt_avg_opp + 1))]
  # Hand check on one row: his weighted average equals the July formula recomputed directly
  r <- d[season == 2025L & games_before >= 10L][1]
  h <- d[player_id == r$player_id & rkey < r$rkey]
  wj <- exp(-(r$D - as.numeric(h$match_date)) / DECAY)
  stopifnot(abs(round(sum(h$x * wj) / sum(wj), 3) - r$wt_avg) < 1e-9, abs(sum(wj) - r$wt_gms) < 1e-6)
  d
}

fml_for <- function() as.formula(paste0(
  "x ~ ti(log_wt_avg,wt_gms, bs = 'ts') + s(log_wt_avg, bs='ts') + s(wt_gms, bs='ts')",
  "+ s(position,bs='re') + s(log_wt_avg_team, bs='ts') + s(log_wt_avg_opp, bs='ts') + s(home_away, bs='re')",
  "+ s(venue, bs='re') + s(round, bs='ts') + s(date_numeric, bs='ts', m=1) + s(aest_day, bs='re') + s(aest_hour, bs='ts')"))

predict_round <- function(d, train_cut, test_rows) {
  tr <- d[match_date < train_cut & !is.na(log_wt_avg) & !is.na(log_wt_avg_team) & !is.na(log_wt_avg_opp)]
  m <- bam(fml_for(), data = tr, family = poisson(), select = TRUE, discrete = TRUE, nthreads = 4)
  te <- copy(test_rows)
  # A factor level the fit never saw (a new venue) gets the most common training level, flagged
  for (f in c("venue", "position", "aest_day")) {
    unseen <- !as.character(te[[f]]) %in% unique(as.character(tr[[f]]))
    te[, (paste0("unseen_", f)) := unseen]
    if (any(unseen)) set(te, which(unseen), f, names(which.max(table(tr[[f]]))))
  }
  ok <- !is.na(te$log_wt_avg) & !is.na(te$log_wt_avg_team) & !is.na(te$log_wt_avg_opp)
  te[, mu_gam := NA_real_]
  te[ok, mu_gam := as.numeric(predict(m, newdata = te[ok], type = "response"))]
  list(pred = te, n_train = nrow(tr))
}

if (profile) {
  st <- stats[1]
  t0 <- Sys.time(); d <- build_feats(st); t_feat <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  ref <- sort(unique(d[season == 2025L, sr_ref_date]))[10]
  t0 <- Sys.time(); p <- predict_round(d, ref, d[sr_ref_date == ref]); t_fit <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  n_refs <- d[season >= SCORE_FROM, uniqueN(sr_ref_date)]
  say(sprintf("profile %s: features %.1f s; one fit + predict %.1f s (%d training rows); %d reference dates from %d -> %.0f min a stat at REFIT_EVERY=1, %.0f min for 12 stats",
              st, t_feat, t_fit, p$n_train, n_refs, SCORE_FROM, n_refs * t_fit / 60, 12 * n_refs * t_fit / 60))
  quit(save = "no")
}

for (st in stats) {
  say("== ", st, " (refit every ", REFIT_EVERY, " round(s), scored from ", SCORE_FROM, ")")
  d <- build_feats(st)
  refs <- sort(unique(d[season >= SCORE_FROM, sr_ref_date]))
  fit_at <- refs[seq(1, length(refs), by = REFIT_EVERY)]
  preds <- vector("list", length(refs))
  m_cache <- NULL
  for (i in seq_along(refs)) {
    r <- refs[i]
    cut <- max(fit_at[fit_at <= r])  # train on rows before the most recent refit date
    p <- predict_round(d, cut, d[sr_ref_date == r])
    preds[[i]] <- p$pred[, .(match_id, player_id, mu_gam, n_train = p$n_train, fit_cut = cut,
                             unseen_venue, unseen_position, unseen_aest_day)]
    if (i %% 10 == 0) say("  ", i, " of ", length(refs), " rounds")
  }
  g <- rbindlist(preds)
  b2 <- read_b2(st)
  g <- merge(g, b2, by = c("match_id", "player_id"))
  g <- merge(g, d[, .(match_id, player_id, season, games_before)], by = c("match_id", "player_id"))
  stopifnot(nrow(g) == d[season >= SCORE_FROM, .N])
  g[, gam_source := fifelse(is.na(mu_gam), "baseline 2 (no history)", "gam")]
  say("rows: ", nrow(g), "; on baseline 2 for lack of history: ", g[is.na(mu_gam), .N],
      "; unseen venue: ", g[unseen_venue == TRUE, .N])
  K <- max(qnbinom(1 - 1e-7, size = g$size, mu = g$mu2), qpois(1 - 1e-7, g$mu_gam), g$y, na.rm = TRUE) + 1L
  ks <- 0:K; n <- nrow(g)
  cdf <- matrix(pnbinom(rep(ks, each = n), size = rep(g$size, K + 1), mu = rep(g$mu2, K + 1)), n)
  h <- !is.na(g$mu_gam)
  cdf[h, ] <- matrix(ppois(rep(ks, each = sum(h)), rep(g$mu_gam[h], K + 1)), sum(h))
  cdf[, K + 1] <- 1
  g[, rps_b2b := rowSums((cdf - outer(y, ks, "<=") * 1)^2)]
  g[, mean_b2b := fifelse(h, mu_gam, mu2)]
  g[, stat := st]
  arrow::write_parquet(g, file.path(out_dir, paste0("gam_", st, ".parquet")))
  g[, hist_band := fcase(games_before == 0L, "0", games_before <= 4L, "1-4", default = "5+")]
  sc <- rbind(g[, .(cut = "all", n = .N, rps_b2 = mean(rps_b2), rps_b2b = mean(rps_b2b),
                    mae_b2 = mean(abs(mu2 - y)), mae_b2b = mean(abs(mean_b2b - y))), by = .(stat, season)],
              g[, .(cut = "history", n = .N, rps_b2 = mean(rps_b2), rps_b2b = mean(rps_b2b),
                    mae_b2 = mean(abs(mu2 - y)), mae_b2b = mean(abs(mean_b2b - y))), by = .(stat, season, hist_band)], fill = TRUE)
  fwrite(sc, file.path(out_dir, paste0("gam_scores_", st, ".csv")))
  s25 <- g[season == EVAL]
  if (nrow(s25)) {
    pm <- s25[, .(dd = sum(rps_b2b - rps_b2), n = .N), by = match_id]
    set.seed(20261130)
    b <- replicate(2000, { k <- sample.int(nrow(pm), replace = TRUE); sum(pm$dd[k]) / sum(pm$n[k]) })
    say(sprintf("%s 2025 RPS baseline 2b minus baseline 2 (n %d): %+.4f [%+.4f, %+.4f]", st, nrow(s25),
                sum(pm$dd) / sum(pm$n), quantile(b, 0.025), quantile(b, 0.975)))
  }
  print(sc[cut == "all"], digits = 4)
}
say("done in ", round(as.numeric(difftime(Sys.time(), t_start, units = "mins")), 1), " min")
