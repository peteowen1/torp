# Stat preds: the per-stat ship decision on 2026 (charter v1.3, sections 5, 8, 9, 10). Run once, after the 2026 run.
#
# Candidates per stat: xgboost (a) from the rating, (b) from scratch, and the blend. A candidate passes if:
#   1. on 2026 its RPS is lower than baselines 1, 2 and 2b, each paired 95% interval (match bootstrap, 2,000 draws)
#      below zero;
#   2. on 2025 it was not worse than baseline 2. Read here as: its 2025 paired RPS difference against baseline 2
#      does not have its 95% interval wholly above zero (written 30 Nov, before any 2026 score was seen);
#   3. no listed-position cell with n of 200 or more is off on the predicted mean by more than 10% AND more than
#      0.05 a game (v1.2).
# Among passing candidates the lowest 2026 RPS ships; a simpler candidate whose paired interval against it reaches
# zero is a tie and wins (order: xgboost (a), xgboost (b), blend). If none passes, the baseline with the lowest 2026
# RPS that passes rule 3 ships. File 2's arm (section 10) is read from sim_joint_2026.csv.gz.
# Run: powershell.exe -Command 'Rscript "data-raw/09-stat-preds/11_ship_decision.R"'   (STATPREDS_EVAL=2025 dry-runs it)

suppressPackageStartupMessages(library(data.table))
say <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")
EVAL <- as.integer(Sys.getenv("STATPREDS_EVAL", "2026")); stopifnot(EVAL %in% c(2025L, 2026L))
dir_eval <- if (EVAL == 2026L) file.path("data-raw", "cache-stat-preds-2026") else file.path("data-raw", "cache-stat-preds")
dir_2025 <- file.path("data-raw", "cache-stat-preds")
STATS <- c("disposals", "kicks", "handballs", "marks", "tackles", "goals", "behinds", "hitouts",
           "frees_for", "frees_against", "clangers", "turnovers", "clearances", "inside50s")
COMP <- c("b1", "b2", "b2b", "xa", "xb")
CAND_ORDER <- c("xa", "xb", "blend")
# Charter v1.4 (Pete, 30 Nov, before 2026 was read): rule 3 gates on listed-position cells only; time-on-ground and
# history cells are reported, not gated.
RULE3_CUTS <- "sr_pos_group"
REPORT_CUTS <- c("tog_band", "hist_band")
say("rule 3 cells: ", paste(RULE3_CUTS, collapse = ", "))

rows_for <- function(dir, season, st) {
  eval_season <- season
  rd <- function(f, cols) as.data.table(arrow::read_parquet(file.path(dir, f), col_select = cols))
  b <- rd(paste0("baselines_", st, ".parquet"), c("match_id", "player_id", "season", "y", "mu1", "mu2", "size", "rps_b1", "rps_b2", "mean_b1", "tog_band", "hist_band"))[season == eval_season]
  g <- rd(paste0("gam_", st, ".parquet"), c("match_id", "player_id", "mu_gam", "rps_b2b", "mean_b2b"))
  x <- rd(paste0("xgb_", st, ".parquet"), c("match_id", "player_id", "sr_pos_group", "mu_rating", "size_rating", "mu_scratch", "size_scratch", "rps_xa", "rps_xb"))
  d <- merge(merge(b, g, by = c("match_id", "player_id")), x, by = c("match_id", "player_id"))
  w <- unlist(jsonlite::read_json(file.path("data-raw", "09-stat-preds", paste0("blend_weights_", st, ".json")))$weights)[COMP]
  # blend RPS per row (07's ladder, chunked) and its mean
  rps_bl <- numeric(nrow(d))
  for (k in split(seq_len(nrow(d)), ceiling(seq_len(nrow(d)) / 2000L))) {
    dd <- d[k]
    K <- max(qnbinom(1 - 1e-7, size = c(dd$size, dd$size_rating, dd$size_scratch), mu = c(dd$mu2, dd$mu_rating, dd$mu_scratch)),
             qpois(1 - 1e-7, c(dd$mu1, dd$mu_gam)), dd$y, na.rm = TRUE) + 1L
    ks <- 0:K; n <- nrow(dd)
    nb <- function(mu, size) { m <- matrix(pnbinom(rep(ks, each = n), size = rep(size, K + 1), mu = rep(mu, K + 1)), n); m[, K + 1] <- 1; m }
    pob <- function(mu, b2m) { h <- !is.na(mu); m <- b2m
      if (any(h)) { m[h, ] <- matrix(ppois(rep(ks, each = sum(h)), rep(mu[h], K + 1)), sum(h)); m[h, K + 1] <- 1 }; m }
    F2 <- nb(dd$mu2, dd$size)
    Fm <- w["b1"] * pob(dd$mu1, F2) + w["b2"] * F2 + w["b2b"] * pob(dd$mu_gam, F2) +
          w["xa"] * nb(dd$mu_rating, dd$size_rating) + w["xb"] * nb(dd$mu_scratch, dd$size_scratch)
    rps_bl[k] <- rowSums((Fm - outer(dd$y, ks, "<=") * 1)^2)
  }
  d[, `:=`(rps_blend = rps_bl,
           mean_blend = w["b1"] * fifelse(is.na(mu1), mu2, mu1) + w["b2"] * mu2 + w["b2b"] * fifelse(is.na(mu_gam), mu2, mu_gam) +
             w["xa"] * mu_rating + w["xb"] * mu_scratch,
           mean_xa = mu_rating, mean_xb = mu_scratch, mean_b2 = mu2)]
  # Review (30 Nov): no silent drops, duplicates or NAs; each input must cover every row of the season
  n_exp <- c(`2025` = 9931L, `2026` = 10028L)[[as.character(season)]]
  stopifnot(nrow(b) == n_exp, nrow(d) == n_exp, !anyDuplicated(d[, .(match_id, player_id)]),
            !anyNA(d[, .(y, mu2, size, mu_rating, size_rating, mu_scratch, size_scratch, rps_b1, rps_b2, rps_b2b, rps_xa, rps_xb,
                         rps_blend, mean_b1, mean_b2, mean_b2b, mean_xa, mean_xb, mean_blend, sr_pos_group, tog_band, hist_band)]))
  d
}
set.seed(20261130)
paired <- function(d, a, b) {
  pm <- data.table(match_id = d$match_id, v = d[[a]] - d[[b]])[, .(s = sum(v), n = .N), by = match_id]
  bb <- replicate(2000, { i <- sample.int(nrow(pm), replace = TRUE); sum(pm$s[i]) / sum(pm$n[i]) })
  c(est = sum(pm$s) / sum(pm$n), lo = unname(quantile(bb, 0.025)), hi = unname(quantile(bb, 0.975)))
}
# Rule 3 covers every calibration cell charter section 3 names: listed position, time-on-ground band, history
calib_ok <- function(d, mean_col, cuts = RULE3_CUTS) {
  pm <- d[[mean_col]]
  c <- rbindlist(lapply(cuts, function(g)
    d[, .(n = .N, act = mean(y), pred = mean(pm[.I])), by = .(level = as.character(get(g)))][, cut := g]))[n >= 200]
  stopifnot(!anyNA(c$pred), !anyNA(c$act))
  bad <- c[abs(pred / act - 1) > 0.10 & abs(pred - act) > 0.05]
  if (!identical(cuts, RULE3_CUTS)) return(if (nrow(bad)) paste(tolower(bad$level), collapse = " ") else "")
  list(ok = nrow(bad) == 0L, bad = if (nrow(bad)) paste(tolower(bad$level), collapse = " ") else "")
}

out <- list()
for (st in STATS) {
  d <- rows_for(dir_eval, EVAL, st)
  d25 <- if (EVAL == 2026L) rows_for(dir_2025, 2025L, st) else d
  stopifnot(nrow(d) > 0, nrow(d25) > 0)
  rps <- sapply(c("b1", "b2", "b2b", "xa", "xb", "blend"), function(cn) mean(d[[paste0("rps_", cn)]]))
  res <- rbindlist(lapply(CAND_ORDER, function(cn) {
    r1 <- sapply(c("b1", "b2", "b2b"), function(bl) paired(d, paste0("rps_", cn), paste0("rps_", bl))["hi"] < 0)
    r2 <- paired(d25, paste0("rps_", cn), "rps_b2")["lo"] <= 0
    r3 <- calib_ok(d, paste0("mean_", cn))
    data.table(cand = cn, rps = rps[[cn]], beats_b1 = r1[1], beats_b2 = r1[2], beats_b2b = r1[3], ok_2025 = r2, calib_ok = r3$ok,
               calib_bad = r3$bad, passes = all(r1) && r2 && r3$ok)
  }))
  pass <- res[passes == TRUE]
  if (nrow(pass)) {
    best <- pass[which.min(rps), cand]
    # ties go to the simpler: walk CAND_ORDER, the first passing candidate whose interval against the best reaches zero
    ship <- best
    for (cn in intersect(CAND_ORDER, pass$cand)) {
      if (cn == best) break
      if (paired(d, paste0("rps_", cn), paste0("rps_", best))["lo"] <= 0) { ship <- cn; break }
    }
  } else {
    bl_ok <- sapply(c(b1 = "mean_b1", b2 = "mean_b2", b2b = "mean_b2b"), function(m) calib_ok(d, m)$ok)
    cands <- names(bl_ok)[bl_ok]
    ship <- if (length(cands)) cands[which.min(rps[cands])] else
      paste0(c("b1", "b2", "b2b")[which.min(rps[c("b1", "b2", "b2b")])], " (flag: no baseline passes rule 3)")
  }
  shipped_mean <- if (ship %in% CAND_ORDER) paste0("mean_", ship) else if (ship %in% c("b1", "b2", "b2b")) paste0("mean_", ship) else "mean_b2"
  reported <- calib_ok(d, shipped_mean, REPORT_CUTS)
  out[[st]] <- data.table(stat = st, n = nrow(d), ships = ship, reported_calib_misses = reported, rps_b1 = rps[["b1"]], rps_b2 = rps[["b2"]], rps_b2b = rps[["b2b"]],
                          rps_xa = rps[["xa"]], rps_xb = rps[["xb"]], rps_blend = rps[["blend"]],
                          passing = paste(res[passes == TRUE, cand], collapse = " "),
                          failing = paste(res[passes == FALSE, sprintf("%s(%s)", cand, paste0(
                            ifelse(!beats_b1 | !beats_b2 | !beats_b2b, "baselines ", ""), ifelse(!ok_2025, "2025 ", ""),
                            ifelse(!calib_ok, paste0("calib:", calib_bad), "")))], collapse = " "))
  say(sprintf("%s (n %d): ships %s [TOG/history cells over 10%% and 0.05: %s] | RPS b2 %.4f, xa %.4f, xb %.4f, blend %.4f | passing: %s | failing: %s",
              st, nrow(d), ship, if (nzchar(reported)) reported else "none", rps[["b2"]], rps[["xa"]], rps[["xb"]], rps[["blend"]], out[[st]]$passing, out[[st]]$failing))
}
ship_tab <- rbindlist(out)
fwrite(ship_tab, file.path(dir_eval, sprintf("ship_decision_%d.csv", EVAL)))

f2 <- file.path(dir_eval, sprintf("sim_joint_%d.csv.gz", EVAL))
if (file.exists(f2)) {
  r <- fread(f2)
  pm <- function(a, b) { x <- data.table(match_id = r$match_id, v = r[[a]] - r[[b]])[, .(s = sum(v), n = .N), by = match_id]
    bb <- replicate(2000, { i <- sample.int(nrow(x), replace = TRUE); sum(x$s[i]) / sum(x$n[i]) }); quantile(bb, 0.975) }
  arm_ok <- function(arm) pm(paste0("crps_", arm), "crps_indep") < 0 && between(mean(r[[paste0("cover_", arm)]]), 0.75, 0.85)
  arm <- if (arm_ok("togcorr")) "togcorr" else if (arm_ok("tog")) "tog" else "indep"
  say(sprintf("File 2 (n %d): ships %s | Fantasy points CRPS fplverse %.3f, indep %.3f, tog %.3f, togcorr %.3f | 80%% coverage %.3f / %.3f / %.3f / %.3f",
              nrow(r), arm, mean(r$crps_fpl), mean(r$crps_indep), mean(r$crps_tog), mean(r$crps_togcorr),
              mean(r$cover_fpl), mean(r$cover_indep), mean(r$cover_tog), mean(r$cover_togcorr)))
} else say("File 2: ", f2, " not found")
