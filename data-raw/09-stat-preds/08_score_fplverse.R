# Stat preds T5 part 1: fplverse's interim stat model against ours, 2025 only (charter section 4, item 4).
#
# fplverse (read-only, never changed from here): sports/afl/stat_rates.py (v2, rows written 19 Nov 2026) gives a
# rate per full game x expected TOG for 9 stats; sports/afl/stat_spread.py simulates a full distribution but saved
# only P(over a line) for disposals, goals, tackles and marks (stat_spread_test.csv.gz, 18 Nov). So two comparisons:
#   A. 9 stats, the mean: MAE, and RPS with fplverse's mean given baseline 2's NB size ("their mean, our spread").
#   B. 4 stats, fplverse's own full distribution: log-loss of P(count >= L) at fplverse's lines, against ours.
# Rows: our 2025 rows matched to fplverse's (they cover home-and-away rounds 0-24; part B also needs 1+ earlier
# game). Their files also hold 2026 rows; they are dropped on read and never looked at (2026 is the holdout).
# Run: powershell.exe -Command 'Rscript "data-raw/09-stat-preds/08_score_fplverse.R"'

suppressPackageStartupMessages(library(data.table))
say <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")
# Evaluation season (charter: 2025 development, 2026 the holdout scored once with everything frozen).
# STATPREDS_EVAL=2026 loads 2026, walks forward into it, writes to cache-stat-preds-2026/ and refuses to retune.
EVAL <- as.integer(Sys.getenv("STATPREDS_EVAL", "2025")); stopifnot(EVAL %in% c(2025L, 2026L))
N_EVAL <- c(`2025` = 9931L, `2026` = 10028L)[[as.character(EVAL)]]
in_dir <- file.path("data-raw", "cache-stat-preds")
out_dir <- if (EVAL == 2025L) in_dir else file.path("data-raw", "cache-stat-preds-2026")
dir.create(out_dir, showWarnings = FALSE)
N_UPTO <- 48452L + if (EVAL == 2026L) 10028L else 0L   # rows in seasons 2021..EVAL
N_FROM23 <- 2L * 9931L + (EVAL == 2026L) * 9931L + N_EVAL   # rows in seasons 2023..EVAL
FPL <- "C:/dev/fplverse/data/derived/afl"
COMP <- c("b1", "b2", "b2b", "xa", "xb")
STATS9 <- c("kicks", "handballs", "marks", "tackles", "hitouts", "goals", "behinds", "frees_for", "frees_against")

fr <- fread(file.path(FPL, "stat_rates_v2_test.csv.gz"))[season == EVAL]
stopifnot(nrow(fr) > 0, all(fr$season == EVAL))
fr[, player_id := as.character(player_id)]; fr[, match_id := as.character(match_id)]
stopifnot(!anyDuplicated(fr[, .(match_id, player_id)]))
say("fplverse stat_rates rows, 2025: ", nrow(fr), " (rounds ", paste(range(fr$round), collapse = "-"), ")")

rd <- function(f, cols) as.data.table(arrow::read_parquet(file.path(out_dir, f), col_select = cols))
ours <- function(st) {
  b <- rd(paste0("baselines_", st, ".parquet"), c("match_id", "player_id", "season", "y", "mu1", "mu2", "size"))[season == EVAL]
  g <- rd(paste0("gam_", st, ".parquet"), c("match_id", "player_id", "mu_gam"))
  x <- rd(paste0("xgb_", st, ".parquet"), c("match_id", "player_id", "mu_rating", "size_rating", "mu_scratch", "size_scratch"))
  d <- merge(merge(b, g, by = c("match_id", "player_id")), x, by = c("match_id", "player_id"))
  stopifnot(nrow(d) == N_EVAL)
  d
}
wts <- function(st) unlist(jsonlite::read_json(file.path("data-raw", "09-stat-preds", paste0("blend_weights_", st, ".json")))$weights)[COMP]
# P(count <= k) per component at a vector of k (one k for all rows)
cdf_at <- function(d, k) list(
  b1 = ifelse(is.na(d$mu1), pnbinom(k, size = d$size, mu = d$mu2), ppois(k, d$mu1)),
  b2 = pnbinom(k, size = d$size, mu = d$mu2),
  b2b = ifelse(is.na(d$mu_gam), pnbinom(k, size = d$size, mu = d$mu2), ppois(k, d$mu_gam)),
  xa = pnbinom(k, size = d$size_rating, mu = d$mu_rating),
  xb = pnbinom(k, size = d$size_scratch, mu = d$mu_scratch))
rps_cdf <- function(y, cdf_fun, K) rowSums(sapply(0:K, function(k) (cdf_fun(k) - (y <= k))^2))
set.seed(20261130)
boot <- function(dd, col_a, col_b) {
  va <- dd[[col_a]]; vb <- dd[[col_b]]
  pm <- data.table(match_id = dd$match_id, dv = va - vb)[, .(d = sum(dv), n = .N), by = match_id]
  bb <- replicate(2000, { k <- sample.int(nrow(pm), replace = TRUE); sum(pm$d[k]) / sum(pm$n[k]) })
  c(sum(pm$d) / sum(pm$n), quantile(bb, c(0.025, 0.975)))
}

# A. the 9 stats ----
resA <- list()
for (st in STATS9) {
  d <- merge(ours(st), fr[, .(match_id, player_id, n_prior, mu_fpl = get(paste0(st, "_rate")) * e_hat)], by = c("match_id", "player_id"))
  stopifnot(!anyNA(d$mu_fpl), all(d$mu_fpl >= 0))
  w <- wts(st)
  K <- max(qnbinom(1 - 1e-7, size = c(d$size, d$size_rating, d$size_scratch), mu = c(d$mu2, d$mu_rating, d$mu_scratch, d$mu_fpl)),
           d$y, na.rm = TRUE) + 1L
  d[, mean_blend := w["b1"] * fifelse(is.na(mu1), mu2, mu1) + w["b2"] * mu2 + w["b2b"] * fifelse(is.na(mu_gam), mu2, mu_gam) +
      w["xa"] * mu_rating + w["xb"] * mu_scratch]
  d[, `:=`(rps_fpl = rps_cdf(y, function(k) pnbinom(k, size = size, mu = mu_fpl), K),
           rps_b2 = rps_cdf(y, function(k) pnbinom(k, size = size, mu = mu2), K),
           rps_xa = rps_cdf(y, function(k) pnbinom(k, size = size_rating, mu = mu_rating), K),
           rps_xb = rps_cdf(y, function(k) pnbinom(k, size = size_scratch, mu = mu_scratch), K),
           rps_blend = rps_cdf(y, function(k) { cc <- cdf_at(.SD, k); Reduce(`+`, Map(`*`, cc[COMP], w)) }, K))]
  bl <- boot(d, "rps_blend", "rps_fpl"); bm <- boot(d[, .(match_id, ae_blend = abs(mean_blend - y), ae_fpl = abs(mu_fpl - y))], "ae_blend", "ae_fpl")
  resA[[st]] <- data.table(stat = st, n = nrow(d), mae_fpl = mean(abs(d$mu_fpl - d$y)), mae_b2 = mean(abs(d$mu2 - d$y)),
                           mae_blend = mean(abs(d$mean_blend - d$y)), rps_fpl_b2spread = mean(d$rps_fpl), rps_b2 = mean(d$rps_b2),
                           rps_xa = mean(d$rps_xa), rps_xb = mean(d$rps_xb), rps_blend = mean(d$rps_blend),
                           rps_blend_minus_fpl = bl[1], rps_lo = bl[2], rps_hi = bl[3],
                           mae_blend_minus_fpl = bm[1], mae_lo = bm[2], mae_hi = bm[3])
  say(sprintf("A %s (n %d of 9,931 matched): MAE fplverse %.3f, blend %.3f (diff %+.3f [%+.3f, %+.3f]); RPS fplverse-mean %.4f, blend %.4f (diff %+.4f [%+.4f, %+.4f])",
              st, nrow(d), resA[[st]]$mae_fpl, resA[[st]]$mae_blend, bm[1], bm[2], bm[3], resA[[st]]$rps_fpl_b2spread, resA[[st]]$rps_blend, bl[1], bl[2], bl[3]))
}
A <- rbindlist(resA); fwrite(A, file.path(out_dir, "fplverse_compare_means.csv"))

# B. fplverse's own distribution at its lines ----
sp <- fread(file.path(FPL, "stat_spread_test.csv.gz"))[season == EVAL]
sp[, player_id := as.character(player_id)]; sp[, match_id := as.character(match_id)]
stopifnot(nrow(sp) > 0, !anyDuplicated(sp[, .(match_id, player_id)]))
say("fplverse stat_spread rows, 2025: ", nrow(sp))
LINESB <- list(disposals = c(15.5, 20.5, 25.5, 30.5), goals = c(0.5, 1.5, 2.5), tackles = c(3.5, 5.5), marks = c(4.5, 6.5))
COLB <- c(disposals = "disp", goals = "goals", tackles = "tackles", marks = "marks")
eps <- 1 / 800  # 400-draw probabilities can be exactly 0 or 1; same clip both sides (rechecked 30 Nov)
ll <- function(p, o) { p <- pmin(pmax(p, eps), 1 - eps); -(o * log(p) + (1 - o) * log(1 - p)) }
resB <- list()
for (st in names(LINESB)) {
  w <- wts(st)
  d <- merge(ours(st), sp, by = c("match_id", "player_id"))
  stopifnot(nrow(d) > 0, all(d$y == d[[COLB[st]]]))  # same outcome on both sides
  for (L in LINESB[[st]]) {
    k <- floor(L)  # P(count > L) = 1 - P(count <= floor(L))
    cc <- cdf_at(d, k)
    o <- as.numeric(d$y > L)
    pf <- d[[sprintf("p_%s_%s", COLB[st], format(L, nsmall = 1))]]
    stopifnot(!anyNA(pf))
    d[, `:=`(ll_fpl = ll(pf, o), ll_xa = ll(1 - cc$xa, o), ll_xb = ll(1 - cc$xb, o),
             ll_blend = ll(1 - Reduce(`+`, Map(`*`, cc[COMP], w)), o), ll_b2 = ll(1 - cc$b2, o))]
    bb <- boot(d, "ll_blend", "ll_fpl")
    resB[[paste(st, L)]] <- data.table(stat = st, line = L, n = nrow(d), share_over = mean(o), ll_fpl = mean(d$ll_fpl),
                                       ll_b2 = mean(d$ll_b2), ll_xa = mean(d$ll_xa), ll_xb = mean(d$ll_xb), ll_blend = mean(d$ll_blend),
                                       blend_minus_fpl = bb[1], lo = bb[2], hi = bb[3])
    say(sprintf("B %s over %.1f (n %d): log-loss fplverse %.4f, blend %.4f, diff %+.4f [%+.4f, %+.4f]", st, L, nrow(d),
                mean(d$ll_fpl), mean(d$ll_blend), bb[1], bb[2], bb[3]))
  }
}
B <- rbindlist(resB); fwrite(B, file.path(out_dir, "fplverse_compare_lines.csv"))
options(width = 220); print(A, digits = 4); print(B, digits = 4)
