# Stat preds T4b step 1: each stat's ladder mixed over T3's time-on-ground distribution (marginals only).
#
# File 1's ladder is a negative binomial at the expected TOG, with a size fitted on out-of-sample residuals that
# already contain TOG's own variation. To simulate stats that share one TOG draw (File 2), each stat needs instead
# its spread GIVEN TOG: an NB size fitted with the mean scaled to the actual TOG (mean x TOG / expected TOG), on
# 2023-2024 out-of-sample predictions, per stat and listed position. The mixed ladder then averages that NB over
# T3's TOG distribution at Q fixed quantiles (no random draws).
# Gate (advisor, 30 Nov): on 2025 the mixed ladder's RPS is no worse than the unmixed File 1 ladder, per stat,
# paired. If it is worse, the joint simulation (step 2) does not start.
# Anchors first: (1) count proportional to TOG, by actual-TOG band; (2) share of actual TOG inside T3's central
# 80% interval, by slot (T3 was only scored on CRPS).
# Candidate is an argument (xa = xgboost from the rating, xb = from scratch); what ships is decided on 2026.
# Run: powershell.exe -Command 'Rscript "data-raw/09-stat-preds/09_tog_mix.R" xa'

suppressPackageStartupMessages(library(data.table))
say <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")
args <- commandArgs(trailingOnly = TRUE)
cand <- if (length(args)) args[1] else "xa"
stopifnot(cand %in% c("xa", "xb"))
mcol <- if (cand == "xa") "mu_rating" else "mu_scratch"; scol <- if (cand == "xa") "size_rating" else "size_scratch"
# Evaluation season (charter: 2025 development, 2026 the holdout scored once with everything frozen).
# STATPREDS_EVAL=2026 loads 2026, walks forward into it, writes to cache-stat-preds-2026/ and refuses to retune.
EVAL <- as.integer(Sys.getenv("STATPREDS_EVAL", "2025")); stopifnot(EVAL %in% c(2025L, 2026L))
N_EVAL <- c(`2025` = 9931L, `2026` = 10028L)[[as.character(EVAL)]]
in_dir <- file.path("data-raw", "cache-stat-preds")
out_dir <- if (EVAL == 2025L) in_dir else file.path("data-raw", "cache-stat-preds-2026")
dir.create(out_dir, showWarnings = FALSE)
N_UPTO <- 48452L + if (EVAL == 2026L) 10028L else 0L   # rows in seasons 2021..EVAL
N_FROM23 <- 2L * 9931L + (EVAL == 2026L) * 9931L + N_EVAL   # rows in seasons 2023..EVAL
STATS <- c("disposals", "kicks", "handballs", "marks", "tackles", "goals", "behinds", "hitouts",
           "frees_for", "frees_against", "clangers", "turnovers", "clearances", "inside50s")
Q <- 20L; QS <- (seq_len(Q) - 0.5) / Q
MU_FLOOR <- 1e-3

ft <- as.data.table(arrow::read_parquet(file.path(in_dir, "features.parquet"),
  col_select = c("match_id", "player_id", "season", "tog", "named_pos_group", "sr_pos_group")))[season %in% 2023:EVAL]
tg <- as.data.table(arrow::read_parquet(file.path(out_dir, "tog_preds.parquet"),
  col_select = c("match_id", "player_id", "exp_tog_subera", "subera_p_exit", "subera_mu_exit", "subera_sd_exit",
                 "subera_mu_norm", "subera_sd_norm", "subera_lo_norm", "subera_hi_norm")))
ft <- merge(ft, tg, by = c("match_id", "player_id"))
stopifnot(nrow(ft) == N_FROM23, !anyNA(ft[season >= 2023, .(exp_tog_subera, subera_p_exit, subera_mu_norm, subera_sd_norm)]))
setnames(ft, sub("^subera_", "", names(ft)))

# T3 mixture CDF and quantiles, vectorised over rows ----
tn_cdf_v <- function(x, mu, s, a, b) {
  pa <- pnorm(a, mu, s); pb <- pnorm(b, mu, s)
  pmin(pmax((pnorm(pmin(pmax(x, a), b), mu, s) - pa) / pmax(pb - pa, 1e-12), 0), 1)
}
mix_cdf <- function(x, d) {
  Fe <- ifelse(d$p_exit > 0, tn_cdf_v(x, d$mu_exit, d$sd_exit, 0, 0.5), 0)
  d$p_exit * Fe + (1 - d$p_exit) * tn_cdf_v(x, d$mu_norm, d$sd_norm, d$lo_norm, d$hi_norm)
}
GRID <- seq(0, 1, by = 0.0025)
mix_quantiles <- function(d, qs) {
  Fm <- sapply(GRID, function(x) mix_cdf(x, d))   # rows x grid
  t(apply(Fm, 1, function(f) GRID[pmin(findInterval(qs, f) + 1L, length(GRID))]))
}

# Anchor 2: T3's central 80% interval ----
d25 <- ft[season == EVAL]
qq <- mix_quantiles(d25, c(0.1, 0.9))
d25[, inside := tog >= qq[, 1] & tog <= qq[, 2]]
cov <- d25[, .(n = .N, inside_80 = round(mean(inside), 3)), by = named_pos_group][order(named_pos_group)]
say("anchor: share of actual TOG inside T3's central 80% interval, 2025 (0.80 is right): all ", round(mean(d25$inside), 3),
    "; by slot: ", paste(sprintf("%s %.2f (n %d)", cov$named_pos_group, cov$inside_80, cov$n), collapse = ", "))

res <- list(); anc <- list()
for (st in STATS) {
  x <- as.data.table(arrow::read_parquet(file.path(out_dir, paste0("xgb_", st, ".parquet")),
                                         col_select = c("match_id", "player_id", "y", mcol, scol)))
  setnames(x, c(mcol, scol), c("mu", "size_f1"))
  d <- merge(ft, x, by = c("match_id", "player_id"))
  stopifnot(nrow(d) == N_FROM23)
  d[, mu_c := pmax(mu * tog / exp_tog_subera, MU_FLOOR)]
  # Anchor 1: count proportional to TOG (2023-2024)
  tr <- d[season %in% 2023:2024]
  tr[, band := cut(tog, c(-Inf, 0.4, 0.6, 0.8, Inf), labels = c("under 40%", "40-60%", "60-80%", "over 80%"))]
  a1 <- tr[, .(n = .N, ratio = sum(y) / sum(mu_c)), by = band][order(band)]
  anc[[st]] <- a1[, stat := st]
  # NB size given actual TOG, per listed position, on 2023-2024 only
  stopifnot(!any(tr$season >= 2025L))
  sz <- tr[, .(size_c = exp(optimize(function(ls) -sum(dnbinom(y, size = exp(ls), mu = mu_c, log = TRUE)), c(-3, 9))$minimum),
               n_fit = .N), by = sr_pos_group]
  s25 <- merge(d[season == EVAL], sz, by = "sr_pos_group")
  stopifnot(nrow(s25) == N_EVAL)
  tq <- mix_quantiles(s25, QS)                        # rows x Q
  K <- max(qnbinom(1 - 1e-7, size = c(s25$size_f1, s25$size_c), mu = c(s25$mu, s25$mu / pmax(s25$exp_tog_subera, 0.05))), s25$y) + 1L
  rps_f1 <- numeric(nrow(s25)); rps_mx <- numeric(nrow(s25))
  for (k in 0:K) {
    o <- s25$y <= k
    f1 <- if (k == K) 1 else pnbinom(k, size = s25$size_f1, mu = s25$mu)
    fm <- if (k == K) 1 else rowMeans(sapply(seq_len(Q), function(j)
      pnbinom(k, size = s25$size_c, mu = pmax(s25$mu * tq[, j] / s25$exp_tog_subera, MU_FLOOR))))
    rps_f1 <- rps_f1 + (f1 - o)^2; rps_mx <- rps_mx + (fm - o)^2
  }
  s25[, `:=`(rps_f1 = rps_f1, rps_mx = rps_mx)]
  pm <- s25[, .(dd = sum(rps_mx - rps_f1), n = .N), by = match_id]
  set.seed(20261130)
  bb <- replicate(2000, { k <- sample.int(nrow(pm), replace = TRUE); sum(pm$dd[k]) / sum(pm$n[k]) })
  res[[st]] <- data.table(stat = st, n = nrow(s25), rps_file1 = mean(rps_f1), rps_mixed = mean(rps_mx),
                          diff = sum(pm$dd) / sum(pm$n), lo = quantile(bb, 0.025), hi = quantile(bb, 0.975),
                          size_f1_median = median(s25$size_f1), size_given_tog = paste(sprintf("%s %.1f", tolower(sz$sr_pos_group), sz$size_c), collapse = " "))
  say(sprintf("%s: anchor count/(mean x TOG ratio) by TOG band %s | 2025 RPS File 1 %.4f, TOG-mixed %.4f, diff %+.4f [%+.4f, %+.4f]",
              st, paste(sprintf("%s %.2f (n %d)", a1$band, a1$ratio, a1$n), collapse = ", "),
              mean(rps_f1), mean(rps_mx), res[[st]]$diff, res[[st]]$lo, res[[st]]$hi))
  arrow::write_parquet(cbind(s25[, .(match_id, player_id, y, mu, size_f1, size_c, exp_tog_subera, rps_f1, rps_mx)],
                             setNames(as.data.table(tq), paste0("tog_q", seq_len(Q)))),
                       file.path(out_dir, sprintf("togmix_%s_%s.parquet", cand, st)))
}
R <- rbindlist(res); fwrite(R, file.path(out_dir, sprintf("togmix_gate_%s.csv", cand)))
fwrite(rbindlist(anc), file.path(out_dir, "togmix_anchor_tog_ratio.csv"))
options(width = 220); print(R[, !"size_given_tog"], digits = 4)
say("gate: mixed no worse than File 1 (upper interval below +0.001) on ", R[hi < 0.001, .N], " of ", nrow(R), " stats")
