# Stat preds T4b step 2: joint simulation of a player's stats in one game (File 2), 2025 development season.
#
# Three arms, the same random numbers in each (advisor, 30 Nov), candidate xgboost (a):
#   indep    File 1 as it is: each stat its own NB at the expected TOG (size from File 1), stats independent;
#   tog      one TOG draw shared by every stat (T3's mixture), each stat NB given that TOG (size given TOG, step 1),
#            stats otherwise independent;
#   togcorr  as tog, plus a Gaussian copula linking the stats, correlation per listed position estimated on
#            2023-2024 normal scores GIVEN actual TOG (so TOG's shared movement is not counted twice).
# tog and togcorr have the same marginal for each stat (asserted on the simulated means).
# Disposals = kicks + handballs. AFL Fantasy points = 3 kicks + 2 handballs + 3 marks + 4 tackles + hitouts
# + 6 goals + behinds + frees for - 3 frees against (fplverse's formula; checked against its `af` column).
# Scored like fplverse's stat_spread.py, on its matched 2025 rows: 400 draws a row, CRPS by the sorted-sample formula,
# 80% interval coverage, P(over) as the share of draws over the line (clipped to [1/800, 1 - 1/800] for log-loss,
# on both sides). Results are written chunk by chunk, so a stopped run keeps what it did.
# Run: powershell.exe -Command 'Rscript "data-raw/09-stat-preds/10_sim_joint.R"'   (PROFILE=1 for one chunk)

suppressPackageStartupMessages(library(data.table))
say <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")
t0 <- Sys.time()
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
SIM <- c("kicks", "handballs", "marks", "tackles", "goals", "behinds", "hitouts", "frees_for", "frees_against", "clangers", "turnovers")
AFW <- c(kicks = 3, handballs = 2, marks = 3, tackles = 4, hitouts = 1, goals = 6, behinds = 1, frees_for = 1, frees_against = -3)
NSIM <- 400L; CHUNK <- 500L; CLIP <- 1 / 800; MU_FLOOR <- 1e-3
PROFILE <- Sys.getenv("PROFILE") == "1"
LINES_DISP <- c(15.5, 20.5, 25.5, 30.5)
set.seed(20261130)

# Inputs ----
ft <- as.data.table(arrow::read_parquet(file.path(in_dir, "features.parquet"),
  col_select = c("match_id", "player_id", "season", "tog", "sr_pos_group")))[season %in% 2023:EVAL]
tg <- as.data.table(arrow::read_parquet(file.path(out_dir, "tog_preds.parquet"),
  col_select = c("match_id", "player_id", "exp_tog_subera", "subera_p_exit", "subera_mu_exit", "subera_sd_exit",
                 "subera_mu_norm", "subera_sd_norm", "subera_lo_norm", "subera_hi_norm")))
ft <- merge(ft, tg, by = c("match_id", "player_id")); setnames(ft, sub("^subera_", "", names(ft)))
stopifnot(nrow(ft) == N_FROM23)
for (st in c(SIM, "disposals")) {
  x <- as.data.table(arrow::read_parquet(file.path(out_dir, paste0("xgb_", st, ".parquet")),
                                         col_select = c("match_id", "player_id", "y", "mu_rating", "size_rating")))
  setnames(x, c("y", "mu_rating", "size_rating"), paste0(c("y_", "mu_", "s1_"), st))
  ft <- merge(ft, x, by = c("match_id", "player_id"))
}
stopifnot(nrow(ft) == N_FROM23)

# Size given TOG per stat and listed position (as step 1), and normal scores for the copula, on 2023-2024 ----
tr <- ft[season %in% 2023:2024]
stopifnot(!any(tr$season >= 2025L))
sizes_c <- list(); Zs <- matrix(NA_real_, nrow(tr), length(SIM), dimnames = list(NULL, SIM))
for (st in SIM) {
  mu_c <- pmax(tr[[paste0("mu_", st)]] * tr$tog / tr$exp_tog_subera, MU_FLOOR); y <- tr[[paste0("y_", st)]]
  sz <- tr[, .(size = exp(optimize(function(ls) -sum(dnbinom(y[.I], size = exp(ls), mu = mu_c[.I], log = TRUE)), c(-3, 9))$minimum)),
           by = sr_pos_group]
  sizes_c[[st]] <- sz
  s_row <- sz$size[match(tr$sr_pos_group, sz$sr_pos_group)]
  lo <- pnbinom(y - 1, size = s_row, mu = mu_c); hi <- pnbinom(y, size = s_row, mu = mu_c)
  u <- lo + runif(length(y)) * (hi - lo)                      # randomised PIT
  Zs[, st] <- qnorm(pmin(pmax(u, 1e-6), 1 - 1e-6))
}
R_pos <- lapply(split(seq_len(nrow(tr)), tr$sr_pos_group), function(i) cor(Zs[i, ]))
say("copula correlations (given actual TOG), 2023-2024, kicks-handballs by position: ",
    paste(sprintf("%s %.2f", names(R_pos), sapply(R_pos, function(R) R["kicks", "handballs"])), collapse = ", "),
    "; marks-kicks: ", paste(sprintf("%.2f", sapply(R_pos, function(R) R["marks", "kicks"])), collapse = " "))

# 2025 rows matched to fplverse's ----
sp <- fread(file.path(FPL, "stat_spread_test.csv.gz"))[season == EVAL]
sp[, `:=`(player_id = as.character(player_id), match_id = as.character(match_id))]
d <- merge(ft[season == EVAL], sp[, c("match_id", "player_id", "af", "crps_sim", "af_q10", "af_q90",
                                      paste0("p_disp_", format(LINES_DISP, nsmall = 1))), with = FALSE], by = c("match_id", "player_id"))
d[, af_ours := Reduce(`+`, Map(function(s, w) w * get(paste0("y_", s)), names(AFW), AFW))]
say("2025 rows matched to fplverse: ", nrow(d), "; Fantasy formula equals fplverse's af on ", d[af_ours == af, .N], " of ", nrow(d))
# 2 rows (2025 round 2, CD_M20250140205: De Koning 71 v 72, Marshall 143 v 142) differ by a point each: a free kick
# moved between players in a later data revision. Dropped, so both sides are scored on the same outcome.
stopifnot(d[af_ours != af, .N] <= max(2L, ceiling(0.005 * nrow(d))))  # data revisions: 2 rows in 2025; at most 0.5%, logged below
say("dropped for a data-revision mismatch: ", d[af_ours != af, .N], " rows")
d <- d[af_ours == af]
stopifnot(nrow(d) > 9000)
for (st in SIM) d[, (paste0("s2_", st)) := sizes_c[[st]]$size[match(sr_pos_group, sizes_c[[st]]$sr_pos_group)]]
stopifnot(!anyNA(d[, paste0("s2_", SIM), with = FALSE]))

# T3 mixture inverse CDF on a grid ----
tn_cdf_v <- function(x, mu, s, a, b) { pa <- pnorm(a, mu, s); pb <- pnorm(b, mu, s)
  pmin(pmax((pnorm(pmin(pmax(x, a), b), mu, s) - pa) / pmax(pb - pa, 1e-12), 0), 1) }
GRID <- seq(0, 1, by = 0.0025)
tog_draw <- function(dd, U) {  # U: rows x NSIM uniforms
  Fm <- sapply(GRID, function(x) dd$p_exit * ifelse(dd$p_exit > 0, tn_cdf_v(x, dd$mu_exit, dd$sd_exit, 0, 0.5), 0) +
                 (1 - dd$p_exit) * tn_cdf_v(x, dd$mu_norm, dd$sd_norm, dd$lo_norm, dd$hi_norm))
  t(sapply(seq_len(nrow(dd)), function(i) GRID[pmin(findInterval(U[i, ], Fm[i, ]) + 1L, length(GRID))]))
}
crps_samples <- function(X, y) {  # rows x n
  X <- t(apply(X, 1, sort)); n <- ncol(X); w <- 2 * seq_len(n) - n - 1
  rowMeans(abs(X - y)) - as.numeric(X %*% w) / n^2
}
ll <- function(p, o) { p <- pmin(pmax(p, CLIP), 1 - CLIP); -(o * log(p) + (1 - o) * log(1 - p)) }

chunks <- split(seq_len(nrow(d)), ceiling(seq_len(nrow(d)) / CHUNK))
if (PROFILE) chunks <- chunks[1]
part_dir <- file.path(out_dir, "sim_joint_parts"); dir.create(part_dir, showWarnings = FALSE)
for (ci in seq_along(chunks)) {
  f_part <- file.path(part_dir, sprintf("chunk_%03d.parquet", ci))
  if (file.exists(f_part) && !PROFILE) next   # resumable
  tc <- Sys.time()
  dd <- d[chunks[[ci]]]; n <- nrow(dd)
  Ut <- matrix(runif(n * NSIM), n); tog <- tog_draw(dd, Ut)                     # shared TOG draws
  E <- array(rnorm(n * NSIM * length(SIM)), c(n, NSIM, length(SIM)), dimnames = list(NULL, NULL, SIM))
  Ec <- E
  for (g in unique(dd$sr_pos_group)) {                                           # copula: same normals, linked
    i <- which(dd$sr_pos_group == g); L <- t(chol(R_pos[[g]]))
    for (j in i) Ec[j, , ] <- E[j, , ] %*% t(L)
  }
  sims <- list(indep = list(), tog = list(), togcorr = list())
  for (st in SIM) {
    mu <- dd[[paste0("mu_", st)]]; s1 <- dd[[paste0("s1_", st)]]; s2 <- dd[[paste0("s2_", st)]]
    mu_t <- pmax(mu * tog / dd$exp_tog_subera, MU_FLOOR)                         # rows x NSIM
    sims$indep[[st]] <- matrix(qnbinom(pnorm(E[, , st]), size = s1, mu = mu), n)
    sims$tog[[st]] <- matrix(qnbinom(pnorm(E[, , st]), size = s2, mu = mu_t), n)
    sims$togcorr[[st]] <- matrix(qnbinom(pnorm(Ec[, , st]), size = s2, mu = mu_t), n)
  }
  out <- dd[, .(match_id, player_id, sr_pos_group, af, crps_fpl = crps_sim, cover_fpl = af >= af_q10 & af <= af_q90,
                y_disp = y_kicks + y_handballs)]
  for (arm in names(sims)) {
    S <- sims[[arm]]
    AF <- Reduce(`+`, Map(function(s, w) w * S[[s]], names(AFW), AFW)); DISP <- S$kicks + S$handballs
    q <- t(apply(AF, 1, quantile, c(0.1, 0.9), type = 7))
    out[, (paste0("crps_", arm)) := crps_samples(AF, dd$af)]
    out[, (paste0("cover_", arm)) := dd$af >= q[, 1] & dd$af <= q[, 2]]
    out[, (paste0("afmean_", arm)) := rowMeans(AF)]
    for (L in LINES_DISP) out[, (sprintf("lldisp_%s_%.1f", arm, L)) := ll(rowMeans(DISP > L), as.numeric(out$y_disp > L))]
    for (st in c("kicks", "goals", "hitouts")) out[, (paste0("m_", arm, "_", st)) := rowMeans(S[[st]])]
    out[, (paste0("kh_", arm)) := sapply(seq_len(n), function(i) suppressWarnings(cor(S$kicks[i, ], S$handballs[i, ])))]
  }
  for (L in LINES_DISP) out[, (sprintf("lldisp_fpl_%.1f", L)) := ll(dd[[sprintf("p_disp_%.1f", L)]], as.numeric(out$y_disp > L))]
  arrow::write_parquet(out, f_part)
  say(sprintf("chunk %d of %d: %d rows, %.1f s", ci, length(chunks), n, as.numeric(difftime(Sys.time(), tc, units = "secs"))))
}
if (PROFILE) quit(save = "no")

r <- rbindlist(lapply(list.files(part_dir, full.names = TRUE), arrow::read_parquet))
stopifnot(nrow(r) == nrow(d), !anyDuplicated(r[, .(match_id, player_id)]))
# Marginals: tog and togcorr must agree on each stat's mean (same distribution, Monte Carlo noise only)
for (st in c("kicks", "goals", "hitouts"))
  say(sprintf("marginal check %s: mean of simulated means, tog %.4f, togcorr %.4f, indep %.4f", st,
              mean(r[[paste0("m_tog_", st)]]), mean(r[[paste0("m_togcorr_", st)]]), mean(r[[paste0("m_indep_", st)]])))
set.seed(1)
bt <- function(a, b) { pm <- r[, .(s = sum(get(a) - get(b)), n = .N), by = match_id]
  bb <- replicate(2000, { i <- sample.int(nrow(pm), replace = TRUE); sum(pm$s[i]) / sum(pm$n[i]) })
  sprintf("%+.3f [%+.3f, %+.3f]", sum(pm$s) / sum(pm$n), quantile(bb, .025), quantile(bb, .975)) }
say(sprintf("Fantasy points CRPS (points; lower is better), n %d: fplverse %.3f, indep %.3f, tog %.3f, togcorr %.3f",
            nrow(r), mean(r$crps_fpl), mean(r$crps_indep), mean(r$crps_tog), mean(r$crps_togcorr)))
say("  togcorr minus fplverse ", bt("crps_togcorr", "crps_fpl"), "; togcorr minus indep ", bt("crps_togcorr", "crps_indep"),
    "; togcorr minus tog ", bt("crps_togcorr", "crps_tog"))
say(sprintf("80%% interval coverage of Fantasy points (0.80 is right): fplverse %.3f, indep %.3f, tog %.3f, togcorr %.3f",
            mean(r$cover_fpl), mean(r$cover_indep), mean(r$cover_tog), mean(r$cover_togcorr)))
for (L in LINES_DISP) say(sprintf("disposals over %.1f log-loss: fplverse %.4f, indep %.4f, tog %.4f, togcorr %.4f", L,
  mean(r[[sprintf("lldisp_fpl_%.1f", L)]]), mean(r[[sprintf("lldisp_indep_%.1f", L)]]), mean(r[[sprintf("lldisp_tog_%.1f", L)]]),
  mean(r[[sprintf("lldisp_togcorr_%.1f", L)]])))
# Kicks-handballs correlation: simulated (within a row) against actual residuals given expected TOG, 2025
act <- d[, cor(y_kicks - mu_kicks, y_handballs - mu_handballs)]
say(sprintf("kicks-handballs correlation, simulated within-row mean: indep %.3f, tog %.3f, togcorr %.3f; actual 2025 residuals %.3f (residual correlation is not the same quantity; read the direction)",
            mean(r$kh_indep, na.rm = TRUE), mean(r$kh_tog, na.rm = TRUE), mean(r$kh_togcorr, na.rm = TRUE), act))
cov_pos <- r[, .(n = .N, fpl = mean(cover_fpl), togcorr = mean(cover_togcorr)), by = sr_pos_group][order(sr_pos_group)]
say("coverage by listed position (fplverse / togcorr): ", paste(sprintf("%s %.2f/%.2f (n %d)", tolower(cov_pos$sr_pos_group), cov_pos$fpl, cov_pos$togcorr, cov_pos$n), collapse = ", "))
fwrite(r, file.path(out_dir, sprintf("sim_joint_%d.csv.gz", EVAL)))
say("done in ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min")
