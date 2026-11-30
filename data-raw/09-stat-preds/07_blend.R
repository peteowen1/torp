# Stat preds T4 step 4: the blend candidate (charter v1.2 section 8).
#
# A weighted average of the five ladders (b1 last 5 games, b2 the rating, b2b the July GAM, xgboost (a) from the
# rating and (b) from scratch), one weight set per stat, weights on the simplex, chosen to minimise mean RPS on
# 2023-2024 rows only and frozen (committed) before 2025 is scored. RPS of a mixture is quadratic in the weights,
# so the fit only needs the 5 x 5 cross-products of the ladders, accumulated in chunks.
# Caveat (state with any score): (a) and (b) were tuned on 2023-2024 folds, so their 2023-2024 predictions are
# slightly optimistic and the weights will lean toward them.
#
# Modes:  --fit <stats...>    writes data-raw/09-stat-preds/blend_weights_<stat>.json (refuses to overwrite)
#         --score <stats...>  requires those files committed as they stand; scores 2025 vs every component
# Run: powershell.exe -Command 'Rscript "data-raw/09-stat-preds/07_blend.R" --fit disposals'

suppressPackageStartupMessages(library(data.table))
say <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")
args <- commandArgs(trailingOnly = TRUE)
mode <- args[1]; stats <- args[-1]
stopifnot(mode %in% c("--fit", "--score"), length(stats) > 0)
# Evaluation season (charter: 2025 development, 2026 the holdout scored once with everything frozen).
# STATPREDS_EVAL=2026 loads 2026, walks forward into it, writes to cache-stat-preds-2026/ and refuses to retune.
EVAL <- as.integer(Sys.getenv("STATPREDS_EVAL", "2025")); stopifnot(EVAL %in% c(2025L, 2026L))
N_EVAL <- c(`2025` = 9931L, `2026` = 10028L)[[as.character(EVAL)]]
in_dir <- file.path("data-raw", "cache-stat-preds")
out_dir <- if (EVAL == 2025L) in_dir else file.path("data-raw", "cache-stat-preds-2026")
dir.create(out_dir, showWarnings = FALSE)
N_UPTO <- 48452L + if (EVAL == 2026L) 10028L else 0L   # rows in seasons 2021..EVAL
N_FROM23 <- 2L * 9931L + (EVAL == 2026L) * 9931L + N_EVAL   # rows in seasons 2023..EVAL
COMP <- c("b1", "b2", "b2b", "xa", "xb")

load_rows <- function(stat) {
  rd <- function(f, cols) as.data.table(arrow::read_parquet(file.path(out_dir, f), col_select = cols))
  b <- rd(paste0("baselines_", stat, ".parquet"), c("match_id", "player_id", "season", "y", "mu1", "mu2", "size"))
  g <- rd(paste0("gam_", stat, ".parquet"), c("match_id", "player_id", "mu_gam"))
  x <- rd(paste0("xgb_", stat, ".parquet"), c("match_id", "player_id", "mu_rating", "size_rating", "mu_scratch", "size_scratch"))
  d <- merge(merge(b[season %in% 2023:EVAL], g, by = c("match_id", "player_id")), x, by = c("match_id", "player_id"))
  n_exp <- c(`2023` = 9931L, `2024` = 9931L, `2025` = 9931L, `2026` = 10028L)[as.character(2023:EVAL)]
  got <- d[, .N, by = season][order(season)]
  stopifnot(identical(setNames(got$N, got$season), n_exp), !anyNA(d[, .(y, mu2, size, mu_rating, size_rating, mu_scratch, size_scratch)]))
  d
}

# CDF matrices of the five components for a set of rows, on 0..K (last bin forced to 1)
cdfs <- function(d) {
  K <- max(qnbinom(1 - 1e-7, size = c(d$size, d$size_rating, d$size_scratch), mu = c(d$mu2, d$mu_rating, d$mu_scratch)),
           qpois(1 - 1e-7, c(d$mu1, d$mu_gam)), d$y, na.rm = TRUE) + 1L
  ks <- 0:K; n <- nrow(d)
  nb <- function(mu, size) { m <- matrix(pnbinom(rep(ks, each = n), size = rep(size, K + 1), mu = rep(mu, K + 1)), n); m[, K + 1] <- 1; m }
  po_or_b2 <- function(mu, b2m) { h <- !is.na(mu); m <- b2m
    if (any(h)) { m[h, ] <- matrix(ppois(rep(ks, each = sum(h)), rep(mu[h], K + 1)), sum(h)); m[h, K + 1] <- 1 }; m }
  F2 <- nb(d$mu2, d$size)
  list(b1 = po_or_b2(d$mu1, F2), b2 = F2, b2b = po_or_b2(d$mu_gam, F2),
       xa = nb(d$mu_rating, d$size_rating), xb = nb(d$mu_scratch, d$size_scratch),
       O = outer(d$y, ks, "<=") * 1)
}
chunks <- function(n, size = 2000L) split(seq_len(n), ceiling(seq_len(n) / size))

if (mode == "--fit") {
  if (EVAL != 2025L) stop("--fit is only for the 2025 development run; the weights are frozen")
  for (st in stats) {
    f_out <- file.path("data-raw", "09-stat-preds", paste0("blend_weights_", st, ".json"))
    if (file.exists(f_out)) stop(f_out, " already exists: the weights are frozen.")
    d <- load_rows(st)[season %in% 2023:2024]
    A <- matrix(0, 5, 5, dimnames = list(COMP, COMP)); bv <- setNames(numeric(5), COMP); cc <- 0
    for (k in chunks(nrow(d))) {
      F <- cdfs(d[k])
      for (i in COMP) { bv[i] <- bv[i] + sum(F[[i]] * F$O); for (j in COMP) A[i, j] <- A[i, j] + sum(F[[i]] * F[[j]]) }
      cc <- cc + sum(F$O)
    }
    n <- nrow(d)
    rps_w <- function(w) as.numeric(t(w) %*% A %*% w - 2 * sum(w * bv) + cc) / n
    sm <- function(z) exp(c(0, z)) / sum(exp(c(0, z)))
    best <- NULL
    for (start in 1:5) {  # a few starts; the objective is convex on the simplex
      z0 <- rep(-3, 4); if (start > 1) z0[start - 1] <- 3
      o <- optim(z0, function(z) rps_w(sm(z)), method = "BFGS", control = list(reltol = 1e-12, maxit = 2000))
      if (is.null(best) || o$value < best$value) best <- o
    }
    w <- setNames(round(sm(best$par), 6), COMP)
    single <- sapply(COMP, function(cn) rps_w(as.numeric(COMP == cn)))
    say(sprintf("%s 2023-2024 (n %d): blend RPS %.5f; single components %s; weights %s", st, n, rps_w(w),
                paste(sprintf("%s %.5f", COMP, single), collapse = ", "), paste(sprintf("%s %.3f", COMP, w), collapse = ", ")))
    jsonlite::write_json(list(stat = st, fit_rows = "2023-2024", n = n, weights = as.list(w), rps_fit = rps_w(w),
                              rps_single_fit = as.list(single)), f_out, auto_unbox = TRUE, pretty = TRUE, digits = 8)
  }
  say("wrote the weights. Commit them before running --score.")
  quit(save = "no")
}

# --score ----
git_out <- function(a) tryCatch(suppressWarnings(system2("git", a, stdout = TRUE, stderr = FALSE)), error = function(e) character(0))
res <- list()
for (st in stats) {
  f_in <- file.path("data-raw", "09-stat-preds", paste0("blend_weights_", st, ".json"))
  stopifnot(file.exists(f_in))
  tracked <- length(git_out(c("ls-files", "--error-unmatch", f_in))) > 0
  dirty <- length(git_out(c("status", "--porcelain", "--", f_in))) > 0
  same <- identical(paste(git_out(c("show", paste0("HEAD:", f_in))), collapse = "\n"), paste(readLines(f_in, warn = FALSE), collapse = "\n"))
  if (!tracked || dirty || !same) stop(f_in, " is not committed as it stands: commit the frozen weights before scoring.")
  w <- unlist(jsonlite::read_json(f_in)$weights)[COMP]
  d <- load_rows(st)[season == EVAL]
  rps <- matrix(NA_real_, nrow(d), 6, dimnames = list(NULL, c(COMP, "blend")))
  for (k in chunks(nrow(d))) {
    F <- cdfs(d[k])
    for (cn in COMP) rps[k, cn] <- rowSums((F[[cn]] - F$O)^2)
    Fm <- Reduce(`+`, Map(function(cn, wi) wi * F[[cn]], COMP, w))
    rps[k, "blend"] <- rowSums((Fm - F$O)^2)
  }
  d <- cbind(d, as.data.table(rps))
  best_single <- COMP[which.min(colMeans(rps[, COMP]))]
  pm <- d[, .(dd = sum(blend - get(best_single)), n = .N), by = match_id]
  set.seed(20261130)
  bb <- replicate(2000, { k <- sample.int(nrow(pm), replace = TRUE); sum(pm$dd[k]) / sum(pm$n[k]) })
  res[[st]] <- data.table(stat = st, n = nrow(d), t(colMeans(rps)), best_single = best_single,
                          blend_minus_best = sum(pm$dd) / sum(pm$n), lo = quantile(bb, 0.025), hi = quantile(bb, 0.975),
                          w = paste(sprintf("%s %.2f", COMP, w), collapse = " "))
  say(sprintf("%s 2025 (n %d): blend %.4f, best single %s %.4f, blend minus best %+.4f [%+.4f, %+.4f]", st, nrow(d),
              mean(d$blend), best_single, mean(d[[best_single]]), res[[st]]$blend_minus_best, res[[st]]$lo, res[[st]]$hi))
}
out <- rbindlist(res)
fwrite(out, file.path(out_dir, "blend_scores.csv"))
options(width = 220); print(out, digits = 4)
