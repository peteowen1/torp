# Stat preds T6 (a): File 1 backtest files, 2025 and 2026, in fplverse's published shape (its brief section 4b).
#
# One row per player x match x stat, each stat from the model the 2026 holdout shipped (ship_decision_2026.csv):
# blend (mixture of the five ladders), xgboost (a) or (b) (negative binomial), or the July GAM (Poisson; baseline 2
# where the player had no earlier game). Rows are the walk-forward predictions already on disk: 2025 from
# data-raw/cache-stat-preds/, 2026 from data-raw/cache-stat-preds-2026/. Horizon is 1 (only the next match was
# scored). `exp_exposure` is T3's expected TOG; `exposure_sd` the spread of T3's mixture from its 20 quantiles.
# The pmf runs from 0 to the stat's cap, the last entry holding the tail. Nothing is published here.
# Output: data-raw/cache-stat-preds-files/player_stat_preds_backtest_<season>.parquet
# Run: powershell.exe -Command 'Rscript "data-raw/09-stat-preds/12_backtest_files.R"'

suppressPackageStartupMessages(library(data.table))
say <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")
MODEL_VERSION <- "torp-statpreds-v1"
COMP <- c("b1", "b2", "b2b", "xa", "xb")
STATS <- c("disposals", "kicks", "handballs", "marks", "tackles", "goals", "behinds", "hitouts",
           "frees_for", "frees_against", "clangers", "turnovers", "clearances", "inside50s")
dirs <- c(`2025` = file.path("data-raw", "cache-stat-preds"), `2026` = file.path("data-raw", "cache-stat-preds-2026"))
out_dir <- file.path("data-raw", "cache-stat-preds-files"); dir.create(out_dir, showWarnings = FALSE)
ship <- fread(file.path(dirs[["2026"]], "ship_decision_2026.csv"))
stopifnot(setequal(ship$stat, STATS), all(ship$ships %in% c("xa", "xb", "blend", "b2b")))
generated <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

feat <- as.data.table(arrow::read_parquet(file.path(dirs[["2025"]], "features.parquet"),
  col_select = c("match_id", "player_id", "season", "round", "sr_ref_date", "team", "opp", "home")))

for (yr in c(2025L, 2026L)) {
  dd <- dirs[[as.character(yr)]]
  tq <- NULL
  rows <- list()
  for (st in STATS) {
    src <- ship[stat == st, ships]
    rd <- function(f, cols) as.data.table(arrow::read_parquet(file.path(dd, f), col_select = cols))
    b <- rd(paste0("baselines_", st, ".parquet"), c("match_id", "player_id", "season", "y", "mu1", "mu2", "size"))[season == yr]
    g <- rd(paste0("gam_", st, ".parquet"), c("match_id", "player_id", "mu_gam"))
    x <- rd(paste0("xgb_", st, ".parquet"), c("match_id", "player_id", "mu_rating", "size_rating", "mu_scratch", "size_scratch"))
    d <- merge(merge(b, g, by = c("match_id", "player_id")), x, by = c("match_id", "player_id"))
    n_exp <- c(`2025` = 9931L, `2026` = 10028L)[[as.character(yr)]]
    stopifnot(nrow(d) == n_exp, !anyDuplicated(d[, .(match_id, player_id)]))
    if (is.null(tq)) {  # T3 exposure, same for every stat
      m <- as.data.table(arrow::read_parquet(file.path(dd, "togmix_xa_disposals.parquet")))
      qc <- grep("^tog_q", names(m), value = TRUE)
      tq <- m[, .(match_id, player_id, exp_exposure = exp_tog_subera, exposure_sd = apply(as.matrix(.SD), 1, sd)), .SDcols = qc]
      stopifnot(nrow(tq) == n_exp)
    }
    w <- unlist(jsonlite::read_json(file.path("data-raw", "09-stat-preds", paste0("blend_weights_", st, ".json")))$weights)[COMP]
    w <- w / sum(w)  # saved rounded to 6 decimals; the sum can be 1 +- 1e-6
    cap <- max(qnbinom(1 - 1e-6, size = min(d$size, d$size_rating, d$size_scratch), mu = max(d$mu2, d$mu_rating, d$mu_scratch)), max(d$y)) + 1L
    cap <- min(cap, 200L)
    ks <- 0:cap; n <- nrow(d)
    nb <- function(mu, size) matrix(pnbinom(rep(ks, each = n), size = rep(size, cap + 1), mu = rep(mu, cap + 1)), n)
    po_or <- function(mu, alt) { h <- !is.na(mu); m <- alt
      if (any(h)) m[h, ] <- matrix(ppois(rep(ks, each = sum(h)), rep(mu[h], cap + 1)), sum(h)); m }
    F <- switch(src,
      xa = nb(d$mu_rating, d$size_rating), xb = nb(d$mu_scratch, d$size_scratch),
      b2b = po_or(d$mu_gam, nb(d$mu2, d$size)),
      blend = { F2 <- nb(d$mu2, d$size)
        w["b1"] * po_or(d$mu1, F2) + w["b2"] * F2 + w["b2b"] * po_or(d$mu_gam, F2) +
          w["xa"] * nb(d$mu_rating, d$size_rating) + w["xb"] * nb(d$mu_scratch, d$size_scratch) })
    F[, cap + 1] <- 1
    P <- cbind(F[, 1], F[, -1, drop = FALSE] - F[, -(cap + 1), drop = FALSE])
    if (anyNA(P) || min(P) < -1e-9) stop(sprintf("%s: bad pmf: NA %d, min %.3g, cap %d, NA in F %d", st, sum(is.na(P)), suppressWarnings(min(P, na.rm = TRUE)), cap, sum(is.na(F))))
    stopifnot(max(abs(rowSums(P) - 1)) < 1e-9)
    mean_ <- as.numeric(P %*% ks); var_ <- as.numeric(P %*% ks^2) - mean_^2
    qf <- function(p) ks[max.col(F >= p - 1e-12, ties.method = "first")]
    out <- data.table(match_id = d$match_id, player_id = d$player_id, stat = st, mean = mean_, var = var_,
                      q05 = qf(0.05), q25 = qf(0.25), q50 = qf(0.5), q75 = qf(0.75), q95 = qf(0.95),
                      pmf = lapply(seq_len(n), function(i) round(P[i, ], 8)), source = src, actual = d$y)
    rows[[st]] <- out
    say(sprintf("%d %s: %d rows, source %s, cap %d, mean predicted %.3f vs actual %.3f", yr, st, n, src, cap, mean(mean_), mean(d$y)))
  }
  r <- rbindlist(rows)
  r <- merge(r, tq, by = c("match_id", "player_id"))
  r <- merge(r, feat, by = c("match_id", "player_id"))
  stopifnot(nrow(r) == length(STATS) * c(`2025` = 9931L, `2026` = 10028L)[[as.character(yr)]])
  r[, `:=`(generated_utc = generated, asof_date = as.character(sr_ref_date), model_version = MODEL_VERSION, kind = "backtest",
           horizon = 1L, team_id = team, opp_team_id = opp, rate_full = mean / pmax(exp_exposure, 0.05))]
  setcolorder(r, c("generated_utc", "asof_date", "model_version", "kind", "season", "round", "match_id", "horizon",
                   "player_id", "team_id", "opp_team_id", "home", "stat", "exp_exposure", "exposure_sd", "rate_full",
                   "mean", "var", "pmf", "q05", "q25", "q50", "q75", "q95", "source", "actual"))
  r[, c("sr_ref_date", "team", "opp") := NULL]
  f <- file.path(out_dir, sprintf("player_stat_preds_backtest_%d.parquet", yr))
  arrow::write_parquet(r, f)
  say("wrote ", f, ": ", nrow(r), " rows x ", ncol(r), " cols")
}
