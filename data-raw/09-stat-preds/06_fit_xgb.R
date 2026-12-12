# Stat preds T4 step 3: the two xgboost candidates (charter v1.2 section 8), one stat at a time.
#
# Candidates, same features and folds, count:poisson:
#   (a) "rating": base_margin = log(stat rating x expected TOG) -- with no trees it returns baseline 2's mean;
#   (b) "scratch": base_margin = log(expected TOG).
# Expected TOG is T3's exp_tog_subera. Ladder: negative binomial with one size per stat, fitted on
# out-of-sample predictions only (the early-stopping rounds, plus every round already scored in the walk).
# Not mixed over the T3 distribution yet, because the baselines are not (one axis at a time).
#
# Modes (run in order):
#   --profile <stat>  identity check (no trees = baseline 2) and the time of one fit
#   --tune <stat>     inner walk-forward folds inside 2023-2024 only; writes the chosen settings to
#                     data-raw/09-stat-preds/xgb_params_<stat>.json, which is committed BEFORE --score
#   --score <stat>    walk forward 2023-2025 at the frozen settings, score 2025 against baselines 1, 2, 2b
# Tie rule, fixed before any fold was scored: lowest mean fold RPS; any setting within 0.1% of the best
# counts as tied, and ties go to the shallower tree, then the larger min_child_weight.
# Refit cadence (charter section 2): a per-round refit costs ~9.5 s a fit at eta 0.1, about 5 h for the 12 stats over
# 2023-2025 at both candidates, over the charter's 2 h, so both candidates refit every REFIT_EVERY = 4 rounds
# and the rounds between use the latest fit (trained on rows before its own fit date).
# Early stopping picks the tree count on the last 4 training rounds; the model is then refit on every
# training row with that count. The test round is never seen. 2026 (holdout) is not loaded.
# Run: powershell.exe -Command 'Rscript "data-raw/09-stat-preds/06_fit_xgb.R" --profile disposals'

suppressPackageStartupMessages({ library(data.table); library(xgboost) })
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
NTHREAD <- 4L
FLOOR_MU <- 0.01
ES_ROUNDS <- 4L
REFIT_EVERY <- 4L

args <- commandArgs(trailingOnly = TRUE)
mode <- args[1]; stat <- args[2]
stopifnot(mode %in% c("--profile", "--tune", "--score"), !is.na(stat))
params_file <- file.path("data-raw", "09-stat-preds", paste0("xgb_params_", stat, ".json"))

# Data ----
ft <- as.data.table(arrow::read_parquet(file.path(in_dir, "features.parquet")))
ft <- ft[season < HOLDOUT]
stopifnot(nrow(ft) == N_UPTO, max(ft$season) < HOLDOUT)
tg <- as.data.table(arrow::read_parquet(file.path(out_dir, "tog_preds.parquet"), col_select = c("match_id", "player_id", "exp_tog_subera")))
ft <- merge(ft, tg, by = c("match_id", "player_id"))
stopifnot(nrow(ft) == N_UPTO, !anyNA(ft$exp_tog_subera))
ft[, y := get(stat)]
ft[, mu_rating := get(paste0("sr_", stat, "_rating")) * exp_tog_subera]
n_floor <- ft[mu_rating < FLOOR_MU, .N]
say("rows: ", nrow(ft), "; rating x expected TOG under ", FLOOR_MU, " (floored for the log): ", n_floor)
ft[, `:=`(bm_rating = log(pmax(mu_rating, FLOOR_MU)), bm_scratch = log(pmax(exp_tog_subera, 1e-3)))]

# Features: a whitelist, then guards ----
CORE <- c("disposals", "kicks", "handballs", "marks", "tackles", "goals", "behinds", "hitouts",
          "frees_for", "frees_against", "clangers", "turnovers", "clearances", "inside50s")
nm <- names(ft)
feat <- nm[grepl("^sr_.*_rating$|_last[135]$|^opp_conc_ratio_|^team_rate_ratio_|^sr_(n|wt)_(games|80s)$|^sr_.*_(n80s|wt80s)$", nm)]
feat <- c(feat, intersect(c("home", "is_sub", "is_bench", "games_before", "tog_last3_mean", "days_since_last",
  "team_epr", "team_epr_recv", "team_epr_disp", "team_epr_spoil", "team_xrapm", "opp_epr", "opp_epr_recv",
  "opp_epr_disp", "opp_epr_spoil", "opp_xrapm", "epr_diff", "travel_km", "opp_travel_km", "interstate",
  "team_days_rest", "fc_temp", "fc_precip", "fc_wind", "fc_humidity", "round", "exp_tog_subera"), nm))
ft[is.na(named_pos_group), named_pos_group := "BENCH"]  # 4 rows in 2026, none before (T3 does the same)
for (lv in sort(unique(ft$named_pos_group))) { cn <- paste0("slot_", lv); ft[, (cn) := as.integer(named_pos_group == lv)]; feat <- c(feat, cn) }
for (lv in sort(unique(ft$sr_pos_group))) { cn <- paste0("listed_", lv); ft[, (cn) := as.integer(sr_pos_group == lv)]; feat <- c(feat, cn) }
banned <- c("tog", CORE, "y", "match_id", "player_id", "match_date", "sr_ref_date", "season", "team", "opp", "venue_name")
stopifnot(!any(feat %in% banned), !anyDuplicated(feat))
X_all <- as.matrix(ft[, ..feat])
storage.mode(X_all) <- "double"
cors <- suppressWarnings(abs(cor(X_all, ft$y, use = "pairwise.complete.obs"))[, 1])
same <- vapply(seq_along(feat), function(j) isTRUE(all.equal(X_all[, j], as.numeric(ft$y), check.attributes = FALSE)), logical(1))
say("features: ", length(feat), "; highest |cor| with ", stat, ": ",
    paste(sprintf("%s %.3f", names(sort(cors, decreasing = TRUE))[1:5], sort(cors, decreasing = TRUE)[1:5]), collapse = ", "))
stopifnot(!any(same), max(cors, na.rm = TRUE) < 0.98)

# Training-row rule (30 Nov): the table and the stat ratings both start in 2021, so a 2021 row with few
# "earlier games" is usually an established player seen for the first time (673 rows with none, averaging
# 14.5 disposals against 9.6 for real debutants in 2022-2025). Training rows must be from 2022 on or have
# at least 5 earlier games. Scored rows are never filtered.
ft[, row_i := .I]
ft[, train_ok := season >= 2022L | games_before >= 5L]
refs_all <- sort(unique(ft$sr_ref_date))

dm <- function(idx, cand) xgb.DMatrix(X_all[idx, , drop = FALSE], label = ft$y[idx],
                                      base_margin = ft[[paste0("bm_", cand)]][idx], nthread = NTHREAD)

nb_size_ml <- function(y, mu) exp(optimize(function(ls) -sum(dnbinom(y, size = exp(ls), mu = mu, log = TRUE)), c(-3, 9))$minimum)
rps_nb <- function(y, mu, size, chunk = 2000L) {
  size <- rep(size, length.out = length(y))
  if (length(y) > chunk) {
    g <- ceiling(seq_along(y) / chunk)
    return(unlist(lapply(split(seq_along(y), g), function(k) rps_nb(y[k], mu[k], size[k], chunk))))
  }
  K <- max(qnbinom(1 - 1e-7, size = size, mu = mu), y) + 1L
  ks <- 0:K; n <- length(y)
  cdf <- matrix(pnbinom(rep(ks, each = n), size = rep(size, K + 1), mu = rep(mu, K + 1)), n)
  cdf[, K + 1] <- 1
  rowSums((cdf - outer(y, ks, "<=") * 1)^2)
}

# One fit: early stopping on the last ES_ROUNDS training rounds, then refit on all training rows
fit_one <- function(train_idx, cand, p) {
  tr_refs <- sort(unique(ft$sr_ref_date[train_idx]))
  val_refs <- tail(tr_refs, ES_ROUNDS)
  val_idx <- train_idx[ft$sr_ref_date[train_idx] %in% val_refs]
  fit_idx <- setdiff(train_idx, val_idx)
  stopifnot(max(ft$match_date[fit_idx]) < min(ft$match_date[val_idx]))
  prm <- c(list(objective = "count:poisson", nthread = NTHREAD, tree_method = "hist", seed = 1L), p)
  dv <- dm(val_idx, cand)
  m0 <- xgb.train(params = prm, data = dm(fit_idx, cand), nrounds = 3000, evals = list(val = dv),
                  early_stopping_rounds = 50, verbose = 0)
  best <- xgb.attr(m0, "best_iteration")
  best <- if (is.null(best)) 3000L else as.integer(best) + 1L
  val_pred <- predict(m0, dv, iterationrange = c(1L, best))
  m <- xgb.train(params = prm, data = dm(train_idx, cand), nrounds = best, verbose = 0)
  list(model = m, best = best, val = data.table(row_i = val_idx, y = ft$y[val_idx], mu = val_pred))
}

if (mode == "--profile") {
  # Identity: candidate (a) with no learning returns baseline 2's mean exactly
  idx <- which(ft$season == 2024L)
  m_id <- xgb.train(params = list(objective = "count:poisson", eta = 0, max_depth = 1, nthread = NTHREAD),
                    data = dm(idx, "rating"), nrounds = 1, verbose = 0)
  p_id <- predict(m_id, dm(idx, "rating"))
  b2 <- as.data.table(arrow::read_parquet(file.path(out_dir, paste0("baselines_", stat, ".parquet")),
                                          col_select = c("match_id", "player_id", "mu2", "size", "rps_b2")))
  chk <- merge(ft[idx, .(match_id, player_id, y, mu_rating)][, p := p_id], b2, by = c("match_id", "player_id"))
  chk <- chk[mu_rating >= FLOOR_MU]
  rps_id <- rps_nb(chk$y, chk$p, chk$size)
  say(sprintf("identity (no trees) vs baseline 2, 2024, n %d: max |mean diff| %.2e, max |RPS diff| %.2e",
              nrow(chk), max(abs(chk$p - chk$mu2)), max(abs(rps_id - chk$rps_b2))))
  stopifnot(max(abs(chk$p - chk$mu2)) < 1e-4, max(abs(rps_id - chk$rps_b2)) < 1e-4)
  r <- refs_all[ft[, which(refs_all == sort(unique(sr_ref_date[season == 2025L]))[10])]]
  for (cand in c("rating", "scratch")) {
    t0 <- Sys.time()
    f <- fit_one(which(ft$match_date < sort(unique(ft$sr_ref_date[ft$season == 2025L]))[10]), cand,
                 list(eta = 0.05, max_depth = 5, min_child_weight = 20, subsample = 0.8, colsample_bytree = 0.5))
    say(sprintf("profile %s: one fit (early stop + refit) %.1f s, %d trees", cand,
                as.numeric(difftime(Sys.time(), t0, units = "secs")), f$best))
  }
  quit(save = "no")
}

GRID <- CJ(max_depth = c(3L, 5L), min_child_weight = c(20, 100))
BASE_P <- list(eta = 0.1, subsample = 0.8, colsample_bytree = 0.5, lambda = 1)

if (mode == "--tune") {
  if (EVAL != 2025L) stop("--tune is only for the 2025 development run; the settings are frozen")
  if (file.exists(params_file)) stop(params_file, " already exists: the settings are frozen. Delete it only to redo the tuning on purpose.")
  fold_refs <- sort(unique(ft$sr_ref_date[ft$season %in% 2023:2024]))
  fold_refs <- fold_refs[seq(2, length(fold_refs), by = 3)]
  say("tuning on ", length(fold_refs), " fold rounds inside 2023-2024 (", min(fold_refs), " to ", max(fold_refs), "), ",
      nrow(GRID), " settings x 2 candidates")
  res <- list()
  for (cand in c("rating", "scratch")) for (g in seq_len(nrow(GRID))) {
    p <- c(BASE_P, as.list(GRID[g]))
    sc <- rbindlist(lapply(fold_refs, function(r) {
      f <- fit_one(which(ft$match_date < r & ft$train_ok), cand, p)
      te <- which(ft$sr_ref_date == r)
      mu <- predict(f$model, dm(te, cand))
      size <- nb_size_ml(f$val$y, f$val$mu)
      data.table(ref = r, n = length(te), rps = mean(rps_nb(ft$y[te], mu, size)), trees = f$best, size = size)
    }))
    res[[length(res) + 1]] <- data.table(cand = cand, GRID[g], rps = sum(sc$rps * sc$n) / sum(sc$n),
                                         trees = median(sc$trees), size = median(sc$size), n = sum(sc$n))
    say(sprintf("  %s depth %d mcw %d: fold RPS %.4f (n %d), median trees %d", cand, GRID$max_depth[g],
                as.integer(GRID$min_child_weight[g]), tail(res, 1)[[1]]$rps, sum(sc$n), as.integer(median(sc$trees))))
  }
  res <- rbindlist(res)
  chosen <- res[, {
    best <- min(rps); tied <- .SD[rps <= best * 1.001][order(max_depth, -min_child_weight)][1]
    tied
  }, by = cand]
  print(res, digits = 5)
  jsonlite::write_json(list(stat = stat, tie_rule = "lowest fold RPS; within 0.1% tied; shallower, then larger min_child_weight",
                            base = BASE_P, fold_refs = as.character(fold_refs), features = feat,
                            chosen = chosen, grid = res), params_file, auto_unbox = TRUE, pretty = TRUE, digits = 8)
  say("wrote ", params_file, ". Commit it before running --score.")
  quit(save = "no")
}

# --score ----
stopifnot(file.exists(params_file))
pj <- jsonlite::read_json(params_file, simplifyVector = TRUE)
git_out <- function(a) tryCatch(suppressWarnings(system2("git", a, stdout = TRUE, stderr = FALSE)), error = function(e) character(0))
tracked <- length(git_out(c("ls-files", "--error-unmatch", params_file))) > 0
dirty <- length(git_out(c("status", "--porcelain", "--", params_file))) > 0
head_copy <- paste(git_out(c("show", paste0("HEAD:", params_file))), collapse = "
")
disk_copy <- paste(readLines(params_file, warn = FALSE), collapse = "
")
if (!tracked || dirty || !identical(head_copy, disk_copy))
  stop(params_file, " is not committed as it stands (tracked: ", tracked, ", uncommitted changes: ", dirty,
       "): commit the frozen settings before scoring.")
sha <- git_out(c("log", "-1", "--format=%h", "--", params_file))
say("settings file md5 ", unname(tools::md5sum(params_file)))
say("frozen settings from ", params_file, " at commit ", sha)
stopifnot(identical(pj$features, feat))
refs <- sort(unique(ft$sr_ref_date[ft$season %in% 2023:EVAL]))
preds <- list()
for (cand in c("rating", "scratch")) {
  chosen <- as.data.frame(pj$chosen); ch <- chosen[chosen[["cand"]] == cand, , drop = FALSE]
  stopifnot(nrow(ch) == 1L)
  p <- c(pj$base, list(max_depth = ch$max_depth, min_child_weight = ch$min_child_weight))
  pool <- data.table(row_i = integer(0), y = numeric(0), mu = numeric(0), pos = character(0))
  MIN_POS_N <- 300L  # a position gets its own NB size once its out-of-sample pool has this many rows
  t0 <- Sys.time()
  f <- NULL
  for (i in seq_along(refs)) {
    r <- refs[i]
    if ((i - 1L) %% REFIT_EVERY == 0L) {
      tr_idx <- which(ft$match_date < r & ft$train_ok)
      f <- fit_one(tr_idx, cand, p); fit_date <- r
    }
    te <- which(ft$sr_ref_date == r)
    stopifnot(max(ft$match_date[tr_idx]) < min(ft$match_date[te]), !any(te %in% tr_idx))
    mu <- predict(f$model, dm(te, cand))
    v <- f$val[!row_i %in% pool$row_i]
    oos <- rbind(pool, data.table(row_i = v$row_i, y = v$y, mu = v$mu, pos = ft$sr_pos_group[v$row_i]))
    size_all <- nb_size_ml(oos$y, oos$mu)
    pos_n <- oos[, .N, by = pos]
    pos_size <- oos[pos %in% pos_n[N >= MIN_POS_N, pos], .(size = nb_size_ml(y, mu)), by = pos]
    te_pos <- ft$sr_pos_group[te]
    size <- fifelse(te_pos %in% pos_size$pos, pos_size$size[match(te_pos, pos_size$pos)], size_all)
    preds[[length(preds) + 1]] <- data.table(row_i = te, cand = cand, mu = mu, size = size, trees = f$best,
                                             fit_date = fit_date, size_own_pos = te_pos %in% pos_size$pos)
    pool <- rbind(pool, data.table(row_i = te, y = ft$y[te], mu = mu, pos = te_pos))  # scored rows join the out-of-sample pool
    if (i %% 15 == 0) say("  ", cand, ": ", i, " of ", length(refs), " rounds, ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min")
    if (i == length(refs)) {
      imp <- xgb.importance(model = f$model)
      say("  ", cand, " top 15 features by gain (last fit): ", paste(sprintf("%s %.3f", imp$Feature[1:15], imp$Gain[1:15]), collapse = ", "))
    }
  }
}
pr <- dcast(rbindlist(preds), row_i ~ cand, value.var = c("mu", "size", "trees", "fit_date", "size_own_pos"))
pr <- merge(ft[, .(row_i, match_id, player_id, season, games_before, sr_pos_group, y)], pr, by = "row_i")
stopifnot(nrow(pr) == ft[season %in% 2023:EVAL, .N], !anyNA(pr$mu_rating), !anyNA(pr$mu_scratch))
arrow::write_parquet(pr, file.path(out_dir, paste0("xgb_", stat, ".parquet")))  # predictions first, scores after
say("2025 rows on their own position's NB size: (a) ", pr[season == EVAL, mean(size_own_pos_rating)],
    ", (b) ", pr[season == EVAL, mean(size_own_pos_scratch)])
pr[, `:=`(rps_xa = rps_nb(y, mu_rating, size_rating), rps_xb = rps_nb(y, mu_scratch, size_scratch))]
arrow::write_parquet(pr, file.path(out_dir, paste0("xgb_", stat, ".parquet")))

# Score 2025 in one pass against the baselines, on matched rows ----
b <- as.data.table(arrow::read_parquet(file.path(out_dir, paste0("baselines_", stat, ".parquet")),
                                       col_select = c("match_id", "player_id", "rps_b1", "rps_b2", "mean_b1", "mu2", "size")))
g <- as.data.table(arrow::read_parquet(file.path(out_dir, paste0("gam_", stat, ".parquet")),
                                       col_select = c("match_id", "player_id", "rps_b2b", "mean_b2b")))
s <- merge(merge(pr[season == EVAL], b, by = c("match_id", "player_id")), g, by = c("match_id", "player_id"))
stopifnot(nrow(s) == N_EVAL)
s[, `:=`(rps_xa_b2size = rps_nb(y, mu_rating, size), rps_xb_b2size = rps_nb(y, mu_scratch, size))]
s[, hist_band := fcase(games_before == 0L, "0", games_before <= 4L, "1-4", default = "5+")]
summ <- function(dt) dt[, .(n = .N, rps_b1 = mean(rps_b1), rps_b2 = mean(rps_b2), rps_b2b = mean(rps_b2b),
                            rps_xa = mean(rps_xa), rps_xb = mean(rps_xb),
                            rps_xa_b2size = mean(rps_xa_b2size), rps_xb_b2size = mean(rps_xb_b2size),
                            mae_b2 = mean(abs(mu2 - y)), mae_xa = mean(abs(mu_rating - y)), mae_xb = mean(abs(mu_scratch - y)))]
tab <- rbind(summ(s)[, hist_band := "all"], s[, summ(.SD), by = hist_band], fill = TRUE)
fwrite(tab, file.path(out_dir, paste0("xgb_scores_", stat, ".csv")))
options(width = 220); print(tab, digits = 4)
set.seed(20261130)
boot <- function(col_a, col_b) {
  pm <- s[, .(d = sum(get(col_a) - get(col_b)), n = .N), by = match_id]
  bb <- replicate(2000, { k <- sample.int(nrow(pm), replace = TRUE); sum(pm$d[k]) / sum(pm$n[k]) })
  sprintf("%+.4f [%+.4f, %+.4f]", sum(pm$d) / sum(pm$n), quantile(bb, 0.025), quantile(bb, 0.975))
}
for (x in c("rps_xa", "rps_xb")) for (bl in c("rps_b1", "rps_b2", "rps_b2b"))
  say(sprintf("%s 2025 RPS %s minus %s (n %d): %s", stat, x, bl, nrow(s), boot(x, bl)))
say("done in ", round(as.numeric(difftime(Sys.time(), t_start, units = "mins")), 1), " min")
