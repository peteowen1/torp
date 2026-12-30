# Stat preds T6 (b): 2027 Rounds 1-6 forecast-row builder + Nailed On / fplverse File 1 schema check.
#
# Plan: docs/plans/STAT-PREDS-PLAN.md (T6 (b)). Contract: nailedon/docs/plans/next-game-stat-models.md (4b).
#
# Builds the unplayed 2027 pre-season forecast feature frame around a single ASOF date (default: first match
# of 2027 Round 1) for every rostered player in `player_details_2027` across each club's next N = 6 scheduled
# matches in `fixtures_2027`, verifies 100% feature parity with the frozen 14-stat XGBoost feature set
# (`xgb_params_<stat>.json`), fits T3 TOG (`subera`, era = "none") on 2021-2026 to produce `exp_exposure` and
# `exposure_sd`, and validates the exact 25-column File 1 (`player_stat_preds`) schema + domain anchors.
#
# Pre-team-naming rules (Pete, 30 Nov 2026):
#   - Slot: mix over each player's 2026 slot shares (on-field position vs BENCH; no SUB in 2026/2027).
#     A player with no 2026 games is 100% on-field in his listed 6-level `sr_pos_group`.
#   - Team & opponent strength: torp's pre-lineup path `.build_week_ratings()` on latest `torp_ratings`
#     mapped onto 2027 club lists (`player_details_2027`) weighted by `pred_tog`, plus as-of `xrapm`.
#   - Stat ratings: estimated at `ASOF` via `estimate_player_stat_ratings()` (NOT stale last-2026 rows);
#     unplayed 2027 draftees/rookies take the 2027 unplayed listed-position prior (`STAT_RATE_LISTED_POS_PRIOR`).
#   - Weather: `NA` pre-season (matches 2021-2023 training rows).
#   - Horizons 1-6 share the as-of form/ratings/games_before; rest, round, home/away, opponent, and travel
#     come from `fixtures_2027`.
#
# Safety:
#   - Runs in DRY-RUN mode by default (writes nothing; prints full feature/schema/anchor audit).
#   - Pass `--write-cache` to save `forecast_2027_features.parquet` to `data-raw/cache-stat-preds-files/`.
#   - NEVER publishes to GitHub Releases or R2 (Pete's explicit approval is required for T6 (d)).
#
# Run: powershell.exe -Command 'Rscript "data-raw/09-stat-preds/13_forecast_2027.R"'
#      powershell.exe -Command 'Rscript "data-raw/09-stat-preds/13_forecast_2027.R" --asof 2027-03-17 --horizons 6 --write-cache'

suppressPackageStartupMessages({
  library(data.table)
  suppressMessages(devtools::load_all(".", quiet = TRUE))
})
options(torp.local_data_dir = NA)
say <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")
t_start <- Sys.time()

# CLI args ----
args <- commandArgs(trailingOnly = TRUE)
if (any(grepl("publish|upload|release", args, ignore.case = TRUE))) {
  stop("Publishing is disabled in 13_forecast_2027.R (T6 (b) builder only; publishing requires Pete's explicit approval).")
}
arg_val <- function(flag, default) {
  i <- match(flag, args)
  if (!is.na(i) && i < length(args)) args[i + 1L] else default
}
WRITE_CACHE <- "--write-cache" %in% args
DRY_RUN     <- !WRITE_CACHE
HORIZONS    <- as.integer(arg_val("--horizons", "6"))
ASOF_ARG    <- arg_val("--asof", "")
SEASON      <- 2027L
OPP_WINDOW  <- 10L
EXIT_T      <- 0.5
MODEL_VERSION <- "torp-statpreds-v1-prelim"

CORE <- c("disposals", "kicks", "handballs", "marks", "tackles", "goals", "behinds", "hitouts",
          "frees_for", "frees_against", "clangers", "turnovers", "clearances", "inside50s")
FILE1_COLS <- c("generated_utc", "asof_date", "model_version", "kind", "season", "round", "match_id",
                "horizon", "player_id", "team_id", "opp_team_id", "home", "stat", "exp_exposure",
                "exposure_sd", "rate_full", "mean", "var", "pmf", "q05", "q25", "q50", "q75", "q95", "source")

say("mode: ", if (DRY_RUN) "DRY-RUN (no files written)" else "WRITE-CACHE (local only, zero publish)",
    " | season ", SEASON, " | horizons 1..", HORIZONS)

# 1. Guard: 14-stat 2026 ship table + frozen feature contract ----
ship_path <- file.path("data-raw", "cache-stat-preds-2026", "ship_decision_2026.csv")
stopifnot(file.exists(ship_path))
ship <- fread(ship_path)
stopifnot(nrow(ship) == 14L, setequal(ship$stat, CORE), all(ship$ships %in% c("xa", "xb", "blend", "b2b")))
say("14-stat ship guard OK: ", paste(sprintf("%s=%s", ship$stat, ship$ships), collapse = ", "))

xgb_ref_json <- jsonlite::read_json(file.path("data-raw", "09-stat-preds", "xgb_params_clearances.json"),
                                    simplifyVector = TRUE)
EXPECTED_XGB_FEATS <- xgb_ref_json$features
stopifnot(length(EXPECTED_XGB_FEATS) == 202L)

# 2. Load 2027 fixtures & 2027 club lists ----
pd27 <- as.data.table(load_player_details(SEASON))
stopifnot(nrow(pd27) > 700L, uniqueN(pd27$team) == 18L, !anyDuplicated(pd27$player_id))
teams_18 <- sort(unique(pd27$team))
pd27[, sr_pos_group := .map_position_group(position)]
stopifnot(!anyNA(pd27$sr_pos_group), all(pd27$sr_pos_group %in% c(
  "KEY_DEFENDER", "KEY_FORWARD", "MEDIUM_DEFENDER", "MEDIUM_FORWARD", "MIDFIELDER", "RUCK")))
say("player_details_2027: ", nrow(pd27), " players across ", uniqueN(pd27$team), " AFLM clubs")

fx_all <- as.data.table(load_fixtures(SEASON))
fx_all <- fx_all[home_team_name %in% teams_18 & away_team_name %in% teams_18]
fx_all[, `:=`(
  match_date = as.Date(substr(utc_start_time, 1, 10)),
  round      = as.integer(round_number)
)]
ASOF <- if (nzchar(ASOF_ARG)) as.Date(ASOF_ARG) else min(fx_all$match_date, na.rm = TRUE)
stopifnot(!is.na(ASOF), ASOF > as.Date("2026-10-01"))
say("ASOF date: ", format(ASOF))

# Per-team next HORIZONS scheduled matches on or after ASOF
tm_sched <- rbind(
  fx_all[match_date >= ASOF, .(match_id, season = SEASON, round, match_date, utc_start_time, venue_name,
                               team = home_team_name, opp = away_team_name, home = 1L)],
  fx_all[match_date >= ASOF, .(match_id, season = SEASON, round, match_date, utc_start_time, venue_name,
                               team = away_team_name, opp = home_team_name, home = 0L)]
)
setorder(tm_sched, team, match_date, match_id)
tm_sched[, horizon := seq_len(.N), by = team]
tm_sched <- tm_sched[horizon <= HORIZONS]
stopifnot(
  nrow(tm_sched) == 18L * HORIZONS,
  all(tm_sched[, .N, by = team]$N == HORIZONS),
  !anyDuplicated(tm_sched[, .(match_id, team)])
)
say("2027 schedule: ", uniqueN(tm_sched$match_id), " matches (", nrow(tm_sched), " team-matches, rounds ",
    paste(range(tm_sched$round), collapse = "-"), ")")

# Expand to player x match grid (all rostered players on each club)
fc <- merge(
  pd27[, .(player_id, first_name, surname, team, listed_position = position, sr_pos_group)],
  tm_sched,
  by = "team",
  allow.cartesian = TRUE
)
fc[, sr_ref_date := ASOF]
stopifnot(nrow(fc) == nrow(pd27) * HORIZONS, !anyDuplicated(fc[, .(match_id, player_id)]))
say("forecast grid: ", nrow(fc), " player-matches (", nrow(pd27), " players x ", HORIZONS, " horizons)")

# 3. 2027 pre-season stat ratings at ASOF (T6 (b) item 4) ----
sr_data_path <- file.path("data-raw", "cache-stat-ratings", "01_stat_rating_data.rds")
stopifnot(file.exists(sr_data_path))
sr_data <- readRDS(sr_data_path)
params_path <- file.path("data-raw", "cache-stat-ratings", "02_optimized_params.rds")
sr_params <- if (file.exists(params_path)) readRDS(params_path) else default_stat_rating_params()

say("estimating 2027 pre-season stat ratings at ref_date = ", format(ASOF), " ...")
sr_2027 <- as.data.table(estimate_player_stat_ratings(sr_data, ref_date = ASOF, params = sr_params, compute_ci = FALSE))
stopifnot(nrow(sr_2027) > 900L, all(as.Date(sr_2027$ref_date) == ASOF))

rating_cols <- grep("_rating$", names(sr_2027), value = TRUE)
keep_sr <- intersect(c("player_id", "pos_group", "n_games", "wt_games", "n_80s", "wt_80s",
                       rating_cols, paste0(CORE, "_n80s"), paste0(CORE, "_wt80s")), names(sr_2027))
sr_sub <- copy(sr_2027[, ..keep_sr])
setnames(sr_sub, setdiff(names(sr_sub), "player_id"),
         paste0("sr_", setdiff(names(sr_sub), "player_id")))

# Listed-position debut prior for 2027 draftees/rookies absent from 2021-2026 sr_data
sr_num_cols <- setdiff(names(sr_sub), c("player_id", "sr_pos_group"))
zero_rows <- sr_sub[sr_n_games == 0]
pos_priors <- if (nrow(zero_rows) > 0L && uniqueN(zero_rows$sr_pos_group) == 6L) {
  zero_rows[, lapply(.SD, function(x) median(as.numeric(x), na.rm = TRUE)), by = sr_pos_group, .SDcols = sr_num_cols]
} else {
  sr_sub[, lapply(.SD, function(x) median(as.numeric(x), na.rm = TRUE)), by = sr_pos_group, .SDcols = sr_num_cols]
}
# Ensure debutants have zero exposure counts
for (cc in grep("_(n|wt)_(games|80s)$|_(n80s|wt80s)$", sr_num_cols, value = TRUE)) {
  pos_priors[, (cc) := 0]
}

fc <- merge(fc, sr_sub[, !"sr_pos_group"], by = "player_id", all.x = TRUE)
fc[, rating_source := fifelse(is.na(sr_n_games), "listed_pos_prior_2027", "estimated_asof_2027")]
n_unrated <- fc[horizon == 1L & rating_source == "listed_pos_prior_2027", .N]
say("stat ratings joined: ", nrow(pd27) - n_unrated, " estimated at ASOF, ", n_unrated, " new 2027 rookies on listed-position prior")

if (n_unrated > 0L) {
  prior_idx <- match(fc$sr_pos_group, pos_priors$sr_pos_group)
  stopifnot(!anyNA(prior_idx))
  miss_mask <- fc$rating_source == "listed_pos_prior_2027"
  for (cc in sr_num_cols) {
    vals <- pos_priors[[cc]][prior_idx[miss_mask]]
    set(fc, which(miss_mask), cc, vals)
  }
}
stopifnot(!anyNA(fc[, ..sr_num_cols]))

# 4. Historical 2021-2026 player_stats & features for frozen as-of form, opponent ratios, and 2026 slot shares ----
ft_hist <- as.data.table(arrow::read_parquet(file.path("data-raw", "cache-stat-preds", "features.parquet")))
ft_hist <- ft_hist[match_date < ASOF]
stopifnot(nrow(ft_hist) == 58480L, max(ft_hist$season) == 2026L)

# 4a. Player recent form (last 1/3/5 per-full-game rate, games_before, tog_last3_mean, last_match_date)
setorder(ft_hist, player_id, match_date, match_id)
player_hist <- ft_hist[, {
  n <- .N
  k1 <- n; k3 <- max(1L, n - 2L):n; k5 <- max(1L, n - 4L):n
  t1 <- sum(tog[k1]); t3 <- sum(tog[k3]); t5 <- sum(tog[k5])
  out <- list(
    games_before    = n,
    last_match_date = match_date[n],
    tog_last1       = t1,
    tog_last3       = t3,
    tog_last5       = t5,
    tog_last3_mean  = t3 / length(k3)
  )
  for (s in CORE) {
    v <- get(s)
    out[[paste0(s, "_last1")]] <- sum(v[k1]) / t1
    out[[paste0(s, "_last3")]] <- sum(v[k3]) / t3
    out[[paste0(s, "_last5")]] <- sum(v[k5]) / t5
  }
  out
}, by = player_id]

fc <- merge(fc, player_hist, by = "player_id", all.x = TRUE)
fc[is.na(games_before), games_before := 0L]
fc[, days_since_last := fifelse(games_before > 0L, as.numeric(match_date - last_match_date), NA_real_)]
fc[, last_match_date := NULL]

# 4b. Pre-team-naming slot shares (Pete, 30 Nov): 2026 slot shares, fallback = 100% on-field in listed position
SLOTS_ALL <- c("BENCH", "KEY_DEFENDER", "KEY_FORWARD", "MEDIUM_DEFENDER",
               "MEDIUM_FORWARD", "MIDFIELDER", "RUCK", "SUB")
h26 <- ft_hist[season == 2026L]
h26[is.na(named_pos_group) | named_pos_group == "SUB", named_pos_group := "BENCH"]
slot_tab <- h26[, .N, by = .(player_id, named_pos_group)]
slot_tab[, share := N / sum(N), by = player_id]
modal_slot <- slot_tab[order(player_id, -N, named_pos_group), .(modal_slot_2026 = named_pos_group[1L]), by = player_id]
slot_wide <- dcast(slot_tab, player_id ~ named_pos_group, value.var = "share", fill = 0)
for (lv in SLOTS_ALL) {
  if (!lv %in% names(slot_wide)) slot_wide[, (lv) := 0]
}
setnames(slot_wide, SLOTS_ALL, paste0("slot_", SLOTS_ALL))

fc <- merge(fc, slot_wide, by = "player_id", all.x = TRUE)
fc <- merge(fc, modal_slot, by = "player_id", all.x = TRUE)
no_2026 <- is.na(fc$modal_slot_2026)
fc[no_2026, modal_slot_2026 := sr_pos_group]
for (lv in SLOTS_ALL) {
  cn <- paste0("slot_", lv)
  fc[no_2026, (cn) := as.numeric(sr_pos_group == lv)]
}
fc[, `:=`(
  named_pos_group = modal_slot_2026,
  is_sub          = 0L,
  is_bench        = slot_BENCH
)]
fc[, modal_slot_2026 := NULL]
for (lv in sort(unique(fc$sr_pos_group))) {
  fc[, (paste0("listed_", lv)) := as.integer(sr_pos_group == lv)]
}
# Check slot shares sum to 1.0 on every row
slot_sum <- rowSums(as.matrix(fc[, paste0("slot_", SLOTS_ALL), with = FALSE]))
stopifnot(max(abs(slot_sum - 1)) < 1e-9)

# 4c. Opponent conceded & team rate ratios (last OPP_WINDOW = 10 matches strictly < ASOF)
tm_hist <- ft_hist[, lapply(.SD, sum), by = .(match_id, match_date, team, opp), .SDcols = CORE]
lg_avg <- tm_hist[, lapply(.SD, mean), .SDcols = CORE]

setorder(tm_hist, opp, match_date, match_id)
opp_recent <- tm_hist[, lapply(.SD, function(x) mean(tail(x, OPP_WINDOW))), by = opp, .SDcols = CORE]
for (s in CORE) opp_recent[, (paste0("opp_conc_ratio_", s)) := get(s) / lg_avg[[s]]]
opp_recent[, (CORE) := NULL]

setorder(tm_hist, team, match_date, match_id)
team_recent <- tm_hist[, lapply(.SD, function(x) mean(tail(x, OPP_WINDOW))), by = team, .SDcols = CORE]
for (s in CORE) team_recent[, (paste0("team_rate_ratio_", s)) := get(s) / lg_avg[[s]]]
team_recent[, (CORE) := NULL]

fc <- merge(fc, opp_recent, by = "opp", all.x = TRUE)
fc <- merge(fc, team_recent, by = "team", all.x = TRUE)
stopifnot(!anyNA(fc[, c(paste0("opp_conc_ratio_", CORE), paste0("team_rate_ratio_", CORE)), with = FALSE]))

# 5. Team & opponent strength via torp pre-lineup path (.build_week_ratings + as-of xRAPM) ----
tr_all <- as.data.table(load_torp_ratings())
# Take each player's latest pre-2027 EPR snapshot and attach to his 2027 club
setorder(tr_all, player_id, season, round)
tr_latest <- tr_all[season <= 2026L & !is.na(epr), .SD[.N], by = player_id]
tr_2027 <- merge(
  pd27[, .(player_id, team)],
  tr_latest[, .(player_id, epr, epr_recv, epr_disp, epr_spoil, epr_hitout,
                psr = if ("psr" %in% names(tr_latest)) psr else 0,
                pred_tog = fifelse(is.na(pred_tog) | pred_tog <= 0, 0.1, pred_tog))],
  by = "player_id",
  all.x = TRUE
)
# Unrated rookies get 0 EPR / minimal pred_tog weight so they don't distort club strength
tr_2027[is.na(epr), `:=`(epr = 0, epr_recv = 0, epr_disp = 0, epr_spoil = 0, epr_hitout = 0, psr = 0, pred_tog = 0.05)]
tr_2027[, `:=`(season = SEASON, round = 1L, injury = NA_character_, return_round = NA_real_)]

target_rounds <- sort(unique(tm_sched$round))
wk_rt <- rbindlist(lapply(target_rounds, function(w) {
  as.data.table(.build_week_ratings(as.data.frame(tr_2027), w = w, target_weeks = target_rounds))
}))
setnames(wk_rt, c("team_name", "epr_week", "epr_recv_week", "epr_disp_week", "epr_spoil_week"),
         c("team", "team_epr", "team_epr_recv", "team_epr_disp", "team_epr_spoil"))

# As-of xRAPM (player-level career_team_rapm_asof_AFLM.parquet, summed with exact pred_tog weighting)
xr_file <- file.path(tempdir(), "career_team_rapm_asof_AFLM.parquet")
if (!file.exists(xr_file)) {
  piggyback::pb_download(basename(xr_file), repo = "peteowen1/torpdata", tag = TEAM_RAPM_ASOF_RELEASE_TAG,
                         dest = tempdir(), overwrite = TRUE)
}
xr <- as.data.table(load_team_rapm_asof(comp = "AFLM", path = xr_file))
xr_latest <- xr[season <= 2026L][order(player_id, season, round_number)][
  , .SD[.N], by = player_id][, .(player_id, xrapm = team_rapm_shrunk)]
tr_2027 <- merge(tr_2027, xr_latest, by = "player_id", all.x = TRUE)
tr_2027[is.na(xrapm), xrapm := 0]

# Compute team-level xrapm using identical pred_tog * 18 / sum(pred_tog) and horizon discount as .build_week_ratings()
xr_team_base <- tr_2027[, {
  s_tog <- sum(pred_tog, na.rm = TRUE)
  wt <- if (s_tog > 0) pred_tog * 18 / s_tog else rep(18 / .N, .N)
  .(xrapm_base = sum(xrapm * wt, na.rm = TRUE))
}, by = team]
wk_rt <- merge(wk_rt[, .(team, round, team_epr, team_epr_recv, team_epr_disp, team_epr_spoil)],
               xr_team_base, by = "team", all.x = TRUE)
wk_rt[, `:=`(
  weeks_ahead = pmax(round - min(target_rounds), 0L),
  team_xrapm  = xrapm_base * pmax(INJURY_KNOWN_DISCOUNT - 0.01 * pmax(round - min(target_rounds), 0L),
                                  INJURY_DISCOUNT_FLOOR)
)]
wk_rt[, c("xrapm_base", "weeks_ahead") := NULL]

opp_wk <- copy(wk_rt)
setnames(opp_wk, c("team", "team_epr", "team_epr_recv", "team_epr_disp", "team_epr_spoil", "team_xrapm"),
         c("opp", "opp_epr", "opp_epr_recv", "opp_epr_disp", "opp_epr_spoil", "opp_xrapm"))

fc <- merge(fc, wk_rt, by = c("team", "round"), all.x = TRUE)
fc <- merge(fc, opp_wk, by = c("opp", "round"), all.x = TRUE)
fc[, epr_diff := team_epr - opp_epr]
stopifnot(!anyNA(fc[, .(team_epr, opp_epr, epr_diff, team_xrapm, opp_xrapm)]), sd(fc$team_epr) > 3)
say("team EPR range across 18 clubs (R1): ", sprintf("%.1f to %.1f (sd %.2f)",
    min(wk_rt[round == min(round)]$team_epr), max(wk_rt[round == min(round)]$team_epr),
    sd(wk_rt[round == min(round)]$team_epr)))

# 6. Travel, team rest, and pre-season weather (NA) ----
wx <- as.data.table(load_weather())
v_coords <- unique(wx[!is.na(Latitude) & !is.na(Longitude), .(venue_name, lat = Latitude, lon = Longitude)],
                   by = "venue_name")
home_ground <- wx[!is.na(Latitude) & !is.na(Longitude), .N, by = .(team = home_team_name, lat = Latitude, lon = Longitude)][
  order(team, -N)][, .SD[1L], by = team]

fc <- merge(fc, v_coords[, .(venue_name, v_lat = lat, v_lon = lon)], by = "venue_name", all.x = TRUE)
fc <- merge(fc, home_ground[, .(team, t_lat = lat, t_lon = lon)], by = "team", all.x = TRUE)
fc <- merge(fc, home_ground[, .(opp = team, o_lat = lat, o_lon = lon)], by = "opp", all.x = TRUE)
stopifnot(!anyNA(fc[, .(v_lat, v_lon, t_lat, t_lon, o_lat, o_lon)]))
fc[, `:=`(
  travel_km     = geosphere::distHaversine(cbind(v_lon, v_lat), cbind(t_lon, t_lat)) / 1000,
  opp_travel_km = geosphere::distHaversine(cbind(v_lon, v_lat), cbind(o_lon, o_lat)) / 1000
)]
fc[, interstate := as.integer(travel_km > 300)]
fc[, c("v_lat", "v_lon", "t_lat", "t_lon", "o_lat", "o_lon") := NULL]

# Team rest days from 2027 fixture (NA for R1, exact days between games for R2-R6)
td27 <- copy(tm_sched[, .(match_id, team, match_date)])
setorder(td27, team, match_date)
td27[, team_days_rest := as.numeric(match_date - shift(match_date)), by = team]
fc <- merge(fc, td27[, .(match_id, team, team_days_rest)], by = c("match_id", "team"), all.x = TRUE)

# Pre-season forecast weather is NA (matches 2021-2023 training rows per T6 (b))
fc[, `:=`(fc_temp = NA_real_, fc_precip = NA_real_, fc_wind = NA_real_, fc_humidity = NA_real_)]

# 7. T3 TOG model (fit on 2021-2026 under training-row rule, predict 2027 era = "none") ----
tn_mean <- function(mu, s, a, b) {
  al <- (a - mu) / s; be <- (b - mu) / s
  z <- pmax(pnorm(be) - pnorm(al), 1e-12)
  mu + s * (dnorm(al) - dnorm(be)) / z
}
tn_cdf_v <- function(x, mu, s, a, b) {
  pa <- pnorm(a, mu, s); pb <- pnorm(b, mu, s)
  pmin(pmax((pnorm(pmin(pmax(x, a), b), mu, s) - pa) / pmax(pb - pa, 1e-12), 0), 1)
}

tr_t3 <- ft_hist[season >= 2022L | games_before >= 5L,
                 .(tog, r = sr_cond_tog_rating, games_before, tog_last1, tog_last3_mean, named_pos_group, season)]
tr_t3[is.na(named_pos_group), named_pos_group := "BENCH"]
tr_t3 <- tr_t3[named_pos_group != "SUB"]
tr_t3[, `:=`(
  hist_band = fcase(games_before == 0L, "0", games_before <= 4L, "1-4", default = "5+"),
  l1 = fifelse(games_before == 0L | is.na(tog_last1), r, tog_last1),
  l3 = fifelse(games_before == 0L | !is.finite(tog_last3_mean), r, tog_last3_mean),
  era = factor(fcase(season <= 2022L, "medical", season <= 2025L, "tactical", default = "none")),
  slot = factor(named_pos_group),
  exit = as.integer(tog < EXIT_T)
)]
g_exit <- glm(exit ~ slot * era + hist_band, family = binomial(), data = tr_t3)
m_norm <- lm(tog ~ slot * era + hist_band + r + l1 + l3, data = tr_t3[exit == 0L])
tr_t3[exit == 0L, resid := tog - predict(m_norm, .SD)]
sd_slot <- tr_t3[exit == 0L, .(sd_n = sd(resid)), by = slot]
ex_none <- tr_t3[exit == 1L & era == "none", .(mu = mean(tog), s = sd(tog))]

te_t3 <- fc[, .(
  r = sr_cond_tog_rating,
  l1 = fifelse(games_before == 0L | is.na(tog_last1), sr_cond_tog_rating, tog_last1),
  l3 = fifelse(games_before == 0L | !is.finite(tog_last3_mean), sr_cond_tog_rating, tog_last3_mean),
  hist_band = fcase(games_before == 0L, "0", games_before <= 4L, "1-4", default = "5+"),
  era = factor("none", levels = levels(tr_t3$era)),
  slot = factor(named_pos_group, levels = levels(tr_t3$slot))
)]
stopifnot(!anyNA(te_t3))

p_exit  <- as.numeric(predict(g_exit, te_t3, type = "response"))
mu_norm <- as.numeric(predict(m_norm, te_t3))
sd_norm <- sd_slot$sd_n[match(as.character(te_t3$slot), as.character(sd_slot$slot))]
m_e <- tn_mean(ex_none$mu, ex_none$s, 0, EXIT_T)
m_n <- tn_mean(mu_norm, sd_norm, EXIT_T, 1)
exp_tog <- p_exit * m_e + (1 - p_exit) * m_n

# Exposure SD from 20 quantiles of the T3 mixture (exact 12_backtest_files.R definition)
Q <- 20L; QS <- (seq_len(Q) - 0.5) / Q; GRID <- seq(0, 1, by = 0.005)
Fm <- sapply(GRID, function(x) p_exit * tn_cdf_v(x, ex_none$mu, ex_none$s, 0, EXIT_T) +
                               (1 - p_exit) * tn_cdf_v(x, mu_norm, sd_norm, EXIT_T, 1))
tq <- t(apply(Fm, 1, function(f) GRID[pmin(findInterval(QS, f) + 1L, length(GRID))]))
fc[, `:=`(exp_tog_subera = exp_tog, exp_exposure = exp_tog, exposure_sd = apply(tq, 1, sd))]
stopifnot(!anyNA(fc$exp_tog_subera), all(fc$exp_tog_subera > 0 & fc$exp_tog_subera <= 1))
say("T3 2027 exposure (era='none'): mean ", round(mean(fc$exp_exposure), 3),
    " | sd_mean ", round(mean(fc$exposure_sd), 3),
    " | range ", paste(round(range(fc$exp_exposure), 3), collapse = "-"))

# 8. Assert 100% XGBoost feature parity (all 202 columns present!) ----
missing_feats <- setdiff(EXPECTED_XGB_FEATS, names(fc))
if (length(missing_feats) > 0L) {
  stop("Forecast frame missing ", length(missing_feats), " frozen XGBoost features: ",
       paste(missing_feats, collapse = ", "))
}
say("XGBoost feature parity: 202 / 202 columns present (0 missing)")

# 9. Dry-run Nailed On / fplverse File 1 schema & domain-anchor verification (14 stats x 4,752 rows) ----
# Note: uses Baseline-2 NB preview ladders here for fast schema + anchor checks; full T6 (c) refit
# replaces means/PMFs with each stat's shipped 2026 winner (blend/xa/xb/b2b) refitted through 2026.
generated <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
b2_sizes <- rbindlist(lapply(CORE, function(st) {
  b <- as.data.table(arrow::read_parquet(
    file.path("data-raw", "cache-stat-preds-2026", paste0("baselines_", st, ".parquet")),
    col_select = c("sr_ref_date", "sr_pos_group", "size")
  ))
  b[sr_ref_date == max(sr_ref_date), .(size = size[1L]), by = sr_pos_group][, stat := st]
}))

f1_preview <- rbindlist(lapply(CORE, function(st) {
  sz_map <- b2_sizes[stat == st]
  sz <- sz_map$size[match(fc$sr_pos_group, sz_map$sr_pos_group)]
  mu <- pmax(fc[[paste0("sr_", st, "_rating")]] * fc$exp_exposure, 1e-4)
  cap <- min(max(qnbinom(1 - 1e-6, size = min(sz), mu = max(mu)), 5L) + 1L, 200L)
  ks <- 0:cap; n <- nrow(fc)
  Fm_nb <- matrix(pnbinom(rep(ks, each = n), size = rep(sz, cap + 1L), mu = rep(mu, cap + 1L)), n)
  Fm_nb[, cap + 1L] <- 1
  Pm <- cbind(Fm_nb[, 1L], Fm_nb[, -1L, drop = FALSE] - Fm_nb[, -(cap + 1L), drop = FALSE])
  stopifnot(!anyNA(Pm), min(Pm) >= -1e-9, max(abs(rowSums(Pm) - 1)) < 1e-9)
  mean_ <- as.numeric(Pm %*% ks); var_ <- pmax(as.numeric(Pm %*% ks^2) - mean_^2, 0)
  qf <- function(p) ks[max.col(Fm_nb >= p - 1e-12, ties.method = "first")]
  data.table(
    generated_utc = generated, asof_date = format(ASOF), model_version = MODEL_VERSION, kind = "forecast",
    season = SEASON, round = fc$round, match_id = fc$match_id, horizon = fc$horizon,
    player_id = fc$player_id, team_id = fc$team, opp_team_id = fc$opp, home = fc$home,
    stat = st, exp_exposure = fc$exp_exposure, exposure_sd = fc$exposure_sd,
    rate_full = mean_ / pmax(fc$exp_exposure, 0.05), mean = mean_, var = var_,
    pmf = lapply(seq_len(n), function(i) round(Pm[i, ], 8)),
    q05 = qf(0.05), q25 = qf(0.25), q50 = qf(0.50), q75 = qf(0.75), q95 = qf(0.95),
    source = paste0("dryrun_b2_for_", ship[stat == st, ships])
  )
}))

# Exact File 1 schema assertions (matches player_stat_preds_backtest_2026.parquet minus `actual`)
stopifnot(
  identical(names(f1_preview), FILE1_COLS),
  nrow(f1_preview) == nrow(fc) * length(CORE),
  !anyDuplicated(f1_preview[, .(match_id, player_id, stat)]),
  !anyNA(f1_preview[, setdiff(FILE1_COLS, "pmf"), with = FALSE]),
  all(f1_preview$q05 <= f1_preview$q25 & f1_preview$q25 <= f1_preview$q50 &
      f1_preview$q50 <= f1_preview$q75 & f1_preview$q75 <= f1_preview$q95),
  all(f1_preview$var >= 0)
)
say("File 1 schema contract PASS: ", nrow(f1_preview), " rows x ", ncol(f1_preview), " cols (14 stats x ",
    nrow(fc), " player-matches)")

# 10. Domain anchors (T6 (b) item 7) ----
f1_pos <- merge(f1_preview[horizon == 1L, .(player_id, stat, mean)],
                pd27[, .(player_id, sr_pos_group, team)], by = "player_id")
ho_by_pos   <- f1_pos[stat == "hitouts",    .(m = mean(mean)), by = sr_pos_group][order(-m)]
disp_by_pos <- f1_pos[stat == "disposals",  .(m = mean(mean)), by = sr_pos_group][order(-m)]
clr_by_pos  <- f1_pos[stat == "clearances", .(m = mean(mean)), by = sr_pos_group][order(-m)]
goal_by_pos <- f1_pos[stat == "goals",      .(m = mean(mean)), by = sr_pos_group][order(-m)]
i50_by_pos  <- f1_pos[stat == "inside50s",  .(m = mean(mean)), by = sr_pos_group][order(-m)]

stopifnot(
  ho_by_pos$sr_pos_group[1L] == "RUCK",
  ho_by_pos$m[1L] > 5 * ho_by_pos$m[2L],
  disp_by_pos$sr_pos_group[1L] == "MIDFIELDER",
  clr_by_pos$sr_pos_group[1L] %in% c("MIDFIELDER", "RUCK"),
  goal_by_pos$sr_pos_group[1L] == "KEY_FORWARD"
)
say("Anchor PASS | R1 top pos means: ",
    sprintf("hitouts %s %.2f (next %.2f); disposals %s %.2f; clearances %s %.2f; inside50s %s %.2f; goals %s %.2f",
            ho_by_pos$sr_pos_group[1L], ho_by_pos$m[1L], ho_by_pos$m[2L],
            disp_by_pos$sr_pos_group[1L], disp_by_pos$m[1L],
            clr_by_pos$sr_pos_group[1L], clr_by_pos$m[1L],
            i50_by_pos$sr_pos_group[1L], i50_by_pos$m[1L],
            goal_by_pos$sr_pos_group[1L], goal_by_pos$m[1L]))

# Check club-change anchor: players who changed club between 2026 and 2027 sit at their 2027 club
last26_club <- ft_hist[season == 2026L][order(player_id, match_date)][, .(club_2026 = team[.N]), by = player_id]
movers <- merge(pd27[, .(player_id, first_name, surname, club_2027 = team)], last26_club, by = "player_id")[
  club_2026 != club_2027]
say("Club-change anchor: ", nrow(movers), " off-season club movers placed on their 2027 club (e.g. ",
    paste(head(sprintf("%s %s: %s -> %s", movers$first_name, movers$surname, movers$club_2026, movers$club_2027), 5),
          collapse = "; "), ")")
stopifnot(nrow(movers) > 0L, all(fc[player_id %in% movers$player_id, team == pd27$team[match(player_id, pd27$player_id)]]))

if (WRITE_CACHE) {
  out_dir <- file.path("data-raw", "cache-stat-preds-files")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  out_feat <- file.path(out_dir, "forecast_2027_features.parquet")
  arrow::write_parquet(fc, out_feat)
  say("wrote local feature frame (NOT published): ", out_feat, " (", nrow(fc), " rows x ", ncol(fc), " cols)")
} else {
  say("DRY-RUN complete: zero files written, zero data published.")
}
say("done in ", round(as.numeric(difftime(Sys.time(), t_start, units = "secs")), 1), " s")
