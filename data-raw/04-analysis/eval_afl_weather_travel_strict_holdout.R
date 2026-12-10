# ==============================================================================
# eval_afl_weather_travel_strict_holdout.R
# Strictly Leak-Free AFL OOS Experiment: Pre-Match Weather (sportweather) +
# Interstate Travel & Short-Break Features on Top of Frozen TORP Predictions
#
# STRICT ANTI-LEAKAGE PROTOCOL:
#   - Tune / Fit Split:      2022-2024 ONLY (ZERO peeking at 2025-2026!)
#   - Untouched Holdout:     2025-2026 ONLY (ONE-SHOT evaluation!)
#   - 2027 AFL season:       STRICTLY FROZEN (never loaded or touched)
#   - Market data:           Benchmark ONLY (never used as model input!)
#   - Fixes the 2026 Betfair join bug (missing utc_start_time in 83/218 rows of
#     predictions_2026.parquet) using results_2022..2026.parquet dates -> matches
#     100% of regular 2026 AFLM Betfair markets (29/29 Match Odds, 30/30 Handicap).
#
# Evaluates ONE-SHOT on untouched 2025-2026 holdout against:
#   1. Betfair Match Odds Opening  (fair 2-way open prob + open LTP)
#   2. Betfair Match Odds Closing  (fair 2-way close prob + close LTP)
#   3. Betfair Handicap Opening    (main line +/-h open prob + open LTP)
#   4. Betfair Handicap Closing    (main line +/-h close prob + close LTP)
#
# Metrics: model_ll, market_ll, delta_ll (model - market), paired bootstrap 95% CI,
#          two-sided paired p_val, and net-2%-comm roi_cap8_pct (Cap <= $8).
#
# Run: Rscript "C:/dev/torpverse/torp/data-raw/04-analysis/eval_afl_weather_travel_strict_holdout.R"
# ==============================================================================

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
})

devtools::load_all("C:/dev/torpverse/torp", quiet = TRUE)
suppressPackageStartupMessages(library(sportweather))

DATA_DIR <- "C:/dev/torpverse/torpdata/data"
BF_PATH  <- "C:/dev/local_odds_cache/betfair/betfair_afl_closing.parquet"
OUT_DIR  <- "C:/dev/torpverse/torp/data-raw/outputs"
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

# ---- Helpers -----------------------------------------------------------------
ll_bin <- function(y, p) {
  p <- pmin(1 - 1e-6, pmax(1e-6, as.numeric(p)))
  -(y * log(p) + (1 - y) * log(1 - p))
}

lgt <- function(p) {
  qlogis(pmin(1 - 1e-6, pmax(1e-6, as.numeric(p))))
}

canon_afl <- function(x) {
  s <- tolower(trimws(as.character(x)))
  fcase(
    grepl("adelaide", s) & !grepl("port", s), "adelaide",
    grepl("brisbane", s), "brisbane",
    grepl("carlton", s), "carlton",
    grepl("collingwood", s), "collingwood",
    grepl("essendon", s), "essendon",
    grepl("fremantle", s), "fremantle",
    grepl("geelong", s), "geelong",
    grepl("gold coast", s), "gold coast",
    grepl("gws|greater western", s), "gws",
    grepl("hawthorn", s), "hawthorn",
    grepl("melbourne", s) & !grepl("north", s), "melbourne",
    grepl("north melbourne|kangaroos", s), "north melbourne",
    grepl("port adelaide", s), "port adelaide",
    grepl("richmond", s), "richmond",
    grepl("st kilda", s), "st kilda",
    grepl("sydney", s), "sydney",
    grepl("west coast", s), "west coast",
    grepl("western bulldogs|footscray", s), "western bulldogs",
    default = s
  )
}

haversine_km <- function(lat1, lon1, lat2, lon2) {
  r <- 6371.0
  to_rad <- pi / 180
  dlat <- (lat2 - lat1) * to_rad
  dlon <- (lon2 - lon1) * to_rad
  a <- sin(dlat / 2)^2 + cos(lat1 * to_rad) * cos(lat2 * to_rad) * sin(dlon / 2)^2
  2 * r * asin(pmin(1, sqrt(pmax(0, a))))
}

# Club home state & home base coordinates (strictly static geography)
CLUB_HOME <- data.table(
  team_k = c("adelaide", "port adelaide", "brisbane", "gold coast",
             "carlton", "collingwood", "essendon", "geelong", "hawthorn",
             "melbourne", "north melbourne", "richmond", "st kilda", "western bulldogs",
             "gws", "sydney", "fremantle", "west coast"),
  home_state = c("SA", "SA", "QLD", "QLD",
                 "VIC", "VIC", "VIC", "VIC", "VIC",
                 "VIC", "VIC", "VIC", "VIC", "VIC",
                 "NSW", "NSW", "WA", "WA"),
  home_lat = c(-34.9157, -34.9157, -27.4858, -28.0064,
               -37.8199, -37.8199, -37.8165, -38.1580, -37.8199,
               -37.8199, -37.8165, -37.8199, -37.8165, -37.8165,
               -33.8434, -33.8915, -31.9511, -31.9511),
  home_lon = c(138.5963, 138.5963, 153.0381, 153.3672,
               144.9832, 144.9832, 144.9476, 144.3547, 144.9832,
               144.9832, 144.9476, 144.9832, 144.9476, 144.9476,
               151.0679, 151.2248, 115.8890, 115.8890)
)

# Paired bootstrap evaluation + net 2% Betfair commission ROI (Cap <= $8.00)
eval_betfair_market <- function(y, p_mod, p_mkt, odds_h, odds_a,
                                edge_thresh = 0.03, cap_odds = 8.0,
                                comm = 0.02, n_boot = 5000L, seed = 20261210L) {
  ok <- is.finite(y) & y %in% c(0, 1) & is.finite(p_mod) & is.finite(p_mkt) &
        is.finite(odds_h) & odds_h > 1 & is.finite(odds_a) & odds_a > 1
  y <- y[ok]; pm <- p_mod[ok]; pk <- p_mkt[ok]; oh <- odds_h[ok]; oa <- odds_a[ok]
  n <- length(y)
  lm <- ll_bin(y, pm)
  lk <- ll_bin(y, pk)
  d  <- lm - lk

  set.seed(seed)
  b_means <- replicate(n_boot, mean(d[sample.int(n, n, replace = TRUE)]))
  ci <- as.numeric(stats::quantile(b_means, c(0.025, 0.975)))
  # Two-sided bootstrap p-value & paired t-test p-value
  p_boot <- 2 * min(mean(b_means <= 0), mean(b_means >= 0))
  p_t    <- if (n >= 5L && stats::sd(d) > 1e-12) stats::t.test(d)$p.value else 1.0

  # Net 2% commission flat-stake ROI on bets with model edge >= edge_thresh and odds <= cap_odds
  # Also compute edge > 0 (positive EV vs fair market) and edge >= 5pp
  calc_roi <- function(eth) {
    # Edge vs executable net-of-commission breakeven OR fair market prob:
    # Standard repo convention (eval_v7_afl_vs_betfair.R): (p_side - p_mkt_side >= eth) & (odds_side <= cap_odds)
    bH <- (pm - pk >= eth) & (oh <= cap_odds)
    bA <- ((1 - pm) - (1 - pk) >= eth) & (oa <= cap_odds)
    # Only bet the better side if somehow both triggered (impossible for eth > 0)
    pnl_H <- ifelse(bH, ifelse(y == 1, (1 - comm) * (oh - 1), -1), 0)
    pnl_A <- ifelse(bA, ifelse(y == 0, (1 - comm) * (oa - 1), -1), 0)
    nb <- sum(bH) + sum(bA)
    pnl <- sum(pnl_H) + sum(pnl_A)
    list(n_bets = nb, pnl = pnl, roi_pct = if (nb > 0L) 100 * pnl / nb else NA_real_)
  }
  r0 <- calc_roi(0.00)
  r3 <- calc_roi(edge_thresh)
  r5 <- calc_roi(0.05)

  data.table(
    n            = n,
    model_ll     = mean(lm),
    market_ll    = mean(lk),
    delta_ll     = mean(d),
    ci_lo        = ci[1],
    ci_hi        = ci[2],
    p_boot       = p_boot,
    p_ttest      = p_t,
    bets_0pp     = r0$n_bets,
    roi_cap8_0pp = r0$roi_pct,
    bets_3pp     = r3$n_bets,
    roi_cap8_3pp = r3$roi_pct,
    bets_5pp     = r5$n_bets,
    roi_cap8_5pp = r5$roi_pct
  )
}

cat("================================================================================\n")
cat("  AFL STRICT TUNE (<=2024) vs UNTOUCHED HOLDOUT (2025-2026) OOS EXPERIMENT\n")
cat("  Features: Pre-match Weather (sportweather) + Interstate Travel & Short Break\n")
cat("================================================================================\n\n")

# ---- 1. Load Frozen TORP Predictions & Historical Results/Weather/Lineups ----
parts <- list()
for (yr in 2022:2025) {
  dt <- as.data.table(read_parquet(file.path(DATA_DIR, sprintf("backfill_predictions_%d.parquet", yr))))
  dt[, season := as.integer(yr)]
  parts[[as.character(yr)]] <- dt
}
p26 <- as.data.table(read_parquet(file.path(DATA_DIR, "predictions_2026.parquet")))
p26[, season := 2026L]
parts[["2026"]] <- p26
preds <- rbindlist(parts, use.names = TRUE, fill = TRUE)

res_dt <- rbindlist(lapply(2021:2026, function(yr) {
  dt <- as.data.table(read_parquet(file.path(DATA_DIR, sprintf("results_%d.parquet", yr))))
  dt[, season := as.integer(yr)]
  dt
}), use.names = TRUE, fill = TRUE)

xg_dt <- rbindlist(lapply(2021:2026, function(yr) {
  as.data.table(read_parquet(file.path(DATA_DIR, sprintf("xg_data_%d.parquet", yr))))
}), use.names = TRUE, fill = TRUE)

tm_dt <- rbindlist(lapply(2021:2026, function(yr) {
  as.data.table(read_parquet(file.path(DATA_DIR, sprintf("teams_%d.parquet", yr))))
}), use.names = TRUE, fill = TRUE)

wd_dt <- as.data.table(read_parquet(file.path(DATA_DIR, "weather_data.parquet")))

# Clean match results table (2021-2026) with exact UTC date, venue, state, scores
m_hist <- unique(res_dt[, .(
  match_id    = as.character(match_id),
  season      = as.integer(season),
  round_num   = as.integer(round_number),
  match_date  = as.Date(substr(as.character(utc_start_time), 1, 10)),
  home_team   = as.character(home_team_name),
  away_team   = as.character(away_team_name),
  home_k      = canon_afl(home_team_name),
  away_k      = canon_afl(away_team_name),
  venue_name  = as.character(venue_name),
  venue_state = toupper(trimws(as.character(venue_state))),
  margin      = as.numeric(home_score) - as.numeric(away_score),
  total_pts   = as.numeric(home_score) + as.numeric(away_score)
)][!is.na(margin) & !is.na(match_date)], by = "match_id")

xg_u <- unique(xg_dt[, .(match_id = as.character(match_id), xmargin = as.numeric(xscore_diff))], by = "match_id")
m_hist <- merge(m_hist, xg_u, by = "match_id", all.x = TRUE)
m_hist[, home_xmargin := fifelse(is.finite(xmargin), 0.65 * xmargin + 0.35 * margin, margin)]

# ---- 2. Build Strictly Pre-Match Weather Features (via sportweather) ---------
wd_u <- unique(wd_dt[, .(
  match_id            = as.character(match_id),
  venue               = as.character(venue),
  venue_lat           = as.numeric(Latitude),
  venue_lon           = as.numeric(Longitude),
  temp_avg            = as.numeric(temp_avg),
  precipitation_total = as.numeric(precipitation_total),
  wind_avg            = as.numeric(wind_avg),
  humidity_avg        = as.numeric(humidity_avg),
  is_roof_raw         = as.logical(is_roof)
)], by = "match_id")

# Apply roof-shielded sportweather physics via exported torp::add_afl_sportweather_features()
wd_sw <- as.data.table(add_afl_sportweather_features(
  as.data.frame(wd_u),
  venue_col    = "venue",
  temp_col     = "temp_avg",
  rain_col     = "precipitation_total",
  wind_col     = "wind_avg",
  humidity_col = "humidity_avg"
))
# Effective roof-shielded rain/wind (Docklands/Marvel roof_closed zeros rain & wind)
wd_sw[, `:=`(
  eff_roof      = as.numeric(roof_closed | isTRUE(is_roof_raw) | grepl("docklands|marvel|etihad", venue, ignore.case = TRUE)),
  eff_rain_mm   = fifelse(roof_closed | grepl("docklands|marvel|etihad", venue, ignore.case = TRUE), 0.0, pmax(0.0, precipitation_total)),
  eff_wind_kmh  = fifelse(roof_closed | grepl("docklands|marvel|etihad", venue, ignore.case = TRUE), 0.0, pmax(0.0, wind_avg))
)]
wd_sw[, `:=`(
  log_rain = log1p(eff_rain_mm),
  wet_flag = as.numeric(eff_rain_mm >= 1.0),
  heavy_wet = as.numeric(eff_rain_mm >= 3.0),
  high_wind = as.numeric(eff_wind_kmh >= 22.0)
)]

# ---- 3. Build Strictly Pre-Match Interstate Travel & Short Break Features ----
# Join venue lat/lon onto m_hist (2021-2026) so every team's prior match date & travel is strictly causal
m_geo <- merge(m_hist, wd_sw[, .(match_id, venue_lat, venue_lon)], by = "match_id", all.x = TRUE)
m_geo <- merge(m_geo, CLUB_HOME[, .(home_k = team_k, h_state = home_state, h_lat = home_lat, h_lon = home_lon)], by = "home_k", all.x = TRUE)
m_geo <- merge(m_geo, CLUB_HOME[, .(away_k = team_k, a_state = home_state, a_lat = home_lat, a_lon = home_lon)], by = "away_k", all.x = TRUE)

# Impute any rare missing venue lat/lon with home team's coordinates (never leaks future!)
m_geo[!is.finite(venue_lat), venue_lat := h_lat]
m_geo[!is.finite(venue_lon), venue_lon := h_lon]
# Clean venue state (ACT/TAS/NT are interstate for all 18 clubs)
m_geo[, match_state := fifelse(is.na(venue_state) | !nzchar(venue_state), h_state, venue_state)]

# Long team-match timeline strictly ordered by (team_k, season, match_date, match_id)
tm_sched <- rbind(
  m_geo[, .(match_id, season, match_date, team_k = home_k, is_home = 1L,
            team_state = h_state, team_lat = h_lat, team_lon = h_lon,
            match_state, venue_lat, venue_lon)],
  m_geo[, .(match_id, season, match_date, team_k = away_k, is_home = 0L,
            team_state = a_state, team_lat = a_lat, team_lon = a_lon,
            match_state, venue_lat, venue_lon)]
)
tm_sched[, `:=`(
  flight_km  = haversine_km(team_lat, team_lon, venue_lat, venue_lon),
  interstate = as.numeric(team_state != match_state),
  wa_trip    = as.numeric((team_state == "WA" & match_state != "WA") | (team_state != "WA" & match_state == "WA"))
)]
setorder(tm_sched, team_k, season, match_date, match_id)
tm_sched[, `:=`(
  prev_date       = shift(match_date, 1L, type = "lag"),
  prev_interstate = shift(interstate, 1L, type = "lag"),
  prev_flight_km  = shift(flight_km, 1L, type = "lag"),
  prev_wa_trip    = shift(wa_trip, 1L, type = "lag")
), by = .(team_k, season)]

tm_sched[, `:=`(
  days_rest       = pmin(14.0, pmax(4.0, fifelse(is.na(prev_date), 14.0, as.numeric(match_date - prev_date)))),
  prev_interstate = fifelse(is.na(prev_interstate), 0.0, prev_interstate),
  prev_flight_km  = fifelse(is.na(prev_flight_km), 0.0, prev_flight_km),
  prev_wa_trip    = fifelse(is.na(prev_wa_trip), 0.0, prev_wa_trip)
)]
tm_sched[, `:=`(
  short_break          = as.numeric(days_rest <= 6.0),
  very_short_break     = as.numeric(days_rest <= 5.0),
  long_break           = as.numeric(days_rest >= 8.0),
  short_interstate     = as.numeric(days_rest <= 6.0 & interstate == 1.0),
  off_interstate_short = as.numeric(days_rest <= 6.0 & prev_interstate == 1.0),
  off_wa_short         = as.numeric(days_rest <= 6.0 & prev_wa_trip == 1.0)
)]

th <- tm_sched[is_home == 1L, .(
  match_id,
  h_rest = days_rest, h_short = short_break, h_long = long_break,
  h_km = flight_km, h_interstate = interstate, h_wa = wa_trip,
  h_short_inter = short_interstate, h_off_inter_short = off_interstate_short,
  h_prev_km = prev_flight_km
)]
ta <- tm_sched[is_home == 0L, .(
  match_id,
  a_rest = days_rest, a_short = short_break, a_long = long_break,
  a_km = flight_km, a_interstate = interstate, a_wa = wa_trip,
  a_short_inter = short_interstate, a_off_inter_short = off_interstate_short,
  a_prev_km = prev_flight_km
)]
travel_dt <- merge(th, ta, by = "match_id")
travel_dt[, `:=`(
  # Positive sign = favours HOME team (away has shorter rest / longer travel / off short interstate)
  rest_diff                 = h_rest - a_rest,
  short_break_diff          = a_short - h_short,
  long_break_diff           = h_long - a_long,
  flight_km_diff            = (a_km - h_km) / 1000.0,
  log_flight_diff           = log1p(a_km) - log1p(h_km),
  interstate_diff           = a_interstate - h_interstate,
  wa_trip_diff              = a_wa - h_wa,
  short_interstate_diff     = a_short_inter - h_short_inter,
  off_interstate_short_diff = a_off_inter_short - h_off_inter_short,
  away_short_inter          = a_short_inter,
  away_off_inter_short      = a_off_inter_short,
  prev_km_diff              = (a_prev_km - h_prev_km) / 1000.0
)]

# ---- 4. Assemble Master 2022-2026 Match Evaluation Frame (2027 FROZEN) -------
cont_dt <- compute_afl_lineup_continuity(tm_dt, m_hist)
conv_dt <- compute_afl_shot_accuracy_reversion(m_hist)

ev <- unique(preds[is.finite(margin) & is.finite(pred_margin) & is.finite(pred_win), .(
  match_id      = as.character(match_id),
  season        = as.integer(season),
  pred_date_utc = as.Date(substr(as.character(utc_start_time), 1, 10)),
  pred_date_st  = as.Date(substr(as.character(start_time), 1, 10)),
  actual_margin = as.numeric(margin),
  pm            = as.numeric(pred_margin),
  pw            = as.numeric(pred_win)
)], by = "match_id")[season >= 2022L & season <= 2026L]

ev <- merge(ev, m_hist[, .(match_id, res_date = match_date, home_team, away_team, home_k, away_k, total_pts)],
            by = "match_id", all.x = TRUE)
ev[, mdate := fifelse(!is.na(res_date), res_date, fifelse(!is.na(pred_date_utc), pred_date_utc, pred_date_st))]
ev[, y := ifelse(actual_margin > 0, 1.0, ifelse(actual_margin < 0, 0.0, 0.5))]
stopifnot(!anyNA(ev$mdate))

ev <- merge(ev, cont_dt, by = "match_id", all.x = TRUE)
ev <- merge(ev, conv_dt, by = "match_id", all.x = TRUE)
ev <- merge(ev, wd_sw[, .(match_id, eff_roof, eff_rain_mm, log_rain, eff_wind_kmh,
                          wet_flag, heavy_wet, high_wind, wet_ball_index, wind_disruption,
                          heat_stress_c, carry_index)], by = "match_id", all.x = TRUE)
ev <- merge(ev, travel_dt, by = "match_id", all.x = TRUE)

# Weekly strictly expanding Two-Horizon Ridge xScore (identical causal spec to torp v7)
wks <- seq(min(ev$mdate), max(ev$mdate), by = "7 days")
r_parts <- lapply(seq_along(wks), function(i) {
  d0 <- wks[i]; d1 <- if (i < length(wks)) wks[i + 1L] else max(ev$mdate) + 1L
  sub <- ev[mdate >= d0 & mdate < d1]
  if (nrow(sub) == 0L) return(NULL)
  fit <- fit_afl_ridge_xscore(m_hist, as_of_date = d0 - 1L, hl_fast = 75, hl_slow = 420, w_fast = 0.45, lambda = 3.5)
  rt <- fit$ratings
  ih <- match(sub$home_team, rt$team); ia <- match(sub$away_team, rt$team)
  data.table(
    match_id        = sub$match_id,
    ridge_margin    = (ifelse(is.na(ih), 0, rt$ridge_xrating[ih]) - ifelse(is.na(ia), 0, rt$ridge_xrating[ia])) + fit$hga_base,
    ridge_fast_diff = ifelse(is.na(ih), 0, rt$ridge_form_delta[ih]) - ifelse(is.na(ia), 0, rt$ridge_form_delta[ia])
  )
})
ev <- merge(ev, rbindlist(r_parts), by = "match_id", all.x = TRUE)
ev[, ridge_resid := ridge_margin - pm]

# Weather x Favourite direction interactions (rain/wind compress expected margin / upset prob)
ev[, `:=`(
  pm_x_wet     = pm * wet_ball_index,
  pm_x_lograin = pm * log_rain,
  pm_x_wind    = pm * wind_disruption,
  pm_x_wetflag = pm * wet_flag,
  lgt_pw       = lgt(pw),
  lgt_x_wet    = lgt(pw) * wet_ball_index,
  lgt_x_wind   = lgt(pw) * wind_disruption,
  lgt_x_wetflg = lgt(pw) * wet_flag
)]
setorder(ev, season, mdate, match_id)

cat(sprintf("Master AFLM dataset: %d matches (Tune 2022-2024: n=%d | Untouched Holdout 2025-2026: n=%d)\n",
            nrow(ev), sum(ev$season <= 2024L), sum(ev$season >= 2025L)))

# ---- 5. Join Betfair AFL Opening & Closing (Match Odds + Handicap) -----------
bf <- as.data.table(read_parquet(BF_PATH))

# 5a. MATCH_ODDS (exclude AFLW '(W)' / pre-season unmatched automatically by date+teams)
mo <- bf[market_type == "MATCH_ODDS" & !grepl("\\(W\\)|AFLW|Women", event_name, ignore.case = TRUE)]
mo <- mo[is.finite(closing_ltp) & closing_ltp > 1 & is.finite(opening_ltp) & opening_ltp > 1]
mo[, `:=`(bf_date = as.Date(substr(as.character(open_date), 1, 10)), team_k = canon_afl(runner_name))]
mo[, n_r := .N, by = market_id]
mo <- mo[n_r == 2L]
mo[, `:=`(open_raw_p = 1 / opening_ltp, close_raw_p = 1 / closing_ltp)]
mo[, `:=`(
  open_fair_p  = open_raw_p / sum(open_raw_p),
  close_fair_p = close_raw_p / sum(close_raw_p)
), by = market_id]
ev_split <- strsplit(mo$event_name, " v ", fixed = TRUE)
mo[, `:=`(
  ev_h = canon_afl(vapply(ev_split, function(z) if (length(z) >= 2L) z[1] else "", character(1L))),
  ev_a = canon_afl(vapply(ev_split, function(z) if (length(z) >= 2L) z[2] else "", character(1L)))
)]
bf_h <- mo[team_k == ev_h, .(market_id, bf_date, home_k = team_k,
                             mo_open_p_h = open_fair_p, mo_open_o_h = opening_ltp,
                             mo_close_p_h = close_fair_p, mo_close_o_h = closing_ltp,
                             mo_st_h = status)]
bf_a <- mo[team_k == ev_a, .(market_id, away_k = team_k,
                             mo_open_o_a = opening_ltp, mo_close_o_a = closing_ltp,
                             mo_st_a = status)]
bf_m <- merge(bf_h, bf_a, by = "market_id")
mo_pair <- rbind(
  bf_m[, .(market_id, bf_date, home_k, away_k, mo_open_p_h, mo_open_o_h, mo_open_o_a,
           mo_close_p_h, mo_close_o_h, mo_close_o_a, mo_st_h, mo_st_a)],
  bf_m[, .(market_id, bf_date, home_k = away_k, away_k = home_k,
           mo_open_p_h = 1 - mo_open_p_h, mo_open_o_h = mo_open_o_a, mo_open_o_a = mo_open_o_h,
           mo_close_p_h = 1 - mo_close_p_h, mo_close_o_h = mo_close_o_a, mo_close_o_a = mo_close_o_h,
           mo_st_h = mo_st_a, mo_st_a = mo_st_h)]
)
j_mo <- merge(ev, mo_pair, by = c("home_k", "away_k"), allow.cartesian = TRUE)
j_mo[, dgap := abs(as.integer(mdate - bf_date))]
j_mo <- j_mo[dgap <= 3L]
setorder(j_mo, dgap)
j_mo <- unique(j_mo, by = "match_id")
j_mo <- j_mo[y %in% c(0, 1)]

# 5b. HANDICAP main line (paired opposite +/-h closest to 50/50 at close)
hc <- bf[market_type == "HANDICAP" & !grepl("\\(W\\)|AFLW|Women", event_name, ignore.case = TRUE)]
hc <- hc[is.finite(handicap) & is.finite(closing_ltp) & closing_ltp > 1 & is.finite(opening_ltp) & opening_ltp > 1]
hc[, `:=`(bf_date = as.Date(substr(as.character(open_date), 1, 10)), team_k = canon_afl(runner_name), abs_h = abs(handicap))]
hc[, n_pair := .N, by = .(market_id, abs_h)]
hc2 <- hc[n_pair == 2L]
hc2[, `:=`(open_raw_p = 1 / opening_ltp, close_raw_p = 1 / closing_ltp)]
hc2[, `:=`(
  open_fair_p  = open_raw_p / sum(open_raw_p),
  close_fair_p = close_raw_p / sum(close_raw_p)
), by = .(market_id, abs_h)]
hc2[, rid := seq_len(.N), by = .(market_id, abs_h)]
h1 <- hc2[rid == 1L, .(market_id, bf_date, abs_h, t1 = team_k, h1 = handicap,
                       open_o1 = opening_ltp, close_o1 = closing_ltp, open_p1 = open_fair_p, close_p1 = close_fair_p, st1 = status)]
h2 <- hc2[rid == 2L, .(market_id, abs_h, t2 = team_k, h2 = handicap,
                       open_o2 = opening_ltp, close_o2 = closing_ltp, open_p2 = open_fair_p, close_p2 = close_fair_p, st2 = status)]
hp <- merge(h1, h2, by = c("market_id", "abs_h"))[t1 != t2 & abs(h1 + h2) < 1e-6]
hp[, dist50 := abs(close_p1 - 0.5)]
setorder(hp, market_id, dist50)
hp_main <- unique(hp, by = "market_id")
hp_pair <- rbind(
  hp_main[, .(market_id, bf_date, home_k = t1, away_k = t2, line_home = h1,
              hc_open_p_h = open_p1, hc_open_o_h = open_o1, hc_open_o_a = open_o2,
              hc_close_p_h = close_p1, hc_close_o_h = close_o1, hc_close_o_a = close_o2,
              hc_st_h = st1, hc_st_a = st2)],
  hp_main[, .(market_id, bf_date, home_k = t2, away_k = t1, line_home = h2,
              hc_open_p_h = open_p2, hc_open_o_h = open_o2, hc_open_o_a = open_o1,
              hc_close_p_h = close_p2, hc_close_o_h = close_o2, hc_close_o_a = close_o1,
              hc_st_h = st2, hc_st_a = st1)]
)
j_hc <- merge(ev, hp_pair, by = c("home_k", "away_k"), allow.cartesian = TRUE)
j_hc[, dgap := abs(as.integer(mdate - bf_date))]
j_hc <- j_hc[dgap <= 3L]
setorder(j_hc, dgap)
j_hc <- unique(j_hc, by = "match_id")
j_hc[, y_hc := as.numeric((actual_margin + line_home) > 0)]

cat(sprintf("Betfair Match Odds joined: Tune <=2024 n=%d | Holdout 2025-2026 n=%d (2025=%d, 2026=%d)\n",
            sum(j_mo$season <= 2024L), sum(j_mo$season >= 2025L),
            sum(j_mo$season == 2025L), sum(j_mo$season == 2026L)))
cat(sprintf("Betfair Handicap joined:   Tune <=2024 n=%d | Holdout 2025-2026 n=%d (2025=%d, 2026=%d)\n\n",
            sum(j_hc$season <= 2024L), sum(j_hc$season >= 2025L),
            sum(j_hc$season == 2025L), sum(j_hc$season == 2026L)))

# ---- 6. TUNE STAGE (STRICTLY <= 2024 ONLY! ZERO PEEKING AT 2025-2026!) -------
tr_all <- copy(ev[season <= 2024L])
te_all <- copy(ev[season >= 2025L])

cat("--- STEP A: FEATURE DIAGNOSTICS ON TUNE SET ONLY (2022-2024, n=", nrow(tr_all), ") ---\n", sep = "")
tr_all[, resid := actual_margin - pm]
cand_feats <- c(
  # Weather (margin compression & direct)
  "pm_x_wet", "pm_x_lograin", "pm_x_wind", "pm_x_wetflag", "wet_ball_index", "wind_disruption",
  # Travel & Short Break
  "rest_diff", "short_break_diff", "long_break_diff", "flight_km_diff", "log_flight_diff",
  "interstate_diff", "wa_trip_diff", "short_interstate_diff", "off_interstate_short_diff",
  "away_short_inter", "away_off_inter_short",
  # v7 causal features
  "ridge_resid", "ridge_fast_diff", "conv_luck_diff", "cont4_diff", "rook_diff", "exp_diff"
)
diag_rows <- rbindlist(lapply(cand_feats, function(fc) {
  x <- tr_all[[fc]]; ok <- is.finite(x) & is.finite(tr_all$resid)
  if (sum(ok) < 30L || stats::sd(x[ok]) < 1e-9) return(NULL)
  ct <- stats::cor.test(x[ok], tr_all$resid[ok])
  # Also check correlation with |resid| (dispersion signal for Handicap!)
  ct_abs <- stats::cor.test(x[ok], abs(tr_all$resid[ok]))
  data.table(feature = fc, r_margin_resid = round(unname(ct$estimate), 4),
             t_resid = round(unname(ct$statistic), 2), p_resid = round(ct$p.value, 4),
             r_abs_resid = round(unname(ct_abs$estimate), 4),
             p_abs = round(ct_abs$p.value, 4))
}))
print(diag_rows)

# Check wet/wind effect on margin dispersion strictly on <= 2024
disp_fit_tune <- stats::lm(log(pmax(abs(resid), 1.0)) ~ wet_ball_index + wind_disruption + wet_flag, data = tr_all)
cat("\nTune (<=2024) Heteroscedastic Margin Dispersion Fit (log|resid| ~ weather):\n")
print(round(summary(disp_fit_tune)$coefficients, 4))

# Fit L2 Ridge Residual Head + Direct L2 Logit WP Head + Heteroscedastic SD strictly on <= 2024!
fit_strict_arm <- function(train_dt, feat_cols, lam_grid = c(50, 150, 300, 600, 1200),
                           wp_slope_grid = c(1.5, 1.85, 2.2),
                           lscale_grid = c(0.95, 1.00, 1.05, 1.08),
                           use_weather_sd = FALSE) {
  seasons_tr <- sort(unique(train_dt$season))
  bin_idx <- which(train_dt$y %in% c(0, 1))

  if (length(feat_cols) == 0L) {
    # Base frozen TORP: tune ONLY margin_sd strictly on <= 2024 residuals!
    resid_tr <- train_dt$actual_margin - train_dt$pm
    msd_base <- stats::sd(resid_tr, na.rm = TRUE)
    # Also compute optimal Gaussian NLL margin_sd on <= 2024
    msd_opt <- sqrt(mean(resid_tr^2, na.rm = TRUE))
    return(list(
      type = "base", feat_cols = character(0),
      margin_sd = msd_opt, use_weather_sd = use_weather_sd,
      disp_coef = if (use_weather_sd) stats::coef(stats::lm(log(pmax(abs(resid_tr), 1.0)) ~ wet_ball_index + wind_disruption, data = train_dt)) else NULL,
      cv_mae = mean(abs(resid_tr)),
      cv_ll  = mean(ll_bin(train_dt$y[bin_idx], train_dt$pw[bin_idx])),
      best_lam = NA_real_, best_wp_slope = NA_real_, best_lscale = 1.0
    ))
  }

  # 1. Select Ridge lambda strictly via 3-fold Leave-One-Season-Out CV inside 2022-2024
  best_lam <- lam_grid[1]; best_cv_rmse <- Inf; best_oof_dm <- rep(0, nrow(train_dt))
  for (lam in lam_grid) {
    oof_dm <- rep(0, nrow(train_dt))
    for (s in seasons_tr) {
      tr_f <- train_dt[season != s]
      va_i <- which(train_dt$season == s)
      hd <- fit_afl_v7_residual_head(
        transform(as.data.frame(tr_f), pred_margin = pm, pred_win = pw),
        feature_cols = feat_cols, lambda = lam, wp_slope = 1.85, logit_scale = 1.0
      )
      pr <- predict_afl_v7_residual(hd, transform(as.data.frame(train_dt[va_i]), pred_margin = pm, pred_win = pw))
      oof_dm[va_i] <- pr$delta_margin
    }
    rmse_cv <- sqrt(mean((train_dt$actual_margin - (train_dt$pm + oof_dm))^2))
    if (rmse_cv < best_cv_rmse) {
      best_cv_rmse <- rmse_cv
      best_lam <- lam
      best_oof_dm <- oof_dm
    }
  }

  # 2. Select (wp_slope, logit_scale) strictly on <= 2024 OOF delta_margin (ZERO 2025-26 peek!)
  oof_resid <- train_dt$actual_margin - (train_dt$pm + best_oof_dm)
  msd_cv <- sqrt(mean(oof_resid^2))
  sigma_raw <- stats::sd(train_dt$actual_margin - train_dt$pm)

  best_ll <- Inf; best_ws <- 1.85; best_ls <- 1.0
  for (ws in wp_slope_grid) {
    for (ls in lscale_grid) {
      pw_try <- stats::plogis(ls * (lgt(train_dt$pw[bin_idx]) + (ws / max(sigma_raw, 1.0)) * best_oof_dm[bin_idx]))
      ll_try <- mean(ll_bin(train_dt$y[bin_idx], pw_try))
      if (ll_try < best_ll) {
        best_ll <- ll_try; best_ws <- ws; best_ls <- ls
      }
    }
  }

  # 3. Fit final frozen model strictly on ALL 2022-2024 rows using CV-chosen hyperparams
  hd_final <- fit_afl_v7_residual_head(
    transform(as.data.frame(train_dt), pred_margin = pm, pred_win = pw),
    feature_cols = feat_cols, lambda = best_lam, wp_slope = best_ws, logit_scale = best_ls
  )

  # Optional heteroscedastic weather dispersion fit strictly on <= 2024 OOF residuals
  disp_fit <- if (use_weather_sd) {
    # Fit log(resid^2) / 2 ~ wet_ball_index + wind_disruption (Gaussian MLE scale via optim!)
    wb <- ifelse(is.finite(train_dt$wet_ball_index), train_dt$wet_ball_index, 0)
    wd <- ifelse(is.finite(train_dt$wind_disruption), train_dt$wind_disruption, 0)
    obj_sd <- function(par) {
      sd_i <- pmax(15.0, msd_cv * exp(par[1] * wb + par[2] * wd))
      mean(log(sd_i) + 0.5 * (oof_resid / sd_i)^2) + 0.05 * sum(par^2)
    }
    opt <- stats::optim(c(0, 0), obj_sd, method = "BFGS")
    opt$par
  } else NULL

  list(
    type = "ridge", feat_cols = feat_cols, head = hd_final,
    margin_sd = msd_cv, use_weather_sd = use_weather_sd, disp_par = disp_fit,
    cv_mae = mean(abs(oof_resid)), cv_rmse = best_cv_rmse, cv_ll = best_ll,
    best_lam = best_lam, best_wp_slope = best_ws, best_lscale = best_ls
  )
}

predict_strict_arm <- function(arm, df) {
  if (arm$type == "base") {
    pm_hat <- df$pm
    pw_hat <- df$pw
  } else {
    pr <- predict_afl_v7_residual(arm$head, transform(as.data.frame(df), pred_margin = pm, pred_win = pw))
    pm_hat <- pr$pred_margin_v7
    pw_hat <- pr$pred_win_v7
  }
  msd <- rep(arm$margin_sd, nrow(df))
  if (isTRUE(arm$use_weather_sd) && !is.null(arm$disp_par)) {
    wb <- ifelse(is.finite(df$wet_ball_index), df$wet_ball_index, 0)
    wd <- ifelse(is.finite(df$wind_disruption), df$wind_disruption, 0)
    msd <- pmax(15.0, arm$margin_sd * exp(arm$disp_par[1] * wb + arm$disp_par[2] * wd))
  }
  list(pm = pm_hat, pw = pw_hat, msd = msd)
}

# Also define a Direct Penalized Logistic WP Head (L2 logit residual on top of frozen lgt(pw))
# so weather/travel effects on win probability (even symmetric favourite compression) are tested cleanly!
fit_direct_logit_arm <- function(train_dt, feat_cols, lam_grid = c(10, 30, 80, 200)) {
  d <- train_dt[y %in% c(0, 1)]
  seasons_tr <- sort(unique(d$season))
  make_X <- function(dt, mu = NULL, sdv = NULL) {
    M <- as.matrix(dt[, ..feat_cols])
    storage.mode(M) <- "double"
    if (is.null(mu)) {
      mu <- apply(M, 2, function(z) mean(z, na.rm = TRUE))
      sdv <- apply(M, 2, function(z) stats::sd(z, na.rm = TRUE))
      mu[!is.finite(mu)] <- 0; sdv[!is.finite(sdv) | sdv < 1e-6] <- 1
    }
    for (j in seq_len(ncol(M))) {
      v <- M[, j]; M[, j] <- (ifelse(is.finite(v), v, mu[j]) - mu[j]) / sdv[j]
    }
    list(X = M, mu = mu, sd = sdv)
  }
  fit_one <- function(X, offset, yy, lam) {
    # Optimize (alpha_scale, beta) with penalty on (alpha_scale - 1)^2 + sum(beta^2)
    p <- ncol(X)
    fn <- function(par) {
      a <- par[1]; b <- par[-1]
      eta <- a * offset + as.numeric(X %*% b)
      pr <- stats::plogis(eta)
      mean(ll_bin(yy, pr)) + (lam / nrow(X)) * (0.5 * (a - 1.0)^2 + 0.5 * sum(b^2))
    }
    gr <- function(par) {
      a <- par[1]; b <- par[-1]
      eta <- a * offset + as.numeric(X %*% b)
      diff <- (stats::plogis(eta) - yy) / nrow(X)
      ga <- sum(diff * offset) + (lam / nrow(X)) * (a - 1.0)
      gb <- as.numeric(crossprod(X, diff)) + (lam / nrow(X)) * b
      c(ga, gb)
    }
    stats::optim(c(1.0, rep(0, p)), fn, gr, method = "BFGS")$par
  }

  best_lam <- lam_grid[1]; best_ll <- Inf
  for (lam in lam_grid) {
    oof_p <- rep(NA_real_, nrow(d))
    for (s in seasons_tr) {
      tr_i <- which(d$season != s); va_i <- which(d$season == s)
      sc <- make_X(d[tr_i])
      par <- fit_one(sc$X, d$lgt_pw[tr_i], d$y[tr_i], lam)
      Xv <- make_X(d[va_i], sc$mu, sc$sd)$X
      oof_p[va_i] <- stats::plogis(par[1] * d$lgt_pw[va_i] + as.numeric(Xv %*% par[-1]))
    }
    ll_cv <- mean(ll_bin(d$y, oof_p))
    if (ll_cv < best_ll) { best_ll <- ll_cv; best_lam <- lam }
  }
  sc_full <- make_X(d)
  par_full <- fit_one(sc_full$X, d$lgt_pw, d$y, best_lam)
  list(feat_cols = feat_cols, mu = sc_full$mu, sd = sc_full$sd,
       alpha = par_full[1], beta = stats::setNames(par_full[-1], feat_cols),
       best_lam = best_lam, cv_ll = best_ll)
}

predict_direct_logit_arm <- function(arm, df) {
  fcols <- arm$feat_cols
  M <- as.matrix(df[, ..fcols])
  storage.mode(M) <- "double"
  for (j in seq_along(fcols)) {
    v <- M[, j]; M[, j] <- (ifelse(is.finite(v), v, arm$mu[j]) - arm$mu[j]) / arm$sd[j]
  }
  stats::plogis(arm$alpha * df$lgt_pw + as.numeric(M %*% arm$beta))
}

# Feature sets (strictly pre-match causal!)
V7_COLS <- c("ridge_resid", "ridge_fast_diff", "conv_luck_diff", "cont4_diff", "rook_diff", "exp_diff")
WX_COLS <- c("pm_x_wet", "pm_x_lograin", "pm_x_wind", "pm_x_wetflag")
TR_COLS <- c("rest_diff", "short_break_diff", "long_break_diff", "flight_km_diff",
             "interstate_diff", "wa_trip_diff", "short_interstate_diff", "off_interstate_short_diff")

# Fit all arms STRICTLY on <= 2024 (ZERO access to 2025-2026!)
arm_specs <- list(
  Base_TORP             = list(cols = character(0),            wx_sd = FALSE),
  Base_Weather          = list(cols = WX_COLS,                 wx_sd = TRUE),
  Base_Travel           = list(cols = TR_COLS,                 wx_sd = FALSE),
  Base_Weather_Travel   = list(cols = c(WX_COLS, TR_COLS),     wx_sd = TRUE),
  v7_Strict             = list(cols = V7_COLS,                 wx_sd = FALSE),
  v7_Weather            = list(cols = c(V7_COLS, WX_COLS),     wx_sd = TRUE),
  v7_Travel             = list(cols = c(V7_COLS, TR_COLS),     wx_sd = FALSE),
  v7_Weather_Travel     = list(cols = c(V7_COLS, WX_COLS, TR_COLS), wx_sd = TRUE)
)

fitted_arms <- list()
cat("\n--- STEP B: TUNE-SET (2022-2024) 3-FOLD SEASON-CV SUMMARY (ZERO 2025-2026 PEEK!) ---\n")
tune_summary <- rbindlist(lapply(names(arm_specs), function(nm) {
  sp <- arm_specs[[nm]]
  fit <- fit_strict_arm(tr_all, sp$cols, use_weather_sd = sp$wx_sd)
  fitted_arms[[nm]] <<- fit
  data.table(
    arm        = nm,
    best_lam   = fit$best_lam,
    wp_slope   = fit$best_wp_slope,
    logit_scl  = fit$best_lscale,
    margin_sd  = round(fit$margin_sd, 2),
    wx_sd_b1   = if (!is.null(fit$disp_par)) round(fit$disp_par[1], 3) else 0,
    wx_sd_b2   = if (!is.null(fit$disp_par)) round(fit$disp_par[2], 3) else 0,
    tune_cv_mae = round(fit$cv_mae, 3),
    tune_cv_ll  = round(fit$cv_ll, 5)
  )
}))
print(tune_summary)

# Also fit Direct L2 Logit WP arms (Base + Weather+Travel, and v7 + Weather+Travel) strictly on <= 2024
logit_wx_tr <- fit_direct_logit_arm(tr_all, c(WX_COLS, TR_COLS))
logit_v7_wx_tr <- fit_direct_logit_arm(tr_all, c(V7_COLS, WX_COLS, TR_COLS))
cat(sprintf("Direct L2 Logit (Tune <=2024 CV): Base+Wx+Tr LL=%.5f (lam=%d, alpha=%.3f) | v7+Wx+Tr LL=%.5f (lam=%d, alpha=%.3f)\n",
            logit_wx_tr$cv_ll, logit_wx_tr$best_lam, logit_wx_tr$alpha,
            logit_v7_wx_tr$cv_ll, logit_v7_wx_tr$best_lam, logit_v7_wx_tr$alpha))

# ---- 7. ONE-SHOT EVALUATION ON UNTOUCHED HOLDOUT (2025-2026) -----------------
cat("\n================================================================================\n")
cat("  STEP C: ONE-SHOT EVALUATION ON UNTOUCHED 2025-2026 HOLDOUT\n")
cat("================================================================================\n")

# 7a. Full 2025-2026 AFLM (n = 434) Margin MAE, RMSE, Binary LL
te_bin <- te_all[y %in% c(0, 1)]
holdout_full <- rbindlist(lapply(names(fitted_arms), function(nm) {
  pr <- predict_strict_arm(fitted_arms[[nm]], te_all)
  pr_b <- predict_strict_arm(fitted_arms[[nm]], te_bin)
  data.table(
    arm       = nm,
    n_matches = nrow(te_all),
    mae_25_26 = round(mean(abs(te_all$actual_margin - pr$pm)), 3),
    rmse_25_26 = round(sqrt(mean((te_all$actual_margin - pr$pm)^2)), 3),
    ll_25_26  = round(mean(ll_bin(te_bin$y, pr_b$pw)), 5)
  )
}))
# Add direct logit rows
holdout_full <- rbind(
  holdout_full,
  data.table(arm = "DirectLogit_Wx_Tr", n_matches = nrow(te_all), mae_25_26 = NA_real_, rmse_25_26 = NA_real_,
             ll_25_26 = round(mean(ll_bin(te_bin$y, predict_direct_logit_arm(logit_wx_tr, te_bin))), 5)),
  data.table(arm = "DirectLogit_v7_Wx_Tr", n_matches = nrow(te_all), mae_25_26 = NA_real_, rmse_25_26 = NA_real_,
             ll_25_26 = round(mean(ll_bin(te_bin$y, predict_direct_logit_arm(logit_v7_wx_tr, te_bin))), 5))
)
cat("\n--- Full 2025-2026 AFLM Holdout (n = ", nrow(te_all), ") ---\n", sep = "")
print(holdout_full)

# 7b. Betfair Match Odds Opening & Closing (Untouched Holdout 2025-2026, n = 105)
mo_te <- copy(j_mo[season >= 2025L])
hc_te <- copy(j_hc[season >= 2025L])

all_bf_rows <- list()

for (nm in names(fitted_arms)) {
  pr_mo <- predict_strict_arm(fitted_arms[[nm]], mo_te)
  pr_hc <- predict_strict_arm(fitted_arms[[nm]], hc_te)
  # Coherent Handicap cover probability: Home + line_home > 0 <=> margin > -line_home
  p_hc_mod <- 1.0 - stats::pnorm((-hc_te$line_home - pr_hc$pm) / pr_hc$msd)

  r_mo_open  <- eval_betfair_market(mo_te$y, pr_mo$pw, mo_te$mo_open_p_h,  mo_te$mo_open_o_h,  mo_te$mo_open_o_a)
  r_mo_close <- eval_betfair_market(mo_te$y, pr_mo$pw, mo_te$mo_close_p_h, mo_te$mo_close_o_h, mo_te$mo_close_o_a)
  r_hc_open  <- eval_betfair_market(hc_te$y_hc, p_hc_mod, hc_te$hc_open_p_h,  hc_te$hc_open_o_h,  hc_te$hc_open_o_a)
  r_hc_close <- eval_betfair_market(hc_te$y_hc, p_hc_mod, hc_te$hc_close_p_h, hc_te$hc_close_o_h, hc_te$hc_close_o_a)

  all_bf_rows[[length(all_bf_rows) + 1L]] <- cbind(data.table(market = "MO_Open",  arm = nm), r_mo_open)
  all_bf_rows[[length(all_bf_rows) + 1L]] <- cbind(data.table(market = "MO_Close", arm = nm), r_mo_close)
  all_bf_rows[[length(all_bf_rows) + 1L]] <- cbind(data.table(market = "HC_Open",  arm = nm), r_hc_open)
  all_bf_rows[[length(all_bf_rows) + 1L]] <- cbind(data.table(market = "HC_Close", arm = nm), r_hc_close)
}

# Add Direct L2 Logit WP arms on Match Odds Open & Close
for (dl_pair in list(list("DirectLogit_Wx_Tr", logit_wx_tr), list("DirectLogit_v7_Wx_Tr", logit_v7_wx_tr))) {
  p_dl <- predict_direct_logit_arm(dl_pair[[2]], mo_te)
  all_bf_rows[[length(all_bf_rows) + 1L]] <- cbind(
    data.table(market = "MO_Open", arm = dl_pair[[1]]),
    eval_betfair_market(mo_te$y, p_dl, mo_te$mo_open_p_h, mo_te$mo_open_o_h, mo_te$mo_open_o_a)
  )
  all_bf_rows[[length(all_bf_rows) + 1L]] <- cbind(
    data.table(market = "MO_Close", arm = dl_pair[[1]]),
    eval_betfair_market(mo_te$y, p_dl, mo_te$mo_close_p_h, mo_te$mo_close_o_h, mo_te$mo_close_o_a)
  )
}

bf_res <- rbindlist(all_bf_rows)
bf_res_fmt <- copy(bf_res)
for (cc in c("model_ll", "market_ll", "delta_ll", "ci_lo", "ci_hi")) bf_res_fmt[, (cc) := round(get(cc), 5)]
for (cc in c("p_boot", "p_ttest")) bf_res_fmt[, (cc) := round(get(cc), 4)]
for (cc in c("roi_cap8_0pp", "roi_cap8_3pp", "roi_cap8_5pp")) bf_res_fmt[, (cc) := round(get(cc), 2)]

for (mk in c("MO_Open", "MO_Close", "HC_Open", "HC_Close")) {
  cat(sprintf("\n--- UNTOUCHED 2025-2026 HOLDOUT: %s ---\n", mk))
  print(bf_res_fmt[market == mk, .(arm, n, model_ll, market_ll, delta_ll, ci_lo, ci_hi, p_boot, p_ttest,
                                   bets_3pp, roi_cap8_3pp, bets_5pp, roi_cap8_5pp)])
}

# Paired comparison vs Base_TORP and vs v7_Strict on 2025-2026 Holdout
cat("\n--- PAIRED MODEL-vs-MODEL DELTA LL ON UNTOUCHED 2025-2026 HOLDOUT ---\n")
p_base_mo <- predict_strict_arm(fitted_arms[["Base_TORP"]], mo_te)$pw
p_v7_mo   <- predict_strict_arm(fitted_arms[["v7_Strict"]], mo_te)$pw
p_base_hc_pr <- predict_strict_arm(fitted_arms[["Base_TORP"]], hc_te)
p_base_hc <- 1.0 - stats::pnorm((-hc_te$line_home - p_base_hc_pr$pm) / p_base_hc_pr$msd)
p_v7_hc_pr <- predict_strict_arm(fitted_arms[["v7_Strict"]], hc_te)
p_v7_hc   <- 1.0 - stats::pnorm((-hc_te$line_home - p_v7_hc_pr$pm) / p_v7_hc_pr$msd)

for (nm in setdiff(names(fitted_arms), "Base_TORP")) {
  pr_m <- predict_strict_arm(fitted_arms[[nm]], mo_te)
  pr_h <- predict_strict_arm(fitted_arms[[nm]], hc_te)
  ph   <- 1.0 - stats::pnorm((-hc_te$line_home - pr_h$pm) / pr_h$msd)
  d_mo_b <- ll_bin(mo_te$y, pr_m$pw) - ll_bin(mo_te$y, p_base_mo)
  d_mo_v <- ll_bin(mo_te$y, pr_m$pw) - ll_bin(mo_te$y, p_v7_mo)
  d_hc_b <- ll_bin(hc_te$y_hc, ph) - ll_bin(hc_te$y_hc, p_base_hc)
  d_hc_v <- ll_bin(hc_te$y_hc, ph) - ll_bin(hc_te$y_hc, p_v7_hc)
  cat(sprintf("  %-20s | MO vs Base=%+.5f (p=%.4f) | MO vs v7=%+.5f (p=%.4f) | HC vs Base=%+.5f (p=%.4f) | HC vs v7=%+.5f (p=%.4f)\n",
              nm,
              mean(d_mo_b), if (sd(d_mo_b) > 1e-12) t.test(d_mo_b)$p.value else 1,
              mean(d_mo_v), if (sd(d_mo_v) > 1e-12) t.test(d_mo_v)$p.value else 1,
              mean(d_hc_b), if (sd(d_hc_b) > 1e-12) t.test(d_hc_b)$p.value else 1,
              mean(d_hc_v), if (sd(d_hc_v) > 1e-12) t.test(d_hc_v)$p.value else 1))
}

# Save reproducible CSV outputs
fwrite(tune_summary, file.path(OUT_DIR, "afl_weather_travel_tune_2022_2024.csv"))
fwrite(holdout_full, file.path(OUT_DIR, "afl_weather_travel_holdout_full_2025_2026.csv"))
fwrite(bf_res_fmt,   file.path(OUT_DIR, "afl_weather_travel_holdout_betfair_2025_2026.csv"))
cat("\nSaved reproducible outputs to ", OUT_DIR, "\n", sep = "")
