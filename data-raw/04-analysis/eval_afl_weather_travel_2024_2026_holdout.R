# ==============================================================================
# eval_afl_weather_travel_2024_2026_holdout.R
# Strictly Leak-Free AFL OOS Bake-Off:
#   Tune <= 2023  --->  ONE-SHOT Untouched Holdout 2024-2026 (2027 FROZEN)
#
# Evaluates:
#   1. Match Winner (vs Betfair Match Odds Opening & Closing + Full AFLM)
#   2. Match Handicap (vs Betfair Handicap Opening & Closing)
#   3. Total Points & O/U (155.5 / 165.5 / 175.5 / Pooled + Gaussian NLL & MAE)
#
# Arms compared (on BOTH Base TORP and v7 Strict baseline):
#   - Baseline
#   - Baseline + Interstate Travel / Rest / 6-Day Short Break
#   - Baseline + Kickoff Weather (roof-shielded wind_kmh, rain_mm, wet_game)
#   - Baseline + Both
#
# Metrics: model_ll, market_ll, delta_ll, paired bootstrap 95% CI & p_boot,
#          optimal blend weight a*, and flat net-2%-comm ROI (Cap <= $8).
#
# Run:
#   Rscript "C:/dev/torpverse/torp/data-raw/04-analysis/eval_afl_weather_travel_2024_2026_holdout.R"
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

eval_betfair_market <- function(y, p_mod, p_mkt, odds_h, odds_a,
                                edge_thresh = 0.03, cap_odds = 8.0,
                                comm = 0.02, n_boot = 5000L, seed = 20261213L) {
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
  p_boot <- 2 * min(mean(b_means <= 0), mean(b_means >= 0))
  p_t    <- if (n >= 5L && stats::sd(d) > 1e-12) stats::t.test(d)$p.value else 1.0

  # Optimal linear blend weight a* in [0, 1]: a*p_mod + (1-a)*p_mkt
  opt_a <- stats::optimize(
    function(a) mean(ll_bin(y, a * pm + (1 - a) * pk)),
    interval = c(0, 1)
  )
  a_star <- opt_a$minimum
  a_star_ll <- opt_a$objective

  calc_roi <- function(eth) {
    bH <- (pm - pk >= eth) & (oh <= cap_odds)
    bA <- ((1 - pm) - (1 - pk) >= eth) & (oa <= cap_odds)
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
    a_star       = a_star,
    a_star_ll    = a_star_ll,
    bets_0pp     = r0$n_bets,
    roi_cap8_0pp = r0$roi_pct,
    bets_3pp     = r3$n_bets,
    roi_cap8_3pp = r3$roi_pct,
    bets_5pp     = r5$n_bets,
    roi_cap8_5pp = r5$roi_pct
  )
}

paired_boot_diff <- function(d, n_boot = 5000L, seed = 20261213L) {
  d <- d[is.finite(d)]
  n <- length(d)
  set.seed(seed)
  bm <- replicate(n_boot, mean(d[sample.int(n, n, replace = TRUE)]))
  ci <- as.numeric(stats::quantile(bm, c(0.025, 0.975)))
  p_boot <- 2 * min(mean(bm <= 0), mean(bm >= 0))
  list(mean = mean(d), ci_lo = ci[1], ci_hi = ci[2], p_boot = p_boot)
}

cat("================================================================================\n")
cat("  AFL STRICT TUNE (<=2023) vs UNTOUCHED HOLDOUT (2024-2026) OOS BAKE-OFF\n")
cat("  Features: Interstate Travel + Short Break + Roof-Shielded Kickoff Weather\n")
cat("  Markets:  Betfair Match Odds Open/Close, Handicap Open/Close, & Total Points\n")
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
  home_score  = as.numeric(home_score),
  away_score  = as.numeric(away_score),
  margin      = as.numeric(home_score) - as.numeric(away_score),
  total_pts   = as.numeric(home_score) + as.numeric(away_score)
)][!is.na(margin) & !is.na(match_date)], by = "match_id")

xg_u <- unique(xg_dt[, .(match_id = as.character(match_id), xmargin = as.numeric(xscore_diff))], by = "match_id")
m_hist <- merge(m_hist, xg_u, by = "match_id", all.x = TRUE)
m_hist[, home_xmargin := fifelse(is.finite(xmargin), 0.65 * xmargin + 0.35 * margin, margin)]

# ---- 2. Roof-Shielded Kickoff Weather Features (via sportweather) ------------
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

wd_sw <- as.data.table(add_afl_sportweather_features(
  as.data.frame(wd_u),
  venue_col    = "venue",
  temp_col     = "temp_avg",
  rain_col     = "precipitation_total",
  wind_col     = "wind_avg",
  humidity_col = "humidity_avg"
))

roof_vec <- (!is.na(wd_sw$roof_closed) & wd_sw$roof_closed) |
            (!is.na(wd_sw$is_roof_raw) & wd_sw$is_roof_raw) |
            grepl("docklands|marvel|etihad", wd_sw$venue, ignore.case = TRUE)

wd_sw[, `:=`(
  eff_roof      = as.numeric(roof_vec),
  rain_mm       = fifelse(roof_vec, 0.0, pmax(0.0, precipitation_total)),
  wind_kmh      = fifelse(roof_vec, 0.0, pmax(0.0, wind_avg))
)]
wd_sw[, `:=`(
  log_rain  = log1p(rain_mm),
  wet_game  = as.numeric(rain_mm >= 1.0),
  heavy_wet = as.numeric(rain_mm >= 3.0),
  high_wind = as.numeric(wind_kmh >= 22.0),
  wind_ex15 = pmax(0.0, wind_kmh - 15.0)
)]

# ---- 3. Strictly Causal Interstate Travel & Short Break Features -------------
m_geo <- merge(m_hist, wd_sw[, .(match_id, venue_lat, venue_lon)], by = "match_id", all.x = TRUE)
m_geo <- merge(m_geo, CLUB_HOME[, .(home_k = team_k, h_state = home_state, h_lat = home_lat, h_lon = home_lon)], by = "home_k", all.x = TRUE)
m_geo <- merge(m_geo, CLUB_HOME[, .(away_k = team_k, a_state = home_state, a_lat = home_lat, a_lon = home_lon)], by = "away_k", all.x = TRUE)
m_geo[!is.finite(venue_lat), venue_lat := h_lat]
m_geo[!is.finite(venue_lon), venue_lon := h_lon]
m_geo[, match_state := fifelse(is.na(venue_state) | !nzchar(venue_state), h_state, venue_state)]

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
  long_break           = as.numeric(days_rest >= 8.0),
  short_interstate     = as.numeric(days_rest <= 6.0 & interstate == 1.0),
  off_interstate_short = as.numeric(days_rest <= 6.0 & prev_interstate == 1.0)
)]

th <- tm_sched[is_home == 1L, .(
  match_id,
  h_rest = days_rest, h_short = short_break, h_long = long_break,
  h_km = flight_km, h_interstate = interstate, h_wa = wa_trip,
  h_short_inter = short_interstate, h_off_inter_short = off_interstate_short
)]
ta <- tm_sched[is_home == 0L, .(
  match_id,
  a_rest = days_rest, a_short = short_break, a_long = long_break,
  a_km = flight_km, a_interstate = interstate, a_wa = wa_trip,
  a_short_inter = short_interstate, a_off_inter_short = off_interstate_short
)]
travel_dt <- merge(th, ta, by = "match_id")
travel_dt[, `:=`(
  rest_diff                 = h_rest - a_rest,
  short_break_diff          = a_short - h_short,
  long_break_diff           = h_long - a_long,
  flight_km_diff            = (a_km - h_km) / 1000.0,
  interstate_diff           = a_interstate - h_interstate,
  wa_trip_diff              = a_wa - h_wa,
  short_interstate_diff     = a_short_inter - h_short_inter,
  off_interstate_short_diff = a_off_inter_short - h_off_inter_short,
  sum_short_break           = h_short + a_short,
  sum_flight_km             = (h_km + a_km) / 1000.0,
  sum_rest                  = h_rest + a_rest
)]

# ---- 4. Assemble Master 2022-2026 Match Evaluation Frame ---------------------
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

ev <- merge(ev, m_hist[, .(match_id, res_date = match_date, home_team, away_team, home_k, away_k, venue_name, total_pts)],
            by = "match_id", all.x = TRUE)
ev[, mdate := fifelse(!is.na(res_date), res_date, fifelse(!is.na(pred_date_utc), pred_date_utc, pred_date_st))]
ev[, y := ifelse(actual_margin > 0, 1.0, ifelse(actual_margin < 0, 0.0, 0.5))]
stopifnot(!anyNA(ev$mdate))

ev <- merge(ev, cont_dt, by = "match_id", all.x = TRUE)
ev <- merge(ev, conv_dt, by = "match_id", all.x = TRUE)
ev <- merge(ev, wd_sw[, .(match_id, eff_roof, rain_mm, log_rain, wind_kmh, wind_ex15,
                          temp_avg, humidity_avg, wet_game, heavy_wet, high_wind,
                          wet_ball_index, wind_disruption, heat_stress_c, carry_index)],
            by = "match_id", all.x = TRUE)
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

ev[, `:=`(
  pm_x_wet     = pm * wet_ball_index,
  pm_x_lograin = pm * log_rain,
  pm_x_wind    = pm * wind_disruption,
  pm_x_wetgame = pm * wet_game,
  lgt_pw       = lgt(pw)
)]
setorder(ev, season, mdate, match_id)

cat(sprintf("Master AFLM Match Frame: %d matches | Tune <=2023 (2022-2023): n=%d | Untouched Holdout 2024-2026: n=%d\n",
            nrow(ev), sum(ev$season <= 2023L), sum(ev$season >= 2024L)))
cat(sprintf("Weather coverage: %d/%d (%.1f%%) | Wet games (>=1mm outdoor): %d (%.1f%%) | High wind (>=22km/h): %d (%.1f%%)\n",
            sum(is.finite(ev$wind_kmh)), nrow(ev), 100 * mean(is.finite(ev$wind_kmh)),
            sum(ev$wet_game == 1, na.rm = TRUE), 100 * mean(ev$wet_game == 1, na.rm = TRUE),
            sum(ev$high_wind == 1, na.rm = TRUE), 100 * mean(ev$high_wind == 1, na.rm = TRUE)))

# ---- 5. Join Betfair AFL Opening & Closing (Match Odds + Handicap) -----------
bf <- as.data.table(read_parquet(BF_PATH))

mo <- bf[market_type == "MATCH_ODDS" & !grepl("\\(W\\)|AFLW|Women", event_name, ignore.case = TRUE)]
mo <- mo[is.finite(closing_ltp) & closing_ltp > 1 & is.finite(opening_ltp) & opening_ltp > 1]
mo[, `:=`(bf_date = as.Date(substr(as.character(open_date), 1, 10)), team_k = canon_afl(runner_name))]
mo[, n_r := .N, by = market_id]
mo <- mo[n_r == 2L]
mo[, `:=`(open_raw_p = 1 / opening_ltp, close_raw_p = 1 / closing_ltp)]
mo[, `:=`(open_fair_p = open_raw_p / sum(open_raw_p), close_fair_p = close_raw_p / sum(close_raw_p)), by = market_id]
ev_split <- strsplit(mo$event_name, " v ", fixed = TRUE)
mo[, `:=`(
  ev_h = canon_afl(vapply(ev_split, function(z) if (length(z) >= 2L) z[1] else "", character(1L))),
  ev_a = canon_afl(vapply(ev_split, function(z) if (length(z) >= 2L) z[2] else "", character(1L)))
)]
bf_h <- mo[team_k == ev_h, .(market_id, bf_date, home_k = team_k,
                             mo_open_p_h = open_fair_p, mo_open_o_h = opening_ltp,
                             mo_close_p_h = close_fair_p, mo_close_o_h = closing_ltp)]
bf_a <- mo[team_k == ev_a, .(market_id, away_k = team_k, mo_open_o_a = opening_ltp, mo_close_o_a = closing_ltp)]
bf_m <- merge(bf_h, bf_a, by = "market_id")
mo_pair <- rbind(
  bf_m[, .(market_id, bf_date, home_k, away_k, mo_open_p_h, mo_open_o_h, mo_open_o_a, mo_close_p_h, mo_close_o_h, mo_close_o_a)],
  bf_m[, .(market_id, bf_date, home_k = away_k, away_k = home_k,
           mo_open_p_h = 1 - mo_open_p_h, mo_open_o_h = mo_open_o_a, mo_open_o_a = mo_open_o_h,
           mo_close_p_h = 1 - mo_close_p_h, mo_close_o_h = mo_close_o_a, mo_close_o_a = mo_close_o_h)]
)
j_mo <- merge(ev, mo_pair, by = c("home_k", "away_k"), allow.cartesian = TRUE)
j_mo[, dgap := abs(as.integer(mdate - bf_date))]
j_mo <- j_mo[dgap <= 3L]
setorder(j_mo, dgap)
j_mo <- unique(j_mo, by = "match_id")[y %in% c(0, 1)]

hc <- bf[market_type == "HANDICAP" & !grepl("\\(W\\)|AFLW|Women", event_name, ignore.case = TRUE)]
hc <- hc[is.finite(handicap) & is.finite(closing_ltp) & closing_ltp > 1 & is.finite(opening_ltp) & opening_ltp > 1]
hc[, `:=`(bf_date = as.Date(substr(as.character(open_date), 1, 10)), team_k = canon_afl(runner_name), abs_h = abs(handicap))]
hc[, n_pair := .N, by = .(market_id, abs_h)]
hc2 <- hc[n_pair == 2L]
hc2[, `:=`(open_raw_p = 1 / opening_ltp, close_raw_p = 1 / closing_ltp)]
hc2[, `:=`(open_fair_p = open_raw_p / sum(open_raw_p), close_fair_p = close_raw_p / sum(close_raw_p)), by = .(market_id, abs_h)]
hc2[, rid := seq_len(.N), by = .(market_id, abs_h)]
h1 <- hc2[rid == 1L, .(market_id, bf_date, abs_h, t1 = team_k, h1 = handicap,
                       open_o1 = opening_ltp, close_o1 = closing_ltp, open_p1 = open_fair_p, close_p1 = close_fair_p)]
h2 <- hc2[rid == 2L, .(market_id, abs_h, t2 = team_k, h2 = handicap,
                       open_o2 = opening_ltp, close_o2 = closing_ltp, open_p2 = open_fair_p, close_p2 = close_fair_p)]
hp <- merge(h1, h2, by = c("market_id", "abs_h"))[t1 != t2 & abs(h1 + h2) < 1e-6]
hp[, dist50 := abs(close_p1 - 0.5)]
setorder(hp, market_id, dist50)
hp_main <- unique(hp, by = "market_id")
hp_pair <- rbind(
  hp_main[, .(market_id, bf_date, home_k = t1, away_k = t2, line_home = h1,
              hc_open_p_h = open_p1, hc_open_o_h = open_o1, hc_open_o_a = open_o2,
              hc_close_p_h = close_p1, hc_close_o_h = close_o1, hc_close_o_a = close_o2)],
  hp_main[, .(market_id, bf_date, home_k = t2, away_k = t1, line_home = h2,
              hc_open_p_h = open_p2, hc_open_o_h = open_o2, hc_open_o_a = open_o1,
              hc_close_p_h = close_p2, hc_close_o_h = close_o2, hc_close_o_a = close_o1)]
)
j_hc <- merge(ev, hp_pair, by = c("home_k", "away_k"), allow.cartesian = TRUE)
j_hc[, dgap := abs(as.integer(mdate - bf_date))]
j_hc <- j_hc[dgap <= 3L]
setorder(j_hc, dgap)
j_hc <- unique(j_hc, by = "match_id")
j_hc[, y_hc := as.numeric((actual_margin + line_home) > 0)]

cat(sprintf("Betfair Match Odds joined: Tune <=2023 n=%d | Holdout 2024-2026 n=%d (2024=%d, 2025=%d, 2026=%d)\n",
            sum(j_mo$season <= 2023L), sum(j_mo$season >= 2024L),
            sum(j_mo$season == 2024L), sum(j_mo$season == 2025L), sum(j_mo$season == 2026L)))
cat(sprintf("Betfair Handicap joined:   Tune <=2023 n=%d | Holdout 2024-2026 n=%d (2024=%d, 2025=%d, 2026=%d)\n\n",
            sum(j_hc$season <= 2023L), sum(j_hc$season >= 2024L),
            sum(j_hc$season == 2024L), sum(j_hc$season == 2025L), sum(j_hc$season == 2026L)))

# ---- 6. PART A: MATCH WINNER & HANDICAP BAKE-OFF (TUNE <= 2023 -> HOLDOUT 2024-2026) ----
fit_strict_arm <- function(train_dt, feat_cols, lam_grid = c(50, 150, 300, 600, 1200),
                           wp_slope_grid = c(1.5, 1.85, 2.2),
                           lscale_grid = c(0.95, 1.00, 1.05, 1.08),
                           use_weather_sd = FALSE) {
  seasons_tr <- sort(unique(train_dt$season))
  bin_idx <- which(train_dt$y %in% c(0, 1))

  if (length(feat_cols) == 0L) {
    resid_tr <- train_dt$actual_margin - train_dt$pm
    msd_opt <- sqrt(mean(resid_tr^2, na.rm = TRUE))
    return(list(
      type = "base", feat_cols = character(0), margin_sd = msd_opt,
      use_weather_sd = use_weather_sd, disp_par = NULL,
      cv_mae = mean(abs(resid_tr)), cv_ll = mean(ll_bin(train_dt$y[bin_idx], train_dt$pw[bin_idx])),
      best_lam = NA_real_, best_wp_slope = NA_real_, best_lscale = 1.0
    ))
  }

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
      best_cv_rmse <- rmse_cv; best_lam <- lam; best_oof_dm <- oof_dm
    }
  }

  oof_resid <- train_dt$actual_margin - (train_dt$pm + best_oof_dm)
  msd_cv <- sqrt(mean(oof_resid^2))
  sigma_raw <- stats::sd(train_dt$actual_margin - train_dt$pm)

  best_ll <- Inf; best_ws <- 1.85; best_ls <- 1.0
  for (ws in wp_slope_grid) {
    for (ls in lscale_grid) {
      pw_try <- stats::plogis(ls * (lgt(train_dt$pw[bin_idx]) + (ws / max(sigma_raw, 1.0)) * best_oof_dm[bin_idx]))
      ll_try <- mean(ll_bin(train_dt$y[bin_idx], pw_try))
      if (ll_try < best_ll) { best_ll <- ll_try; best_ws <- ws; best_ls <- ls }
    }
  }

  hd_final <- fit_afl_v7_residual_head(
    transform(as.data.frame(train_dt), pred_margin = pm, pred_win = pw),
    feature_cols = feat_cols, lambda = best_lam, wp_slope = best_ws, logit_scale = best_ls
  )

  disp_fit <- if (use_weather_sd) {
    wb <- ifelse(is.finite(train_dt$wet_ball_index), train_dt$wet_ball_index, 0)
    wd <- ifelse(is.finite(train_dt$wind_disruption), train_dt$wind_disruption, 0)
    obj_sd <- function(par) {
      sd_i <- pmax(15.0, msd_cv * exp(par[1] * wb + par[2] * wd))
      mean(log(sd_i) + 0.5 * (oof_resid / sd_i)^2) + 0.05 * sum(par^2)
    }
    stats::optim(c(0, 0), obj_sd, method = "BFGS")$par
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
    pm_hat <- df$pm; pw_hat <- df$pw
  } else {
    pr <- predict_afl_v7_residual(arm$head, transform(as.data.frame(df), pred_margin = pm, pred_win = pw))
    pm_hat <- pr$pred_margin_v7; pw_hat <- pr$pred_win_v7
  }
  msd <- rep(arm$margin_sd, nrow(df))
  if (isTRUE(arm$use_weather_sd) && !is.null(arm$disp_par)) {
    wb <- ifelse(is.finite(df$wet_ball_index), df$wet_ball_index, 0)
    wd <- ifelse(is.finite(df$wind_disruption), df$wind_disruption, 0)
    msd <- pmax(15.0, arm$margin_sd * exp(arm$disp_par[1] * wb + arm$disp_par[2] * wd))
  }
  list(pm = pm_hat, pw = pw_hat, msd = msd)
}

V7_COLS <- c("ridge_resid", "ridge_fast_diff", "conv_luck_diff", "cont4_diff", "rook_diff", "exp_diff")
WX_COLS <- c("pm_x_wet", "pm_x_lograin", "pm_x_wind", "pm_x_wetgame")
TR_COLS <- c("rest_diff", "short_break_diff", "long_break_diff", "flight_km_diff",
             "interstate_diff", "wa_trip_diff", "short_interstate_diff", "off_interstate_short_diff")

arm_specs <- list(
  Base_TORP           = list(cols = character(0),               wx_sd = FALSE),
  Base_Travel         = list(cols = TR_COLS,                    wx_sd = FALSE),
  Base_Weather        = list(cols = WX_COLS,                    wx_sd = TRUE),
  Base_Both           = list(cols = c(WX_COLS, TR_COLS),        wx_sd = TRUE),
  v7_Strict           = list(cols = V7_COLS,                    wx_sd = FALSE),
  v7_Travel           = list(cols = c(V7_COLS, TR_COLS),        wx_sd = FALSE),
  v7_Weather          = list(cols = c(V7_COLS, WX_COLS),        wx_sd = TRUE),
  v7_Both             = list(cols = c(V7_COLS, WX_COLS, TR_COLS), wx_sd = TRUE)
)

tr_23 <- copy(ev[season <= 2023L])
te_24 <- copy(ev[season >= 2024L])
te_24_bin <- te_24[y %in% c(0, 1)]

fitted_arms <- list()
cat("--- TUNE <= 2023 (2022-2023, n=", nrow(tr_23), ") 2-FOLD SEASON-CV SUMMARY ---\n", sep = "")
tune_tbl <- rbindlist(lapply(names(arm_specs), function(nm) {
  sp <- arm_specs[[nm]]
  fit <- fit_strict_arm(tr_23, sp$cols, use_weather_sd = sp$wx_sd)
  fitted_arms[[nm]] <<- fit
  data.table(arm = nm, lam = fit$best_lam, ws = fit$best_wp_slope, ls = fit$best_lscale,
             msd = round(fit$margin_sd, 2), tune_mae = round(fit$cv_mae, 3), tune_ll = round(fit$cv_ll, 5))
}))
print(tune_tbl)

# Full 2024-2026 AFLM Holdout (n = 650)
cat("\n--- FULL AFLM UNTOUCHED HOLDOUT 2024-2026 (n=", nrow(te_24), ") ---\n", sep = "")
base_pr_all <- predict_strict_arm(fitted_arms[["Base_TORP"]], te_24_bin)
v7_pr_all   <- predict_strict_arm(fitted_arms[["v7_Strict"]], te_24_bin)
ll_base_all <- ll_bin(te_24_bin$y, base_pr_all$pw)
ll_v7_all   <- ll_bin(te_24_bin$y, v7_pr_all$pw)

full_ho_tbl <- rbindlist(lapply(names(fitted_arms), function(nm) {
  pr <- predict_strict_arm(fitted_arms[[nm]], te_24)
  prb <- predict_strict_arm(fitted_arms[[nm]], te_24_bin)
  ll_m <- ll_bin(te_24_bin$y, prb$pw)
  b_vs_base <- paired_boot_diff(ll_m - ll_base_all)
  b_vs_v7   <- paired_boot_diff(ll_m - ll_v7_all)
  data.table(
    arm = nm, n = nrow(te_24),
    mae = round(mean(abs(te_24$actual_margin - pr$pm)), 3),
    rmse = round(sqrt(mean((te_24$actual_margin - pr$pm)^2)), 3),
    ll = round(mean(ll_m), 5),
    dll_vs_base = round(b_vs_base$mean, 5), p_vs_base = round(b_vs_base$p_boot, 4),
    dll_vs_v7   = round(b_vs_v7$mean, 5),   p_vs_v7   = round(b_vs_v7$p_boot, 4)
  )
}))
print(full_ho_tbl)

# Betfair Untouched Holdout 2024-2026 (Frozen Tune <= 2023)
mo_te <- copy(j_mo[season >= 2024L])
hc_te <- copy(j_hc[season >= 2024L])

bf_rows <- list()
for (nm in names(fitted_arms)) {
  pr_mo <- predict_strict_arm(fitted_arms[[nm]], mo_te)
  pr_hc <- predict_strict_arm(fitted_arms[[nm]], hc_te)
  p_hc_mod <- 1.0 - stats::pnorm((-hc_te$line_home - pr_hc$pm) / pr_hc$msd)

  bf_rows[[length(bf_rows) + 1L]] <- cbind(data.table(mode = "Frozen_le2023", market = "MO_Open",  arm = nm),
    eval_betfair_market(mo_te$y, pr_mo$pw, mo_te$mo_open_p_h,  mo_te$mo_open_o_h,  mo_te$mo_open_o_a))
  bf_rows[[length(bf_rows) + 1L]] <- cbind(data.table(mode = "Frozen_le2023", market = "MO_Close", arm = nm),
    eval_betfair_market(mo_te$y, pr_mo$pw, mo_te$mo_close_p_h, mo_te$mo_close_o_h, mo_te$mo_close_o_a))
  bf_rows[[length(bf_rows) + 1L]] <- cbind(data.table(mode = "Frozen_le2023", market = "HC_Open",  arm = nm),
    eval_betfair_market(hc_te$y_hc, p_hc_mod, hc_te$hc_open_p_h,  hc_te$hc_open_o_h,  hc_te$hc_open_o_a))
  bf_rows[[length(bf_rows) + 1L]] <- cbind(data.table(mode = "Frozen_le2023", market = "HC_Close", arm = nm),
    eval_betfair_market(hc_te$y_hc, p_hc_mod, hc_te$hc_close_p_h, hc_te$hc_close_o_h, hc_te$hc_close_o_a))
}

# Also expanding season-by-season walk-forward (fit strictly on < s for s in 2024:2026)
for (nm in c("Base_TORP", "v7_Strict", "v7_Travel", "v7_Weather", "v7_Both")) {
  sp <- arm_specs[[nm]]
  mo_pw_exp <- rep(NA_real_, nrow(mo_te))
  hc_p_exp  <- rep(NA_real_, nrow(hc_te))
  for (s in 2024:2026) {
    fit_s <- fit_strict_arm(ev[season < s], sp$cols, use_weather_sd = sp$wx_sd)
    im <- which(mo_te$season == s)
    if (length(im) > 0L) mo_pw_exp[im] <- predict_strict_arm(fit_s, mo_te[im])$pw
    ih <- which(hc_te$season == s)
    if (length(ih) > 0L) {
      ph <- predict_strict_arm(fit_s, hc_te[ih])
      hc_p_exp[ih] <- 1.0 - stats::pnorm((-hc_te$line_home[ih] - ph$pm) / ph$msd)
    }
  }
  bf_rows[[length(bf_rows) + 1L]] <- cbind(data.table(mode = "Expanding_WF", market = "MO_Open",  arm = nm),
    eval_betfair_market(mo_te$y, mo_pw_exp, mo_te$mo_open_p_h,  mo_te$mo_open_o_h,  mo_te$mo_open_o_a))
  bf_rows[[length(bf_rows) + 1L]] <- cbind(data.table(mode = "Expanding_WF", market = "MO_Close", arm = nm),
    eval_betfair_market(mo_te$y, mo_pw_exp, mo_te$mo_close_p_h, mo_te$mo_close_o_h, mo_te$mo_close_o_a))
  bf_rows[[length(bf_rows) + 1L]] <- cbind(data.table(mode = "Expanding_WF", market = "HC_Open",  arm = nm),
    eval_betfair_market(hc_te$y_hc, hc_p_exp, hc_te$hc_open_p_h,  hc_te$hc_open_o_h,  hc_te$hc_open_o_a))
  bf_rows[[length(bf_rows) + 1L]] <- cbind(data.table(mode = "Expanding_WF", market = "HC_Close", arm = nm),
    eval_betfair_market(hc_te$y_hc, hc_p_exp, hc_te$hc_close_p_h, hc_te$hc_close_o_h, hc_te$hc_close_o_a))
}

bf_res <- rbindlist(bf_rows)
bf_fmt <- copy(bf_res)
for (cc in c("model_ll", "market_ll", "delta_ll", "ci_lo", "ci_hi", "a_star_ll")) bf_fmt[, (cc) := round(get(cc), 5)]
for (cc in c("p_boot", "p_ttest", "a_star")) bf_fmt[, (cc) := round(get(cc), 4)]
for (cc in c("roi_cap8_0pp", "roi_cap8_3pp", "roi_cap8_5pp")) bf_fmt[, (cc) := round(get(cc), 2)]

for (md_nm in c("Frozen_le2023", "Expanding_WF")) {
  for (mk in c("MO_Open", "MO_Close", "HC_Open", "HC_Close")) {
    cat(sprintf("\n--- UNTOUCHED 2024-2026 HOLDOUT [%s] : %s ---\n", md_nm, mk))
    print(bf_fmt[mode == md_nm & market == mk,
                 .(arm, n, model_ll, market_ll, delta_ll, ci_lo, ci_hi, p_boot, a_star,
                   bets_3pp, roi_cap8_3pp, bets_5pp, roi_cap8_5pp)])
  }
}

# ---- 7. PART B: AFL TOTAL POINTS & O/U BAKE-OFF (TUNE <= 2023 -> HOLDOUT 2024-2026) ----
cat("\n================================================================================\n")
cat("  PART B: AFL TOTAL POINTS & O/U (155.5 / 165.5 / 175.5) BAKE-OFF\n")
cat("  Strictly Causal Baseline (2021-2023 Tune) -> Untouched Holdout 2024-2026\n")
cat("================================================================================\n")

# Build strictly causal total-points features across ALL 2021-2026 AFLM matches
tp_dt <- copy(m_hist[season >= 2021L & season <= 2026L & is.finite(total_pts)])
tp_dt <- merge(tp_dt, wd_sw[, .(match_id, eff_roof, rain_mm, log_rain, wind_kmh, wind_ex15,
                                temp_avg, humidity_avg, wet_game, heavy_wet, high_wind,
                                wet_ball_index, wind_disruption, heat_stress_c, carry_index)],
               by = "match_id", all.x = TRUE)
tp_dt <- merge(tp_dt, travel_dt[, .(match_id, sum_short_break, sum_flight_km, sum_rest,
                                    rest_diff, short_break_diff, flight_km_diff,
                                    h_interstate, a_interstate)],
               by = "match_id", all.x = TRUE)
setorder(tp_dt, match_date, match_id)

# Strictly causal EWMA team scoring (for/against) and venue total points (lagged strictly < match_date)
tp_dt[, `:=`(
  lg_ewma_tot = NA_real_,
  ven_ewma_tot = NA_real_,
  h_pf_ewma = NA_real_, h_pa_ewma = NA_real_,
  a_pf_ewma = NA_real_, a_pa_ewma = NA_real_
)]

# Date-batched causal EWMA (reads strictly < date, updates strictly after date)
lg_s <- 165.0 * 20; lg_w <- 20.0
ven_s <- list(); ven_w <- list()
tm_pf_s <- list(); tm_pa_s <- list(); tm_w <- list()
hl_lg <- 120.0; dec_lg <- exp(-log(2) / hl_lg)
hl_vn <- 25.0;  dec_vn <- exp(-log(2) / hl_vn)
hl_tm <- 12.0;  dec_tm <- exp(-log(2) / hl_tm)

dates_u <- sort(unique(tp_dt$match_date))
for (d in dates_u) {
  idx <- which(tp_dt$match_date == d)
  lg_mu <- lg_s / lg_w
  for (i in idx) {
    v <- tp_dt$venue_name[i]; ht <- tp_dt$home_k[i]; at <- tp_dt$away_k[i]
    vs <- if (!is.null(ven_s[[v]])) ven_s[[v]] else 0.0
    vw <- if (!is.null(ven_w[[v]])) ven_w[[v]] else 0.0
    tp_dt$lg_ewma_tot[i]  <- lg_mu
    tp_dt$ven_ewma_tot[i] <- (vs + 8.0 * lg_mu) / (vw + 8.0)

    half_mu <- 0.5 * lg_mu
    hpfs <- if (!is.null(tm_pf_s[[ht]])) tm_pf_s[[ht]] else 0.0
    hpas <- if (!is.null(tm_pa_s[[ht]])) tm_pa_s[[ht]] else 0.0
    hw   <- if (!is.null(tm_w[[ht]]))    tm_w[[ht]]    else 0.0
    apfs <- if (!is.null(tm_pf_s[[at]])) tm_pf_s[[at]] else 0.0
    apas <- if (!is.null(tm_pa_s[[at]])) tm_pa_s[[at]] else 0.0
    aw   <- if (!is.null(tm_w[[at]]))    tm_w[[at]]    else 0.0

    tp_dt$h_pf_ewma[i] <- (hpfs + 6.0 * half_mu) / (hw + 6.0)
    tp_dt$h_pa_ewma[i] <- (hpas + 6.0 * half_mu) / (hw + 6.0)
    tp_dt$a_pf_ewma[i] <- (apfs + 6.0 * half_mu) / (aw + 6.0)
    tp_dt$a_pa_ewma[i] <- (apas + 6.0 * half_mu) / (aw + 6.0)
  }
  for (i in idx) {
    v <- tp_dt$venue_name[i]; ht <- tp_dt$home_k[i]; at <- tp_dt$away_k[i]
    tot <- tp_dt$total_pts[i]; hs <- tp_dt$home_score[i]; as_ <- tp_dt$away_score[i]
    lg_s <- lg_s * dec_lg + tot; lg_w <- lg_w * dec_lg + 1.0
    ven_s[[v]] <- (if (!is.null(ven_s[[v]])) ven_s[[v]] else 0.0) * dec_vn + tot
    ven_w[[v]] <- (if (!is.null(ven_w[[v]])) ven_w[[v]] else 0.0) * dec_vn + 1.0
    tm_pf_s[[ht]] <- (if (!is.null(tm_pf_s[[ht]])) tm_pf_s[[ht]] else 0.0) * dec_tm + hs
    tm_pa_s[[ht]] <- (if (!is.null(tm_pa_s[[ht]])) tm_pa_s[[ht]] else 0.0) * dec_tm + as_
    tm_w[[ht]]    <- (if (!is.null(tm_w[[ht]]))    tm_w[[ht]]    else 0.0) * dec_tm + 1.0
    tm_pf_s[[at]] <- (if (!is.null(tm_pf_s[[at]])) tm_pf_s[[at]] else 0.0) * dec_tm + as_
    tm_pa_s[[at]] <- (if (!is.null(tm_pa_s[[at]])) tm_pa_s[[at]] else 0.0) * dec_tm + hs
    tm_w[[at]]    <- (if (!is.null(tm_w[[at]]))    tm_w[[at]]    else 0.0) * dec_tm + 1.0
  }
}

tp_dt[, `:=`(
  team_pace_tot = 0.5 * (h_pf_ewma + a_pa_ewma) + 0.5 * (a_pf_ewma + h_pa_ewma),
  ven_delta     = ven_ewma_tot - lg_ewma_tot,
  team_delta    = (0.5 * (h_pf_ewma + a_pa_ewma) + 0.5 * (a_pf_ewma + h_pa_ewma)) - lg_ewma_tot,
  sum_interstate = h_interstate + a_interstate
)]

# Join abs(pm) from ev when available (mismatch can affect totals slightly)
tp_dt <- merge(tp_dt, ev[, .(match_id, abs_pm = abs(pm))], by = "match_id", all.x = TRUE)
tp_dt[!is.finite(abs_pm), abs_pm := 18.0]

# Use 2022-2023 as Tune (2021 warms up EWMA) -> 2024-2026 as Untouched Holdout!
tp_tr <- tp_dt[season >= 2022L & season <= 2023L & is.finite(wind_kmh)]
tp_te <- tp_dt[season >= 2024L & season <= 2026L & is.finite(wind_kmh)]

cat(sprintf("Total Points Frame: Tune 2022-2023 n=%d | Untouched Holdout 2024-2026 n=%d\n",
            nrow(tp_tr), nrow(tp_te)))
cat("Raw Total Points by Weather Regime (Untouched Holdout 2024-2026):\n")
print(tp_te[, .(
  n = .N,
  mean_tot = round(mean(total_pts), 2),
  sd_tot   = round(sd(total_pts), 2),
  pct_o165 = round(100 * mean(total_pts > 165.5), 1)
), by = .(regime = fifelse(eff_roof == 1, "Indoor (Roof Closed)",
                   fifelse(rain_mm >= 3.0, "Heavy Rain (>=3mm)",
                   fifelse(rain_mm >= 1.0, "Light/Mod Rain (1-3mm)",
                   fifelse(wind_kmh >= 22.0, "Dry High Wind (>=22kmh)", "Dry Calm (<22kmh)")))))])

fit_tp_ridge <- function(tr, feat_cols, lam_grid = c(10, 30, 80, 200, 500)) {
  seasons_tr <- sort(unique(tr$season))
  y <- tr$total_pts - tr$lg_ewma_tot
  best_lam <- lam_grid[1]; best_rmse <- Inf; best_oof <- rep(0, nrow(tr))

  fit_one <- function(df_tr, y_tr, lam) {
    X <- as.matrix(df_tr[, ..feat_cols]); storage.mode(X) <- "double"
    mu <- apply(X, 2, function(z) mean(z, na.rm = TRUE))
    sdv <- apply(X, 2, function(z) stats::sd(z, na.rm = TRUE))
    mu[!is.finite(mu)] <- 0; sdv[!is.finite(sdv) | sdv < 1e-6] <- 1
    for (j in seq_len(ncol(X))) X[, j] <- (ifelse(is.finite(X[, j]), X[, j], mu[j]) - mu[j]) / sdv[j]
    Xc <- cbind(1.0, X)
    pen <- diag(c(0.0, rep(lam, ncol(X))))
    b <- as.numeric(solve(crossprod(Xc) + pen, crossprod(Xc, y_tr)))
    list(b0 = b[1], b = stats::setNames(b[-1], feat_cols), mu = mu, sd = sdv)
  }
  pred_one <- function(mod, df_te) {
    X <- as.matrix(df_te[, ..feat_cols]); storage.mode(X) <- "double"
    for (j in seq_len(ncol(X))) X[, j] <- (ifelse(is.finite(X[, j]), X[, j], mod$mu[j]) - mod$mu[j]) / mod$sd[j]
    df_te$lg_ewma_tot + mod$b0 + as.numeric(X %*% mod$b)
  }

  for (lam in lam_grid) {
    oof <- rep(NA_real_, nrow(tr))
    for (s in seasons_tr) {
      i_tr <- which(tr$season != s); i_va <- which(tr$season == s)
      m <- fit_one(tr[i_tr], y[i_tr], lam)
      oof[i_va] <- pred_one(m, tr[i_va])
    }
    rmse <- sqrt(mean((tr$total_pts - oof)^2))
    if (rmse < best_rmse) { best_rmse <- rmse; best_lam <- lam; best_oof <- oof }
  }
  mod_full <- fit_one(tr, y, best_lam)
  sigma_cv <- sqrt(mean((tr$total_pts - best_oof)^2))
  list(mod = mod_full, sigma = sigma_cv, lam = best_lam, cv_rmse = best_rmse, pred_fn = pred_one)
}

TP_BASE_COLS <- c("ven_delta", "team_delta", "eff_roof", "abs_pm")
TP_TR_COLS   <- c("sum_short_break", "sum_flight_km", "sum_rest", "sum_interstate")
TP_WX_COLS   <- c("log_rain", "wet_game", "heavy_wet", "wind_kmh", "wind_ex15",
                  "wet_ball_index", "wind_disruption", "temp_avg")

tp_arms <- list(
  Total_Base    = TP_BASE_COLS,
  Total_Travel  = c(TP_BASE_COLS, TP_TR_COLS),
  Total_Weather = c(TP_BASE_COLS, TP_WX_COLS),
  Total_Both    = c(TP_BASE_COLS, TP_TR_COLS, TP_WX_COLS)
)

tp_fits <- lapply(tp_arms, function(cols) fit_tp_ridge(tp_tr, cols))
cat("\nTotal_Weather Standardized Betas (Fitted STRICTLY on Tune 2022-2023):\n")
print(round(tp_fits[["Total_Weather"]]$mod$b, 3))

# Evaluate ONE-SHOT on Untouched Holdout 2024-2026
pred_base_tp <- tp_fits[["Total_Base"]]$pred_fn(tp_fits[["Total_Base"]]$mod, tp_te)
sd_base_tp   <- tp_fits[["Total_Base"]]$sigma
nll_base_tp  <- log(sd_base_tp) + 0.5 * ((tp_te$total_pts - pred_base_tp) / sd_base_tp)^2
lines_ou <- c(155.5, 165.5, 175.5)

ou_ll_vec <- function(y_tot, mu_hat, sd_hat) {
  # Match-level average O/U binary LL across 3 standard lines (155.5, 165.5, 175.5)
  mat <- sapply(lines_ou, function(L) {
    yo <- as.numeric(y_tot > L)
    po <- 1.0 - stats::pnorm((L - mu_hat) / sd_hat)
    ll_bin(yo, po)
  })
  rowMeans(mat)
}
ou_base_m <- ou_ll_vec(tp_te$total_pts, pred_base_tp, sd_base_tp)

tp_ho_tbl <- rbindlist(lapply(names(tp_arms), function(nm) {
  f <- tp_fits[[nm]]
  mu_hat <- f$pred_fn(f$mod, tp_te)
  sd_hat <- f$sigma
  nll_m  <- log(sd_hat) + 0.5 * ((tp_te$total_pts - mu_hat) / sd_hat)^2
  ou_m   <- ou_ll_vec(tp_te$total_pts, mu_hat, sd_hat)
  bnll   <- paired_boot_diff(nll_m - nll_base_tp)
  bou    <- paired_boot_diff(ou_m - ou_base_m)

  # Optimal blend a* on pooled O/U 155.5/165.5/175.5 vs Total_Base
  y_pool <- unlist(lapply(lines_ou, function(L) as.numeric(tp_te$total_pts > L)))
  p_mod_pool <- unlist(lapply(lines_ou, function(L) 1.0 - stats::pnorm((L - mu_hat) / sd_hat)))
  p_bas_pool <- unlist(lapply(lines_ou, function(L) 1.0 - stats::pnorm((L - pred_base_tp) / sd_base_tp)))
  a_st <- stats::optimize(function(a) mean(ll_bin(y_pool, a * p_mod_pool + (1 - a) * p_bas_pool)), c(0, 1))$minimum

  data.table(
    arm          = nm,
    n            = nrow(tp_te),
    lam          = f$lam,
    mae          = round(mean(abs(tp_te$total_pts - mu_hat)), 3),
    rmse         = round(sqrt(mean((tp_te$total_pts - mu_hat)^2)), 3),
    gauss_nll    = round(mean(nll_m), 5),
    dnll_vs_base = round(bnll$mean, 5),
    p_nll        = round(bnll$p_boot, 4),
    ou_pool_ll   = round(mean(ou_m), 5),
    dou_vs_base  = round(bou$mean, 5),
    ou_ci_lo     = round(bou$ci_lo, 5),
    ou_ci_hi     = round(bou$ci_hi, 5),
    p_ou         = round(bou$p_boot, 4),
    a_star_vs_base = round(a_st, 4)
  )
}))
cat("\n--- TOTAL POINTS UNTOUCHED 2024-2026 HOLDOUT SUMMARY (n=", nrow(tp_te), ") ---\n", sep = "")
print(tp_ho_tbl)

# Save reproducible CSVs
fwrite(tune_tbl,    file.path(OUT_DIR, "afl_wx_tr_tune_le2023.csv"))
fwrite(full_ho_tbl, file.path(OUT_DIR, "afl_wx_tr_holdout_full_2024_2026.csv"))
fwrite(bf_fmt,      file.path(OUT_DIR, "afl_wx_tr_holdout_betfair_2024_2026.csv"))
fwrite(tp_ho_tbl,   file.path(OUT_DIR, "afl_total_pts_wx_tr_holdout_2024_2026.csv"))
cat("\nSaved all CSVs to ", OUT_DIR, "\n", sep = "")
