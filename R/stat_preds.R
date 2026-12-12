# Per-game player stat forecasting helpers
# ========================================
# Forecasts expected per-game box-score counts for named players from Bayesian
# stat ratings (per-80-minute rates) multiplied by conditional time on ground
# (`cond_tog_rating`), with explicit named-sub override (`SUB -> 0.33`).
#
# Also provides strictly causal, OOS-validated matchup & exposure upgrades:
#   - Two-part conditional TOG% model (`fit_expected_tog_model()` /
#     `predict_expected_tog()`): early-exit logistic + normal-game linear model
#     using cond_tog_rating, recent TOG (last 1/3/5), named lineup slot,
#     experience band, short rest, and return-from-layoff.
#   - Empirical-Bayes shrunk Poisson offset stat projection model
#     (`fit_stat_projection_model()`): blends position-specific and pooled
#     multiplicative Poisson GLMs with offset = log(max(rate * exp_tog, 0.01))
#     using strictly pre-match causal features (opponent conceded ratio, home,
#     shrunk venue factor, match-context pred_margin & log_pred_score, named
#     lineup slot, history band, log_rate calibration, and shrunk recent form).
#
# Never uses unconditional `torp_ratings$pred_tog` (which multiplies by squad
# selection probability and severely under-predicts stats for players who are
# already named to play).

#' Core stats supported by the player stat-prediction pipeline
#' @keywords internal
STAT_PRED_CORE_STATS <- c(
  "disposals", "kicks", "handballs", "marks", "tackles", "goals", "behinds",
  "hitouts", "frees_for", "frees_against", "clangers", "turnovers",
  "clearances", "inside50s"
)

#' Default expected time on ground (fraction of match) for a named substitute
#' @keywords internal
STAT_PRED_SUB_TOG <- 0.33

#' Default empirical-Bayes shrinkage denominator for position-vs-pooled stat GLMs
#' @keywords internal
STAT_PRED_POS_SHRINK_K <- 3000

#' Default prior pseudo-team-games for causal venue factor shrinkage
#' @keywords internal
STAT_PRED_VENUE_PRIOR_N <- 40


# Internal helper: standardize rating column lookup (supports `<stat>_rating` or `sr_<stat>_rating`)
.resolve_torp_rating_col <- function(stat, cols) {
  cands <- c(paste0(stat, "_rating"), paste0("sr_", stat, "_rating"))
  hit <- intersect(cands, cols)
  if (length(hit) > 0L) hit[1L] else NA_character_
}

# Internal helper: resolve conditional TOG column
.resolve_torp_cond_tog_col <- function(cols) {
  cands <- c("cond_tog_rating", "sr_cond_tog_rating", "cond_tog_skill")
  hit <- intersect(cands, cols)
  if (length(hit) > 0L) hit[1L] else NA_character_
}

# Internal helper: strip heavy training data/environment from glm/lm objects before storing
.trim_stat_fit <- function(fit) {
  fit$y <- NULL
  fit$model <- NULL
  fit$residuals <- NULL
  fit$fitted.values <- NULL
  fit$effects <- NULL
  fit$linear.predictors <- NULL
  fit$weights <- NULL
  fit$prior.weights <- NULL
  fit$data <- NULL
  attr(fit$terms, ".Environment") <- asNamespace("stats")
  fit
}

# Internal helper: extract safe numeric column with default fill
.safe_num_col <- function(dt, col, default = 0) {
  if (!col %in% names(dt)) return(rep(default, nrow(dt)))
  v <- as.numeric(dt[[col]])
  v[!is.finite(v)] <- default
  v
}

# Internal helper: normalize named lineup slot & position group columns
.prepare_tog_covariates <- function(dt, tog_col, default_tog = 0.80) {
  out <- data.table::data.table(
    r = as.numeric(dt[[tog_col]])
  )
  out[!is.finite(r), r := default_tog]
  out[, r := pmin(pmax(r, 0), 1)]

  gb <- if ("games_before" %in% names(dt)) as.integer(dt$games_before) else rep(5L, nrow(dt))
  gb[!is.finite(gb)] <- 5L

  l1 <- if ("tog_l1" %in% names(dt)) as.numeric(dt$tog_l1) else if ("tog_last1" %in% names(dt)) as.numeric(dt$tog_last1) else out$r
  l1[gb == 0L | !is.finite(l1)] <- out$r[gb == 0L | !is.finite(l1)]

  l3 <- if ("tog_l3" %in% names(dt)) as.numeric(dt$tog_l3) else if ("tog_last3_mean" %in% names(dt)) as.numeric(dt$tog_last3_mean) else out$r
  l3[gb == 0L | !is.finite(l3)] <- out$r[gb == 0L | !is.finite(l3)]

  l5 <- if ("tog_l5" %in% names(dt)) {
    as.numeric(dt$tog_l5)
  } else if ("tog_last5_mean" %in% names(dt)) {
    as.numeric(dt$tog_last5_mean)
  } else if ("tog_last5" %in% names(dt)) {
    ifelse(gb > 0L, as.numeric(dt$tog_last5) / pmin(gb, 5L), out$r)
  } else {
    l3
  }
  l5[gb == 0L | !is.finite(l5)] <- out$r[gb == 0L | !is.finite(l5)]

  slot_raw <- if ("named_pos_group" %in% names(dt)) {
    as.character(dt$named_pos_group)
  } else if ("lineup_position" %in% names(dt)) {
    lp <- as.character(dt$lineup_position)
    data.table::fcase(
      lp %in% "SUB", "SUB",
      lp %in% "INT", "BENCH",
      lp %in% "EMERG", "EMERG",
      default = if (exists(".map_position_group", mode = "function")) .map_position_group(lp) else "BENCH"
    )
  } else if ("pos_group" %in% names(dt)) {
    as.character(dt$pos_group)
  } else if ("sr_pos_group" %in% names(dt)) {
    as.character(dt$sr_pos_group)
  } else {
    rep("BENCH", nrow(dt))
  }
  slot_raw[is.na(slot_raw) | !nzchar(slot_raw)] <- "BENCH"

  hb <- if ("hist_band" %in% names(dt)) {
    as.character(dt$hist_band)
  } else {
    data.table::fcase(gb == 0L, "0", gb <= 4L, "1-4", default = "5+")
  }
  hb[is.na(hb) | !nzchar(hb)] <- "5+"

  sr <- if ("short_rest" %in% names(dt)) {
    as.numeric(.safe_num_col(dt, "short_rest", 0) > 0)
  } else if ("team_days_rest" %in% names(dt)) {
    as.numeric(is.finite(as.numeric(dt$team_days_rest)) & as.numeric(dt$team_days_rest) <= 5)
  } else {
    rep(0, nrow(dt))
  }

  pr <- if ("player_return" %in% names(dt)) {
    as.numeric(.safe_num_col(dt, "player_return", 0) > 0)
  } else if ("days_since_last" %in% names(dt)) {
    as.numeric(is.finite(as.numeric(dt$days_since_last)) & as.numeric(dt$days_since_last) >= 21)
  } else {
    rep(0, nrow(dt))
  }

  out[, `:=`(
    tog_l1 = pmin(pmax(l1, 0), 1),
    tog_l3 = pmin(pmax(l3, 0), 1),
    tog_l5 = pmin(pmax(l5, 0), 1),
    slot = slot_raw,
    hist_band = hb,
    short_rest = sr,
    player_return = pr
  )]
  out
}


#' Compute strictly causal pre-match matchup and venue features for AFL stat forecasting
#'
#' Builds strictly pre-match (\code{< match_date}) opponent-conceded ratios,
#' empirical-Bayes shrunk venue factors, recent player TOG/form history, rest
#' indicators, and optional walk-forward match-context anchors from historical
#' player-game rows. Zero future or same-match information enters any feature.
#'
#' @param player_games Data.frame / data.table of historical player-games with
#'   \code{match_id}, \code{match_date}, \code{player_id}, \code{team},
#'   \code{opp}, \code{tog} (or \code{time_on_ground_percentage}), and target
#'   stat columns. Optional: \code{venue_name}, \code{home}, \code{epr_diff},
#'   \code{team_epr}, \code{opp_epr}, \code{team_xrapm}, \code{opp_xrapm},
#'   \code{interstate}.
#' @param stats Character vector of target stats. Defaults to
#'   \code{STAT_PRED_CORE_STATS} intersected with columns present in
#'   \code{player_games}.
#' @param opp_window Integer rolling window of prior team matches for opponent
#'   conceded ratios (default \code{10L}).
#' @param venue_prior_n Numeric empirical-Bayes prior pseudo-team-games for
#'   shrinking venue stat ratios toward 1.0 (default \code{40}).
#'
#' @return A \code{data.table} copy of \code{player_games} augmented with
#'   strictly causal \code{log_opp_<stat>}, \code{log_venue_<stat>},
#'   \code{tog_l1}, \code{tog_l3}, \code{tog_l5}, \code{games_before},
#'   \code{hist_band}, \code{short_rest}, \code{player_return}, and
#'   \code{<stat>_last5}.
#' @export
compute_causal_stat_matchup_features <- function(player_games,
                                                 stats = STAT_PRED_CORE_STATS,
                                                 opp_window = 10L,
                                                 venue_prior_n = STAT_PRED_VENUE_PRIOR_N) {
  dt <- data.table::copy(data.table::as.data.table(player_games))
  req <- c("match_id", "match_date", "player_id", "team", "opp")
  miss <- setdiff(req, names(dt))
  if (length(miss) > 0L) {
    cli::cli_abort("{.arg player_games} missing required columns: {paste(miss, collapse = ', ')}.")
  }
  dt[, match_date := as.Date(substr(as.character(match_date), 1, 10))]
  if (!"tog" %in% names(dt)) {
    if ("time_on_ground_percentage" %in% names(dt)) {
      dt[, tog := as.numeric(time_on_ground_percentage) / 100]
    } else {
      cli::cli_abort("{.arg player_games} must contain {.field tog} or {.field time_on_ground_percentage}.")
    }
  }
  stats_use <- intersect(stats, names(dt))
  if (length(stats_use) == 0L) {
    cli::cli_abort("None of {.arg stats} were found in {.arg player_games}.")
  }

  data.table::setorder(dt, player_id, match_date, match_id)
  roll_prev_sum <- function(x, k) {
    data.table::shift(data.table::frollsum(x, k, align = "right", na.rm = TRUE, partial = TRUE), 1L)
  }

  if (!"games_before" %in% names(dt)) {
    dt[, games_before := seq_len(.N) - 1L, by = player_id]
  }
  if (!"days_since_last" %in% names(dt)) {
    dt[, days_since_last := as.numeric(match_date - data.table::shift(match_date)), by = player_id]
  }
  dt[, player_return := as.integer(!is.na(days_since_last) & days_since_last >= 21)]
  dt[, hist_band := data.table::fcase(games_before == 0L, "0", games_before <= 4L, "1-4", default = "5+")]

  if (!"tog_l1" %in% names(dt)) {
    dt[, tog_l1 := data.table::shift(tog, 1L), by = player_id]
  }
  if (!"tog_l3" %in% names(dt)) {
    dt[, tog_l3 := roll_prev_sum(tog, 3L) / pmin(games_before, 3L), by = player_id]
    dt[games_before == 0L, tog_l3 := NA_real_]
  }
  if (!"tog_l5" %in% names(dt)) {
    dt[, tog_l5 := roll_prev_sum(tog, 5L) / pmin(games_before, 5L), by = player_id]
    dt[games_before == 0L, tog_l5 := NA_real_]
  }
  t5_sum <- dt[, roll_prev_sum(tog, 5L), by = player_id]$V1
  for (s in stats_use) {
    l5_col <- paste0(s, "_last5")
    if (!l5_col %in% names(dt)) {
      s5_sum <- dt[, roll_prev_sum(as.numeric(get(s)), 5L), by = player_id]$V1
      dt[, (l5_col) := ifelse(is.finite(t5_sum) & t5_sum > 0, s5_sum / t5_sum, NA_real_)]
    }
  }

  # Team rest days
  if (!"team_days_rest" %in% names(dt)) {
    td <- unique(dt[, .(match_id, team, match_date)])
    data.table::setorder(td, team, match_date, match_id)
    td[, team_days_rest := as.numeric(match_date - data.table::shift(match_date)), by = team]
    dt <- merge(dt, td[, .(match_id, team, team_days_rest)], by = c("match_id", "team"), all.x = TRUE, sort = FALSE)
  }
  dt[, short_rest := as.integer(!is.na(team_days_rest) & team_days_rest <= 5)]

  # Team-match aggregates strictly < match_date for opponent-conceded and venue factors
  tm <- dt[, c(list(
    match_date = match_date[1],
    venue_name = if ("venue_name" %in% names(dt)) venue_name[1] else NA_character_
  ), lapply(.SD, function(x) sum(as.numeric(x), na.rm = TRUE))),
  by = .(match_id, team, opp), .SDcols = stats_use]

  data.table::setorder(tm, match_date, match_id, team)
  lg_d <- tm[, c(list(n_tm = .N), lapply(.SD, sum)), by = match_date, .SDcols = stats_use][order(match_date)]
  lg_d[, cum_n := data.table::shift(cumsum(n_tm), 1L, fill = 0L)]
  for (s in stats_use) {
    lg_d[, (paste0("lg_", s)) := data.table::fifelse(
      cum_n > 0L, data.table::shift(cumsum(get(s)), 1L, fill = 0) / cum_n, NA_real_
    )]
  }
  tm <- merge(tm, lg_d[, c("match_date", paste0("lg_", stats_use)), with = FALSE], by = "match_date", all.x = TRUE)

  # Opponent conceded rolling mean (strictly prior opp_window matches)
  conc <- tm[, c("match_id", "match_date", "opp", stats_use), with = FALSE]
  data.table::setorder(conc, opp, match_date, match_id)
  for (s in stats_use) {
    conc[, (paste0("conc_", s)) := data.table::shift(
      data.table::frollmean(get(s), opp_window, align = "right", partial = TRUE), 1L
    ), by = opp]
  }
  tm <- merge(tm, conc[, c("match_id", "opp", paste0("conc_", stats_use)), with = FALSE],
              by = c("match_id", "opp"), all.x = TRUE)

  # Causal shrunk venue factors
  has_venue <- "venue_name" %in% names(tm) && any(!is.na(tm$venue_name))
  if (has_venue) {
    vd <- tm[, c(list(vn = .N), lapply(.SD, sum)), by = .(venue_name, match_date), .SDcols = stats_use][order(venue_name, match_date)]
    vd[, v_cum_n := data.table::shift(cumsum(vn), 1L, fill = 0L), by = venue_name]
    for (s in stats_use) {
      vd[, (paste0("v_sum_", s)) := data.table::shift(cumsum(get(s)), 1L, fill = 0), by = venue_name]
    }
    tm <- merge(tm, vd[, c("venue_name", "match_date", "v_cum_n", paste0("v_sum_", stats_use)), with = FALSE],
                by = c("venue_name", "match_date"), all.x = TRUE)
  }

  for (s in stats_use) {
    lgs <- tm[[paste0("lg_", s)]]
    cs <- tm[[paste0("conc_", s)]]
    rat_opp <- data.table::fifelse(is.finite(lgs) & lgs > 0 & is.finite(cs) & cs > 0, cs / lgs, 1.0)
    tm[, (paste0("log_opp_", s)) := log(pmin(pmax(rat_opp, 0.5), 2.0))]

    if (has_venue) {
      vsum <- tm[[paste0("v_sum_", s)]]
      vn <- tm$v_cum_n
      rat_v <- data.table::fifelse(is.finite(lgs) & lgs > 0 & is.finite(vsum) & is.finite(vn),
                                   (vsum + venue_prior_n * lgs) / ((vn + venue_prior_n) * lgs), 1.0)
      tm[, (paste0("log_venue_", s)) := log(pmin(pmax(rat_v, 0.5), 2.0))]
    } else {
      tm[, (paste0("log_venue_", s)) := 0]
    }
  }

  add_cols <- c(paste0("log_opp_", stats_use), paste0("log_venue_", stats_use))
  drop_existing <- intersect(add_cols, names(dt))
  if (length(drop_existing) > 0L) dt[, (drop_existing) := NULL]
  dt <- merge(dt, tm[, c("match_id", "team", add_cols), with = FALSE],
              by = c("match_id", "team"), all.x = TRUE, sort = FALSE)
  data.table::setorder(dt, match_date, match_id, player_id)
  dt[]
}


#' Fit a strictly causal two-part AFL expected time-on-ground (TOG%) model
#'
#' Models conditional time on ground (given the player plays) as a two-part
#' mixture:
#' \enumerate{
#'   \item \strong{Early-exit probability} (\code{tog < exit_threshold}, e.g.
#'     injury, concussion, or tactical sub-off): binomial logistic regression on
#'     named lineup slot, experience band, and return-from-layoff.
#'   \item \strong{Normal-game TOG%}: linear model on \code{cond_tog_rating},
#'     recent TOG (last 1/3/5 games), named lineup slot, experience band, short
#'     rest, and return-from-layoff.
#'   \item \strong{Named substitute}: empirical mean TOG for named \code{SUB}
#'     appearances in the training window (fallback \code{STAT_PRED_SUB_TOG}).
#' }
#'
#' @param player_games Data.frame / data.table of historical played player-games
#'   containing \code{tog} (or \code{time_on_ground_percentage}),
#'   \code{cond_tog_rating} (or \code{sr_cond_tog_rating}), and optionally
#'   \code{match_date}, \code{named_pos_group} / \code{lineup_position},
#'   \code{tog_l1} / \code{tog_last1}, \code{tog_l3} / \code{tog_last3_mean},
#'   \code{tog_l5} / \code{tog_last5}, \code{games_before}, \code{short_rest},
#'   and \code{player_return}.
#' @param train_cutoff Optional Date (or \code{"YYYY-MM-DD"}). Strictly filters
#'   training rows to \code{match_date < train_cutoff}.
#' @param exit_threshold Numeric TOG cutoff defining early exits (default
#'   \code{0.50}).
#' @param default_tog Fallback conditional TOG when \code{cond_tog_rating} is
#'   missing (default \code{0.80}).
#'
#' @return An S3 object of class \code{torp_tog_model}.
#' @seealso \code{\link{predict_expected_tog}}, \code{\link{fit_stat_projection_model}}
#' @export
fit_expected_tog_model <- function(player_games,
                                   train_cutoff = NULL,
                                   exit_threshold = 0.50,
                                   default_tog = 0.80) {
  dt <- data.table::copy(data.table::as.data.table(player_games))
  if (!is.null(train_cutoff)) {
    if (!"match_date" %in% names(dt)) {
      cli::cli_abort("{.arg player_games} must contain {.field match_date} when {.arg train_cutoff} is set.")
    }
    dt[, .md := as.Date(substr(as.character(match_date), 1, 10))]
    dt <- dt[!is.na(.md) & .md < as.Date(train_cutoff)]
    dt[, .md := NULL]
  }
  if (!"tog" %in% names(dt)) {
    if ("time_on_ground_percentage" %in% names(dt)) {
      dt[, tog := as.numeric(time_on_ground_percentage) / 100]
    } else {
      cli::cli_abort("{.arg player_games} must contain {.field tog} or {.field time_on_ground_percentage}.")
    }
  }
  dt <- dt[is.finite(tog) & tog > 0 & tog <= 1]
  if (nrow(dt) < 30L) {
    cli::cli_abort("Need at least 30 valid played rows to fit {.fn fit_expected_tog_model}.")
  }
  tog_col <- .resolve_torp_cond_tog_col(names(dt))
  if (is.na(tog_col)) {
    cli::cli_abort("{.arg player_games} must contain {.field cond_tog_rating} (or {.field sr_cond_tog_rating}).")
  }

  covs <- .prepare_tog_covariates(dt, tog_col, default_tog = default_tog)
  covs[, tog := dt$tog]

  is_sub <- covs$slot == "SUB"
  sub_mean <- if (sum(is_sub) >= 10L) mean(covs$tog[is_sub]) else STAT_PRED_SUB_TOG

  tr_ns <- covs[!is_sub]
  if (nrow(tr_ns) < 20L) {
    cli::cli_abort("Need at least 20 non-sub played rows to fit {.fn fit_expected_tog_model}.")
  }
  tr_ns[, slot_f := factor(slot)]
  slot_levels <- levels(tr_ns$slot_f)
  slot_fallback <- if ("BENCH" %in% slot_levels) "BENCH" else slot_levels[which.max(tabulate(tr_ns$slot_f))]

  hb_levels <- unique(tr_ns$hist_band)
  use_hb <- length(hb_levels) >= 2L
  if (use_hb) tr_ns[, hb_f := factor(hist_band, levels = hb_levels)]

  tr_ns[, exit := as.integer(tog < exit_threshold)]
  use_slot <- length(slot_levels) >= 2L
  use_pr_ex <- stats::sd(tr_ns$player_return) > 1e-9

  ex_terms <- c(
    if (use_slot) "slot_f",
    if (use_hb) "hb_f",
    if (use_pr_ex) "player_return"
  )
  if (length(ex_terms) == 0L) ex_terms <- "1"

  tr_ok <- tr_ns[exit == 0L]
  has_exits <- sum(tr_ns$exit == 1L) >= 5L && nrow(tr_ok) >= 20L
  if (has_exits) {
    g_exit <- suppressWarnings(stats::glm(
      stats::as.formula(paste("exit ~", paste(ex_terms, collapse = " + "))),
      family = stats::binomial(), data = tr_ns
    ))
    mu_exit <- mean(tr_ns$tog[tr_ns$exit == 1L])
    ok_data <- tr_ok
  } else {
    g_exit <- NULL
    mu_exit <- 0.30
    ok_data <- tr_ns
  }

  ok_terms <- c("r")
  if (stats::sd(ok_data$tog_l1) > 1e-9 && stats::cor(ok_data$tog_l1, ok_data$r) < 0.9999) ok_terms <- c(ok_terms, "tog_l1")
  if (stats::sd(ok_data$tog_l3) > 1e-9 && stats::cor(ok_data$tog_l3, ok_data$r) < 0.9999) ok_terms <- c(ok_terms, "tog_l3")
  if (stats::sd(ok_data$tog_l5) > 1e-9 && stats::cor(ok_data$tog_l5, ok_data$r) < 0.9999) ok_terms <- c(ok_terms, "tog_l5")
  if (use_slot && data.table::uniqueN(ok_data$slot_f) >= 2L) ok_terms <- c(ok_terms, "slot_f")
  if (use_hb && data.table::uniqueN(ok_data$hb_f) >= 2L) ok_terms <- c(ok_terms, "hb_f")
  if (stats::sd(ok_data$short_rest) > 1e-9) ok_terms <- c(ok_terms, "short_rest")
  if (stats::sd(ok_data$player_return) > 1e-9) ok_terms <- c(ok_terms, "player_return")

  m_ok <- stats::lm(
    stats::as.formula(paste("tog ~", paste(ok_terms, collapse = " + "))),
    data = ok_data
  )

  structure(
    list(
      g_exit = if (!is.null(g_exit)) .trim_stat_fit(g_exit) else NULL,
      m_ok = .trim_stat_fit(m_ok),
      mu_exit = mu_exit,
      sub_mean = sub_mean,
      exit_threshold = exit_threshold,
      slot_levels = slot_levels,
      slot_fallback = slot_fallback,
      hb_levels = hb_levels,
      use_hb = use_hb,
      default_tog = default_tog,
      train_cutoff = if (!is.null(train_cutoff)) as.Date(train_cutoff) else NULL,
      n_train = nrow(dt)
    ),
    class = c("torp_tog_model", "list")
  )
}


#' Predict conditional expected TOG% from a fitted \code{torp_tog_model}
#'
#' @param tog_model Object of class \code{torp_tog_model} from
#'   \code{\link{fit_expected_tog_model}}.
#' @param newdata Data.frame / data.table containing \code{cond_tog_rating} (or
#'   \code{sr_cond_tog_rating}) and optional lineup/recent-TOG covariates.
#' @param sub_tog Optional override for named \code{SUB} TOG; defaults to the
#'   fitted \code{tog_model$sub_mean}.
#' @param default_tog Fallback TOG when \code{cond_tog_rating} is \code{NA}.
#'
#' @return Numeric vector of predicted expected TOG fractions in \code{[0, 1]}.
#' @export
predict_expected_tog <- function(tog_model,
                                 newdata,
                                 sub_tog = NULL,
                                 default_tog = NULL) {
  if (!inherits(tog_model, "torp_tog_model")) {
    cli::cli_abort("{.arg tog_model} must be a {.cls torp_tog_model} from {.fn fit_expected_tog_model}.")
  }
  dt <- data.table::as.data.table(newdata)
  tog_col <- .resolve_torp_cond_tog_col(names(dt))
  if (is.na(tog_col)) {
    cli::cli_abort("{.arg newdata} must contain {.field cond_tog_rating} (or {.field sr_cond_tog_rating}).")
  }
  dtog <- if (!is.null(default_tog)) default_tog else tog_model$default_tog
  covs <- .prepare_tog_covariates(dt, tog_col, default_tog = dtog)

  is_emerg <- covs$slot == "EMERG"
  is_sub <- covs$slot == "SUB"
  if ("lineup_position" %in% names(dt)) {
    lp <- as.character(dt$lineup_position)
    is_emerg <- is_emerg | (!is.na(lp) & lp == "EMERG")
    is_sub <- is_sub | (!is.na(lp) & lp == "SUB")
  }

  slot_chr <- ifelse(covs$slot %in% tog_model$slot_levels, covs$slot, tog_model$slot_fallback)
  covs[, slot_f := factor(slot_chr, levels = tog_model$slot_levels)]
  if (isTRUE(tog_model$use_hb)) {
    hb_chr <- ifelse(covs$hist_band %in% tog_model$hb_levels, covs$hist_band, tog_model$hb_levels[1L])
    covs[, hb_f := factor(hb_chr, levels = tog_model$hb_levels)]
  }

  mu_ok <- suppressWarnings(as.numeric(stats::predict(tog_model$m_ok, newdata = covs)))
  mu_ok[!is.finite(mu_ok)] <- covs$r[!is.finite(mu_ok)]
  mu_ok <- pmin(pmax(mu_ok, if (!is.null(tog_model$g_exit)) tog_model$exit_threshold else 0.10), 0.98)

  if (!is.null(tog_model$g_exit)) {
    p_ex <- suppressWarnings(as.numeric(stats::predict(tog_model$g_exit, newdata = covs, type = "response")))
    p_ex[!is.finite(p_ex)] <- 0
    pred <- p_ex * tog_model$mu_exit + (1 - p_ex) * mu_ok
  } else {
    pred <- mu_ok
  }
  pred <- pmin(pmax(pred, 0.10), 0.98)

  st_use <- if (!is.null(sub_tog)) sub_tog else tog_model$sub_mean
  pred[is_sub] <- st_use
  pred[is_emerg] <- 0
  pred
}


# Internal helper: build design table for one AFL stat Poisson offset GLM
.build_torp_stat_design <- function(dt, stat, rcol, exp_tog, pos_levels = NULL, slot_levels = NULL, hb_levels = NULL) {
  n <- nrow(dt)
  rate <- pmax(.safe_num_col(dt, rcol, 0), 0)
  et <- pmin(pmax(as.numeric(exp_tog), 0), 1)
  et[!is.finite(et)] <- 0.80

  # Opponent conceded ratio (accepts log_opp_<stat> OR opp_conc_ratio_<stat>)
  log_opp <- if (paste0("log_opp_", stat) %in% names(dt)) {
    .safe_num_col(dt, paste0("log_opp_", stat), 0)
  } else if (paste0("opp_conc_ratio_", stat) %in% names(dt)) {
    oc <- .safe_num_col(dt, paste0("opp_conc_ratio_", stat), 1)
    log(pmin(pmax(ifelse(oc > 0, oc, 1), 0.5), 2.0))
  } else {
    rep(0, n)
  }

  # Venue factor (accepts log_venue_<stat>)
  log_ven <- if (paste0("log_venue_", stat) %in% names(dt)) {
    .safe_num_col(dt, paste0("log_venue_", stat), 0)
  } else {
    rep(0, n)
  }

  home <- .safe_num_col(dt, "home", 0.5)
  pred_margin <- if ("pred_margin" %in% names(dt)) {
    .safe_num_col(dt, "pred_margin", 0) / 20
  } else if ("epr_diff" %in% names(dt)) {
    .safe_num_col(dt, "epr_diff", 0) / 10
  } else {
    rep(0, n)
  }
  log_pred_score <- .safe_num_col(dt, "log_pred_score", 0)

  # Recent form log ratio (strictly causal last-5 vs rating)
  gb <- if ("games_before" %in% names(dt)) as.integer(.safe_num_col(dt, "games_before", 5)) else rep(5L, n)
  l5_col <- paste0(stat, "_last5")
  form_diff <- if (l5_col %in% names(dt)) {
    l5 <- as.numeric(dt[[l5_col]])
    ifelse(gb >= 3L & is.finite(l5) & l5 >= 0,
           log((l5 + 0.5 * pmax(rate, 0.1) + 0.2) / (1.5 * pmax(rate, 0.1) + 0.2)),
           0)
  } else {
    rep(0, n)
  }

  pos_chr <- if ("sr_pos_group" %in% names(dt)) {
    as.character(dt$sr_pos_group)
  } else if ("pos_group" %in% names(dt)) {
    as.character(dt$pos_group)
  } else {
    rep("MEDIUM_FORWARD", n)
  }
  pos_chr[is.na(pos_chr) | !nzchar(pos_chr)] <- "MEDIUM_FORWARD"

  slot_chr <- if ("named_pos_group" %in% names(dt)) {
    as.character(dt$named_pos_group)
  } else if ("lineup_position" %in% names(dt)) {
    lp <- as.character(dt$lineup_position)
    data.table::fcase(
      lp %in% "SUB", "SUB",
      lp %in% "INT", "BENCH",
      default = if (exists(".map_position_group", mode = "function")) .map_position_group(lp) else pos_chr
    )
  } else {
    pos_chr
  }
  slot_chr[is.na(slot_chr) | !nzchar(slot_chr)] <- "BENCH"

  hb_chr <- if ("hist_band" %in% names(dt)) {
    as.character(dt$hist_band)
  } else {
    data.table::fcase(gb == 0L, "0", gb <= 4L, "1-4", default = "5+")
  }
  hb_chr[is.na(hb_chr) | !nzchar(hb_chr)] <- "5+"

  if (!is.null(pos_levels)) pos_chr[!pos_chr %in% pos_levels] <- pos_levels[1L]
  if (!is.null(slot_levels)) slot_chr[!slot_chr %in% slot_levels] <- if ("BENCH" %in% slot_levels) "BENCH" else slot_levels[1L]
  if (!is.null(hb_levels)) hb_chr[!hb_chr %in% hb_levels] <- hb_levels[1L]

  out <- data.table::data.table(
    off = log(pmax(rate * et, 0.01)),
    log_opp = log_opp,
    home = home,
    log_ven = log_ven,
    pred_margin = pred_margin,
    log_pred_score = log_pred_score,
    log_rate = log(pmax(rate, 0.05)),
    form_diff = form_diff,
    pos = if (!is.null(pos_levels)) factor(pos_chr, levels = pos_levels) else factor(pos_chr),
    slot = if (!is.null(slot_levels)) factor(slot_chr, levels = slot_levels) else factor(slot_chr),
    hist = if (!is.null(hb_levels)) factor(hb_chr, levels = hb_levels) else factor(hb_chr)
  )
  out
}


#' Fit OOS-validated causal matchup & calibration models for AFL player stats
#'
#' Fits an empirical-Bayes shrunk blend of position-specific and pooled Poisson
#' offset GLMs strictly on historical games before \code{train_cutoff}. Accounts
#' for opponent-conceded stat ratio, home advantage, shrunk venue factor,
#' match-context (\code{pred_margin} / \code{log_pred_score}), named lineup
#' slot, player experience band, rate-scale calibration, and shrunk recent form,
#' combined with an optional two-part conditional TOG% model.
#'
#' @param player_games Data.frame / data.table of historical played player-games
#'   with target stat columns, \code{<stat>_rating} (or \code{sr_<stat>_rating}),
#'   \code{cond_tog_rating} (or \code{sr_cond_tog_rating}), and matchup context
#'   columns (e.g. from \code{\link{compute_causal_stat_matchup_features}}).
#' @param stats Character vector of target stats. Defaults to
#'   \code{STAT_PRED_CORE_STATS} intersected with columns present in
#'   \code{player_games}.
#' @param train_cutoff Optional Date (or \code{"YYYY-MM-DD"}). Strictly filters
#'   training rows to \code{match_date < train_cutoff}.
#' @param shrink_k Empirical-Bayes shrinkage denominator blending position-group
#'   predictions with the pooled model (\code{w = n_pos / (n_pos + shrink_k)}).
#'   Default \code{3000}.
#' @param fit_tog Logical. Also fit an embedded \code{\link{fit_expected_tog_model}}
#'   on the same pre-cutoff rows (default \code{TRUE}).
#' @param min_pos_n Minimum training observations in a position group to fit a
#'   position-specific GLM (default \code{500L}).
#'
#' @return An S3 object of class \code{torp_stat_projection_model}.
#' @seealso \code{\link{forecast_player_stats}}, \code{\link{fit_expected_tog_model}}
#' @export
fit_stat_projection_model <- function(player_games,
                                      stats = STAT_PRED_CORE_STATS,
                                      train_cutoff = NULL,
                                      shrink_k = STAT_PRED_POS_SHRINK_K,
                                      fit_tog = TRUE,
                                      min_pos_n = 500L) {
  dt <- data.table::copy(data.table::as.data.table(player_games))
  if (!is.null(train_cutoff)) {
    if (!"match_date" %in% names(dt)) {
      cli::cli_abort("{.arg player_games} must contain {.field match_date} when {.arg train_cutoff} is set.")
    }
    dt[, .md := as.Date(substr(as.character(match_date), 1, 10))]
    dt <- dt[!is.na(.md) & .md < as.Date(train_cutoff)]
    dt[, .md := NULL]
  }
  if (nrow(dt) < 50L) {
    cli::cli_abort("Need at least 50 training rows to fit {.fn fit_stat_projection_model}.")
  }

  tog_col <- .resolve_torp_cond_tog_col(names(dt))
  if (is.na(tog_col)) {
    cli::cli_abort("{.arg player_games} must contain {.field cond_tog_rating} (or {.field sr_cond_tog_rating}).")
  }

  # Fit optional two-part TOG model strictly on pre-cutoff training data
  tog_model <- NULL
  if (isTRUE(fit_tog) && any(c("tog", "time_on_ground_percentage") %in% names(dt))) {
    tog_model <- fit_expected_tog_model(dt, train_cutoff = NULL)
    exp_tog_tr <- predict_expected_tog(tog_model, dt)
  } else {
    exp_tog_tr <- pmin(pmax(.safe_num_col(dt, tog_col, 0.80), 0), 1)
    if ("lineup_position" %in% names(dt)) {
      lp <- as.character(dt$lineup_position)
      exp_tog_tr[!is.na(lp) & lp == "SUB"] <- STAT_PRED_SUB_TOG
      exp_tog_tr[!is.na(lp) & lp == "EMERG"] <- 0
    }
  }

  # Match stats with both realized target and rating column available
  valid_stats <- character(0)
  rating_col_map <- character(0)
  for (st in stats) {
    rc <- .resolve_torp_rating_col(st, names(dt))
    if (st %in% names(dt) && !is.na(rc)) {
      valid_stats <- c(valid_stats, st)
      rating_col_map[st] <- rc
    }
  }
  if (length(valid_stats) == 0L) {
    cli::cli_abort("No stats in {.arg stats} had both realized counts and rating columns in {.arg player_games}.")
  }

  fit_glm_safe <- function(X_dt, y_vec, candidate_terms) {
    active <- character(0)
    for (tm in candidate_terms) {
      v <- X_dt[[tm]]
      if (is.factor(v)) {
        if (data.table::uniqueN(v) >= 2L) active <- c(active, tm)
      } else if (is.numeric(v)) {
        if (stats::sd(v, na.rm = TRUE) > 1e-9) active <- c(active, tm)
      }
    }
    rhs <- if (length(active) > 0L) paste(active, collapse = " + ") else "1"
    dat <- cbind(data.table::data.table(y = y_vec), X_dt)
    fit <- suppressWarnings(stats::glm(
      stats::as.formula(paste0("y ~ ", rhs, " + offset(off)")),
      family = stats::poisson(),
      data = dat
    ))
    .trim_stat_fit(fit)
  }

  base_terms <- c("log_opp", "home", "log_ven", "pred_margin", "log_pred_score",
                  "slot", "hist", "log_rate", "form_diff")
  stat_fits <- list()

  for (st in valid_stats) {
    y_vec <- as.numeric(dt[[st]])
    ok <- is.finite(y_vec) & y_vec >= 0 & is.finite(exp_tog_tr) & exp_tog_tr > 0
    if (sum(ok) < 30L) next
    sub_dt <- dt[ok]
    y_ok <- y_vec[ok]
    et_ok <- exp_tog_tr[ok]

    X <- .build_torp_stat_design(sub_dt, st, rating_col_map[st], et_ok)
    pos_lvls <- levels(X$pos)
    slot_lvls <- levels(X$slot)
    hb_lvls <- levels(X$hist)

    fit_all <- fit_glm_safe(X, y_ok, c(base_terms, "pos"))
    pos_fits <- list()
    pos_n <- integer(0)
    for (pg in pos_lvls) {
      ii <- which(X$pos == pg)
      if (length(ii) >= min_pos_n && sum(y_ok[ii]) >= 100) {
        fp <- tryCatch(fit_glm_safe(X[ii], y_ok[ii], base_terms), error = function(e) NULL)
        if (!is.null(fp)) {
          pos_fits[[pg]] <- fp
          pos_n[pg] <- length(ii)
        }
      }
    }

    stat_fits[[st]] <- list(
      fit_all = fit_all,
      pos_fits = pos_fits,
      pos_n = pos_n,
      max_y = max(y_ok, na.rm = TRUE),
      pos_levels = pos_lvls,
      slot_levels = slot_lvls,
      hb_levels = hb_lvls
    )
  }

  structure(
    list(
      stat_fits = stat_fits,
      stats = names(stat_fits),
      rating_col_map = rating_col_map[names(stat_fits)],
      tog_model = tog_model,
      shrink_k = shrink_k,
      min_pos_n = as.integer(min_pos_n),
      train_cutoff = if (!is.null(train_cutoff)) as.Date(train_cutoff) else NULL,
      n_train = nrow(dt)
    ),
    class = c("torp_stat_projection_model", "list")
  )
}


#' Forecast per-game player box-score stats from stat ratings
#'
#' Computes expected per-game stat counts for players by multiplying each
#' player's per-full-game Bayesian stat rating (\code{<stat>_rating}) by their
#' conditional time on ground (\code{cond_tog_rating}), overriding named
#' substitutes (\code{lineup_position == "SUB"}) to \code{sub_tog} (default
#' \code{0.33}) and emergencies (\code{"EMERG"}) to \code{0}.
#'
#' When an optional \code{projection_model} (from
#' \code{\link{fit_stat_projection_model}}) and/or \code{tog_model} (from
#' \code{\link{fit_expected_tog_model}}) is supplied, applies the OOS-validated
#' two-part expected TOG% model and empirical-Bayes shrunk Poisson matchup
#' adjustments (opponent conceded ratio, home, shrunk venue factor, match
#' context, named lineup slot, experience band, rate calibration, and recent
#' form).
#'
#' Refuses unconditional \code{pred_tog} (from \code{torp_ratings}, which
#' includes squad-selection probability) so named-player forecasts are never
#' silently deflated.
#'
#' @param skills A data.frame or data.table of player stat ratings (e.g. from
#'   \code{\link{load_player_stat_ratings}}) containing \code{player_id},
#'   \code{cond_tog_rating} (or \code{sr_cond_tog_rating}), and
#'   \code{<stat>_rating} columns.
#' @param stats Character vector of stat names to forecast. Defaults to the 14
#'   core stats: disposals, kicks, handballs, marks, tackles, goals, behinds,
#'   hitouts, frees_for, frees_against, clangers, turnovers, clearances, and
#'   inside50s.
#' @param lineup Optional data.frame with \code{player_id} and
#'   \code{lineup_position} (plus optional \code{match_id} or
#'   \code{season}/\code{round} keys). Ignored if \code{lineup_position} is
#'   already present on \code{skills} and \code{lineup} is \code{NULL}.
#' @param sub_tog Expected TOG fraction for named substitutes
#'   (\code{lineup_position == "SUB"}), default \code{0.33}.
#' @param default_tog Fallback conditional TOG fraction when
#'   \code{cond_tog_rating} is \code{NA} for a player, default \code{0.80}.
#' @param projection_model Optional \code{torp_stat_projection_model} from
#'   \code{\link{fit_stat_projection_model}} applying causal matchup, venue,
#'   match-context, role, and form adjustments.
#' @param tog_model Optional \code{torp_tog_model} from
#'   \code{\link{fit_expected_tog_model}}. If \code{NULL} and
#'   \code{projection_model$tog_model} exists, uses the embedded TOG model.
#'
#' @return A \code{data.table} carrying identifier columns, \code{exp_tog},
#'   and one \code{pred_<stat>} column per available stat.
#' @export
forecast_player_stats <- function(skills,
                                  stats = STAT_PRED_CORE_STATS,
                                  lineup = NULL,
                                  sub_tog = STAT_PRED_SUB_TOG,
                                  default_tog = 0.80,
                                  projection_model = NULL,
                                  tog_model = NULL) {
  if (!is.data.frame(skills) || nrow(skills) == 0L) {
    cli::cli_abort("{.arg skills} must be a non-empty data frame.")
  }
  if (!is.character(stats) || length(stats) == 0L) {
    cli::cli_abort("{.arg stats} must be a non-empty character vector.")
  }
  if (!is.numeric(sub_tog) || length(sub_tog) != 1L || is.na(sub_tog) || sub_tog < 0 || sub_tog > 1) {
    cli::cli_abort("{.arg sub_tog} must be a single number between 0 and 1 inclusive.")
  }
  if (!is.numeric(default_tog) || length(default_tog) != 1L || is.na(default_tog) || default_tog < 0 || default_tog > 1) {
    cli::cli_abort("{.arg default_tog} must be a single number between 0 and 1 inclusive.")
  }
  if (!is.null(projection_model) && !inherits(projection_model, "torp_stat_projection_model")) {
    cli::cli_abort("{.arg projection_model} must be a {.cls torp_stat_projection_model}.")
  }
  if (!is.null(tog_model) && !inherits(tog_model, "torp_tog_model")) {
    cli::cli_abort("{.arg tog_model} must be a {.cls torp_tog_model}.")
  }

  dt <- data.table::copy(data.table::as.data.table(skills))

  # Resolve conditional TOG; explicitly reject unconditional pred_tog-only frames
  tog_col <- .resolve_torp_cond_tog_col(names(dt))
  if (is.na(tog_col)) {
    if ("pred_tog" %in% names(dt)) {
      cli::cli_abort(c(
        "{.arg skills} carries unconditional {.field pred_tog} but is missing {.field cond_tog_rating}.",
        "x" = "Unconditional pred_tog multiplies by selection probability and under-predicts named-player stats.",
        "i" = "Supply {.field cond_tog_rating} from {.fn load_player_stat_ratings}."
      ))
    }
    cli::cli_abort(c(
      "{.arg skills} must contain {.field cond_tog_rating} for per-game stat forecasting.",
      "i" = "Load stat ratings via {.fn load_player_stat_ratings}."
    ))
  }

  # Optional lineup join for SUB/EMERG override
  if (!is.null(lineup)) {
    lu <- data.table::as.data.table(lineup)
    if (!all(c("player_id", "lineup_position") %in% names(lu))) {
      cli::cli_abort("{.arg lineup} must contain {.field player_id} and {.field lineup_position}.")
    }
    join_keys <- intersect(c("match_id", "season", "round", "player_id"),
                           intersect(names(dt), names(lu)))
    if (!"player_id" %in% join_keys) {
      cli::cli_abort("{.arg skills} must contain {.field player_id} to join {.arg lineup}.")
    }
    lu_clean <- unique(lu[, c(join_keys, "lineup_position"), with = FALSE],
                       by = join_keys, fromLast = TRUE)
    if ("lineup_position" %in% names(dt)) dt[, lineup_position := NULL]
    dt <- merge(dt, lu_clean, by = join_keys, all.x = TRUE, sort = FALSE)
  }

  # Compute conditional expected TOG (never reading pred_tog)
  active_tog_model <- if (!is.null(tog_model)) {
    tog_model
  } else if (!is.null(projection_model) && !is.null(projection_model$tog_model)) {
    projection_model$tog_model
  } else {
    NULL
  }

  if (!is.null(active_tog_model)) {
    exp_tog <- predict_expected_tog(
      active_tog_model, dt,
      sub_tog = if (!missing(sub_tog)) sub_tog else NULL,
      default_tog = default_tog
    )
  } else {
    exp_tog <- as.numeric(dt[[tog_col]])
    n_na_tog <- sum(is.na(exp_tog))
    if (n_na_tog > 0L) {
      cli::cli_alert_warning(
        "{n_na_tog} row{?s} missing {.field {tog_col}}; filling conditional TOG with {default_tog}."
      )
      exp_tog[is.na(exp_tog)] <- default_tog
    }
    exp_tog <- pmin(pmax(exp_tog, 0), 1)

    if ("lineup_position" %in% names(dt)) {
      lp <- as.character(dt$lineup_position)
      exp_tog[!is.na(lp) & lp == "SUB"] <- sub_tog
      exp_tog[!is.na(lp) & lp == "EMERG"] <- 0
    }
  }
  dt[, exp_tog := exp_tog]

  # Resolve available stat rating columns
  rcols <- vapply(stats, function(st) .resolve_torp_rating_col(st, names(dt)), character(1))
  avail <- !is.na(rcols)
  if (!any(avail)) {
    cli::cli_abort("No matching {.code <stat>_rating} columns found in {.arg skills} for requested stats.")
  }
  if (any(!avail)) {
    cli::cli_warn("Stat rating columns not found (skipped): {paste(stats[!avail], collapse = ', ')}")
  }

  pred_cols <- character(0)
  for (st in stats[avail]) {
    rc <- rcols[st]
    pc <- paste0("pred_", st)
    if (!is.null(projection_model) && st %in% names(projection_model$stat_fits)) {
      sf <- projection_model$stat_fits[[st]]
      X <- .build_torp_stat_design(
        dt, st, rc, exp_tog,
        pos_levels = sf$pos_levels,
        slot_levels = sf$slot_levels,
        hb_levels = sf$hb_levels
      )
      mu_all <- suppressWarnings(as.numeric(stats::predict(sf$fit_all, newdata = X, type = "response")))
      mu_base <- pmax(.safe_num_col(dt, rc, 0), 0) * exp_tog
      mu_all[!is.finite(mu_all)] <- mu_base[!is.finite(mu_all)]
      mu_pred <- mu_all

      if (length(sf$pos_fits) > 0L) {
        sk <- projection_model$shrink_k
        for (pg in names(sf$pos_fits)) {
          ii <- which(as.character(X$pos) == pg)
          if (length(ii) == 0L) next
          pr_p <- tryCatch(
            suppressWarnings(as.numeric(stats::predict(sf$pos_fits[[pg]], newdata = X[ii], type = "response"))),
            error = function(e) mu_all[ii]
          )
          bad <- !is.finite(pr_p) | pr_p > 5 * max(sf$max_y, 1)
          pr_p[bad] <- mu_all[ii][bad]
          w <- sf$pos_n[[pg]] / (sf$pos_n[[pg]] + sk)
          mu_pred[ii] <- w * pr_p + (1 - w) * mu_all[ii]
        }
      }
      mu_pred <- pmax(mu_pred, 0)
      mu_pred[exp_tog <= 0] <- 0
      dt[, (pc) := mu_pred]
    } else {
      dt[, (pc) := pmax(as.numeric(get(rc)), 0) * exp_tog]
    }
    pred_cols <- c(pred_cols, pc)
  }

  id_cols <- intersect(
    c("player_id", "player_name", "season", "round", "match_id", "team",
      "pos_group", "sr_pos_group", "lineup_position"),
    names(dt)
  )
  dt[, c(id_cols, "exp_tog", pred_cols), with = FALSE]
}


#' @export
print.torp_tog_model <- function(x, ...) {
  cat(sprintf("<torp_tog_model>: %d training rows%s | exit_threshold = %.2f | sub_mean = %.3f\n",
              x$n_train,
              if (!is.null(x$train_cutoff)) sprintf(" (< %s)", x$train_cutoff) else "",
              x$exit_threshold, x$sub_mean))
  invisible(x)
}


#' @export
print.torp_stat_projection_model <- function(x, ...) {
  cat(sprintf("<torp_stat_projection_model>: %d stats, %d training rows%s | shrink_k = %.0f | tog_model = %s\n",
              length(x$stats), x$n_train,
              if (!is.null(x$train_cutoff)) sprintf(" (< %s)", x$train_cutoff) else "",
              x$shrink_k, if (!is.null(x$tog_model)) "yes" else "no"))
  cat("  Stats:", paste(x$stats, collapse = ", "), "\n")
  invisible(x)
}
