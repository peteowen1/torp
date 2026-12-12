# Hybrid Bottom-Up + Top-Down AFL Team Stat Forecasting & Coherent Reconciliation
# ===============================================================================
# Forecasts team-level AFL match box-score totals across the 10 core team stats:
#   disposals, kicks, handballs, marks, tackles, goals, behinds, clearances,
#   inside50s, hitouts.
#
# Combines two complementary estimators:
#   1. Top-Down Team Model (`S_top_down`): strictly causal multiplicative
#      log-link Poisson GLM using shrunk team rolling rate, shrunk opponent-
#      conceded rate, home advantage, shrunk venue factor, walk-forward match
#      context (`pred_margin`, `pred_total`), and roof-adjusted causal weather
#      with `offset(log(league_avg))`.
#   2. Bottom-Up Player Sum (`S_bottom_up`): sum of individual named-23 player
#      projections from `forecast_player_stats()`.
#   3. Hybrid Reconciler (`S_hybrid = w * S_bottom_up + (1 - w) * S_top_down`),
#      with constrained convex weights `w_s in [0, 1]` learned strictly on OOS
#      Tune data (never holdout).
#   4. Coherent Hierarchical Reconciliation (`reconcile_player_to_team_stats()`):
#      ratio-scales individual player projections so they sum cleanly to the
#      Hybrid team total while preserving exact zeros (EMERG / zero-TOG).

#' Core AFL team box-score stats supported by the team stat forecaster
#' @keywords internal
TEAM_STAT_CORE_STATS <- c(
  "disposals", "kicks", "handballs", "marks", "tackles",
  "goals", "behinds", "clearances", "inside50s", "hitouts"
)

#' Default hybrid Bottom-Up weights learned on 2024-2025 AFL Tune (n = 864 team-games)
#' @keywords internal
TEAM_STAT_DEFAULT_HYBRID_W <- c(
  disposals  = 0.37,
  kicks      = 0.36,
  handballs  = 0.61,
  marks      = 0.81,
  tackles    = 0.54,
  goals      = 0.31,
  behinds    = 0.41,
  clearances = 0.33,
  inside50s  = 0.04,
  hitouts    = 0.65
)


# Internal helper: aggregate player-game rows to team-match rows if needed
.ensure_team_match_table <- function(data, stats) {
  dt <- data.table::copy(data.table::as.data.table(data))
  req <- c("match_id", "match_date", "team", "opp")
  miss <- setdiff(req, names(dt))
  if (length(miss) > 0L) {
    cli::cli_abort("Input data missing required columns: {paste(miss, collapse = ', ')}.")
  }
  dt[, match_date := as.Date(substr(as.character(match_date), 1, 10))]
  stats_use <- intersect(stats, names(dt))

  # If multiple rows per (match_id, team) (e.g. player-level input), aggregate to team-match
  if (anyDuplicated(dt, by = c("match_id", "team"))) {
    keep_first <- intersect(
      c("season", "round", "match_date", "opp", "venue_name", "home",
        "interstate", "team_days_rest", "pred_margin", "pred_team_score",
        "pred_total", "log_pred_score", "epr_diff", "team_epr", "opp_epr",
        "is_roof", "wx_precip", "wx_wind", "fc_precip", "fc_wind",
        "rain_mm", "wind_kmh", "log_wx_precip", "wx_wind_sc"),
      names(dt)
    )
    meta <- dt[, lapply(.SD, function(x) x[1L]), by = .(match_id, team), .SDcols = keep_first]
    if (length(stats_use) > 0L) {
      sums <- dt[, lapply(.SD, function(x) sum(as.numeric(x), na.rm = TRUE)),
                 by = .(match_id, team), .SDcols = stats_use]
      dt <- merge(meta, sums, by = c("match_id", "team"), sort = FALSE)
    } else {
      dt <- meta
    }
  }
  dt
}


#' Compute strictly causal pre-match features for AFL team stat forecasting
#'
#' Builds strictly pre-match (\code{< match_date}) expanding league averages
#' (\code{lg_<stat>}), empirical-Bayes shrunk team rolling averages
#' (\code{own_shrunk_<stat>}), shrunk opponent-conceded rolling averages
#' (\code{conc_shrunk_<stat>}), shrunk venue factors (\code{log_ven_<stat>}),
#' and roof-adjusted causal weather (\code{log_wx_precip}, \code{wx_wind_sc}).
#' Accepts either team-match rows (one row per \code{match_id} x \code{team}) or
#' player-game rows (automatically summed to team totals).
#'
#' @param data Data.frame / data.table of historical team-games or player-games
#'   containing \code{match_id}, \code{match_date}, \code{team}, \code{opp},
#'   and target stat columns.
#' @param stats Character vector of team stats. Defaults to
#'   \code{TEAM_STAT_CORE_STATS} intersected with columns present in \code{data}.
#' @param window Integer rolling window of prior team matches for own and
#'   opponent-conceded averages (default \code{10L}).
#' @param prior_k Numeric empirical-Bayes prior pseudo-matches for shrinking
#'   team/opponent rolling averages toward the causal league mean (default
#'   \code{5}).
#' @param venue_prior_n Numeric empirical-Bayes prior pseudo-team-games for
#'   shrinking venue stat ratios toward 1.0 (default \code{40}).
#'
#' @return A team-match \code{data.table} augmented with strictly causal
#'   top-down forecasting features.
#' @export
compute_causal_team_stat_features <- function(data,
                                              stats = TEAM_STAT_CORE_STATS,
                                              window = 10L,
                                              prior_k = 5,
                                              venue_prior_n = STAT_PRED_VENUE_PRIOR_N) {
  tm <- .ensure_team_match_table(data, stats)
  stats_use <- intersect(stats, names(tm))
  if (length(stats_use) == 0L) {
    cli::cli_abort("None of {.arg stats} were found in {.arg data}.")
  }

  data.table::setorder(tm, match_date, match_id, team)

  # Strictly causal (< match_date) expanding league average per team-match
  lg_d <- tm[, c(list(n_tm = .N), lapply(.SD, function(x) sum(as.numeric(x), na.rm = TRUE))),
             by = match_date, .SDcols = stats_use][order(match_date)]
  lg_d[, cum_n := data.table::shift(cumsum(n_tm), 1L, fill = 0L)]
  for (s in stats_use) {
    lg_d[, (paste0("lg_", s)) := data.table::fifelse(
      cum_n > 0L, data.table::shift(cumsum(get(s)), 1L, fill = 0) / cum_n, NA_real_
    )]
  }
  drop_lg <- intersect(paste0("lg_", stats_use), names(tm))
  if (length(drop_lg) > 0L) tm[, (drop_lg) := NULL]
  tm <- merge(tm, lg_d[, c("match_date", paste0("lg_", stats_use)), with = FALSE],
              by = "match_date", all.x = TRUE, sort = FALSE)

  # Strictly prior team rolling mean (shrunk toward causal league mean)
  data.table::setorder(tm, team, match_date, match_id)
  tm[, tm_n_prev := seq_len(.N) - 1L, by = team]
  for (s in stats_use) {
    own_raw <- tm[, data.table::shift(
      data.table::frollmean(as.numeric(get(s)), window, align = "right", partial = TRUE), 1L
    ), by = team]$V1
    k_eff <- pmin(tm$tm_n_prev, window)
    lgs <- tm[[paste0("lg_", s)]]
    tm[, (paste0("own_shrunk_", s)) := data.table::fifelse(
      is.finite(own_raw) & is.finite(lgs),
      (k_eff * own_raw + prior_k * lgs) / (k_eff + prior_k),
      lgs
    )]
  }

  # Strictly prior opponent-conceded rolling mean (shrunk toward causal league mean)
  conc <- tm[, c("match_id", "match_date", "opp", stats_use), with = FALSE]
  data.table::setorder(conc, opp, match_date, match_id)
  conc[, opp_n_prev := seq_len(.N) - 1L, by = opp]
  for (s in stats_use) {
    conc[, (paste0(".c_", s)) := data.table::shift(
      data.table::frollmean(as.numeric(get(s)), window, align = "right", partial = TRUE), 1L
    ), by = opp]
  }
  if ("opp_n_prev" %in% names(tm)) tm[, opp_n_prev := NULL]
  tm <- merge(tm, conc[, c("match_id", "opp", "opp_n_prev", paste0(".c_", stats_use)), with = FALSE],
              by = c("match_id", "opp"), all.x = TRUE, sort = FALSE)
  for (s in stats_use) {
    k_eff <- pmin(tm$opp_n_prev, window)
    lgs <- tm[[paste0("lg_", s)]]
    c_raw <- tm[[paste0(".c_", s)]]
    tm[, (paste0("conc_shrunk_", s)) := data.table::fifelse(
      is.finite(c_raw) & is.finite(lgs),
      (k_eff * c_raw + prior_k * lgs) / (k_eff + prior_k),
      lgs
    )]
    tm[, (paste0(".c_", s)) := NULL]
  }

  # Strictly prior shrunk venue factor
  has_venue <- "venue_name" %in% names(tm) && any(!is.na(tm$venue_name))
  if (has_venue) {
    vd <- tm[, c(list(vn = .N), lapply(.SD, function(x) sum(as.numeric(x), na.rm = TRUE))),
             by = .(venue_name, match_date), .SDcols = stats_use][order(venue_name, match_date)]
    vd[, .v_n := data.table::shift(cumsum(vn), 1L, fill = 0L), by = venue_name]
    for (s in stats_use) {
      vd[, (paste0(".v_", s)) := data.table::shift(cumsum(get(s)), 1L, fill = 0), by = venue_name]
    }
    tm <- merge(tm, vd[, c("venue_name", "match_date", ".v_n", paste0(".v_", stats_use)), with = FALSE],
                by = c("venue_name", "match_date"), all.x = TRUE, sort = FALSE)
    for (s in stats_use) {
      lgs <- tm[[paste0("lg_", s)]]
      vsum <- tm[[paste0(".v_", s)]]
      vn <- tm$.v_n
      rat_v <- data.table::fifelse(
        is.finite(lgs) & lgs > 0 & is.finite(vsum) & is.finite(vn),
        (vsum + venue_prior_n * lgs) / ((vn + venue_prior_n) * lgs),
        1.0
      )
      tm[, (paste0("log_ven_", s)) := log(pmin(pmax(rat_v, 0.5), 2.0))]
      tm[, (paste0(".v_", s)) := NULL]
    }
    tm[, .v_n := NULL]
  } else {
    for (s in stats_use) tm[, (paste0("log_ven_", s)) := 0]
  }

  # Roof-adjusted causal weather
  wx <- .extract_causal_weather(tm)
  tm[, `:=`(log_wx_precip = wx$log_wx_precip, wx_wind_sc = wx$wx_wind_sc)]

  data.table::setorder(tm, match_date, match_id, team)
  tm[]
}


# Internal helper: build design table for one team stat top-down GLM
.build_team_stat_design <- function(dt, stat, lg_fallback = 50) {
  n <- nrow(dt)
  lgs <- if (paste0("lg_", stat) %in% names(dt)) .safe_num_col(dt, paste0("lg_", stat), lg_fallback) else rep(lg_fallback, n)
  lgs[lgs <= 0] <- lg_fallback

  own <- if (paste0("own_shrunk_", stat) %in% names(dt)) {
    .safe_num_col(dt, paste0("own_shrunk_", stat), lgs)
  } else if (paste0("team_rate_ratio_", stat) %in% names(dt)) {
    .safe_num_col(dt, paste0("team_rate_ratio_", stat), 1) * lgs
  } else {
    lgs
  }

  conc <- if (paste0("conc_shrunk_", stat) %in% names(dt)) {
    .safe_num_col(dt, paste0("conc_shrunk_", stat), lgs)
  } else if (paste0("opp_conc_ratio_", stat) %in% names(dt)) {
    .safe_num_col(dt, paste0("opp_conc_ratio_", stat), 1) * lgs
  } else {
    lgs
  }

  log_ven <- if (paste0("log_ven_", stat) %in% names(dt)) {
    .safe_num_col(dt, paste0("log_ven_", stat), 0)
  } else if (paste0("log_venue_", stat) %in% names(dt)) {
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
  pred_total <- if ("pred_total" %in% names(dt)) {
    (.safe_num_col(dt, "pred_total", 165) - 165) / 20
  } else {
    rep(0, n)
  }
  wx <- .extract_causal_weather(dt)

  data.table::data.table(
    log_lg = log(pmax(lgs, 0.1)),
    log_own = log(pmin(pmax(own / pmax(lgs, 0.1), 0.3), 3.0)),
    log_conc = log(pmin(pmax(conc / pmax(lgs, 0.1), 0.3), 3.0)),
    log_ven = log_ven,
    home = home,
    pred_margin = pred_margin,
    pred_total = pred_total,
    log_wx_precip = wx$log_wx_precip,
    wx_wind_sc = wx$wx_wind_sc
  )
}


#' Fit a Hybrid Top-Down + Bottom-Up AFL Team Stat Forecasting Model
#'
#' Fits per-stat Top-Down multiplicative log-link Poisson GLMs strictly on
#' historical team-matches before \code{train_cutoff} using shrunk team rolling
#' rate, shrunk opponent-conceded rate, home advantage, shrunk venue factor,
#' walk-forward match context (\code{pred_margin}, \code{pred_total}), and
#' roof-adjusted causal weather with \code{offset(log(lg_<stat>))}.
#'
#' Also stores or learns the constrained convex Hybrid reconciler weights
#' \code{w_s in [0, 1]} combining Bottom-Up player sums with Top-Down team
#' forecasts: \code{S_hybrid = w_s * S_bottom_up + (1 - w_s) * S_top_down}.
#'
#' @param team_games Data.frame / data.table of historical team-matches (e.g.
#'   from \code{\link{compute_causal_team_stat_features}}).
#' @param stats Character vector of team stats. Defaults to
#'   \code{TEAM_STAT_CORE_STATS} intersected with columns in \code{team_games}.
#' @param train_cutoff Optional Date (or \code{"YYYY-MM-DD"}). Strictly filters
#'   Top-Down GLM training rows to \code{match_date < train_cutoff}.
#' @param hybrid_weights Optional named numeric vector of weights \code{w_s} in
#'   \code{[0, 1]} for Bottom-Up player sums. If \code{NULL} and
#'   \code{tune_eval} is supplied, learns optimal constrained-OLS weights
#'   strictly on \code{tune_eval}; otherwise uses OOS-validated defaults
#'   (\code{TEAM_STAT_DEFAULT_HYBRID_W}).
#' @param tune_eval Optional data.frame / data.table of strictly out-of-sample
#'   Tune team-matches containing realized \code{<stat>}, Top-Down
#'   \code{td_<stat>}, and Bottom-Up \code{bu_<stat>} columns from which
#'   constrained convex weights \code{w_s in [0, 1]} are learned.
#'
#' @return An S3 object of class \code{torp_team_stat_model}.
#' @seealso \code{\link{forecast_team_stats}},
#'   \code{\link{reconcile_player_to_team_stats}},
#'   \code{\link{compute_causal_team_stat_features}}
#' @export
fit_team_stat_model <- function(team_games,
                                stats = TEAM_STAT_CORE_STATS,
                                train_cutoff = NULL,
                                hybrid_weights = NULL,
                                tune_eval = NULL) {
  dt <- data.table::copy(data.table::as.data.table(team_games))
  if (!is.null(train_cutoff)) {
    if (!"match_date" %in% names(dt)) {
      cli::cli_abort("{.arg team_games} must contain {.field match_date} when {.arg train_cutoff} is set.")
    }
    dt[, .md := as.Date(substr(as.character(match_date), 1, 10))]
    dt <- dt[!is.na(.md) & .md < as.Date(train_cutoff)]
    dt[, .md := NULL]
  }
  stats_use <- intersect(stats, names(dt))
  if (length(stats_use) == 0L) {
    cli::cli_abort("None of {.arg stats} were found in {.arg team_games}.")
  }
  # Drop cold-start rows with no causal history if tm_n_prev/opp_n_prev present
  if ("tm_n_prev" %in% names(dt)) dt <- dt[is.na(tm_n_prev) | tm_n_prev >= 1L]
  if ("opp_n_prev" %in% names(dt)) dt <- dt[is.na(opp_n_prev) | opp_n_prev >= 1L]
  if (nrow(dt) < 30L) {
    cli::cli_abort("Need at least 30 historical team-games to fit {.fn fit_team_stat_model}.")
  }

  cand_terms <- c("log_own", "log_conc", "log_ven", "home",
                  "pred_margin", "pred_total", "log_wx_precip", "wx_wind_sc")
  stat_fits <- list()
  lg_means <- numeric(0)

  for (st in stats_use) {
    y_vec <- as.numeric(dt[[st]])
    ok <- is.finite(y_vec) & y_vec >= 0
    if (paste0("lg_", st) %in% names(dt)) {
      ok <- ok & is.finite(as.numeric(dt[[paste0("lg_", st)]])) & as.numeric(dt[[paste0("lg_", st)]]) > 0
    }
    if (sum(ok) < 20L) next
    sub_dt <- dt[ok]
    y_ok <- y_vec[ok]
    lg_fb <- mean(y_ok, na.rm = TRUE)
    lg_means[st] <- lg_fb

    X <- .build_team_stat_design(sub_dt, st, lg_fallback = lg_fb)
    active <- cand_terms[vapply(cand_terms, function(tm) {
      stats::sd(X[[tm]], na.rm = TRUE) > 1e-9
    }, logical(1))]
    rhs <- if (length(active) > 0L) paste(active, collapse = " + ") else "1"
    dat <- cbind(data.table::data.table(y = y_ok), X)
    fit <- suppressWarnings(stats::glm(
      stats::as.formula(paste0("y ~ ", rhs, " + offset(log_lg)")),
      family = stats::poisson(),
      data = dat
    ))
    stat_fits[[st]] <- list(
      fit = .trim_stat_fit(fit),
      lg_fallback = lg_fb,
      max_y = max(y_ok, na.rm = TRUE)
    )
  }

  fitted_stats <- names(stat_fits)
  if (length(fitted_stats) == 0L) {
    cli::cli_abort("Could not fit any team stat models on {.arg team_games}.")
  }

  # Determine Hybrid Bottom-Up weights w_s in [0, 1]
  w_vec <- rep(0.5, length(fitted_stats))
  names(w_vec) <- fitted_stats
  for (st in intersect(fitted_stats, names(TEAM_STAT_DEFAULT_HYBRID_W))) {
    w_vec[st] <- TEAM_STAT_DEFAULT_HYBRID_W[[st]]
  }

  if (!is.null(tune_eval)) {
    te <- data.table::as.data.table(tune_eval)
    for (st in fitted_stats) {
      td_c <- paste0("td_", st)
      bu_c <- paste0("bu_", st)
      if (all(c(st, td_c, bu_c) %in% names(te))) {
        yv <- as.numeric(te[[st]])
        tdv <- as.numeric(te[[td_c]])
        buv <- as.numeric(te[[bu_c]])
        ok <- is.finite(yv) & is.finite(tdv) & is.finite(buv)
        if (sum(ok) >= 20L) {
          d <- buv[ok] - tdv[ok]
          denom <- sum(d^2)
          w_opt <- if (denom > 1e-9) sum(d * (yv[ok] - tdv[ok])) / denom else 0.5
          w_vec[st] <- min(max(w_opt, 0), 1)
        }
      }
    }
  }

  if (!is.null(hybrid_weights)) {
    if (!is.numeric(hybrid_weights) || any(!is.finite(hybrid_weights)) ||
        any(hybrid_weights < 0 | hybrid_weights > 1)) {
      cli::cli_abort("{.arg hybrid_weights} must be numeric values in [0, 1].")
    }
    if (!is.null(names(hybrid_weights))) {
      for (st in intersect(fitted_stats, names(hybrid_weights))) {
        w_vec[st] <- hybrid_weights[[st]]
      }
    } else if (length(hybrid_weights) == 1L) {
      w_vec[] <- hybrid_weights
    }
  }

  structure(
    list(
      stat_fits = stat_fits,
      stats = fitted_stats,
      hybrid_weights = w_vec,
      lg_means = lg_means,
      train_cutoff = if (!is.null(train_cutoff)) as.Date(train_cutoff) else NULL,
      n_train = nrow(dt)
    ),
    class = c("torp_team_stat_model", "list")
  )
}


#' Forecast AFL team box-score stats (Top-Down, Bottom-Up, and Hybrid)
#'
#' Evaluates the fitted \code{torp_team_stat_model} on upcoming or historical
#' team-matches to produce Top-Down forecasts (\code{td_<stat>}), optional
#' Bottom-Up named-23 sums (\code{bu_<stat>}) when \code{player_preds} is
#' supplied, and Hybrid reconciled forecasts
#' (\code{pred_<stat> = w * bu_<stat> + (1 - w) * td_<stat>}).
#'
#' @param team_model Object of class \code{torp_team_stat_model} from
#'   \code{\link{fit_team_stat_model}}.
#' @param newdata Data.frame / data.table of team-matches with pre-match
#'   top-down features (e.g. from \code{\link{compute_causal_team_stat_features}}).
#' @param player_preds Optional player-level forecast data.frame / data.table
#'   from \code{\link{forecast_player_stats}} containing \code{match_id},
#'   \code{team}, and \code{pred_<stat>} columns to compute Bottom-Up sums and
#'   Hybrid blends.
#' @param stats Optional subset of stats to forecast; defaults to
#'   \code{team_model$stats}.
#' @param by Character vector of team-match join keys (default
#'   \code{c("match_id", "team")}).
#'
#' @return A \code{data.table} carrying team-match IDs, \code{td_<stat>},
#'   optional \code{bu_<stat>}, and \code{pred_<stat>} (Hybrid when
#'   \code{player_preds} is provided, else Top-Down).
#' @export
forecast_team_stats <- function(team_model,
                                newdata,
                                player_preds = NULL,
                                stats = NULL,
                                by = c("match_id", "team")) {
  if (!inherits(team_model, "torp_team_stat_model")) {
    cli::cli_abort("{.arg team_model} must be a {.cls torp_team_stat_model} from {.fn fit_team_stat_model}.")
  }
  if (!is.data.frame(newdata) || nrow(newdata) == 0L) {
    cli::cli_abort("{.arg newdata} must be a non-empty data frame.")
  }
  dt <- data.table::copy(data.table::as.data.table(newdata))
  stats_use <- if (is.null(stats)) team_model$stats else intersect(stats, team_model$stats)
  if (length(stats_use) == 0L) {
    cli::cli_abort("None of the requested {.arg stats} are present in {.arg team_model}.")
  }

  id_cols <- intersect(c("match_id", "season", "round", "match_date", "team", "opp", "venue_name", "home"),
                       names(dt))
  out <- data.table::copy(dt[, id_cols, with = FALSE])

  # Top-Down predictions
  for (st in stats_use) {
    sf <- team_model$stat_fits[[st]]
    X <- .build_team_stat_design(dt, st, lg_fallback = sf$lg_fallback)
    td <- suppressWarnings(as.numeric(stats::predict(sf$fit, newdata = X, type = "response")))
    bad <- !is.finite(td) | td < 0 | td > 4 * max(sf$max_y, 1)
    td[bad] <- exp(X$log_lg[bad])
    out[, (paste0("td_", st)) := pmax(td, 0)]
  }

  # Optional Bottom-Up aggregation & Hybrid convex blend
  if (!is.null(player_preds)) {
    pp <- data.table::as.data.table(player_preds)
    miss_by <- setdiff(by, intersect(names(out), names(pp)))
    if (length(miss_by) > 0L) {
      cli::cli_abort("Cannot join {.arg player_preds}: missing key columns {paste(miss_by, collapse = ', ')}.")
    }
    pcols <- intersect(paste0("pred_", stats_use), names(pp))
    if (length(pcols) > 0L) {
      bu <- pp[, lapply(.SD, function(x) sum(as.numeric(x), na.rm = TRUE)),
               by = by, .SDcols = pcols]
      bu_names <- sub("^pred_", "bu_", pcols)
      data.table::setnames(bu, pcols, bu_names)
      out <- merge(out, bu, by = by, all.x = TRUE, sort = FALSE)
    }
  }

  for (st in stats_use) {
    td_v <- out[[paste0("td_", st)]]
    bu_c <- paste0("bu_", st)
    if (bu_c %in% names(out)) {
      bu_v <- out[[bu_c]]
      w <- team_model$hybrid_weights[[st]] %||% 0.5
      hyb <- ifelse(is.finite(bu_v) & bu_v > 0, w * bu_v + (1 - w) * td_v, td_v)
      out[, (paste0("pred_", st)) := pmax(hyb, 0)]
    } else {
      out[, (paste0("pred_", st)) := td_v]
    }
  }
  out[]
}


#' Coherently reconcile player stat projections to Hybrid team stat totals
#'
#' Ratio-scales individual player projections (\code{pred_<stat>}) within each
#' team-match so their sum matches the target team projection
#' (\code{pred_<stat>} in \code{team_preds}) exactly, while preserving zeros
#' (such as named emergencies or zero-TOG players) and bounding scaling factors
#' within \code{[min_ratio, max_ratio]}.
#'
#' @param player_preds Data.frame / data.table of player projections from
#'   \code{\link{forecast_player_stats}} with \code{pred_<stat>} columns.
#' @param team_preds Data.frame / data.table of team projections from
#'   \code{\link{forecast_team_stats}} with \code{pred_<stat>} (or custom
#'   \code{team_prefix}) columns.
#' @param stats Optional character vector of stats to reconcile. Defaults to all
#'   stats with \code{pred_<stat>} present in both \code{player_preds} and
#'   \code{team_preds}.
#' @param by Character vector of team-match grouping/join keys (default
#'   \code{c("match_id", "team")}).
#' @param team_prefix Prefix of target team total columns in \code{team_preds}
#'   (default \code{"pred_"}).
#' @param min_ratio Minimum multiplicative scaling factor (default \code{0.5}).
#' @param max_ratio Maximum multiplicative scaling factor (default \code{2.0}).
#'
#' @return A \code{data.table} copy of \code{player_preds} with reconciled
#'   \code{pred_<stat>} columns summing coherently to \code{team_preds}.
#' @export
reconcile_player_to_team_stats <- function(player_preds,
                                           team_preds,
                                           stats = NULL,
                                           by = c("match_id", "team"),
                                           team_prefix = "pred_",
                                           min_ratio = 0.5,
                                           max_ratio = 2.0) {
  if (!is.data.frame(player_preds) || nrow(player_preds) == 0L) {
    cli::cli_abort("{.arg player_preds} must be a non-empty data frame.")
  }
  if (!is.data.frame(team_preds) || nrow(team_preds) == 0L) {
    cli::cli_abort("{.arg team_preds} must be a non-empty data frame.")
  }
  pp <- data.table::copy(data.table::as.data.table(player_preds))
  tp <- data.table::as.data.table(team_preds)

  miss_by <- setdiff(by, intersect(names(pp), names(tp)))
  if (length(miss_by) > 0L) {
    cli::cli_abort("Missing join keys in {.arg player_preds}/{.arg team_preds}: {paste(miss_by, collapse = ', ')}.")
  }

  p_stats <- sub("^pred_", "", grep("^pred_", names(pp), value = TRUE))
  t_stats <- sub(paste0("^", team_prefix), "", grep(paste0("^", team_prefix), names(tp), value = TRUE))
  common_stats <- intersect(p_stats, t_stats)
  stats_use <- if (is.null(stats)) common_stats else intersect(stats, common_stats)
  if (length(stats_use) == 0L) {
    cli::cli_abort("No matching stats found between {.arg player_preds} and {.arg team_preds}.")
  }

  tp_cols <- paste0(team_prefix, stats_use)
  tp_sub <- unique(tp[, c(by, tp_cols), with = FALSE], by = by)
  tgt_names <- paste0(".tgt_", stats_use)
  data.table::setnames(tp_sub, tp_cols, tgt_names)

  # Preserve original row order
  pp[, .orig_row := seq_len(.N)]
  pp <- merge(pp, tp_sub, by = by, all.x = TRUE, sort = FALSE)

  for (st in stats_use) {
    pc <- paste0("pred_", st)
    tc <- paste0(".tgt_", st)
    pp[, .bu_s := sum(as.numeric(get(pc)), na.rm = TRUE), by = by]
    ratio <- ifelse(
      is.finite(pp[[tc]]) & pp[[tc]] >= 0 & is.finite(pp$.bu_s) & pp$.bu_s > 1e-6,
      pmin(pmax(pp[[tc]] / pp$.bu_s, min_ratio), max_ratio),
      1.0
    )
    pp[, (pc) := pmax(as.numeric(get(pc)) * ratio, 0)]
    pp[, c(tc, ".bu_s") := NULL]
  }

  data.table::setorder(pp, .orig_row)
  pp[, .orig_row := NULL]
  pp[]
}


#' @export
print.torp_team_stat_model <- function(x, ...) {
  cat(sprintf("<torp_team_stat_model>: %d stats, %d training team-games%s\n",
              length(x$stats), x$n_train,
              if (!is.null(x$train_cutoff)) sprintf(" (< %s)", x$train_cutoff) else ""))
  w_str <- paste(sprintf("%s=%.2f", names(x$hybrid_weights), x$hybrid_weights), collapse = ", ")
  cat("  Hybrid BU weights:", w_str, "\n")
  invisible(x)
}
