# Per-game player stat forecasting helpers
# ========================================
# Forecasts expected per-game box-score counts for named players from Bayesian
# stat ratings (per-80-minute rates) multiplied by conditional time on ground
# (`cond_tog_rating`), with explicit named-sub override (`SUB -> 0.33`).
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

#' Forecast per-game player box-score stats from stat ratings
#'
#' Computes expected per-game stat counts for players by multiplying each
#' player's per-full-game Bayesian stat rating (\code{<stat>_rating}) by their
#' conditional time on ground (\code{cond_tog_rating}), overriding named
#' substitutes (\code{lineup_position == "SUB"}) to \code{sub_tog} (default
#' \code{0.33}) and emergencies (\code{"EMERG"}) to \code{0}.
#'
#' Refuses unconditional \code{pred_tog} (from \code{torp_ratings}, which
#' includes squad-selection probability) so named-player forecasts are never
#' silently deflated.
#'
#' @param skills A data.frame or data.table of player stat ratings (e.g. from
#'   \code{\link{load_player_stat_ratings}}) containing \code{player_id},
#'   \code{cond_tog_rating}, and \code{<stat>_rating} columns.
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
#'
#' @return A \code{data.table} carrying identifier columns, \code{exp_tog},
#'   and one \code{pred_<stat>} column per available stat.
#' @export
forecast_player_stats <- function(skills,
                                  stats = STAT_PRED_CORE_STATS,
                                  lineup = NULL,
                                  sub_tog = STAT_PRED_SUB_TOG,
                                  default_tog = 0.80) {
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

  dt <- data.table::copy(data.table::as.data.table(skills))

  # Resolve conditional TOG; explicitly reject unconditional pred_tog-only frames
  tog_col <- intersect(c("cond_tog_rating", "cond_tog_skill"), names(dt))[1]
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
  dt[, exp_tog := exp_tog]

  # Multiply per-full-game stat ratings by conditional expected TOG
  rcols <- paste0(stats, "_rating")
  avail <- rcols %in% names(dt)
  if (!any(avail)) {
    cli::cli_abort("No matching {.code <stat>_rating} columns found in {.arg skills} for requested stats.")
  }
  if (any(!avail)) {
    cli::cli_warn("Stat rating columns not found (skipped): {paste(stats[!avail], collapse = ', ')}")
  }

  pred_cols <- character(0)
  for (st in stats[avail]) {
    rc <- paste0(st, "_rating")
    pc <- paste0("pred_", st)
    dt[, (pc) := pmax(as.numeric(get(rc)), 0) * exp_tog]
    pred_cols <- c(pred_cols, pc)
  }

  id_cols <- intersect(
    c("player_id", "player_name", "season", "round", "match_id", "team",
      "pos_group", "lineup_position"),
    names(dt)
  )
  dt[, c(id_cols, "exp_tog", pred_cols), with = FALSE]
}
