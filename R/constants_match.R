# Match Prediction Model Constants
# ================================
# Constants for the match prediction GAM pipeline (xPoints / xScore diff /
# conversion / score diff / WP), in-play live WP scoring, and field-position
# zoning used by both the prediction model and PBP feature engineering.

# Win Probability Constants
# -------------------------

#' Final 5 minutes threshold (seconds remaining)
#' @keywords internal
WP_FINAL_5_MINS_SECONDS <- 300

#' Final 2 minutes threshold (seconds remaining)
#' @keywords internal
WP_FINAL_2_MINS_SECONDS <- 120

#' Score scaling factor for WP baseline model
#' @keywords internal
WP_SCORE_SCALING <- 20

#' Time scaling factor for WP baseline model
#' @keywords internal
WP_TIME_SCALING <- 15


# Field Position Constants
# ------------------------


# Match Model Constants
# ---------------------

#' Live Promoted AFL Match Prediction Model Version
#'
#' Stamped onto match predictions (`.format_match_preds()`), locked releases,
#' and blog/R2 exports (`format_predictions_blog()`, `predictions.parquet`) so
#' automated lineage verification (`verify_model_lineage.py`) can verify the
#' exact serving model without drift.
#'
#' Promoted from the AFL overnight autoresearch champion (`9959166c`,
#' `m2_huber_ortho_v7_epr` + `h3_late_season_shrink`) on top of the pure
#' sequential GAM (`MATCH_BLEND_WEIGHT = 1.0`) + margin recalibration baseline.
#' Verified on the locked untouched 2025-2026 AFLM holdout (`n = 430` binary /
#' `434` margin, trained strictly `<= 2024` with zero market inputs):
#' binary Log-Loss `0.529448 -> 0.517325` (`-0.012124`, season-round cluster
#' bootstrap `p = 0.0270`), Brier `0.179563 -> 0.174681`, Margin MAE
#' `25.936 -> 25.735`, cutting the Betfair Match Odds Closing gap by 52.1
#' percent (`+0.01522 -> +0.00729`, `n = 105`) while retaining Betfair
#' Handicap Closing edge (`-0.01168` vs market, `n = 102`).
#' @keywords internal
AFL_MATCH_MODEL_VERSION <- "torp_huber_ortho_v7"

#' GAM weight in the GAM/XGBoost Input Blend
#'
#' The published match prediction is `w * gam_pred + (1 - w) * xgb_pred` for
#' each of `tot_xscore`, `xscore_diff` and `score_diff`. Until 2026-08-11 the
#' `0.5` was a literal at three separate call sites -- `run_predictions_pipeline()`,
#' `fit_match_margin_calibration()` and `build_matchup_table()` -- so the
#' calibration sidecar that gates releases and the matchup table that prices
#' finals for the blog were each scoring a copy of production rather than
#' production itself.
#'
#' Set to 1.0 (pure GAM, XGBoost trained but unused in the blend) on
#' 2026-08-27 evidence: GAM-only beat every blend weight on three independent
#' measurements -- the original WS5 research (26.043 vs the 50/50 blend's
#' 26.198, monotonic improvement as GAM weight rose from 0.35 to 0.65), this
#' session's fresh OOF-fix validation on current data (GAM 25.757 vs blend
#' 26.201/26.192, best on every metric not just MAE), and a from-scratch
#' ensemble retest of a better-behaved XGB variant (still monotonically worse
#' the more XGB weight it carried). See FABLE-MATCH-MAE-PLAN.md and
#' torpverse/docs/NEXT-STEPS.md (2026-08-27) for the full evidence trail.
#' XGBoost is still trained (`.train_match_xgb()`/`train_step()` are unchanged)
#' since nothing downstream assumes its absence yet -- this only changes the
#' blend weight, not the architecture.
#' @keywords internal
MATCH_BLEND_WEIGHT <- 1.0

#' Whether to include collinear xrapm_diff in the XGBoost match model
#'
#' Gated off (`FALSE`): on 2024-2026 matches (n = 524), `xrapm_diff` is highly
#' collinear with `epr_diff` (r = 0.949) with a non-significant partial slope
#' (p = 0.88), and including it degraded strict OOS 2025-2026 MAE and log-loss.
#' Kept as an opt-in switch so the as-of xRAPM pipeline remains testable.
#' @keywords internal
MATCH_USE_XRAPM <- FALSE

#' Phase groupings for match model position columns
#' Maps lineup_position to broad phase categories
#' @keywords internal
MATCH_PHASE_MAP <- list(
  def = c("BPL", "BPR", "FB", "CHB", "HBFL", "HBFR"),
  mid = c("C", "WL", "WR", "R", "RR", "RK"),
  fwd = c("FPL", "FPR", "FF", "CHF", "HFFL", "HFFR"),
  int = c("INT", "SUB")
)

#' Position group aggregation map for match models
#' @keywords internal
MATCH_POS_GROUP_MAP <- list(
  backs         = c("BPL", "BPR", "FB"),
  half_backs    = c("HBFL", "HBFR", "CHB"),
  midfielders   = c("WL", "WR", "C"),
  followers     = c("R", "RR", "RK"),
  half_forwards = c("HFFL", "HFFR", "CHF"),
  forwards      = c("FPL", "FPR", "FF")
)

#' Individual field position codes for match models (18 on-field positions)
#' @keywords internal
MATCH_INDIVIDUAL_POS <- c(
  "BPL", "BPR", "FB", "HBFL", "HBFR", "CHB",
  "WL", "WR", "C", "R", "RR", "RK",
  "HFFL", "HFFR", "CHF", "FPL", "FPR", "FF"
)

#' Combined position map for match models (structural pairs/trios)
#' @keywords internal
MATCH_COMBO_POS_MAP <- list(
  CB   = c("CHB", "FB"),
  BP   = c("BPL", "BPR"),
  HBF  = c("HBFL", "HBFR"),
  W    = c("WL", "WR"),
  MIDS = c("C", "R", "RR"),
  HFF  = c("HFFL", "HFFR"),
  FP   = c("FPL", "FPR"),
  CF   = c("FF", "CHF")
)

#' Listed position map: the one position taxonomy in the codebase
#'
#' Collapses the 7 `position_group` values into 6 buckets by combining
#' MEDIUM_FORWARD and MIDFIELDER_FORWARD into `med_fwd`. Entries are vectors so
#' matching must use %in%, not ==.
#'
#' Used by BOTH the match-model position features and the EPR position centring
#' (`centre_epr_by_position()`). They keyed on different taxonomies until
#' 2026-07-29 -- features on this 6-way map, centring on raw `position_group`'s
#' 7 -- so the model's `med_fwd_diff` pooled two groups the ratings had already
#' been centred apart. One map now, via `.collapse_listed_position()`.
#'
#' The merge is a deliberate choice, not an approximation: the two forward
#' groups' 2026 EPR means do differ (-0.029 vs +0.157, t = 4.65), but the split
#' is a listed-position label rather than a role difference the model can act
#' on, and one taxonomy end-to-end is worth more than the separation.
#' @keywords internal
MATCH_LISTED_POS_MAP <- list(
  key_def  = "KEY_DEFENDER",
  med_def  = "MEDIUM_DEFENDER",
  midfield = "MIDFIELDER",
  med_fwd  = c("MEDIUM_FORWARD", "MIDFIELDER_FORWARD"),
  key_fwd  = "KEY_FORWARD",
  rucks    = "RUCK"
)

#' Collapse `position_group` onto the shared listed-position taxonomy
#'
#' The single place a `position_group` value becomes a bucket name. Anything
#' that groups players by listed position -- match features, EPR centring,
#' validation checks -- goes through here, so the taxonomy cannot drift apart
#' again by one caller being updated and another not.
#'
#' Unmapped non-NA values warn rather than abort: they are almost certainly a
#' new AFL position label, and blocking a rating rebuild over one is worse than
#' leaving those players ungrouped. But they must be visible -- silently
#' returning NA would drop a whole position out of centring while every
#' downstream check still passed.
#'
#' @param x Character vector of `position_group` values.
#' @return Character vector of bucket names; NA where `x` is NA or unmapped.
#' @keywords internal
.collapse_listed_position <- function(x) {
  lookup <- stats::setNames(
    rep(names(MATCH_LISTED_POS_MAP), lengths(MATCH_LISTED_POS_MAP)),
    unlist(MATCH_LISTED_POS_MAP, use.names = FALSE)
  )
  xc <- as.character(x)
  unmapped <- setdiff(unique(xc[!is.na(xc)]), names(lookup))
  if (length(unmapped) > 0) {
    cli::cli_warn(c(
      "{length(unmapped)} unmapped {.field position_group} value{?s}: {.val {unmapped}}",
      "!" = "Those players are left ungrouped. Add them to {.code MATCH_LISTED_POS_MAP}."
    ))
  }
  unname(lookup[xc])
}

#' All generated position column names for match model aggregation
#' @keywords internal
MATCH_POS_COLS <- c(
  names(MATCH_PHASE_MAP), names(MATCH_POS_GROUP_MAP), MATCH_INDIVIDUAL_POS,
  names(MATCH_COMBO_POS_MAP), names(MATCH_LISTED_POS_MAP), "other_pos"
)

#' Listed-position-group differential columns used as match-model features
#'
#' The one position taxonomy that enters the model. Positions convert EPR to
#' scoreboard points at genuinely different rates -- medium defenders at 0.46
#' against midfielders' 1.12, the only group differing from 1 after Bonferroni
#' (p = 0.0005, FABLE-DEFENDER-VALUE-PLAN.md §8.3) -- so splitting the team sum
#' lets the model weight them rather than treating a rating point as
#' position-agnostic.
#'
#' Measured contribution is real but small and not individually significant:
#' dMAE -0.026 alongside position-centred ratings, 95% CI `[-0.413, +0.358]`
#' (WS5, 2025-26 pooled). It is included because it makes the centring
#' MAE-neutral rather than a +0.121 cost, not because it stands alone.
#'
#' The 18 individual-position diffs are deliberately NOT features: at one
#' player per role per team they carry almost no between-team variation.
#' @keywords internal
MATCH_LISTED_POS_DIFF_COLS <- paste0(names(MATCH_LISTED_POS_MAP), "_diff")

#' Exponential decay half-life in days for match model time-weighting
#' @keywords internal
MATCH_WEIGHT_DECAY_DAYS <- 1000

#' Offset added to Haversine distance (metres) before log-transform
#' Prevents log(0) for home games and dampens the curve for short trips
#' @keywords internal
MATCH_LOG_DIST_OFFSET <- 10000

#' Default log-distance value when venue coordinates are missing
#'
#' Note the size: \code{exp(16) - MATCH_LOG_DIST_OFFSET} is about 8,900 km,
#' further than any real AFL trip (Perth to Brisbane is about 3,600 km, log
#' 15.1). It is a "far away" sentinel, not a neutral value, so a venue with no
#' coordinates reads as both teams travelling a very long way.
#' \code{.build_match_features()} therefore aborts when a COMPLETED match hits
#' it; only unplayed fixtures at a new venue fall back to this.
#' @keywords internal
MATCH_LOG_DIST_DEFAULT <- 16

#' Venues the \code{stadium_data} reference table has no row for
#'
#' Appended to the reference table by \code{.add_supplementary_grounds()}
#' wherever venue coordinates are looked up. Keyed on the name
#' \code{torp_replace_venues()} returns.
#'
#' Hands Oval (Bunbury, WA; AFL venue id CD_V2125) hosted North Melbourne home
#' matches in 2025 and 2026. Coordinates from Wikipedia (33.34611 S,
#' 115.64278 E) and australianfootball.com (-33.346205, 115.642993), which agree
#' to about 20 m; checked 2026-11-15. Remove the row once the reference table
#' carries the venue.
#' @keywords internal
MATCH_SUPPLEMENTARY_GROUNDS <- data.frame(
  venue     = "Hands Oval",
  Latitude  = -33.3461,
  Longitude = 115.6428,
  stringsAsFactors = FALSE
)

#' Earliest season with reliable TORP + xG data for match modelling
#' @keywords internal
MATCH_MIN_DATA_SEASON <- 2021

#' Earliest round in MATCH_MIN_DATA_SEASON with reliable data
#' @keywords internal
MATCH_MIN_DATA_ROUND <- 14


# XGBoost Training Constants
# --------------------------

#' Thread cap for every xgboost::xgb.train()/xgb.cv() call in match model
#' training (2026-07, reproducibility fix). XGBoost's `tree_method = "hist"`
#' is not deterministic across different thread counts even with a fixed
#' seed (confirmed empirically -- see docs/plans/FABLE-MATCH-MAE-PLAN.md §8)
#' -- left unset, a retrain on a machine/CI runner with a different core
#' count than whatever last built the shipped model can shift the resulting
#' trees for reasons unrelated to data or code changes. Matches
#' mgcv::bam()'s existing `nthreads = 4` convention used throughout
#' match_train.R.
#' @keywords internal
MATCH_XGB_NTHREAD <- 4L


# Team Elo Constants
# ------------------
# Feature added to the match model (2026-07, FABLE-MATCH-MAE-PLAN.md WS2/WS5
# "C6" candidate) -- a dynamic, results-based team-strength signal the
# player-rating-derived features (epr/psr/torp_diff) structurally lack.
# Hyperparameters tuned via grid search on pre-2025 data only (walk-forward,
# no leakage into the confirmation window): k in {15,20,30}, hga in
# {25,35,45}, carryover in {0.6,0.75,0.9}, scored on in-sample MAE of the
# resulting Elo-implied margin (honest since elo_pre is inherently
# point-in-time).

#' Elo update rate (K-factor)
#' @keywords internal
ELO_K <- 20

#' Elo home-ground advantage, in Elo points
#' @keywords internal
ELO_HGA <- 45

#' Elo season-boundary carryover (fraction of rating retained; 1 = no
#' regression to the 1500 mean, 0 = full reset)
#' @keywords internal
ELO_CARRYOVER <- 0.75

#' Elo starting rating, and the mean that season-boundary regression pulls
#' toward. A team with no rating history is given this value.
#' @keywords internal
ELO_INIT <- 1500

#' Floor on the margin-of-victory multiplier's denominator
#' (\code{0.001 * winner_elo_gap + 2.2}). The denominator reaches zero at a
#' winner rated 2200 points below the loser and the multiplier would then flip
#' the update's sign; that gap is unreachable at \code{ELO_K = 20}, so the
#' floor only makes the guard explicit.
#' @keywords internal
ELO_MOV_DENOM_MIN <- 0.1


# xScore Team Power Rating Constants
# ----------------------------------
# Replaces the win-based Elo above as the match model's team-strength feature
# (2026-07-28, FABLE-MATCH-FEATURES-PLAN.md WS1/WS1b). Lives in POINTS space and
# updates on expected-score margin error rather than win/loss -- see
# xscore_rating.R for the full rationale and measured evidence.
#
# k was selected by an expanding-window tuner over {0.04,...,0.24} that chose
# each test season's value using strictly prior seasons only; 0.08 is the value
# chosen for the 2025 test season, i.e. fitted on 2021-2024. It is deliberately
# NOT the value 2026 preferred (0.06), which would be tuned on a window it is
# then scored on. Do not "update" this to a later season's preference without
# moving the evaluation window too.

#' xScore rating update rate, in points of rating per point of prediction error
#' @keywords internal
XRATING_K <- 0.08

#' xScore rating home-ground advantage, in points of expected margin
#' @keywords internal
XRATING_HGA <- 8

#' xScore rating season-boundary carryover (fraction retained; 0 = full reset
#' to the league-average 0)
#' @keywords internal
XRATING_CARRYOVER <- 0.75


# Margin Recalibration Constants
# ------------------------------
# Post-hoc scaling of the blended match-model margin prediction (2026-07,
# FABLE-MATCH-MAE-PLAN.md WS1 "V1a" -- a leak-safe expanding-window slope
# fit on temporal-holdout OOS predictions). Mirrors the WP calibration
# sidecar pattern (wp_calibration.rds): fit once per retrain, applied at
# serve time with an identity (b=1) fallback when absent or when there's
# insufficient OOS history.

#' Minimum OOS history MATCH count required before fitting a real
#' recalibration scale (below this, use the identity fallback b=1 -- matches
#' WS1's cold-start guard). Compared against
#' \code{fit_match_margin_calibration()}'s \code{n_oos}, which is a match
#' count (that function's underlying \code{team_mdl_df} is long -- two rows
#' per match -- so it halves the raw OOS row count before comparing here).
#' @keywords internal
MATCH_RECAL_MIN_N <- 30

#' Safe band for the fitted margin recalibration slope AND the raw (pre-
#' calibration) rolling-OOS margin slope -- a production retrain aborts if
#' either leaves this band (mirrors the WP temporal slope gate). Chosen per
#' FABLE-MATCH-MAE-PLAN.md's expected end-state (slope 0.93-1.05 was the
#' target; widened slightly for a release gate vs. a research target).
#' @keywords internal
MATCH_MARGIN_SLOPE_GATE <- c(0.85, 1.10)


# Directed Matchup Table Constants
# ---------------------------------
# build_matchup_table() (torp#108) fabricates hypothetical fixture rows for
# every (host, visitor, venue-tier) combination and scores them with the
# real GAM+XGBoost match model. Only `days_rest_diff_fac` (the ROUNDED
# DIFFERENCE between the two teams' days_rest) is a model feature -- no
# formula uses raw days_rest.x/.y -- so any constant works numerically as
# long as it is EQUAL for both teams (days_rest_diff = 0). The value below
# is chosen only for documentation/plausibility (a finals matchup is never a
# season-opener), not because its magnitude affects predictions.

#' Assumed days' rest for BOTH teams in a fabricated matchup-table row
#'
#' A "sensible GF-era constant" (torp#108): the historical gap from a
#' Preliminary Final to the Grand Final under standard AFL finals scheduling.
#' Applied symmetrically (both host and visitor), so it only ever produces
#' \code{days_rest_diff_fac = "0"} -- the actual number is cosmetic.
#' @keywords internal
MATCHUP_TABLE_DAYS_REST <- 13

#' `daily-ratings-predictions.yml`'s `schedule:` cron entries (torp#190)
#'
#' One row per cron line in that workflow's `on.schedule` block, as
#' `(wday, hour)` in UTC (`wday`: 0 = Sunday .. 6 = Saturday, matching
#' \code{POSIXlt$wday}). Backs `.matchup_next_scheduled_run()`'s decision
#' about whether a still-missing team list is routine (a later run will
#' retry before kickoff) or the real failure `build_matchup_table.R`'s
#' pre-game schedule exists to catch.
#'
#' A flat "N hours is always safe" threshold was tried first and was wrong:
#' the gaps between these four runs are NOT uniform (Fri->Sat is 18h, but
#' Sun->the following Thu is 102h -- there is no run at all on Mon/Tue/Wed),
#' so a single number either misses the routine case or, worse, treats the
#' Sunday run as "safe" for a Monday fixture that nothing will check again
#' until Thursday. AFL schedules real games on that gap every year (Easter
#' Monday, ANZAC Day) -- exactly the recurring midweek exception
#' `team_rapm_asof.R`'s day-of-week logic already has to account for
#' elsewhere. Hardcoded rather than parsed from the YAML: if the schedule
#' changes, this must be updated by hand, and the tests pin these values so
#' a drift shows up as a test failure instead of a silent gap.
#' @keywords internal
MATCHUP_TABLE_CRON_SCHEDULE <- list(
  c(wday = 4, hour = 6),   # Thu 06:00 UTC
  c(wday = 5, hour = 6),   # Fri 06:00 UTC
  c(wday = 6, hour = 0),   # Sat 00:00 UTC
  c(wday = 0, hour = 0)    # Sun 00:00 UTC
)

#' Fallback margin spread for finals win probabilities (torp#252)
#'
#' Used by `.finals_win_from_margin()` only when `.heldout_margin_sigma()`
#' cannot size the spread from the locked pre-game predictions (load failure,
#' or under 100 completed matches). Measured spreads, all in points:
#' \itemize{
#'   \item 32.4: held-out SD of locked predictions' errors, 1,062 completed
#'     matches 2021-2026; 32.3 over the 1,006 home-and-away ones
#'     (2026-10-11).
#'   \item 33.5: the sigma that minimised log-loss on home-and-away matches,
#'     and 33.1 in the torp 1.9.2 run (torp#247 write-up).
#'   \item 30.9: in-sample training residuals, the overconfident value #252
#'     replaced.
#' }
#' 33 sits at the out-of-sample end on purpose: a fallback should err toward
#' less confident probabilities. Pete chose it 2026-10-11.
#' @keywords internal
FINALS_MARGIN_SIGMA_FALLBACK <- 33

#' First season whose `predictions` rows were locked live at kickoff
#'
#' The 2021-2025 `predictions_<season>` files were written on 2026-04-12 by
#' models trained on those same seasons, so their errors are hindsight. For
#' seasons before this one, the honest `backfill_predictions_<season>` files
#' (regenerated round by round with no future data; torpverse
#' `docs/plans/HONEST-BACKFILL-2021-2025.md`) are the out-of-sample record.
#' Same cut-off as `LIVE_LOCK_FIRST_SEASON` in torpdata's
#' `scripts/build_blog_data.R`.
#' @keywords internal
LIVE_LOCK_FIRST_SEASON <- 2026L


# Joint Off/Def + Interstate/Venue Ridge Team Strength Constants
# --------------------------------------------------------------
# OOS-validated defaults (tuned strictly <= 2023, verified one-shot OOS
# 2024-2026 n = 650, 2027 frozen): delivers -0.167 MAE (p = 0.004) /
# -0.00503 Win LL (p = 0.003) on top of full Prod v7, winning all 3 OOS
# seasons on MAE & LL, plus -0.617 Total MAE (p = 0.0044) vs weather-only.
#' Whether the production Huber-Ortho match pipeline uses Joint Off/Def +
#' Interstate/Venue Ridge (`fit_afl_joint_team_strength()`) instead of legacy
#' margin-only two-horizon Ridge (`fit_afl_ridge_xscore()`).
#' @keywords internal
MATCH_USE_JOINT_RIDGE <- TRUE
JOINT_TEAM_XSCORE_WEIGHT <- 1.0
JOINT_TEAM_HALFLIFE_DAYS <- 150
JOINT_TEAM_LAMBDA <- 0.5
JOINT_TEAM_LAMBDA_VENUE <- 2.0
JOINT_TEAM_LAMBDA_COV <- 0.1
JOINT_TEAM_WINDOW_DAYS <- 1460
JOINT_TEAM_FAST_HALFLIFE_DAYS <- 42
