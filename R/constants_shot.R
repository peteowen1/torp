# Shot Model v2 Constants (Dual-Track Kicker-Agnostic & Causal Kicker-Aware)
# ===========================================================================
# All tunable hyperparameters for torp's v2 shot outcome model (`R/shot_model_v2.R`).
# Tuned strictly on pre-2023 data (2021-2022) and validated on 2023-2026 expanding
# walk-forward OOS (2027 season strictly frozen).

#' @keywords internal
SHOT_V2_GOAL_WIDTH <- 6.4

#' @keywords internal
SHOT_V2_BEHIND_TOTAL_WIDTH <- 19.2

#' Prior SD for Gameweek-by-Gameweek Newton-IRLS player random effects (log-odds).
#' Tuned strictly on 2022 OOS (grid 0.10..0.26 -> optimum 0.16).
#' @keywords internal
SHOT_V2_IRLS_TAU <- 0.16

#' Position-level prior Fisher precision for causal position cold-start shrinkage.
#' @keywords internal
SHOT_V2_POS_PRIOR_PREC <- 60.0

#' Online Extended Kalman Filter annual carryover and annual drift variance.
#' @keywords internal
SHOT_V2_KF_RHO <- 0.90

#' @keywords internal
SHOT_V2_KF_Q_YR <- 0.008

#' Two-Horizon Exponential Decay half-lives in days (fast form vs slow career class).
#' @keywords internal
SHOT_V2_EWMA_FAST_DAYS <- 90.0

#' @keywords internal
SHOT_V2_EWMA_SLOW_DAYS <- 900.0

#' Multilevel context-specific shrinkage SD (set-shot vs open-play, long vs short, L vs R).
#' @keywords internal
SHOT_V2_CTX_TAU <- 0.10

#' Expected-points GOAE prior SD (points per shot).
#' @keywords internal
SHOT_V2_PTS_TAU <- 0.28

#' Rookie cold-start exponential decay scale in prior shots (`exp(-n_prior / 15)`).
#' @keywords internal
SHOT_V2_ROOKIE_DECAY_SHOTS <- 15.0

#' 7-point Gauss-Hermite quadrature nodes (scaled by sqrt(2) for Z ~ N(0, 1))
#' and normalized weights (sum to 1).
#' @keywords internal
SHOT_V2_GH_Z <- c(
  -3.750439717725742, -2.366759410734541, -1.154405394739968,
   0.0,
   1.154405394739968,  2.366759410734541,  3.750439717725742
)

#' @keywords internal
SHOT_V2_GH_W <- c(
  0.000548268855972, 0.030757123967586, 0.240123178605012,
  0.457142857142857,
  0.240123178605012, 0.030757123967586, 0.000548268855972
)

#' Track A kicker-agnostic log-linear ensemble weights:
#' c(xgb_3cls, xgb_phys_offset, xgb_2stage)
#' @keywords internal
SHOT_V2_TRACK_A_WEIGHTS <- c(xgb_3cls = 0.40, xgb_phys_offset = 0.35, xgb_2stage = 0.25)

#' Track B full-info causal log-linear ensemble weights:
#' c(irls_gh7, xgb_3cls_offset, xgb_2stage_offset)
#' @keywords internal
SHOT_V2_TRACK_B_WEIGHTS <- c(irls_gh7 = 0.25, xgb_3cls_offset = 0.40, xgb_2stage_offset = 0.35)

#' Raw-chain contested / pressure event descriptions (strictly pre-shot).
#' @keywords internal
SHOT_V2_CONTESTED_DESCS <- c(
  "Spoil", "Contest Target", "Contested Knock On", "Hard Ball Get",
  "Hard Ball Get Crumb", "Ruck Hard Ball Get", "Tackle", "Mark Dropped",
  "Mark Fumbled", "Contested Mark", "Pack Mark (P)", "Pack Mark (O)",
  "Gather From Hitout", "Ball Up Call", "Centre Bounce", "Out of Bounds"
)
