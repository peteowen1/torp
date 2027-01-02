# Player Rating Constants
# =======================
# Constants for player rating composition: EPR (Expected Possession Rating),
# EPV (Expected Possession Value) component weights, PSR (Player Skill Rating),
# TORP blending weights, WP credit allocation, stat-rating estimation, and
# position-based TOG (time on ground) priors.

# EPR (Expected Possession Rating) System Constants
# -------------------------------------------------

#' Decay factor (in days) for PBP-level game recency weighting in add_epv_vars()
#' @keywords internal
EPV_WEIGHT_DECAY_DAYS <- 365

#' Decay factor (in days) for receiving component weighting
#' @keywords internal
EPR_DECAY_RECV <- 273

#' Decay factor (in days) for disposal component weighting
#' @keywords internal
EPR_DECAY_DISP <- 630

#' Decay factor (in days) for spoil component weighting
#' @keywords internal
EPR_DECAY_SPOIL <- 523

#' Decay factor (in days) for hitout component weighting
#' @keywords internal
EPR_DECAY_HITOUT <- 545

#' Default decay factor (in days) — legacy alias for backwards compatibility
#' @keywords internal
EPR_DECAY_DEFAULT_DAYS <- EPR_DECAY_RECV

#' Off-season inactivity grace period (days) for EPR decay weighting
#'
#' Healthy AFL Round 1 off-season returners (140-210d gap, n = 1,031 in the
#' 2021-2026 leak-free OOS bake-off) lose zero skill; ungraced exponential
#' inactivity decay actively hurt Off-Season Next-10 RMSE (+0.0039), whereas a
#' ~150-day (148.9d) off-season grace period won >=180d and true >=240d layoffs
#' (-0.0185 N10 RMSE, R2 0.1643 -> 0.1777). Applied to each player's inactivity
#' gap since their most recent match (`days_eff = (t_last - t_j) +
#' pmax(0, (date_val - t_last) - grace_days)`), preserving within-career recency
#' weighting while eliminating phantom off-season shrinkage and decaying true
#' injury layoffs (>= 240d) cleanly toward the prior.
#' @keywords internal
EPR_GRACE_DAYS <- 150

#' Peak age (years) for the AFL longitudinal concave age curve
#'
#' Fitted strictly leak-free within-player on 2021-2023 (`torp_value_p80`) and
#' validated one-shot OOS on 2024-2026:
#' `mu_age(a) = -c_young * max(0, a_peak - a)^2 - c_old * max(0, a - a_peak)^2`.
#' Applied strictly as an ADDITIVE delta `mu_age(a_now) - mu_age(a_last)` —
#' never age-detrended EMA under Bayesian shrinkage (which double-penalizes
#' 35+ veterans by +1.44..+1.58 pts).
#' @keywords internal
TORP_AGE_PEAK <- 25.1

#' Pre-peak quadratic curvature for the AFL longitudinal concave age curve
#' (OOS bake-off: 0.070005, stored at 4 d.p. for JSON manifest round-trip parity)
#' @keywords internal
TORP_AGE_C_YOUNG <- 0.0700

#' Post-peak quadratic curvature for the AFL longitudinal concave age curve
#' (OOS bake-off: 0.044464, stored at 4 d.p. for JSON manifest round-trip parity)
#' @keywords internal
TORP_AGE_C_OLD <- 0.0445

#' Loading factor for TORP calculations
#' @keywords internal
EPR_LOADING_DEFAULT <- 1.0000


#' Prior games constant for hitout ratings
#' @keywords internal
EPR_PRIOR_GAMES_HITOUT <- 3.0000

# NOTE: these scale constants must stay ABOVE the EPR_PRIOR_RATE_* definitions
# that reference them. R sources a package file top to bottom, so defining them
# later gives 'object not found' at build time, not a runtime surprise.
#' Points-scale calibration for the EPV/EPR family
#'
#' One rating point should mean one scoreboard point. Measured on 1121 matches
#' (one row per match; team rows are mirrored pairs that double n without
#' adding information), regressing actual margin on the team rating difference:
#' EPR converted at 0.919 `[0.842, 0.996]` and PSR at 1.579 `[1.443, 1.715]`.
#' A nominal 0.5/0.5 TORP blend was therefore ~37/63 in scoreboard terms.
#'
#' Applied at the VALUE layer so it flows into the rating, per Pete
#' 2026-07-29 -- the same principle as the level fix. `new = slope * old`, so
#' EPV shrinks ~8% and PSV grows ~58%.
#'
#' \strong{This cannot be validated by match MAE, by construction.} A linear
#' rescale of a feature is a no-op for the model: the GAM absorbs it into its
#' coefficient and XGBoost splits are monotone-invariant. The change is about
#' what a published number MEANS, not about prediction.
#'
#' Caveat recorded because it bounds how much the constant is worth: the slope
#' wanders by season (EPR 0.87-1.02 excluding a thin 2021 at 0.579; PSR
#' 1.26-1.80). A single global constant is a deliberate simplification --
#' per-season calibration would be fitting noise.
#' @keywords internal
EPV_POINTS_SCALE <- 0.919

#' Use per-channel points scaling under v2 as well as v3
#'
#' \code{EPV_POINTS_SCALE} is ONE global factor for all four v2 channels, and
#' one factor cannot make each channel read one point per unit when they convert
#' at very different rates. Raw v2 \code{epv} conserves to margin at only
#' \strong{0.4778} as a result; the fitted per-channel EPR-layer scales are
#' recv 0.870, disp 0.502, spoil 2.892, hitout 4.033, and applying them takes
#' conservation to 1.0000.
#'
#' \strong{Correction 2026-08-06.} An earlier version of this note quoted
#' 0.893 / 1.556 / 0.344 as "the v2 frame". Those are the \emph{v3 ship} frame's
#' RAW-layer scales and do not belong here. v2's own raw-layer fit is
#' recv 0.611, disp 0.552, spoil \strong{-0.481} -- and that negative is real,
#' matching the long-recorded v2 contest coefficient of -0.41 (t -10.47).
#' \strong{It also means the raw-layer calibration cannot be applied to v2 as
#' fitted}: multiplying the spoil channel by a negative flips its sign, so a
#' spoil would subtract value from a player. Raw-layer calibration on v2 needs
#' that channel fixed or bounded first.
#'
#' \code{TRUE} makes \code{centre_epv_by_position()} read
#' \code{EPV3_POINTS_SCALE} regardless of engine, so the v2 channels get their
#' own factors. The name says v3 for historical reasons; the vector is engine
#' agnostic and \code{lbl} already maps all four v2 channels onto it.
#'
#' \strong{Set \code{EPR_PRIOR_RATE_*} to match.} Shrinkage pulls toward those
#' priors, so scaling a channel without scaling its prior changes the amount of
#' shrinkage rather than just the units -- the same coupling
#' \code{EPV_POINTS_SCALE} already documents.
#' @keywords internal
EPV_PER_CHANNEL_POINTS_SCALE <- FALSE

#' Which EPV engine computes the channels
#'
#' \strong{\code{"v4"} is the only engine.} \code{v2} (box-score weights plus
#' a chain-derived part) and \code{v3} (the chain-native rebuild, see
#' \code{../docs/plans/EPV-V3-CHAIN-NATIVE.md}) were removed on 2026-11-16,
#' ten weeks after v4 was published; git history keeps them. The constant
#' stays because it is the first entry of \code{.rating_defining_constants()}
#' and is stamped on every player-game frame.
#'
#' \code{v4} is the Net Points ledger (\code{build_net_points()} under
#' \code{credit = "difficulty"} with stoppages allocated): every player-match
#' sums, across a match, to the margin. Three channels to start -- own acts,
#' won back, pools -- carried in the \code{disp / recv / spoil} columns so EPR's
#' plumbing is unchanged; \code{hitout} is zero. See
#' \code{../docs/plans/EPV-V4-CREDIT-RULES.md}.
#'
#' \code{create_player_game_data()} refuses any other value.
#' @keywords internal
EPV_ENGINE <- "v4"

#' Units factor on the finished v4 EPR: shrunk points to margin points
#'
#' The EPR shrink pulls every player toward a prior, which is right for
#' prediction and shrinks the rating's amplitude relative to scoreboard margin.
#' Historically set to 2.40 while v4 frames still carried v2's legacy
#' \code{EPV_POINTS_SCALE = 0.919} multiplier (review B56). After removing the
#' legacy 0.919 multiplier from v4 channels, recalibrated on 2024-2026 matches
#' (n = 544) to \code{2.30} so team-level \code{epr_diff -> margin} slope stays
#' at ~1.00 (0.998).
#' @keywords internal
EPR_UNITS_SCALE_V4 <- 2.30

#' How v3 distributes contest debits whose loser chains never names
#'
#' \strong{No longer read by anything (2026-11-16).} Its only reader,
#' \code{compute_aerial_credit()}, was removed with the v3 engine. It stays
#' because it is in \code{.rating_defining_constants()}, so removing it would
#' change the published manifest; it goes in the next rating vintage. The
#' record below is kept.
#'
#' Chains names the beaten aerial opponent in only ~12% of contests -- never
#' when the attack retains, and only when a \code{Contest Target} row happened to
#' be logged when the defence wins. So ~86% of the contest credit mass carries a
#' debit with no name on it, and it has to go somewhere or the channel becomes
#' upside-only.
#'
#' Five rules were measured against each other (\code{epv3_compare_alloc.R},
#' 2026-08-03, 57,145 player-games). \code{team} wins and is the default.
#'
#' \tabular{lrrrrr}{
#'   \tab \strong{none} \tab \strong{contested} \tab \strong{wide} \tab \strong{team} \tab \strong{ledger} \cr
#'   cor contested_marks \tab  0.451 \tab -0.165 \tab  0.242 \tab  0.440 \tab  0.027 \cr
#'   cor spoils          \tab  0.576 \tab -0.046 \tab  0.238 \tab  0.582 \tab  0.001 \cr
#'   cor disposals       \tab  0.104 \tab  0.123 \tab -0.114 \tab  0.073 \tab  0.163 \cr
#'   \strong{r year-over-year} \tab 0.819 \tab 0.490 \tab 0.578 \tab \strong{0.819} \tab 0.485 \cr
#'   conserves           \tab  no    \tab  yes   \tab  yes   \tab  yes   \tab  yes   \cr
#' }
#'
#' \describe{
#'   \item{\code{team}}{Equal share across every player who appeared for the
#'     losing team. Makes no claim about WHICH opponent was beaten, only that the
#'     team was -- so it cannot reorder players within a team, which is the
#'     distortion every exposure-weighted rule introduced in one direction or the
#'     other. Conserves exactly and is the most repeatable.}
#'   \item{\code{prorata}}{Weight by aerial exposure in the zone. Rejected: the
#'     contested-only base is nearly a win count and INVERTS the channel (Harris
#'     Andrews, the best intercept defender in the competition, reads -284), and
#'     the wide base charges mark-and-kick rebounders for duels they never
#'     entered (Caleb Daniel -202).}
#'   \item{\code{none}}{Leave it unallocated. Scores as well as \code{team}
#'     but the channel becomes upside-only and it does not conserve -- 153,428
#'     points of debit simply vanish.}
#'   \item{\code{ledger}}{Weight by the player's OWN recorded one-on-one losses
#'     from the AFL API. Theoretically the best key and it is why the API dig
#'     happened -- \strong{but measurement rejected it.} Its near-zero
#'     correlations looked at first like "measures ability, not volume"; the
#'     persistence test says otherwise, at r = 0.485 year-over-year against
#'     \code{team}'s 0.819. Netting a player's wins against his own losses
#'     cancels most of the signal and leaves noise. Kept implemented because the
#'     reasoning was sound and only the data settled it.}
#' }
#' @keywords internal
EPV_CONT_LOSS_ALLOC <- "team"

#' How many channels v3 splits EPV into: 4 (default) or 3
#'
#' \strong{No longer read by anything (2026-11-16).} It only shaped the v3
#' channel assembly and v3's hitout prior, both removed with the v3 engine. It
#' stays because it is in \code{.rating_defining_constants()}, so removing it
#' would change the published manifest; it goes in the next rating vintage. The
#' record below is kept.
#'
#' Pete's original framing was "3 subsections, maaaybe 4". Both are built.
#'
#' \code{4} keeps aerial contests and stoppage contests apart:
#' \code{recv / disp / cont_aerial / cont_stop}. \code{3} merges the two contest
#' channels into one: \code{recv / disp / cont}.
#'
#' \strong{The merge does not change \code{epv_adj} at all} -- the total is the
#' same sum either way. The entire difference is in EPR aggregation, because each
#' channel carries its own \code{EPR_DECAY_*}, \code{EPR_PRIOR_GAMES_*} and
#' \code{EPR_PRIOR_RATE_*}, so merging changes the decay and Bayesian shrinkage a
#' ruckman's stoppage value receives. That is the question, and it is why this
#' cannot be settled by looking at the columns.
#'
#' The prior evidence favours keeping them apart, but it is an argument rather
#' than a result: \code{cor(cont_aerial, cont_stop) = 0.004} (orthogonal, so
#' merging loses information rather than removing duplication), and
#' \code{cont_stop} is a ruck channel -- sd 1.480 for rucks against 0.112-0.504
#' everywhere else, versus \code{cont_aerial}'s 2.57 across the board. Merged, a
#' ruck's stoppage signal is swamped by a channel five times its size.
#'
#' Under \code{3}, the \code{hitout} slot is zeroed and
#' \code{EPR_PRIOR_RATE_HITOUT} goes to 0 so the empty slot contributes exactly
#' zero rather than shrinking toward a non-zero prior.
#'
#' \strong{Currently 4 on UNTUNED evidence, and under active comparison.} The
#' untuned gate favoured 4 on RMSE (32.535 vs 32.704), bits (0.2448 vs 0.2389),
#' Brier and tips, with MAE tied (+0.0057, CI spanning zero). The mechanism is
#' understood: merging buries \code{cont_stop}, the most predictive channel per
#' sd in the whole rating (+5.73 points of margin per sd, coefficient 9.60),
#' inside \code{cont_aerial}, which is fully redundant (-0.06 per sd, p = 0.954).
#'
#' \strong{Set to 4 on 2026-08-18.} The optimiser run that was to settle this
#' NEVER COMPLETED -- `epv3_optimiser.txt` checkpointed "1 of 4 arms" on
#' 2026-08-03 and stopped partway into the second, so no 3-channel arm was ever
#' optimised and the value sat at 3 on no completed evidence while this very
#' docstring said "Currently 4". Reconciled to 4, which every finished piece of
#' evidence supports: the untuned gate (RMSE, bits, Brier, tips; MAE tied), the
#' orthogonality (cor 0.004, so merging destroys information rather than removing
#' duplication), and a direct re-measurement on 2026-08-18 -- ruck reads t = 4.39
#' standalone and t = 0.13 once merged.
#'
#' \strong{Read those two numbers with their source attached.} They come from
#' \code{epv3_calibrate_final.R}, whose build is 3-channel-oriented and whose
#' priors differ from the shipping structure. The later same-day run under the
#' actual shipping constants (\code{epv3_calibrate_4ch.R}, output
#' \code{data-raw/outputs/epv3_calibrate_4ch.txt}) re-measures ruck standalone at
#' \strong{t = 1.78, 1.3 percent of variance} -- below that script's own
#' absolute-t-of-2 identifiability bar, which files ruck under "NOT JUDGED, no
#' identifiable signal" and returns "VERDICT: MET (on 2 identifiable
#' channels)". So the case
#' for 4 does NOT rest on ruck being individually identifiable; it rests on
#' orthogonality (cor 0.004) and on the merge burying rather than combining the
#' signal. Anyone revisiting this should start from the 4ch output, not from the
#' 4.39 above, which is the more favourable of two measurements.
#'
#' The decisive practical point: a merged channel at t = 0.13 has no measurable
#' points-per-unit, so step 6's calibration CANNOT pass while 3 is set. Finishing
#' the optimiser is still worth doing -- it tunes decay and shrinkage per arm --
#' but it cannot change the burial mechanism, only how much each arm is helped.
#' \strong{But that comparison is not yet fair.} Both arms inherited decay and
#' shrinkage priors tuned for v2's box-score channels, and the 3-channel arm
#' inherits parameters shaped around a 4-channel structure. The optimiser
#' (\code{epv3_optimise_epr.R}) re-runs 3-vs-4 with each structure tuned on its
#' own terms, which is the only version of this comparison worth deciding on.
#' @keywords internal
EPV3_CHANNELS <- 4L

#' Per-channel points constants (1 unit = 1 point of margin)
#'
#' \strong{All 1 under v4, and only read when
#' \code{EPV_PER_CHANNEL_POINTS_SCALE} is on.} v4 is already in margin points.
#' The calibrated values below were v3's (\code{1.650438 / 1.421199 / 0.337485
#' / 1.659480}); they were chosen by a \code{.epv3_points_scale(engine)} helper
#' that was removed with the v3 engine on 2026-11-16. The constant stays
#' because it is in \code{.rating_defining_constants()}. The history below is
#' kept as the record of how v3's scale was fitted.
#'
#' v3's channels are separately calibrated, replacing the single global
#' \code{EPV_POINTS_SCALE}.
#'
#' \strong{Fitted 2026-08-03 but deliberately NOT applied yet:}
#' \code{c(recv = 0.5969, disp = 0.6095, cont_aerial = 0.2656, cont_stop = 1.7680)}
#' (\code{epv3_calibrate_points.R}; the refit returns 1.0000 on every channel, so
#' the constants are what they claim). Left at 1 so the match-model gate compares
#' \emph{engines} with one variable moving, not engine-plus-rescale. Applying
#' them also requires threading each constant into its \code{EPR_PRIOR_RATE_*}
#' twin, exactly as \code{EPV_POINTS_SCALE} is -- \code{.bayesian_shrink()} adds
#' \code{prior_games * prior_rate} after the value, so a scaled channel with an
#' unscaled prior leaves EPR a blend of the two.
#'
#' \strong{The headline finding, which is not what was hoped for.} In raw EPV
#' units the contest channel carries 15.7% of variance; converted to margin
#' points it carries \strong{3.3%}, because a unit of contest is worth 0.27
#' points against a unit of disposal's 0.61. Contest value is real and much
#' larger than v2 allowed, but it converts to scoreboard margin at less than half
#' the rate possession value does. Equal thirds and "1 unit = 1 point" are not
#' simultaneously achievable, and per Pete's call the points constraint wins.
#'
#' \code{cont_stop} converts at 1.77 -- the highest of the four -- so calibration
#' would AMPLIFY the ruck channel 1.77x and take it from 0.5% to 4.6% of
#' variance.
#'
#' \strong{Prior warning.} Per-channel constants were tried on the v2 structure
#' on 2026-07-30 and failed: they reshuffled 5 of the served top 20, NARROWED
#' defender spread and dragged every position's thin-evidence quartile down
#' ~0.25. Under v3 this is the natural move, but it is a re-test, not a given,
#' and those are the three symptoms to look for.
#' \strong{FITTED AND APPLIED 2026-08-04}, on the structure that ships: 3
#' channels, raw contest merge, contest not standardised, ledger stoppage term,
#' measured shrinkage. Refitting was not optional -- a points constant is only
#' valid for the structure it was fitted on, and every one of those changed.
#'
#' Verified by REBUILD, not analytically, and iterated to a fixed point
#' (\code{epv3_verify_shipping_constants.R}): \strong{recv 1.00002, disp
#' 1.00016, contest 0.99599} -- worst residual 0.4%.
#'
#' \strong{Do not chase that last 0.4%.} The contest coefficient carries a
#' standard error of roughly 87% of itself (t 1.12), so 0.4% is orders of
#' magnitude below its own noise floor; earlier iterations oscillated between
#' 0.989 and 1.016 for exactly that reason. Two real causes:
#' \itemize{
#'   \item \code{adjust_epv_for_opponents()} is NOT linear in one channel -- it
#'     forms \code{.abs_total} as a sum of \code{abs()} ACROSS channels, so
#'     scaling channels by factors as different as 3.34 / 2.61 / 0.53 shifts the
#'     denominator. "Scaling a channel scales its rating by exactly k" is an
#'     approximation here, not an identity.
#'   \item contest value barely predicts team margin at all, which is a property
#'     of the game rather than a defect -- see \code{EPV3_CHANNELS} and
#'     \code{docs/reference/EPV-VALUE-ANATOMY.md} §5.
#' }
#'
#' \strong{Provenance, corrected 2026-08-19 -- these are the CALIBRATED
#' four-channel constants, and calibration is the whole point of them.} They are
#' the measured points of margin per unit of each channel, section A of
#' \code{data-raw/outputs/epv3_calibrate_4ch.txt}. Applied, every identifiable
#' channel reads 1.000 (0.99987 recv, 1.00047 disp, 1.00180 ruck) -- which is
#' what "1 unit = 1 point of margin" means and what makes an EPV total
#' interpretable as points.
#'
#' \strong{What was shipped first, and why it was wrong.} The values
#' 3.7557 / 2.5196 / 0.3870 / 1.8557 went live on 2026-08-18. They came from
#' \code{ws30_epv3_4ch_gate.R} (in the SIBLING torpmodels repo, which is why a
#' torp-only search cannot find it), which fits its own scale inside the v3 arm
#' and evaluates that arm -- so the numbers were defensible as the ones the
#' +0.1913 dMAE result was produced with. But they are 2.3x and 1.8x the
#' calibrated values on the two channels carrying ~99% of the variance, so
#' every published EPV total came out roughly double: the season leader read
#' 668.5 points of margin where the calibrated scale gives about 332. Pete
#' caught it by eye off the live leaderboard -- "highest should be like 300
#' maybe" -- after internal checks passed, because the site and the blog posts
#' were built from the same wrong numbers and agreed with each other.
#'
#' The lesson worth keeping: a scale chosen for predictive performance is not
#' automatically a scale in the stated units. If this constant is ever retuned,
#' the test is section B reading 1.000, not the gate's dMAE.
#'
#' The previous values (3.3413 / 2.6078 / 0.5226 / 1) matched NEITHER
#' calibration on disk -- provenance nobody could reconstruct, which is why it
#' is written down now. cont_stop was 1 because the 3-channel merge left the
#' ruck slot inert; under 4 channels it is a live channel and carries 1.8557.
#' @keywords internal
EPV3_POINTS_SCALE <- c(recv = 1, disp = 1, cont_aerial = 1, cont_stop = 1)

#' Which EPV channel maps onto which entry of EPV3_POINTS_SCALE
#'
#' The v3 scale vector is named for v3's channels, but the mapping is
#' engine-agnostic -- \code{EPV_PER_CHANNEL_POINTS_SCALE} uses it for v2's four
#' channels too. Named once here because every site that scales EPV into points
#' needs the identical mapping, and a second hand-written copy is how
#' \code{get_player_game_ratings()} drifted from the published pipeline.
#' @keywords internal
EPV_CHANNEL_SCALE_KEYS <- c(epv_recv = "recv", epv_disp = "disp",
                            epv_spoil = "cont_aerial", epv_hitout = "cont_stop")

#' How much evidence a channel needs before it stops being shrunk
#'
#' \code{prior_games} is the number of weighted games at which a player's own
#' record is worth as much as the prior. Production has run \strong{3.0} on every
#' channel, against a MEASURED requirement several times that -- it is a
#' within/between variance ratio (\code{sigma^2_within / tau^2_between}), and
#' v3's chain-delta channels are far noisier than v2's box-score counts, so they
#' need much more shrinkage.
#'
#' \strong{The v3 values, which v4 kept.} Until 2026-11-16 these were chosen
#' by engine (v2 used 3.0 on every channel); v4 was gated with the v3 numbers,
#' and the engine switch went with v2 and v3.
#'
#' Measured 2026-08-04 on the finished v3 structure over 1,032 players with 3+
#' games at TOG > 50 (\code{epv3_finalise.R} stage 4). An independent earlier
#' measurement on the 4-channel v3 build gave 14.38 / 24.35 / 11.37, so these
#' are stable to the structure change.
#' @keywords internal
EPR_PRIOR_GAMES_RECV <- 14.38

#' Prior games constant for disposal ratings. See \code{EPR_PRIOR_GAMES_RECV}.
#' @keywords internal
EPR_PRIOR_GAMES_DISP <- 24.33

#' Prior games constant for the spoil/contest slot. See \code{EPR_PRIOR_GAMES_RECV}.
#' @keywords internal
EPR_PRIOR_GAMES_SPOIL <- 11.09

#' Correction factor sizing the ruck channel to the swing it stands in for
#'
#' \strong{1 = production. The 3.14x correction is NOT applied, but the reason
#' is NOT the one written here on 2026-08-04 -- that entry was wrong and is
#' retracted below.}
#'
#' \strong{RETRACTION (2026-08-05).} This constant was documented on 2026-08-04
#' as resting on an artifact: \code{exp_pts} is exactly 0.0000 on every
#' \code{Centre Bounce} row, and the +0.7912 \code{delta_epv} was called a
#' "scoreboard reset" that nobody created. Pete pushed back and he was right.
#'
#' A centre bounce IS a neutral state -- neither team has the ball -- so
#' \code{exp_pts = 0} is the correct value by symmetry, and winning the
#' clearance genuinely moves the winning team to +0.79. The value is real. The
#' gatherer correctly receives \code{EPV_RECV_SCALE} of it (0.3956 per bounce,
#' 10.01 points per match), and the DISPOSER half has nobody to go to because
#' the ball came from the umpire. Measured unallocated remainder:
#' \strong{0.3956 per centre bounce} against the documented 0.3925. The premise
#' behind 3.14x is sound; the "artifact" verdict was not.
#'
#' The one nuance that survives: \code{exp_pts} on \code{Centre Bounce} is
#' hard-coded (sd exactly 0, 100% exactly zero) where every other description
#' has a distribution -- \code{Ball Up Call} reads sd 0.84. So the 0 is a
#' pipeline convention rather than an EP-model estimate. Defensible, but the
#' +0.79 depends on it.
#'
#' \strong{So why is the constant still 1?} Because "there is 0.3956 per bounce
#' unallocated" and "the RUCK should be paid it" are different claims, and only
#' the first is established. The increment measurement
#' (\code{epv3_ruck_increment.R}) says the ruck causes little of the outcome:
#' 0.0453 extra clearances per extra hitout over 1,242 matches (t 2.90, and
#' 0.0451 controlling for disposal differential), which prices a tap at
#' \strong{0.030 points against the 0.0742 already paid -- 0.4x}. The most
#' generous stoppage-side bound is 1.1x. Underneath it,
#' \code{cor(hitout differential, clearance differential) = 0.082}: winning the
#' ruck barely relates to winning the clearance.
#'
#' \strong{The reconciliation, and it points somewhere else entirely.} There is
#' ~10 points per match of genuinely unallocated stoppage value. It is real, and
#' it mostly does NOT belong to the ruck -- it belongs to the MIDFIELDER who
#' actually wins the ball, who today receives only the receiver's 50% because a
#' stoppage has no disposer to pay the other half. Raising this constant would
#' hand the midfielder's share to the ruck. The open question is not "how much
#' more should rucks get" but "should a stoppage clearance pay 100% to the
#' winner rather than 50%".
#'
#' The regression route to a larger constant (7.22x historically, 7.50x refitted
#' 2026-08-04) remains rejected on its own evidence: it falls to 4.39 under PSR
#' control, reads 4.94 then 10.09 split-half, and \code{epv_cont_stop} is a
#' linear function of hitout COUNTS (\code{cor 0.9900}), so applying it made raw
#' hitout volume 12% of the rating.
#' @keywords internal
EPV_RUCK_SWING_SCALE <- 1

#' Points-scale calibration for the PSV/PSR family
#'
#' Applied to the shared coefficient vector so PSV and PSR move together.
#' Reduced from 1.579 to 1.22 on 2024-2026 evidence: 1.579 over-dispersed
#' single-game PSV (single-team sum(psv) -> team margin slope 0.758, SD 5.93 vs
#' EPV SD 4.51) and inflated player-level PSR SD to 1.28x EPR SD (giving PSR a
#' 62.2% variance share inside a nominal 50/50 TORP blend). At 1.22, single-game
#' PSV slope is 0.981 (SD 4.58 vs EPV 4.51) and player-level PSR SD (1.83)
#' balances EPR SD (1.88, ratio 0.97x) for a true 50/50 variance-balanced TORP
#' blend that improves 2024-2026 OOS margin and xScore R2/MAE.
#' @keywords internal
PSV_POINTS_SCALE <- 1.22

# EPR_PRIOR_RATE_*: until 2026-11-16 each carried its channel's points factor
# (v2's global EPV_POINTS_SCALE, v3's per-channel scale) through two helpers,
# .epr_prior_points_scale() and .epr_prior_rate(). v4 is already in margin
# points, so the factor was 1 and the rates are the plain base values below.
# .bayesian_shrink() adds prior_games * prior_rate AFTER the channel value, so
# if a channel is ever rescaled again its prior rate has to carry the same
# factor.
#' Prior rate for receiving component (shrinkage target per weighted game)
#' @keywords internal
EPR_PRIOR_RATE_RECV <- -0.7000

#' Prior rate for disposal component (shrinkage target per weighted game)
#' @keywords internal
EPR_PRIOR_RATE_DISP <- -0.7000

#' Prior rate for spoil component (shrinkage target per weighted game)
#'
#' Under v4 this slot holds the team-pool share (it held contest value under
#' v3). The -0.3 shape against recv/disp's -0.7 is inherited unchanged.
#' @keywords internal
EPR_PRIOR_RATE_SPOIL <- -0.3000

#' Prior rate for hitout component (shrinkage target per weighted game)
#'
#' \strong{Zero, because the hitout slot is identically zero under v4.} A
#' non-zero prior on an all-zero channel would shrink toward it and reintroduce
#' a level for a channel that does not exist. Until 2026-11-16 it was chosen by
#' a \code{.epr_prior_rate_hitout(engine, channels)} helper (v2 and 4-channel
#' v3 used \code{-0.3} times the ruck channel's points factor); that helper
#' went with those engines.
#'
#' \strong{History: zeroed for v4 on 2026-09-09 (torp#206).}
#' \code{epv_hitout} is identically zero under v4 for every row,
#' checked across all six published seasons after the vintage rebuild. The
#' helper's guard had only ever tested \code{EPV_ENGINE == "v3"}, so v4 fell through
#' to the leftover v2/v3-era rate and every player's \code{epr_hitout} shrank
#' toward a non-zero, purely-legacy prior instead of the zero the channel
#' actually holds. Measured before the fix: mean \code{|epr_hitout|} = 0.0998
#' against mean \code{|epr|} = 1.373 (7.3% of the whole rating), correlation
#' with \code{epr} 0.559. Not flat noise -- the scaled prior differs by
#' \code{cont_stop}'s own scale, which is a RUCK channel (sd 1.480 for rucks
#' against 0.112-0.504 everywhere else), so the shrink pulled every low-weight
#' ruck up and every low-weight non-ruck down: rucks (Gawn, Lobb, Grundy) sat
#' at +0.10, fringe defenders (near-zero games) sat at -0.53 to -0.60 on a
#' rating whose typical player is around 1.37 in magnitude.
#'
#' (This paragraph sat AFTER `@keywords internal` with no blank line, so roxygen
#' folded all of it into the keywords tag: the rendered help lost the
#' explanation entirely and gained ~40 junk entries like `\keyword{Zeroed}`.
#' Prose must precede the tag block.)
#' @keywords internal
EPR_PRIOR_RATE_HITOUT <- 0

#' Weight of EPR in TORP blend (0.5 = equal blend of EPR + PSR)
#' @keywords internal
TORP_EPR_WEIGHT <- 0.5

#' Whether the EPV position adjustment rescales as well as recentres
#'
#' The position adjustment in \code{create_player_game_data()} historically
#' subtracted a within-position mean and stopped, which fixes positional
#' *level* but leaves positional *spread* untouched. Since key defenders are
#' under-dispersed rather than under-levelled, rescaling is the layer where
#' that defect actually lives. When TRUE the adjustment becomes
#' \code{(p80 - mean_pos) / sd_pos * S * tog}, where \code{S} is the pooled
#' weighted SD for the channel, so overall units are preserved and only
#' between-position spread differences change.
#'
#' Evidence: FABLE-DEFENDER-VALUE-PLAN.md §7.18 — key-defender rating SD
#' 1.40 -> 1.60, max 3.42 -> 4.04, best-forward gap 1.96x -> 1.55x, and the
#' first paired bootstrap CI in that program to exclude zero.
#'
#' Assumption, stated because it is load-bearing: this asserts that every
#' position group *should* have the same spread of player value.
#' @keywords internal
EPV_POSITION_STANDARDISE <- TRUE

#' Centre EPV channels on their listed position's level, per round
#'
#' The positional level correction, at the layer that creates it. Turned on
#' 2026-07-29 after measurement showed the level gap originates at EPV:
#' \code{.position_adjust()} centres every channel to machine-precision zero by
#' \code{lineup_position}, yet on the listed taxonomy everything downstream uses,
#' \code{epv_adj} still spans 2.94 points (key_def -2.17, key_fwd +0.77 on 2026
#' per-game data). Role-centring removes the role effect; the player-type effect
#' survives it.
#'
#' Fixing it here flows to EPR, PSV blending, the match features and
#' \code{get_player_game_ratings()} at once. \code{EPR_POSITION_CENTRE} stays on
#' as a backstop rather than being replaced: \code{.bayesian_shrink()} pulls
#' toward a NON-ZERO \code{prior_rate} (-0.7 / -0.3) by an amount that depends on
#' \code{wt_gms}, so a zero EPV sum does not produce a zero EPR level.
#' @keywords internal
EPV_LEVEL_CENTRE <- TRUE

# ---------------------------------------------------------------------------
# The value/rating split (2026-07-29, Pete's design). All FALSE = production.
#
# The principle: the VALUE layer (EPV, PSV) describes one game, so it centres on
# the WEEKLY role -- he played CHF that day, judge him against the other CHFs
# that day. The RATING layer (EPR, PSR) accumulates across a season, so it takes
# a small SHRUNK adjustment on the STABLE listed position -- a rating must not
# lurch because a player was moved for one week.
#
# Today neither layer does exactly one job: EPV is adjusted TWICE (weekly role,
# then the per-match listing), PSV has no weekly stage at all, and the rating
# layer applies a FULL not shrunk correction. See docs/reference/POSITIONS.md.
#
# Each flag is separately scoreable so the arms can be attributed rather than
# shipped as one lump -- the mistake that let round 2's composite ship with
# individually-null parts.
# ---------------------------------------------------------------------------

#' Group the EPV role adjustment on `lineup_group` instead of raw `lineup_position`
#'
#' `.position_adjust()` groups by all 21 raw slots. Five of those are arbitrary
#' left/right mirrors (BPL/BPR, HBFL/HBFR, WL/WR, HFFL/HFFR, FPL/FPR) -- left
#' wing and right wing are the same job. Grouping them separately forces each
#' side to average zero INDEPENDENTLY, erasing any real difference between them
#' and halving the cell size for nothing. See `LINEUP_GROUP_MAP`.
#'
#' Note this is NOT the granularity question §7.15 closed. That compared a 6-way
#' vs 9-way collapse at the RATING layer and found nothing (Δ +0.013, P 0.417).
#' The value layer collapses nothing today, so it has never been measured.
#'
#' Applies to BOTH value layers -- EPV's `.position_adjust()` grouping and PSV's
#' role-centring pass -- because they must stay built the same way. An earlier
#' draft of this work assumed PSV had no weekly stage at all and tried to add
#' one; it already has one (`psr.R`, the `pos_col` block), keyed on the same raw
#' `lineup_position`. The two value layers are already symmetric; the open
#' question is only whether the mirrors should be merged.
#' @keywords internal
ROLE_USE_LINEUP_GROUP <- FALSE

#' Group PSV's role centring by `(season, round)` rather than pooling history
#'
#' PSV's role stage previously centred with `by = lineup_position` and NO
#' season/round, so future seasons leaked backwards into historical PSV values
#' (measured on 2025-2026: adding 2026 shifted 2025 PSV by up to 0.475 points,
#' mean |diff| 0.091 across 9,907 player-games). Enabled (`TRUE`) so each round
#' centres strictly within `(season, round, role)` with zero future leakage.
#' @keywords internal
PSV_ROLE_CENTRE_BY_ROUND <- TRUE

#' Shrink the EPR position adjustment instead of applying it in full
#'
#' `centre_epr_by_position()` subtracts the full cell mean. Under the
#' value/rating split the rating layer should apply a SMALL adjustment on the
#' stable label, not a full one -- the value layer has already removed the role
#' effect, so a full second correction over-fits thin cells.
#'
#' Shrinkage is `n / (n + EPR_POSITION_SHRINK_PRIOR)` on the cell's weight, so a
#' well-populated cell is adjusted nearly in full and a thin one barely at all.
#' FALSE reproduces the full correction exactly.
#' @keywords internal
EPR_POSITION_SHRINK <- FALSE

#' Prior weight for `EPR_POSITION_SHRINK`, in the cell's own weight units
#'
#' A cell carrying this much weight gets half its measured position mean
#' subtracted. Set to 5 on MEASURED cell weights (2026-07-29), not the estimate
#' the first draft used -- that guessed 100-200 TOG-weighted player-games and
#' was wrong by ~3x. Actual distribution: median 43, 5th pctile 18, max 92.
#'
#' What 5 does, on the real distribution:
#'
#'   cell weight | fraction of the position mean subtracted
#'   18 (5th)    | 0.787
#'   43 (median) | 0.896
#'   82 (95th)   | 0.942
#'
#' So a normal cell keeps ~90% of the correction and only 0.6% of cells drop
#' below half. The cells it genuinely bites are the ones that deserve it --
#' 2021 round 1 carries cell weights of 0.7-2.1 because nobody has history yet
#' and pred_tog is near zero, and TODAY those get the FULL correction computed
#' off 0.7 units of evidence. Shrinkage cuts that to ~12%.
#'
#' \strong{FALSE -- shrinkage is right in principle but this is the WRONG
#' LAYER.} Measured 2026-07-29, correction size per (season, round, position)
#' cell:
#'
#'   EPV level centring (PRIMARY)  median 0.526, 90th 1.379, max 4.078
#'   EPR centring       (BACKSTOP) ~0.002
#'
#' The EPR correction is ~250x smaller because EPV_LEVEL_CENTRE has already
#' zeroed the level upstream -- this layer only mops up the residual
#' .bayesian_shrink() reintroduces. Shrinking a correction that is already
#' ~0.002 cannot do any work: enabling it moved published TORP by a mean of
#' 0.0044, left the served-round top 20 in an IDENTICAL order, and moved 2021
#' (the thinnest cells) LEAST of any season -- the opposite of the thin-cell
#' argument used to justify it.
#'
#' It is not free, either: it converts "bucket means are exactly zero" from a
#' checkable invariant into a tolerance judgement, which forced widening the
#' check_position_centring.R section 1 guard. Paying that for a 0.004 effect is
#' a bad trade.
#'
#' \strong{Where it DOES belong is the EPV layer}, where the correction is
#' median 0.526 and up to 4.078, and the thinnest cell carries weight 1.45 --
#' i.e. several points subtracted from every player in a cell on the strength
#' of 1.45 units of evidence. That is the real candidate; see NEXT-STEPS.md.
#'
#' The flag, the sweep and the tests are kept so the EPV version can reuse them.
#'
#' \strong{Not chosen on MAE either way.} A six-point sweep
#' (`ws11_shrink_prior_sweep.R`) put every arm inside the ~0.157 XGBoost noise
#' floor and produced a NON-MONOTONIC MAE curve (-0.162, -0.069, -0.150,
#' -0.122, +0.082, -0.021 for priors 5/10/25/50/100/250). A real effect would
#' show a smooth optimum; a scatter means the differences are noise. Do not
#' quote any of those deltas as a gain.
#' @keywords internal
EPR_POSITION_SHRINK_PRIOR <- 5

#' Shrink the EPV level correction toward the bucket's earlier mean
#'
#' The EPV layer is where the position-level correction is actually large:
#' measured per (season, round, listed bucket) cell on 2021-2026, the total
#' across the four channels has median 1.065 and reaches 8.178, against ~0.002
#' at the EPR layer. It is also where the evidence is thinnest -- and the thin
#' cells are not a smooth tail, they are the finals series and round 0:
#'
#'   season round bucket   players weight correction applied in FULL today
#'   2025   28    key_fwd  4       3.19   -7.046
#'   2023   28    rucks    3       2.14   -5.875
#'   2024   28    key_def  4       3.56   -2.911
#'
#' So a Grand Final key forward has seven points subtracted from him because the
#' other three key forwards on the ground that day happened to average high.
#' Only 22 of 966 cells carry weight below 5, but they are September.
#'
#' \strong{Shrinks toward the bucket's own earlier mean, NOT toward zero.} That
#' distinction is the whole design and it was measured, not assumed
#' (\code{archive-2026-11:data-raw/04-analysis/archive-2026-09-07/measure_epv_shrink_priors.R}, 2026-07-30).
#' Shrinking toward zero -- what the reverted \code{EPR_POSITION_SHRINK} did --
#' withholds correction, and every point withheld is a point of positional level
#' handed back to the published rating. At prior 5 that restored a spread of
#' 0.477 against the 2.94 the v2 level fix removed, and most of it came from
#' NORMAL cells (a median cell keeps only 0.891 of its correction), not from the
#' thin ones the shrinkage was for. Shrinking toward the earlier mean still
#' subtracts a full position level, so nothing is handed back; it only changes
#' WHICH games the level is measured on when the round's own cell is too thin to
#' measure it.
#'
#' The prior mean uses strictly EARLIER (season, round) cells. A whole-season
#' mean is the obvious choice and is wrong for the same reason the correction is
#' grouped per round: it would centre a round-1 value on games not yet played.
#' @keywords internal
EPV_POSITION_SHRINK <- FALSE

#' Which shrinkage rule `EPV_POSITION_SHRINK` uses: `"floor"` or `"prior"`
#'
#' \code{prior} is the smooth Bayesian blend, `lambda = wt / (wt + prior)`.
#' \strong{It FAILED its match-MAE gate on 2026-07-30} (`ws12_epv_shrink_prior.R`:
#' ΔMAE +0.232 / −0.051 / +0.090 at priors 1/2/5, non-monotonic, every arm inside
#' the ~0.157 noise floor, and every arm costing bits). The diagnosis is the
#' useful part: at prior 2 the blend moved \strong{55,758 of 56,162 rows}. It is
#' not a thin-cell fix -- it dilutes every normal cell by ~4.7% (lambda 0.953 at
#' the median cell weight) in order to reach the 22 cells that need it, so the
#' gate was measuring the dilution rather than the fix.
#'
#' \code{floor} is the answer to that: `lambda = min(1, wt / floor)`. Cells at
#' or above the floor are \strong{bit-identical to production}, and only cells
#' below it ramp toward their bucket's earlier mean. The change is then confined
#' to cells carrying ~0.5% of total weight -- i.e. the finals series and round 0 --
#' so match MAE cannot see it either way and it stands or falls on whether a Grand
#' Final key forward should be centred against the three other key forwards who
#' happened to play that day.
#'
#' Continuous at the boundary by construction (`lambda(floor) = 1`), so there is
#' no cliff between a cell just under and just over the threshold.
#' @keywords internal
EPV_POSITION_SHRINK_RULE <- "floor"

#' Cell weight at which `"floor"` shrinkage stops biting, in TOG-weighted games
#'
#' Set to 8 against the measured distribution: cell weights are min 1.45, 1st
#' pctile 3.57, \strong{5th pctile 8.17}, median 40.91. So a floor of 8 ramps
#' roughly the thinnest 5% of cells and leaves the other 95% untouched, which is
#' the region the finals cells occupy (2025 r28 key_fwd carries 3.19, giving
#' lambda 0.40; 2024 r28 rucks carries 1.45, giving 0.18).
#' @keywords internal
EPV_POSITION_SHRINK_FLOOR <- 8

#' Prior weight for `EPV_POSITION_SHRINK` under the `"prior"` rule
#'
#' A cell carrying this much time-on-ground splits its correction half from its
#' own round and half from the bucket's earlier history. \strong{Not comparable
#' to `EPR_POSITION_SHRINK_PRIOR`} -- that one is in accumulated rating weight.
#'
#' Measured EPV cell weights (2021-2026, 966 cells): min 1.45, 1st pctile 3.57,
#' 5th 8.17, median 40.91, max 89.87. What a prior does at those weights:
#'
#'   prior | weight 3.2 (a GF cell) | weight 40.9 (median round) |
#'   1     | 0.762                  | 0.976                      |
#'   2     | 0.615                  | 0.953                      |
#'   5     | 0.390                  | 0.891                      |
#'
#' Unlike the toward-zero version, a prior that touches normal cells is not
#' automatically a level cost here -- it just measures a normal cell's level
#' partly on earlier rounds. But it is still dilution, so prefer the smallest
#' prior that meaningfully damps a finals cell.
#' @keywords internal
EPV_POSITION_SHRINK_PRIOR <- 2

#' EPV channel stems the level centring applies to
#'
#' All four, unlike \code{EPV_STANDARDISE_CHANNELS} which excludes hitout --
#' dividing by a near-zero within-position SD amplifies without bound, but
#' subtracting a mean is safe at any spread.
#' @keywords internal
EPV_LEVEL_CENTRE_CHANNELS <- c("epv_recv", "epv_disp", "epv_spoil", "epv_hitout")

#' Centre each EPR channel on its position's TOG-weighted mean
#'
#' \code{EPV_POSITION_STANDARDISE} equalises between-position *spread*, at the
#' player-game level, grouped by \code{lineup_position}. It does not equalise
#' *level*, and the correction it does make does not survive to the published
#' rating: the TOG weighting, opponent adjustment, decay and global prior that
#' follow are all position-blind. Read on the listed-position taxonomy, key
#' defenders still sat at median EPR -2.18 against medium forwards' +0.66
#' (FABLE-DEFENDER-VALUE-PLAN.md §8.2).
#'
#' This closes that gap directly, on the published rating, per channel, keyed on
#' \code{position_group} within each \code{(season, round)} cross-section --
#' collapsed first onto \code{MATCH_LISTED_POS_MAP}'s 6 buckets, the same
#' taxonomy the match model's position features use.
#'
#' \strong{This is a NORMALISATION, not a measurement.} Position levels are
#' unidentifiable from match margins -- on-field structure is rigid (every team
#' fields exactly one full-back), and although listed-position counts do vary
#' (2-9 midfielders), holding total EPR constant the positional mix explains
#' nothing: F(5, 1113) = 0.47, p = 0.80, every CI spanning about +/-3 points
#' (§8.3). Setting each position's mean to zero therefore ASSERTS that an
#' average key defender and an average midfielder contribute equally. That claim
#' cannot be checked against results.
#'
#' It is preferred anyway because the status quo embeds an assumption too --
#' that the uncentred levels are right -- and those levels are an artefact of
#' the pipeline rather than a value judgement. A deliberate, symmetric
#' assumption beats an accidental, asymmetric one.
#'
#' Cost: measured, and near zero. Alone it is dMAE +0.121, 95% CI
#' `[-0.250, +0.485]`; paired with the position-split match features it enables
#' (\code{MATCH_LISTED_POS_MAP} diffs) it is dMAE -0.026, CI `[-0.413, +0.358]` --
#' MAE-neutral (WS4/WS5, 2025-26 pooled, 387 games).
#' @keywords internal
EPR_POSITION_CENTRE <- TRUE

#' EPR channels the position centring applies to
#'
#' All four. Unlike the standardise step -- which divides by a within-position
#' SD and so had to exclude the ruck-exclusive \code{hitout} channel to avoid
#' amplifying near-zero outfield spreads -- centring only subtracts a mean, so
#' no channel can blow up and none needs excluding.
#' @keywords internal
EPR_CENTRE_CHANNELS <- c("epr_recv", "epr_disp", "epr_spoil", "epr_hitout")

#' Centre PSV on its listed position's level, per round
#'
#' The PSV-side twin of \code{EPV_LEVEL_CENTRE}, and the same finding one layer
#' across. \code{calculate_psv()} already centres to machine precision by
#' \code{lineup_position} (1.7e-15 across all 20 roles), but on the listed
#' taxonomy that PSR, TORP and the match model use, 2026 \code{psv_p80} still
#' spans 0.812 (key_fwd +0.517, med_def -0.295).
#'
#' Turned on 2026-07-29, immediately after the EPV fix, because fixing EPV alone
#' left per-game \code{torp_value = 0.5*epv + 0.5*psv} carrying ~0.41 of
#' positional bias sourced entirely from PSV. The two are NOT the same shape:
#' EPV penalised key defenders hardest, PSV penalises medium defenders and
#' rewards key forwards, so correcting one and not the other skews the blend
#' rather than halving the error.
#'
#' PSR's own centring stays on as the backstop, exactly as
#' \code{EPR_POSITION_CENTRE} does for EPR.
#' @keywords internal
PSV_LEVEL_CENTRE <- TRUE
#' Centre PSR within each (season, round) rather than pooled over all history
#'
#' PSR's position centring was grouped by position ALONE, so every position
#' averaged zero across the whole dataset while any individual round stayed
#' skewed -- on the served round, rucks sat +0.451 and key forwards -0.030, a
#' 0.481 spread that TORP inherited half of. Pooling is also a backtest leak: a
#' 2021 round-1 rating centred using games from 2026.
#'
#' Exposed as a flag rather than hardcoded so the old behaviour can be scored on
#' the match harness from the PRODUCTION code path, instead of a replica of it.
#' Every gate we have asks "is the new arm better"; none asks "is the arm I
#' scored the thing production runs", and a hand-rolled reconstruction of the
#' old centring is exactly where that gap opens.
#' @keywords internal
PSR_CENTRE_BY_ROUND <- TRUE

#' Centre PSR on the LISTED position taxonomy
#'
#' TRUE centres PSR on `.collapse_listed_position()` of a player's listed
#' position -- the same key EPV, EPR and PSV use -- instead of the stat-ratings
#' frame's `pos_group`, which is a PBP-derived PLAYSTYLE label.
#'
#' The two are different facts, not different vintages of one fact: the mappers
#' were verified to produce an identical partition of the same seven raw labels,
#' so the disagreement is entirely in the source data. They differ for 13.2% of
#' player-rounds overall and 20.3% in 2026. Centring on playstyle while TORP
#' reads the result under listed put ~0.30 of positional level back into TORP,
#' undoing half of what the 2026-07-29 program removed at EPV/EPR. 2021, where
#' the labels agree 100%, showed exactly 0.000 spread.
#'
#' **FALSE, and it must stay FALSE until something overturns the measurement.**
#' The listed arm was scored on 2026-07-29 (`ws9_psr_listed_centring.R`) and
#' REGRESSED: MAE 25.4335 -> 25.8152, dMAE +0.382 `[+0.081, +0.684]`, CI
#' entirely above zero. That is a real cost, not a null.
#'
#' Why it lost, most likely: the career-modal label PSR used is the most STABLE
#' of the three resolutions, and a rating's position key wants stability. Moving
#' it to the season listing made it lurch more, and centring PSR on the listed
#' label while EPV stayed on the per-match one made the two halves of TORP
#' agree LESS, not more.
#'
#' The positional level this was meant to remove (~0.30 in TORP) is real and
#' still there. The fix is the value/rating split in NEXT-STEPS.md, not this
#' flag. Setting this TRUE ships a measured regression.
#' @keywords internal
PSR_CENTRE_ON_LISTED <- FALSE

#' Which position published PSR compares each player with
#'
#' \code{"career"}: \code{pos_group}, his most common registered position over
#' his career -- matching the stat profile's actual position and the key the
#' match model uses. Every producer of PUBLISHED PSR
#' -- \code{psr-data}, \code{torp_ratings}, \code{psr_ratings()},
#' \code{calculate_torp_ratings()}, \code{get_lineup_ratings()} -- passes this
#' as \code{psr_centre}.
#'
#' Reverted from \code{"listed"} to \code{"career"} after the AFL QC audit:
#' centring on a player's current-season listing subtracted the
#' \code{KEY_DEFENDER} baseline from a converted player's career
#' \code{KEY_FORWARD} stat profile, blowing up OSR for relisted players (e.g.
#' Reef McInnes #1 in AFL OSR at +6.67 despite career forward stats). Career
#' \code{pos_group} matches the stat profile itself and beat both
#' \code{"listed"} (-0.382 dMAE, ws9) and \code{"weekly"} (-0.199 dMAE, ws31).
#'
#' A named constant rather than a bare argument value so the vintage drift
#' guard (\code{.rating_defining_constants()}) can see it -- torp#212.
#' @keywords internal
PSR_PUBLISHED_CENTRE <- "career"

#' Whether PSR position centring rescales as well as recentres
#'
#' The mirror of \code{EPV_POSITION_STANDARDISE} on the PSR side.
#' \code{calculate_psr()} historically subtracted a positional mean and stopped,
#' so PSR carried the same under-dispersion defect as EPV.
#'
#' This is load-bearing and was missed once: FABLE-DEFENDER-VALUE-PLAN §7.18
#' scored its recommended arm with PSR standardised, but the first
#' implementation shipped only the EPV half plus weekly PSR centring — a
#' configuration that had never been scored. It left key-defender max at 3.74
#' against the 4.06 the scored arm produced, and the best-forward gap at 1.80×
#' against 1.52× (§7.24).
#'
#' Same degenerate-SD guard as the EPV side: a group whose within-position SD
#' is absent or ~zero falls back to centre-only rather than dividing by it.
#' @keywords internal
PSR_POSITION_STANDARDISE <- TRUE

#' Rating vintage produced by the current constants
#'
#' Bumped whenever a change alters historical ratings. Per decision D-DEF3 a
#' new vintage is published *alongside* the canonical one rather than
#' overwriting it, so a published number can always be traced to the definition
#' that produced it. See \code{docs/plans/RATING-VERSIONING-PLAN.md}.
#'
#' \code{v1} is every rating published before 2026-07-27. \code{v2} adds the
#' EPV position-variance standardisation and PSR standardisation.
#'
#' **Weekly PSR centring is NOT part of what v2 actually shipped**, despite
#' earlier descriptions of v2 (including this docstring and the published
#' manifest) saying so. The code is wired — \code{calculate_psr()} prefers
#' \code{lineup_pos_group} when present — but the released
#' \code{player_stat_ratings} frame carries no \code{lineup_position} column, so
#' the preference has never resolved and PSR still centres on the
#' season-constant \code{pos_group}. It activates by itself once the
#' \code{06-stat-ratings} pipeline joins \code{lineup_position} upstream, and
#' that will change historical ratings — so it needs its own vintage bump when
#' it does, not a silent activation under the v2 label.
#'
#' Likewise the corrected \code{LINEUP_POSITION_GROUP_MAP} has a narrower blast
#' radius than "v2 adds the corrected taxonomy" implies: EPV standardisation
#' groups on the raw 20-way \code{lineup_position}, not through the 6-way map,
#' so the correction reaches only \code{pos_group} derivations.
#'
#' v3 (2026-08-18): the EPV engine moved from v2 to the four-channel chain-native
#' v3, which reprices every row -- the change this vintage exists to mark.
#'
#' The outgoing v2 canonical is preserved as torp_ratings_v2.parquet. That copy
#' was made by downloading the live asset and re-uploading the SAME FILE, then
#' checking both md5s matched (819c6bed...), so it is byte-identical rather than
#' merely row-identical, and a rollback is a copy rather than a rebuild. Worth
#' stating precisely: \code{preserve_rating_vintage()} would NOT give that
#' guarantee -- it reads the frame and re-serialises through
#' \code{arrow::write_parquet()}, which preserves values, not bytes.
#'
#' v4 (2026-09-06): the EPV engine moved from v3 to v4, the Net Points ledger
#' (`build_net_points()`), which reprices every row again, and the finished EPR
#' channels carry `EPR_UNITS_SCALE_V4`. The outgoing v3 canonical is preserved
#' as torp_ratings_v3.parquet by the same download-and-re-upload path as v2
#' (byte-identical, md5-checked), in
#' `data-raw/03-ratings/promote_v4_vintage.R`. The manifest moved to
#' canonical = "v4" before this constant did, for the reason the v3 note gives.
#'
#' v5 (2026-09-07): NP_TURNOVER_ON_ALL_ACTS. The turnover split had fired only
#' on kicks and handballs, so any other act that lost the ball paid the whole
#' swing as blame and credited the winner nothing -- 27.1 points a match. Every
#' rating moves, most of all for tacklers, so it takes its own vintage. The
#' outgoing v4 canonical is preserved as torp_ratings_v4.parquet by
#' `data-raw/03-ratings/promote_rating_vintage.R` (PROMOTE_FROM=v4,
#' PROMOTE_TO=v5), and the manifest moves to
#' canonical = "v5" BEFORE this constant reaches main, for the reason the v3
#' note gives.
#'
#' v6 (2026-09-07): the team-sum convention. Each team's players now sum to that
#' team's OWN margin, +63 and -63, rather than only the difference between the
#' sides being pinned. Every published number moves, so it takes its own vintage.
#' Preserve the outgoing v5 with
#' `data-raw/03-ratings/promote_rating_vintage.R` (PROMOTE_FROM=v5, PROMOTE_TO=v6)
#' and move the manifest to canonical v6 BEFORE this constant reaches main.
#'
#' v7 (2026-09-09): the 1.8.0 rules. Four credit/blame rules from Pete's
#' row-by-row review (`NP_BLAME_POOL`, `NP_PRESSURE_BACK_SHARE`,
#' `NP_SIREN_TO_POOL`, `NP_UNCONTESTED_RECEIVER_SHARE`), plus the stoppage
#' baseline rebuilt on the stoppage's OWN location from chains rather than on
#' its outcome's, with `abs(y)` in the cell key. Every published number moves --
#' the four rules re-split every lost possession and every uncontested
#' reception, and the stoppage rebuild reprices 21.5% of stoppages by more than
#' 0.10 points -- so it takes its own vintage. Preserve the outgoing v6 with
#' `data-raw/03-ratings/promote_rating_vintage.R` (PROMOTE_FROM=v6, PROMOTE_TO=v7)
#' and move the manifest to canonical v7 BEFORE this constant reaches main.
#'
#' v8 (2026-09-09, torp#206): `EPR_PRIOR_RATE_HITOUT` now also zeros under v4,
#' where `epv_hitout` is identically zero -- the constant's own guard had never
#' been extended past the v3 comparison it was written for, so every player's
#' `epr_hitout` had been shrinking toward a leftover v2/v3-era rate with no
#' basis in real v4 data (7.3% of the whole rating, systematically boosting
#' rucks and penalising low-games defenders). Preserve the outgoing v7 with
#' `data-raw/03-ratings/promote_rating_vintage.R` (PROMOTE_FROM=v7, PROMOTE_TO=v8)
#' and move the manifest to canonical v8 BEFORE this constant reaches main.
#'
#' v9 (2026-09-11, torp#210): the disposal-difficulty model stopped reading its
#' own outcome. `kick_len` and `fwd_gain` were computed from the resolving row's
#' coordinates -- the same row whose `out_tid` IS the target -- and `p_hat`
#' splits the credit on ~96% of disposals, so the leak sat underneath most of
#' every player's Net Points. Removing them costs 0.050 log loss (44% of the
#' model's gain over the base rate) and moves published ratings by mean 0.396 a
#' game, max 4.364, with 718 of 9,794 player-games shifting more than a point.
#' Preserve the outgoing v8 with
#' `data-raw/03-ratings/promote_rating_vintage.R` (PROMOTE_FROM=v8, PROMOTE_TO=v9)
#' and move the manifest to canonical v9 BEFORE this constant reaches main.
#'
#' \strong{This vintage is the reason torp#212 exists.} Every earlier bump was
#' triggered by a named constant changing, which
#' `.rating_defining_constants()` captures and the drift guard can therefore
#' see. This one is a model FORMULA, which is not a constant -- so the manifest
#' diff for v8 -> v9 is EMPTY and nothing would have demanded this bump. It was
#' done by hand. Until #212 wires the formulas in, ask "does this move ratings?"
#' rather than "did a constant change?" -- the guard answers the second question
#' and this vintage is proof they are not the same question.
#'
#'
#' v10 (2026-09-11): TWO constants flipped together, both Pete's decisions and
#' both measured as independent of each other before being bundled.
#'
#' \code{EPV3_CONTEST_POPULATION} "all" -> "evidence". The contest population was
#' inferred from the OUTCOME description, so 69.8% of it was plain receptions --
#' a kick finding a teammate, or an opponent marking it unopposed. Pete decided
#' the rule from real chain sequences: a contest is a kick where chains logged a
#' target, or the outcome is self-evidently a duel. Population 50,050 -> 17,493,
#' and the worst calibration error in the 0.8-0.99 band falls from 13.6 points
#' to 2.8 with no recalibration layer.
#'
#' \code{NP_ERROR_BLAME_SHARE} 0 -> 1. A fumbled or dropped mark is not in PBP,
#' so the ledger saw only the kick followed by an opponent and charged the
#' KICKER -- a different player than the one who erred, 100% of the time. The
#' whole debit now moves to the player who dropped it.
#'
#' \strong{The bundling was verified, not assumed.} Largest interaction term
#' across all six positions: \strong{0.001 points a game}, so the two effects add
#' and their separate figures can be quoted honestly. Had they interacted, every
#' attribution in the release notes would have been wrong.
#'
#' Combined: key defenders -2.432 -> -2.235, forward-defender gap 4.474 -> 4.267.
#' All 9,794 player-games move (mean 0.493, max 5.205, 1,140 over a point), so
#' this needs a full-history rebuild. Preserve v9 with
#' \code{data-raw/03-ratings/promote_rating_vintage.R} (PROMOTE_FROM=v9,
#' PROMOTE_TO=v10) and move the manifest to canonical v10 BEFORE this constant
#' reaches main.
#'
#' v11 (2026-09-12): \code{NP_TEAM_MARGIN_POOL_BY} \code{dacts} -> \code{tog}.
#' The first decomposition of the forward-defender gap found 83% of it is
#' EARNED -- a key forward's own acts are worth +4.079 and a key defender's
#' -1.972 -- and that defenders already out-earn forwards on turnovers won and
#' contests. The one allocated lever was this constant, which spread a side's
#' OFFENCE pool by DEFENSIVE acts, charging defenders most for defending.
#' Flipping it narrows the gap 4.273 -> 3.415 (key defenders -2.242 -> -1.765),
#' more than the whole allocated part because it flips the imbalance rather
#' than shrinking it. Costs 0.008 of repeatability. All 9,838 player-games
#' move, so preserve v10 with
#' \code{data-raw/03-ratings/promote_rating_vintage.R} (PROMOTE_FROM=v10,
#' PROMOTE_TO=v11) and move the manifest to canonical v11 BEFORE this constant
#' reaches main.
#'
#' v12 (2026-09-12): \code{NP_CONTEST_FILTER_SYMMETRIC} \code{FALSE} -> \code{TRUE},
#' fixing torp#220. The contest path filtered its scored rows a second time in a
#' way that kept every defensive win unconditionally but an attacking win only
#' when the outcome was in the narrower \code{EPV3_DUEL_OUT} list --- so a
#' \code{Mark Fumbled} won by the defence was priced and the identical outcome
#' won by the attack was discarded. Its own stated intent one line above is
#' symmetric, so this was a defect against its own spec, not a design choice.
#'
#' Measured: 1,483 of 17,078 contests dropped, 8.7 percent, and
#' \strong{every one of them an attacking win} --- 1,149 \code{Mark Fumbled},
#' 339 \code{Free For}. The defensive win rate read 86 percent against a true
#' 78.7, and the defence took 60.1 percent of contest credit against a
#' corrected 48.3.
#'
#' \strong{This WIDENS the forward-defender gap, 3.413 -> 3.795}, and that is
#' the correct direction: the defence's share was inflated by the discarded
#' rows, not the corrected one deflated. Worth +0.399 a game to key forwards
#' (+0.370 of it in \code{np_direct}) --- a forward who won a contested mark
#' after a fumble or a free was being paid nothing for it, 1,490 times a season.
#' 73 percent of player-games move (mean 0.223, max 5.838), so this needs a
#' full-history rebuild. Preserve v11 with
#' \code{data-raw/03-ratings/promote_rating_vintage.R} (PROMOTE_FROM=v11,
#' PROMOTE_TO=v12) and move the manifest to canonical v12 BEFORE this constant
#' reaches main.
#'
#' v13 (2026-09-12): \code{EPV3_CONTEST_OUTCOMES} \code{two} -> \code{three} and
#' \code{EPV3_CONTEST_EXCLUDE_SHOTS} \code{FALSE} -> \code{TRUE}, shipped
#' together because they are one design. A contest ends with a mark to the
#' attack, a mark to the defence, or nobody marking it. With two bins every one
#' of 11,302 spoils is booked as a defensive win, so \code{V_def} is fitted 88.4
#' percent on spoils and an intercept mark genuinely worth -0.722 expected
#' points prices at +0.270 --- about a full point understated on each of 1,602.
#' The probability is blind to the distinction as well: mean \code{p_hat} 0.787
#' on spoils, 0.786 on attacking marks, 0.791 on defensive marks.
#'
#' \strong{Unlike v12 this NARROWS the forward-defender gap, 3.795 to 3.648.}
#' Measured against v11 the same model read +0.235, because v11 still carried
#' the asymmetric filter and that put the filter fix inside the three-way arm
#' while leaving it out of the baseline. The three-way arm lands on 3.648 in
#' both measurements --- this path skips the second filter entirely, so the
#' filter constant cannot reach it --- and only the baseline moved.
#'
#' Key forwards give up 0.513 a game, 0.355 of it from \code{np_direct} where a
#' same-team contest winner is booked; key defenders 0.366. Every player-game
#' moves (mean 0.352, max 5.882), so this needs a full-history rebuild.
#' Preserve v12 with \code{data-raw/03-ratings/promote_rating_vintage.R}
#' (PROMOTE_FROM=v12, PROMOTE_TO=v13) and move the manifest to canonical v13
#' BEFORE these constants reach main.
#'
#' v14 (2026-09-23): every team-margin row now books both sides
#' (\code{NP_BOOK_CONCEDING_SIDE}) and the defence's unnamed pool credit is
#' shared half by defensive acts (\code{NP_POOL_DACTS_SHARE} 0 -> 0.5), panna's
#' net goals rule. Booking alone moved nothing (9,978 player-games identical,
#' anchor 41.9 -> 1.1 percent of value); the acts split is what moves ratings.
#'
#' \strong{The key forward / key defender gap: 3.465 -> 0.797 (2026), 3.141 ->
#' 0.547 (2025).} Key defenders gain about 1.5 a game, key forwards give up about
#' 1.2; season rank correlation 0.84. Year-to-year repeatability falls 0.732 ->
#' 0.636 overall but only 0.623 -> 0.607 within position: most of the old
#' figure was position itself repeating. Pete's call: position should not decide
#' who is above average (\code{data-raw/04-analysis/np_v14_check.R}). Every
#' player-game moves, so this needs a full-history rebuild. Preserve v13 with
#' \code{data-raw/03-ratings/promote_rating_vintage.R} (PROMOTE_FROM=v13,
#' PROMOTE_TO=v14) and move the manifest to canonical v14 BEFORE these constants
#' reach main.
#'
#' v15 (2026-09-29): no constant changes. The 2026 play-by-play is re-scored on
#' the current EP/WP models: the published file had rounds 0-17 on older EP and
#' 0-19 on older WP (mean |exp_pts gap| 0.094-0.105 in rounds 0-14, |wp gap|
#' 0.016-0.032 in rounds 0-19). The 2026 numbers move, so the vintage moves (Pete);
#' 2021-2025 are unchanged. Plan: \code{docs/plans/AFL-2026-RERELEASE.md}. Preserve
#' v14 with \code{data-raw/03-ratings/promote_rating_vintage.R} (PROMOTE_FROM=v14,
#' PROMOTE_TO=v15) and move the manifest to canonical v15 BEFORE this reaches main.
#'
#' v16 (2026-10-11): published PSR compares each player with his listed
#' position for that season (\code{PSR_PUBLISHED_CENTRE = "listed"}) instead of
#' his career-modal \code{pos_group} (Pete, Thread G), so PSR is centred on the
#' same label TORP presents it under. Most player-rounds move a little;
#' converted players move up to about 2.4 TORP. The match model is unchanged:
#' it computes its own career-centred PSR. Preserve v15 with
#' \code{data-raw/03-ratings/promote_rating_vintage.R} (PROMOTE_FROM=v15,
#' PROMOTE_TO=v16) and move the manifest to canonical v16 BEFORE this reaches
#' main.
#'
#' v17 (2026-10-28): no constant changes. The released stat ratings had taken
#' in no games since 2026 round 6 (torp#289), so published PSR ignored rounds
#' 7-29. They are rebuilt on the current code and data, which also moves
#' 2025 and early-2026 PSR a little (code changes since the April build; the
#' 2025 source stats are unchanged). End-2026 TORP moves 0.55 on average
#' (rank correlation 0.93, 724 players); end-2026 PSR's correlation with the
#' season's mean PSV rises from 0.70 to 0.92 (669 players). Preserve v16 with
#' \code{data-raw/03-ratings/promote_rating_vintage.R} (PROMOTE_FROM=v16,
#' PROMOTE_TO=v17) and move the manifest to canonical v17 BEFORE this reaches
#' main.
#'
#' v18 (2026-11-27): the v18 bundle (docs/plans/V18-BUNDLE.md). Net points
#' prices each season on difficulty models fitted on the season before
#' (torp#258); free kicks against, chains tackles and the beaten contest
#' target are charged or paid (four NP flags on); the stat opponent adjustment
#' uses prior games only, seeded with last season (A162); exact GAM
#' predictions (torp#309); B69; 63 more constants tracked by the guard. The
#' 2021-2025 play-by-play is re-scored on the current EP/WP models
#' (\code{c5cca7c569ff}; 2026 was already current and came out identical).
#' Preserve v17 with \code{data-raw/03-ratings/promote_rating_vintage.R}
#' (PROMOTE_FROM=v17, PROMOTE_TO=v18) and move the manifest to canonical v18
#' BEFORE this reaches main.
#'
#' v19 (2026-11-27): a player with no games before a stat rating's reference
#' date takes his club listing's position prior instead of the league's
#' (\code{STAT_RATE_LISTED_POS_PRIOR} on; torpverse docs/plans/STAT-PREDS-PLAN.md
#' P5). Moves the stat ratings of players with no earlier games, and through
#' them PSR and TORP. Preserve v18 with
#' \code{data-raw/03-ratings/promote_rating_vintage.R} (PROMOTE_FROM=v18,
#' PROMOTE_TO=v19) and move the manifest to canonical v19 BEFORE this reaches
#' main.
#'
#' v20 (2026-12-27): Dual-Track Structural Win Probability
#' (\code{wp_structural_mdl.rds}, Brownian scoreboard + honest pre-match
#' \code{pred_margin} + post-hoc EPV shift) replaces legacy XGBoost WP in
#' \code{.score_pbp()} and \code{PBP_MODEL_FILES}, shipping both Track B
#' (\code{wp}/\code{wpa}) and Track A (\code{wp_neutral}/\code{wpa_neutral})
#' alongside Dual-Track Shot Model v2 (\code{xscore}/\code{xscore_geo}), and
#' snapshots the updated EPR/PSR/age-curve constants into the manifest.
#' Strictly expanding OOS (2025-2026, 708k rows): log loss 0.43728 -> 0.37397
#' (-0.06331), Brier 0.14649 -> 0.12188, passing the 2026 temporal slope gate
#' (all = 1.018, Q4/close = 1.213). Preserve v19 with
#' \code{data-raw/03-ratings/promote_rating_vintage.R} (PROMOTE_FROM=v19,
#' PROMOTE_TO=v20) and move the manifest to canonical v20 BEFORE this reaches
#' main.
#'
#' v21 (2027-01-02): Player EPV / Net Points Penalisation Fairness (#386).
#' Enables \code{NP_50M_ATTACK_POOL = TRUE} (smooth zero-cliff
#' \code{score_50m_penalty_prob()} 50m-march credit routing into
#' \code{attack_pool}, lifting YoY Net Points stability 0.6297 -> 0.6317) and
#' \code{NP_FA_POOL_SHARE = 0.50} (box-score \code{frees_against} + TOG
#' conceding-side blame routing on unnamed free kicks, exact < 1e-12
#' conservation, cutting |FF/FA| ratio 4.04x -> 1.08x across 2021-2026).
#' Preserve v20 with \code{data-raw/03-ratings/promote_rating_vintage.R}
#' (PROMOTE_FROM=v20, PROMOTE_TO=v21) and move the manifest to canonical v21
#' BEFORE this reaches main.
#' @keywords internal
RATING_VINTAGE <- "v21"

#' Map from the 20-way team-sheet lineup position to a 6-way position group
#'
#' Corrected 2026-07-27 after an audit of all 18 on-field codes against player
#' height, the clubs' listed positions, PBP-derived position groups and each
#' code's on-field statistical profile
#' (\code{archive-2026-11:data-raw/04-analysis/archive-2026-09-07/lineup_position_taxonomy_audit.R},
#' \code{position_source_provenance.R}). Three of the previous assignments were
#' contradicted by every source:
#'
#' \itemize{
#'   \item \code{CHF} was MEDIUM_FORWARD. A centre half forward averages 190.8cm
#'     and his club lists him KEY_FORWARD; PBP disagreed with the old mapping
#'     67% of the time. Now KEY_FORWARD.
#'   \item \code{FPL}/\code{FPR} were KEY_FORWARD. The forward pockets average
#'     187.0-187.3cm and are listed MEDIUM_FORWARD; PBP disagreed 72% and 69% of
#'     the time — the highest rates in the table. Now MEDIUM_FORWARD.
#'   \item \code{CHB} was MEDIUM_DEFENDER. This one is genuinely ambiguous —
#'     play profile places a CHB nearer the back pockets than the full-back,
#'     but the two central defensive posts are a coherent role pairing and the
#'     calibration evidence cannot separate the options (§7.15b). Grouped with
#'     FB as a football judgement, flagged as the taxonomy's softest call.
#' }
#'
#' Bench codes map to NA so they fall through to the modal-position resolution
#' in \code{.resolve_stat_rating_positions()}.
#' @keywords internal
LINEUP_POSITION_GROUP_MAP <- c(
  FB   = "KEY_DEFENDER",  CHB  = "KEY_DEFENDER",
  BPL  = "MEDIUM_DEFENDER", BPR  = "MEDIUM_DEFENDER",
  HBFL = "MEDIUM_DEFENDER", HBFR = "MEDIUM_DEFENDER",
  C    = "MIDFIELDER", WL   = "MIDFIELDER", WR   = "MIDFIELDER",
  R    = "MIDFIELDER", RR   = "MIDFIELDER",
  RK   = "RUCK",
  FF   = "KEY_FORWARD", CHF  = "KEY_FORWARD",
  FPL  = "MEDIUM_FORWARD", FPR  = "MEDIUM_FORWARD",
  HFFL = "MEDIUM_FORWARD", HFFR = "MEDIUM_FORWARD",
  INT  = NA_character_, SUB  = NA_character_, EMERG = NA_character_
)

#' Centre the hitout channel on ruck involvement rather than position
#'
#' \strong{Scheme C.} A channel's centring cell should be based on
#' PARTICIPATION IN THAT CHANNEL, not on a position label. The hitout channel
#' only exists for players who ruck, so celling it on where a player lined up
#' compares a part-time ruck with people who never contest a bounce.
#'
#' Measured 2026-08-06 on Grundy / Gawn / Cox, same method, three cells:
#' \tabular{lrrr}{
#'   \strong{scheme} \tab \strong{Grundy} \tab \strong{Gawn} \tab \strong{Cox} \cr
#'   lineup slot (current) \tab 1.310 \tab 0.588 \tab \strong{1.920} \cr
#'   listed position_group \tab 1.636 \tab 0.925 \tab -0.624 \cr
#'   \strong{ruck involvement} \tab \strong{2.668} \tab 1.994 \tab 0.103 \cr
#' }
#'
#' Listed position also fixes these three, but \strong{11 of the 44 players
#' averaging 15+ ruck contests a game are not listed as rucks} -- Rory Lobb
#' (KEY_DEFENDER, 29.2 a game), Mark Blicavs (MIDFIELDER, 23.9) -- so it leaves
#' them centred against defenders and midfielders. Involvement fixes those too.
#' @keywords internal
EPV_HITOUT_CENTRE_ON_RUCK <- TRUE

#' Ruck contests per game that count as "this player rucks"
#'
#' Splits the hitout centring into two cells rather than many. 10 is a
#' deliberately low bar: the point is to separate players who contest bounces at
#' all from those who never do, not to grade rucks against each other -- that is
#' what the centring itself does.
#' @keywords internal
EPV_RUCK_INVOLVEMENT_MIN <- 10

#' Width of the ramp between the two hitout cells
#'
#' \strong{0 keeps the hard threshold} at \code{EPV_RUCK_INVOLVEMENT_MIN},
#' which is the behaviour measured on 2026-08-06. A positive width blends the
#' two cell means instead of switching between them, ramping linearly from
#' \code{MIN - width/2} to \code{MIN + width/2}.
#'
#' \strong{Why.} A threshold puts a cliff exactly where players are densest.
#' Measured: mean \code{epv_hitout_adj} is \strong{+0.437} at nine contests a
#' game and \strong{−2.164} at ten — a swing of 2.6 for one extra contest.
#'
#' The two continuous alternatives both removed the cliff and cost the channel
#' its link to production, because they conditioned on a variable correlated
#' with output (contests, or share of contests) and so conditioned the output
#' away. Blending does not: the reference is still just two fixed cell means, and
#' only the WEIGHT between them varies. A partial ruck gets a partial cell, which
#' is the honest description of a ruck-forward and the thing every scheme so far
#' has failed to express.
#' @keywords internal
EPV_RUCK_BLEND_WIDTH <- 10

#' Remap bench starting slots to the role a player actually filled
#'
#' \code{lineup_position} is where a player STARTED, not what he did.
#' \code{INT} is not a position, and using it as a centring cell compares a
#' bench-starting specialist with the bench.
#'
#' Measured 2026-08-06 (\code{docs/reviews/INT-CENTRING-BUG-2026-08-06.md}):
#' the \code{INT} cell has a mean per-80 hitout of 0.378 against \code{RK}'s
#' 5.158. Sean Darcy rucks at 5.44 per 80 -- a normal ruck rate, near Max Gawn's
#' 5.96 -- but measured against the bench he lands 4.1 standard deviations above
#' the mean where Gawn lands 0.43 above his. Production has Darcy's
#' \code{epr_hitout} at 1.018 and Gawn's at -0.152 as a direct result.
#'
#' 1,798 interchange player-games in 2026, roughly a quarter of the total, sit in
#' that cell. Any bench-starting specialist is inflated the same way.
#'
#' \strong{This is step ONE only.} \code{centre_epv_by_position()} already
#' centres on the listed position, but it subtracts a MEAN -- a level shift
#' cannot undo a within-group ordering error created by standardising against
#' the wrong cell's sd. The two steps are independent and only this one is wrong.
#' @keywords internal
ROLE_REMAP_BENCH <- TRUE

#' Starting slots that are not roles
#' @keywords internal
ROLE_BENCH_SLOTS <- c("INT", "SUB", "EMERG")

#' Last-resort slot for a player with no non-bench game on record
#'
#' Only reached when a player has never started on the ground in any season. It
#' collapses such players onto one slot per listed position, which is its own
#' small distortion -- so the count reaching this tier is reported rather than
#' hidden.
#' @keywords internal
ROLE_FALLBACK_SLOT <- c(
  KEY_DEFENDER = "FB", MEDIUM_DEFENDER = "BPL", MIDFIELDER = "C",
  MIDFIELDER_FORWARD = "HFFL", MEDIUM_FORWARD = "HFFL",
  KEY_FORWARD = "FF", RUCK = "RK"
)

#' Lineup group: `lineup_position` with the left/right mirrors merged
#'
#' The middle rung between `lineup_position` (21 raw slots) and
#' `LINEUP_POSITION_GROUP_MAP` (6 broad groups). Five of the 21 slots are
#' arbitrary left/right mirrors of the same job -- BPL/BPR, HBFL/HBFR, WL/WR,
#' HFFL/HFFR, FPL/FPR. Left wing and right wing are the same role, and which
#' one a player is named in carries no information.
#'
#' Why merging them is the right default for centring: grouping by raw
#' `lineup_position` forces the left and right wing to average zero
#' INDEPENDENTLY. That silently erases any real difference between the two
#' sides instead of treating them as one role, and halves the cell size for
#' nothing. Merging gives 13 on-field groups.
#'
#' INT / SUB / EMERG are KEPT as their own groups here, unlike
#' `LINEUP_POSITION_GROUP_MAP` which sends them to NA. `INT` is the single most
#' common value in the teams data (10,305 rows vs ~2,468 for each on-field
#' slot), and `.position_adjust()` currently centres interchange players against
#' each other by grouping on raw `lineup_position`. Mapping them to NA would
#' change that behaviour as a side effect of a naming change, which is exactly
#' the kind of silent shift that has cost this repo real MAE.
#'
#' 21 slots -> 16 groups (13 on-field + INT + SUB + EMERG).
#' @keywords internal
LINEUP_GROUP_MAP <- c(
  FB   = "FB",
  BPL  = "BP",   BPR  = "BP",
  CHB  = "CHB",
  HBFL = "HBF",  HBFR = "HBF",
  C    = "C",
  WL   = "W",    WR   = "W",
  R    = "R",
  RR   = "RR",
  RK   = "RK",
  CHF  = "CHF",
  HFFL = "HFF",  HFFR = "HFF",
  FF   = "FF",
  FPL  = "FP",   FPR  = "FP",
  INT  = "INT",  SUB  = "SUB", EMERG = "EMERG"
)

#' Collapse `lineup_position` to the mirror-merged lineup group
#'
#' Mirrors \code{.collapse_listed_position()}: one place where a raw slot
#' becomes a group, and a loud warning for anything unmapped rather than a
#' silent NA. An unmapped slot means the AFL added or renamed a position, and
#' the rows would otherwise drop out of centring without anyone noticing.
#'
#' @param x Character vector of `lineup_position` values.
#' @return Character vector of lineup groups; NA for unmapped input.
#' @keywords internal
.collapse_lineup_group <- function(x) {
  xc <- as.character(x)
  unmapped <- setdiff(unique(xc[!is.na(xc)]), names(LINEUP_GROUP_MAP))
  if (length(unmapped) > 0) {
    # No bare `{?it/them}` on the second line: cli resolves a plural against a
    # quantity in the SAME string, and that line has none, so it errors rather
    # than pluralising. Third time this shape has bitten today -- see also the
    # `{.checked}` dot-prefix crash that took down the ratings pipeline.
    # alert_danger, not warn: an unmapped slot drops those rows out of centring
    # entirely, and a deferred warning is the reporting path that lost the
    # 2026-07-29 CSV divergence. Latent today (the flag defaults FALSE) -- so
    # was that bug, until it wasn't.
    cli::cli_alert_danger(
      "{length(unmapped)} unmapped lineup_position value{?s} left UNCENTRED: {paste(unmapped, collapse = ', ')}")
    cli::cli_warn(c(
      "{length(unmapped)} unmapped {.field lineup_position} value{?s}: {.val {unmapped}}",
      "i" = "Add them to {.code LINEUP_GROUP_MAP} -- unmapped rows are left uncentred."
    ))
  }
  unname(LINEUP_GROUP_MAP[xc])
}

#' EPV channels the position adjustment rescales (see EPV_POSITION_STANDARDISE)
#'
#' \code{hitout} is deliberately excluded. Standardising divides by the
#' within-position SD, which is only meaningful for a channel every position
#' participates in. Hitouts are ruck-exclusive: outfield positions carry hitout
#' SD 0.14-0.32 against a pooled SD of 1.241, so rescaling that channel
#' amplifies an outfield player's hitout deviation 4-9x (and 1.24 million-fold
#' for EMERG, where the within-position SD is exactly zero). In testing this
#' put a ruck named at nine different lineup positions into the overall top 10
#' at 4.06 against his true 1.12. Excluding the channel scores strictly better
#' than capping the amplifier (§7.18c).
#'
#' \strong{Under v3 the contest channel is excluded for the same reason}, and it
#' took a measurement to see it. Under \code{EPV3_CHANNELS = 3L} the
#' \code{spoil} slot holds aerial contest value MERGED with stoppage value, so
#' it is partly ruck-exclusive -- exactly the shape that made \code{hitout}
#' unstandardisable. Standardising it normalises away the only thing it
#' measures: with the two contest parts merged in points, the channel came out
#' at 0.023 points per unit, t 0.27, carrying \strong{0.0%} of the rating's
#' variance. It had been standardised out of existence. Excluding it takes the
#' contest channel from t 1.83 to 2.24 and from 1.7% of value to 2.6%.
#'
#' v4 was gated with exactly this list (its frames were built under a v3
#' load), so it keeps it: what ships is what was measured. (v2 also
#' standardised \code{spoil}; the engine switch that chose between the two
#' lists was removed with v2 and v3 on 2026-11-16.)
#' @keywords internal
EPV_STANDARDISE_CHANNELS <- c("recv", "disp")

#' PSR prior rate for replacement-level players
#'
#' Players without enough skill history to compute PSR are assigned this
#' replacement-level value. Based on empirical mean PSR of players with
#' 1-10 career games (~-1.5 to -2.0).
#' @keywords internal
PSR_PRIOR_RATE <- -2

# EPV (Expected Possession Value) Assignment Constants
# ----------------------------------------------------

#' Bounce weight in disposal credit
#' @keywords internal
EPV_BOUNCE_WT <- 0.0000

#' Disposal EPV offset when defending (pos_team == -1)
#' @keywords internal
EPV_DISP_NEG_OFFSET <- 0.0000

#' Disposal EPV offset when possessing (pos_team == 1)
#' @keywords internal
EPV_DISP_POS_OFFSET <- 0.0000

#' Disposal scaling factor
#' @keywords internal
EPV_DISP_SCALE <- 0.5000

#' Reception multiplier when defending (pos_team == -1)
#'
#' \strong{Stays at 1.0. Setting it to 0 was tried on 2026-08-04 and reverted
#' the same session} -- the case for 0 was real but incomplete, and the thing it
#' missed is worth recording.
#'
#' The multiplier sits on the \code{pos_team == -1} branch, so it is the
#' INTERCEPT branch. The case for zeroing it was that the term is noise:
#' game-to-game reception reliability rises 0.2507 -> 0.3086 (+23%) while
#' count-dependence FALLS 0.53 -> 0.297.
#'
#' \strong{What that missed is what the term contains.} Interception is the
#' highest-value receiving act in the game by a factor of eight -- 168 per match
#' at mean +0.625 against ordinary receptions' 1,453 per match at +0.079. It is
#' 10% of receiving events, 31% of gross reception value and roughly half the
#' channel's net (\code{docs/reference/EPV-VALUE-ANATOMY.md} §4). So "drop a
#' noisy term" was actually "stop crediting interceptions".
#'
#' Three measurements, all against (\code{epv3_recv_neg_reexamine.R}):
#' \itemize{
#'   \item \strong{Conservation breaks.} Total EPV allocated per team-match falls
#'     +72.26 -> +38.69. The disposer is still CHARGED for the turnover and
#'     nobody is CREDITED the gain, so the metric systematically under-rates
#'     whoever does the gaining.
#'   \item \strong{The margin fit is worse}, recv t 9.65 -> 6.76.
#'   \item \strong{The two reliability measures disagree and the deciding one
#'     says no.} Game-to-game reliability rises, which removing any volatile term
#'     will do; YEAR-OVER-YEAR repeatability falls 0.6804 -> 0.6533. Persistence
#'     is the test that separates ability from noise, and it says signal was
#'     deleted. Named intercept defenders bear it out -- Tom Stewart 3.18 ->
#'     1.56, Jeremy Howe 4.14 -> 3.80, Steven May 3.54 -> 3.33.
#' }
#'
#' \strong{Also read the formula before assuming what this touches.} The
#' multiplier sits inside BOTH defensive branches, so at 0 the intercept-MARK
#' branch is zeroed as well and \code{EPV_RECV_INTERCEPT_MARK_SCALE} multiplies
#' a term that is now zero.
#' @keywords internal
EPV_RECV_NEG_MULT <- 1.0000

#' Reception offset when defending
#' @keywords internal
EPV_RECV_NEG_OFFSET <- 0.0000

#' Reception multiplier when possessing (pos_team == 1)
#' @keywords internal
EPV_RECV_POS_MULT <- 1.0000

#' Reception offset when possessing
#' @keywords internal
EPV_RECV_POS_OFFSET <- 0.0000

#' Reception scaling factor
#' @keywords internal
EPV_RECV_SCALE <- 0.5000

#' Reception scaling factor for intercept marks (pos_team == -1 AND mark in PBP)
#' @keywords internal
EPV_RECV_INTERCEPT_MARK_SCALE <- 1.0000

#' Penalty scale for failed aerial contest receptions (target who lost)
#' Applied per failed contest; negative credit = share of kicker's lost EPV
#' @keywords internal
EPV_RECV_FAILED_CONTEST_WT <- -0.3000

#' Spoil weight per spoil
#' @keywords internal
EPV_SPOIL_WT <- 0.0737

#' Tackle weight per tackle
#' @keywords internal
EPV_TACKLE_WT <- 0.2980

#' Pressure act weight
#' @keywords internal
EPV_PRESSURE_WT <- -0.0024

#' Defensive half pressure act weight (spoil component)
#' @keywords internal
EPV_DEF_PRESSURE_WT <- -0.1882

#' Hitout weight per hitout
#'
#' \strong{Repriced 2026-08-07, 0.0510 -> 0.0615.} With
#' \code{EPV_RUCK_CONTEST_WT} now a debit, a contest WON nets
#' \code{0.0615 - 0.0232 = +0.0383} and one LOST costs \code{-0.0232}, which puts
#' break-even at a \strong{37.7%} win rate -- the actual league average. An
#' average ruck's contest work is therefore worth about nothing, a better one
#' positive.
#'
#' \strong{This weight is positive against the measurement, deliberately.} The
#' fit (\code{archive-2026-11:data-raw/04-analysis/archive-2026-09-07/epv3_ruck_three_way.R}, 1,242 matches) puts an
#' undirected tap at \strong{-0.0209} per ruck (t -3.5), stable across halves at
#' -0.0586 / -0.0299: winning a tap you do not direct is worth slightly less than
#' nothing, because you have committed your ruck and the ball drops into a
#' scrap. Pete's judgement is that a won tap should not be priced negative.
#' Recorded rather than reconciled so it can be re-opened.
#' @keywords internal
EPV_HITOUT_WT <- 0.0615 * EPV_RUCK_SWING_SCALE

#' Hitout to advantage weight
#'
#' The one term the measurement and the design agree on, and the one that should
#' dominate: the ruck's skill is DIRECTION, not elevation. Left at 0.1748 in the
#' 2026-08-07 repricing although the fit says +0.1013 per ruck (t 6.4) -- at
#' 0.1748 direction carries 70.5% of the channel's variance, at 0.1015 only
#' 55.6%, and dropping it costs a third of the channel's remaining spread on top
#' of what the attendance debit already costs. If the channel is too loud that is
#' a points-SCALE decision, not a reason to underweight the skill.
#' @keywords internal
EPV_HITOUT_ADV_WT <- 0.1748 * EPV_RUCK_SWING_SCALE

#' Ruck contest weight (hitout component) -- a DEBIT since 2026-08-07
#'
#' \strong{Sign flipped, +0.0232 -> -0.0232.} It used to pay for every contest
#' \emph{attended}, won or lost, so a ruck banked roughly +0.70 a game for
#' turning up and never had to win anything -- most of the "the channel over-pays
#' rucks ~11x" finding. You must now win contests to gain points.
#'
#' \strong{Its sign is a design choice and cannot be otherwise.}
#' \code{ruck_contests} averages 92.1 per team-match with a differential sd of
#' \strong{0.59} -- both teams attend the same contests, because a contest has
#' two rucks in it. There is almost no variation for a margin regression to fit
#' (t 0.65, sign flips between halves), so the data cannot price this term either
#' way. Do not "correct" it to a fitted value; there isn't one.
#'
#' \strong{An attendance debit IS a loss ledger}, verified to ten decimal places:
#' \code{h*w_h + rc*w_c} equals \code{h*(w_h - w_c) - (rc - h)*(-w_c)}. There is
#' no separate loss term to add for v2, and the only real free parameter is how
#' much a won contest is worth against a lost one -- which is
#' \code{EPV_HITOUT_WT} above.
#'
#' (v3 read the magnitude of this as the credit for a contest WON, with a
#' separate loss debit; that path was removed with v3 on 2026-11-16. Under v4
#' this weight only feeds the box-score \code{epv_hitout} computed in
#' \code{create_player_game_data()}'s Step 4, which v4 then overwrites with zero,
#' and \code{player_epv_breakdown()}.)
#' @keywords internal
EPV_RUCK_CONTEST_WT <- -0.0232 * EPV_RUCK_SWING_SCALE

#' Contested possessions weight (recv component)
#' @keywords internal
EPV_CONTESTED_POSS_WT <- 0.1642

#' Contested marks weight (recv component)
#' @keywords internal
EPV_CONTESTED_MARKS_WT <- 0.0259

#' Ground ball gets weight (recv component)
#' @keywords internal
EPV_GROUND_BALL_GETS_WT <- 0.2165

#' Marks inside 50 weight (recv component)
#' @keywords internal
EPV_MARKS_INSIDE50_WT <- 0.3464

#' Inside 50s weight (disp component)
#' @keywords internal
EPV_INSIDE50S_WT <- 0.2429

#' Clangers weight (disp component)
#' @keywords internal
EPV_CLANGERS_WT <- -0.0094

#' Score involvements weight (disp component)
#' @keywords internal
EPV_SCORE_INVOLVEMENTS_WT <- 0.2916

#' Intercepts weight (spoil component)
#' @keywords internal
EPV_INTERCEPTS_WT <- 0.0166

#' One percenters weight (spoil component)
#' @keywords internal
EPV_ONE_PERCENTERS_WT <- 0.1260

#' Rebound 50s weight (spoil component)
#' @keywords internal
EPV_REBOUND50S_WT <- -0.1763

#' Frees against weight (spoil component)
#' @keywords internal
EPV_FREES_AGAINST_WT <- 0.0428

#' Frees for weight (recv component)
#' @keywords internal
EPV_FREES_FOR_WT <- 0.2331

#' Goals weight (disp component)
#' @keywords internal
EPV_GOALS_WT <- 0.4262

#' Behinds weight (disp component)
#' @keywords internal
EPV_BEHINDS_WT <- 1.0899

#' Total marks weight (recv component)
#' @keywords internal
EPV_MARKS_WT <- 0.0160

#' Uncontested possessions weight (recv component)
#' @keywords internal
EPV_UNCONTESTED_POSS_WT <- 0.0344

#' Shots at goal weight (disp component)
#' @keywords internal
EPV_SHOTS_AT_GOAL_WT <- 0.4419

#' Kicks weight (disp component)
#' @keywords internal
EPV_KICKS_WT <- 0.0680

#' Handballs weight (disp component)
#' @keywords internal
EPV_HANDBALLS_WT <- 0.0629

#' Metres gained weight (disp component)
#' @keywords internal
EPV_METRES_GAINED_WT <- 0.0010

#' Turnovers weight (disp component)
#' @keywords internal
EPV_TURNOVERS_WT <- -0.0856

#' Goal assists weight (disp component)
#' @keywords internal
EPV_GOAL_ASSISTS_WT <- 0.2240

#' L2 (ridge) regularization lambda for count-based stat weights
#' @keywords internal
STAT_WEIGHT_LAMBDA <- 0.5


# WP Credit Constants
# -------------------

#' Default disposer share of WPA in win probability credit assignment
#' @keywords internal
WP_CREDIT_DISP_SHARE <- 0.5


# Stat Rating Estimation Constants
# --------------------------------

#' Default exponential decay rate for rate stats (per day)
#' Half-life = ln(2) / 0.0019 ~ 365 days
#' @keywords internal
STAT_RATING_LAMBDA_RATE_DEFAULT <- 0.0019

#' Default exponential decay rate for efficiency stats (per day)
#' Half-life = ln(2) / 0.0013 ~ 533 days
#' @keywords internal
STAT_RATING_LAMBDA_EFFICIENCY_DEFAULT <- 0.0013

#' Prior pseudo-games for Gamma-Poisson rate stats
#' @keywords internal
STAT_RATING_PRIOR_GAMES_DEFAULT <- 5

#' Prior pseudo-attempts for Beta-Binomial efficiency stats
#' @keywords internal
STAT_RATING_PRIOR_ATTEMPTS_DEFAULT <- 30

#' Minimum weighted games for a player to appear in stat rating output
#' @keywords internal
STAT_RATING_MIN_GAMES <- 0

#' Credible interval width (0.80 = 80% CI)
#' @keywords internal
STAT_RATING_CREDIBLE_LEVEL <- 0.80

# Backward compatibility aliases
#' @rdname STAT_RATING_LAMBDA_RATE_DEFAULT
#' @keywords internal
SKILL_LAMBDA_RATE_DEFAULT <- STAT_RATING_LAMBDA_RATE_DEFAULT

#' @rdname STAT_RATING_LAMBDA_EFFICIENCY_DEFAULT
#' @keywords internal
SKILL_LAMBDA_EFFICIENCY_DEFAULT <- STAT_RATING_LAMBDA_EFFICIENCY_DEFAULT

#' @rdname STAT_RATING_PRIOR_GAMES_DEFAULT
#' @keywords internal
SKILL_PRIOR_GAMES_DEFAULT <- STAT_RATING_PRIOR_GAMES_DEFAULT

#' @rdname STAT_RATING_PRIOR_ATTEMPTS_DEFAULT
#' @keywords internal
SKILL_PRIOR_ATTEMPTS_DEFAULT <- STAT_RATING_PRIOR_ATTEMPTS_DEFAULT

#' @rdname STAT_RATING_MIN_GAMES
#' @keywords internal
SKILL_MIN_GAMES <- STAT_RATING_MIN_GAMES

#' @rdname STAT_RATING_CREDIBLE_LEVEL
#' @keywords internal
SKILL_CREDIBLE_LEVEL <- STAT_RATING_CREDIBLE_LEVEL


# Position-Based TOG Constants
# ----------------------------

#' Average time-on-ground fraction by lineup_position (from load_teams())
#' Computed from historical data (2021-2025). Used to estimate per-player TOG
#' when lineups are announced but games haven't started.
#' `SUB = 0.33` is LIVE as of 2026-07-27: the team-rating build now keeps the
#' medical sub (previously filtered out, so this entry did nothing), and 0.33
#' matches his measured 32.5-32.7% TOG through 2025. From 2026 the AFL codes
#' that player `INT` instead, so he is weighted 0.73 — higher, but his measured
#' TOG also rises to ~55.6%, so it remains the closer of the two. `EMERG = 0.05`
#' is still unused: emergencies are filtered upstream.
#' Unknown positions fall back to 0.75 with a warning.
#' Run data-raw/debug/compute_position_tog.R to regenerate from current data.
#' @keywords internal
POSITION_AVG_TOG <- c(
  FB = 0.91, BPL = 0.86, CHB = 0.86, BPR = 0.85,
  FF = 0.84, CHF = 0.82, HBFL = 0.82, HBFR = 0.82, WR = 0.82,
  FPL = 0.81, FPR = 0.81, WL = 0.81,
  C = 0.80, HFFL = 0.80, R = 0.80, RR = 0.80,
  HFFR = 0.79, RK = 0.79,
  INT = 0.73, SUB = 0.33, EMERG = 0.05
)

# =============================================================================
# NET POINTS (EPV as a conservation ledger) -- see docs/plans/EPV-NET-POINTS.md
# =============================================================================
# These govern build_net_points(), which allocates the actual match margin
# across players rather than fitting a scale to it.
#
# READ THIS BEFORE TUNING ANY OF THEM. The conservation identity holds for ANY
# value of NP_DEFENSIVE_SHARE, NP_RECEIVER_SHARE and NP_MIRROR_SHARE, and for
# any non-negative spread weighting. That is the design working as intended --
# a reallocation cannot change a total -- but it means the margin identity is
# USELESS as a way to choose them. They are not identifiable from conservation
# and must never be "fitted" against it. Pick them on football judgement, or
# score them against something conservation cannot see: year-over-year
# repeatability, or predictive value once EPR consumes the output.

#' Share of a turnover's value paid to the team that won the ball
#'
#' The ledger has 24 act types and not one is defensive -- no spoils, tackles,
#' smothers or pressure acts, because chains does not record them. Measured on
#' 2026: across 32,938 turnovers the disposer is debited 43,728 points while the
#' player who wins the ball back is credited -0.029 on average, i.e. nothing.
#' Every turnover is a pure debit. This constant is the fraction handed to the
#' winning side instead, and it is the single largest correction in the system.
#'
#' Why a transfer between teams does not break conservation: in the home-margin
#' frame the loser's failure and the winner's success point the SAME direction
#' and share one quantity, rather than each being paid it in full.
#'
#' 0.30 is a judgement, not a measurement -- see the header above for why it
#' cannot be fitted from the identity.
#'
#' \strong{Under `credit = "difficulty"`, this flat rule is the FALLBACK for
#' the disposals the model can't score -- documented at ~4% of rows -- and it
#' was called "inert" here for a few hours on 2026-09-08 on that basis. It is
#' not.} Checked per-player-game (2026-09-08): moving 0 to 1 touches all 512
#' players with 8+ games, max single-game move 10.0 points, identical with
#' and without `reconcile = TRUE` so it is not a reconciliation artifact. The
#' earlier "inert" reading summed a signed value across the whole season,
#' which cancels turnovers won at home against turnovers won away -- the same
#' mistake a sweep script made hours earlier the same night. Wired into
#' `.rating_defining_constants()`.
#'
#' The "why is a ~4% fallback this big" puzzle was answered on review
#' (2026-09-09): the reach is not 4%. Difficulty scoring requires `is_disp`
#' (`.np_credit_terms()`, `scored := is_disp & ...`), but with
#' `NP_TURNOVER_ON_ALL_ACTS` on, a NON-disposal act also becomes a turnover --
#' and such a row can never be scored, so it takes this flat rule permanently,
#' in every credit mode. That is another 15.9 rows a match carrying 27.1 points
#' of swing (see `NP_TURNOVER_ON_ALL_ACTS` below), on top of the ~4% of
#' disposal turnovers the model cannot reach.
#' @keywords internal
NP_DEFENSIVE_SHARE <- 0.30

#' Share of a retained disposal's value paid to the receiver
#'
#' 73.1% of disposals are retained by the same team with a named receiver,
#' carrying 38.0% of all ledger value, and today 100% of it goes to the disposer
#' even though the receiver's lead created much of it. Effect on per-player-game
#' spread (2026): sd 4.676 at 0.00, 4.465 at 0.15, 4.344 at 0.30, 4.335 at 0.50
#' -- real but modest, and saturating by 0.30.
#' @keywords internal
NP_RECEIVER_SHARE <- 0.30

#' Share of a defensive pool paid to the direct positional opponent
#'
#' Pete's framing, and the same one `epv_v3_mirror.R` records: the mirror should
#' take a high share but not all. The remainder spreads across the rest of the
#' on-field team by time on ground, so nobody takes all of it and nobody is
#' wholly exempt.
#'
#' Display-only: it shapes \code{build_net_points()}'s raw ledger, but
#' \code{.np_team_margin()} re-splits the pool before anything is published
#' (0.5 vs 0 moved published EPV at most 5.3e-15 on 2026 rounds 0-4, measured
#' 2026-11-26).
#' @keywords internal
NP_MIRROR_SHARE <- 0.50

#' Positional mirror: who marks whom
#'
#' The geometric matchup. Left/right flip because the two teams attack in
#' opposite directions, so a left-side forward is opposed by a right-side
#' defender. Symmetric by construction -- `NP_POSITION_MIRROR[[x]]` and its
#' reverse must agree, which `test-epv-net-points.R` asserts.
#'
#' This is an ASSUMED map, deliberately, where `epv_v3_mirror.R` estimates its
#' equivalent from named duels. The assumed version is complete (every slot has
#' a mirror) where the empirical one is only identified for defence-wins, and it
#' needs no chains load. Swapping in empirical weights later changes only WHO is
#' paid, never whether the ledger balances.
#'
#' Display-only for published ratings, like \code{NP_MIRROR_SHARE}: reversing
#' the map moved published EPV at most 5.8e-15 on 2026 rounds 0-4 (2026-11-26).
#' @keywords internal
NP_POSITION_MIRROR <- c(
  FF = "FB",   FB = "FF",
  CHF = "CHB", CHB = "CHF",
  FPL = "BPR", BPR = "FPL",
  FPR = "BPL", BPL = "FPR",
  HFFL = "HBFR", HBFR = "HFFL",
  HFFR = "HBFL", HBFL = "HFFR",
  WL = "WR",   WR = "WL",
  C = "C",     R = "R",   RR = "RR",  RK = "RK",
  INT = "INT", SUB = "SUB", EMERG = "EMERG"
)

#' PBP descriptions that are disposals for net-points purposes
#' @keywords internal
NP_DISPOSAL_DESCS <- c("Kick", "Handball")

#' PBP descriptions carrying phantom value that must never be allocated
#'
#' `exp_pts` is exactly 0.0000 on every Centre Bounce row, so the delta out of a
#' centre bounce is a reset artifact, not football: +4,461 points across 5,662
#' rows in 2026. Today it is excluded only as a side effect of the `is.na(team)`
#' filter -- dropped by luck rather than by rule, and it would return the moment
#' that filter moved. Same root cause as the refuted `EPV_RUCK_SWING_SCALE`
#' justification; see docs/reference/EPV-VALUE-ANATOMY.md.
#' @keywords internal
NP_EXCLUDED_DESCS <- c("Centre Bounce")

#' Share of a defensive pool paid to the player who actually won the ball
#'
#' The ball-winner is OBSERVED, not inferred: he is the actor on the very next
#' PBP row. Measured 2026 across 32,938 turnovers, defenders win 47.3% of them
#' (the most of any band) while losing only 22.8% -- so routing the pool by
#' positional mirror instead sent defenders' earned credit to midfielders, and
#' raising `NP_DEFENSIVE_SHARE` under that rule made the forward/defender gap
#' WIDER (2.19 -> 2.58 points per game at phi 0 -> 0.9) rather than closing it.
#'
#' The remaining `1 - NP_BALL_WINNER_SHARE` still spreads by matchup, because
#' the player who gathers the loose ball is not the only one who caused the
#' turnover -- the pressure that forced it usually came from someone else.
#' @keywords internal
NP_BALL_WINNER_SHARE <- 0.60

#' Treat every lost possession as a turnover, not only kicks and handballs
#'
#' Until 2026-09-07 the turnover split fired only on rows in
#' NP_DISPOSAL_DESCS. Any other act that lost the ball -- a loose ball get, a
#' gather, a handball receive, a ground kick -- paid the whole swing as blame on
#' the actor and credited the opponent who took it nothing.
#'
#' Measured on 2026: 15.9 such rows a match carrying 27.1 points of swing, with
#' the opponent credited on none of them, against 156 disposal turnovers a match
#' where the opponent is credited on 88 per cent. Per event the uncredited ones
#' are worth 1.72 against 0.54, because they are the tackled-in-possession
#' cases. On frees won straight off the opposition, 1,439 of 3,214 paid the
#' winner nothing and averaged a 2.21 point swing.
#'
#' Cleared the fast rating gate on 2026-09-07 and is ON. Both arms built by the
#' same code over 2021-2026, 1,227 matches: mean absolute error 26.793 -> 26.738,
#' root mean square error 34.082 -> 33.984, Brier 0.19642 -> 0.19542, log loss
#' 0.58040 -> 0.57800, bits 0.16266 -> 0.16613. Five of five predictive rows
#' better, none worse; the within-team coefficient moves 1.018 -> 1.013 with its
#' t from 10.46 to 10.62. Face validity passes with rank stability 0.997.
#'
#' The one loss: tipping 0.6957 -> 0.6929, about three tips across 1,038 matches.
#' Taken because the change repairs a measured defect rather than tuning a
#' parameter, and because every other predictive row agrees.
#'
#' Per position it lifts midfielders most (+0.44 a game) and key defenders least
#' (+0.23), which is the intended direction: defenders already got paid because
#' they win the ball off kicks, while tacklers did not.
#' @keywords internal
NP_TURNOVER_ON_ALL_ACTS <- TRUE

#' Each team's players sum to that team's OWN margin
#'
#' ON since 2026-09-07. Every row is allocated twice, as credit to the side
#' that gained it and as blame to the side that conceded it, so a team's
#' players total its own margin (+63 and -63) rather than only the difference
#' between the sides being pinned. The convention ESPN's Net Points uses.
#'
#' \strong{Shipped against the measurements, not because of them.} Over five
#' season pairs and 1,794 player-pairs: within-position repeatability 0.5716
#' against the previous 0.591, team dependence 23 per cent against 11. Both
#' worse. It buys a number answering who won the game rather than who played
#' well, and the tightest position spread tested, 2.12 against 2.78, with
#' rucks at +1.28 instead of the -3.49 the half-share alternative produces
#' through a naming artefact. Pete's decision, with those figures in front of
#' him.
#' @keywords internal
NP_TEAM_MARGIN_CONVENTION <- TRUE

#' Which season a one-season frame's difficulty models are fitted on
#'
#' `"prior_season"` (since v18, torp#258, Pete 2026-11-10): a frame built from
#' one season's play-by-play has its disposal-difficulty and contest models
#' fitted on the season before (2021, the first season with chains, on 2022),
#' through `np_difficulty_terms_for_season()`. That is the basis every gate
#' since the v3/v4 flip was measured on. `"in_sample"` is the old behaviour:
#' fit on the season being rated, which lets the models see the outcomes they
#' then price and re-scores every published match each round as the season
#' grows. Multi-season frames and frames priced on a saved season fit
#' (`np_fit`) are unaffected by this setting.
#' @keywords internal
NP_DIFFICULTY_FIT <- "prior_season"

#' Share of a row paid to the named player under the team-margin convention
#'
#' The rest goes to that side's pool. NA keeps whatever shares the ledger
#' already computed, which scores worse (0.564) than a flat half (0.598).
#' @keywords internal
NP_TEAM_MARGIN_NAMED_SHARE <- NA_real_

#' Units the WPA ledger runs the net points engine in
#'
#' `build_wpa_ledger()` feeds win probability change through the net points
#' engine, which was written for points and has absolute guards sized for
#' them. Win probability is a fraction, so a whole match moves the ledger by
#' at most 1; scaling by 100 puts it in percentage points, the same order as a
#' typical margin, before the engine sees it. Output is divided back, so the
#' published columns are fractions like `wp_credit`.
#' @keywords internal
WPA_LEDGER_SCALE <- 100

#' Pre-match home win chance for the team-neutral WPA ledger
#'
#' `wpa_neutral` starts every match here instead of at the forecast, so a
#' heavy favourite that wins earns as much as an underdog that wins. 0.5: a
#' straight coin flip, no home edge (Pete, 2026-09-28). It is the WPA
#' counterpart of net points, which shares out the raw margin with nothing
#' taken off for home ground, travel or rest, and it needs no special case
#' for a Grand Final or other neutral-venue match. It was 0.57 (the home win
#' rate 2021-2026) until then.
#' @keywords internal
WPA_NEUTRAL_HOME_PROB <- 0.5

#' Book the conceding side of every row in the team-margin step
#'
#' When TRUE, `.np_team_margin()` charges the side with no payment on a row --
#' mostly the defending side of an ordinary kick, handball or gather -- to its
#' team pool on that row, the same amount with the opposite sign, as panna's
#' net goals ledger does on every action. When FALSE (the published vintage),
#' that charge reaches the team only through the final reconciliation to its
#' margin, which on 2026 carries 36% of all value
#' (`data-raw/04-analysis/np_anchor_anatomy.R`). Agreed with Pete 2026-09-23 on
#' real walkthrough rows.
#'
#' ON ITS OWN it changes no published number while the pool and the
#' reconciliation are both shared by time on ground: moving a team's amount
#' from one to the other gives every player the same slice. With
#' `NP_POOL_DACTS_SHARE > 0` it does move numbers, because the rows it books
#' include the defence's credit (the attacking side lost value), which that
#' split pays by defensive acts. Hence it is a defining constant (v14).
#' Measured on 2026 (`np_book_conceding_ab.R`): 9,978 player-matches unchanged,
#' anchor 41.9% -> 1.1% of absolute value, team pool 7.3% -> 48.6%. What it buys
#' is that the blame sits on the row, where a split other than time on ground
#' (who was on the ground, defensive acts) can reach it: `NP_POOL_DACTS_SHARE`.
#' @keywords internal
NP_BOOK_CONCEDING_SIDE <- TRUE

#' Share of the defence's unnamed pool credit paid by defensive acts
#'
#' In `.np_team_margin()`, pool credit on the side WITHOUT the ball -- the other
#' side lost value and no defender was named -- is split `1 - k` by time on
#' ground and `k` by each player's share of his side's defensive acts
#' (tackles + intercepts + one-percenters). Blame, and pool credit on a side's
#' own possession, stay on time on ground. panna's net goals uses the same rule
#' at `dacts_share = 0.5`.
#'
#' v14 (2026-09-23), from 0 (everything by time on ground): on 2026 the key
#' forward / key defender gap goes 3.465 -> 0.797 points a game (key defenders
#' +1.47, key forwards -1.20), season rank correlation 0.84
#' (`data-raw/04-analysis/np_pool_dacts_ab.R`). Shipped at Pete's call: top
#' defenders now read positive, and position no longer decides who is above
#' average. Known and accepted: spoils are paid by name as contest wins and are
#' most of `one_percenters`, so they also weight this split.
#' @keywords internal
NP_POOL_DACTS_SHARE <- 0.5

#' How the team-margin convention spreads a side's pool
#'
#' \code{dacts} (tackles, intercepts, one-percenters) or \code{tog}.
#' Defensive acts scored better on repeatability, 0.606 against 0.598.
#'
#' \strong{Changed to \code{tog} for v11 (2026-09-12), on a criterion the
#' original choice never considered.} The forward-defender gap was decomposed
#' for the first time rather than guessed at, and it reframes the defender
#' program. Defenders are \strong{not} under-credited for defending -- they
#' already out-earn forwards on turnovers won (2.259 against 0.446) and contests
#' (0.702 against 0.033). The entire gap is that a key forward's OWN ACTS are
#' worth \strong{+4.079} and a key defender's \strong{-1.972}: marking near
#' goal gains expected points, rebounding out of defensive 50 loses them. That is
#' football, and 3.543 of the 4.274 is earned and beyond any re-split.
#'
#' This constant is the one allocated lever of any size, and it was hard to
#' defend on its own terms: it spread a side's \emph{offence} pool in proportion
#' to \emph{defensive} acts, so a defender doing his job more diligently took a
#' bigger share of a pool that exists to account for attacking value. Key
#' defenders carried -6.433 against forwards' -5.619, or -643 against -562 per
#' 100 TOG.
#'
#' Swept, everything else identical: the gap goes \strong{4.273 -> 3.415},
#' narrower by \strong{0.858}. That exceeds the entire allocated part (0.731)
#' because it does not merely shrink the imbalance, it flips it -- under
#' \code{tog} defenders are charged slightly \emph{less} than forwards. Key
#' defenders move -2.242 -> -1.765, key forwards 2.031 -> 1.650. All 9,838
#' player-games move, mean 0.339, max 3.08.
#'
#' \strong{The cost is the 0.008 repeatability edge that chose \code{dacts}},
#' 0.606 -> 0.598. Accepted knowingly: position balance was never the criterion
#' in that comparison.
#' @keywords internal
NP_TEAM_MARGIN_POOL_BY <- "tog"

#' The side that conceded a turnover gets a team pool, like the side that won it
#'
#' Under the team-margin convention every row is allocated twice. The side that
#' won a turnover always had two parts -- the named ball-winner and a pool --
#' but the side that lost it had only the disposer, so the rescale to the row
#' put 100 per cent of every lost possession on him: Sheldrick -1.43 of -1.43,
#' Lobb -4.10 of -4.10, Sinclair -4.93 of -4.93 (2026 R1, R19, R3). Pete's
#' rule, 2026-09-09: the conceding side splits the same way -- the disposer
#' keeps the decision and his `NP_BLAME_SHARE` of the surprise, and what the
#' row ceded to the opposition is booked as a negative pool for his own team,
#' spread by `NP_TEAM_MARGIN_POOL_BY`. The blame pool lives only in the
#' doubling layer (`.np_team_margin()`), so the raw ledger and its
#' conservation checks are untouched.
#' @keywords internal
NP_BLAME_POOL <- TRUE

#' Share of a tackled player's blame pool that reaches back to the passer
#'
#' When a player loses the ball on a non-disposal act -- tackled after a
#' handball receive, a gather, a loose-ball get -- and the row before was a
#' teammate's disposal to him, this share of the conceding side's pool goes
#' to that disposer rather than the whole roster: the pass under pressure
#' created the loss. Pete's Howard/Sinclair example, 2026-09-09. Only under
#' `NP_BLAME_POOL`.
#' @keywords internal
NP_PRESSURE_BACK_SHARE <- 0.5

#' Chains-only acts that name the player who made the error
#'
#' The ledger runs on PBP, and 51 of the 78 play types in chains never reach
#' PBP (80,694 rows in 2026). When one of these sits between a disposal and the
#' opposition's next possession, PBP sees only the disposal followed by an
#' opponent, so the DISPOSER is booked as the turnover -- for an error someone
#' else made.
#'
#' Measured on 2026, splitting on whether the erring player is the one already
#' being blamed:
#'
#' \itemize{
#'   \item \code{Mark Fumbled}, 787 events -- a DIFFERENT player, every one
#'   \item \code{Mark Dropped}, 662 events -- a DIFFERENT player, every one
#'   \item \code{No Pressure Error}, 472 events -- a different player on 408
#'   \item \code{Out On Full After Kick}, 1,110 events -- the kicker himself on 1,109
#'   \item \code{Out On Full}, 792 events -- the kicker himself on 710
#' }
#'
#' \strong{Out On Full and Out On Full After Kick are deliberately NOT in this
#' list.} They name the kicker, and a kick out on the full IS the kicker's
#' error, so the existing attribution is already right; adding them would move
#' blame away from the player who earned it. That split is the whole reason this
#' constant is a list rather than "every chains-only act".
#' @keywords internal
NP_ERROR_DESCS <- c("Mark Fumbled", "Mark Dropped", "Dropped Mark",
                    "No Pressure Error")

#' Share of a turnover debit moved to the teammate who actually erred
#'
#' Same shape as \code{NP_PRESSURE_BACK_SHARE}: the value is already correct in
#' total -- the ledger conserves -- so this moves the RECIPIENT, never the
#' amount. At 0 the rule is inert and every debit stays with the disposer, which
#' is today's behaviour.
#'
#' Applies only where a \code{NP_ERROR_DESCS} row sits between a disposal and the
#' opposition's next possession AND the erring player is a teammate of the
#' disposer AND is not the disposer himself. Roughly 1,300 events and 1,530
#' points a season, about 7 a match.
#'
#' \strong{Not 1.0, and the reason is a real disagreement to settle on rows.} The
#' disposer is not blameless: he chose to kick it there, and \code{own_hm} on a
#' turnover carries his DECISION term as well as his share of the surprise. A
#' share of 1 would say a kick into a contest that a teammate drops is entirely
#' the teammate's fault, which is the mirror of the bug being fixed.
#' @keywords internal
NP_ERROR_BLAME_SHARE <- 1

#' Charge a free kick given away to the player who gave it away
#'
#' On from rating vintage v18 (Pete, 2026-11-25, after a neutral gate; plan
#' \code{docs/plans/NP-FREE-AGAINST-AND-TACKLES.md}). "Free Against" is a
#' chains-only row, so with this off the debit stays with the teammate whose
#' disposal came before it (2026 R0: Sam De Koning wears the free Jack Henry
#' gave away). \code{TRUE} adds it to the \code{NP_ERROR_DESCS} route, so
#' \code{NP_ERROR_BLAME_SHARE} of that debit moves to the player named on the
#' Free Against row. It moves the recipient, never the amount, preserving exact
#' 0.000000 Net Points conservation.
#'
#' API coverage note: the AFL chains feed logs "Free Against" on only ~0.25% of
#' box-score frees against (most frees appear only as "Free For" for the
#' winning team), so this rule fires only on the logged subset without altering
#' ledger totals.
#' @keywords internal
NP_FREE_AGAINST_BLAME <- TRUE

#' Share of a turnover's defence pool paid to the chains tackler who forced it
#'
#' 0.5 from rating vintage v18 (Pete, 2026-11-25; 0 turns it off). When a
#' chains-only "Tackle" row follows the opposition's act and the tackler's side
#' holds a \code{defence_pool} payment on that act (the ball was won from the
#' other side), this share of that pool payment is paid to the tackler by name.
#' The amount is unchanged, so exact 0.000000 conservation holds.
#'
#' API coverage note: the AFL chains feed logs "Tackle" rows on only ~0.3% of
#' box-score tackles, so tackle attribution only activates when the API
#' explicitly records the tackle event in chains.
#' @keywords internal
NP_TACKLE_POOL_SHARE <- 0.5

#' Share of a stoppage pool paid to the chains tackler in that stoppage
#'
#' 0.5 from rating vintage v18 (Pete, 2026-11-25; 0 turns it off). When a
#' chains-only "Tackle" row follows a stoppage, this share of the tackler's own
#' side's \code{stoppage_pool} payment on that stoppage is paid to him by name,
#' whatever its sign. Every other tackle is paid nothing.
#' @keywords internal
NP_TACKLE_STOPPAGE_SHARE <- 0.5

#' Share of a lost contest kick's debit charged to the beaten target
#'
#' 1 from rating vintage v18 (Pete 2026-09-11, "charge the beaten target
#' instead of the kicker"; gated 2026-11-12, shipped by click 2026-11-26; 0
#' turns it off). When a kick is lost at a contest the defence won and chains
#' names the kick's target, a team-mate of the kicker, this share of the
#' kicker's turnover debit moves to that target. Never on a turnover
#' \code{NP_ERROR_BLAME_SHARE} already moved. Moves the recipient, never the
#' amount.
#' @keywords internal
NP_NAMED_LOSER_SHARE <- 1

#' A quarter's last act is nobody's loss: its evaporated state goes to the pool
#'
#' `delta_epv` is built within (match, period), so the last row of a quarter
#' has no next row and its delta is `-exp_pts`: the whole remaining position
#' evaporates at the siren and was booked to whoever last touched the ball.
#' 2026: 852 rows, 1,082 points, 5.08 a match, 809 of it on named players (474
#' kicks averaging 1.73). With this on, the row's own share goes to the
#' possessing side's team pool instead; the receiver, contest and ceded parts
#' are unchanged. Also stops the D15 stoppage repricing crossing a quarter
#' boundary. Needs `period` on the play-by-play; the ledger says so when it
#' is missing.
#' @keywords internal
NP_SIREN_TO_POOL <- TRUE

#' Receiver's share of the surprise on an UNCONTESTED retained disposal
#'
#' D6 splits a retained disposal's surprise by the modelled chance of losing
#' it: the receiver gets `1 - p`. On an uncontested mark deep in space p is
#' small, so the receiver took 76 per cent (Lewis +0.47, Weddle +2.22, 2026
#' R1 row 1222). Pete's rule, 2026-09-09: a reception row has two players and
#' they split it -- a flat share, applied only where no contest was fought
#' (`contested == FALSE`); contested kicks keep D6/D8. `NA` restores D6.
#' @keywords internal
NP_UNCONTESTED_RECEIVER_SHARE <- 0.5

#' Difficulty credit: the disposer's share of a turnover's SURPRISE
#'
#' Under `credit = "difficulty"` a turnover splits into the decision term
#' (`EV - before`, always the disposer's) and the surprise (`after - EV`). The
#' disposer keeps this share of the surprise as execution blame; the rest is
#' credit to the defence. Chosen by Pete 2026-09-06 over "decision only" so a
#' kick that was fine in expectation but badly executed still costs its kicker
#' something. Not identifiable from conservation -- the identity holds for any
#' value.
#'
#' Swept 2026-09-08, once Pete asked why the league's best kick (Nick Daicos)
#' had a poor Kick channel: repeatability rises monotonically with this share
#' (0.6535 at 0.30, 0.7561 at 1.00) but so does the correlation with plain kick
#' VOLUME (+0.20 to +0.47) and, moved the other way, the correlation with
#' defensive acts falls to -0.40 at 1.00 -- exactly the positions the team-sum
#' convention was shipped to help. The shipped 0.30 sits close to the
#' volume-neutral point; raising it buys repeatability by making the metric
#' more of a kick counter, which is not a trade to make blind. A move to 0.15
#' is the one live candidate (repeatability 0.6338, kick correlation flat at
#' +0.09) and is queued for the same session that revisits the contest-kick
#' rule, not made here.
#' @keywords internal
NP_BLAME_SHARE <- 0.30

#' Difficulty credit: the slice of a non-turnover disposal paid to the team
#'
#' Pete's rule that every play type has both an individual and a team
#' component: the leads and structure that created the option are nobody's
#' row. Spread by the same rule as the defensive pool. A slice spread flat by
#' time on ground is a pure shrink toward the team average, which is why it is
#' small. Not identifiable from conservation; see `NP_BLAME_SHARE`.
#' @keywords internal
NP_OFFENCE_POOL_SHARE <- 0.10

#' Difficulty credit: the contest winner's share of a ceded contest surprise (D11)
#'
#' When a kick resolves at a contest the defence won, the defence's share of
#' the contest surprise is routed by HOW it was won. An intercept mark is
#' nearly all the marker's; a spoil is half the spoiler's, because the spoil
#' only ends the contest and the pressure around it is other people's work.
#' Keyed by the chains description of the resolving row; anything else gets
#' `NP_CONTEST_WINNER_SHARE_DEFAULT`. Chosen with Pete 2026-09-06 as the defaults
#' for the year-over-year test, not as results.
#'
#' \strong{Raising the spoil share (v14, 0.50 to 0.65) was measured and
#' SHELVED 2026-09-17 --- do not re-queue it on the strength of the derivative
#' below.} The 2026-09-12 derivative sizing (\code{np_contest_winner_share_lever.R})
#' predicted +0.10 on the spoil share moves the forward-defender gap -0.144 a
#' game, from raw, pre-reconciliation payment columns. A real A/B on identical
#' rows (\code{np_v14_spoil_share_effect.R}) found the RAW gap narrows only
#' 0.082, and the PUBLISHED gap (after \code{.np_team_margin()} reconciliation)
#' actually WIDENS 0.012, sign-reversed for key defenders specifically
#' (raw +0.068, published -0.013). Cause: \code{.np_team_margin()}'s
#' TOG-weighted pool spread shares the shrunk pool's loss across the whole
#' team, while the gain concentrates on the one named winner --- a
#' redistribution step the derivative never modelled. Any lever sized off raw
#' ledger columns needs re-sizing against the published number before it is
#' trusted. See NEXT-STEPS.md / DECISIONS.md 2026-09-17 for the full finding.
#'
#' Unlike the v12 and v13 fixes this is a JUDGEMENT, not a bug: 0.50 encodes
#' the view that a spoil only ends the contest and the pressure around it is
#' other people's work. Pete's reasoning for wanting 0.65 (2026-09-12): a
#' spoil is a real individual act, the defender got there and beat his man,
#' but still less wholly his than a clean intercept mark, because a spoil
#' leaves the ball live and what happens next is often somebody else's --- the
#' football case for the move still stands even though the measured ledger
#' effect does not deliver what was predicted.
#' @keywords internal
NP_CONTEST_WINNER_SHARE <- c(
  "Contested Mark" = 0.80, "Uncontested Mark" = 0.80, "Mark On Lead" = 0.80,
  "Pack Mark (P)" = 0.80, "Pack Mark (O)" = 0.80,
  "Spoil" = 0.50, "Spoil gaining possession" = 0.50, "Spoil ineffective" = 0.50
)

#' Fallback for `NP_CONTEST_WINNER_SHARE`
#' @keywords internal
NP_CONTEST_WINNER_SHARE_DEFAULT <- 0.50

#' Difficulty credit: the ball-winner's share of a ceded ground ball, by act (D11)
#'
#' Under difficulty credit the flat `NP_BALL_WINNER_SHARE` gives way to a share
#' for WHAT the winner did on the next row: a mark or a free is nearly all his,
#' a loose ball is mostly the pressure that made it loose. Chosen with Pete
#' 2026-09-06 as defaults for the year-over-year test.
#' @keywords internal
NP_BALL_WINNER_SHARE_BY_ACT <- c(
  "Uncontested Mark" = 0.80, "Contested Mark" = 0.80, "Mark On Lead" = 0.80,
  "Free For" = 0.80,
  "Loose Ball Get" = 0.30, "Hard Ball Get" = 0.30, "Loose Ball Get Crumb" = 0.30,
  "Gather" = 0.30, "Gather From Hitout" = 0.30, "Gather from Opposition" = 0.30,
  "Handball Received" = 0.30, "Ground Kick" = 0.30
)

#' Fallback for `NP_BALL_WINNER_SHARE_BY_ACT`
#' @keywords internal
NP_BALL_WINNER_SHARE_BY_ACT_DEFAULT <- 0.30

#' Weights of the four context components in `spread = "context"` (D12)
#'
#' Observed pairing outranks the mirror prior, because mirror alone widened the
#' forward/defender gap (EPV-NET-POINTS.md s5). A component with no support in
#' a pool drops out and the rest renormalise. Defaults for the year-over-year
#' test, not results.
#' @keywords internal
NP_CONTEXT_WEIGHTS <- c(pair = 0.40, acts = 0.30, mirror = 0.20, tog = 0.10)

#' Stoppage rows the ledger can allocate (D15)
#'
#' Centre bounces, ball-ups and boundary throw-ins carry no team, so their value
#' -- about 30 points of gross swing a match in 2026 -- fell into the
#' reconciliation residual and was spread by time on ground. Under
#' `stoppages = "allocate"` each is valued at a neutral baseline for its type and
#' location and the swing to the first possession is paid to the side that won
#' it (rucks, the first-possession player, the pool) and worn by the side that
#' lost it.
#' @keywords internal
NP_STOPPAGE_DESCS <- c("Centre Bounce", "Ball Up Call", "Out of Bounds")

#' First-possession descriptions that name a hitout, and the ruck's own gather
#' @keywords internal
NP_STOPPAGE_HITOUT_DESCS <- "Gather From Hitout"

#' @rdname NP_STOPPAGE_HITOUT_DESCS
#' @keywords internal
NP_STOPPAGE_RUCK_OWN_DESCS <- "Ruck Hard Ball Get"

#' Share of a stoppage swing worn by the side that lost it
#'
#' The swing is one quantity in the home-margin frame: what the winning side is
#' credited and what the losing side is debited must add to it, exactly as a
#' turnover's blame and credit do. 0.5 by symmetry -- a lost hitout is as much
#' the loser's doing as the winner's. Not identifiable from conservation.
#' @keywords internal
NP_STOPPAGE_LOSER_SHARE <- 0.50

#' How a side's half of a stoppage swing splits, by how the ball came out (D15)
#'
#' Pete's splits, 2026-09-06: a gather from a hitout is mostly the tap; a ground
#' ball or free is mostly the player who won it; a ruck's own hard-ball get is
#' his. `ruck` is shared between a team's rucks by `hitouts_to_advantage` that
#' match (winning side) or `ruck_contests - hitouts` (losing side). With no ruck
#' credited on a side, that share joins its pool. All (Y) defaults for the
#' year-over-year test.
#'
#' \strong{`ground` corrected 2026-09-10.} A real row (930, Sydney v Carlton R1:
#' Rowbottom's Hard Ball Get off a scrambled centre bounce) showed the ruck's
#' nominal 20% diluted across every contesting ruck by weight -- Grundy 0.074,
#' Amartey 0.005 against Rowbottom's 0.198 -- and read, to Pete, as far too
#' small: "there should be like any other reception row for now where disposer
#' (ruck tapping it out) and receiver get roughly equal share." Ground moves to
#' 0.35/0.35 (was 0.20/0.50), pool unchanged at 0.30 -- an explicit baseline for
#' now, to be tuned once it is checked against real predictive value, not
#' repeatability alone (D19). `hitout` is untouched: that split already favours
#' the tap deliberately (0.50 over 0.30), Pete's own earlier call, and this
#' correction was about the ground case specifically.
#' @keywords internal
NP_STOPPAGE_SPLIT <- list(
  hitout   = c(ruck = 0.50, player = 0.30, pool = 0.20),
  ruck_own = c(ruck = 0.00, player = 0.80, pool = 0.20),
  ground   = c(ruck = 0.35, player = 0.35, pool = 0.30)
)

#' Width, in metres, of the location bands the stoppage baseline is averaged in
#' @keywords internal
NP_STOPPAGE_BAND_M <- 20

#' Expected range for the fitted stoppage win rate, and the range that aborts
#'
#' A stoppage is a contest between two sides, so P(home wins) must sit near a
#' coin flip wherever on the ground it happens. Pete's sense check, 2026-09-09:
#' roughly 55% defending your own end, 45% attacking, 50% in the middle. The
#' measured gradient runs the same way but is far flatter than that -- the fit
#' spans 48.4% to 51.8% across the whole ground, and the trend does not clear
#' noise (1 df test on 18,309 stoppages, p = 0.17). The warn band is set at his
#' expectation so an unusual season gets looked at; the abort band is set well
#' outside it, because a fit that far from even is a broken win model or a
#' broken coordinate frame rather than a real football effect.
#' @keywords internal
NP_STOPPAGE_WIN_WARN <- c(0.45, 0.55)

#' @rdname NP_STOPPAGE_WIN_WARN
#' @keywords internal
NP_STOPPAGE_WIN_ABORT <- c(0.35, 0.65)

#' Minimum cell observations before a fitted stoppage win rate counts toward the sense check (torp#225)
#'
#' The range check above is calibrated against a full season -- thousands of
#' stoppages, 28 type x band x corridor cells all well populated. Run against
#' a single live round instead (\code{inthegame-blog}'s
#' \code{enrich-live-chains.R} calls the same pipeline on whatever the
#' current round has played so far), the same 28 cells split maybe 180
#' stoppages between them: median cell \code{n} around 4-5, several cells
#' with \code{n = 1}. A cell that thin can carry a fitted \code{p_home} well
#' away from 50% purely from the GLM being evaluated at an unusual
#' \code{x_home} with almost nothing anchoring it there -- not a broken
#' model, a small sample. Measured on a real 2-match slice (2026 R1): the
#' unfiltered range was 40.6-53%, uncomfortably close to the 65% ceiling
#' that actually tripped in production; restricting to cells with
#' \code{n >= NP_STOPPAGE_WIN_MIN_N} narrowed it to 43.3-53%, and every one
#' of the worst-fitted cells by \code{|p_home - 0.5|} had \code{n} of 1-3.
#'
#' Does not touch the season-scale check's power: on a real 2025 season
#' (216 matches), only 2 of 43 cells fall below this floor, and excluding
#' them left the season's overall range unchanged (46.2-54% either way,
#' both thin cells' p_home already sat mid-band). So this doesn't weaken
#' \code{NP_STOPPAGE_WIN_ABORT}'s ability to catch a genuinely broken model
#' or frame -- it only stops a handful of coin-flip-sized live cells from
#' being read as evidence of one.
#' @keywords internal
NP_STOPPAGE_WIN_MIN_N <- 5

#' Lower edges, in metres, of the corridor-to-boundary bins a stoppage is cut into
#'
#' Distance from the centre corridor, `abs(y)`. A throw-in tight against the
#' boundary and a ball-up in the corridor are not the same proposition even at
#' the same distance from goal: measured over 2026, holding stoppage type and
#' 20m band fixed, the neutral baseline spreads 0.35 points across these bins on
#' average and 0.54 in the defensive 50, against a mean stoppage swing of 0.66.
#' It moves the VALUE only -- who wins stays 48-52% in every bin.
#' @keywords internal
NP_STOPPAGE_Y_BREAKS <- c(0, 15, 30)

#' Strength of the shrink from a stoppage band's own mean toward its type's mean
#'
#' Read as a number of prior observations: a band with `n` real stoppages keeps
#' `n / (n + NP_STOPPAGE_SHRINK_N)` of its own mean and takes the rest from the
#' overall mean for that stoppage type. It exists because the true stoppage
#' location (from chains, since 2026-09-09) reaches ground that the previous,
#' outcome-derived location never did -- the deep pockets, where a season leaves
#' one or two ball-ups in a band. Such a cell would otherwise set its baseline
#' from a single observation, which is exactly that stoppage's own outcome, and
#' pay its winner nothing. At 20 the pull is negligible wherever there is real
#' support (1.5% at n = 1,277) and near-total at n = 1.
#' @keywords internal
NP_STOPPAGE_SHRINK_N <- 20

#' Route 50m-penalty march EPV windfalls into the attacking team pool
#'
#' When a player wins a mark or free kick and is awarded a 50m penalty, the
#' EPV jump from marching 50m forward sits on the set-piece row's `delta_epv`
#' (+1.65 pts per 50m across 2021-2026, ~+592 pts in 2026). Previously 100% of
#' that jump paid into the marker's individual `np_direct` for jogging 50m
#' unopposed. When \code{TRUE}, `p_50m_march * own_hm` on each set-piece row
#' (using the smooth probability from \code{score_50m_penalty_prob()}) routes
#' out of `own_hm` into `team_hm` (`attack_pool`), preserving exact
#' team-match conservation and lifting year-over-year Net Points stability
#' (0.6297 -> 0.6317 overall, 0.6178 -> 0.6194 within-position across 2021-2026).
#' @keywords internal
NP_50M_ATTACK_POOL <- TRUE

#' Share of the conceding side's free-kick blame pool spread by box-score frees against
#'
#' Chains logs explicit `"Free Against"` rows on only ~0.06% of AFL free kicks,
#' so ~74% of infringer debits leaked onto teammates via TOG (`|FF/FA| = 4.04x`
#' across 57,404 player-games in 2021-2026: `+0.694` per Free For vs `-0.172`
#' per Free Against despite FA YoY r = +0.654). Mirroring
#' \code{NP_POOL_DACTS_SHARE = 0.5} for unnamed defensive credit, in
#' \code{.np_team_margin()} the conceding side's unnamed negative pool on
#' \code{NP_FREE_FOR_DESCS} rows and on rows immediately preceding an opponent's
#' \code{NP_FREE_FOR_DESCS} row (`pool_fa`, strictly disjoint from `pool_d` by
#' sign) is split `1 - k_fa` by time on ground and `k_fa` by each player's
#' share of his team's box-score `frees_against` (falling back cleanly to TOG
#' when `frees_against` is absent or zero). At 0.50 across 2021-2026: exact
#' conservation (max gap 5.7e-14), `|FF/FA|` drops 4.04x -> 1.08x (`+0.675` vs
#' `-0.627`), and key-forward vs key-defender gap narrows 0.251 -> 0.232.
#' @keywords internal
NP_FA_POOL_SHARE <- 0.50

#' Play-by-play descriptions representing free kicks awarded to a team
#' @keywords internal
NP_FREE_FOR_DESCS <- c(
  "Free For", "Free For: In Possession", "Free Advantage",
  "Free For: Off The Ball", "Free For: Before the Bounce"
)

#' Set-piece descriptions that can precede a 50m-penalty march
#' @keywords internal
NP_50M_SET_PIECE_DESCS <- c(
  "Uncontested Mark", "Contested Mark", "Mark On Lead",
  "Free For", "Free For: In Possession",
  "Free For: Off The Ball", "Free For: Before the Bounce"
)

#' Disposal descriptions that complete a 50m-penalty march
#' @keywords internal
NP_50M_DISP_DESCS <- c("Kick", "Handball", "Ground Kick")

#' Frozen 2-component tied-covariance GMM parameters for 50m penalty scoring
#'
#' Fitted strictly on seasons 2021-2023 on `(adv_ratio, shortfall / 20, log1p(dt_sec))`
#' with tied covariance (exact linear log-odds, globally monotonic with zero
#' Gaussian tail reversal) plus smooth logistic forward-advance physical gates.
#' Weights stored at 4 decimal places for JSON manifest round-trip parity.
#' Detects 100% of explicit forward chains 50m events (p >= 0.95) while assigning
#' p < 0.001 to stationary set shots and normal 10m play-ons.
#' @keywords internal
NP_50M_GMM_PARAMS <- list(
  intercept      = -4.9531,
  w_adv_ratio    =  4.4013,
  w_shortfall_20 = -12.6841,
  w_log_dt       =  5.3713,
  gate_dx_mid    = 14.0,
  gate_dx_scale  =  2.0,
  gate_gx_mid    = 18.0,
  gate_gx_scale  =  2.0
)

#' Whether non-TOG-adjusted rate stats count unplayed rounds as exposure
#'
#' dream_team_points and rating_points use one unit of exposure per row. With
#' \code{FALSE} (published up to rating vintage v17) a round the player was
#' rostered for but not selected still adds one unit of exposure with nothing
#' in the numerator, so the per-game rate is deflated for anyone who misses
#' rounds. With \code{TRUE} (from v18; Pete decided 2026-11-24 after walking
#' real rows) only games played count as exposure (finding B69 in
#' docs/reviews/CODEBASE-REVIEW-2026-10-17.md of the torpverse repo; measured
#' 2025-26: 19,053 of 38,982 stat-rating rows are availability-only). It moves
#' the published dream_team_points_* and rating_points_* columns only: no PSR,
#' OSR or DSR coefficient reads them (checked 2026-11-26), so TORP does not move.
#' It is in \code{.rating_defining_constants()} all the same, so the vintage
#' guard sees any change to it.
#' @keywords internal
STAT_RATE_NONTOG_EXCLUDE_UNPLAYED <- TRUE

#' Whether a player with no position from his games takes his club listing
#'
#' A stat rating's prior is the average of the player's position group, and the
#' position comes from the games he has played before the reference date. A
#' player with none (every debutant, before his first game) has no position, so
#' his prior is the league-wide average: in 2025 that was all 100 debut games,
#' and a ruck debutant was given 1.6 hitouts against 23.3 actual. With
#' \code{TRUE} such a player takes his club listing for the reference season
#' (\code{listed_pos_group}, from the rosters given to
#' \code{.prepare_stat_rating_data()}; never a later season's). Measured on the
#' 2025 debuts, the miss per game falls from 5.23 to 3.48 disposals and 2.19 to
#' 0.68 hitouts (torpverse docs/plans/STAT-PREDS-PLAN.md, P5; Pete decided
#' 2026-11-27 to fix it in the ratings). \code{FALSE} is the behaviour published
#' up to v18; \code{TRUE} from v19. It moves published stat ratings and so PSR,
#' and it is in \code{.rating_defining_constants()}.
#' @keywords internal
STAT_RATE_LISTED_POS_PRIOR <- TRUE


# EP Causal Prior-Shift Calibration Constants
# -------------------------------------------
# Post-hoc 5-class Bayes prior-shift calibration for the uniform-trained EP
# model (R/ep_prior_shift.R). Verified strictly temporally on 2025 (stable,
# neutral dLL = +0.00011, p = 0.703) and 2026 (scoring surge +9.8 pts/match,
# dLL = -0.00113 [-0.00177, -0.00044], p = 0.0010, cutting exp_pts bias -69%
# overall and -83% in R7-GF).

#' Canonical 5-class EP outcome column order
#' @keywords internal
EP_CLASS_NAMES <- c("opp_goal", "opp_behind", "behind", "goal", "no_score")

#' Default match half-life for causal EP class-prior EWMA
#' @keywords internal
EP_PRIOR_SHIFT_HALFLIFE_MATCHES <- 40

#' Default pseudo-match shrinkage strength toward the training-window EP prior
#' @keywords internal
EP_PRIOR_SHIFT_PRIOR_N <- 20

#' Empirical 2021-2025 EP training-window class frequencies (n = 1,749,117 rows)
#' @keywords internal
EP_PRIOR_SHIFT_TRAIN_DEFAULT <- c(
  opp_goal   = 0.1879,
  opp_behind = 0.1757,
  behind     = 0.2600,
  goal       = 0.3122,
  no_score   = 0.0642
)
