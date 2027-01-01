# Global variable declarations for R CMD check
# =============================================
# This file declares variables used in non-standard evaluation (NSE) contexts
# such as data.table and dplyr operations to avoid "no visible binding" NOTEs.

#' @importFrom stats binomial coef complete.cases gaussian lm pchisq quantile sd var setNames weighted.mean
#' @importFrom utils head tail
#' @importFrom lubridate tz
NULL

# data.table special symbols and env-variable patterns
utils::globalVariables(c(".", ".N", ".I", ":=", "..keep", "..cols_present"))

# data.table column names used in NSE
utils::globalVariables(c(
  # Match/game identifiers
  "match_id", "season", "round_number", "roundnum", "period", "display_order",

  # Team variables
  "team", "team_id", "home", "home_team", "home_team_id", "home_team_abbr",
  "home_team_name", "away_team", "away_team_id", "away_team_abbr",
  "away_team_name", "team_id_mdl",

  # Score variables
  "home_points", "away_points", "home_points_row", "away_points_row",
  "pos_team_points", "opp_team_points", "pos_points", "pos_points_team_id",
  "points_diff", "points_row", "points_row_na", "points_shot", "points_team_id",
  "model_points",

  # Position/location variables
  "x", "y", "goal_x", "venue_length",
  "x_pitch", "y_pitch", "lead_x_fix", "lead_y_fix",
  "prev_x", "prev_y", "next_x", "next_y", "jump_dist", "next_jump",
  "dist_as_is", "dist_flipped",
  "flip_prev", "flip_next", "total_asis", "total_flip",
  "next2_x", "next2_y", "flip_pair_to_next2",
  "n_shots", "player_id_shot",
  "level", "coefficient", "xg_skill", "xg_skill_se",

  # Time variables
  "period_seconds", "time_remaining", "min_seconds", "max_seconds",
  "est_qtr_elapsed", "est_qtr_remaining",
  "est_match_elapsed", "est_match_remaining",
  ".play_delta", ".lag_desc", "score_urgency",

  # Chain/play variables
  "chain_number", "phase_of_play", "play_type", "description",
  "shot_at_goal", "shot_display", "max_shot_display",
  "end_of_qtr", "end_of_chain", "throw_in", "final_state",

  # Scoring/goal variables
  "tot_goals", "is_goal_row", "scoring_team_id", "opp_id",
  "lead_opp_id", "lag_opp_id", "lag_desc_tot", "lead_desc",
  "is_lead_kickin", "lag_points_row",

  # Model labels
  "label_ep", "label_wp", "next_score",

  # Player variables
  "player_id", "player_given_name", "player_surname",
  "player_name_given_name", "player_name_surname", "player_position",
  "position_group", "lineup_position", "listed_position",

  # TORP rating variables
  "torp", "torp_shift", "epr", "epr_recv", "epr_disp", "epr_spoil", "epr_hitout",
  # Display-only channel: epr_spoil + epr_hitout, built in team_profile.R's
  # print method. No published column of this name exists.
  "contest",
  "torp_home_round", "torp_away_round", "home_torp", "away_torp",
  "epv_adj", "epv_recv_adj", "recv_sum",
  "epv_disp_adj", "disp_sum", "epv_spoil_adj", "spoil_sum",
  "epv_hitout_adj", "hitout_sum", "weight_gm", "wt_gms", "wt_tog", "tog_sum", "utc_start_time",
  "days_diff", "days_eff", ".last_days", "age_delta", "wt_recv", "wt_disp", "wt_spoil", "wt_hitout",
  "wt_gms_recv", "wt_gms_disp", "wt_gms_spoil", "wt_gms_hitout",
  "pred_tog", "pred_selection", "pred_cond_tog",
  ".tog_safe", "tog_safe", "tog_wt", "lineup_tog",
  "i.squad_selection_rating", "i.cond_tog_rating", "i.n_80s", "i.wt_80s",
  "psv_raw", "psv_p80", "psv", "osv_p80", "osv", "dsv_p80", "dsv",
  "torp_value", "torp_value_p80",

  # data.table join prefixes
  "i.epr", "i.torp_shift_away", "i.torp_shift_home", "i.pred_margin", ".mid_chr", "pred_margin",

  # Model evaluation variables
  "auc", "log_loss", "bin", "pred_decile", "estimate", "result",
  "mean_predicted", "mean_actual", "se", "count",

  # Player profile aggregation variables
  "full_name_norm", "firstName", "surname", "providerId",
  "goals", "behinds", "shots_at_goal", "disposals", "kicks",
  "handballs", "inside50s", "marks", "tackles",
  "contested_possessions", "clearances",
  "disposal_efficiency", "time_on_ground_percentage",
  "games",

  # create_player_game_data variables
  "delta_epv", "pos_team", "wpa", "home_away", "lead_player", "lead_player_id", "is_intercept_mark", "lead_desc_tot",
  "round_week", "opp_tm", "epv_recv", "epv_disp", "epv_spoil", "epv_hitout",
  "epv", "receptions", "disposals_pbp", "opponent",
  "bounces", "hitouts",
  "position", "round_number",
  "player_name", "given_name", "surname", "jumper_number", "captain",

  # create_player_game_data stat columns
  "uncontested_possessions", "marks_inside50",
  "contested_marks", "metres_gained", "intercepts", "rebound50s",
  "one_percenters", "frees_for", "frees_against", "clangers",
  "turnovers", "score_involvements", "goal_assists",

  # clean_model_data_epv_dt variables (data.table EPV pipeline)
  "lead_x_tot", "lead_y_tot", "lag_ti_flt", "lead_ti_flt",
  "mirror", "opp_points",
  "tmp_lag1_ti", "tmp_lag2_ti", "tmp_lag1_tm", "tmp_lag2_tm", "tmp_lag3_tm",

  "tmp_lag1_x", "tmp_lag2_x", "tmp_lead1_x", "tmp_lead2_x",
  "tmp_lead1_tm", "tmp_lead2_tm",
  "lv_lag1_x", "lv_lag1_y", "lv_lag1_gx", "lv_lag5_gx",
  "lv_lag1_ps", "lv_lag5_ps", "lv_lag1_tm", "lv_lag5_tm",
  "lv_lead1_x", "lv_lead1_y",
  "lv_lag1_desc", "lv_lead1_desc", "lv_lag1_pn", "lv_lead1_pn",
  "lag_goal_x", "lag_goal_x5", "lag_time5", "speed1", "speed5"
))

# WP credit variables
utils::globalVariables(c(
  "wp_credit", "wp_disp_credit", "wp_recv_credit",
  "n_disposals", "n_receptions",
  "max_play_wpa", "max_play_display_order", "max_play_role",
  "disp_share",
  "has_receiver", "disp_wpa", "recv_wpa",
  "disp_peak_wpa", "disp_peak_do", "recv_peak_wpa", "recv_peak_do"
))

# WPA credit pipeline variables (position-adjusted + centered + per-80)
utils::globalVariables(c(
  "wp_credit_adj", "wp_disp_credit_adj", "wp_recv_credit_adj",
  "wp_credit_p80", "wp_disp_credit_p80", "wp_recv_credit_p80",
  "wp_credit_c", "wp_disp_credit_c", "wp_recv_credit_c"
))

# Skill estimation variables
utils::globalVariables(c(
  "avail_only", ".played", "roster_pos_group", "listed_pos_group", "i.listed_pos_group", "x.listed_pos_group",
  "round_idx", "first_season", "first_round",
  "tog", "tog_denominator", "match_date_rating", "days_since", "decay_wt",
  "wt_attempts",
  "alpha_post", "beta_post",
  "position_group", "wt_games",
  "disposal_efficiency_pct_x_disposals",
  "mu0", "alpha0", "w_num", "w_den",
  ".wnum", ".wden", ".w_col", ".w_rate", ".total_rating",
  ".eff_successes", ".eff_attempts", ".eff_w",
  ".raw_num", ".raw_den", ".raw_succ", ".raw_att", ".wt_att",
  ".raw_vals", ".raw_tog",
  "pos_group", "modal_pos", "i.pos_group", "i.modal_pos",
  "lineup_position", "lp_pos_group", "team_pos_group", "i.team_pos_group",
  "i.n_games", "i.wt_games", "ref_date",
  "..keep_cols", "..skill_cols", "..rating_cols", "..lower_cols", "..upper_cols",
  "..lower_present", "..upper_present", "..raw_cols",
  ".d", ".base_w", "join_d", "ref_idx", "grp", "cum_num", "cum_den",
  "i.grp", "i.ref_idx", "i.player_name", "i.cum_num", "i.cum_den",
  "i.grand_mean", "i.pos_mean", "i.grand_prop", "i.pos_prop",
  "x.cum_num", "x.cum_den",
  "grand_mean", "pos_mean", "grand_prop", "pos_prop",
  "ref_d_val"
))

# Batch rating variables
utils::globalVariables(c(
  "match_idx", "match_idx_max", "match_ref", "date_val", "round_val",
  "wt_gms_raw"
))

# PSR variables
utils::globalVariables(c("psr_raw", "psr", "psr.x", "psr.y", "psr_diff",
                          "home_psr", "away_psr", "psr_week",
                          "osr", "dsr",
                          "effective_disposals", "effective_kicks",
                          "game_psr", "game_osr", "game_dsr"))

# explain_player_game / explain_player_plays variables
utils::globalVariables(c(
  "component", "raw_value", "stat", "rate", "team_status", "opp",
  ".row_idx", "is_play", "recv_credit", "disp_credit", "marker"
))

# player_credit.R stat columns
utils::globalVariables(c(
  "spoils", "pressure_acts", "def_half_pressure_acts",
  "hitouts_to_advantage", "ruck_contests", "ground_ball_gets"
))

# match_model.R columns
utils::globalVariables(c(
  "venue_name", "venue_timezone",
  "home_goals", "home_behinds", "away_goals", "away_behinds",
  "round_number.x"
))

# rlang .env pronoun
utils::globalVariables(c(".env"))

# team_elo.R — join_elo_diff_to_team_mdl_df() (C6 elo_diff feature, 2026-07)
utils::globalVariables(c(
  "team_name_x_chr", "team_name_y_chr",
  "elo_pre_x", "elo_pre_y", "elo_current_x", "elo_current_y"
))

# clean_pbp.R — chain-team coordinate orientation backward-compat
utils::globalVariables(c(
  "chain_team_id", "coord_team_id", "mp_home_team_id", "coord_home_team_id",
  "shot_row"
))

# Contest extraction variables
utils::globalVariables(c(
  ".next_desc", ".next_player_id", ".next_team_id", ".next_x", ".next_y",
  "player1_id", "player2_id",
  "team1_id", "team2_id", "player1_desc", "player2_desc",
  "contest_type", "outcome", "winner", "p1_won",
  "p1_wins", "p1_win_pct", "total",
  "matchId", "displayOrder", "playerId", "teamId", "periodSeconds"
))

# Ladder / season simulation variables
utils::globalVariables(c(
  "sim_id", "played", "wins", "draws", "losses",
  "points_for", "points_against", "percentage", "ladder_points", "rank",
  "score_for", "score_against", "margin",
  "home_score", "away_score",
  "gf", "ga", "h2h_pts", "h2h_pf", "h2h_pa", "h2h_pct", "lot",
  "finals_finish", "finals_wins", "made_gf", "won_gf",
  "pred_xtotal",
  "avg_wins", "avg_losses", "avg_draws", "avg_percentage", "avg_rank",
  "avg_pf_pg", "avg_pa_pg", "last_pct",
  "residual", "residual_mean", "residual_se", "home_residual", "away_residual", "i.residual",
 "top_10_pct", "top_8_pct", "top_6_pct", "top_4_pct", "top_2_pct", "top_1_pct",
  "w10", "w90",
  "made_finals_pct", "avg_finals_wins", "made_gf_pct", "won_gf_pct",
  "lose_wildcard_pct", "lose_elim_pct", "lose_semi_pct", "lose_prelim_pct",
  "i.pred_xtotal", "i.torp", "i.torp_boost", "i.pred_home_team",
  "return_round", "player_boost", "..pr_cols", "..rat_cols", "player",
  "injury", "estimated_return", "player_norm", "tm_rnk",
  "scraped_at", "updated", "round_start", "key",
  "tog_frac", "epv_p80", "epv_recv_p80", "epv_disp_p80", "epv_spoil_p80", "epv_hitout_p80",
  "epv_raw", "epv_recv_raw", "epv_disp_raw", "epv_spoil_raw", "epv_hitout_raw",
  "epv_c", "epv_recv_c", "epv_disp_c", "epv_spoil_c", "epv_hitout_c",
  "epv_pg", "avg_tog"
))

# Match model variables
utils::globalVariables(c(
  # Fixture/temporal features
  "utc_dt", "local_dt", "local_start_time_str", "venue.name", "venue.timezone",
  "game_year", "game_month", "game_yday", "game_mday", "game_wday", "game_wday_fac",
  "game_hour", "game_date_numeric", "timezone",
  "game_prop_through_year", "game_prop_through_month", "game_prop_through_week",
  "game_prop_through_day", "game_year_decimal",
  "compSeason.year", "team_name_season",

  # Position diff columns (only int_diff is referenced; the per-position
  # _diff names have all been refactored away into vectorised access)
  "int_diff",

  # Phase/group position columns
  "def", "mid", "fwd", "int",
  "backs", "half_backs", "midfielders", "followers", "half_forwards", "forwards",
  "key_def", "med_def", "midfield", "med_fwd", "key_fwd", "rucks", "other_pos",
  "CB", "BP", "HBF", "W", "MIDS", "HFF", "FP", "CF",

  # Individual position columns
  "BPL", "BPR", "FB", "HBFL", "HBFR", "CHB",
  "WL", "WR", "C", "R", "RR", "RK",
  "HFFL", "HFFR", "CHF", "FPL", "FPR", "FF",

  # TORP rating diffs
  "epr_diff", "epr_ratio", "epr_recv_diff", "epr_disp_diff",
  "epr_spoil_diff", "epr_hitout_diff",

  # Phase matchup columns
  "hoff_adef", "hmid_amid", "hdef_afwd", "hint_aint",

  # Score/result columns in match model
  "home_shots", "away_shots", "score_diff", "shot_diff", "team_shots",
  "harmean_shots", "shot_conv", "shot_conv_diff",
  "xscore_diff", "team_xscore", "win",
  "total_score", "total_shots", "total_xpoints", "total_points",
  "total_xpoints_adj",
  "home_xscore", "away_xscore",

  # xG join columns (results schema — kept via rename in .build_team_mdl_df)
  "homeTeamScore.matchScore.totalScore", "homeTeamScore.matchScore.goals",
  "homeTeamScore.matchScore.behinds",
  "awayTeamScore.matchScore.totalScore", "awayTeamScore.matchScore.goals",
  "awayTeamScore.matchScore.behinds",
  "match.matchId", "match.utcStartTime",

  # Fixture-schema score columns (from get_afl_results)
  "home.score.totalScore", "home.score.goals", "home.score.behinds",
  "away.score.totalScore", "away.score.goals", "away.score.behinds",
  "utcStartTime",

  # Distance/familiarity/rest
  "log_dist", "distance", "venue_lat", "venue_lon", "team_lat", "team_lon",
  "familiarity", "cum_total_games", "cum_venue_games",
  "days_rest", "log_dist_diff", "familiarity_diff",
  "days_rest_diff", "days_rest_diff_fac",

  # Weather columns
  "temp_avg", "wind_avg", "humidity_avg", "precipitation_total",
  "log_wind", "log_precip", "is_roof",

  # Weight columns
  "weightz", "shot_weightz",

  # GAM prediction columns
  "pred_tot_xscore", "pred_xscore_diff", "pred_conv_diff",
  "pred_score_diff", "pred_win",
  "gam_pred_tot_xscore", "gam_pred_xscore_diff", "gam_pred_conv_diff",
  "gam_pred_score_diff", "gam_pred_win",
  "bits", "tips", "mae",

  # Aggregation/join columns
  "team_type_fac", "venue_fac", "count",
  "team_name_adj", "home_ground", "venue_adj",

  # .x/.y suffixed columns from self-join
  "epr.x", "epr.y", "epr_recv.x", "epr_recv.y",
  "epr_disp.x", "epr_disp.y", "epr_spoil.x", "epr_spoil.y",
  "epr_hitout.x", "epr_hitout.y",
  "def.x", "def.y", "mid.x", "mid.y", "fwd.x", "fwd.y", "int.x", "int.y",
  # Per-position .x/.y merge columns are unused (vectorised access replaced
  # them); only the position aggregates above are still referenced.
  "team_name.x", "team_name.y",
  "team_name_season.x", "team_name_season.y",
  "log_dist.x", "log_dist.y",
  "familiarity.x", "familiarity.y",
  "days_rest.x", "days_rest.y",
  "team_type_fac.x",
  "season.x",
  "venue.x",
  "count.x",
  "game_year_decimal.x",
  "game_prop_through_year.x",
  "game_prop_through_month.x",
  "game_wday_fac.x",
  "game_prop_through_day.x",

  # Lineup processing
  "lineup_tog", ".unknown_pos", "teamName", "teamType",
  "player.playerId", "lineup_position", "position_group",

  # Weather forecast
  "Latitude", "Longitude", "temperature_2m", "wind_speed_10m",
  "relative_humidity_2m", "kickoff_utc", "time",

  # Predictions pipeline specific
  "epr_week", "epr_recv_week", "epr_disp_week",
  "epr_spoil_week", "epr_hitout_week",
  "n_players", "team_tog_sum",
  "home_boost", "away_boost", "boost",
  "type_anti", "Ground",

  # Predictions pipeline output
  "week", "source", "pred_xtotal", "model_version",

  # Backfill helper
  ".actual_margin",

  # Fixture/join schema columns
  "home.team.providerId", "away.team.providerId", "team.providerId",
  "team_name", "team_type", "venue", "match_date", "precipitation",

  # Predictions pipeline
  "home_epr", "away_epr", "start_time", "players",
  "pred_margin", "epr_diff", "use_roster",
  "epr_week", "epr_recv_week", "epr_disp_week", "epr_spoil_week",
  "epr_hitout_week", "psr_week", "osr_diff", "dsr_diff",
  "torp_diff", "torp.x", "torp.y",

  # Final ladder
  "win_prob", "is_played", "expected_wins", "expected_losses",
  "i.pred_win", "i.pred_margin", "i.pred_xtotal",
  "pred_home", "flipped"
))

# Team profile variables
utils::globalVariables(c(
  "pf", "pa", "loss", "draw", "round", "last_match",
  "..mean_cols", "..sum_cols", "..display_cols"
))

# torp_movers variables
utils::globalVariables(c("change", "direction", "prev", "curr"))

# Opponent adjustment variables
utils::globalVariables(c(
  "team_conceding", "opp_wt", "avail_only",
  # EPV opponent adjustment
  "epv_opp_adj", "defending_team", "attacking_team",
  "epv_allowed", "epv_allowed_avg", "n_def_games",
  "league_avg", ".tog_safe", ".team_tog", ".tog_share",
  ".player_adj", ".abs_total", "game_date", "decay_wt",
  # EPV _oadj columns
  "epv_recv_oadj", "epv_disp_oadj", "epv_spoil_oadj", "epv_hitout_oadj", "epv_oadj"
))

# Match simulation variables
utils::globalVariables(c(
  "score_value", "time_pct", "score_type",
  "cum_home", "cum_away",
  "home_qtr_score", "away_qtr_score",
  "wp_p10", "wp_p25", "wp_median", "wp_p75", "wp_p90", "wp_mean",
  "score", "team_label"
))

# Plot variables (NSE in ggplot2 aes/data manipulation)
utils::globalVariables(c(
  "total_seconds", "wp", "exp_pts",
  "game_date", "game_number", "rolling_avg",
  "percentile", "stat_name", "category",
  "avg_wins", "pct", "prob",
  # Shot map
  "goal_prob", "behind_prob", "clanger_prob", "xscore", "outcome",
  # Player comparison
  "player_label", "season_fac", "avg_pct"
))

# Opponent adjustment, contest credit, rolling EPV profiles, PSV/PSR
# (data.table NSE column names and ..cols env-variable patterns)
utils::globalVariables(c(
  # Opponent-adjusted stats and EPV (adjust_stats_for_opponents / adjust_epv_for_opponents)
  "..join_cols", "..inj_merge_cols", "osr.x", "osr.y", "dsr.x", "dsr.y",
  "contest_epv_adj", "contest_epv_oadj",
  # Rolling EPV profiles and team residuals
  "team_epv", "season_coef", "season_se",
  # WP trajectory
  "final_margin", "x.margin",
  # Contest credit (aerial 3-way split) in add_contest_vars_dt
  ".next_tid", ".next_pid", "contest_outcome", "contest_epv", "is_target",
  "kick_display_order", "target_player_id", "defender_player_id",
  ".lag1_desc", ".lag1_do", ".lag2_desc", ".lag2_do",
  ".lag3_desc", ".lag3_do", ".lag4_desc", ".lag4_do",
  ".lag5_desc", ".lag5_do",
  # Player game data contest/aerial columns
  "contest_target_id", "is_contest_target_recv",
  "aerial_target_wins", "aerial_target_losses",
  "aerial_def_wins", "aerial_def_losses",
  ".disp_scale",
  # Contextual spoil credit (columns kept; compute_spoil_credit() was removed with v2)
  "spoil_epv_ctx", "spoils_priced",
  ".prev_desc", ".prev_tid", ".prev_x", ".prev_y",
  ".lag1_tid", ".lag2_tid", ".lag3_tid", ".lag4_tid", ".lag5_tid",
  ".kick_lag", ".credit", "kick_team_id",
  ".clear2", ".clear3", ".clear4", ".clear5",
  # PSR/PSV NSE weights
  "wt_80s", ".tog_wt",
  # Seeded stat opponent adjustment (A162, .adjust_stats_seeded)
  ".seed_row",
  # Match data prep: PSR rolling-join keys (closest is a join_by() token,
  # not a real function -- declared here to silence R CMD check globals NOTE)
  ".lineup_key", "psr_key", "closest"
))

# matchup_table.R -- directed matchup table (torp#108)
utils::globalVariables(c(
  "n_total", "n_venue", "host", "visitor", "tier", "match_venue",
  "matchup_id", "away", "p_home", "pred_total"
))

# ratings v2 (FABLE-DEFENDER-VALUE-PLAN.md §7) -- data.table NSE columns
# introduced by the PSR position standardisation and the weekly lineup group.
# R CMD check flags these as "no visible binding"; devtools::test() does not,
# which is why they were missed until the first full check.
# wpa_disp/wpa_recv are pre-existing (wp_credit.R's split of wpa across the
# disposer and receiver); cleared here so the NOTE goes to zero rather than
# leaving a known-benign remainder that future runs learn to ignore.
utils::globalVariables(c(
  ".psr_sd", ".psr_w", "lineup_pos_group", "wpa_disp", "wpa_recv",
  # .attach_weekly_pos() (R/psr_weekly.R)
  ".pid", ".key", ".lpg", "listed_pos_group"
))

# WPA Net Points ledger (R/wpa_net_ledger.R).
utils::globalVariables(c(
  "wpa_net", "wpa_neutral", "wpa_own", "wpa_won", "wpa_team", "wpa_neutral_own", "wpa_neutral_won", "wpa_neutral_team", "p0", "p0_source",
  "i.p0", "i.p0_source", "source", "home_target", "home_win_prob", "got", "want",
  "pred_win", "i.tog", "i.v", "n_sides", "n", "N"
))

# Net Points play-type breakdown (R/np_breakdown.R).
utils::globalVariables(c(
  "paid", "description", "category", "value", "recon", "bd_gap", "family"
))

# Net Points ledger (R/epv_net_points.R) and the v4 engine branch: data.table
# column names used in j / := expressions.
utils::globalVariables(c(
  "in_pbp", "pbp_desc", "pbp_tid", "pbp_pid", "n_home", "n_exp", "x_home", "v_next",
  "band", "baseline", "adj", "prev_same", "adj_here", "adj_from_next", "reprice_hm",
  "is_stoppage", "resolve_desc", "resolve_team", "resolve_player", "resolve_lag",
  "next_desc", "hm", "kind", "is_disp", "scored", "contested", "cont_desc", "csur", "gsur",
  "def_win", "winner_pid", "sgn", "dec", "sur", "dec_hm", "sur_hm", "c_hm", "g_hm",
  "own_hm", "recv_hm", "win_hm", "team_hm", "cede_hm", "cede_c_hm", "stop_hm", "p_hat",
  "psi_row", "rho", "opp_team", "on_roster", "t1", "t2", "teams", "has_winner",
  "spread_hm", "pool_hm", "winner_slot", "loser_pid", "n_pair", "s_pair", "s_acts",
  "s_mirror", "s_tog", "c_pair", "c_acts", "c_mirror", "c_tog", "is_mirror", "w", "wsum",
  "alloc", "def_team", "W", "L", "s_ruck", "s_player", "s_pool", "how", "win_team",
  "lose_team", "sw_win", "sw_lose", "w_win", "w_lose", "v_ruck", "v_pool", "v",
  "np_stoppage", "np_team", "np_contest_won", "np_defensive_won", "np_defensive",
  "np_ceded", "np_direct", "np_residual", "np_raw", "net_points_hm", "net_points", ".sgn",
  "off_home", "off_away", "np_own", "np_won", "np_pool", "v_lost", "share", "tog",
  "def_acts", "ntot", "tot", "terminal", "nt", "npl", "nd", "c_p", "c_decision", "c_cont",
  "c_ground", "c_desc", "c_def_win", "c_winner", "V_branch", "kick_do", "out_desc",
  "out_pid", "decision", "surprise", "V_pre", "V_after", "V_def_hat", "V_att_hat",
  ".season", "n_pid", "n_tid", "att", "def", "role", "resid_expected", "expected", "err",
  "round_first_match", "n_mirror", "tog_mirror", "tog_other", "n_wrong", "denom"
))

# Net Points error-blame re-attribution (.np_error_actor, the payment split).
# data.table NSE columns, declared here or R CMD check raises "no visible
# binding for global variable" as a NOTE -- and this package runs rcmdcheck with
# error_on = "warning", so an undeclared column fails CI rather than nagging.
utils::globalVariables(c(
  ".grp", "err_do", "err_pid", "err_desc", "err_team",
  "act_pid", "act_team", ".err_share"
))

# Three-outcome contest model (EPV3_CONTEST_OUTCOMES = "three"): the branch
# probabilities, the third branch value, and the row-level exclusion columns.
# Same reason as the block above -- rcmdcheck runs with error_on = "warning"
# here, so an undeclared data.table column fails CI rather than nagging.
utils::globalVariables(c(
  "out3", ".b1_description", "kick_shot", "kick_prev",
  "p_other_hat", "p_att_hat", "p_def_hat", "V_oth_hat", "V_branch_hat",
  ".is_other", ".is_att", ".p_att_given", "shot_at_goal"
))

# Columns flagged by R CMD check on 2026-11-18 (207 names across the Net Points
# ledger, EPV v3 contests/disposals, position centring, team RAPM/SPM and AFLW
# features). Each use was checked to sit inside a data.table [ ], :=, setorder(),
# a formula or after $, so none is a dangling plain variable. Generic names
# (i, j, out, pid, keep, ...) are declared package-wide from here on, so R CMD
# check stops flagging them anywhere: for a changed function, read
# codetools::findGlobals(torp:::the_fn, merge = FALSE)$variables instead.
utils::globalVariables(c(
  "..out_cols", "..parts", ".corr", ".cpg", ".ctog", ".cw", ".cx", ".def_acts",
  ".f1_description", ".f2_description", ".f3_description", ".f4_description",
  ".f5_description", ".f6_description", ".got", ".lc_bucket", ".lc_round",
  ".lc_w", ".listed_bucket", ".lp_raw", ".lp_val", ".m", ".new", ".olag",
  ".opp", ".psr_ref", ".rated", ".role_grp", ".target", ".tog_side", "abs_y",
  "aby", "acting", "acts", "aflw_psr_matched", "any_named", "att_x", "back",
  "box", "ceded", "chain_aby", "chain_home", "chain_x", "chain_x_home",
  "channel", "channel_epv", "checkpoint_date", "cont_att", "cont_surprise",
  "conv", "corr", "credit", "dacts", "dcred", "decay_weight", "Delta",
  "doubled", "elo_current_away", "elo_current_home", "elo_pre_away",
  "elo_pre_home", "f1_description", "f2_description", "f3_description",
  "f4_description", "f5_description", "f6_description", "fwd_gain",
  "gain_home", "goal_dist", "got_named", "ground_surprise", "hit",
  "holdout_mse", "home_margin", "home_won", "i", "i..psr_sd", "i.a", "i.b",
  "i.baseline", "i.chain_home", "i.cont_desc", "i.cont_surprise",
  "i.contested", "i.corr", "i.decision", "i.def_win", "i.err_desc",
  "i.err_pid", "i.ground_surprise", "i.last_in_period", "i.n_pair",
  "i.net_points", "i.next_desc", "i.next_player", "i.next_team", "i.off_away",
  "i.off_home", "i.p_hat", "i.period", "i.resid_expected", "i.resolve_desc",
  "i.resolve_lag", "i.resolve_player", "i.resolve_team", "i.s_player",
  "i.s_pool", "i.s_ruck", "i.surprise", "i.sw_lose", "i.sw_win", "i.t1",
  "i.t2", "i.winner_pid", "is_home", "j", "keep", "kick_len", "kick_tid",
  "kick_x", "kick_y", "lam", "last_in_period", "m_career", "m_listed",
  "m_prior", "m_round", "m_season", "n_a", "n_games", "n_h", "n_kept",
  "n_rated", "n_rated_away", "n_rated_home", "n_tog", "named", "named_tot",
  "next_player", "next_round_first", "next_team", "opp_tid", "out", "out_tid",
  "out_x", "out_y", "own", "p_disp", "p_next", "p_pid", "p_team", "p1", "p2",
  "pid", "pool", "pool_d", "pool_row", "pos_bucket", "position_bucket", "pw",
  "px", "rapm", "rapm_col", "rapm_defense", "rapm_offense", "rating_type",
  "round_last_match", "row_idx", "row_role", "scaled", "short",
  "shrinkage_weight", "side", "side_sum", "snapshot_date", "spm_defense",
  "spm_offense", "sw", "sx", "target", "target_pid", "team_match_id",
  "team_psr_away", "team_psr_home", "team_rapm_shrunk",
  "team_rapm_shrunk_defense", "team_rapm_shrunk_offense", "team_score",
  "team_tog", "tog_minutes", "tog_rnk", "total_tog_minutes", "turnover",
  "V_ret_hat", "V_trn_hat", "Va", "Va_cell", "Va_type", "val", "Vh", "Vh_cell",
  "Vh_type", "wmean", "xrapm.x", "xrapm.y", "yband"
))

# Net Points chains-only rows (1.11.7-1.11.8): Free Against, chains tackles and
# named-loser blame. Flagged by R CMD check on 2026-11-26.
utils::globalVariables(c(
  "i.target_pid", "c_target", "t_do", "tackle_pid", "tackle_team",
  ".nl_share", ".nl_team", "i.nl_team"
))

# AFL Pseudo-Huber orthogonal residual head (R/match_huber_ortho.R)
utils::globalVariables(c(
  ".ortho_row_id", ".home_norm", ".away_norm", ".mdate", ".oof_w",
  "xmargin", "home_xmargin", "cont4_diff", "rook_diff", "exp_diff",
  "conv_luck_diff", "ridge_margin", "ridge_fast_diff", "ridge_resid",
  "epr_psr_diff", "actual_margin", "gam_pred_win_oof"
))

# Dual-track Shot Model v2 (R/shot_model_v2.R)
utils::globalVariables(c(
  "utc_ts", "player_prior_actions_match", "player_prior_shots_match",
  "player_prior_goals_match", "player_prior_behinds_match", "team_prior_shots_match",
  "_is_s", "_is_g", "_is_b", "_is_new_row", "_orig_new_idx",
  "is_roof_num", "eff_wind", "eff_precip", "eff_log_precip", "eff_is_rain",
  "eff_humidity", "eff_temp", "experience_yrs", "debut_year", "bmi",
  "weight_kg", "height_cm", "venue_width", "goal_x_near", "y_signed",
  "abs_y_clean", "dist_center", "log_dist", "goal_angle", "total_score_angle",
  "behind_angle", "goal_to_score_angle_ratio", "center_angle",
  "signed_center_angle", "eff_goal_width", "dist_x_angle", "near_post_dist",
  "far_post_dist", "is_extreme_range", "is_goal_square", "is_set_shot",
  "dist_x_wind", "dist_x_rain", "ss_x_dist", "ss_x_angle", "open_x_sp5",
  "open_x_cont", "speed5", "n_cont_5s", "is_play_on_ss", "is_long_delay_ss",
  "dt_prev1", "is_finals", "abs_points_diff", "is_q4_close", "is_late_qtr",
  "y_cls", "pts", "prev1_desc", "prev2_desc", "prev1_sec", "prev2_sec",
  "prev1_x", "prev1_y", "prev1_pid", "prev1_tid", "chain_len_prior",
  "chain_start_sec", "is_cont_ev", "is_spoil_ev", "is_bounce_ev", "is_hb_ev",
  "is_kick_ev", "had_bounce_chain", "n_hb_chain", "n_kick_chain",
  "n_events_3s", "n_events_5s", "had_spoil_5s", "opp_touch_5s",
  "ta_p0", "ta_p1", "ta_p2", "ta_xsc", "irls_x_dist", "irls_x_ss",
  "kf_x_snr", "irls_re_goal_mu", "irls_re_goal_sd", "kf_goal_mu", "kf_goal_sd",
  "_input_row_id", "xscore_geo", "goae", "ewma_fast_goal", "ewma_slow_goal",
  "ctx_ss", "ctx_op", "ctx_lg", "ctx_sh", "ctx_lt", "ctx_rt",
  "finishing_pts_per_100", "finishing_sd_pts100", "finishing_skill_logit",
  "finishing_skill_sd", "kalman_skill_logit", "form_90d_pts100",
  "career_900d_pts100", "set_shot_pts100", "open_play_pts100",
  "long_range_pts100", "short_range_pts100", "left_pocket_pts100",
  "right_pocket_pts100", "lr_asymmetry_pts100", "goae_total", "goae_per_shot",
  "actual_pts", "xscore_geo_sum", "misses", "last_season",
  "irls_mu", "irls_sd", "kf_mu", "ewma_fast", "n_prior",
  "round_goae", "round_shots", "cum_goae", "cum_shots"
))

# Shot Model v2 pre-match lineup finishing & xscore_geo att/def (R/match_shot_v2_features.R)
utils::globalVariables(c(
  "rk", "rk_join", "rk_date", "last_rk_date", "rk_shots", "rk_xgeo", "rk_goae",
  "lineup_pos", "pos_bucket", "prior_games", "round_xscore_geo",
  "cum_shots_post", "cum_goae_post", "cum_xgeo_post",
  "ewma_goae_post", "ewma_shots_post", "ewma_goae_cur", "ewma_shots_cur",
  "pos_games", "pos_shots", "pos_xgeo", "pos_goae",
  "pos_prior_games", "pos_prior_shots", "pos_prior_xgeo", "pos_prior_goae",
  "pos_mu_pps", "pos_spg", "pos_xgeo_pg", "dt_since_shot",
  "fin_pps", "fin_form_pps", "exp_shots_pg", "exp_xgeo_pg",
  "exp_fin_pts", "exp_fin_form_pts",
  "lineup_fin_pts", "lineup_fin_form", "lineup_fin_rate", "lineup_xgeo_vol",
  "home_lineup_fin_pts", "away_lineup_fin_pts",
  "home_lineup_fin_form", "away_lineup_fin_form",
  "home_lineup_fin_rate", "away_lineup_fin_rate",
  "home_lineup_xgeo_vol", "away_lineup_xgeo_vol"
))

# Dynamically-anchored AFL Total Points model (R/match_derivatives_lateouts.R)
utils::globalVariables(c(
  ".tot_row_id", "utc_str", "is_night", ".hx_geo", ".ax_geo",
  ".home_blend", ".away_blend", ".pr", ".wd", ".hu", ".tp", ".roof_w",
  ".pr_j", ".wd_j", ".hu_j", ".tp_j", ".rf_j", "eff_rain", "eff_humid",
  "log_rain", "outdoor_night", "lineup_fin_tot_pts", "abs_pm", ".apm",
  "lg_ewma_tot", "blend_team_del", "total_pts", "venue_state"
))

# Joint Off/Def + Interstate/Venue Ridge team strength (R/joint_team_strength.R)
utils::globalVariables(c(
  ".wf_row_id", ".grp_s", ".grp_r", ".grp_key", ".venue_norm", ".venue_raw", ".venue_st",
  ".hi", ".ai", ".yh", ".ya", ".is_upcoming", ".has_mid",
  "home_joint_off", "home_joint_def", "away_joint_off", "away_joint_def",
  "joint_pred_home", "joint_pred_away", "joint_pred_margin", "joint_pred_total",
  "joint_off_diff", "joint_def_diff", "joint_net_diff", "joint_fast_diff"
))

# Penalisation fairness (R/epv_50m_penalty.R, R/epv_net_points.R)
utils::globalVariables(c(
  ".row_ord", "prev_m", "prev_q", "prev_p", "prev_ha", "prev_desc", "prev_gx", "prev_sec",
  ".p50", "p_50m_march", "i.p_50m_march",
  "next_desc_fa", "next_team_fa", "desc_fa", "fa_blame", "pool_fa", "fa",
  ".same_per", ".tot_fa", ".scored_fa"
))
