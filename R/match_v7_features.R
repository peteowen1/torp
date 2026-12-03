#' Strictly-Causal AFL Lineup Continuity, Rookie Share & Shot-Accuracy Features (v7)
#'
#' Production-ready feature builders for the orthogonal AFL v7 signals proven in
#' `eval_v7_afl_creative.R` (strictly expanding OOS 2023-2026, `n = 783`, 2027
#' frozen: Margin MAE `26.424 -> 26.249` (`-0.175` pts), RMSE `33.614 -> 33.422`,
#' WP Log-Loss `0.57275 -> 0.56893` (`-0.00381`), beating baseline in all 4 seasons):
#' \enumerate{
#'   \item **Named-23 Lineup Continuity (`cont1`, `cont4`)**: fraction of today's
#'     named lineup who played in the team's previous match (`cont1`) and average
#'     overlap with the team's last 4 matches (`cont4`, `t = +2.35, p = 0.019`).
#'   \item **Low-Experience / Debutant Share (`rook_share`, `med_exp`)**: fraction
#'     of today's named lineup with fewer than `rookie_games` (default `10L`)
#'     strictly prior AFL appearances (`t = -2.84, p = 0.0046` vs GAM residuals).
#'   \item **Shot-Accuracy Mean-Reversion (`conv_luck`)**: strictly lagged EWMA
#'     of `(actual_margin - xscore_margin)`.
#' }
#'
#' @name match-v7-features
NULL

#' Compute strictly-causal Named-23 AFL lineup continuity & rookie share
#'
#' @param teams_df Data frame with `match_id`, `team_name`, `team_type` (`"home"`
#'   / `"away"`), and `player_id`.
#' @param match_dates Data frame with `match_id` and `match_date` (or
#'   `utc_start_time`).
#' @param rookie_games Integer threshold below which a player counts as low-experience
#'   / rookie (default `10L`).
#' @param window_matches Number of prior team matches for rolling continuity
#'   `cont4` (default `4L`).
#' @return A `data.table` keyed by `match_id` with home/away and diff columns:
#'   `cont1_diff`, `cont4_diff`, `rook_diff`, `exp_diff`.
#' @export
compute_afl_lineup_continuity <- function(teams_df,
                                          match_dates,
                                          rookie_games = 10L,
                                          window_matches = 4L) {
  tm <- data.table::as.data.table(teams_df)
  md <- data.table::as.data.table(match_dates)

  dt_col <- intersect(c("match_date", "utc_start_time", "date"), names(md))[1]
  mid_col <- intersect(c("match_id", "providerId"), names(md))[1]
  if (is.na(dt_col) || is.na(mid_col)) {
    stop("match_dates must contain match_id and match_date/utc_start_time.", call. = FALSE)
  }

  md_u <- unique(md[, .(
    match_id = as.character(get(mid_col)),
    match_date = as.Date(substr(as.character(get(dt_col)), 1, 10))
  )], by = "match_id")
  md_u <- md_u[!is.na(match_date)]

  tm_u <- unique(tm[, .(
    match_id = as.character(match_id),
    team_name = as.character(team_name),
    team_type = tolower(as.character(team_type)),
    player_id = as.character(player_id)
  )])
  tm_u <- merge(tm_u, md_u, by = "match_id", all.x = FALSE)
  if (nrow(tm_u) == 0L) return(data.table::data.table())
  data.table::setorderv(tm_u, c("team_name", "match_date", "match_id"))

  # Strictly prior AFL appearances per player (0 on debut)
  p_apps <- unique(tm_u[, .(player_id, match_date, match_id)])
  data.table::setorderv(p_apps, c("player_id", "match_date", "match_id"))
  p_apps[, prior_games := seq_len(.N) - 1L, by = player_id]
  tm_u <- merge(tm_u, p_apps[, .(player_id, match_id, prior_games)],
                by = c("player_id", "match_id"), all.x = TRUE)

  team_matches <- unique(tm_u[, .(team_name, match_date, match_id, team_type)])
  data.table::setorderv(team_matches, c("team_name", "match_date", "match_id"))
  roster_map <- split(tm_u$player_id, paste(tm_u$team_name, tm_u$match_id, sep = "|"))
  rk_agg <- tm_u[, .(
    rook_share = mean(prior_games < rookie_games),
    med_exp = stats::median(as.numeric(prior_games))
  ), by = .(team_name, match_id)]

  cont_list <- lapply(split(team_matches, team_matches$team_name), function(sub) {
    n <- nrow(sub)
    c1 <- rep(NA_real_, n)
    c4 <- rep(NA_real_, n)
    prev_sets <- vector("list", n)
    for (i in seq_len(n)) {
      key <- paste(sub$team_name[i], sub$match_id[i], sep = "|")
      cur <- roster_map[[key]]
      prev_sets[[i]] <- cur
      if (i >= 2L && length(cur) > 0L) {
        c1[i] <- mean(cur %in% prev_sets[[i - 1L]])
        w_idx <- max(1L, i - window_matches):(i - 1L)
        c4[i] <- mean(vapply(w_idx, function(j) mean(cur %in% prev_sets[[j]]), numeric(1L)))
      }
    }
    data.table::data.table(
      match_id = sub$match_id, team_name = sub$team_name,
      team_type = sub$team_type, cont1 = c1, cont4 = c4
    )
  })
  cont_dt <- merge(data.table::rbindlist(cont_list), rk_agg,
                   by = c("team_name", "match_id"), all.x = TRUE)

  h_c <- cont_dt[team_type == "home", .(
    match_id, home_cont1 = cont1, home_cont4 = cont4,
    home_rook_share = rook_share, home_med_exp = med_exp
  )]
  a_c <- cont_dt[team_type == "away", .(
    match_id, away_cont1 = cont1, away_cont4 = cont4,
    away_rook_share = rook_share, away_med_exp = med_exp
  )]
  out <- merge(h_c, a_c, by = "match_id", all = TRUE)
  out[, `:=`(
    cont1_diff = home_cont1 - away_cont1,
    cont4_diff = home_cont4 - away_cont4,
    rook_diff  = home_rook_share - away_rook_share,
    exp_diff   = log1p(pmax(0, home_med_exp)) - log1p(pmax(0, away_med_exp))
  )]
  out[]
}

#' Compute strictly-causal AFL shot-accuracy mean-reversion (`margin - xmargin`)
#'
#' @param matches Data frame with `match_id`, `match_date`, `home_team`,
#'   `away_team`, `margin`, and `xmargin` (optional `NA` for upcoming matches).
#' @param alpha EWMA smoothing weight (default `0.22`).
#' @param min_games Minimum prior games with xScore before emitting non-`NA`
#'   values (default `3L`).
#' @return A `data.table` keyed by `match_id` with `home_conv_luck`,
#'   `away_conv_luck`, and `conv_luck_diff`.
#' @export
compute_afl_shot_accuracy_reversion <- function(matches, alpha = 0.22, min_games = 3L) {
  m <- data.table::as.data.table(matches)
  m[, match_date := as.Date(match_date)]
  tm_long <- data.table::rbindlist(list(
    m[, .(match_id = as.character(match_id), match_date, team = as.character(home_team),
          is_home = 1L, conv = as.numeric(margin) - as.numeric(xmargin))],
    m[, .(match_id = as.character(match_id), match_date, team = as.character(away_team),
          is_home = 0L, conv = -(as.numeric(margin) - as.numeric(xmargin)))]
  ))
  data.table::setorderv(tm_long, c("team", "match_date", "match_id"))

  ewma_lag <- function(x) {
    n <- length(x); out <- rep(NA_real_, n); acc <- 0; cnt <- 0L
    for (i in seq_len(n)) {
      if (cnt >= min_games) out[i] <- acc
      if (is.finite(x[i])) {
        cnt <- cnt + 1L
        a <- if (cnt < 5L) 1 / cnt else alpha
        acc <- if (cnt == 1L) x[i] else (1 - a) * acc + a * x[i]
      }
    }
    out
  }

  tm_long[, conv_luck := ewma_lag(conv), by = team]
  h_f <- tm_long[is_home == 1L, .(match_id, home_conv_luck = conv_luck)]
  a_f <- tm_long[is_home == 0L, .(match_id, away_conv_luck = conv_luck)]
  out <- merge(h_f, a_f, by = "match_id", all = TRUE)
  out[, conv_luck_diff := home_conv_luck - away_conv_luck]
  out[]
}
