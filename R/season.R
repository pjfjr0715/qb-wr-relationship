# Season totals, primary QBs and receiver roles from weekly player stats.

receiving_ppr <- function(receptions, yards, tds, fumbles_lost) {
  # Full PPR, receiving only (same scoring as the original study).
  receptions + 0.1 * yards + 6 * tds - 2 * fumbles_lost
}

qb_points <- function(pass_yards, pass_tds, ints, rush_yards, rush_tds) {
  0.04 * pass_yards + 4 * pass_tds - 2 * ints + 0.1 * rush_yards + 6 * rush_tds
}

season_totals <- function(weekly) {
  # One row per player per team per regular season (a traded player gets a
  # row for each team, as in the original study).
  weekly |>
    dplyr::filter(season_type == "REG") |>
    dplyr::group_by(season, team, player_id, player = player_display_name, position) |>
    dplyr::summarise(
      games = dplyr::n_distinct(game_id),
      dplyr::across(c(attempts, passing_yards, passing_tds, passing_interceptions,
                      rushing_yards, rushing_tds, targets, receptions,
                      receiving_yards, receiving_tds, receiving_fumbles_lost),
                    \(x) sum(x, na.rm = TRUE)),
      .groups = "drop"
    )
}

primary_qbs <- function(totals, min_games, min_attempts) {
  totals |>
    dplyr::filter(position == "QB") |>
    # The team's QB is whoever threw most; if he misses the workload bar the
    # team-season is dropped rather than replaced by a backup.
    dplyr::slice_max(attempts, n = 1, with_ties = FALSE, by = c(season, team)) |>
    dplyr::filter(games >= min_games, attempts >= min_attempts) |>
    dplyr::mutate(
      pass_ypg = passing_yards / games,
      qb_ppg   = qb_points(passing_yards, passing_tds, passing_interceptions,
                           rushing_yards, rushing_tds) / games
    ) |>
    dplyr::select(season, team, player_id, player, games, attempts, pass_ypg, qb_ppg)
}

receiver_seasons <- function(totals, min_games, min_targets) {
  # Every qualifying WR/TE season, whatever his rank on the team.
  totals |>
    dplyr::filter(position %in% c("WR", "TE"), games >= min_games, targets >= min_targets) |>
    dplyr::mutate(rec_ppg = receiving_ppr(receptions, receiving_yards, receiving_tds,
                                          receiving_fumbles_lost) / games)
}

ranked_receivers <- function(totals, min_games, min_targets) {
  receiver_seasons(totals, min_games, min_targets) |>
    dplyr::arrange(dplyr::desc(targets), dplyr::desc(receiving_yards)) |>
    dplyr::mutate(rank = dplyr::row_number(), .by = c(season, team, position)) |>
    dplyr::mutate(role = paste0(position, rank)) |>
    dplyr::filter(role %in% c("WR1", "WR2", "WR3", "TE1")) |>
    dplyr::select(season, team, player_id, player, role, games, targets, rec_ppg)
}

team_receivers <- function(ranked) {
  role_ppg <- function(role, ppg, r) if (any(role == r)) ppg[role == r] else NA_real_
  ranked |>
    dplyr::summarise(
      top_receivers_ppg = mean(rec_ppg),
      wr1_ppg = role_ppg(role, rec_ppg, "WR1"), wr2_ppg = role_ppg(role, rec_ppg, "WR2"),
      wr3_ppg = role_ppg(role, rec_ppg, "WR3"), te1_ppg = role_ppg(role, rec_ppg, "TE1"),
      .by = c(season, team)
    )
}
