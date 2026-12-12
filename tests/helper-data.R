# Synthetic weekly stats in the nflreadr::load_player_stats() shape.
weekly_row <- function(season, team, player_id, position, week,
                       attempts = 0, passing_yards = 0, passing_tds = 0,
                       passing_interceptions = 0, rushing_yards = 0, rushing_tds = 0,
                       targets = 0, receptions = 0, receiving_yards = 0,
                       receiving_tds = 0, receiving_fumbles_lost = 0,
                       season_type = "REG") {
  tibble::tibble(
    season = season, week = week, season_type = season_type,
    game_id = paste(season, week, team, sep = "_"), team = team,
    player_id = player_id, player_display_name = paste("Player", player_id),
    position = position, attempts = attempts, passing_yards = passing_yards,
    passing_tds = passing_tds, passing_interceptions = passing_interceptions,
    rushing_yards = rushing_yards, rushing_tds = rushing_tds, targets = targets,
    receptions = receptions, receiving_yards = receiving_yards,
    receiving_tds = receiving_tds, receiving_fumbles_lost = receiving_fumbles_lost
  )
}

# n identical weeks for one player.
weeks_of <- function(n, ...) purrr::list_rbind(purrr::map(seq_len(n), \(w) weekly_row(week = w, ...)))

# Season-level tables for analysis tests: 20 teams x 4 seasons, where each
# team's Year 1 WR1 PPG = 0.04 * Year 0 QB YPG + 3 (+ small symmetric noise).
make_history <- function(seasons = 2016:2019, teams = sprintf("T%02d", 1:20)) {
  grid <- tidyr::expand_grid(season = seasons, team = teams)
  # Seeded random YPG, so one season's YPG is unrelated to the next season's.
  ypg <- withr::with_seed(42, stats::runif(nrow(grid), 180, 320))
  qbs <- tibble::tibble(grid, player_id = paste0("qb_", grid$team), player = "QB",
                        games = 16, attempts = 500, pass_ypg = ypg, qb_ppg = ypg / 15)
  noise <- rep(c(0.2, -0.2), length.out = nrow(grid))
  prev_ypg <- qbs$pass_ypg[match(paste(grid$season - 1, grid$team), paste(qbs$season, qbs$team))]
  wr1 <- ifelse(is.na(prev_ypg), 10, 0.04 * prev_ypg + 3 + noise)
  ranked <- dplyr::bind_rows(
    tibble::tibble(grid, player_id = paste0("w1_", grid$team), player = "W1", role = "WR1",
                   games = 16, targets = 120, rec_ppg = wr1),
    tibble::tibble(grid, player_id = paste0("t1_", grid$team), player = "T1", role = "TE1",
                   games = 16, targets = 80, rec_ppg = 8 + noise)
  )
  list(qbs = qbs, ranked = ranked, team_rec = team_receivers(ranked))
}
