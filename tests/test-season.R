test_that("receiving PPR scoring matches the original study", {
  # 1 per catch, 0.1 per yard, 6 per TD, -2 per fumble lost
  expect_equal(receiving_ppr(receptions = 5, yards = 80, tds = 1, fumbles_lost = 1), 17)
})

test_that("QB scoring matches the original study", {
  # 0.04 per pass yard, 4 per pass TD, -2 per INT, 0.1 per rush yard, 6 per rush TD
  expect_equal(qb_points(pass_yards = 250, pass_tds = 2, ints = 1,
                         rush_yards = 20, rush_tds = 0), 18)
})

test_that("season_totals sums regular-season weeks per player and team", {
  w <- dplyr::bind_rows(
    weeks_of(3, season = 2020, team = "BUF", player_id = "q1", position = "QB",
             attempts = 30, passing_yards = 250),
    weekly_row(2020, "BUF", "q1", "QB", week = 19, attempts = 40,
               passing_yards = 400, season_type = "POST")
  )
  tot <- season_totals(w)
  expect_equal(nrow(tot), 1)
  expect_equal(tot$games, 3)            # playoff game excluded
  expect_equal(tot$passing_yards, 750)
})

test_that("a traded player gets one row per team", {
  w <- dplyr::bind_rows(
    weeks_of(2, season = 2020, team = "BUF", player_id = "r1", position = "WR", targets = 5),
    weekly_row(2020, "MIA", "r1", "WR", week = 9, targets = 7)
  )
  expect_equal(sort(season_totals(w)$team), c("BUF", "MIA"))
})

qb_week <- function(id, n, att, team = "BUF") {
  weeks_of(n, season = 2020, team = team, player_id = id, position = "QB",
           attempts = att, passing_yards = att * 7)
}

test_that("primary_qbs keeps the QB with the most attempts per team-season", {
  tot <- season_totals(dplyr::bind_rows(qb_week("starter", 10, 35), qb_week("backup", 9, 15)))
  q <- primary_qbs(tot, min_games = 8, min_attempts = 100)
  expect_equal(q$player_id, "starter")
  expect_equal(q$pass_ypg, 245)
})

test_that("primary_qbs drops teams whose top QB is below the workload bar", {
  tot <- season_totals(qb_week("q", 7, 35))            # only 7 games
  expect_equal(nrow(primary_qbs(tot, min_games = 8, min_attempts = 100)), 0)
})

rec_weeks <- function(id, pos, tgt, team = "BUF") {
  weeks_of(10, season = 2020, team = team, player_id = id, position = pos,
           targets = tgt, receptions = tgt / 2, receiving_yards = tgt * 8)
}

test_that("ranked_receivers ranks WRs and TEs by targets within a team-season", {
  w <- dplyr::bind_rows(rec_weeks("wa", "WR", 6), rec_weeks("wb", "WR", 9),
                        rec_weeks("wc", "WR", 4), rec_weeks("wd", "WR", 3.5),
                        rec_weeks("ta", "TE", 5), rec_weeks("tb", "TE", 3.2),
                        rec_weeks("rb", "RB", 8))
  r <- ranked_receivers(season_totals(w), min_games = 8, min_targets = 30)
  roles <- setNames(r$role, r$player_id)
  expect_equal(unname(roles[c("wb", "wa", "wc", "ta")]), c("WR1", "WR2", "WR3", "TE1"))
  expect_false(any(c("wd", "tb", "rb") %in% r$player_id))   # WR4, TE2 and RBs excluded
})

test_that("ranked_receivers computes receiving PPR per game", {
  r <- ranked_receivers(season_totals(rec_weeks("wa", "WR", 6)), 8, 30)
  # per week: 3 catches, 48 yards -> 3 + 4.8 = 7.8
  expect_equal(r$rec_ppg, 7.8)
})

test_that("team_receivers summarises roles per team-season", {
  w <- dplyr::bind_rows(rec_weeks("wa", "WR", 6), rec_weeks("ta", "TE", 4))
  t <- team_receivers(ranked_receivers(season_totals(w), 8, 30))
  expect_equal(nrow(t), 1)
  expect_equal(t$wr1_ppg, 7.8)
  expect_true(is.na(t$wr2_ppg))
  expect_equal(t$top_receivers_ppg, mean(c(7.8, 2 + 3.2)))
})
