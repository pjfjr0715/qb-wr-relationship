h <- make_history()

test_that("qb_to_role fits Year 0 QB YPG against Year 1 role PPG", {
  f <- qb_to_role(h$qbs, h$ranked, "WR1", lag = 1)
  # +/-0.2 noise on random x: estimates land close to, not exactly on, truth.
  expect_lt(abs(f$slope - 0.04), 0.002)
  expect_lt(abs(f$intercept - 3), 0.5)
  expect_equal(f$n, 60)                    # 3 Year-1 seasons x 20 teams
  expect_equal(f$relationship, "QB YPG -> WR1 PPG")
})

test_that("the same data shows no relationship with the same-season join", {
  # WR1 PPG depends on LAST season's QB here, so lag 0 should be far weaker.
  same <- qb_to_role(h$qbs, h$ranked, "WR1", lag = 0)
  nxt  <- qb_to_role(h$qbs, h$ranked, "WR1", lag = 1)
  expect_lt(same$r_squared, 0.2)
  expect_gt(nxt$r_squared, 0.95)
})

test_that("all_relationships covers both directions and labels the lag", {
  rel <- all_relationships(h$qbs, h$ranked, h$team_rec, roles = c("WR1", "TE1"), lag = 1)
  expect_true(all(c("QB YPG -> WR1 PPG", "QB YPG -> TE1 PPG", "Receivers PPG -> QB YPG",
                    "Receivers PPG -> QB PPG", "WR1 PPG -> QB YPG", "TE1 PPG -> QB YPG")
                  %in% rel$relationship))
  expect_true(all(rel$lag == 1))
})

test_that("compare_joins stacks same-season and next-season results", {
  cmp <- compare_joins(h$qbs, h$ranked, h$team_rec, roles = "WR1")
  expect_setequal(unique(cmp$join), c("Same season (original)", "Next season (fixed)"))
  expect_equal(nrow(cmp), 2 * nrow(all_relationships(h$qbs, h$ranked, h$team_rec, "WR1", 1)))
})

test_that("qb_effect_controlled adds last season's role production as a control", {
  e <- qb_effect_controlled(h$qbs, h$ranked, h$team_rec, "WR1")
  expect_equal(e$role, "WR1")
  expect_equal(e$ppg_per_25_ypg, 0.04 * 25, tolerance = 0.05)
  expect_true(all(c("p_value", "r_squared_role_only", "r_squared_with_qb", "n") %in% names(e)))
  expect_gte(e$r_squared_with_qb, e$r_squared_role_only)
})

test_that("tier_table averages Year 1 PPG by Year 0 QB tier", {
  t <- tier_table(h$qbs, h$ranked, roles = "WR1")
  expect_true(all(c("tier", "role", "avg_ppg", "median_ppg", "n") %in% names(t)))
  expect_equal(sum(t$n), 60)
  elite <- t$avg_ppg[t$tier == "Elite (300+)"]; poor <- t$avg_ppg[t$tier == "Poor (<200)"]
  expect_gt(elite, poor)
})

test_that("project_receivers predicts from the history fit with an 80% interval", {
  base <- tibble::tibble(season = 2020, team = c("A", "B"), player = c("QA", "QB"),
                         games = 14, attempts = 450, pass_ypg = c(300, 200), qb_ppg = 18)
  p <- project_receivers(h$qbs, h$ranked, base, roles = "WR1")
  expect_equal(p$team, c("A", "B"))
  expect_lt(max(abs(p$wr1_ppg - c(0.04 * 300 + 3, 0.04 * 200 + 3))), 0.15)
  expect_true(all(p$wr1_lo < p$wr1_ppg & p$wr1_ppg < p$wr1_hi))
  expect_equal(as.character(p$qb_tier), c("Elite (300+)", "Below avg (200-225)"))
})
