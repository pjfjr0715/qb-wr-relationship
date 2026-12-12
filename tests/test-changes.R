# Two seasons, three teams:
#  A keeps QB qa and WR1 wa.
#  B's QB is replaced by qc (C's 2018 starter, 300 YPG); B's WR1 becomes wc,
#    who was C's 2018 WR1 (14 PPG). B's old WR1 wb stays as a WR2.
#  C starts a rookie QB (no prior season) and promotes WR2 wd to WR1.
chg_qbs <- tibble::tribble(
  ~season, ~team, ~player_id, ~player, ~pass_ypg, ~qb_ppg,
  2018, "A", "qa", "QA", 250, 18,
  2018, "B", "qb", "QB", 200, 14,
  2018, "C", "qc", "QC", 300, 21,
  2019, "A", "qa", "QA", 260, 19,
  2019, "B", "qc", "QC", 280, 20,
  2019, "C", "qr", "QR", 190, 12
)
chg_receivers <- tibble::tribble(
  ~season, ~team, ~player_id, ~player, ~position, ~rec_ppg,
  2018, "A", "wa", "WA", "WR", 15,
  2018, "B", "wb", "WB", "WR", 12,
  2018, "C", "wc", "WC", "WR", 14,
  2018, "C", "wd", "WD", "WR", 9,
  2019, "A", "wa", "WA", "WR", 16,
  2019, "B", "wc", "WC", "WR", 15,
  2019, "B", "wb", "WB", "WR", 11,
  2019, "C", "wd", "WD", "WR", 12
)
chg_wr1 <- tibble::tribble(
  ~season, ~team, ~player_id, ~player, ~role, ~rec_ppg,
  2018, "A", "wa", "WA", "WR1", 15,
  2018, "B", "wb", "WB", "WR1", 12,
  2018, "C", "wc", "WC", "WR1", 14,
  2019, "A", "wa", "WA", "WR1", 16,
  2019, "B", "wc", "WC", "WR1", 15,
  2019, "C", "wd", "WD", "WR1", 12
)

test_that("team_qb_changes measures a new QB by his prior season elsewhere", {
  q <- dplyr::arrange(team_qb_changes(chg_qbs), team)
  expect_equal(q$team, c("A", "B", "C"))
  expect_equal(q$qb_changed, c(FALSE, TRUE, TRUE))
  expect_equal(q$qb_quality_change, c(0, 300 - 200, NA))   # rookie: no prior season
})

test_that("team_wr1_changes counts only outside arrivals", {
  w <- dplyr::arrange(team_wr1_changes(chg_wr1, chg_receivers), team)
  expect_equal(w$wr1_changed, c(FALSE, TRUE, TRUE))
  expect_equal(w$wr1_quality_change, c(0, 14 - 12, NA))    # C promoted from within
})

test_that("wr_stayers follows last season's WR1 if he stays on the team", {
  s <- dplyr::arrange(wr_stayers(chg_wr1, chg_receivers, team_qb_changes(chg_qbs)), team)
  expect_equal(s$team, c("A", "B"))                         # wc left C, so C drops out
  expect_equal(s$wr_y0, c(15, 12))
  expect_equal(s$wr_change, c(1, -1))                       # wb is now a WR2 but still counts
  expect_equal(s$qb_quality_change, c(0, 100))
})

test_that("qb_stayers keeps returning starters and attaches the WR1 change", {
  s <- qb_stayers(team_qb_changes(chg_qbs), team_wr1_changes(chg_wr1, chg_receivers))
  expect_equal(s$team, "A")
  expect_equal(s$qb_change, 10)
  expect_equal(s$wr1_quality_change, 0)
})

synthetic_changes <- function(n = 400, slope = 0.02) {
  withr::with_seed(7, {
    q  <- ifelse(stats::runif(n) < 0.3, stats::rnorm(n, 0, 40), 0)
    y0 <- stats::rnorm(n, 12, 3)
    tibble::tibble(quality = q, y0 = y0,
                   change = slope * q - 0.4 * (y0 - 12) + stats::rnorm(n, 0, 1.5))
  })
}

test_that("fit_change_model recovers the effect with the level control", {
  f <- fit_change_model(synthetic_changes(), "change", "quality", "y0", "test")
  expect_lt(abs(f$slope - 0.02), 0.006)
  expect_equal(f$n_changes, sum(synthetic_changes()$quality != 0))
})

test_that("standardised effect = slope x typical change / outcome SD", {
  d <- synthetic_changes()
  f <- fit_change_model(d, "change", "quality", "y0", "test")
  expect_equal(f$typical_change, stats::sd(d$quality[d$quality != 0]))
  expect_equal(f$std_effect, f$slope * f$typical_change / stats::sd(d$change))
})

test_that("bootstrap_compare is reproducible and orders its interval", {
  a <- synthetic_changes(slope = 0.03); b <- synthetic_changes(slope = 0.01)
  stat <- function(d) fit_change_model(d, "change", "quality", "y0", "")$std_effect
  r1 <- bootstrap_compare(a, b, stat, stat, reps = 200, seed = 1)
  r2 <- bootstrap_compare(a, b, stat, stat, reps = 200, seed = 1)
  expect_equal(r1, r2)
  expect_lte(r1$diff_lo, r1$diff_hi)
  expect_equal(r1$diff, stat(a) - stat(b))
  expect_gt(r1$share_a_bigger, 0.5)
})

