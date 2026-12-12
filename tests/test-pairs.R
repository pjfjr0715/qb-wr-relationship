qbs <- tibble::tibble(season = c(2019, 2020, 2020), team = c("BUF", "BUF", "MIA"),
                      pass_ypg = c(250, 280, 200))
recs <- tibble::tibble(season = c(2019, 2020, 2021), team = "BUF",
                       rec_ppg = c(10, 12, 15))

test_that("THE FIX: lag 1 pairs a Year 0 QB with the NEXT season's receivers", {
  p <- pair_seasons(qbs, recs, lag = 1)
  expect_equal(p$season, c(2020, 2021))            # Year 1 seasons
  expect_equal(p$y0_pass_ypg, c(250, 280))         # 2019 QB -> 2020 receivers
  expect_equal(p$rec_ppg, c(12, 15))
})

test_that("lag 0 reproduces the original same-season join", {
  p <- pair_seasons(qbs, recs, lag = 0)
  expect_equal(p$season, c(2019, 2020))
  expect_equal(p$y0_pass_ypg, c(250, 280))
  expect_equal(p$rec_ppg, c(10, 12))
})

test_that("pairs never cross teams", {
  p <- pair_seasons(qbs, recs, lag = 1)
  expect_false("MIA" %in% p$team)
})

test_that("pair_seasons keeps the Year 0 season for reference", {
  p <- pair_seasons(qbs, recs, lag = 1)
  expect_equal(p$y0_season, p$season - 1)
})
