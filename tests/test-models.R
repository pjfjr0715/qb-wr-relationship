test_that("fit_relationship recovers a known line", {
  # Symmetric noise (+e, -e, -e, +e ...) leaves the true slope and intercept.
  x <- 1:12
  noise <- rep(c(0.3, -0.3, -0.3, 0.3), 3)
  f <- fit_relationship(tibble::tibble(x = x, y = 2 * x + 1 + noise), "x", "y", "test")
  expect_equal(f$slope, 2, tolerance = 1e-9)
  expect_equal(f$intercept, 1, tolerance = 1e-9)
  expect_gt(f$r, 0.99)
  expect_equal(f$n, 12)
})

test_that("R-squared is the correlation squared, not the correlation", {
  set.seed(1)
  d <- tibble::tibble(x = rnorm(200), y = 0.5 * x + rnorm(200))
  f <- fit_relationship(d, "x", "y", "test")
  expect_equal(f$r_squared, f$r^2)
  expect_equal(f$r, cor(d$x, d$y))
})

test_that("one-predictor R-squared is identical in both directions", {
  # Why the original study's 'direction' comparison could not work.
  set.seed(2)
  d <- tibble::tibble(a = rnorm(100), b = a + rnorm(100))
  expect_equal(fit_relationship(d, "a", "b", "")$r_squared,
               fit_relationship(d, "b", "a", "")$r_squared)
})

test_that("fit_relationship drops rows with missing values", {
  d <- tibble::tibble(x = c(1:5, NA), y = c(2, 5, 5, 9, 10, 3))
  expect_equal(fit_relationship(d, "x", "y", "")$n, 5)
})

test_that("QB tiers use the original cut points", {
  expect_equal(as.character(qb_tier(c(310, 300, 260, 230, 210, 150))),
               c("Elite (300+)", "Elite (300+)", "Above avg (250-300)",
                 "Average (225-250)", "Below avg (200-225)", "Poor (<200)"))
})
