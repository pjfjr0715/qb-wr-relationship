test_that("replace_between_markers swaps only the generated section", {
  doc <- c("# Title", "intro", "<!-- results:start -->", "old", "<!-- results:end -->", "outro")
  out <- replace_between_markers(doc, c("new 1", "new 2"))
  expect_equal(out, c("# Title", "intro", "<!-- results:start -->", "new 1", "new 2",
                      "<!-- results:end -->", "outro"))
})

test_that("replace_between_markers refuses a document without markers", {
  expect_error(replace_between_markers(c("# Title"), "x"), "markers")
})

test_that("fmt helpers format numbers consistently", {
  expect_equal(fmt(0.31458), "0.31")
  expect_equal(fmt_p(0.0004), "<0.001")
  expect_equal(fmt_p(0.0312), "0.031")
})

test_that("p_phrase reads naturally in a sentence", {
  expect_equal(p_phrase(0.0004), "p < 0.001")
  expect_equal(p_phrase(0.0312), "p = 0.031")
})
