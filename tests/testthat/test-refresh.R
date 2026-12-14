test_that("relative stratum weights are matched and normalized", {
  expect_true(is.na(RiskDiff(0, 10, 10, 10)$P))
  expect_true(is.na(RiskRatio(5, 10, 0, 10)$P))
  a <- c(0, 1, 4)
  b <- c(0, 3, 5)
  n <- rep(10, 3)
  expect_equal(RiskDiff(a, n, b, n, c(0, 2, 1))$Est, 1/6)
  expect_equal(CompMargRates(a, n, b, n, weights = c(5, 2, 1), exclude_double_zero = TRUE),
               CompMargRates(a[-1], n[-1], b[-1], n[-1], weights = c(2, 1)))
})
