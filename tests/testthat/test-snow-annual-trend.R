test_that("snow trends report change per calendar year", {
  skip_if_not_installed("trend")
  swe <- 100 + 4 * (0:6)
  biennial <- snow_annual_trend(seq(2000, 2012, 2), swe, min_years = 7L)
  annual <- snow_annual_trend(2000:2006, swe, min_years = 7L)

  expect_equal(biennial$estimates, 2)
  expect_equal(annual$estimates, 4)
  expect_equal(biennial$p.value, trend::sens.slope(swe)$p.value)
  expect_equal(biennial$parameter, 7L)
})

test_that("snow trends keep each valid measurement paired with its year", {
  skip_if_not_installed("trend")
  depth <- c(12, 9, NA, -Inf, 8, NA, 0)
  # The middle two of the six pairwise slopes are -2 and -1.8.
  expect_equal(snow_annual_trend(2000:2006, depth)$estimates, -1.9)

  short <- snow_annual_trend(2000:2006, depth, min_years = 7L)
  expect_equal(short$parameter, 4L)
  expect_true(is.na(short$estimates))
  expect_true(is.na(short$p.value))
})
