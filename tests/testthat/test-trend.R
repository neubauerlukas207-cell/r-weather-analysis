test_that("mann_kendall detects a perfect monotonic trend", {
  up <- mann_kendall(1:10)
  expect_equal(up$s, 45)
  expect_equal(up$tau, 1)
  expect_equal(up$var_s, 10 * 9 * 25 / 18)
  expect_lt(up$p_value, 0.001)
  down <- mann_kendall(10:1)
  expect_equal(down$s, -45)
  expect_equal(down$z, -up$z)
})

test_that("mann_kendall matches cor.test(method = 'kendall') without ties", {
  set.seed(42)
  x <- cumsum(rnorm(40)) + seq(0, 4, length.out = 40)
  ours <- mann_kendall(x)
  ref <- suppressWarnings(
    stats::cor.test(x, seq_along(x), method = "kendall", exact = FALSE, continuity = TRUE)
  )
  expect_equal(ours$p_value, ref$p.value, tolerance = 1e-10)
  expect_equal(ours$tau, unname(ref$estimate), tolerance = 1e-10)
})

test_that("mann_kendall applies the tie correction", {
  x <- c(1, 2, 2, 3, 3, 3, 4, 5)
  ours <- mann_kendall(x)
  # skupiny shodných hodnot: 2x dvojka, 3x trojka
  expected_var <- (8 * 7 * 21 - (2 * 1 * 9 + 3 * 2 * 11)) / 18
  expect_equal(ours$var_s, expected_var)
  ref <- suppressWarnings(
    stats::cor.test(x, seq_along(x), method = "kendall", exact = FALSE, continuity = TRUE)
  )
  expect_equal(ours$p_value, ref$p.value, tolerance = 1e-10)
})

test_that("mann_kendall handles no trend, NA and too short input", {
  flat <- mann_kendall(rep(5, 6))
  expect_equal(flat$s, 0)
  expect_equal(flat$p_value, 1)
  expect_equal(mann_kendall(c(1, NA, 2, 3))$n, 3)
  expect_error(mann_kendall(c(1, NA, 2)), "at least 3")
})

test_that("sens_slope is robust to an outlier", {
  x <- 2000:2010
  y <- 0.5 * (x - 2000) + 1
  expect_equal(sens_slope(y, x), 0.5)
  y[10] <- 100
  expect_equal(sens_slope(y, x), 0.5)
  expect_gt(stats::coef(stats::lm(y ~ x))[[2]], 0.5)
})

test_that("sens_slope validates input", {
  expect_equal(sens_slope(c(1, NA, 3)), 1)
  expect_error(sens_slope(1:3, 1:2), "same length")
  expect_error(sens_slope(c(1, NA)), "at least 2")
  expect_error(sens_slope(1:3, c(1, 1, 1)), "equal")
})

test_that("linear_trend returns the slope per decade with a confidence interval", {
  set.seed(1)
  x <- 1950:2025
  y <- 8 + 0.03 * (x - 1950) + rnorm(length(x), sd = 0.2)
  lin <- linear_trend(x, y)
  expect_equal(lin$slope, 0.3, tolerance = 0.05)
  expect_lt(lin$lower, lin$slope)
  expect_gt(lin$upper, lin$slope)
  expect_lt(lin$lower, 0.3)
  expect_gt(lin$upper, 0.3)
  expect_lt(lin$p_value, 1e-10)
  expect_equal(linear_trend(x, y, per = 1)$slope * 10, lin$slope)
})

test_that("annual_summary and trend_summary work per city", {
  raw <- rbind(
    make_days("Praha", "2000-01-01", "2000-01-02", tmean = 1, precip = c(1, 2)),
    make_days("Praha", "2001-01-01", "2001-01-02", tmean = 2.5, precip = c(3, 4)),
    make_days("Praha", "2002-01-01", "2002-01-02", tmean = 3, precip = 0),
    make_days("Brno", "2000-01-01", "2000-01-02", tmean = 3),
    make_days("Brno", "2001-01-01", "2001-01-02", tmean = 1.5),
    make_days("Brno", "2002-01-01", "2002-01-02", tmean = 1)
  )
  annual <- annual_summary(clean_weather(raw))
  expect_equal(annual$precip[annual$city == "Praha"], c(3, 7, 0))
  expect_equal(annual$tmean[annual$city == "Brno"], c(3, 1.5, 1))

  trends <- trend_summary(annual, "tmean")
  expect_equal(trends$city, c("Brno", "Praha"))
  expect_equal(trends$slope, c(-10, 10))
  expect_equal(trends$sen_slope, c(-10, 10))
  expect_equal(trends$tau, c(-1, 1))
  expect_equal(trends$years, c("2000–2002", "2000–2002"))
})
