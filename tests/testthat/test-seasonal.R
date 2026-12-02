test_that("monthly_ts builds a monthly series with the right start", {
  df <- clean_weather(make_days("Praha", "2000-03-01", "2001-02-28", tmean = 1))
  series <- monthly_ts(df, "Praha")
  expect_s3_class(series, "ts")
  expect_equal(stats::frequency(series), 12)
  expect_equal(stats::start(series), c(2000, 3))
  expect_length(series, 12)
})

test_that("monthly_ts refuses series with gaps or unknown cities", {
  df <- clean_weather(rbind(
    make_days("Praha", "2000-01-01", "2000-02-29"),
    make_days("Praha", "2000-04-01", "2000-04-30")
  ))
  expect_error(monthly_ts(df, "Praha"), "gaps")
  expect_error(monthly_ts(df, "Ostrava"), "No data")
})

test_that("stl_components separates a known seasonal cycle and trend", {
  months <- 0:(12 * 20 - 1)
  values <- 10 * sin(2 * pi * months / 12) + 0.01 * months
  series <- stats::ts(values, start = c(1990, 1), frequency = 12)
  parts <- stl_components(series, s_window = "periodic")
  expect_equal(nrow(parts), length(values))
  expect_equal(parts$date[1:2], as.Date(c("1990-01-01", "1990-02-01")))
  expect_equal(parts$date[nrow(parts)], as.Date("2009-12-01"))
  expect_equal(parts$observed, parts$seasonal + parts$trend + parts$remainder, tolerance = 1e-8)
  # sezónní složka má amplitudu kolem 10, trend roste o 0,12 za rok
  expect_equal(max(parts$seasonal), 10, tolerance = 0.05)
  middle <- parts$trend[120:132]
  expect_equal(mean(diff(middle)) * 12, 0.12, tolerance = 0.05)
})
