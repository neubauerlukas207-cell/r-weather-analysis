test_that("climate_normals averages only the reference period", {
  raw <- rbind(
    make_days("Praha", "1960-01-01", "1960-01-31", tmean = 100),
    make_days("Praha", "1961-01-01", "1961-01-31", tmean = -2),
    make_days("Praha", "1962-01-01", "1962-01-31", tmean = -4),
    make_days("Praha", "1963-01-01", "1963-01-31", tmean = 50)
  )
  normals <- climate_normals(clean_weather(raw), "tmean", ref_period = c(1961, 1962))
  expect_equal(nrow(normals), 1)
  expect_equal(normals$key, "01")
  expect_equal(normals$normal, -3)
  expect_equal(normals$n, 62)
})

test_that("climate_normals is computed separately for each city and month", {
  raw <- rbind(
    make_days("Praha", "1961-01-01", "1961-02-28", tmean = rep(c(1, 2), c(31, 28))),
    make_days("Brno", "1961-01-01", "1961-02-28", tmean = rep(c(5, 6), c(31, 28)))
  )
  normals <- climate_normals(clean_weather(raw), ref_period = c(1961, 1961))
  expect_equal(normals$city, c("Brno", "Brno", "Praha", "Praha"))
  expect_equal(normals$normal, c(5, 6, 1, 2))
})

test_that("compute_anomalies subtracts the matching normal", {
  raw <- rbind(
    make_days("Praha", "1961-01-01", "1961-12-31", tmean = 4),
    make_days("Praha", "1962-01-01", "1962-12-31", tmean = 6),
    make_days("Praha", "2020-01-01", "2020-12-31", tmean = 7.5)
  )
  out <- compute_anomalies(clean_weather(raw), "tmean", ref_period = c(1961, 1962))
  expect_equal(unique(out$normal), 5)
  expect_equal(unique(out$anomaly[out$year == 2020]), 2.5)
  expect_equal(unique(out$anomaly[out$year == 1961]), -1)
  expect_equal(mean(out$anomaly[out$year <= 1962]), 0)
  expect_false("key" %in% names(out))
})

test_that("day-of-year normals handle 29 February", {
  raw <- rbind(
    make_days("Praha", "1964-02-28", "1964-03-01", tmean = c(1, 2, 3)),
    make_days("Praha", "1965-02-28", "1965-03-01", tmean = c(3, 5))
  )
  df <- clean_weather(raw)
  normals <- climate_normals(df, ref_period = c(1964, 1965), by = "doy")
  expect_equal(normals$key, c("02-28", "02-29", "03-01"))
  expect_equal(normals$normal, c(2, 2, 4))
  out <- compute_anomalies(df, ref_period = c(1964, 1965), by = "doy")
  expect_equal(out$anomaly, c(-1, 0, -1, 1, 1))
})

test_that("climate_normals validates the reference period", {
  df <- clean_weather(make_days("Praha", "2000-01-01", "2000-01-10"))
  expect_error(climate_normals(df, ref_period = c(1961, 1990)), "No data")
  expect_error(climate_normals(df, ref_period = c(1990, 1961)), "first_year")
})
