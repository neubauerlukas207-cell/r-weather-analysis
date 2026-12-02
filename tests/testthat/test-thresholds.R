test_that("count_days respects direction and inclusiveness", {
  x <- c(29.9, 30, 30.1, NA, 35)
  expect_equal(count_days(x, 30, "above"), 3)
  expect_equal(count_days(x, 30, "above", inclusive = FALSE), 2)
  expect_equal(count_days(c(-0.1, 0, 0.1, NA), 0, "below", inclusive = FALSE), 1)
  expect_equal(count_days(c(-0.1, 0, 0.1), 0, "below"), 2)
})

test_that("count_days handles empty and all-missing input", {
  expect_equal(count_days(numeric(), 30), 0)
  expect_equal(count_days(c(NA_real_, NA_real_), 30), 0)
  expect_error(count_days(1:3, NA_real_), "single number")
  expect_error(count_days(1:3, c(1, 2)), "single number")
  expect_error(count_days(1:3, 1, "sideways"))
})

test_that("day_types follow the CHMI definitions", {
  types <- day_types()
  tropical <- types[types$type == "tropical", ]
  frost <- types[types$type == "frost", ]
  expect_equal(c(tropical$var, tropical$threshold, tropical$direction), c("tmax", "30", "above"))
  expect_true(tropical$inclusive)
  expect_equal(c(frost$var, frost$threshold, frost$direction), c("tmin", "0", "below"))
  expect_false(frost$inclusive)
})

test_that("count_day_types counts per year and averages incomplete decades", {
  raw <- rbind(
    # 2019: 3 tropické dny (30 se počítá), 2 mrazové (0 se nepočítá)
    make_days("Praha", "2019-07-01", "2019-07-05",
              tmax = c(30, 31, 29.9, 33, 20), tmin = c(15, 15, 15, 21, 10),
              tmean = c(20, 20, 20, 25, 15)),
    make_days("Praha", "2019-01-01", "2019-01-03",
              tmax = c(2, -1, 3), tmin = c(-0.1, -5, 0), tmean = c(1, -3, 1)),
    # 2020 a 2021: po jednom tropickém dni
    make_days("Praha", "2020-07-01", "2020-07-01", tmax = 30.5, tmin = 18, tmean = 24),
    make_days("Praha", "2021-07-01", "2021-07-01", tmax = 31, tmin = 18, tmean = 24)
  )
  df <- clean_weather(raw)

  by_year <- count_day_types(df, "year")
  tropical <- by_year[by_year$type == "tropical", ]
  expect_equal(tropical$year, c(2019L, 2020L, 2021L))
  expect_equal(tropical$days, c(3, 1, 1))
  expect_equal(by_year$days[by_year$type == "frost" & by_year$year == 2019], 2)
  expect_equal(by_year$days[by_year$type == "ice" & by_year$year == 2019], 1)
  expect_equal(by_year$days[by_year$type == "tropical_night" & by_year$year == 2019], 1)

  by_decade <- count_day_types(df, "decade")
  t2020 <- by_decade[by_decade$type == "tropical" & by_decade$decade == 2020, ]
  expect_equal(t2020$days, 2)
  expect_equal(t2020$n_years, 2)
  expect_equal(t2020$days_per_year, 1)
  expect_equal(by_decade$days[by_decade$type == "tropical" & by_decade$decade == 2010], 3)
  expect_equal(unique(by_decade$label[by_decade$type == "frost"]), "Mrazové dny")
})
