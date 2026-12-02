test_that("clean_weather parses dates, sorts and adds calendar columns", {
  raw <- rbind(
    make_days("Brno", "2001-01-01", "2001-01-02"),
    make_days("Praha", "1999-12-31", "2000-01-01")
  )
  out <- clean_weather(raw[c(4, 1, 3, 2), ])
  expect_s3_class(out$date, "Date")
  expect_equal(out$city, c("Brno", "Brno", "Praha", "Praha"))
  expect_equal(out$date, as.Date(c("2001-01-01", "2001-01-02", "1999-12-31", "2000-01-01")))
  expect_equal(out$year, c(2001L, 2001L, 1999L, 2000L))
  expect_equal(out$month, c(1L, 1L, 12L, 1L))
  expect_equal(out$decade, c(2000L, 2000L, 1990L, 2000L))
})

test_that("clean_weather removes duplicates and invalid dates", {
  raw <- make_days("Praha", "2000-01-01", "2000-01-03")
  dup <- raw[2, ]
  dup$tmax <- 99
  bad <- raw[1, ]
  bad$date <- "2000-02-30"
  out <- clean_weather(rbind(raw, dup, bad))
  expect_equal(nrow(out), 3)
  expect_equal(out$tmax, c(10, 10, 10))
})

test_that("clean_weather replaces implausible values with NA", {
  raw <- make_days("Praha", "2000-07-01", "2000-07-06",
                   tmax = c(25, 60, 20, 30, 20, 5),
                   tmin = c(15, 15, 22, 10, 10, 5),
                   tmean = c(20, 20, 21, 35, 15, 5),
                   precip = c(0, 5, -1, 400, 300, 0))
  out <- clean_weather(raw)
  # den 2: tmax mimo rozsah
  expect_true(is.na(out$tmax[2]))
  expect_equal(out$tmin[2], 15)
  # den 3: tmin > tmax -> všechny teploty dne jsou podezřelé
  expect_true(all(is.na(out[3, c("tmax", "tmin", "tmean")])))
  # den 4: průměr mimo [tmin, tmax]
  expect_true(is.na(out$tmean[4]))
  expect_equal(out$tmax[4], 30)
  # srážky: záporné a extrémní pryč, hranice 300 mm ještě platí
  expect_equal(out$precip, c(0, 5, NA, NA, 300, 0))
  # den 6: tmin == tmax (celý den stejná teplota) je platný
  expect_equal(unlist(out[6, c("tmax", "tmin", "tmean")]), c(tmax = 5, tmin = 5, tmean = 5))
  # platný den zůstal beze změny
  expect_equal(unlist(out[1, c("tmax", "tmin", "tmean", "precip")]),
               c(tmax = 25, tmin = 15, tmean = 20, precip = 0))
})

test_that("clean_weather reports missing columns", {
  raw <- make_days("Praha", "2000-01-01", "2000-01-02")
  expect_error(clean_weather(raw[, c("city", "date", "tmax")]), "tmin, tmean, precip")
})

test_that("year_coverage accounts for leap years", {
  raw <- rbind(
    make_days("Praha", "2000-01-01", "2000-12-31"),
    make_days("Praha", "2001-01-01", "2001-12-31"),
    make_days("Praha", "1900-01-01", "1900-12-31")
  )
  raw$tmean[raw$date == "2001-06-01"] <- NA
  cov <- year_coverage(clean_weather(raw))
  cov <- cov[order(cov$year), ]
  expect_equal(cov$days, c(365, 366, 364))
  expect_equal(cov$coverage, c(1, 1, 364 / 365))
})

test_that("write_weather and read_weather round-trip including NA and UTF-8", {
  raw <- make_days("České Budějovice", "2000-01-01", "2000-01-03", precip = c(0.2, NA, 1.4))
  path <- withr::local_tempfile(fileext = ".csv")
  write_weather(clean_weather(raw), path)
  back <- read_weather(path)
  expect_equal(back$city, rep("České Budějovice", 3))
  expect_equal(back$precip, c(0.2, NA, 1.4))
  expect_equal(back$date, as.Date(c("2000-01-01", "2000-01-02", "2000-01-03")))
  expect_equal(readLines(path, n = 1), '"city","date","tmax","tmin","tmean","precip"')
})
