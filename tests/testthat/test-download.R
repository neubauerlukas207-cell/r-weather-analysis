test_that("archive_url builds the expected query", {
  url <- archive_url(50.0755, 14.4378, "1950-01-01", "1959-12-31")
  expect_match(url, "^https://archive-api\\.open-meteo\\.com/v1/archive\\?")
  expect_match(url, "latitude=50.0755&longitude=14.4378", fixed = TRUE)
  expect_match(url, "start_date=1950-01-01&end_date=1959-12-31", fixed = TRUE)
  expect_match(url, "timezone=Europe%2FPrague", fixed = TRUE)
  expect_match(url, "models=era5", fixed = TRUE)
  expect_match(
    url,
    "daily=temperature_2m_max,temperature_2m_min,temperature_2m_mean,precipitation_sum",
    fixed = TRUE
  )
})

test_that("archive_url rejects invalid input", {
  expect_error(archive_url(50, 14, "2000-01-02", "2000-01-01"), "after")
  expect_error(archive_url(95, 14, "2000-01-01", "2000-01-02"), "out of range")
  expect_error(archive_url("50", 14, "2000-01-01", "2000-01-02"), "single numbers")
  expect_error(archive_url(c(50, 51), 14, "2000-01-01", "2000-01-02"), "single numbers")
})

test_that("parse_archive_response converts null to NA and keeps order", {
  json <- paste0(
    '{"latitude":50.0,"daily":{"time":["2020-01-01","2020-01-02","2020-01-03"],',
    '"temperature_2m_max":[3.1,null,5.0],"temperature_2m_min":[-1.0,-2.5,0.4],',
    '"temperature_2m_mean":[1.0,-0.5,2.2],"precipitation_sum":[0.0,1.2,null]}}'
  )
  out <- parse_archive_response(json, "Praha")
  expect_equal(nrow(out), 3)
  expect_equal(out$city, rep("Praha", 3))
  expect_equal(out$date, c("2020-01-01", "2020-01-02", "2020-01-03"))
  expect_equal(out$tmax, c(3.1, NA, 5.0))
  expect_equal(out$precip, c(0, 1.2, NA))
  expect_type(out$tmin, "double")
})

test_that("parse_archive_response handles a variable that is entirely null", {
  json <- paste0(
    '{"daily":{"time":["2020-01-01","2020-01-02"],"temperature_2m_max":[1,2],',
    '"temperature_2m_min":[0,1],"temperature_2m_mean":[0.5,1.5],',
    '"precipitation_sum":[null,null]}}'
  )
  out <- parse_archive_response(json, "Brno")
  expect_equal(out$precip, c(NA_real_, NA_real_))
})

test_that("parse_archive_response reports API errors and missing variables", {
  expect_error(
    parse_archive_response('{"error":true,"reason":"Minutely API request limit exceeded"}', "X"),
    "Minutely API request limit"
  )
  expect_error(
    parse_archive_response('{"daily":{"time":["2020-01-01"],"temperature_2m_max":[1]}}', "X"),
    "missing: temperature_2m_min"
  )
})

test_that("split_period covers the period without gaps or overlaps", {
  chunks <- split_period("1950-01-01", "2025-12-31", years = 10)
  expect_equal(nrow(chunks), 8)
  expect_equal(chunks$start[1], as.Date("1950-01-01"))
  expect_equal(chunks$end[8], as.Date("2025-12-31"))
  expect_equal(chunks$start[8], as.Date("2020-01-01"))
  expect_true(all(chunks$start[-1] == chunks$end[-8] + 1))
  total_days <- sum(as.numeric(chunks$end - chunks$start) + 1)
  expect_equal(total_days, as.numeric(as.Date("2025-12-31") - as.Date("1950-01-01")) + 1)
})

test_that("split_period handles a single day and validates input", {
  one <- split_period("2000-05-05", "2000-05-05")
  expect_equal(nrow(one), 1)
  expect_equal(one$start, one$end)
  expect_error(split_period("2001-01-01", "2000-01-01"), "after")
  expect_error(split_period("2000-01-01", "2001-01-01", years = 0), "positive whole")
  expect_error(split_period("2000-01-01", "2001-01-01", years = 1.5), "positive whole")
})

test_that("fetch_with_retry retries on 429 and 5xx, then returns the body", {
  responses <- list(
    list(status = 429, body = "limit"),
    list(status = 503, body = "busy"),
    list(status = 200, body = "{}")
  )
  calls <- 0
  fake_get <- function(url) {
    calls <<- calls + 1
    responses[[calls]]
  }
  expect_message(
    body <- fetch_with_retry("http://x", max_tries = 5, wait = 0, get = fake_get),
    "HTTP 429"
  )
  expect_equal(body, "{}")
  expect_equal(calls, 3)
})

test_that("fetch_with_retry fails fast on client errors and gives up eventually", {
  calls <- 0
  bad_request <- function(url) {
    calls <<- calls + 1
    list(status = 400, body = "bad")
  }
  expect_error(fetch_with_retry("http://x", wait = 0, get = bad_request), "HTTP 400")
  expect_equal(calls, 1)

  always_limited <- function(url) list(status = 429, body = "limit")
  expect_error(
    suppressMessages(fetch_with_retry("http://x", max_tries = 3, wait = 0, get = always_limited)),
    "after 3 attempt"
  )
})

test_that("download_weather requests every city and chunk", {
  urls <- character()
  fake_fetch <- function(url) {
    urls <<- c(urls, url)
    start <- sub(".*start_date=([0-9-]+).*", "\\1", url)
    paste0(
      '{"daily":{"time":["', start, '"],"temperature_2m_max":[1],',
      '"temperature_2m_min":[0],"temperature_2m_mean":[0.5],"precipitation_sum":[0]}}'
    )
  }
  cities <- cz_cities()[1:2, ]
  out <- suppressMessages(
    download_weather(cities, "2000-01-01", "2004-12-31", chunk_years = 2, pause = 0,
                     fetch = fake_fetch)
  )
  expect_length(urls, 6)
  expect_equal(nrow(out), 6)
  expect_equal(unique(out$city), cities$city)
  expect_equal(out$date[1:3], c("2000-01-01", "2002-01-01", "2004-01-01"))
})
