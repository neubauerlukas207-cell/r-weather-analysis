#' Build an Open-Meteo Historical Weather API URL
#'
#' @param latitude,longitude Coordinates in decimal degrees.
#' @param start_date,end_date First and last day (Date or `"YYYY-MM-DD"`).
#' @param variables Open-Meteo daily variable names.
#' @param model Reanalysis model, `"era5"` gives a consistent series since 1940.
#' @param timezone Time zone used to aggregate hourly values into days.
#' @return A single URL string.
#' @export
archive_url <- function(latitude, longitude, start_date, end_date,
                        variables = weather_variables(),
                        model = "era5",
                        timezone = "Europe/Prague") {
  is_number <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x)
  if (!is_number(latitude) || !is_number(longitude)) {
    stop("`latitude` and `longitude` must be single numbers.", call. = FALSE)
  }
  if (abs(latitude) > 90 || abs(longitude) > 180) {
    stop("Coordinates are out of range.", call. = FALSE)
  }
  start_date <- as.Date(start_date)
  end_date <- as.Date(end_date)
  if (start_date > end_date) {
    stop("`start_date` must not be after `end_date`.", call. = FALSE)
  }
  query <- c(
    latitude = sprintf("%.4f", latitude),
    longitude = sprintf("%.4f", longitude),
    start_date = format(start_date, "%Y-%m-%d"),
    end_date = format(end_date, "%Y-%m-%d"),
    daily = paste(unname(variables), collapse = ","),
    timezone = utils::URLencode(timezone, reserved = TRUE),
    models = model
  )
  paste0(
    "https://archive-api.open-meteo.com/v1/archive?",
    paste(names(query), query, sep = "=", collapse = "&")
  )
}

#' Parse an Open-Meteo JSON response into a data frame
#'
#' @param json JSON text returned by the API.
#' @param city City name stored in the `city` column.
#' @return A data frame with columns `city`, `date` and one column per entry
#'   of [weather_variables()]. Missing values (`null`) become `NA`.
#' @export
parse_archive_response <- function(json, city) {
  body <- jsonlite::fromJSON(json, simplifyVector = TRUE)
  if (isTRUE(body$error)) {
    stop("Open-Meteo returned an error: ", body$reason, call. = FALSE)
  }
  daily <- body$daily
  vars <- weather_variables()
  missing <- setdiff(c("time", vars), names(daily))
  if (length(missing) > 0) {
    stop("Response is missing: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  dates <- as.character(unlist(daily$time))
  out <- data.frame(city = rep(city, length(dates)), date = dates, stringsAsFactors = FALSE)
  for (name in names(vars)) {
    values <- daily[[vars[[name]]]]
    if (is.list(values)) {
      values <- vapply(values, function(v) if (is.null(v)) NA_real_ else as.numeric(v), numeric(1))
    }
    if (length(values) != length(dates)) {
      stop("Variable `", vars[[name]], "` has a different length than `time`.", call. = FALSE)
    }
    out[[name]] <- as.numeric(values)
  }
  out
}

#' Split a period into consecutive chunks
#'
#' Long requests are expensive for the API rate limit, so the download is
#' split into blocks of a few years.
#'
#' @param start_date,end_date First and last day of the whole period.
#' @param years Length of one chunk in years.
#' @return A data frame with `start` and `end` dates; chunks do not overlap and
#'   together cover the whole period.
#' @export
split_period <- function(start_date, end_date, years = 10) {
  start_date <- as.Date(start_date)
  end_date <- as.Date(end_date)
  if (start_date > end_date) {
    stop("`start_date` must not be after `end_date`.", call. = FALSE)
  }
  if (!is.numeric(years) || length(years) != 1 || years < 1 || years %% 1 != 0) {
    stop("`years` must be a positive whole number.", call. = FALSE)
  }
  starts <- seq(start_date, end_date, by = paste(years, "years"))
  ends <- c(starts[-1] - 1, end_date)
  data.frame(start = starts, end = ends)
}

http_get <- function(url) {
  res <- curl::curl_fetch_memory(url)
  list(status = res$status_code, body = rawToChar(res$content))
}

#' Download a URL, waiting and retrying when the rate limit is hit
#'
#' @param url URL to download.
#' @param max_tries Maximum number of attempts.
#' @param wait Seconds to wait after HTTP 429 or a server error.
#' @param get Function returning `list(status, body)`; replaceable in tests.
#' @return Response body as a string.
#' @export
fetch_with_retry <- function(url, max_tries = 10, wait = 65, get = http_get) {
  for (attempt in seq_len(max_tries)) {
    res <- get(url)
    if (res$status == 200) {
      return(res$body)
    }
    retryable <- res$status == 429 || res$status >= 500
    if (!retryable || attempt == max_tries) {
      stop(sprintf("HTTP %d after %d attempt(s): %s", res$status, attempt, res$body),
           call. = FALSE)
    }
    message(sprintf("HTTP %d, waiting %d s (attempt %d/%d)", res$status, wait, attempt, max_tries))
    Sys.sleep(wait)
  }
}

#' Download daily weather for several cities
#'
#' @param cities Data frame like [cz_cities()].
#' @param start_date,end_date Period to download.
#' @param chunk_years Length of one request in years.
#' @param pause Seconds to sleep between requests.
#' @param fetch Function that takes a URL and returns the JSON text.
#' @return Raw (not yet cleaned) data frame for all cities.
#' @export
download_weather <- function(cities = cz_cities(), start_date = "1950-01-01",
                             end_date = "2025-12-31", chunk_years = 10, pause = 10,
                             fetch = fetch_with_retry) {
  chunks <- split_period(start_date, end_date, chunk_years)
  parts <- list()
  for (i in seq_len(nrow(cities))) {
    for (j in seq_len(nrow(chunks))) {
      message(sprintf("%s: %s .. %s", cities$city[i], chunks$start[j], chunks$end[j]))
      url <- archive_url(cities$latitude[i], cities$longitude[i], chunks$start[j], chunks$end[j])
      parts[[length(parts) + 1]] <- parse_archive_response(fetch(url), cities$city[i])
      Sys.sleep(pause)
    }
  }
  do.call(rbind, parts)
}
