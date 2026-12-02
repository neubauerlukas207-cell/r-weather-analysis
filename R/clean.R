weather_columns <- c("city", "date", "tmax", "tmin", "tmean", "precip")

#' Clean raw daily weather data
#'
#' * parses dates and drops rows with an invalid date,
#' * removes duplicated city/date rows (keeps the first one),
#' * replaces physically implausible values with `NA`: temperatures outside
#'   `temp_range`, negative precipitation or precipitation above `max_precip`,
#' * marks the whole day's temperatures as missing when `tmin > tmax`, and
#'   `tmean` when it lies outside `[tmin, tmax]`,
#' * sorts by city and date and adds `year`, `month` and `decade` columns.
#'
#' @param raw Data frame with columns `city`, `date`, `tmax`, `tmin`, `tmean`
#'   and `precip`.
#' @param temp_range Allowed temperature range in degrees Celsius.
#' @param max_precip Maximum plausible daily precipitation in mm.
#' @return Cleaned data frame.
#' @export
clean_weather <- function(raw, temp_range = c(-50, 45), max_precip = 300) {
  missing <- setdiff(weather_columns, names(raw))
  if (length(missing) > 0) {
    stop("Missing columns: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  df <- as.data.frame(raw)[, weather_columns]
  df$city <- as.character(df$city)
  df$date <- as.Date(as.character(df$date), format = "%Y-%m-%d")
  df <- df[!is.na(df$date) & !is.na(df$city), , drop = FALSE]
  df <- df[!duplicated(df[, c("city", "date")]), , drop = FALSE]

  for (col in c("tmax", "tmin", "tmean")) {
    x <- as.numeric(df[[col]])
    x[x < temp_range[1] | x > temp_range[2]] <- NA
    df[[col]] <- x
  }
  swapped <- !is.na(df$tmin) & !is.na(df$tmax) & df$tmin > df$tmax
  df[swapped, c("tmax", "tmin", "tmean")] <- NA
  outside <- !is.na(df$tmean) & !is.na(df$tmin) & !is.na(df$tmax) &
    (df$tmean < df$tmin | df$tmean > df$tmax)
  df$tmean[outside] <- NA

  df$precip <- as.numeric(df$precip)
  df$precip[df$precip < 0 | df$precip > max_precip] <- NA

  df <- df[order(df$city, df$date), , drop = FALSE]
  df$year <- as.integer(format(df$date, "%Y"))
  df$month <- as.integer(format(df$date, "%m"))
  df$decade <- df$year %/% 10L * 10L
  rownames(df) <- NULL
  df
}

#' Share of days with a valid value in each city and year
#'
#' @param df Cleaned data from [clean_weather()].
#' @param var Column to check.
#' @return Data frame with `city`, `year`, `days` (valid days) and `coverage`
#'   (valid days divided by the number of days in that calendar year).
#' @export
year_coverage <- function(df, var = "tmean") {
  out <- df |>
    dplyr::summarise(days = sum(!is.na(.data[[var]])), .by = dplyr::all_of(c("city", "year")))
  leap <- (out$year %% 4 == 0 & out$year %% 100 != 0) | out$year %% 400 == 0
  out$coverage <- out$days / ifelse(leap, 366, 365)
  out
}

#' Read the processed CSV and clean it
#'
#' @param path Path to the CSV written by [write_weather()].
#' @return Cleaned data frame (see [clean_weather()]).
#' @export
read_weather <- function(path) {
  raw <- utils::read.csv(
    path,
    fileEncoding = "UTF-8",
    na.strings = c("", "NA"),
    colClasses = c(city = "character", date = "character", tmax = "numeric",
                   tmin = "numeric", tmean = "numeric", precip = "numeric")
  )
  clean_weather(raw)
}

#' Write cleaned data as CSV
#'
#' @param df Data frame with at least the columns from [clean_weather()].
#' @param path Output path.
#' @return `path`, invisibly.
#' @export
write_weather <- function(df, path) {
  out <- df[, weather_columns]
  out$date <- format(out$date, "%Y-%m-%d")
  utils::write.csv(out, path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  invisible(path)
}
