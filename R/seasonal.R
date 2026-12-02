#' Monthly means per city
#'
#' @param df Cleaned data from [clean_weather()].
#' @param var Column to average.
#' @return Data frame with `city`, `year`, `month` and `value`.
#' @export
monthly_means <- function(df, var = "tmean") {
  df |>
    dplyr::summarise(
      value = mean(.data[[var]], na.rm = TRUE),
      .by = dplyr::all_of(c("city", "year", "month"))
    ) |>
    dplyr::arrange(.data$city, .data$year, .data$month)
}

#' Monthly time series for one city
#'
#' @param df Cleaned data from [clean_weather()].
#' @param city City name.
#' @param var Column to average.
#' @return A `ts` object with frequency 12. Fails when a month in the middle
#'   is missing, because [stats::stl()] cannot handle gaps.
#' @export
monthly_ts <- function(df, city, var = "tmean") {
  m <- monthly_means(df[df$city == city, , drop = FALSE], var)
  if (nrow(m) == 0) {
    stop("No data for city: ", city, call. = FALSE)
  }
  index <- m$year * 12 + m$month - 1
  if (anyNA(m$value) || any(diff(index) != 1)) {
    stop("The monthly series for ", city, " has gaps.", call. = FALSE)
  }
  stats::ts(m$value, start = c(m$year[1], m$month[1]), frequency = 12)
}

#' STL decomposition as a tidy data frame
#'
#' @param series Monthly `ts` (see [monthly_ts()]).
#' @param s_window Seasonal window passed to [stats::stl()]; an odd number of
#'   years or `"periodic"`.
#' @return Data frame with `date`, `observed`, `seasonal`, `trend` and
#'   `remainder`; `observed` equals the sum of the other three.
#' @export
stl_components <- function(series, s_window = 13) {
  fit <- stats::stl(series, s.window = s_window, robust = TRUE)
  time_index <- as.numeric(stats::time(series))
  year <- floor(time_index + 1e-6)
  month <- round((time_index - year) * 12) + 1
  data.frame(
    date = as.Date(sprintf("%d-%02d-01", as.integer(year), as.integer(month))),
    observed = as.numeric(series),
    seasonal = as.numeric(fit$time.series[, "seasonal"]),
    trend = as.numeric(fit$time.series[, "trend"]),
    remainder = as.numeric(fit$time.series[, "remainder"])
  )
}
