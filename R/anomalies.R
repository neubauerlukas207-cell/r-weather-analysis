period_key <- function(date, by) {
  switch(by,
    month = format(date, "%m"),
    doy = format(date, "%m-%d"),
    stop("Unknown `by`: ", by, call. = FALSE)
  )
}

#' Climate normals for a reference period
#'
#' Mean of `var` for each city and calendar month (`by = "month"`) or
#' calendar day (`by = "doy"`, keyed as `"MM-DD"` so that 29 February does not
#' shift the rest of a leap year) over the reference period.
#'
#' @param df Cleaned data from [clean_weather()].
#' @param var Column to average.
#' @param ref_period First and last year of the reference period
#'   (WMO standard 1961-1990 by default).
#' @param by `"month"` or `"doy"`.
#' @return Data frame with `city`, `key`, `normal` and `n` (number of values).
#' @export
climate_normals <- function(df, var = "tmean", ref_period = c(1961, 1990),
                            by = c("month", "doy")) {
  by <- match.arg(by)
  if (length(ref_period) != 2 || ref_period[1] > ref_period[2]) {
    stop("`ref_period` must be c(first_year, last_year).", call. = FALSE)
  }
  ref <- df[df$year >= ref_period[1] & df$year <= ref_period[2], , drop = FALSE]
  if (nrow(ref) == 0) {
    stop("No data in the reference period ", ref_period[1], "-", ref_period[2], ".",
         call. = FALSE)
  }
  ref$key <- period_key(ref$date, by)
  ref |>
    dplyr::summarise(
      normal = mean(.data[[var]], na.rm = TRUE),
      n = sum(!is.na(.data[[var]])),
      .by = dplyr::all_of(c("city", "key"))
    ) |>
    dplyr::arrange(.data$city, .data$key)
}

#' Daily anomalies against climate normals
#'
#' @param df Cleaned data from [clean_weather()].
#' @param var Column to compare.
#' @param ref_period Reference period passed to [climate_normals()].
#' @param by `"month"` or `"doy"`.
#' @return `df` with extra columns `normal` and `anomaly` (`var - normal`).
#' @export
compute_anomalies <- function(df, var = "tmean", ref_period = c(1961, 1990),
                              by = c("month", "doy")) {
  by <- match.arg(by)
  normals <- climate_normals(df, var, ref_period, by)
  df$key <- period_key(df$date, by)
  out <- dplyr::left_join(df, normals[, c("city", "key", "normal")], by = c("city", "key"))
  out$anomaly <- out[[var]] - out$normal
  out$key <- NULL
  out
}
