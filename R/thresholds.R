#' Count days above or below a threshold
#'
#' Missing values are ignored.
#'
#' @param x Numeric vector of daily values.
#' @param threshold Threshold value.
#' @param direction `"above"` or `"below"`.
#' @param inclusive Whether a value equal to the threshold counts.
#' @return Number of days (integer).
#' @export
count_days <- function(x, threshold, direction = c("above", "below"), inclusive = TRUE) {
  direction <- match.arg(direction)
  if (!is.numeric(threshold) || length(threshold) != 1 || is.na(threshold)) {
    stop("`threshold` must be a single number.", call. = FALSE)
  }
  hit <- if (direction == "above") {
    if (inclusive) x >= threshold else x > threshold
  } else {
    if (inclusive) x <= threshold else x < threshold
  }
  sum(hit, na.rm = TRUE)
}

#' Climatological day types used by the Czech Hydrometeorological Institute
#'
#' * tropický den: maximum >= 30 °C,
#' * letní den: maximum >= 25 °C,
#' * tropická noc: minimum >= 20 °C,
#' * mrazový den: minimum < 0 °C,
#' * ledový den: maximum < 0 °C.
#'
#' @return Data frame with one row per day type.
#' @export
day_types <- function() {
  data.frame(
    type = c("tropical", "summer", "tropical_night", "frost", "ice"),
    label = c("Tropické dny", "Letní dny", "Tropické noci", "Mrazové dny", "Ledové dny"),
    var = c("tmax", "tmax", "tmin", "tmin", "tmax"),
    threshold = c(30, 25, 20, 0, 0),
    direction = c("above", "above", "above", "below", "below"),
    inclusive = c(TRUE, TRUE, TRUE, FALSE, FALSE),
    stringsAsFactors = FALSE
  )
}

#' Count day types per year or decade
#'
#' Decades can be incomplete (for example 2020-2025), so besides the total
#' number of days the result contains the average number per year.
#'
#' @param df Cleaned data from [clean_weather()].
#' @param period `"year"` or `"decade"`.
#' @param types Definitions like [day_types()].
#' @return Long data frame with `city`, the period column, `type`, `label`,
#'   `days`, `n_years` and `days_per_year`.
#' @export
count_day_types <- function(df, period = c("decade", "year"), types = day_types()) {
  period <- match.arg(period)
  rows <- lapply(seq_len(nrow(types)), function(i) {
    def <- types[i, ]
    df |>
      dplyr::summarise(
        days = count_days(.data[[def$var]], def$threshold, def$direction, def$inclusive),
        n_years = dplyr::n_distinct(.data$year),
        .by = dplyr::all_of(c("city", period))
      ) |>
      dplyr::mutate(
        type = def$type,
        label = def$label,
        days_per_year = .data$days / .data$n_years
      )
  })
  dplyr::bind_rows(rows) |>
    dplyr::arrange(.data$city, .data$type, .data[[period]])
}
