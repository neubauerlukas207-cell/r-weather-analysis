#' Mann-Kendall test for a monotonic trend
#'
#' Two-sided test with tie correction of the variance and continuity
#' correction of the Z statistic. Missing values are dropped.
#'
#' @param x Numeric vector ordered in time.
#' @return A list with `s` (Kendall's S), `var_s`, `z`, `p_value`, `tau`
#'   (Kendall's tau-a against time) and `n`.
#' @export
mann_kendall <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  if (n < 3) {
    stop("Mann-Kendall test needs at least 3 non-missing values.", call. = FALSE)
  }
  s <- 0
  for (k in seq_len(n - 1)) {
    s <- s + sum(sign(x[(k + 1):n] - x[k]))
  }
  ties <- as.numeric(table(x))
  ties <- ties[ties > 1]
  var_s <- (n * (n - 1) * (2 * n + 5) - sum(ties * (ties - 1) * (2 * ties + 5))) / 18
  z <- if (s == 0 || var_s == 0) 0 else (s - sign(s)) / sqrt(var_s)
  list(
    s = s,
    var_s = var_s,
    z = z,
    p_value = 2 * stats::pnorm(-abs(z)),
    tau = s / (n * (n - 1) / 2),
    n = n
  )
}

#' Sen's slope estimator
#'
#' Median of the slopes between all pairs of points; robust to outliers.
#'
#' @param y Values.
#' @param x Time (defaults to `seq_along(y)`).
#' @return Slope in units of `y` per unit of `x`.
#' @export
sens_slope <- function(y, x = seq_along(y)) {
  if (length(x) != length(y)) {
    stop("`x` and `y` must have the same length.", call. = FALSE)
  }
  ok <- !is.na(x) & !is.na(y)
  x <- x[ok]
  y <- y[ok]
  if (length(y) < 2) {
    stop("Sen's slope needs at least 2 non-missing points.", call. = FALSE)
  }
  pairs <- utils::combn(length(y), 2)
  dx <- x[pairs[2, ]] - x[pairs[1, ]]
  dy <- y[pairs[2, ]] - y[pairs[1, ]]
  keep <- dx != 0
  if (!any(keep)) {
    stop("All `x` values are equal.", call. = FALSE)
  }
  stats::median(dy[keep] / dx[keep])
}

#' Ordinary least squares trend
#'
#' @param x Time (for example years).
#' @param y Values.
#' @param per Multiplier for the slope, `10` gives change per decade.
#' @return A list with `slope`, `lower` and `upper` (95% confidence interval),
#'   `p_value` and `r_squared`.
#' @export
linear_trend <- function(x, y, per = 10) {
  fit <- stats::lm(y ~ x)
  coefs <- summary(fit)$coefficients
  ci <- stats::confint(fit, "x", level = 0.95)
  list(
    slope = coefs["x", "Estimate"] * per,
    lower = ci[1, 1] * per,
    upper = ci[1, 2] * per,
    p_value = coefs["x", "Pr(>|t|)"],
    r_squared = summary(fit)$r.squared
  )
}

#' Annual aggregates per city
#'
#' @param df Cleaned data from [clean_weather()].
#' @return Data frame with `city`, `year`, mean `tmean`, `tmax`, `tmin`
#'   and the annual precipitation total `precip`.
#' @export
annual_summary <- function(df) {
  df |>
    dplyr::summarise(
      tmean = mean(.data$tmean, na.rm = TRUE),
      tmax = mean(.data$tmax, na.rm = TRUE),
      tmin = mean(.data$tmin, na.rm = TRUE),
      precip = sum(.data$precip, na.rm = TRUE),
      .by = dplyr::all_of(c("city", "year"))
    ) |>
    dplyr::arrange(.data$city, .data$year)
}

#' Trend statistics for every city
#'
#' @param annual Data frame with `city`, `year` and the value column.
#' @param value Name of the value column.
#' @param per Multiplier for the slopes, `10` gives change per decade.
#' @return One row per city with the linear slope and its 95% interval,
#'   Sen's slope, Kendall's tau and the Mann-Kendall p-value.
#' @export
trend_summary <- function(annual, value = "tmean", per = 10) {
  rows <- lapply(split(annual, annual$city), function(d) {
    d <- d[order(d$year), ]
    lin <- linear_trend(d$year, d[[value]], per = per)
    mk <- mann_kendall(d[[value]])
    data.frame(
      city = d$city[1],
      years = paste(min(d$year), max(d$year), sep = "–"),
      slope = lin$slope,
      lower = lin$lower,
      upper = lin$upper,
      sen_slope = sens_slope(d[[value]], d$year) * per,
      tau = mk$tau,
      p_value = mk$p_value,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}
