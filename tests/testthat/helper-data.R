# Malá syntetická data: známé hodnoty, aby šly výsledky spočítat ručně.
make_days <- function(city, from, to, tmax = 10, tmin = -10, tmean = 5, precip = 1) {
  dates <- seq(as.Date(from), as.Date(to), by = "day")
  n <- length(dates)
  data.frame(
    city = rep(city, n),
    date = format(dates, "%Y-%m-%d"),
    tmax = rep_len(tmax, n),
    tmin = rep_len(tmin, n),
    tmean = rep_len(tmean, n),
    precip = rep_len(precip, n),
    stringsAsFactors = FALSE
  )
}
