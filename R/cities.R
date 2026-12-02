#' Cities included in the analysis
#'
#' Coordinates of the city centres (WGS84). Open-Meteo snaps them to the
#' nearest ERA5 grid cell (0.25 degree, roughly 28 x 18 km in Czechia).
#'
#' @return A data frame with columns `city`, `latitude` and `longitude`.
#' @export
cz_cities <- function() {
  data.frame(
    city = c("Praha", "Brno", "Ostrava", "Plzeň", "České Budějovice"),
    latitude = c(50.0755, 49.1951, 49.8209, 49.7384, 48.9745),
    longitude = c(14.4378, 16.6068, 18.2625, 13.3736, 14.4743),
    stringsAsFactors = FALSE
  )
}

#' Daily variables requested from Open-Meteo
#'
#' @return A named character vector: names are the column names used in this
#'   package, values are the Open-Meteo variable names.
#' @export
weather_variables <- function() {
  c(
    tmax = "temperature_2m_max",
    tmin = "temperature_2m_min",
    tmean = "temperature_2m_mean",
    precip = "precipitation_sum"
  )
}
