# Stáhne denní data z Open-Meteo Historical Weather API (reanalýza ERA5),
# vyčistí je a uloží do data/weather_daily.csv.
#
# Spouští se z kořene repozitáře:
#   Rscript data-raw/download_weather.R            # 1950-01-01 až 2025-12-31
#   Rscript data-raw/download_weather.R 2026-12-31 # jiný konec období
#
# Data: Open-Meteo.com, licence CC BY 4.0 (https://open-meteo.com/en/license).

if (file.exists("DESCRIPTION") && requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(".", quiet = TRUE)
} else {
  library(czweather)
}

args <- commandArgs(trailingOnly = TRUE)
end_date <- if (length(args) >= 1) args[[1]] else "2025-12-31"

raw <- download_weather(cz_cities(), start_date = "1950-01-01", end_date = end_date)
weather <- clean_weather(raw)

coverage <- year_coverage(weather, "tmean")
message(sprintf("Řádků: %d, měst: %d, roky %d–%d, nejnižší pokrytí roku: %.3f",
                nrow(weather), length(unique(weather$city)),
                min(weather$year), max(weather$year), min(coverage$coverage)))

dir.create("data", showWarnings = FALSE)
write_weather(weather, "data/weather_daily.csv")
message("Uloženo do data/weather_daily.csv")
