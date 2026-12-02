#!/usr/bin/env bash
# Kontrola testů mutacemi: do kódu se postupně zanese drobná chyba a testy ji musí odhalit.
# Každá změna se po běhu vrátí. Spouští se z kořene repozitáře: bash tests/mutation/run.sh
set -u

survived=0

mutate() {
  local file="$1" from="$2" to="$3"
  cp "$file" "$file.orig"
  FROM="$from" TO="$to" perl -pi -e 's/\Q$ENV{FROM}\E/$ENV{TO}/' "$file"
  if cmp -s "$file" "$file.orig"; then
    echo "CHYBA: mutace nenašla text v $file: $from"
    mv "$file.orig" "$file"
    survived=1
    return
  fi
  if Rscript -e 'testthat::test_local(reporter = "silent", stop_on_failure = TRUE)' >/dev/null 2>&1; then
    echo "PŘEŽILA  $file: '$from' -> '$to'"
    survived=1
  else
    echo "zachycena $file: '$from' -> '$to'"
  fi
  mv "$file.orig" "$file"
}

mutate R/thresholds.R "if (inclusive) x >= threshold" "if (inclusive) x > threshold"
mutate R/anomalies.R 'out[[var]] - out$normal' 'out$normal - out[[var]]'
mutate R/anomalies.R 'doy = format(date, "%m-%d")' 'doy = format(date, "%j")'
mutate R/trend.R "(s - sign(s)) / sqrt(var_s)" "s / sqrt(var_s)"
mutate R/trend.R "stats::median(dy[keep] / dx[keep])" "mean(dy[keep] / dx[keep])"
mutate R/clean.R 'df$tmin > df$tmax' 'df$tmin >= df$tmax'
mutate R/clean.R 'out$year %% 100 != 0' 'out$year %% 100 >= 0'
mutate R/download.R "ends <- c(starts[-1] - 1, end_date)" "ends <- c(starts[-1], end_date)"
mutate R/seasonal.R "any(diff(index) != 1)" "any(diff(index) > 12)"

exit "$survived"
