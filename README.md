# Počasí v Česku 1950–2025

[![CI](https://github.com/neubauerlukas207-cell/r-weather-analysis/actions/workflows/ci.yml/badge.svg)](https://github.com/neubauerlukas207-cell/r-weather-analysis/actions/workflows/ci.yml)

Analýza 76 let denních dat o počasí v **Praze, Brně, Ostravě, Plzni a Českých Budějovicích** v R. Trend teploty (lineární regrese, LOESS, Mann-Kendallův test, Senův sklon), odchylky od normálu 1961–1990, tropické a mrazové dny po dekádách, sezónní dekompozice STL a srážky. Výpočty jsou testované funkce malého balíčku, report v Quartu se při každém pushi znovu vyrenderuje a nasadí.

**Report: [neubauerlukas207-cell.github.io/r-weather-analysis](https://neubauerlukas207-cell.github.io/r-weather-analysis/)**

![Teplotní pruhy: odchylka každého roku od normálu 1961–1990](man/figures/teplotni-pruhy.png)

Hlavní zjištění (z reportu, data ERA5):

| | Praha |
|---|---|
| trend průměrné roční teploty 1950–2025 | **+0,32 °C / 10 let** (95% CI 0,25–0,39), Mann-Kendall p < 0,001 |
| trend od roku 1981 | **+0,48 °C / 10 let** |
| posledních 10 let proti normálu 1961–1990 | **+1,9 °C** |
| tropické dny za rok (Tmax ≥ 30 °C) | 5,0 v letech 1961–1990 → **14,4** v letech 2016–2025 |
| mrazové dny za rok (Tmin < 0 °C) | 85 → **61** |
| roční úhrn srážek | bez průkazného trendu (p = 0,69) |

![Průměrná roční teplota v pěti městech s LOESS a lineárním trendem](man/figures/rocni-teplota.png)

## Jak to funguje

```
Open-Meteo Historical API ──► data-raw/download_weather.R ──► data/weather_daily.csv (v gitu)
  (ERA5, po 10 letech,          download_weather()                      │
   při HTTP 429 čeká)            clean_weather()                         ▼
                                                     report/index.qmd ──► Quarto ──► GitHub Pages
                                                       volá funkce z R/ a kreslí ggplot2
```

Kód je napsaný jako R balíček `czweather`, takže funkce mají dokumentaci (roxygen komentáře), deklarované závislosti a testy:

| Soubor | Funkce | Co dělá |
|---|---|---|
| `R/download.R` | `archive_url()`, `split_period()`, `fetch_with_retry()`, `download_weather()` | sestaví dotaz na API, rozdělí 76 let na bloky, při limitu (HTTP 429) nebo chybě serveru počká a zopakuje |
| `R/clean.R` | `clean_weather()`, `year_coverage()` | parsování dat, duplicity, hodnoty mimo fyzikální rozsah, Tmin > Tmax, průměr mimo [Tmin, Tmax], pokrytí roku s ohledem na přestupné roky |
| `R/anomalies.R` | `climate_normals()`, `compute_anomalies()` | normál po měsících nebo po dnech (klíč `MM-DD`, takže 29. únor neposune zbytek roku) a odchylky od něj |
| `R/thresholds.R` | `count_days()`, `day_types()`, `count_day_types()` | dny nad/pod prahem podle definic ČHMÚ; u neúplné dekády 2020–2025 průměr na rok |
| `R/trend.R` | `linear_trend()`, `mann_kendall()`, `sens_slope()`, `trend_summary()` | trend za dekádu s intervalem spolehlivosti, Mann-Kendall s korekcí na shodné hodnoty, robustní Senův sklon |
| `R/seasonal.R` | `monthly_ts()`, `stl_components()` | měsíční řada bez mezer a STL rozklad jako tabulka pro ggplot2 |
| `R/format.R` | `format_cz()` | čísla s desetinnou čárkou pro text reportu |

Data jsou v repozitáři, takže report se vyrenderuje bez sítě a vždy se stejným výsledkem. Nová data stáhne ruční workflow **Stažení dat** (stejný skript, výsledné CSV nabídne jako artefakt ke kontrole).

## Spuštění

Potřeba je R ≥ 4.3 a [Quarto](https://quarto.org/).

```r
install.packages(c("curl", "dplyr", "jsonlite", "rlang", "ggplot2", "tidyr",
                   "knitr", "rmarkdown", "testthat", "lintr"))
install.packages(".", repos = NULL, type = "source")   # balíček czweather
```

```bash
quarto render report/index.qmd          # report/index.html
Rscript data-raw/download_weather.R     # znovu stáhnout data (≈ 10 min kvůli limitu API)
```

Použití funkcí samostatně:

```r
library(czweather)
weather <- read_weather("data/weather_daily.csv")
annual <- annual_summary(weather)
trend_summary(annual, "tmean")                    # °C za 10 let pro každé město
count_day_types(weather, "decade")                # tropické, letní, mrazové, ledové dny…
compute_anomalies(weather, ref_period = c(1991, 2020), by = "doy")
```

## Testy a CI

```bash
Rscript -e 'testthat::test_local()'     # 38 testů, přes 150 ověření
Rscript -e 'lintr::lint_dir()'
bash tests/mutation/run.sh              # testy musí odhalit schválně zanesené chyby
```

- **Testy na ručně spočítaných datech** – normál a odchylky včetně 29. února, prahové dny na hranici (30 °C je tropický den, 0 °C není mrazový den), průměr na rok v neúplné dekádě, pokrytí roku 1900 (není přestupný) a 2000 (je).
- **Statistika proti referenci** – Mann-Kendallova p-hodnota se porovnává s `cor.test(method = "kendall")`, i pro data se shodnými hodnotami; Senův sklon musí odolat odlehlé hodnotě, na které lineární regrese selže.
- **Stahování bez sítě** – API je podvržené funkcí, testuje se opakování po HTTP 429/503, okamžitý konec při HTTP 400, převod `null` na `NA` a pokrytí období bloky bez mezer a překryvů.
- **Mutační kontrola v CI** – skript zanese do kódu 9 typických chyb (`>=` místo `>`, prohozené odčítání, chybějící korekce spojitosti, průměr místo mediánu, špatný přestupný rok…) a ověří, že každou z nich testy odhalí.

CI (GitHub Actions) na každý push: `r-lib/actions/setup-r` + `setup-r-dependencies` (R 4.6.2), lintr, testthat, mutační kontrola, render reportu v Quartu, kontrola, že report obsahuje grafy a dopočítaná čísla, a nasazení na GitHub Pages s ověřením dostupnosti.

## Omezení a další kroky

- **Reanalýza není stanice.** ERA5 popisuje buňku 0,25° (≈ 28 × 18 km), takže nezachytí městský tepelný ostrov; maxima a počty tropických dní jsou nižší než na stanicích ČHMÚ. Dalším krokem by bylo porovnání se staniční řadou (Klementinum).
- Mann-Kendallův test nepočítá s autokorelací ročních hodnot; šlo by doplnit předbělení (pre-whitening).
- Srážky jsou v reanalýze nejméně spolehlivá veličina; zajímavé by byly extrémy (maximální denní úhrn, délka suchých období).

## Zdroj dat

Weather data by [Open-Meteo.com](https://open-meteo.com/), licence [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). ERA5: Hersbach, H. et al. (2020), *The ERA5 global reanalysis*, Copernicus Climate Change Service (C3S).

Kód: licence MIT.
