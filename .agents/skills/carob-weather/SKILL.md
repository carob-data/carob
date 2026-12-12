---
name: carob-weather
description: >-
  Process meteorological and weather-station time series into Carob's `wth`
  table, including sub-hourly to hourly aggregation and shared weather helpers.
  Use when writing a `scripts/weather/` script or attaching weather data via
  `write_files(..., wth=wth)` to an agronomy or trial script.
---

# Carob Weather Data (`wth`)

Pass weather time series via `carobiner::write_files(path, meta, d, wth=wth)`. Never aggregate weather time series into `d`.

## Table Structure

- **`d`** holds station/trial metadata and geography (`station_id`, `station_name`, `country`, `location`, `latitude`, `longitude`, `elevation`, `geo_from_source`, `is_survey`, `on_farm`, etc.) — one row per station for standalone `weather` scripts, or the trial/plot table for agronomic scripts with companion weather data.
- **`wth`** holds the time series linked by `station_id` (or `trial_id` / `location` as appropriate), `date` (`"YYYY-MM-DD"`), and optional `time` (`"HH:00"` for hourly series).
- Check terminag `variables/variables_weather.csv` for standard weather variable names and units (e.g. `temp`/`tmin`/`tmax` °C, `rhum`/`rhmn`/`rhmx` %, `prec` mm, `wspd`/`wspdmx` m/s, `wdir` degrees from north, `vapr`/`vpd`/`pressure` hPa, `srad` kJ/m² or `irad` W/m², `ETo` mm).
- Convert compass-rose labels (e.g. `N`, `NNE`, `NE`) to degrees (`0`, `22.5`, `45`, …) and note the conversion in `## NOTES`.
- Watch for sentinel missing values in logger exports (`-99`, `-99.99`, `-100`, `"---"`, `"------"`, `"NULL"`) and convert them to `NA`.

## Sub-Hourly to Hourly Aggregation

Aggregate sub-hourly weather observations (e.g. 1–30 min intervals) to hourly (`HH:00`) using the shared helper in `scripts/weather/_functions.R`:

```r
agg_hourly <- carobiner::get_function("aggregate_hourly", path, "weather")
wth <- agg_hourly(wth)
```

`aggregate_hourly()` groups by `station_id`, `date`, and hour (`%02d:00`) and applies:
- **Sum** for accumulated fluxes/totals: `prec`, `srad`, `par`, `ETo`, `ETP`, `Epan`
- **Max** for upper extremes: `tmax`, `rhmx`, `wspdmx`, `wgst`
- **Min** for lower extremes: `tmin`, `rhmn`, `wspd_min`
- **Circular mean** for `wdir`, and **`wind_dir_max`** taken at peak `wspdmx` (falling back to circular mean if `wspdmx` is absent)
- **Mean** for other numeric state/flux variables (e.g. `temp`, `rhum`, `wspd`, `vpd`, `pressure`, `irad`)

Ensure `wth$time` starts with `H:` or `HH:` (e.g. `"08:15:00"`) and numeric columns are already coerced before calling `agg_hourly(wth)`.

## Shared Weather Helpers

Check `scripts/weather/_functions.R` before writing boilerplate for recurring station networks (for example, `africa_rice_weather()` for AfricaRice weather-station workbooks). Load shared helpers via `carobiner::get_function("<name>", path, "weather")`.
