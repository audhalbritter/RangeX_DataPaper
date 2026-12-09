################################################################################
### ZAF climate stations (AMRF / UFS Maloti-Drakensberg transect)
###
### Source: African Mountain Research Foundation / SAEON DOIs
###   Witsieshoek:       https://doi.org/10.15493/ARU.17678287
###   Sentinel Car Park: https://doi.org/10.15493/ARU.44042026
###   Alpine Base:       https://doi.org/10.15493/ARU.35804783
###
### Reads Campbell TOA5 daily TableDay CSVs, reports missing days / NAs,
### and summarises mean annual temperature (MAT) and annual precipitation.
################################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
})

raw_dir <- "data/climate/ZAF/station_weather"
out_annual <- file.path(raw_dir, "climate_summary_annual.csv")
out_period <- file.path(raw_dir, "climate_summary_2023-2024.csv")
out_missing <- file.path(raw_dir, "climate_missing_days.csv")

stations <- tribble(
  ~station, ~elevation_m, ~doi, ~file,
  "Witsieshoek",       2244, "10.15493/ARU.17678287", "UFS2_Witsies_TableDay.csv",
  "Sentinel Car Park", 2573, "10.15493/ARU.44042026", "UFS3_Sentinel_TableDay.csv",
  "Alpine Base",       3064, "10.15493/ARU.35804783", "UFS4_AlpineBase_TableDay.csv"
)

# Campbell TOA5: meta, header, units, processing rows, then data (semicolon-separated)
read_toa5_daily <- function(path) {
  header <- read_lines(path, n_max = 4)[[2]] |>
    str_split(";", simplify = TRUE) |>
    as.character() |>
    str_trim()

  dat <- read_delim(
    path,
    delim = ";",
    skip = 4,
    col_names = header,
    col_types = cols(.default = col_character()),
    trim_ws = TRUE,
    show_col_types = FALSE,
    locale = locale(encoding = "UTF-8")
  )

  parse_num <- function(x) {
    x <- str_trim(x)
    x[x %in% c("", "NAN", "NaN", "nan", "NA")] <- NA_character_
    y <- suppressWarnings(as.numeric(x))
    y[abs(y) >= 7999] <- NA_real_ # Campbell missing sentinel
    y
  }

  dat |>
    mutate(
      date = parse_date_time(
        TIMESTAMP,
        orders = c("Y/m/d H:M:S", "Y/m/d H:M", "Y-m-d H:M:S", "Y-m-d H:M"),
        exact = FALSE
      ) |> as_date(),
      AirTemp_Avg = parse_num(AirTemp_Avg),
      AirTemp_Min = parse_num(AirTemp_Min),
      AirTemp_Max = parse_num(AirTemp_Max),
      Rain_Tot = parse_num(Rain_Tot),
      year = year(date)
    ) |>
    filter(!is.na(date)) |>
    arrange(date) |>
    distinct(date, .keep_all = TRUE) |>
    select(date, year, AirTemp_Avg, AirTemp_Min, AirTemp_Max, Rain_Tot)
}

daily <- stations |>
  mutate(path = file.path(raw_dir, file)) |>
  mutate(data = map(path, read_toa5_daily)) |>
  select(station, elevation_m, doi, data) |>
  unnest(data)

# Expected calendar for each station × year present in the data
station_year_span <- daily |>
  group_by(station, elevation_m, doi, year) |>
  summarise(
    observed_start = min(date),
    observed_end = max(date),
    .groups = "drop"
  )

expected <- station_year_span |>
  mutate(
    year_start = make_date(year, 1, 1),
    year_end = make_date(year, 12, 31),
    date = map2(year_start, year_end, ~ seq(.x, .y, by = "day"))
  ) |>
  select(station, elevation_m, doi, year, date) |>
  unnest(date)

daily_full <- expected |>
  left_join(
    daily,
    by = c("station", "elevation_m", "doi", "year", "date")
  ) |>
  mutate(
    day_missing = is.na(AirTemp_Avg) & is.na(Rain_Tot),
    # day present in file but variable NA
    temp_na = !day_missing & is.na(AirTemp_Avg),
    rain_na = !day_missing & is.na(Rain_Tot)
  )

missing_days <- daily_full |>
  filter(day_missing | temp_na | rain_na) |>
  transmute(
    station, elevation_m, doi, year, date,
    issue = case_when(
      day_missing ~ "day_missing",
      temp_na & rain_na ~ "temp_and_rain_na",
      temp_na ~ "temp_na",
      rain_na ~ "rain_na"
    )
  )

missing_summary <- daily_full |>
  group_by(station, elevation_m, doi, year) |>
  summarise(
    days_in_year = n(),
    days_present = sum(!day_missing),
    days_missing = sum(day_missing),
    temp_na_on_present_days = sum(temp_na),
    rain_na_on_present_days = sum(rain_na),
    completeness = days_present / days_in_year,
    .groups = "drop"
  )

annual <- daily_full |>
  group_by(station, elevation_m, doi, year) |>
  summarise(
    date_start = min(date[!day_missing], na.rm = TRUE),
    date_end = max(date[!day_missing], na.rm = TRUE),
    n_days = sum(!day_missing),
    n_temp = sum(!is.na(AirTemp_Avg)),
    n_rain = sum(!is.na(Rain_Tot)),
    days_in_year = n(),
    days_missing = sum(day_missing),
    temp_na_on_present_days = sum(temp_na),
    rain_na_on_present_days = sum(rain_na),
    completeness = n_days / days_in_year,
    full_year = completeness >= 0.90,
    MAT_C = mean(AirTemp_Avg, na.rm = TRUE),
    precip_mm = sum(Rain_Tot, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    MAT_C = round(MAT_C, 2),
    precip_mm = round(precip_mm, 1),
    completeness = round(completeness, 4)
  )

# Interannual SE across years: sd(x) / sqrt(n)
se <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < 2) return(NA_real_)
  stats::sd(x) / sqrt(length(x))
}

# Mean over 2023-2024 (include years even if slightly incomplete; flag coverage)
# SE is the interannual standard error of the two annual values.
period_2023_2024 <- annual |>
  filter(year %in% c(2023, 2024)) |>
  group_by(station, elevation_m, doi) |>
  summarise(
    years = paste(year, collapse = ","),
    n_years = n(),
    mean_completeness = round(mean(completeness), 4),
    total_days_missing = sum(days_missing),
    total_temp_na = sum(temp_na_on_present_days),
    total_rain_na = sum(rain_na_on_present_days),
    # Compute SE on the annual vectors before replacing them with means
    MAT_SE = se(MAT_C),
    precip_SE = se(precip_mm),
    MAT_C = mean(MAT_C),
    precip_mm = mean(precip_mm),
    .groups = "drop"
  ) |>
  mutate(
    MAT_C = round(MAT_C, 2),
    MAT_SE = round(MAT_SE, 2),
    precip_mm = round(precip_mm, 1),
    precip_SE = round(precip_SE, 1),
    MAT_mean_se = sprintf("%.2f ± %.2f", MAT_C, MAT_SE),
    precip_mean_se = sprintf("%.1f ± %.1f", precip_mm, precip_SE)
  ) |>
  arrange(desc(elevation_m))

write_csv(annual, out_annual)
write_csv(period_2023_2024, out_period)
write_csv(missing_days, out_missing)

cat("\n=== Missing-data summary (calendar year) ===\n")
print(as.data.frame(missing_summary), row.names = FALSE)

cat("\n=== Annual MAT and precipitation ===\n")
print(
  as.data.frame(
    annual |>
      select(station, year, n_days, days_missing, MAT_C, precip_mm, completeness)
  ),
  row.names = FALSE
)

cat("\n=== 2023-2024 averages (mean ± SE across years) ===\n")
print(
  as.data.frame(
    period_2023_2024 |>
      select(
        station, elevation_m, n_years, total_days_missing,
        MAT_mean_se, precip_mean_se, MAT_C, MAT_SE, precip_mm, precip_SE
      )
  ),
  row.names = FALSE
)

cat("\nWrote:\n", out_annual, "\n", out_period, "\n", out_missing, "\n", sep = "")
