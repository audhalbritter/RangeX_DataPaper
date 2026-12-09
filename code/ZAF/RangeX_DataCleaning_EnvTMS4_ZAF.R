################################################################################
### ZAF TMS4 microclimate cleaning
### Rebuilds RangeX_clean_EnvTMS4_ZAF_2022-2024.csv from raw logger files.
###
### Fixes relative to Cleaning_Tomst_script_Final.R:
###   - VNW (plot 8.3) mapped to ZAF.hi.warm.vege.nf.08
###   - column names aligned with CHE/NOR/CHN TMS files
### Other treatment mappings are unchanged pending confirmation from data owners.
################################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(data.table)
  library(lubridate)
})

raw_dir <- "data/climate/ZAF/raw_tomst"
meta_path <- "data/climate/ZAF/toms_meta.csv"
out_path <- "data/climate/ZAF/RangeX_clean_EnvTMS4_ZAF_2022-2024.csv"

# Same VWC fraction as the original cleaning script:
# moist_calibration.R::cal_funNA() returns percent, then the script divides by 100.
cal_funNA <- function(x) {
  ((-1.34e-8) * (x^2) + (2.50e-4) * x + (-1.58e-1))
}

plot_map <- c(
  VL  = "ZAF.lo.ambi.vege.wf.06",
  BL  = "ZAF.lo.ambi.bare.wf.06",
  B   = "ZAF.hi.ambi.bare.wf.08",
  S   = "ZAF.hi.ambi.vege.wf.08",
  BW  = "ZAF.hi.warm.bare.wf.08",
  VSW = "ZAF.hi.warm.vege.wf.08",
  VNW = "ZAF.hi.warm.vege.nf.08",
  VN  = "ZAF.hi.ambi.vege.nf.08"
)

meta <- read_csv(meta_path, show_col_types = FALSE) |>
  transmute(
    Treatment = Treatment,
    plot_id = plot_id,
    tomst_id = as.numeric(gsub("TMS", "", tomst_id))
  )

raw_files <- list.files(raw_dir, pattern = "^data_.*\\.csv$", full.names = TRUE)
stopifnot(length(raw_files) == 8)

read_logger <- function(path) {
  d <- fread(path)
  tomst_id <- as.numeric(strsplit(gsub("data_", "", basename(path)), "_")[[1]][1])
  tibble(
    tomst_id = tomst_id,
    datetime_raw = gsub("/", ".", as.character(d[[2]])),
    TMS_T1 = as.numeric(gsub(",", ".", as.character(d[[4]]))),
    TMS_T2 = as.numeric(gsub(",", ".", as.character(d[[5]]))),
    TMS_T3 = as.numeric(gsub(",", ".", as.character(d[[6]]))),
    TMS_moist = as.numeric(gsub(",", ".", as.character(d[[7]])))
  ) |>
    mutate(
      datetime_raw = if_else(nchar(datetime_raw) == 10,
                             paste0(datetime_raw, " 00:00:00"),
                             datetime_raw)
    ) |>
    # Same rule as read_tomst_data(): repeated logger clocks keep the last record.
    filter(!duplicated(datetime_raw, fromLast = TRUE))
}

# Reproduce the original timestamp handling:
# raw clock strings are parsed as UTC, then converted to Etc/GMT-2.
# That shifts the written clock by +2 hours relative to the logger file.
dat <- map_dfr(raw_files, read_logger) |>
  mutate(
    date_time = ymd_hm(datetime_raw, tz = "UTC"),
    date_time = with_tz(date_time, tzone = "Etc/GMT-2")
  ) |>
  filter(!is.na(date_time)) |>
  distinct(tomst_id, date_time, .keep_all = TRUE) |>
  left_join(meta, by = "tomst_id") |>
  filter(Treatment %in% names(plot_map)) |>
  filter(
    date_time >= as.POSIXct("2022-01-24", tz = "Etc/GMT-2"),
    TMS_T1 >= -40, TMS_T1 <= 60,
    TMS_T2 >= -40, TMS_T2 <= 60,
    TMS_T3 >= -40, TMS_T3 <= 60
  ) |>
  mutate(
    unique_plot_ID = unname(plot_map[Treatment]),
    VWC = cal_funNA(TMS_moist)
  ) |>
  arrange(unique_plot_ID, date_time) |>
  transmute(
    unique_plot_ID,
    date_time = format(date_time, "%Y-%m-%d %H:%M:%S"),
    TMS_T1,
    TMS_T2,
    TMS_T3,
    TMS_moist,
    VWC
  )

stopifnot(!any(duplicated(dat[c("unique_plot_ID", "date_time")])))

write_csv(dat, out_path)
message("Wrote ", out_path, " (", nrow(dat), " rows)")
print(dat |> count(unique_plot_ID))
