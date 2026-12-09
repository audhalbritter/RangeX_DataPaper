################################################################################
### CHN SURVIVAL: HARMONISE TO variable / value FORMAT #########################
################################################################################

### Data used           : RangeX_clean_Survival_2021_2022_2023_CHN.csv
###                       (OSF: focal_level/CHN/clean/)
### Date last modified  : 09.12.2026
### Purpose             : CHN clean survival data on OSF are stored in wide
###                       format with a column `survival` (0/1). CHE, NOR and
###                       ZAF use long format with `variable` + `value`.
###                       This script converts CHN to the shared format:
###                         variable = "peak_survival"
###                         value    = 0 / 1
###                       Measurement timing for CHN is once per year at peak
###                       season, so "peak_survival" is the appropriate label
###                       (same convention as NOR).
###
### Outputs             : data/survival/CHN/RangeX_clean_Survival_2021_2022_2023_CHN.csv
### Backup              : data/survival/CHN/RangeX_clean_Survival_2021_2022_2023_CHN_wide_BEFORE.csv
###                       (written only when converting from wide `survival`)

################################################################################

library(tidyverse)

### PATHS ######################################################################

IN_CANDIDATES <- c(
  "data/survival/_osf_fresh/CHN/RangeX_clean_Survival_2021_2022_2023_CHN.csv",
  "data/survival/CHN/RangeX_clean_Survival_2021_2022_2023_CHN.csv",
  "data/survival/CHN/RangeX_clean_Survival_2021_2022_2023_CHN_wide_BEFORE.csv"
)

OUT_FILE <- "data/survival/CHN/RangeX_clean_Survival_2021_2022_2023_CHN.csv"
BACKUP_FILE <- "data/survival/CHN/RangeX_clean_Survival_2021_2022_2023_CHN_wide_BEFORE.csv"

OUT_COLS <- c(
  "unique_plant_ID",
  "species",
  "date_measurement",
  "date_planting",
  "collector",
  "variable",
  "value"
)

### LOAD #######################################################################

# Prefer a wide-format source if available so the script can recreate the
# harmonised file from the original OSF structure.
pick_input <- function(candidates) {
  existing <- candidates[file.exists(candidates)]
  if (!length(existing)) {
    stop("No CHN survival file found. Expected one of:\n",
         paste(" -", candidates, collapse = "\n"))
  }
  for (f in existing) {
    d <- read_csv(f, n_max = 1, show_col_types = FALSE)
    if ("survival" %in% names(d) && !"variable" %in% names(d)) return(f)
  }
  # fall back to first existing (may already be harmonised)
  existing[1]
}

in_file <- pick_input(IN_CANDIDATES)
message("Reading: ", in_file)
dat <- read_csv(in_file, show_col_types = FALSE)

### HARMONISE ##################################################################

already_long <- "variable" %in% names(dat) && "value" %in% names(dat)

if (already_long && !"survival" %in% names(dat)) {
  message("Input already has variable/value columns; rewriting standardised output.")
  dat_out <- dat |>
    mutate(
      variable = if_else(
        variable %in% c("survival", "peak_survival"),
        "peak_survival",
        variable
      ),
      value = as.integer(value)
    ) |>
    select(all_of(OUT_COLS))
} else if ("survival" %in% names(dat)) {
  # Backup the original wide OSF-style file
  dir.create(dirname(BACKUP_FILE), recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(BACKUP_FILE)) {
    write_csv(dat, BACKUP_FILE)
    message("Backup of wide-format file written to: ", BACKUP_FILE)
  } else {
    message("Wide-format backup already exists: ", BACKUP_FILE)
  }

  stopifnot(all(dat$survival %in% c(0, 1, NA)))

  dat_out <- dat |>
    mutate(
      variable = "peak_survival",
      value = as.integer(survival)
    ) |>
    select(all_of(OUT_COLS))
} else {
  stop(
    "Unrecognised CHN survival format. Expected either a `survival` column ",
    "(wide) or `variable` + `value` (long). Columns present: ",
    paste(names(dat), collapse = ", ")
  )
}

### VERIFY #####################################################################

stopifnot(identical(names(dat_out), OUT_COLS))
stopifnot(all(dat_out$variable == "peak_survival"))
stopifnot(all(dat_out$value %in% c(0L, 1L)))
stopifnot(!any(is.na(dat_out$value)))
stopifnot(nrow(dat_out) == nrow(dat))

message(
  "Harmonised survival: nrow = ", nrow(dat_out),
  " | peak_survival 0 = ", sum(dat_out$value == 0),
  " | 1 = ", sum(dat_out$value == 1)
)

### WRITE ######################################################################

dir.create(dirname(OUT_FILE), recursive = TRUE, showWarnings = FALSE)
write_csv(dat_out, OUT_FILE)
message("Wrote: ", OUT_FILE)

fresh_out <- "data/survival/_osf_fresh/CHN/RangeX_clean_Survival_2021_2022_2023_CHN.csv"
if (dir.exists(dirname(fresh_out))) {
  write_csv(dat_out, fresh_out)
  message("Also wrote: ", fresh_out)
}

message("Done.")
