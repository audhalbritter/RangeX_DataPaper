################################################################################
### CHN PLOT METADATA: DEDUPLICATE TO ONE ROW PER PLOT #########################
################################################################################

### Data used           : RangeX_clean_MetadataPlot_CHN.csv
###                       (OSF: metadata/CHN/RangeX_clean_MetadataPlot_CHN.csv)
### Date last modified  : 09.12.2026
### Purpose             : The clean CHN plot metadata file on OSF contained one
###                       row per focal plant (546 rows) instead of one row per
###                       plot. Plot-level fields were identical within each
###                       unique_plot_ID. This script collapses the file to 26
###                       unique plot rows, verifies unique_plot_ID against its
###                       components, and writes the corrected clean file.
###
### Outputs             : data/metadata/CHN/RangeX_clean_MetadataPlot_CHN.csv
### Backup              : data/metadata/CHN/RangeX_clean_MetadataPlot_CHN_BEFORE_DEDUP.csv
###                       (written only when the input still has >26 rows)

################################################################################

library(tidyverse)

### PATHS ######################################################################

IN_CANDIDATES <- c(
  "data/metadata/_osf_fresh/CHN/RangeX_clean_MetadataPlot_CHN.csv",
  "data/metadata/CHN/RangeX_clean_MetadataPlot_CHN.csv"
)

OUT_FILE <- "data/metadata/CHN/RangeX_clean_MetadataPlot_CHN.csv"
BACKUP_FILE <- "data/metadata/CHN/RangeX_clean_MetadataPlot_CHN_BEFORE_DEDUP.csv"

PLOT_COLS <- c(
  "region",
  "site",
  "block_ID_original",
  "plot_ID_original",
  "treat_warming",
  "treat_competition",
  "added_focals",
  "block_ID",
  "unique_plot_ID"
)

EXPECTED_N_PLOTS <- 26L

### LOAD #######################################################################

in_file <- IN_CANDIDATES[file.exists(IN_CANDIDATES)][1]
if (is.na(in_file)) {
  stop("No CHN plot metadata file found. Expected one of:\n",
       paste(" -", IN_CANDIDATES, collapse = "\n"))
}

message("Reading: ", in_file)
dat <- read_csv(in_file, show_col_types = FALSE)

missing_cols <- setdiff(PLOT_COLS, names(dat))
if (length(missing_cols)) {
  stop("Missing required columns: ", paste(missing_cols, collapse = ", "))
}

### CHECK CONSISTENCY WITHIN PLOTS #############################################

incon <- dat |>
  group_by(unique_plot_ID) |>
  summarise(
    across(all_of(setdiff(PLOT_COLS, "unique_plot_ID")), n_distinct),
    .groups = "drop"
  ) |>
  filter(if_any(-unique_plot_ID, ~ .x > 1))

if (nrow(incon) > 0) {
  print(incon)
  stop("Plot-level fields are not unique within unique_plot_ID; cannot safely collapse.")
}

### COLLAPSE ###################################################################

# Keep a backup only if we are still looking at the plant-level (duplicated) file
if (nrow(dat) > EXPECTED_N_PLOTS) {
  dir.create(dirname(BACKUP_FILE), recursive = TRUE, showWarnings = FALSE)
  write_csv(dat, BACKUP_FILE)
  message("Backup of pre-collapse file written to: ", BACKUP_FILE,
          " (nrow = ", nrow(dat), ")")
}

dat_plot <- dat |>
  distinct(across(all_of(PLOT_COLS))) |>
  arrange(site, treat_warming, treat_competition, block_ID)

### VERIFY #####################################################################

stopifnot(nrow(dat_plot) == EXPECTED_N_PLOTS)
stopifnot(n_distinct(dat_plot$unique_plot_ID) == EXPECTED_N_PLOTS)
stopifnot(setequal(dat_plot$unique_plot_ID, unique(dat$unique_plot_ID)))

id_check <- dat_plot |>
  mutate(
    expected_ID = paste(
      region, site, treat_warming, treat_competition, added_focals,
      sprintf("%02d", as.integer(block_ID)),
      sep = "."
    ),
    id_ok = unique_plot_ID == expected_ID
  )

if (!all(id_check$id_ok)) {
  print(id_check |> filter(!id_ok))
  stop("Some unique_plot_ID values do not match region.site.treatments.block.")
}

message(
  "Collapsed plot metadata: ", nrow(dat), " -> ", nrow(dat_plot),
  " rows (", n_distinct(dat_plot$unique_plot_ID), " unique plots)."
)

### WRITE ######################################################################

dir.create(dirname(OUT_FILE), recursive = TRUE, showWarnings = FALSE)
write_csv(dat_plot, OUT_FILE)
message("Wrote: ", OUT_FILE)

# Keep the working OSF-fresh copy in sync when present
fresh_out <- "data/metadata/_osf_fresh/CHN/RangeX_clean_MetadataPlot_CHN.csv"
if (dir.exists(dirname(fresh_out))) {
  write_csv(dat_plot, fresh_out)
  message("Also wrote: ", fresh_out)
}

message("Done.")
