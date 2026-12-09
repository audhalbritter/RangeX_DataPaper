################################################################################
### MERGEABILITY / ID LINKAGE / KEY CLASSES (sourced by audit_osf_phase1.R) ####
################################################################################
###
### Checks local clean data under data/ for:
###   - expected ID / design columns by organisational level
###   - linkage of unique_plant_id / unique_plot_id to metadata
###   - cross-region variable names and categorical values
###   - classes of metadata columns (mismatches only in report)
###
################################################################################

# --- Column alias groups (after janitor::clean_names) -------------------------
KEY_ALIASES <- list(
  region = c("region", "country"),
  site = c("site", "site_id", "siteid"),
  date = c(
    "date", "date_time", "datetime", "date_measurement",
    "date_collection", "date_planting", "year"
  ),
  block_id_original = c("block_id_original"),
  plot_id_original = c("plot_id_original"),
  position_id_original = c("position_id_original"),
  block_id = c("block_id"),
  plot_id = c("plot_id"),
  position_id = c("position_id"),
  treat_warming = c("treat_warming"),
  treat_competition = c("treat_competition"),
  added_focals = c("added_focals", "added_focal"),
  unique_plot_id = c("unique_plot_id"),
  unique_plant_id = c("unique_plant_id"),
  species = c("species"),
  functional_group = c("functional_group"),
  ind_number = c("ind_number", "ind_nr", "ind_no"),
  germination_position_id = c("germination_position_id")
)

# Single expected key set per role (no required/preferred split in the report)
KEYS_BY_ROLE <- list(
  metadata_focal = c(
    "region", "site", "block_id_original", "plot_id_original", "position_id_original",
    "block_id", "position_id", "treat_warming", "treat_competition", "added_focals",
    "species", "functional_group", "ind_number", "unique_plot_id", "unique_plant_id",
    "date"
  ),
  metadata_plot = c(
    "region", "site", "block_id_original", "plot_id_original",
    "block_id", "treat_warming", "treat_competition", "added_focals", "unique_plot_id"
  ),
  focal_measure = c("unique_plant_id", "species", "date"),
  plot_community = c(
    "region", "site", "block_id", "plot_id", "treat_warming", "treat_competition",
    "added_focals", "unique_plot_id", "date"
  ),
  plot_sensor = c("unique_plot_id", "date"),
  site_climate = c("region", "site", "date"),
  germination = c("germination_position_id", "species", "functional_group", "date")
)

EXPECTED_VOCAB <- list(
  site = c("hi", "lo"),
  treat_warming = c("ambi", "warm"),
  treat_competition = c("bare", "vege"),
  added_focals = c("nf", "wf")
)

role_for_file <- function(dataset_id, level, name) {
  if (identical(dataset_id, "0")) {
    if (str_detect(name, regex("plot", ignore_case = TRUE))) return("metadata_plot")
    return("metadata_focal")
  }
  if (dataset_id %in% c("viii", "ix")) return("germination")
  if (identical(dataset_id, "vii")) return("plot_community")
  if (dataset_id %in% c("xiii", "xiv", "xv")) return("plot_sensor")
  if (identical(dataset_id, "xii")) return("site_climate")
  if (!is.na(level) && level == "site") return("site_climate")
  if (!is.na(level) && level == "plot") return("plot_sensor")
  "focal_measure"
}

resolve_col <- function(df_names, aliases) {
  hit <- intersect(aliases, df_names)
  if (length(hit)) hit[[1]] else NA_character_
}

find_keys <- function(df) {
  nms <- names(df)
  out <- map_chr(KEY_ALIASES, ~ resolve_col(nms, .x))
  names(out) <- names(KEY_ALIASES)
  out
}

classify_type <- function(x) {
  if (inherits(x, "Date") || inherits(x, "POSIXct")) return("date")
  if (is.logical(x)) return("logical")
  if (is.integer(x)) return("integer")
  if (is.numeric(x)) return("numeric")
  if (is.character(x) || is.factor(x)) {
    vals <- unique(na.omit(str_trim(as.character(x))))
    if (!length(vals)) return("character")
    if (all(grepl("^\\d{4}-\\d{2}-\\d{2}", vals) | grepl("^\\d{2}\\.\\d{2}\\.\\d{4}$", vals))) {
      return("date-like character")
    }
    return("character")
  }
  class(x)[1]
}

read_with_names <- function(path) {
  tryCatch(
    {
      raw <- read_csv(path, show_col_types = FALSE, guess_max = 10000)
      list(
        raw_names = names(raw),
        df = clean_names(raw)
      )
    },
    error = function(e) {
      warning("Could not read ", path, ": ", conditionMessage(e))
      NULL
    }
  )
}

# --- Discover local clean / metadata files ------------------------------------
local_clean <- tibble(
  path = list.files("data", pattern = "(?i)clean.*\\.csv$", recursive = TRUE, full.names = TRUE)
) |>
  filter(
    !str_detect(path, regex("derived|alternatives|/0_", ignore_case = TRUE)),
    !(str_detect(path, regex("metadata", ignore_case = TRUE)) & !str_detect(path, "^data/metadata/")),
    !str_detect(path, "^data/ZAF/")
  ) |>
  mutate(
    name = basename(path),
    region = str_extract(path, "\\b(CHE|CHN|NOR|ZAF)\\b"),
    dataset_id = map2_chr(path, name, map_dataset),
    level = expected$level[match(dataset_id, expected$dataset_id)]
  )

meta_local <- tibble(
  path = list.files("data/metadata", pattern = "\\.csv$", recursive = TRUE, full.names = TRUE)
) |>
  filter(!str_detect(path, regex("alternatives|/0_|derived", ignore_case = TRUE))) |>
  mutate(
    name = basename(path),
    region = str_extract(path, "\\b(CHE|CHN|NOR|ZAF)\\b"),
    dataset_id = "0",
    level = if_else(str_detect(name, regex("plot", ignore_case = TRUE)), "plot", "focal")
  )

climate_station_local <- tibble(
  path = list.files(
    "data",
    pattern = "(?i)climate.?station|EnvClimateStation",
    recursive = TRUE,
    full.names = TRUE
  )
) |>
  filter(str_detect(path, "\\.csv$")) |>
  mutate(
    name = basename(path),
    region = coalesce(
      str_extract(path, "\\b(CHE|CHN|NOR|ZAF)\\b"),
      str_extract(name, "\\b(CHE|CHN|NOR|ZAF)\\b")
    ),
    dataset_id = "xii",
    level = "site"
  )

local_all <- bind_rows(local_clean, meta_local, climate_station_local) |>
  distinct(path, .keep_all = TRUE) |>
  mutate(
    role = pmap_chr(list(dataset_id, level, name), role_for_file),
    loaded = map(path, read_with_names)
  ) |>
  filter(!map_lgl(loaded, is.null)) |>
  mutate(
    df = map(loaded, "df"),
    raw_names = map(loaded, "raw_names")
  ) |>
  select(-loaded)

# --- Metadata ID indexes ------------------------------------------------------
meta_focal <- local_all |> filter(role == "metadata_focal")
meta_plot <- local_all |> filter(role == "metadata_plot")

focal_ids_by_region <- meta_focal |>
  mutate(
    ids = map(df, function(d) {
      keys <- find_keys(d)
      col <- keys[["unique_plant_id"]]
      if (is.na(col)) return(character())
      unique(tolower(as.character(d[[col]])))
    })
  ) |>
  select(region, ids) |>
  group_by(region) |>
  summarise(ids = list(unique(unlist(ids))), .groups = "drop")

plot_ids_by_region <- meta_plot |>
  mutate(
    ids = map(df, function(d) {
      keys <- find_keys(d)
      col <- keys[["unique_plot_id"]]
      if (is.na(col)) return(character())
      unique(tolower(as.character(d[[col]])))
    })
  ) |>
  select(region, ids) |>
  group_by(region) |>
  summarise(ids = list(unique(unlist(ids))), .groups = "drop")

# Reference cleaned column sets per dataset (+ metadata role)
ref_cols_by_dataset <- local_all |>
  mutate(cols = map(df, names)) |>
  group_by(dataset_id, role) |>
  summarise(
    ref_cols = list({
      tab <- sort(table(unlist(cols)), decreasing = TRUE)
      # columns present in at least half of files for this role
      names(tab)[tab >= max(1, ceiling(length(cols) / 2))]
    }),
    .groups = "drop"
  )

# --- Per-file checks ----------------------------------------------------------
file_checks <- map_dfr(seq_len(nrow(local_all)), function(i) {
  row <- local_all[i, ]
  d <- row$df[[1]]
  raw_nms <- row$raw_names[[1]]
  keys <- find_keys(d)
  role <- row$role
  expected_keys <- KEYS_BY_ROLE[[role]]

  missing_vars <- expected_keys[map_lgl(expected_keys, ~ is.na(keys[[.x]]))]

  # Name differences vs other files of same dataset/role
  ref <- ref_cols_by_dataset |>
    filter(dataset_id == row$dataset_id, role == row$role) |>
    pull(ref_cols)
  ref_cols <- if (length(ref)) ref[[1]] else character()
  file_cols <- names(d)
  only_here <- setdiff(file_cols, ref_cols)
  missing_vs_peers <- setdiff(ref_cols, file_cols)
  # Drop junk index columns from noise
  only_here <- only_here[!str_detect(only_here, "^x\\d+$|^\\.\\.\\.\\d+$")]
  missing_vs_peers <- missing_vs_peers[!str_detect(missing_vs_peers, "^x\\d+$|^\\.\\.\\.\\d+$")]

  name_bits <- c(
    if (length(missing_vs_peers)) paste0("missing vs other regions: ", paste(missing_vs_peers, collapse = ", ")),
    if (length(only_here)) paste0("extra vs other regions: ", paste(only_here, collapse = ", "))
  )
  if (!is.na(keys[["region"]]) && identical(keys[["region"]], "country")) {
    name_bits <- c(name_bits, "`region` stored as `Country`/`country`")
  }
  name_issues <- if (length(name_bits)) paste(name_bits, collapse = "; ") else ""

  # Linkage / content issues
  content_bits <- character()
  plant_col <- keys[["unique_plant_id"]]
  plot_col <- keys[["unique_plot_id"]]

  if (!is.na(plant_col) && !is.na(row$region) && role != "metadata_focal") {
    ids <- unique(tolower(as.character(d[[plant_col]])))
    ids <- ids[!is.na(ids) & nzchar(ids)]
    ref_ids <- focal_ids_by_region |> filter(region == row$region) |> pull(ids)
    if (length(ref_ids) && length(ref_ids[[1]])) {
      orphan <- setdiff(ids, ref_ids[[1]])
      ids_stem <- str_replace(ids, "\\.\\d+$", "")
      orphan_stem <- setdiff(ids_stem, ref_ids[[1]])
      if (length(orphan) && !length(orphan_stem)) {
        content_bits <- c(content_bits, "unique_plant_id matches metadata only after dropping trailing .ind")
      } else if (length(orphan)) {
        content_bits <- c(
          content_bits,
          paste0(length(orphan), " unique_plant_id value(s) not in focal metadata")
        )
      }
    } else {
      content_bits <- c(content_bits, "no focal metadata to check unique_plant_id")
    }
  }

  if (!is.na(plot_col) && !is.na(row$region) && role != "metadata_plot") {
    ids <- unique(tolower(as.character(d[[plot_col]])))
    ids <- ids[!is.na(ids) & nzchar(ids)]
    ref_ids <- plot_ids_by_region |> filter(region == row$region) |> pull(ids)
    if (length(ref_ids) && length(ref_ids[[1]])) {
      orphan <- setdiff(ids, ref_ids[[1]])
      if (length(orphan)) {
        content_bits <- c(
          content_bits,
          paste0(length(orphan), " unique_plot_id value(s) not in plot metadata")
        )
      }
    }
  }

  # Categorical value mismatches vs expected vocabulary (when column present)
  for (vk in names(EXPECTED_VOCAB)) {
    col <- keys[[vk]]
    if (is.na(col)) next
    vals <- unique(na.omit(str_trim(as.character(d[[col]]))))
    unexpected <- setdiff(vals, EXPECTED_VOCAB[[vk]])
    if (length(unexpected)) {
      content_bits <- c(
        content_bits,
        paste0(vk, " unexpected values: ", paste(unexpected, collapse = ", "))
      )
    }
  }

  has_link_fail <- any(str_detect(content_bits, "not in focal metadata|not in plot metadata"))
  status <- if (!length(missing_vars) && !has_link_fail) "complete" else "incomplete"

  tibble(
    path = row$path,
    name = row$name,
    region = row$region,
    dataset_id = row$dataset_id,
    level = row$level,
    role = role,
    status = status,
    missing_variables = paste(missing_vars, collapse = ", "),
    name_issues = name_issues,
    content_issues = paste(content_bits, collapse = "; "),
    keys_found = paste(names(keys)[!is.na(keys)], collapse = ", "),
    columns_clean = paste(names(d), collapse = ", "),
    n_rows = nrow(d),
    n_cols = ncol(d)
  )
})

write_csv(file_checks, file.path(REPORT_DIR, "mergeability_by_file.csv"))

# --- Full schema --------------------------------------------------------------
schema_tbl <- map_dfr(seq_len(nrow(local_all)), function(i) {
  row <- local_all[i, ]
  d <- row$df[[1]]
  tibble(
    path = row$path,
    name = row$name,
    region = row$region,
    dataset_id = row$dataset_id,
    level = row$level,
    role = row$role,
    column = names(d),
    type = map_chr(d, classify_type)
  )
})
write_csv(schema_tbl, file.path(REPORT_DIR, "schema_types.csv"))

# Metadata: ALL columns — class mismatches across regions (by role)
metadata_class_mismatches <- schema_tbl |>
  filter(role %in% c("metadata_focal", "metadata_plot")) |>
  filter(!str_detect(column, "^x\\d+$|^\\.\\.\\.\\d+$|^x$")) |>
  group_by(role, column, region) |>
  summarise(type = paste(sort(unique(type)), collapse = "/"), .groups = "drop") |>
  group_by(role, column) |>
  summarise(
    types = paste(sort(unique(type)), collapse = " / "),
    regions = paste(sort(unique(na.omit(region))), collapse = ", "),
    # Per-region breakdown for the report (avoid "|" — breaks markdown tables)
    by_region = paste(paste0(region, ": ", type), collapse = "; "),
    n_types = n_distinct(type),
    .groups = "drop"
  ) |>
  filter(n_types > 1) |>
  arrange(role, column)

metadata_class_mismatches |>
  pwalk(function(role, column, types, regions, by_region, n_types) {
    add_issue(
      "warning",
      "class",
      paste0("Metadata ", role, " column '", column, "' class mismatch: ", by_region),
      "0",
      NA_character_
    )
  })

# Non-metadata key class mismatches (for dataset sections if useful)
key_schema <- schema_tbl |>
  filter(column %in% unlist(KEY_ALIASES, use.names = FALSE) | column %in% names(KEY_ALIASES))

# Map cleaned column back to canonical key when possible
canon_key <- function(column) {
  for (k in names(KEY_ALIASES)) {
    if (column %in% KEY_ALIASES[[k]] || identical(column, k)) return(k)
  }
  column
}

dataset_key_class_mismatches <- schema_tbl |>
  filter(!role %in% c("metadata_focal", "metadata_plot")) |>
  mutate(key = map_chr(column, canon_key)) |>
  filter(key %in% names(KEY_ALIASES)) |>
  group_by(dataset_id, key, region) |>
  summarise(type = paste(sort(unique(type)), collapse = "/"), .groups = "drop") |>
  group_by(dataset_id, key) |>
  summarise(
    types = paste(sort(unique(type)), collapse = " / "),
    regions = paste(sort(unique(na.omit(region))), collapse = ", "),
    by_region = paste(paste0(region, ": ", type), collapse = "; "),
    n_types = n_distinct(type),
    .groups = "drop"
  ) |>
  filter(n_types > 1)

# --- Metadata categorical value mismatches only -------------------------------
meta_value_rows <- map_dfr(seq_len(nrow(local_all)), function(i) {
  row <- local_all[i, ]
  if (!row$role %in% c("metadata_focal", "metadata_plot")) return(tibble())
  d <- row$df[[1]]
  keys <- find_keys(d)
  map_dfr(names(EXPECTED_VOCAB), function(k) {
    col <- keys[[k]]
    if (is.na(col)) return(tibble())
    vals <- sort(unique(na.omit(str_trim(as.character(d[[col]])))))
    vals <- vals[nzchar(vals)]
    unexpected <- setdiff(vals, EXPECTED_VOCAB[[k]])
    unexpected <- unexpected[nzchar(unexpected)]
    tibble(
      role = row$role,
      region = row$region,
      key = k,
      levels = paste(vals, collapse = " | "),
      unexpected = paste(unexpected, collapse = " | "),
      has_unexpected = length(unexpected) > 0
    )
  })
})

metadata_value_mismatches <- meta_value_rows |>
  filter(has_unexpected, nzchar(unexpected)) |>
  distinct(role, region, key, levels, unexpected)

# block_id style mismatch (harmonised coding)
block_style <- map_dfr(seq_len(nrow(local_all)), function(i) {
  row <- local_all[i, ]
  if (!row$role %in% c("metadata_focal", "metadata_plot")) return(tibble())
  d <- row$df[[1]]
  keys <- find_keys(d)
  col <- keys[["block_id"]]
  if (is.na(col)) return(tibble())
  vals <- sort(unique(na.omit(str_trim(as.character(d[[col]])))))
  tibble(
    region = row$region,
    role = row$role,
    levels = paste(vals, collapse = " | "),
    zero_padded = any(str_detect(vals, "^0[0-9]+$")),
    style = if_else(
      any(str_detect(vals, "^0[0-9]+$")),
      "zero-padded (01, 02, …)",
      "unpadded (1, 2, …)"
    )
  )
}) |>
  distinct(region, style, levels)

metadata_block_mismatch <- n_distinct(block_style$style) > 1

# functional_group presence / vocab differences across focal metadata (informational mismatch)
fg_by_region <- map_dfr(seq_len(nrow(meta_focal)), function(i) {
  row <- meta_focal[i, ]
  d <- row$df[[1]]
  keys <- find_keys(d)
  col <- keys[["functional_group"]]
  if (is.na(col)) {
    return(tibble(region = row$region, levels = NA_character_, present = FALSE))
  }
  vals <- sort(unique(na.omit(str_trim(as.character(d[[col]])))))
  tibble(region = row$region, levels = paste(vals, collapse = " | "), present = TRUE)
})

# --- Per-dataset summary ------------------------------------------------------
dataset_summary <- map_dfr(expected$dataset_id, function(ds) {
  meta <- expected |> filter(dataset_id == ds)
  level <- meta$level[[1]]
  files <- file_checks |> filter(dataset_id == ds)

  if (!nrow(files)) {
    return(tibble(
      dataset_id = ds,
      name = meta$name[[1]],
      level = level,
      role = role_for_file(ds, level, meta$name[[1]]),
      n_local_files = 0L,
      regions_with_files = NA_character_,
      status = "no_local_data",
      summary = "No local clean file available to check mergeability."
    ))
  }

  overall <- if (all(files$status == "complete")) "complete" else "incomplete"
  tibble(
    dataset_id = ds,
    name = meta$name[[1]],
    level = level,
    role = files$role[[1]],
    n_local_files = nrow(files),
    regions_with_files = paste(sort(unique(na.omit(files$region))), collapse = ", "),
    status = overall,
    summary = if (identical(overall, "complete")) {
      "All expected keys present; IDs and values OK."
    } else {
      paste0(
        "Incomplete in ",
        paste(sort(unique(files$region[files$status != "complete"])), collapse = ", ")
      )
    }
  )
})

write_csv(dataset_summary, file.path(REPORT_DIR, "mergeability_by_dataset.csv"))
write_csv(metadata_class_mismatches, file.path(REPORT_DIR, "metadata_class_mismatches.csv"))
if (nrow(metadata_value_mismatches)) {
  write_csv(metadata_value_mismatches, file.path(REPORT_DIR, "metadata_value_mismatches.csv"))
} else {
  write_csv(
    tibble(role = character(), region = character(), key = character(),
           levels = character(), unexpected = character()),
    file.path(REPORT_DIR, "metadata_value_mismatches.csv")
  )
}
write_csv(block_style, file.path(REPORT_DIR, "metadata_block_id_styles.csv"))

file_checks |>
  filter(status == "incomplete") |>
  pwalk(function(...) {
    args <- list(...)
    bits <- c(
      if (nzchar(args$missing_variables)) paste0("missing: ", args$missing_variables),
      if (nzchar(args$content_issues)) args$content_issues
    )
    add_issue(
      "warning",
      "mergeability",
      paste0(args$name, " incomplete — ", paste(bits, collapse = "; ")),
      args$dataset_id,
      args$region
    )
  })

# Expose for markdown report
mergeability_file_checks <- file_checks
mergeability_dataset_summary <- dataset_summary
mergeability_metadata_class_mismatches <- metadata_class_mismatches
mergeability_metadata_value_mismatches <- metadata_value_mismatches
mergeability_block_style <- block_style
mergeability_block_mismatch <- metadata_block_mismatch
mergeability_dataset_key_class_mismatches <- dataset_key_class_mismatches
mergeability_fg_by_region <- fg_by_region
mergeability_EXPECTED_VOCAB <- EXPECTED_VOCAB
