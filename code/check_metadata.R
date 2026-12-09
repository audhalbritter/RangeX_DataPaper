################################################################################
### METADATA: DOWNLOAD AND CONSISTENCY CHECKS ################################
################################################################################

### Data source : https://osf.io/bg2mu (node: bg2mu)
### Regions     : CHE, CHN, NOR, ZAF
### Purpose     : Download clean plot- and focal-level metadata and check that
###               column structure and categorical entries are consistent.

################################################################################

library(tidyverse)
library(janitor)
library(dataDownloader)

if (!requireNamespace("osfr", quietly = TRUE)) {
  install.packages("osfr")
}
library(osfr)

OSF_NODE <- "bg2mu"

EXPECTED_FOCAL <- c(
  "date_planting",
  "region",
  "site",
  "block_id_original",
  "plot_id_original",
  "position_id_original",
  "species",
  "functional_group",
  "treat_warming",
  "treat_competition",
  "added_focals",
  "block_id",
  "position_id",
  "ind_number",
  "unique_plot_id",
  "unique_plant_id"
)

EXPECTED_PLOT <- c(
  "region",
  "site",
  "block_id_original",
  "plot_id_original",
  "treat_warming",
  "treat_competition",
  "added_focals",
  "block_id",
  "unique_plot_id"
)

CHN_PLOT_DERIVED_FILE <- "RangeX_clean_MetadataPlot_CHN_derived.csv"
ZAF_FOCAL_DERIVED_FILE <- "RangeX_FocalMetadata_ZAF_derived.csv"
ZAF_FOCAL_NEW_FILE <- "RangeX_metadata_focal_ZAF.csv"

METADATA_FILES <- tribble(
  ~region, ~level, ~file, ~remote_path,
  "CHE", "plot", "RangeX_clean_MetadataPlot_CHE.csv", "metadata/CHE/clean",
  "CHE", "focal", "RangeX_clean_MetadataFocal_CHE.csv", "metadata/CHE/clean",
  "CHN", "plot", "RangeX_clean_MetadataPlot_CHN.csv", "metadata/CHN",
  "CHN", "focal", "RangeX_clean_MetadataFocal_CHN.csv", "metadata/CHN",
  "NOR", "plot", "RangeX_metadata_plot_NOR.csv", "metadata/NOR/clean",
  "NOR", "focal", "RangeX_metadata_focal_NOR.csv", "metadata/NOR/clean",
  "ZAF", "plot", "RangeX_PlotMetadata_ZAF_clean.csv", "metadata/ZAF/clean",
  "ZAF", "focal", "RangeX_FocalMetadata_ZAF_clean.csv", "metadata/ZAF/clean"
)

download_metadata_file <- function(region, level, file, remote_path) {
  local_path <- file.path("data/metadata", region)
  dir.create(local_path, recursive = TRUE, showWarnings = FALSE)

  if (file.exists(file.path(local_path, file))) {
    return(tibble(region = region, level = level, file = file, status = "local"))
  }

  tryCatch(
    {
      get_file(
        node = OSF_NODE,
        file = file,
        path = local_path,
        remote_path = remote_path
      )
      tibble(region = region, level = level, file = file, status = "ok")
    },
    error = function(e) {
      node <- osf_retrieve_node(OSF_NODE)
      match <- node |>
        osf_ls_files(path = remote_path, n_max = Inf) |>
        filter(.data$name == file)

      if (nrow(match) == 0) {
        return(tibble(region = region, level = level, file = file, status = "missing"))
      }

      osf_download(match, path = local_path, conflicts = "overwrite")
      tibble(region = region, level = level, file = file, status = "ok")
    }
  )
}

read_metadata <- function(path) {
  df <- read_csv(path, show_col_types = FALSE) |>
    clean_names()

  if ("...1" %in% names(df)) {
    df <- select(df, -"...1")
  }

  if ("planting_date" %in% names(df) && !"date_planting" %in% names(df)) {
    df <- rename(df, date_planting = planting_date)
  }

  df
}

classify_column <- function(x) {
  if (inherits(x, "Date") || inherits(x, "POSIXct")) {
    return("date")
  }

  if (is.logical(x)) {
    return("logical")
  }

  if (is.integer(x)) {
    return("integer")
  }

  if (is.numeric(x)) {
    return("numeric")
  }

  if (is.character(x)) {
    vals <- unique(na.omit(str_trim(x)))
    if (!length(vals)) {
      return("character")
    }

    numeric_like <- suppressWarnings(!is.na(as.numeric(vals)) & !grepl("^0[0-9]", vals))
    if (all(numeric_like)) {
      return("numeric-like character")
    }

    return("categorical")
  }

  class(x)[1]
}

summarise_metadata <- function(df, region, level) {
  map_dfr(names(df), function(column) {
    x <- df[[column]]
    tibble(
      region = region,
      level = level,
      column = column,
      type = classify_column(x),
      n_rows = length(x),
      n_missing = sum(is.na(x) | (is.character(x) & !nzchar(str_trim(x)))),
      n_unique = n_distinct(x, na.rm = TRUE)
    )
  })
}

check_expected_columns <- function(df, region, level, expected) {
  present <- names(df)
  tibble(
    region = region,
    level = level,
    missing_columns = paste(setdiff(expected, present), collapse = ", "),
    extra_columns = paste(setdiff(present, expected), collapse = ", "),
    passed = length(setdiff(expected, present)) == 0 && length(setdiff(present, expected)) == 0
  )
}

build_chn_plot_metadata <- function(
  focal_path = "data/metadata/CHN/RangeX_clean_MetadataFocal_CHN.csv",
  out_path = file.path("data/metadata/CHN", CHN_PLOT_DERIVED_FILE)
) {
  focal <- read_metadata(focal_path)

  plot_meta <- focal |>
    distinct(
      .data$region,
      .data$site,
      .data$block_id_original,
      .data$plot_id_original,
      .data$treat_warming,
      .data$treat_competition,
      .data$added_focals,
      .data$block_id,
      .data$unique_plot_id
    ) |>
    mutate(
      block_ID = sprintf("%02d", as.integer(.data$block_id))
    ) |>
    transmute(
      region = .data$region,
      site = .data$site,
      block_ID_original = .data$block_id_original,
      plot_ID_original = .data$plot_id_original,
      treat_warming = .data$treat_warming,
      treat_competition = .data$treat_competition,
      added_focals = .data$added_focals,
      block_ID = .data$block_ID,
      unique_plot_ID = .data$unique_plot_id
    ) |>
    arrange(.data$site, .data$block_ID_original, .data$plot_ID_original)

  if (nrow(plot_meta) != 26) {
    warning("CHN derived plot metadata has ", nrow(plot_meta), " rows; expected 26.")
  }

  write_csv(plot_meta, out_path)
  plot_meta
}

resolve_zaf_new_focal_path <- function(
  candidates = c(
    file.path("data/metadata/ZAF", ZAF_FOCAL_NEW_FILE)
  )
) {
  existing <- candidates[file.exists(candidates)]
  if (!length(existing)) {
    stop(
      "Could not find ", ZAF_FOCAL_NEW_FILE,
      ". Download it from OSF (metadata/ZAF/clean) or place it in data/metadata/ZAF/."
    )
  }
  existing[[1]]
}

build_zaf_focal_metadata <- function(
  old_path = "data/metadata/ZAF/RangeX_FocalMetadata_ZAF_clean.csv",
  new_path = resolve_zaf_new_focal_path(),
  out_path = file.path("data/metadata/ZAF", ZAF_FOCAL_DERIVED_FILE)
) {
  old <- read_metadata(old_path) |>
    mutate(
      ind_number = as.integer(.data$plant_id_original),
      date_planting = as.Date(.data$date_planting),
      position_id = sprintf("%02d", as.integer(.data$position_id)),
      position_id_original = as.integer(.data$position_id_original),
      added_focals = if_else(
        is.na(.data$added_focals) | !nzchar(.data$added_focals),
        "wf",
        .data$added_focals
      ),
      treat_competition = if_else(.data$treat_competition == "veg", "vege", .data$treat_competition)
    )

  new <- read_metadata(new_path) |>
    mutate(
      ind_number = as.integer(.data$ind_number),
      position_id = sprintf("%02d", as.integer(.data$position_id)),
      position_id_original = as.integer(.data$position_id_original),
      added_focals = if_else(
        is.na(.data$added_focals) | !nzchar(.data$added_focals),
        "wf",
        .data$added_focals
      ),
      treat_competition = if_else(.data$treat_competition == "veg", "vege", .data$treat_competition)
    )

  species_fg <- bind_rows(
    new |>
      count(.data$species, .data$functional_group, sort = TRUE) |>
      group_by(.data$species) |>
      slice(1) |>
      ungroup() |>
      select(species, functional_group),
    tribble(
      ~species, ~functional_group,
      "cotorb", "succulent",
      "clifnit", "shrub",
      "pyrang", "shrub"
    )
  ) |>
    distinct(.data$species, .keep_all = TRUE)

  new_updates <- new |>
    distinct(.data$unique_plot_id, .data$position_id, .data$ind_number, .keep_all = TRUE) |>
    select(
      unique_plot_id,
      position_id,
      ind_number,
      species_new = species,
      functional_group_new = functional_group,
      date_planting_new = date_planting
    )

  old_rows <- old |>
    left_join(new_updates, by = c("unique_plot_id", "position_id", "ind_number")) |>
    mutate(
      species = coalesce(.data$species_new, .data$species),
      functional_group = coalesce(
        .data$functional_group_new,
        species_fg$functional_group[match(.data$species, species_fg$species)]
      ),
      date_planting = coalesce(.data$date_planting_new, .data$date_planting)
    )

  missing_rows <- new |>
    distinct(.data$unique_plot_id, .data$position_id, .data$ind_number, .keep_all = TRUE) |>
    anti_join(
      old |>
        select(unique_plot_id, position_id, ind_number),
      by = c("unique_plot_id", "position_id", "ind_number")
    ) |>
    mutate(
      position_id_original = coalesce(
        .data$position_id_original,
        as.integer(.data$position_id)
      ),
      date_planting = coalesce(.data$date_planting, as.Date("2022-10-19")),
      block_id = sprintf("%02d", as.integer(.data$block_id)),
      unique_position_id = paste(.data$unique_plot_id, .data$position_id, sep = "."),
      unique_plant_id = paste(.data$unique_position_id, .data$ind_number, sep = ".")
    )

  focal_meta <- bind_rows(old_rows, missing_rows) |>
    mutate(
      functional_group = coalesce(
        .data$functional_group,
        species_fg$functional_group[match(.data$species, species_fg$species)]
      ),
      unique_plant_id = str_replace(.data$unique_plant_id, "^zaf", "ZAF")
    ) |>
    transmute(
      date_planting = .data$date_planting,
      region = .data$region,
      site = .data$site,
      block_id_original = .data$block_id_original,
      plot_id_original = .data$plot_id_original,
      position_id_original = .data$position_id_original,
      species = .data$species,
      functional_group = .data$functional_group,
      treat_warming = .data$treat_warming,
      treat_competition = .data$treat_competition,
      added_focals = .data$added_focals,
      block_id = .data$block_id,
      position_id = .data$position_id,
      ind_number = .data$ind_number,
      unique_plot_id = .data$unique_plot_id,
      unique_plant_id = .data$unique_plant_id
    ) |>
    arrange(.data$unique_plot_id, .data$position_id, .data$ind_number)

  if (nrow(focal_meta) != 1176) {
    warning("ZAF derived focal metadata has ", nrow(focal_meta), " rows; expected 1176.")
  }

  if (any(is.na(focal_meta$functional_group))) {
    missing_fg <- focal_meta |>
      filter(is.na(.data$functional_group)) |>
      distinct(.data$species)
    warning(
      "Missing functional_group for species: ",
      paste(missing_fg$species, collapse = ", ")
    )
  }

  write_csv(focal_meta, out_path)
  focal_meta
}

download_log <- METADATA_FILES |>
  pmap(download_metadata_file) |>
  bind_rows()

print(download_log, n = Inf)

chn_plot_derived <- build_chn_plot_metadata()
cat(
  "\nCHN plot metadata derived from focal data: ",
  nrow(chn_plot_derived),
  " rows -> data/metadata/CHN/",
  CHN_PLOT_DERIVED_FILE,
  "\n",
  sep = ""
)

zaf_focal_derived <- build_zaf_focal_metadata()
cat(
  "\nZAF focal metadata derived from clean + newer OSF file: ",
  nrow(zaf_focal_derived),
  " rows -> data/metadata/ZAF/",
  ZAF_FOCAL_DERIVED_FILE,
  "\n",
  sep = ""
)

metadata_files_for_checks <- METADATA_FILES |>
  mutate(
    file = case_when(
      region == "CHN" & level == "plot" ~ CHN_PLOT_DERIVED_FILE,
      region == "ZAF" & level == "focal" ~ ZAF_FOCAL_DERIVED_FILE,
      TRUE ~ file
    ),
    path = file.path("data/metadata", region, file)
  )

metadata_tables <- metadata_files_for_checks |>
  pmap(function(region, level, file, remote_path, path) {
    read_metadata(path)
  }) |>
  set_names(paste(metadata_files_for_checks$region, metadata_files_for_checks$level, sep = "_"))

column_checks <- imap(metadata_tables, function(df, name) {
  parts <- str_split(name, "_", n = 2, simplify = TRUE)
  region <- parts[1]
  level <- parts[2]
  expected <- if (level == "plot") EXPECTED_PLOT else EXPECTED_FOCAL
  check_expected_columns(df, region, level, expected)
}) |>
  bind_rows()

type_summary <- imap(metadata_tables, function(df, name) {
  parts <- str_split(name, "_", n = 2, simplify = TRUE)
  summarise_metadata(df, parts[1], parts[2])
}) |>
  bind_rows()

type_mismatches <- type_summary |>
  group_by(level, column) |>
  filter(n_distinct(type) > 1) |>
  arrange(level, column, region)

row_summary <- metadata_files_for_checks |>
  mutate(n_rows = map_int(path, ~ nrow(read_metadata(.x)))) |>
  select(region, level, file, n_rows)

cat("\n================ METADATA CHECK SUMMARY ================\n\n")
cat("Rows per file:\n")
print(row_summary)

cat("\nExpected column check:\n")
print(column_checks)

cat("\nColumn types by region:\n")
print(type_summary |> arrange(level, column, region), n = Inf)

cat("\nType mismatches across regions:\n")
if (nrow(type_mismatches) == 0) {
  cat("None\n")
} else {
  print(type_mismatches, n = Inf)
}

cat("\nShared categorical levels (treatment variables should match):\n")
for (lvl in c("plot", "focal")) {
  shared_cols <- if (lvl == "plot") {
    c("site", "treat_warming", "treat_competition", "added_focals")
  } else {
    c("site", "treat_warming", "treat_competition", "added_focals", "functional_group")
  }

  cat("\n", toupper(lvl), ":\n", sep = "")
  for (col in shared_cols) {
    vals <- metadata_files_for_checks |>
      filter(level == lvl) |>
      mutate(values = pmap(list(region, file), \(region, file) {
        read_metadata(file.path("data/metadata", region, file))[[col]] |>
          unique() |>
          na.omit() |>
          sort()
      })) |>
      select(region, values)

    cat(" ", col, ":\n", sep = "")
    walk2(vals$region, vals$values, \(region, values) {
      cat("   ", region, ": ", paste(values, collapse = ", "), "\n", sep = "")
    })
  }
}

if (any(!column_checks$passed)) {
  warning("Some metadata files do not match the expected column sets.")
}
