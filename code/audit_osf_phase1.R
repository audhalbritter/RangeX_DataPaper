################################################################################
### OSF DATA CONSISTENCY AUDIT — PHASE 1 (REPORT ONLY) #########################
################################################################################
###
### Purpose : Inventory OSF bg2mu raw/clean files vs data-paper Table 1;
###           check naming, cleaning-code coverage, metadata mergeability,
###           and shared variable classes. Does NOT modify OSF or clean data.
###
### Outputs : reports/expected_datasets_table1.csv
###           reports/osf_inventory.csv
###           reports/issues.csv
###           reports/cleaning_code_matrix.csv
###           reports/osf_consistency_phase1.md
###
################################################################################

library(tidyverse)
library(janitor)
library(lubridate)
library(osfr)

OSF_NODE <- "bg2mu"
REPORT_DIR <- "reports"
dir.create(REPORT_DIR, recursive = TRUE, showWarnings = FALSE)

issues <- tibble(
  severity = character(),
  check = character(),
  dataset_id = character(),
  region = character(),
  detail = character()
)

add_issue <- function(severity, check, detail, dataset_id = NA_character_, region = NA_character_) {
  issues <<- bind_rows(
    issues,
    tibble(
      severity = severity,
      check = check,
      dataset_id = dataset_id,
      region = region,
      detail = detail
    )
  )
}

################################################################################
### 1. EXPECTED INVENTORY FROM TABLE 1 #########################################
################################################################################

# Manually curated from RangeX_data_paper_in_progress.docx Table 1
# (docx table extraction is lossy; this encodes the paper structure explicitly)

expected <- tribble(
  ~dataset_id, ~name, ~level, ~regions_expected, ~keywords,
  "0", "Metadata", "focal_plot", "CHE,CHN,NOR,ZAF", "Metadata|metadata",
  "i", "Survival", "focal", "CHE,CHN,NOR,ZAF", "Survival|survival",
  "ii", "Initial planting size", "focal", "CHE,CHN,ZAF", "InitialSize|Initial.?[Ss]ize|initial.?size",
  "iii", "Yearly/repeated demographics", "focal", "CHE,CHN,NOR,ZAF",
  "YearlyDemographics|YearlySize|Demographics|demograph|traits_low|traits_high|2021_2_data|2023_lower|2023_upper",
  "iv", "Plant functional leaf traits", "focal", "CHE,CHN,NOR",
  "LeafTraits|Leaftraits|Leaf.?[Tt]raits|leaf.?traits|functional_traits",
  "v", "Root traits", "focal", "CHE", "RootTraits|RootBiomass|RootScan|root",
  "vi", "Aboveground biomass", "focal", "CHE,NOR", "FocalBiomass|BiomassDryweight|Aboveground.?[Bb]iomass",
  "vii", "Plant species community composition", "plot", "CHE,CHN,NOR,ZAF",
  "VegSurvey|community|Community|veg.?survey|Native.?Sp",
  "viii", "Germination rate", "focal", "CHE", "RateGermination|Germination",
  "ix", "Aboveground seedling biomass and traits", "focal", "CHE", "SeedlingBiomass|BiomassSeedling|seedling",
  "x", "Phenology", "focal", "CHE,NOR", "Phenology|phenology",
  "xi", "Seeds number and mass", "focal", "CHE,NOR", "SeedTraits|SeedNumber|SeedWeight|seed_weight|seeds",
  "xii", "Climate (climate station)", "site", "CHE,NOR", "climate.?station|ClimateStation|EnvStation|weather|Climate station",
  "xiii", "Soil temperature (HOBO)", "plot", "CHE", "HOBO|EnvHOBO|hobo",
  "xiv", "Microclimate (TMS4)", "plot", "CHE,CHN,NOR,ZAF",
  "TMS|TOMST|EnvTMS|Tompst|tompst|toms_meta|microclimate|/temperature/",
  "xv", "Ecosystem CO2 fluxes", "plot", "CHE,NOR,ZAF", "carbonflux|carbon.?flux|CO2|soil_measurement"
) |>
  mutate(
    regions_list = str_split(regions_expected, ",")
  )

write_csv(
  expected |> select(-regions_list),
  file.path(REPORT_DIR, "expected_datasets_table1.csv")
)

message("Wrote expected_datasets_table1.csv")

################################################################################
### 2. CRAWL OSF ###############################################################
################################################################################

crawl_osf <- function(node_id = OSF_NODE) {
  node <- osf_retrieve_node(node_id)

  walk_path <- function(path = NULL) {
    items <- tryCatch(
      {
        if (is.null(path) || !nzchar(path)) {
          osf_ls_files(node, n_max = Inf)
        } else {
          osf_ls_files(node, path = path, n_max = Inf)
        }
      },
      error = function(e) {
        warning("Failed to list path '", path, "': ", conditionMessage(e))
        tibble()
      }
    )

    if (nrow(items) == 0) {
      return(tibble())
    }

    # folders vs files: folders typically have no file extension in name and
    # listing children succeeds; use meta materialization
    is_folder <- map_lgl(seq_len(nrow(items)), function(i) {
      mat <- items$meta[[i]]$attributes$materialized_path %||% ""
      # directories often end with /
      kind <- items$meta[[i]]$attributes$kind %||% NA_character_
      identical(kind, "folder")
    })

    files <- items[!is_folder, , drop = FALSE]
    folders <- items[is_folder, , drop = FALSE]

    out <- tibble()
    if (nrow(files) > 0) {
      out <- bind_rows(out, map_dfr(seq_len(nrow(files)), function(i) {
        attr <- files$meta[[i]]$attributes
        tibble(
          name = files$name[i],
          id = files$id[i],
          path = path %||% "",
          materialized_path = attr$materialized_path %||% file.path(path %||% "", files$name[i]),
          kind = attr$kind %||% "file",
          size = attr$size %||% NA_real_,
          date_modified = attr$date_modified %||% NA_character_
        )
      }))
    }

    if (nrow(folders) > 0) {
      for (i in seq_len(nrow(folders))) {
        child_path <- if (is.null(path) || !nzchar(path)) {
          folders$name[i]
        } else {
          file.path(path, folders$name[i])
        }
        out <- bind_rows(out, walk_path(child_path))
      }
    }

    out
  }

  walk_path(NULL)
}

`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0) return(b)
  if (is.character(a) && length(a) == 1 && !nzchar(a)) return(b)
  a
}

message("Crawling OSF (this may take several minutes)...")
inventory_cache <- file.path(REPORT_DIR, "osf_inventory_raw_cache.rds")
if (file.exists(inventory_cache) && !isTRUE(as.logical(Sys.getenv("FORCE_OSF_CRAWL", "false")))) {
  message("Loading cached OSF crawl from ", inventory_cache, " (set FORCE_OSF_CRAWL=true to refresh)")
  inventory_raw <- readRDS(inventory_cache)
} else {
  inventory_raw <- crawl_osf()
  saveRDS(inventory_raw, inventory_cache)
}

inventory <- inventory_raw |>
  mutate(
    materialized_path = str_replace(materialized_path, "^/", ""),
    path_norm = str_replace_all(materialized_path, "\\\\", "/"),
    region = str_extract(path_norm, "\\b(CHE|CHN|NOR|ZAF)\\b"),
    raw_clean = case_when(
      str_detect(path_norm, "(?i)/(clean)(/|$)") | str_detect(name, "(?i)clean") ~ "clean",
      str_detect(path_norm, "(?i)/(raw)(/|$)") | str_detect(name, "(?i)raw") ~ "raw",
      TRUE ~ "unknown"
    ),
    roman_in_name = str_extract(name, "(?i)^([ivx]+)_"),
    roman_in_name = str_remove(roman_in_name, "_$") |> str_to_lower()
  )

# Map to dataset_id via keywords
map_dataset <- function(path_norm, name) {
  text <- paste(path_norm, name)
  for (i in seq_len(nrow(expected))) {
    if (str_detect(text, regex(expected$keywords[i], ignore_case = TRUE))) {
      return(expected$dataset_id[i])
    }
  }
  # carbonfluxes folder
  if (str_detect(text, regex("carbonflux", ignore_case = TRUE))) {
    return("xv")
  }
  if (str_detect(text, regex("metadata", ignore_case = TRUE))) {
    return("0")
  }
  NA_character_
}

inventory <- inventory |>
  mutate(dataset_id = map2_chr(path_norm, name, map_dataset))

write_csv(inventory, file.path(REPORT_DIR, "osf_inventory.csv"))
message("Wrote osf_inventory.csv (", nrow(inventory), " files)")

################################################################################
### 3. PRESENCE + NAMING CHECKS ################################################
################################################################################

# Expand expected cells
expected_cells <- expected |>
  select(dataset_id, name, level, regions_expected) |>
  separate_rows(regions_expected, sep = ",") |>
  rename(region = regions_expected) |>
  crossing(raw_clean = c("raw", "clean"))

presence <- expected_cells |>
  left_join(
    inventory |>
      filter(!is.na(dataset_id), !is.na(region), raw_clean %in% c("raw", "clean")) |>
      count(dataset_id, region, raw_clean, name = "n_files"),
    by = c("dataset_id", "region", "raw_clean")
  ) |>
  mutate(
    n_files = replace_na(n_files, 0L),
    status = if_else(n_files > 0, "present", "missing")
  )

# Shared (region-less) packages: e.g. carbonfluxes/ at project root
shared_presence <- inventory |>
  filter(is.na(region), !is.na(dataset_id), raw_clean %in% c("raw", "clean")) |>
  count(dataset_id, raw_clean, name = "n_shared")

if (nrow(shared_presence)) {
  presence <- presence |>
    left_join(shared_presence, by = c("dataset_id", "raw_clean")) |>
    mutate(
      n_files = if_else(n_files == 0 & !is.na(n_shared) & n_shared > 0, n_shared, n_files),
      status = if_else(n_files > 0, "present", "missing"),
      note = if_else(!is.na(n_shared) & n_shared > 0 & status == "present",
                     "present via shared (region-less) OSF folder", NA_character_)
    ) |>
    select(-n_shared)
} else {
  presence <- presence |> mutate(note = NA_character_)
}

presence |>
  filter(status == "missing") |>
  pwalk(function(dataset_id, name, level, region, raw_clean, n_files, status, note) {
    add_issue(
      "critical",
      "inventory",
      paste0("Missing ", raw_clean, " file(s) for dataset ", dataset_id, " (", name, ")"),
      dataset_id,
      region
    )
  })

# Unexpected extras: summarize unmapped files (avoid one note per leaf-scan image)
unmapped <- inventory |>
  filter(is.na(dataset_id)) |>
  mutate(
    folder = dirname(path_norm),
    is_tabular = str_detect(name, regex("\\.(csv|xlsx?|txt)$", ignore_case = TRUE))
  )

unmapped_summary <- unmapped |>
  count(folder, is_tabular, name = "n_files") |>
  arrange(desc(n_files))

unmapped_summary |>
  pwalk(function(folder, is_tabular, n_files) {
    add_issue(
      if (is_tabular) "warning" else "note",
      "inventory",
      paste0(
        n_files, " unmapped file(s) under ", folder,
        if (is_tabular) " (tabular)" else " (mostly non-tabular / scans)"
      ),
      NA_character_,
      str_extract(folder, "\\b(CHE|CHN|NOR|ZAF)\\b")
    )
  })

# Naming: clean files should look like RangeX_clean_*_REGION.*
clean_files <- inventory |>
  filter(raw_clean == "clean", !is.na(region))

clean_files |>
  filter(!str_detect(name, regex("^RangeX_.*clean.*", ignore_case = TRUE)) &
           !str_detect(name, regex("clean", ignore_case = TRUE))) |>
  pwalk(function(...) {
    args <- list(...)
    add_issue(
      "warning",
      "naming",
      paste0("Clean file name does not contain 'clean' pattern: ", args$name),
      args$dataset_id,
      args$region
    )
  })

# Roman numerals: paper IDs i-xv; check if clean files have roman prefix or folder cue
# Only Survival currently uses i_ prefix; report absence as warning for clean files
clean_data_files <- clean_files |>
  filter(!is.na(dataset_id), dataset_id != "0", str_detect(name, regex("\\.(csv|txt|xlsx?)$", ignore_case = TRUE)))

clean_data_files |>
  filter(is.na(roman_in_name) | roman_in_name == "") |>
  pwalk(function(...) {
    args <- list(...)
    add_issue(
      "warning",
      "naming",
      paste0(
        "Clean file missing roman-numeral prefix (expected '", args$dataset_id,
        "_...'): ", args$name
      ),
      args$dataset_id,
      args$region
    )
  })

# If roman present, check match
clean_data_files |>
  filter(!is.na(roman_in_name), nzchar(roman_in_name), !is.na(dataset_id)) |>
  filter(roman_in_name != dataset_id) |>
  pwalk(function(...) {
    args <- list(...)
    add_issue(
      "critical",
      "naming",
      paste0(
        "Roman prefix '", args$roman_in_name, "' does not match mapped dataset '",
        args$dataset_id, "' for file ", args$name
      ),
      args$dataset_id,
      args$region
    )
  })

# REGION suffix in clean filenames
clean_data_files |>
  filter(!is.na(region), !str_detect(name, paste0(region, "\\."))) |>
  pwalk(function(...) {
    args <- list(...)
    add_issue(
      "warning",
      "naming",
      paste0("Clean filename may lack region suffix '", args$region, "': ", args$name),
      args$dataset_id,
      args$region
    )
  })

################################################################################
### 4. CLEANING CODE MATRIX ####################################################
################################################################################

scripts <- tibble(path = list.files("code", pattern = "\\.[Rr]$", recursive = TRUE, full.names = TRUE)) |>
  mutate(
    basename = basename(path),
    is_download = str_detect(basename, "^download_"),
    is_check = str_detect(basename, "^check_|^audit_"),
    is_cleaning = !is_download & !is_check & !str_detect(basename, "convert_coordinates")
  )

# Heuristic mapping of cleaning scripts to datasets
cleaning_map <- tribble(
  ~path, ~dataset_id, ~region, ~status, ~notes,
  # CHE
  "code/CHE/metadata/RangeX_DataCleaning_ExtractPlantID.R", "0", "CHE", "partial", "Plant ID extraction helper",
  "code/CHE/focal_level/RangeX_DataCleaning_Survival.R", "i", "CHE", "available", "CHE survival cleaning",
  "code/CHE/focal_level/RangeX_DataCleaning_InitialSize.R", "ii", "CHE", "available", "CHE initial size cleaning",
  "code/CHE/focal_level/RangeX_DataCleaning_YearlyDemographics.R", "iii", "CHE", "available", "CHE yearly demographics cleaning",
  "code/CHE/focal_level/RangeX_DataCleaning_LeafTraits.R", "iv", "CHE", "available", "CHE leaf traits cleaning",
  "code/CHE/focal_level/RangeX_DataCleaning_RootTraits.R", "v", "CHE", "available", "CHE root traits cleaning",
  "code/CHE/focal_level/RangeX_DataCleaning_FocalBiomass.R", "vi", "CHE", "available", "CHE focal biomass cleaning",
  "code/CHE/plot_level/RangeX_DataCleaning_VegSurveyGeneral.R", "vii", "CHE", "available", "CHE veg survey cleaning",
  "code/CHE/focal_level/RangeX_DataCleaning_RateGermination.R", "viii", "CHE", "available", "CHE germination cleaning",
  "code/CHE/focal_level/RangeX_DataCleaning_SeedlingBiomass.R", "ix", "CHE", "available", "CHE seedling biomass cleaning",
  "code/CHE/focal_level/RangeX_DataCleaning_Phenology.R", "x", "CHE", "available", "CHE phenology cleaning",
  "code/CHE/focal_level/RangeX_DataCleaning_SeedTraits.R", "xi", "CHE", "available", "CHE seed traits cleaning",
  "code/CHE/plot_level/RangeX_DataCleaning_MicroclimData.R", "xiv", "CHE", "available", "CHE microclimate (also covers HOBO aspects)",
  # NOR
  "code/NOR/Cleaning_demography_NOR.R", "iii", "NOR", "partial", "Demography cleaning for NOR",
  # ZAF
  "code/RangeX_DataCleaning_MetadataZAF.R", "0", "ZAF", "available", "Builds ZAF metadata clean file",
  "code/ZAF/RangeX_DataCleaning_MetadataZAF.R", "0", "ZAF", "available", "Alternate/updated ZAF metadata cleaning",
  "code/ZAF/RangeX_DataCleaning_YearlySizeZAF.R", "iii", "ZAF", "partial", "Yearly size cleaning; may need local paths",
  "code/ZAF/clean_community.R", "vii", "ZAF", "partial", "Community cleaning"
)

# Prefer one row per dataset×region (keep first / best status)
cleaning_map_unique <- cleaning_map |>
  mutate(status_rank = case_when(status == "available" ~ 1L, status == "partial" ~ 2L, TRUE ~ 3L)) |>
  arrange(dataset_id, region, status_rank) |>
  group_by(dataset_id, region) |>
  slice(1) |>
  ungroup() |>
  select(-status_rank)

# Mark missing cleaning code for expected cells (clean side)
cleaning_needed <- expected_cells |>
  filter(raw_clean == "clean") |>
  select(dataset_id, region, name = name) |>
  left_join(
    cleaning_map_unique |> select(dataset_id, region, code_status = status, code_path = path, notes),
    by = c("dataset_id", "region")
  ) |>
  mutate(
    code_status = replace_na(code_status, "missing"),
    code_path = replace_na(code_path, NA_character_),
    notes = replace_na(notes, "No region-specific cleaning script found in repo")
  )

cleaning_needed |>
  filter(code_status == "missing") |>
  pwalk(function(...) {
    args <- list(...)
    add_issue(
      "warning",
      "cleaning_code",
      paste0("No cleaning script found in repo for dataset ", args$dataset_id, " / ", args$region),
      args$dataset_id,
      args$region
    )
  })

# Reproducibility: report-only assessment (do not execute heavy scripts that may write)
repro <- cleaning_map_unique |>
  mutate(
    reproducibility = case_when(
      status == "available" ~ "not_verified_this_run",
      status == "partial" ~ "not_verifiable",
      TRUE ~ "missing"
    ),
    repro_detail = case_when(
      status == "available" ~ "Script present; execution skipped in audit (report-only phase)",
      status == "partial" ~ "Script present but likely incomplete / path-hardcoded; not executed",
      TRUE ~ "No script"
    )
  )

write_csv(
  cleaning_needed |>
    left_join(repro |> select(dataset_id, region, reproducibility, repro_detail), by = c("dataset_id", "region")),
  file.path(REPORT_DIR, "cleaning_code_matrix.csv")
)

################################################################################
### 5–7. LOCAL CLEAN DATA: MERGEABILITY + CLASSES ##############################
################################################################################

source("code/audit_mergeability.R")

write_csv(issues, file.path(REPORT_DIR, "issues.csv"))
write_csv(presence, file.path(REPORT_DIR, "presence_matrix.csv"))

################################################################################
### 8. MARKDOWN REPORT #########################################################
################################################################################

cm <- read_csv(file.path(REPORT_DIR, "cleaning_code_matrix.csv"), show_col_types = FALSE)

all_regions <- c("CHE", "CHN", "NOR", "ZAF")

# --- Cross-country DATA availability table ---
data_table <- map_dfr(expected$dataset_id, function(ds) {
  meta <- expected |> filter(dataset_id == ds)
  regs <- str_split(meta$regions_expected[[1]], ",")[[1]]
  row <- tibble(dataset_id = ds, name = meta$name[[1]])
  for (reg in all_regions) {
    if (!reg %in% regs) {
      row[[reg]] <- "NA"
    } else {
      st_clean <- presence |>
        filter(dataset_id == ds, region == reg, raw_clean == "clean") |>
        pull(status)
      st_raw <- presence |>
        filter(dataset_id == ds, region == reg, raw_clean == "raw") |>
        pull(status)
      st_clean <- if (length(st_clean)) st_clean[[1]] else "missing"
      st_raw <- if (length(st_raw)) st_raw[[1]] else "missing"
      row[[reg]] <- paste0(
        if_else(st_clean == "present", "clean", "—"),
        " / ",
        if_else(st_raw == "present", "raw", "—")
      )
    }
  }
  row
})

write_csv(data_table, file.path(REPORT_DIR, "data_availability_by_region.csv"))

# --- Cross-country CODE availability table ---
code_table <- map_dfr(expected$dataset_id, function(ds) {
  meta <- expected |> filter(dataset_id == ds)
  regs <- str_split(meta$regions_expected[[1]], ",")[[1]]
  row <- tibble(dataset_id = ds, name = meta$name[[1]])
  for (reg in all_regions) {
    if (!reg %in% regs) {
      row[[reg]] <- "NA"
    } else {
      st <- cm |> filter(dataset_id == ds, region == reg) |> pull(code_status)
      row[[reg]] <- if (length(st)) st[[1]] else "missing"
    }
  }
  row
})

write_csv(code_table, file.path(REPORT_DIR, "code_availability_by_region.csv"))

# --- Naming analysis (all regions, clean tabular files) ---
# Preferred dataset name tokens (canonical) + accepted aliases for matching
dataset_name_tokens <- tribble(
  ~dataset_id, ~preferred_token, ~aliases,
  "0", "Metadata", "Metadata|MetadataFocal|MetadataPlot|FocalMetadata|PlotMetadata|metadata_focal|metadata_plot",
  "i", "Survival", "Survival",
  "ii", "InitialSize", "InitialSize|Initial.?Size",
  "iii", "YearlyDemographics", "YearlyDemographics|YearlySize|Demographics",
  "iv", "LeafTraits", "LeafTraits|Leaftraits|Leaf.?Traits",
  "v", "RootTraits", "RootTraits|Root.?Traits",
  "vi", "FocalBiomass", "FocalBiomass|BiomassDryweight|Aboveground.?Biomass",
  "vii", "VegSurvey", "VegSurvey|VegSurveyGeneral|VegSurveyNOR|community|Community",
  "viii", "RateGermination", "RateGermination|Germination",
  "ix", "SeedlingBiomass", "SeedlingBiomass|BiomassSeedling",
  "x", "Phenology", "Phenology",
  "xi", "SeedTraits", "SeedTraits|SeedNumber|SeedWeight|seeds",
  "xii", "ClimateStation", "climate_station|ClimateStation|EnvClimateStation|Climate.?station",
  "xiii", "EnvHOBO", "EnvHOBO|HOBO",
  "xiv", "EnvTMS", "EnvTMS4|EnvTMS|TMS4|TMS|Tompst|TOMST",
  "xv", "carbonfluxes", "carbonfluxes|carbon.?flux|soil_measurements"
)

naming_files <- inventory |>
  filter(
    raw_clean == "clean",
    str_detect(name, regex("\\.(csv|xlsx?|txt)$", ignore_case = TRUE)),
    !is.na(dataset_id)
  ) |>
  left_join(dataset_name_tokens, by = "dataset_id") |>
  mutate(
    starts_rangex = str_detect(name, "^((i|ii|iii|iv|v|vi|vii|viii|ix|x|xi|xii|xiii|xiv|xv)_)?RangeX_"),
    has_clean_token = str_detect(name, regex("clean", ignore_case = TRUE)),
    has_region_token = if_else(
      is.na(region),
      FALSE,
      map2_lgl(name, region, \(nm, reg) str_detect(nm, fixed(reg)))
    ),
    has_roman_prefix = !is.na(roman_in_name) & nzchar(roman_in_name),
    # Years: 20xx, optionally ranges 2021_2023, 2021-2023, 21_22_23
    has_year = str_detect(name, "20[0-9]{2}") | str_detect(name, "(^|[_-])[0-9]{2}([_-][0-9]{2}){1,}"),
    has_dataset_token = map2_lgl(name, aliases, \(nm, al) {
      if (is.na(al)) return(FALSE)
      str_detect(nm, regex(al, ignore_case = TRUE))
    }),
    # Extract which alias matched (for consistency reporting)
    matched_token = map2_chr(name, aliases, \(nm, al) {
      if (is.na(al)) return(NA_character_)
      parts <- str_split(al, "\\|")[[1]]
      hit <- parts[map_lgl(parts, \(p) str_detect(nm, regex(p, ignore_case = TRUE)))]
      if (!length(hit)) return(NA_character_)
      # return the substring as it appears in the filename when possible
      hit[[1]]
    }),
    matches_preferred =
      starts_rangex & has_clean_token & has_dataset_token & has_year &
      (is.na(region) | has_region_token)
  )

naming_summary <- naming_files |>
  summarise(
    n = n(),
    starts_rangex = sum(starts_rangex),
    has_clean_token = sum(has_clean_token),
    has_region_token = sum(has_region_token, na.rm = TRUE),
    has_roman_prefix = sum(has_roman_prefix),
    has_year = sum(has_year),
    has_dataset_token = sum(has_dataset_token),
    matches_preferred = sum(matches_preferred)
  )

# Per-dataset: which tokens are used across regions?
token_by_dataset <- naming_files |>
  filter(!is.na(region)) |>
  group_by(dataset_id, preferred_token) |>
  summarise(
    n_files = n(),
    n_with_token = sum(has_dataset_token),
    n_with_year = sum(has_year),
    tokens_used = paste(sort(unique(na.omit(matched_token))), collapse = ", "),
    filenames = paste(sort(unique(name)), collapse = " | "),
    .groups = "drop"
  ) |>
  left_join(expected |> select(dataset_id, name), by = "dataset_id")

# Inconsistent dataset naming: different matched alias strings, or missing preferred feel
token_inconsistent <- naming_files |>
  filter(!is.na(region), has_dataset_token) |>
  mutate(token_norm = str_to_lower(str_replace_all(matched_token, "[^A-Za-z]", ""))) |>
  group_by(dataset_id, preferred_token) |>
  summarise(
    n_variants = n_distinct(token_norm),
    variants = paste(sort(unique(matched_token)), collapse = " / "),
    .groups = "drop"
  ) |>
  filter(n_variants > 1)

naming_fail_rangex <- naming_files |> filter(!starts_rangex) |> select(region, name, path_norm)
naming_fail_clean <- naming_files |> filter(!has_clean_token) |> select(region, name)
naming_fail_region <- naming_files |> filter(!is.na(region), !has_region_token) |> select(region, name)
naming_fail_year <- naming_files |> filter(!has_year) |> select(dataset_id, region, name, preferred_token)
naming_fail_dataset <- naming_files |> filter(!has_dataset_token) |> select(dataset_id, region, name, preferred_token)

write_csv(token_by_dataset, file.path(REPORT_DIR, "naming_dataset_tokens.csv"))

fmt_data_row <- function(r) {
  paste0(
    "| ", r$dataset_id, " | ", r$name, " | ",
    r$CHE, " | ", r$CHN, " | ", r$NOR, " | ", r$ZAF, " |"
  )
}

md <- c(
  "---",
  "title: \"OSF Data Consistency Audit — Phase 1\"",
  "date: last-modified",
  "format:",
  "  html:",
  "    embed-resources: true",
  "    toc: true",
  "    toc-depth: 3",
  "    number-sections: false",
  "    theme: cosmo",
  "    code-fold: false",
  "execute:",
  "  echo: false",
  "---",
  "",
  paste0("Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
  "",
  "**Mode: report only.** No OSF files, clean datasets, or cleaning scripts were modified.",
  "",
  "OSF project: [bg2mu](https://osf.io/bg2mu/overview)",
  "",
  "Cells show **clean / raw** file presence. `NA` = dataset not expected for that region (Table 1).",
  "`—` = expected but missing on OSF.",
  "",
  "## Data availability (all regions)",
  "",
  "| ID | Dataset | CHE | CHN | NOR | ZAF |",
  "|----|---------|-----|-----|-----|-----|",
  map_chr(seq_len(nrow(data_table)), \(i) fmt_data_row(data_table[i, ])),
  "",
  paste0("CSV: `reports/data_availability_by_region.csv`"),
  "",
  "## Cleaning code availability (all regions)",
  "",
  "Status: `available` / `partial` / `missing` / `NA` (dataset not in that region).",
  "Scripts were not executed in this phase — this is presence in the git repo only.",
  "",
  "| ID | Dataset | CHE | CHN | NOR | ZAF |",
  "|----|---------|-----|-----|-----|-----|",
  map_chr(seq_len(nrow(code_table)), \(i) fmt_data_row(code_table[i, ])),
  "",
  paste0("CSV: `reports/code_availability_by_region.csv`"),
  "",
  "## Naming (all regions)",
  "",
  "Preferred clean pattern:",
  "",
  "```",
  "[roman]_RangeX_clean_<DatasetName>_<years>_<REGION>.csv",
  "```",
  "",
  "Example: `i_RangeX_clean_Survival_2021_2023_CHE.csv`",
  "",
  "### Preferred dataset name tokens",
  "",
  "| ID | Preferred token |",
  "|----|-----------------|",
  paste0("| ", dataset_name_tokens$dataset_id, " | `", dataset_name_tokens$preferred_token, "` |"),
  "",
  "### Checks across clean tabular files on OSF",
  "",
  paste0("- Files checked: **", naming_summary$n, "**"),
  paste0("- Starts with `RangeX_` (optional roman prefix allowed): **", naming_summary$starts_rangex, "** / ", naming_summary$n),
  paste0("- Contains `clean` in the filename: **", naming_summary$has_clean_token, "** / ", naming_summary$n),
  paste0("- Contains region code (CHE/CHN/NOR/ZAF) in the filename: **", naming_summary$has_region_token, "** / ", naming_summary$n),
  paste0("- Contains year(s) (`20xx` or abbreviated year runs): **", naming_summary$has_year, "** / ", naming_summary$n),
  paste0("- Contains expected dataset name token: **", naming_summary$has_dataset_token, "** / ", naming_summary$n),
  paste0("- Has roman-numeral prefix (`i_`, `ii_`, …): **", naming_summary$has_roman_prefix, "** / ", naming_summary$n),
  paste0("- Matches preferred pattern overall: **", naming_summary$matches_preferred, "** / ", naming_summary$n),
  "",
  "### Dataset name tokens used (by dataset)",
  "",
  "| ID | Preferred | Files with token | Files with year | Token variants found |",
  "|----|-----------|-----------------:|----------------:|----------------------|",
  paste0(
    "| ", token_by_dataset$dataset_id, " | `", token_by_dataset$preferred_token, "` | ",
    token_by_dataset$n_with_token, "/", token_by_dataset$n_files, " | ",
    token_by_dataset$n_with_year, "/", token_by_dataset$n_files, " | ",
    if_else(
      nzchar(token_by_dataset$tokens_used),
      str_replace_all(token_by_dataset$tokens_used, "\\|", "/"),
      "—"
    ), " |"
  ),
  "",
  "### Findings",
  "",
  "- **Roman prefixes are almost never used** (only Survival for CHE currently uses `i_`).",
  "- **Most clean files start with `RangeX_` and include `clean`.**",
  "- **Years:** most focal datasets include `20xx` year(s). Metadata often has **no year** (may be intentional). NOR veg survey uses abbreviated years (`21_22_23`). ZAF Tompst dumps use year-only names (`d_2022.xlsx`).",
  "- **Dataset name consistency:** core names like `Survival`, `YearlyDemographics`, `InitialSize` are shared. Inconsistencies include `LeafTraits` vs `Leaftraits`, `SeedTraits` vs `seeds`, `VegSurveyGeneral` vs `community`, `EnvTMS4` vs `EnvTMS`, and climate files mixing `climate_station` and `EnvClimateStation`.",
  ""
)

if (nrow(token_inconsistent)) {
  md <- c(
    md,
    "#### Inconsistent dataset name tokens across files",
    "",
    paste0(
      "- `", token_inconsistent$dataset_id, "` (preferred `", token_inconsistent$preferred_token,
      "`): ", token_inconsistent$variants
    ),
    ""
  )
}

if (nrow(naming_fail_dataset)) {
  md <- c(
    md,
    "#### Missing preferred/alias dataset name token",
    "",
    paste0(
      "- `", replace_na(naming_fail_dataset$region, "?"), "` / `",
      naming_fail_dataset$dataset_id, "` (expected ~`", naming_fail_dataset$preferred_token,
      "`): `", naming_fail_dataset$name, "`"
    ),
    ""
  )
}

if (nrow(naming_fail_year)) {
  md <- c(
    md,
    "#### Missing year(s) in filename",
    "",
    paste0(
      "- `", replace_na(naming_fail_year$region, "?"), "` / `",
      naming_fail_year$dataset_id, "`: `", naming_fail_year$name, "`"
    ),
    ""
  )
}

if (nrow(naming_fail_rangex)) {
  md <- c(
    md,
    "#### Does not start with RangeX_ (after optional roman prefix)",
    "",
    paste0("- `", replace_na(naming_fail_rangex$region, "?"), "`: `", naming_fail_rangex$name, "`"),
    ""
  )
}

if (nrow(naming_fail_clean)) {
  md <- c(
    md,
    "#### Missing `clean` in filename",
    "",
    paste0("- `", replace_na(naming_fail_clean$region, "?"), "`: `", naming_fail_clean$name, "`"),
    ""
  )
}

if (nrow(naming_fail_region)) {
  md <- c(
    md,
    "#### Missing region code in filename",
    "",
    paste0("- `", naming_fail_region$region, "`: `", naming_fail_region$name, "`"),
    ""
  )
}

# --- Mergeability report (per dataset) ---
ms <- mergeability_dataset_summary
mf <- mergeability_file_checks

dash <- function(x) {
  if_else(is.na(x) | !nzchar(as.character(x)), "—", as.character(x))
}

md <- c(
  md,
  "## Mergeability and ID links (local clean data)",
  "",
  "Expected keys by level:",
  "",
  "- **Site** (climate station): `region`, `site`, `date`/`date_time`",
  "- **Plot community**: `region`, `site`, `block_id`, `plot_id`, `treat_warming`, `treat_competition`, `added_focals`, `unique_plot_id`, `date`",
  "- **Plot sensors** (HOBO, TMS, carbon fluxes): `unique_plot_id`, `date`/`date_time`",
  "- **Focal measurements**: `unique_plant_id`, `species`, `date` (design columns come from focal metadata via the plant ID)",
  "- **Focal metadata**: originals (`block_id_original`, `plot_id_original`, `position_id_original`) + harmonised (`block_id`, `position_id`, treatments, `unique_plot_id`, `unique_plant_id`, `species`, `functional_group`, `ind_number`, `date_planting`)",
  "- **Plot metadata**: originals + harmonised block/plot, treatments, `unique_plot_id`",
  "",
  "Per-file columns: **Missing variables** = expected keys absent in that file; **Name differences** = column set differs from other regions for the same dataset; **Value / content issues** = ID values that do not link to metadata, or categorical spellings outside the shared vocabulary (`site` hi/lo, `treat_warming` ambi/warm, `treat_competition` bare/vege, `added_focals` nf/wf).",
  ""
)

for (i in seq_len(nrow(ms))) {
  row <- ms[i, ]
  files_i <- mf |> filter(dataset_id == row$dataset_id)

  md <- c(
    md,
    paste0("#### `", row$dataset_id, "` — ", row$name, " (", row$level, ")"),
    ""
  )

  if (!nrow(files_i)) {
    md <- c(md, paste0("- No local clean file to check (", row$summary, ")."), "")
    next
  }

  md <- c(
    md,
    paste0(
      "- Overall: **", row$status, "** — ", row$n_local_files, " file(s) in ",
      replace_na(row$regions_with_files, "?")
    ),
    "",
    "| Region | File | Status | Missing variables | Name differences | Value / content issues |",
    "|--------|------|--------|-------------------|------------------|------------------------|",
    paste0(
      "| ", replace_na(files_i$region, "?"),
      " | `", files_i$name, "`",
      " | ", files_i$status,
      " | ", dash(files_i$missing_variables),
      " | ", dash(files_i$name_issues),
      " | ", dash(files_i$content_issues),
      " |"
    ),
    ""
  )

  # Dataset-level key class mismatches (non-metadata)
  dkm <- mergeability_dataset_key_class_mismatches |> filter(dataset_id == row$dataset_id)
  if (nrow(dkm)) {
    md <- c(
      md,
      "Class mismatches for key columns across regions:",
      "",
      "| Column | Class by region |",
      "|--------|-----------------|",
      paste0("| `", dkm$key, "` | ", dkm$by_region, " |"),
      ""
    )
  }
}

# Metadata consistency — mismatches only
md <- c(
  md,
  "### Metadata consistency (mismatches only)",
  "",
  "All metadata columns were compared across regions. Only differences are listed.",
  ""
)

mcm <- mergeability_metadata_class_mismatches
if (nrow(mcm)) {
  md <- c(
    md,
    "#### Class mismatches",
    "",
    "| Role | Column | Class by region |",
    "|------|--------|-----------------|",
    paste0(
      "| ", mcm$role, " | `", mcm$column, "` | ", mcm$by_region, " |"
    ),
    ""
  )
} else {
  md <- c(md, "#### Class mismatches", "", "None.", "")
}

if (isTRUE(mergeability_block_mismatch)) {
  md <- c(
    md,
    "#### Harmonised `block_id` coding",
    "",
    "Regions do not use the same style:",
    "",
    paste0("- ", mergeability_block_style$region, ": ", mergeability_block_style$style,
           " (`", str_replace_all(mergeability_block_style$levels, " \\| ", ", "), "`)"),
    ""
  )
}

mvm <- mergeability_metadata_value_mismatches
if (nrow(mvm)) {
  md <- c(
    md,
    "#### Shared categorical value mismatches",
    "",
    "Expected: `site` hi/lo; `treat_warming` ambi/warm; `treat_competition` bare/vege; `added_focals` nf/wf.",
    "",
    paste0(
      "- `", mvm$key, "` in ", mvm$region, " (", mvm$role, "): unexpected `",
      mvm$unexpected, "` (found: ", mvm$levels, ")"
    ),
    ""
  )
}

# functional_group presence across focal metadata
fg <- mergeability_fg_by_region
if (nrow(fg) && (any(!fg$present) || n_distinct(na.omit(fg$levels)) > 1)) {
  md <- c(
    md,
    "#### `functional_group` (focal metadata)",
    "",
    paste0(
      "- ", fg$region, ": ",
      if_else(
        fg$present,
        paste0("`", str_replace_all(replace_na(fg$levels, ""), " \\| ", ", "), "`"),
        "**missing**"
      )
    ),
    ""
  )
}

md <- c(
  md,
  "## Deferred",
  "",
  "- Paper narrative claims vs data (Phase 2 continued)",
  "",
  "## Supporting files",
  "",
  "- `reports/osf_consistency_phase1.html` (self-contained, shareable)",
  "- `reports/expected_datasets_table1.csv`",
  "- `reports/osf_inventory.csv`",
  "- `reports/presence_matrix.csv`",
  "- `reports/data_availability_by_region.csv`",
  "- `reports/code_availability_by_region.csv`",
  "- `reports/cleaning_code_matrix.csv`",
  "- `reports/naming_dataset_tokens.csv`",
  "- `reports/mergeability_by_dataset.csv`",
  "- `reports/mergeability_by_file.csv`",
  "- `reports/metadata_class_mismatches.csv`",
  "- `reports/metadata_value_mismatches.csv`",
  "- `reports/metadata_block_id_styles.csv`",
  "- `reports/schema_types.csv`",
  "- `reports/issues.csv`",
  ""
)

writeLines(md, file.path(REPORT_DIR, "osf_consistency_phase1.md"))
message("Wrote reports/osf_consistency_phase1.md")

# Self-contained HTML for sharing (single file; CSS/JS embedded)
html_out <- file.path(REPORT_DIR, "osf_consistency_phase1.html")
quarto_bin <- Sys.which("quarto")
if (nzchar(quarto_bin)) {
  message("Rendering self-contained HTML via Quarto...")
  # Render in a temp copy under reports/ to avoid nested output-dir quirks,
  # then keep only the single HTML next to the .md.
  tmp_dir <- tempfile("osf_audit_qmd_")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  md_src <- normalizePath(file.path(REPORT_DIR, "osf_consistency_phase1.md"))
  file.copy(md_src, file.path(tmp_dir, "osf_consistency_phase1.md"))
  render_status <- system2(
    quarto_bin,
    args = c(
      "render", file.path(tmp_dir, "osf_consistency_phase1.md"),
      "--to", "html"
    ),
    stdout = TRUE,
    stderr = TRUE
  )
  produced <- file.path(tmp_dir, "osf_consistency_phase1.html")
  if (file.exists(produced)) {
    file.copy(produced, html_out, overwrite = TRUE)
    message("Wrote ", html_out, " (self-contained / shareable)")
  } else {
    warning(
      "Quarto render did not produce HTML. Output:\n",
      paste(render_status, collapse = "\n")
    )
  }
} else {
  warning("quarto not found on PATH; skipped self-contained HTML render.")
}

message("Phase 1 audit complete.")
