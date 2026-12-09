# Phase 3: paper Table 1 / Data Records vs clean local data
# Report only — does not modify data.

suppressPackageStartupMessages({
  library(tidyverse)
  library(janitor)
  library(lubridate)
})

root <- getwd()
data_dir <- file.path(root, "data")
out_dir <- file.path(root, "reports")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# For very large climate files, read a sample for years + count lines for n
count_csv_rows <- function(path) {
  # subtract header
  as.integer(system2("wc", c("-l", path), stdout = TRUE) |>
               str_extract("[0-9]+") |> as.integer() - 1L)
}

safe_read <- function(path, sample_n = NULL) {
  tryCatch({
    if (!is.null(sample_n)) {
      read_csv(path, show_col_types = FALSE, guess_max = 5000, n_max = sample_n) |>
        clean_names()
    } else {
      read_csv(path, show_col_types = FALSE, guess_max = 10000) |> clean_names()
    }
  }, error = function(e) {
    warning(path, ": ", conditionMessage(e))
    NULL
  })
}

years_from_filename <- function(path) {
  bn <- basename(path)
  from_name <- as.integer(unlist(str_extract_all(bn, "20[0-9]{2}")))
  abbr <- unlist(str_extract_all(bn, "(?<![0-9])[0-9]{2}(?![0-9])"))
  abbr <- as.integer(abbr)
  abbr <- abbr[!is.na(abbr) & abbr >= 20 & abbr <= 30]
  if (length(abbr)) from_name <- c(from_name, 2000L + abbr)
  sort(unique(from_name[!is.na(from_name)]))
}

# Prefer date/year columns; fall back to filename years
extract_years <- function(df, path) {
  if (!is.null(df)) {
    ycols <- names(df)[names(df) %in% c("year", "year_collected", "census_year")]
    if (length(ycols)) {
      y <- suppressWarnings(as.integer(df[[ycols[1]]]))
      yrs <- sort(unique(y[!is.na(y) & y > 2000 & y < 2100]))
      if (length(yrs)) return(list(years = yrs, source = ycols[1]))
    }
    dcols <- names(df)[grepl("date|time|datetime", names(df), ignore.case = TRUE)]
    for (dc in dcols) {
      x <- df[[dc]]
      if (inherits(x, "Date") || inherits(x, "POSIXt")) {
        y <- year(x)
      } else {
        parsed <- suppressWarnings(parse_date_time(as.character(x),
          orders = c("Ymd", "Ymd HMS", "dmY", "mdY", "Y", "ymd", "dmy", "mdy"),
          quiet = TRUE))
        y <- year(parsed)
      }
      y <- y[!is.na(y) & y > 2000 & y < 2100]
      if (length(y)) {
        return(list(years = sort(unique(y)), source = dc))
      }
    }
  }
  from_name <- if (!is.null(path) && nzchar(path)) years_from_filename(path) else integer()
  list(years = from_name, source = if (length(from_name)) "filename" else "none")
}

n_distinct_safe <- function(df, col) {
  if (is.null(df) || !col %in% names(df)) return(NA_integer_)
  n_distinct(df[[col]], na.rm = TRUE)
}

# ---- Catalogue of local clean files vs Table 1 claims ----
# Paper Table 1 (from docx extract). Temporal ranges / n from paper.
# Notes column used in report for paper wording issues.

files <- tribble(
  ~id, ~dataset, ~region, ~path, ~paper_n, ~paper_years, ~paper_treat,
  # i Survival
  "i", "Survival", "CHE", "survival/CHE/RangeX_clean_Survival_2021_2023_CHE.csv", 9144L, "2021-2023", "wf",
  "i", "Survival", "CHN", "survival/CHN/RangeX_clean_Survival_2021_2022_2023_CHN.csv", 1638L, "2021-2023", "wf",
  "i", "Survival", "NOR", "survival/NOR/RangeX_clean_Survival_2021_2022_2023_NOR.csv", 5400L, "2021-2023", "wf",
  "i", "Survival", "ZAF", "survival/ZAF/RangeX_clean_Survival_2021_2022_2023_2024_ZAF.csv", 10505L, "2021-2025", "wf",
  # ii Initial size
  "ii", "Initial planting size", "CHE", "initial_size/CHE/clean/RangeX_clean_InitialSize_2021_CHE.csv", 1873L, "2021", "wf",
  "ii", "Initial planting size", "CHN", "initial_size/CHN/clean/RangeX_clean_InitialSize_2021_CHN.csv", 546L, "2021", "wf",
  "ii", "Initial planting size", "NOR", NA_character_, NA_integer_, "NA (not measured)", NA_character_,
  "ii", "Initial planting size", "ZAF", "initial_size/ZAF/clean/RangeX_clean_InitialSize_2021_ZAF.csv", 705L, "2021-2022", "wf",
  # iii Demographics
  "iii", "Yearly/repeated demographics", "CHE", "yearly_demographics/CHE/RangeX_clean_YearlyDemographics_2021_2023_CHE.csv", 5400L, "2021-2023", "wf",
  "iii", "Yearly/repeated demographics", "CHN", "yearly_demographics/CHN/RangeX_clean_YearlyDemographics_2021_2022_2023_CHN.csv", 1638L, "2021-2023", "wf",
  "iii", "Yearly/repeated demographics", "NOR", "yearly_demographics/NOR/RangeX_clean_YearlyDemographics_2021_2022_2023_NOR.csv", 5400L, "2021-2023", "wf",
  "iii", "Yearly/repeated demographics", "ZAF", "yearly_demographics/ZAF/RangeX_clean_YearlyDemographics_2021_2022_2023_2024_ZAF.csv", 12588L, "2021-2025", "wf",
  # iv Leaf traits
  "iv", "Plant functional leaf traits", "CHE", "leaf_traits/CHE/RangeX_clean_LeafTraits_2022_2023_CHE.csv", 1292L, "2022-2023", "wf",
  "iv", "Plant functional leaf traits", "CHN", "leaf_traits/CHN/RangeX_clean_Leaftraits_2021_2022_2023_CHN.csv", 1638L, "2021-2023", "wf",
  "iv", "Plant functional leaf traits", "NOR", "leaf_traits/NOR/RangeX_clean_LeafTraits_2023_NOR.csv", 597L, "2023", "wf",
  "iv", "Plant functional leaf traits", "ZAF", NA_character_, NA_integer_, "NA / see note", NA_character_,
  # v Root traits
  "v", "Root traits", "CHE", "root_traits/CHE/RangeX_clean_RootTraits_2023_CHE.csv", 119L, "2023", "wf",
  "v", "Root traits", "CHN", NA_character_, NA_integer_, "NA", NA_character_,
  "v", "Root traits", "NOR", NA_character_, NA_integer_, "NA", NA_character_,
  "v", "Root traits", "ZAF", NA_character_, NA_integer_, "NA", NA_character_,
  # vi Biomass
  "vi", "Aboveground biomass", "CHE", "biomass/CHE/RangeX_clean_FocalBiomass_2023_CHE.csv", 1377L, "2023", "wf",
  "vi", "Aboveground biomass", "CHN", NA_character_, NA_integer_, "NA", NA_character_,
  "vi", "Aboveground biomass", "NOR", NA_character_, NA_integer_, "2024 (paper; file missing locally)", "wf",
  "vi", "Aboveground biomass", "ZAF", NA_character_, NA_integer_, "NA", NA_character_,
  # vii Community
  "vii", "Plant species community composition", "CHE", "veg_survey/CHE/clean/RangeX_clean_VegSurveyGeneral_2021_2023_CHE.csv", NA_integer_, "2021-2023", "vege",
  "vii", "Plant species community composition", "CHN", "veg_survey/CHN/clean/RangeX_clean_VegSurveyGeneral_2022_2024_CHN.csv", NA_integer_, "2022, 2024", "vege",
  "vii", "Plant species community composition", "NOR", "veg_survey/NOR/clean/RangeX_clean_VegSurveyGeneral_21_22_23_NOR.csv", NA_integer_, "2021-2023", "vege",
  "vii", "Plant species community composition", "ZAF", "veg_survey/ZAF/clean/RangeX_ZAR_clean_community_2022-2023.csv", NA_integer_, "2022-2023", "vege",
  # viii Germination
  "viii", "Germination rate", "CHE", "germination/CHE/RangeX_clean_RateGermination_2022_2023_CHE.csv", NA_integer_, "2021-2023 (paper) / 2022-2023 (filename)", "wf?",
  "viii", "Germination rate", "CHN", NA_character_, NA_integer_, "NA", NA_character_,
  "viii", "Germination rate", "NOR", NA_character_, NA_integer_, "NA", NA_character_,
  "viii", "Germination rate", "ZAF", NA_character_, NA_integer_, "NA", NA_character_,
  # ix Seedling biomass
  "ix", "Aboveground seedling biomass and traits", "CHE", "seedling_biomass/CHE/RangeX_clean_SeedlingBiomass_2023_2024_CHE.csv", 336L, "2023", "wf",
  "ix", "Aboveground seedling biomass and traits", "CHN", NA_character_, NA_integer_, "NA", NA_character_,
  "ix", "Aboveground seedling biomass and traits", "NOR", NA_character_, NA_integer_, "NA", NA_character_,
  "ix", "Aboveground seedling biomass and traits", "ZAF", NA_character_, NA_integer_, "NA", NA_character_,
  # x Phenology
  "x", "Phenology", "CHE", "phenology/CHE/clean/RangeX_clean_Phenology_2022_CHE.csv", 146400L, "2022", "wf",
  "x", "Phenology", "NOR", "phenology/NOR/clean/RangeX_clean_Phenology_2023_NOR.csv", 84000L, "2023", "wf",
  "x", "Phenology", "CHN", NA_character_, NA_integer_, "NA", NA_character_,
  "x", "Phenology", "ZAF", NA_character_, NA_integer_, "NA", NA_character_,
  # xi Seeds
  "xi", "Seeds number and mass", "CHE", "seeds/CHE/clean/RangeX_clean_SeedTraits_2022_CHE.csv", 480L, "2022", "wf",
  "xi", "Seeds number and mass", "NOR", "seeds/NOR/clean/RangeX_clean_seeds_2023_NOR.csv", 336L, "2023", "wf",
  "xi", "Seeds number and mass", "CHN", NA_character_, NA_integer_, "NA", NA_character_,
  "xi", "Seeds number and mass", "ZAF", NA_character_, NA_integer_, "NA", NA_character_,
  # xii Climate station
  "xii", "Climate (climate station)", "CHE", NA_character_, NA_integer_, "2021-2023 (paper; missing locally)", "site",
  "xii", "Climate (climate station)", "NOR", NA_character_, NA_integer_, "2021-2023 (paper; missing locally)", "site",
  "xii", "Climate (climate station)", "CHN", NA_character_, NA_integer_, "NA", NA_character_,
  "xii", "Climate (climate station)", "ZAF", NA_character_, NA_integer_, "NA", NA_character_,
  # xiii HOBO
  "xiii", "Soil temperature (HOBO)", "CHE", "climate/CHE/RangeX_clean_EnvHOBO_2021_2023_CHE.csv", 1312833L, "2021-2023", "all",
  "xiii", "Soil temperature (HOBO)", "CHN", NA_character_, NA_integer_, "NA", NA_character_,
  "xiii", "Soil temperature (HOBO)", "NOR", NA_character_, NA_integer_, "NA", NA_character_,
  "xiii", "Soil temperature (HOBO)", "ZAF", NA_character_, NA_integer_, "NA", NA_character_,
  # xiv TMS
  "xiv", "Microclimate (TMS4)", "CHE", "climate/CHE/RangeX_clean_EnvTMS4_2021_2023_CHE.csv", 1497188L, "2021-2023", "all",
  "xiv", "Microclimate (TMS4)", "CHN", "climate/CHN/RangeX_clean_EnvTMS_2023_CHN.csv", 268796L, "2023-2024", "h:w/wf; l:wf",
  "xiv", "Microclimate (TMS4)", "NOR", "climate/NOR/RangeX_clean_EnvTMS4_2021-24_NOR.csv", 1624454L, "2021-2023", "all",
  "xiv", "Microclimate (TMS4)", "ZAF", NA_character_, 524211L, "2022-2024", "all",
  # xv fluxes — no local clean files found in inventory
  "xv", "Ecosystem CO2 fluxes", "CHE", NA_character_, NA_integer_, "2023", NA_character_,
  "xv", "Ecosystem CO2 fluxes", "NOR", NA_character_, NA_integer_, "2023", NA_character_,
  "xv", "Ecosystem CO2 fluxes", "ZAF", NA_character_, NA_integer_, "2023-2024", NA_character_,
  "xv", "Ecosystem CO2 fluxes", "CHN", NA_character_, NA_integer_, "NA", NA_character_
)

# ZAF TMS may live under climate/ZAF
zaf_tms <- list.files(file.path(data_dir, "climate/ZAF"), recursive = TRUE, full.names = TRUE, pattern = "\\.csv$")
if (length(zaf_tms)) {
  files <- files |>
    mutate(path = if_else(id == "xiv" & region == "ZAF" & is.na(path),
                          str_remove(zaf_tms[1], paste0("^", data_dir, "/")),
                          path))
}

# NOR subplot veg survey (mentioned in Data Records)
nor_subplot <- "veg_survey/NOR/clean/RangeX_clean_VegSurveyNOR_21_22_23_NOR.csv"

format_years <- function(yrs) {
  if (!length(yrs)) return("—")
  paste(yrs, collapse = ", ")
}

year_overlap_status <- function(paper_years, data_years) {
  if (!length(data_years)) return("no_years_in_data")
  # parse simple paper ranges like 2021-2023, 2022, 2024, "2022, 2024"
  py <- paper_years
  if (is.na(py) || grepl("^NA", py) || grepl("missing", py, ignore.case = TRUE)) {
    return("paper_NA_or_missing")
  }
  claimed <- integer()
  # ranges
  for (m in str_match_all(py, "20[0-9]{2}\\s*-\\s*20[0-9]{2}")[[1]]) {
    if (is.na(m) || !nzchar(m)) next
    parts <- as.integer(str_extract_all(m, "20[0-9]{2}")[[1]])
    if (length(parts) == 2) claimed <- c(claimed, seq(parts[1], parts[2]))
  }
  singles <- as.integer(unlist(str_extract_all(py, "20[0-9]{2}")))
  claimed <- sort(unique(c(claimed, singles)))
  if (!length(claimed)) return("could_not_parse_paper_years")
  extra <- setdiff(data_years, claimed)
  missing <- setdiff(claimed, data_years)
  if (!length(extra) && !length(missing)) return("match")
  if (length(extra) && !length(missing)) return("data_has_extra_years")
  if (!length(extra) && length(missing)) return("data_missing_years")
  "mismatch_both"
}

rows <- list()
for (i in seq_len(nrow(files))) {
  r <- files[i, ]
  abs_path <- if (!is.na(r$path)) file.path(data_dir, r$path) else NA_character_
  exists <- !is.na(abs_path) && file.exists(abs_path)
  large <- exists && r$id %in% c("xiii", "xiv")
  df <- if (exists) safe_read(abs_path, sample_n = if (large) 50000L else NULL) else NULL
  if (large) {
    n_rows <- count_csv_rows(abs_path)
  } else {
    n_rows <- if (!is.null(df)) nrow(df) else NA_integer_
  }
  yy <- extract_years(df, if (exists) abs_path else "")
  # For large climate samples, also merge years from full filename
  if (large && exists) {
    fn_yrs <- extract_years(NULL, abs_path)$years
    # Prefer column years from sample; union with filename
    yy$years <- sort(unique(c(yy$years, fn_yrs)))
    if (!length(yy$years)) yy$source <- "filename"
  }
  n_plants <- if (large) NA_integer_ else n_distinct_safe(df, "unique_plant_id")
  n_plots <- if (large) NA_integer_ else n_distinct_safe(df, "unique_plot_id")
  n_spp <- if (large) NA_integer_ else n_distinct_safe(df, "species")
  n_status <- case_when(
    is.na(r$paper_n) & is.na(n_rows) ~ "both_missing",
    is.na(r$paper_n) & !is.na(n_rows) ~ "paper_blank",
    !is.na(r$paper_n) & is.na(n_rows) ~ "data_missing",
    r$paper_n == n_rows ~ "match",
    TRUE ~ "mismatch"
  )
  y_status <- year_overlap_status(r$paper_years, yy$years)
  rows[[i]] <- tibble(
    id = r$id,
    dataset = r$dataset,
    region = r$region,
    file = if (!is.na(r$path)) basename(r$path) else "—",
    file_exists = exists,
    paper_n = r$paper_n,
    data_n = n_rows,
    n_status = n_status,
    n_diff = if_else(!is.na(r$paper_n) & !is.na(n_rows), as.integer(n_rows - r$paper_n), NA_integer_),
    paper_years = r$paper_years,
    data_years = format_years(yy$years),
    year_source = yy$source,
    year_status = y_status,
    paper_treat = r$paper_treat,
    n_plants = n_plants,
    n_plots = n_plots,
    n_species = n_spp
  )
}

audit <- bind_rows(rows)

# Extra checks: NOR subplot community
nor_sub <- safe_read(file.path(data_dir, nor_subplot))
extra_notes <- tribble(
  ~id, ~region, ~note,
  "vii-NOR-subplot", "NOR",
  sprintf("Data Records claim VegSurveyNOR n=35676, 134 spp, 2021-2023. Local file: n=%s, spp=%s, years=%s",
          if (is.null(nor_sub)) "MISSING" else nrow(nor_sub),
          if (is.null(nor_sub)) "—" else n_distinct_safe(nor_sub, "species"),
          if (is.null(nor_sub)) "—" else format_years(extract_years(nor_sub, nor_subplot)$years))
)

# Germination experiment split if columns allow
germ <- safe_read(file.path(data_dir, "germination/CHE/RangeX_clean_RateGermination_2022_2023_CHE.csv"))
if (!is.null(germ)) {
  gcols <- names(germ)
  if ("experiment" %in% gcols || "exp" %in% gcols || "experiment_id" %in% gcols) {
    ecol <- intersect(c("experiment", "exp", "experiment_id"), gcols)[1]
    extra_notes <- bind_rows(extra_notes, tibble(
      id = "viii-exp-split", region = "CHE",
      note = paste0("Germination rows by ", ecol, ": ",
                    paste(capture.output(print(count(germ, .data[[ecol]]), n = Inf)), collapse = " | "))
    ))
  } else {
    extra_notes <- bind_rows(extra_notes, tibble(
      id = "viii-exp-split", region = "CHE",
      note = sprintf("Germination total rows=%s; paper claims Exp1=5400 Exp2=2250. Columns: %s",
                     nrow(germ), paste(gcols, collapse = ", "))
    ))
  }
}

# Metadata presence
meta_files <- tribble(
  ~region, ~plot, ~focal,
  "CHE", "metadata/CHE/RangeX_clean_MetadataPlot_CHE.csv", "metadata/CHE/RangeX_clean_MetadataFocal_CHE.csv",
  "CHN", "metadata/CHN/RangeX_clean_MetadataPlot_CHN.csv", "metadata/CHN/RangeX_clean_MetadataFocal_CHN.csv",
  "NOR", "metadata/NOR/RangeX_metadata_plot_NOR.csv", "metadata/NOR/RangeX_metadata_focal_NOR.csv",
  "ZAF", "metadata/ZAF/RangeX_PlotMetadata_ZAF_clean.csv", "metadata/ZAF/RangeX_FocalMetadata_ZAF_clean.csv"
) |>
  mutate(
    plot_exists = file.exists(file.path(data_dir, plot)),
    focal_exists = file.exists(file.path(data_dir, focal)),
    plot_n = map_int(plot, ~ {
      d <- safe_read(file.path(data_dir, .x)); if (is.null(d)) NA_integer_ else nrow(d)
    }),
    focal_n = map_int(focal, ~ {
      d <- safe_read(file.path(data_dir, .x)); if (is.null(d)) NA_integer_ else nrow(d)
    })
  )

write_csv(audit, file.path(out_dir, "description_vs_data_audit.csv"))
write_csv(meta_files, file.path(out_dir, "description_vs_data_metadata.csv"))

# ---- Markdown report ----
flag_count <- audit |>
  filter(n_status %in% c("mismatch", "data_missing") |
           year_status %in% c("mismatch_both", "data_has_extra_years", "data_missing_years") |
           (!file_exists & !is.na(paper_n)) |
           (!file_exists & !grepl("^NA", paper_years) & !is.na(paper_years) & !grepl("missing", paper_years))) |>
  nrow()

md <- c(
  "---",
  'title: "Description vs data consistency — Phase 3"',
  "date: last-modified",
  "format:",
  "  html:",
  "    embed-resources: true",
  "    toc: true",
  "    toc-depth: 3",
  "    theme: cosmo",
  "execute:",
  "  echo: false",
  "---",
  "",
  paste0("Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M %Z")),
  "",
  "**Mode: report only.** Compares paper Table 1 / Data Records claims to clean files under `data/`.",
  "",
  "## How to read",
  "",
  "- **n_status**: `match` / `mismatch` / `paper_blank` / `data_missing`",
  "- **year_status**: whether years in the file (column or filename) agree with Table 1",
  "- Paper text often still has placeholders (`xxx`) and copy-paste leftovers; those are listed under **Data Records wording issues**",
  "",
  paste0("Rows with an n or year concern (or expected file missing): **", flag_count, "**"),
  "",
  "## Summary by dataset",
  ""
)

# build per-dataset sections
for (did in unique(audit$id)) {
  sub <- audit |> filter(id == did)
  ds <- sub$dataset[1]
  md <- c(md, paste0("### (", did, ") ", ds), "")
  # compact table
  tbl <- sub |>
    transmute(
      Region = region,
      `Paper n` = if_else(is.na(paper_n), "—", format(paper_n, big.mark = ",")),
      `Data n` = if_else(is.na(data_n), "—", format(data_n, big.mark = ",")),
      `n` = n_status,
      `Paper years` = paper_years,
      `Data years` = data_years,
      `years` = year_status,
      File = if_else(file_exists, "yes", "no")
    )
  md <- c(md, knitr::kable(tbl, format = "pipe"), "")
}

md <- c(
  md,
  "## Metadata (dataset 0)",
  "",
  "Paper: all regions provide plot-level and focal-level metadata.",
  "",
  knitr::kable(
    meta_files |> transmute(
      Region = region,
      `Plot file` = if_else(plot_exists, "yes", "no"),
      `Plot n` = plot_n,
      `Focal file` = if_else(focal_exists, "yes", "no"),
      `Focal n` = focal_n
    ),
    format = "pipe"
  ),
  "",
  "### Metadata notes",
  "",
  "- **CHN plot metadata** file has one row per plant (n = focal), not one per plot; derived plot file `0_RangeX_clean_MetadataPlot_CHN_derived.csv` has 26 plots.",
  "- **ZAF focal metadata** n = 1154 / 21 spp vs survival/demographics/initial size with 705 plants / 19 spp.",
  "- **CHE focal metadata** includes replacements (2166) vs 1800 originals (`ind_number == 1`).",
  "",
  "## Extra file checks",
  "",
  paste0("- ", extra_notes$note),
  "",
  "## Data Records wording issues (manual)",
  "",
  "These are problems in the prose that do not match Table 1 or the data, independent of the numeric audit above:",
  "",
  "1. **Survival (i) Data Records** paragraph mixes leaf-trait sample sizes (1,292 / 1,638 / 597) into the survival text; ZAF omitted from the 16,182 total (Table 1 ZAF = 10,505 → grand total should be ~26,687 if included).",
  "2. **Initial size (ii) Data Records** repeats the same leaf-trait numbers and mentions Norway, but Table 1 / methods say initial size was **not** measured in Norway; Switzerland should be ~1,873 not 1,292.",
  "3. **Demographics (iii) Data Records** again pastes leaf-trait numbers; claims ZAF until **2025** while local clean file / filename stop at **2024** (Table 1 also says 2021–2025).",
  "4. **Leaf traits (iv)** text says “subset … in 2023” then correctly notes China 2021–2023; total “1,889” ≠ 1,292+1,638+597 (= 3,527). Table 1 CHE/CHN/NOR n’s match files.",
  "5. **Root traits (v)** says “A total of 1889 **leaf** traits were measured” (copy-paste); Table 1 n = 119 matches file.",
  "6. **Biomass (vi)** claims Norway **2024**; no NOR biomass file locally (phase 1 also noted missing).",
  "7. **Community (vii)** claims China **2022 only** in Data Records, but Table 1 and filename include **2024**; control (nf) plots absent in China (stated).",
  "8. **Germination (viii)** Table 1 years “2021–2023” vs file/Data Records **2022–2023**; Exp1/Exp2 n’s (5,400 / 2,250) need confirming against file structure.",
  "9. **Seedling biomass (ix)** Table 1 year **2023** vs filename **2023_2024**.",
  "10. **Phenology (x)** Table 1 / Data Records n (146,400 / 84,000) — verify whether these count long-format stage×visit rows.",
  "11. **Climate station (xii)** claimed for CHE+NOR; **no climate-station files** under local `data/climate/` (only HOBO/TMS).",
  "12. **TMS (xiv)** NOR filename includes **2021–24** but Table 1 says **2021–2023**; ZAF file may be missing/misplaced locally while Table 1 gives n = 524,211.",
  "13. **CO2 fluxes (xv)** described for CHE/NOR/ZAF; **no clean files** found locally.",
  "14. Abstract/Background say **15 datasets**; Methods also say **16** (including metadata as 0).",
  "15. Survival/demographics Table 1 ZAF temporal range **2021–2025** vs files through **2024**.",
  "",
  "## Files",
  "",
  "- `reports/description_vs_data_audit.csv`",
  "- `reports/description_vs_data_metadata.csv`",
  ""
)

md_path <- file.path(out_dir, "osf_consistency_phase3_description.md")
writeLines(md, md_path)
cat("Wrote", md_path, "\n")

# HTML via quarto if available
html_path <- file.path(out_dir, "osf_consistency_phase3_description.html")
if (nzchar(Sys.which("quarto"))) {
  # render from temp copy to avoid path issues
  tmp <- tempfile(fileext = ".qmd")
  file.copy(md_path, tmp, overwrite = TRUE)
  # Actually quarto wants .qmd; write qmd content
  qmd <- file.path(out_dir, "osf_consistency_phase3_description.qmd")
  file.copy(md_path, qmd, overwrite = TRUE)
  status <- system2("quarto", c("render", qmd, "--to", "html"), stdout = TRUE, stderr = TRUE)
  cat(paste(tail(status, 20), collapse = "\n"), "\n")
} else {
  cat("quarto not found; markdown only\n")
}

# Print quick console summary
cat("\n=== N mismatches / missing ===\n")
print(audit |> filter(n_status %in% c("mismatch", "data_missing", "paper_blank")) |>
        select(id, region, paper_n, data_n, n_status), n = 50)
cat("\n=== Year concerns ===\n")
print(audit |> filter(!year_status %in% c("match", "paper_NA_or_missing", "could_not_parse_paper_years", "no_years_in_data") |
                        (year_status == "no_years_in_data" & !grepl("^NA", paper_years))) |>
        select(id, region, paper_years, data_years, year_status, year_source), n = 50)

