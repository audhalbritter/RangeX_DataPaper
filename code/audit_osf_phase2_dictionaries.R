################################################################################
### OSF / DATA-PAPER PHASE 2 — DATA DICTIONARIES FROM CLEAN DATA ###############
################################################################################
###
### 1. Build COMPLETE data dictionaries from clean CSVs in data/
###    Columns: variable_name, description, variable_type, range_or_levels,
###             units, how_measured
###    - type + range/levels are always derived from the data
###    - description / units / how_measured are filled from the paper dictionary
###      when the same variable exists there (cannot be remade from data alone)
###    - linking/design variables appear ONLY in the metadata sheet
###    - "Where & when?" / dataset-membership columns are never included
###
### 2. Compare each remade dictionary to the paper dictionary
###    Report: per dataset, Variable | Clean data | Paper (ticks)
###
### Output:
###   reports/dictionaries_from_data.xlsx   (one sheet per dictionary, COMPLETE)
###   reports/osf_consistency_phase2_dictionaries.md (+ self-contained HTML)
###
################################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(janitor)
  library(xml2)
  library(writexl)
})

REPORT_DIR <- "reports"
DOCX <- "RangeX_data_paper_in_progress.docx"
dir.create(REPORT_DIR, recursive = TRUE, showWarnings = FALSE)

tick <- function(x) if_else(x, "✓", "—")

################################################################################
### HELPERS ####################################################################
################################################################################

clean_var <- function(x) {
  map_chr(x, function(one) {
    one <- str_replace_all(one, "[–—]", "-")
    one <- str_replace_all(one, "\\s+", "_")
    make_clean_names(one)
  })
}

expand_var_names <- function(name) {
  name <- str_remove(name, "\\*+$")
  name <- str_squish(name)
  m <- str_match(name, "^(.+?)1\\s*\\(([^)]+)\\)$")
  if (!is.na(m[1, 1])) {
    stem <- m[1, 2]
    extras <- str_split(m[1, 3], ",\\s*")[[1]]
    return(unique(c(paste0(stem, "1"), paste0(stem, extras))))
  }
  name
}

classify_type_label <- function(x) {
  if (inherits(x, "Date") || inherits(x, "POSIXct")) return("date")
  if (is.logical(x)) return("categorical")
  if (is.integer(x)) return("integer")
  if (is.numeric(x)) return("numeric")
  if (is.character(x) || is.factor(x)) {
    vals <- unique(na.omit(str_trim(as.character(x))))
    if (!length(vals)) return("categorical")
    if (all(grepl("^\\d{4}-\\d{2}-\\d{2}", vals) | grepl("^\\d{2}\\.\\d{2}\\.\\d{4}$", vals))) {
      return("date")
    }
    if (length(vals) <= 30 || length(vals) / max(1, length(x)) < 0.2) return("categorical")
    return("character")
  }
  class(x)[1]
}

range_from_data <- function(x, type_label) {
  vals <- x[!is.na(x)]
  if (!length(vals)) return("all NA / empty")
  if (str_detect(type_label, "date")) {
    raw <- as.character(vals)
    d <- suppressWarnings(tryCatch(as.Date(raw), error = function(e) as.Date(NA)))
    if (all(is.na(d))) {
      d <- suppressWarnings(tryCatch(as.Date(raw, format = "%d.%m.%Y"), error = function(e) as.Date(NA)))
    }
    if (all(is.na(d))) {
      p <- suppressWarnings(tryCatch(as.POSIXct(raw, tz = "UTC"), error = function(e) as.POSIXct(NA)))
      p <- p[!is.na(p)]
      if (!length(p)) return("date-like (unparsed)")
      return(paste(format(min(p), "%Y-%m-%d"), "–", format(max(p), "%Y-%m-%d")))
    }
    d <- d[!is.na(d)]
    if (!length(d)) return("date-like (unparsed)")
    return(paste(format(min(d), "%Y-%m-%d"), "–", format(max(d), "%Y-%m-%d")))
  }
  if (type_label %in% c("numeric", "integer")) {
    v <- suppressWarnings(as.numeric(vals))
    v <- v[is.finite(v)]
    if (!length(v)) return("non-numeric values present")
    return(paste0(signif(min(v), 4), " – ", signif(max(v), 4)))
  }
  u <- sort(unique(str_trim(as.character(vals))))
  u <- u[nzchar(u)]
  if (length(u) > 25) {
    return(paste0(paste(head(u, 20), collapse = " / "), " … (", length(u), " levels)"))
  }
  paste(u, collapse = " / ")
}

################################################################################
### 1. EXTRACT PAPER DICTIONARIES (for description / units / how_measured) #####
################################################################################

extract_docx_tables <- function(path) {
  tmpdir <- tempfile("docx_")
  dir.create(tmpdir)
  on.exit(unlink(tmpdir, recursive = TRUE), add = TRUE)
  unzip(path, exdir = tmpdir)
  doc <- read_xml(file.path(tmpdir, "word/document.xml"))
  ns <- xml_ns(doc)
  body <- xml_find_all(doc, "/w:document/w:body/*", ns)

  cell_text <- function(cell) {
    str_squish(paste(xml_find_all(cell, ".//w:t", ns) |> xml_text(), collapse = ""))
  }
  p_text <- function(node) {
    str_squish(paste(xml_find_all(node, ".//w:t", ns) |> xml_text(), collapse = ""))
  }

  out <- list()
  for (i in seq_along(body)) {
    if (xml_name(body[[i]]) != "tbl") next
    cap <- ""
    for (j in seq(i - 1, max(1, i - 10), by = -1)) {
      if (xml_name(body[[j]]) != "p") next
      txt <- p_text(body[[j]])
      if (!nzchar(txt)) next
      if (str_detect(txt, regex("^Table\\s*\\d+", ignore_case = TRUE))) {
        cap <- txt
        break
      }
    }
    if (!nzchar(cap)) next
    if (!str_detect(tolower(cap), "dictionary|metadata dictionary")) next

    rows <- xml_find_all(body[[i]], "./w:tr", ns)
    mat <- map(rows, function(r) {
      map_chr(xml_find_all(r, "./w:tc", ns), cell_text)
    })
    ncols <- max(map_int(mat, length))
    mat <- map(mat, function(r) if (length(r) < ncols) c(r, rep("", ncols - length(r))) else r[seq_len(ncols)])
    df <- as_tibble(do.call(rbind, mat), .name_repair = "minimal")
    names(df) <- paste0("c", seq_len(ncols))
    out[[length(out) + 1]] <- list(caption = cap, raw = df)
  }
  out
}

normalize_dict <- function(raw_df, caption) {
  hdr <- tolower(as.character(unlist(raw_df[1, ])))
  find_col <- function(patterns) {
    hit <- which(map_lgl(hdr, ~ any(str_detect(.x, patterns))))
    if (length(hit)) hit[[1]] else NA_integer_
  }
  col_var <- find_col("variable\\s*name|^variable$")
  col_desc <- find_col("description")
  col_type <- find_col("variable\\s*type|^type$")
  col_range <- find_col("range|levels")
  col_units <- find_col("unit")
  col_how <- find_col("how\\s*measured|measured")
  if (is.na(col_var)) return(tibble())

  rows <- raw_df[-1, , drop = FALSE]
  tibble(
    variable_name_raw = str_squish(as.character(rows[[col_var]])),
    description = if (!is.na(col_desc)) str_squish(as.character(rows[[col_desc]])) else NA_character_,
    variable_type_paper = if (!is.na(col_type)) str_squish(as.character(rows[[col_type]])) else NA_character_,
    range_or_levels_paper = if (!is.na(col_range)) str_squish(as.character(rows[[col_range]])) else NA_character_,
    units = if (!is.na(col_units)) str_squish(as.character(rows[[col_units]])) else NA_character_,
    how_measured = if (!is.na(col_how)) str_squish(as.character(rows[[col_how]])) else NA_character_,
    caption = caption
  ) |>
    filter(nzchar(variable_name_raw))
}

assign_dataset <- function(caption) {
  c <- tolower(caption)
  case_when(
    str_detect(c, "metadata dictionary") ~ "0",
    str_detect(c, "survival") ~ "i",
    str_detect(c, "initial") ~ "ii",
    str_detect(c, "yearly|demograph") ~ "iii",
    str_detect(c, "leaf trait") ~ "iv",
    str_detect(c, "root trait") ~ "v",
    str_detect(c, "aboveground biomass") & !str_detect(c, "seedling") ~ "vi",
    str_detect(c, "vegsurveygeneral|community composition \\(vegsurveygeneral") ~ "vii",
    str_detect(c, "vegsurveynor") ~ "vii_nor",
    str_detect(c, "germination rate") ~ "viii",
    str_detect(c, "seedling") ~ "ix",
    str_detect(c, "phenology") ~ "x",
    str_detect(c, "seed number|seed mass") ~ "xi",
    str_detect(c, "tomst|microclimate|\\btms\\b") ~ "xiv",
    str_detect(c, "hobo|soil temperature") ~ "xiii",
    str_detect(c, "climate station|site level station|\\bclimate data\\b") ~ "xii",
    str_detect(c, "co2|carbon|flux") ~ "xv",
    TRUE ~ NA_character_
  )
}

raw_tables <- extract_docx_tables(DOCX)
message("Extracted ", length(raw_tables), " dictionary tables from paper")

paper_dicts <- map_dfr(raw_tables, function(tb) {
  normalize_dict(tb$raw, tb$caption)
}) |>
  filter(!str_detect(caption, regex("^Table\\s*1\\b", ignore_case = TRUE))) |>
  mutate(var_expanded = map(variable_name_raw, expand_var_names)) |>
  unnest(var_expanded) |>
  mutate(
    variable_name = clean_var(var_expanded),
    dataset_id = map_chr(caption, assign_dataset)
  ) |>
  filter(!is.na(dataset_id)) |>
  distinct(dataset_id, variable_name, .keep_all = TRUE)

################################################################################
### 2. LINKING VARIABLES #######################################################
################################################################################

linking_vars <- union(
  paper_dicts |> filter(dataset_id == "0") |> pull(variable_name),
  c(
    "region", "site", "block_id", "block_id_original", "plot_id", "plot_id_original",
    "position_id", "position_id_original", "treat_warming", "treat_competition",
    "added_focals", "unique_plot_id", "unique_plant_id", "ind_number",
    "species", "functional_group", "date_planting"
  )
)
message("Linking variables (metadata dictionary only): ", paste(sort(linking_vars), collapse = ", "))

################################################################################
### 3. BUILD COMPLETE DICTIONARIES FROM CLEAN DATA #############################
################################################################################

map_dataset_from_path <- function(path, name) {
  n <- tolower(paste(path, name))
  case_when(
    str_detect(n, "metadata") ~ "0",
    str_detect(n, "survival") ~ "i",
    str_detect(n, "initial.?size") ~ "ii",
    str_detect(n, "yearly.?demo|demograph") ~ "iii",
    str_detect(n, "leaf.?trait") ~ "iv",
    str_detect(n, "root.?trait") ~ "v",
    str_detect(n, "seedling") ~ "ix",
    str_detect(n, "focal.?biomass|(^|/)biomass/") ~ "vi",
    str_detect(n, "vegsurveynor") ~ "vii_nor",
    str_detect(n, "vegsurvey|community") ~ "vii",
    str_detect(n, "germination|rategermination") ~ "viii",
    str_detect(n, "phenology") ~ "x",
    str_detect(n, "seed.?trait|/seeds/") ~ "xi",
    str_detect(n, "climate.?station|envclimatestation") ~ "xii",
    str_detect(n, "hobo|envhobo") ~ "xiii",
    str_detect(n, "tms|tomst|envtms") ~ "xiv",
    str_detect(n, "carbon|flux|co2") ~ "xv",
    TRUE ~ NA_character_
  )
}

sheet_names <- c(
  "0" = "00_Metadata_linking",
  "i" = "i_Survival",
  "ii" = "ii_InitialSize",
  "iii" = "iii_YearlyDemographics",
  "iv" = "iv_LeafTraits",
  "v" = "v_RootTraits",
  "vi" = "vi_FocalBiomass",
  "vii" = "vii_VegSurveyGeneral",
  "vii_nor" = "vii_VegSurveyNOR",
  "viii" = "viii_RateGermination",
  "ix" = "ix_SeedlingBiomass",
  "x" = "x_Phenology",
  "xi" = "xi_SeedTraits",
  "xii" = "xii_ClimateStation",
  "xiii" = "xiii_EnvHOBO",
  "xiv" = "xiv_EnvTMS",
  "xv" = "xv_CarbonFluxes"
)

dataset_titles <- c(
  "0" = "Metadata / linking variables",
  "i" = "Survival",
  "ii" = "Initial planting size",
  "iii" = "Yearly/repeated demographics",
  "iv" = "Plant functional leaf traits",
  "v" = "Root traits",
  "vi" = "Aboveground biomass",
  "vii" = "Plant species community composition (VegSurveyGeneral)",
  "vii_nor" = "Plant species community composition (VegSurveyNOR)",
  "viii" = "Germination rate",
  "ix" = "Aboveground seedling biomass and traits",
  "x" = "Phenology",
  "xi" = "Seeds number and mass",
  "xii" = "Climate (climate station)",
  "xiii" = "Soil temperature (HOBO)",
  "xiv" = "Microclimate (TMS4)",
  "xv" = "Ecosystem CO2 fluxes"
)

local_files <- tibble(
  path = list.files("data", pattern = "(?i)\\.csv$", recursive = TRUE, full.names = TRUE)
) |>
  filter(
    !str_detect(
      path,
      regex(
        "coordinates|derived|alternatives|/0_|/raw/|ZAF/202|Metadata_21|Metadata_PlantID|Metadata_ZAF_clean|PlotMetadata_ZAF\\.csv",
        ignore_case = TRUE
      )
    ),
    str_detect(
      path,
      regex(
        "clean|metadata|survival|yearly|leaf|root|biomass|veg|phenology|seed|climate|germination|seedling|initial",
        ignore_case = TRUE
      )
    )
  ) |>
  mutate(
    name = basename(path),
    region = str_extract(path, "\\b(CHE|CHN|NOR|ZAF)\\b"),
    dataset_id = map2_chr(path, name, map_dataset_from_path)
  ) |>
  filter(!is.na(dataset_id))

read_safe <- function(path) {
  tryCatch(
    read_csv(path, show_col_types = FALSE, guess_max = 20000) |> clean_names(),
    error = function(e) NULL
  )
}

# Pool columns across regions: type/range from concatenated values.
# Regions = only countries whose file actually contains the column.
build_dict_from_data <- function(files_df) {
  dfs <- map(files_df$path, read_safe)
  keep <- !map_lgl(dfs, is.null)
  dfs <- dfs[keep]
  files_df <- files_df[keep, , drop = FALSE]
  if (!length(dfs)) return(tibble())

  all_names <- unique(unlist(map(dfs, names)))
  all_names <- all_names[!str_detect(all_names, "^x\\d+$|^\\.\\.\\.\\d+$|^x$")]

  map_dfr(all_names, function(nm) {
    has_col <- map_lgl(dfs, ~ nm %in% names(.x))
    regions_here <- sort(unique(na.omit(files_df$region[has_col])))
    pieces <- map(dfs[has_col], ~ .x[[nm]])
    n_non_na <- sum(map_int(pieces, ~ sum(!is.na(.x))))
    # align types loosely
    if (all(map_lgl(pieces, ~ inherits(.x, "Date") || inherits(.x, "POSIXct")))) {
      vec <- do.call(c, pieces)
    } else if (all(map_lgl(pieces, is.numeric))) {
      vec <- unlist(pieces, use.names = FALSE)
    } else {
      vec <- unlist(map(pieces, as.character), use.names = FALSE)
    }
    type_lab <- classify_type_label(vec)
    tibble(
      variable_name = nm,
      variable_type = type_lab,
      range_or_levels = range_from_data(vec, type_lab),
      regions = paste(regions_here, collapse = ", "),
      n_non_na = n_non_na
    )
  })
}

data_dicts <- local_files |>
  group_by(dataset_id) |>
  group_modify(~ build_dict_from_data(.x)) |>
  ungroup()

# Attach paper description / units / how_measured when available
paper_lookup <- paper_dicts |>
  select(dataset_id, variable_name, description, units, how_measured)

# For dataset sheets, also allow description lookup from same var in any paper dict
# (sometimes wording lives only in one place) — prefer same dataset_id match
attach_paper_text <- function(dict_rows, ds) {
  paper_ds <- paper_lookup |> filter(dataset_id == ds)
  paper_any <- paper_lookup |>
    distinct(variable_name, .keep_all = TRUE) |>
    select(variable_name, description_any = description, units_any = units, how_any = how_measured)

  dict_rows |>
    left_join(paper_ds, by = "variable_name") |>
    left_join(paper_any, by = "variable_name") |>
    mutate(
      description = coalesce(description, description_any),
      units = coalesce(units, units_any),
      how_measured = coalesce(how_measured, how_any)
    ) |>
    select(-description_any, -units_any, -how_any)
}

# Final COMPLETE dictionaries for Excel
excel_sheets <- list()
compare_tables <- list()

# Ensure metadata + all datasets with either data or paper appear
all_ids <- union(names(sheet_names), union(unique(data_dicts$dataset_id), unique(paper_dicts$dataset_id)))
all_ids <- all_ids[all_ids %in% names(sheet_names)]

for (ds in all_ids) {
  sheet <- sheet_names[[ds]]
  title <- dataset_titles[[ds]] %||% ds

  data_rows <- data_dicts |> filter(dataset_id == ds)
  paper_rows <- paper_dicts |> filter(dataset_id == ds)

  # Dataset dictionaries: drop linking vars (they belong in metadata sheet only)
  if (ds != "0") {
    data_rows <- data_rows |> filter(!variable_name %in% linking_vars)
    paper_vars_for_compare <- setdiff(paper_rows$variable_name, linking_vars)
  } else {
    paper_vars_for_compare <- paper_rows$variable_name
  }

  # COMPLETE remade dictionary from data
  if (nrow(data_rows)) {
    remade <- attach_paper_text(data_rows, ds) |>
      transmute(
        variable_name,
        description = replace_na(description, ""),
        variable_type,
        range_or_levels,
        units = replace_na(units, ""),
        how_measured = replace_na(how_measured, ""),
        regions = regions,
        n_non_na = n_non_na
      ) |>
      arrange(variable_name)
  } else {
    remade <- tibble(
      variable_name = character(),
      description = character(),
      variable_type = character(),
      range_or_levels = character(),
      units = character(),
      how_measured = character(),
      regions = character(),
      n_non_na = integer()
    )
  }

  excel_sheets[[sheet]] <- remade

  # Presence comparison uses ALL columns present in clean files (including linking
  # IDs that are omitted from the remade dataset dictionary sheets).
  raw_data_vars <- data_dicts |>
    filter(dataset_id == ds) |>
    pull(variable_name)
  paper_vars_all <- paper_rows$variable_name

  compare_vars <- sort(unique(c(raw_data_vars, paper_vars_all)))

  if (!length(compare_vars)) {
    compare_tables[[ds]] <- tibble(
      dataset_id = ds,
      title = title,
      sheet = sheet,
      variable_name = character(),
      in_clean_data = logical(),
      in_paper = logical(),
      regions = character(),
      n_non_na = integer(),
      note = character()
    )
    next
  }

  region_lookup <- data_dicts |>
    filter(dataset_id == ds) |>
    select(variable_name, regions, n_non_na)

  cmp <- tibble(variable_name = compare_vars) |>
    left_join(region_lookup, by = "variable_name") |>
    mutate(
      dataset_id = ds,
      title = title,
      sheet = sheet,
      in_clean_data = variable_name %in% raw_data_vars,
      in_paper = variable_name %in% paper_vars_all,
      regions = replace_na(regions, ""),
      n_non_na = replace_na(n_non_na, NA_integer_),
      note = case_when(
        ds != "0" & variable_name %in% linking_vars & in_paper ~
          "linking variable (omit from this dataset dictionary; see metadata sheet)",
        ds != "0" & variable_name %in% linking_vars & in_clean_data & !in_paper ~
          "linking variable in clean data (covered by metadata dictionary)",
        in_clean_data & !in_paper & !is.na(n_non_na) & n_non_na == 0 ~
          paste0("in clean data only (", regions, "; column present but all NA)"),
        in_clean_data & !in_paper ~
          paste0("in clean data only (", regions, ")"),
        !in_clean_data & in_paper ~ "in paper only",
        in_clean_data & in_paper & !is.na(n_non_na) & n_non_na == 0 ~
          paste0("column present but all NA (", regions, ")"),
        TRUE ~ ""
      )
    )

  compare_tables[[ds]] <- cmp
}

compare_all <- bind_rows(compare_tables)

################################################################################
### 4. WRITE EXCEL (complete dictionaries) #####################################
################################################################################

readme <- tibble(
  item = c(
    "What this file is",
    "How built",
    "variable_name",
    "description",
    "variable_type",
    "range_or_levels",
    "units",
    "how_measured",
    "regions",
    "Linking variables",
    "Not included"
  ),
  detail = c(
    "Complete data dictionaries remade from clean CSV files under data/. One sheet per dataset.",
    "Type and range/levels are always from the data. Description, units, and how_measured are copied from the paper dictionary when the same variable exists there; otherwise left blank.",
    "Column name in the clean data (janitor-cleaned)",
    "From paper when available; blank if new / not described",
    "From clean data",
    "From clean data (categorical levels or numeric/date min–max)",
    "From paper when available",
    "From paper when available",
    "Regions whose clean files contributed to this dictionary",
    paste(sort(linking_vars), collapse = ", "),
    "Where & when? / region membership columns; linking variables are only on sheet 00_Metadata_linking"
  )
)

# Excel sheet names max 31
names(excel_sheets) <- substr(names(excel_sheets), 1, 31)

excel_path <- file.path(REPORT_DIR, "dictionaries_from_data.xlsx")
write_xlsx(
  c(list(`00_README` = readme), excel_sheets),
  path = excel_path
)
message("Wrote ", excel_path)

# Also keep a long CSV of remade dicts
bind_rows(excel_sheets, .id = "sheet") |>
  write_csv(file.path(REPORT_DIR, "dictionaries_from_data_long.csv"))

write_csv(compare_all, file.path(REPORT_DIR, "dictionary_presence_comparison.csv"))
write_csv(paper_dicts, file.path(REPORT_DIR, "dictionaries_from_paper_long.csv"))

################################################################################
### 5. MARKDOWN REPORT (ticks only; no summary) ################################
################################################################################

md <- c(
  "---",
  "title: \"OSF Consistency Audit — Phase 2: Data dictionaries\"",
  "format:",
  "  html:",
  "    embed-resources: true",
  "    toc: true",
  "    toc-depth: 2",
  "    theme: cosmo",
  "---",
  "",
  paste0("Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
  "",
  "Complete dictionaries were **remade from clean data** in `data/` and saved to [`dictionaries_from_data.xlsx`](dictionaries_from_data.xlsx) (one sheet per dictionary).",
  "",
  "`variable_type` and `range_or_levels` always come from the data. `description`, `units`, and `how_measured` are filled from the paper when the variable exists there.",
  "",
  "Linking / design variables are only in the metadata dictionary sheet.",
  "",
  "Below: for each dictionary, whether each variable is in the **clean data** and/or the **paper** dictionary.",
  "",
  "**Regions** = which country file(s) contain the column (may still be all-NA).",
  ""
)

for (ds in all_ids) {
  sheet <- sheet_names[[ds]]
  title <- dataset_titles[[ds]] %||% ds
  cmp <- compare_all |> filter(dataset_id == ds)

  md <- c(
    md,
    paste0("## `", ds, "` — ", title),
    ""
  )

  n_data <- sum(local_files$dataset_id == ds)
  if (!n_data && !nrow(cmp)) {
    md <- c(md, "No local clean data and no paper dictionary found.", "")
    next
  }
  if (!n_data) {
    md <- c(md, paste0("No local clean data for this dataset. Paper dictionary has ", nrow(paper_dicts |> filter(dataset_id == ds)), " variable(s)."), "")
  }

  if (!nrow(cmp)) {
    md <- c(md, "No variables to compare.", "")
    next
  }

  # Show all variables; Regions clarifies country-specific extras.
  md <- c(
    md,
    "| Variable | Clean data | Paper | Regions | Note |",
    "|----------|:----------:|:-----:|---------|------|",
    paste0(
      "| `", cmp$variable_name, "` | ",
      tick(cmp$in_clean_data), " | ",
      tick(cmp$in_paper), " | ",
      if_else(cmp$regions == "", "—", cmp$regions), " | ",
      str_replace_all(replace_na(cmp$note, ""), "\\|", "/"), " |"
    ),
    ""
  )
}

md_path <- file.path(REPORT_DIR, "osf_consistency_phase2_dictionaries.md")
writeLines(md, md_path)
message("Wrote ", md_path)

# Self-contained HTML
quarto_bin <- Sys.which("quarto")
if (nzchar(quarto_bin)) {
  tmp_dir <- tempfile("phase2_q_")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  file.copy(md_path, file.path(tmp_dir, basename(md_path)))
  system2(
    quarto_bin,
    c("render", file.path(tmp_dir, basename(md_path)), "--to", "html"),
    stdout = TRUE,
    stderr = TRUE
  )
  produced <- file.path(tmp_dir, "osf_consistency_phase2_dictionaries.html")
  if (file.exists(produced)) {
    file.copy(produced, file.path(REPORT_DIR, "osf_consistency_phase2_dictionaries.html"), overwrite = TRUE)
    message("Wrote reports/osf_consistency_phase2_dictionaries.html")
  }
}

message("Phase 2 dictionary rebuild complete.")
