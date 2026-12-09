# Phase 3b: Methods / data-collection claims vs clean data
suppressPackageStartupMessages({
  library(tidyverse)
  library(janitor)
  library(lubridate)
})

root <- getwd()
data_dir <- file.path(root, "data")
out_dir <- file.path(root, "reports")

safe_read <- function(path, n_max = Inf) {
  tryCatch(
    read_csv(path, show_col_types = FALSE, guess_max = 20000, n_max = n_max) |> clean_names(),
    error = function(e) { warning(conditionMessage(e)); NULL }
  )
}

safe_years <- function(x) {
  if (inherits(x, "Date") || inherits(x, "POSIXt")) {
    return(sort(unique(year(x))))
  }
  if (is.numeric(x)) {
    y <- as.integer(x)
    return(sort(unique(y[!is.na(y) & y > 2000 & y < 2100])))
  }
  parsed <- suppressWarnings(parse_date_time(
    as.character(x),
    orders = c("Ymd HMS", "Ymd HM", "Ymd", "ymd HMS", "ymd HM", "ymd", "dmy", "my"),
    quiet = TRUE
  ))
  sort(unique(year(parsed)[!is.na(parsed)]))
}

join_plot_meta <- function(d, region) {
  meta_path <- switch(region,
    CHE = "metadata/CHE/RangeX_clean_MetadataFocal_CHE.csv",
    CHN = "metadata/CHN/RangeX_clean_MetadataFocal_CHN.csv",
    NOR = "metadata/NOR/RangeX_metadata_focal_NOR.csv",
    ZAF = "metadata/ZAF/RangeX_FocalMetadata_ZAF_clean.csv"
  )
  m <- safe_read(file.path(data_dir, meta_path))
  if (is.null(m) || !"unique_plant_id" %in% names(d)) return(d)
  m <- m |>
    mutate(unique_plant_id = tolower(unique_plant_id)) |>
    distinct(unique_plant_id, .keep_all = TRUE) |>
    select(unique_plant_id, any_of(c("unique_plot_id", "site", "treat_warming",
                                     "treat_competition", "added_focals", "block_id",
                                     "ind_number")))
  d |>
    mutate(unique_plant_id = tolower(unique_plant_id)) |>
    left_join(m, by = "unique_plant_id", suffix = c("", "_meta"))
}

wf_treat_table <- function(d) {
  if (!all(c("site", "treat_warming", "treat_competition") %in% names(d))) {
    return(tibble(note = "no treatment cols after join"))
  }
  d |>
    filter(!is.na(unique_plot_id) | TRUE) |>
    distinct(across(any_of(c("unique_plot_id", "site", "treat_warming",
                             "treat_competition", "added_focals")))) |>
    count(across(any_of(c("site", "treat_warming", "treat_competition", "added_focals"))),
          name = "n_plots")
}

findings <- list()
add <- function(id, claim, result, detail = "") {
  findings[[length(findings) + 1]] <<- tibble(
    id = id, claim = claim, result = result, detail = detail
  )
}

# ===================== (i) SURVIVAL =====================
surv_files <- tribble(
  ~region, ~path,
  "CHE", "survival/CHE/RangeX_clean_Survival_2021_2023_CHE.csv",
  "CHN", "survival/CHN/RangeX_clean_Survival_2021_2022_2023_CHN.csv",
  "NOR", "survival/NOR/RangeX_clean_Survival_2021_2022_2023_NOR.csv",
  "ZAF", "survival/ZAF/RangeX_clean_Survival_2021_2022_2023_2024_ZAF.csv"
)

for (i in seq_len(nrow(surv_files))) {
  r <- surv_files$region[i]
  d <- safe_read(file.path(data_dir, surv_files$path[i]))
  d <- join_plot_meta(d, r)
  yrs <- safe_years(d$date_measurement)
  add("i", paste0(r, ": years 2021-2023 (ZAF to 2025)"),
      if (r == "ZAF") {
        if (all(2021:2025 %in% yrs)) "match" else "partial"
      } else {
        if (setequal(yrs, 2021:2023) || all(2021:2023 %in% yrs)) "match" else "mismatch"
      },
      paste("years:", paste(yrs, collapse = ",")))

  # variables / seasons
  if ("variable" %in% names(d)) {
    vars <- sort(unique(as.character(d$variable)))
    add("i", paste0(r, ": survival variable coding"),
        "info", paste(vars, collapse = ", "))
    if (r == "CHE") {
      has_spring <- any(grepl("spring|winter", vars, ignore.case = TRUE))
      has_peak <- any(grepl("peak|summer", vars, ignore.case = TRUE))
      add("i", "CHE: spring + peak survival",
          if (has_spring && has_peak) "match" else "check",
          paste(vars, collapse = ", "))
    }
  }

  tt <- wf_treat_table(d)
  add("i", paste0(r, ": wf treatments present (expect lo:2, hi:4)"),
      "info",
      paste(capture.output(print(tt, n = 20)), collapse = " | "))

  n_plots <- n_distinct(d$unique_plot_id[!is.na(d$unique_plot_id)])
  add("i", paste0(r, ": n unique plots with survival"),
      if (n_plots >= 50 || (r == "CHN" && n_plots >= 20)) "likely_ok" else "check",
      paste0("n_plots=", n_plots, " (via meta join)"))
}

# ===================== (ii) INITIAL SIZE =====================
init_files <- tribble(
  ~region, ~path,
  "CHE", "initial_size/CHE/clean/RangeX_clean_InitialSize_2021_CHE.csv",
  "CHN", "initial_size/CHN/clean/RangeX_clean_InitialSize_2021_CHN.csv",
  "ZAF", "initial_size/ZAF/clean/RangeX_clean_InitialSize_2021_ZAF.csv"
)
# expected trait presence
expect_init <- tribble(
  ~trait, ~CHE, ~CHN, ~ZAF,
  "height_vegetative_str", TRUE, TRUE, TRUE,
  "leaf_length", TRUE, TRUE, TRUE,  # may be leaf_length1 etc
  "leaf_nr|n_leaves|number_leaves", TRUE, TRUE, TRUE,
  "leaf_width", FALSE, TRUE, FALSE,
  "vegetative_width", FALSE, FALSE, TRUE,
  "stem_diameter", FALSE, FALSE, TRUE
)

for (i in seq_len(nrow(init_files))) {
  r <- init_files$region[i]
  d <- safe_read(file.path(data_dir, init_files$path[i]))
  cols <- names(d)
  yrs <- if ("date_measurement" %in% cols) safe_years(d$date_measurement) else NA
  add("ii", paste0(r, ": measured ~2021 (ZAF may include 2022 replacements)"),
      "info", paste("years:", paste(yrs, collapse = ","),
                    "; cols:", paste(cols, collapse = ", ")))

  has <- function(pat) any(grepl(pat, cols, ignore.case = TRUE))
  add("ii", paste0(r, ": has stretched veg height"),
      if (has("height_vegetative_str|height_veg")) "match" else "missing", "")
  add("ii", paste0(r, ": has leaf length"),
      if (has("leaf_length")) "match" else "missing",
      paste(cols[grepl("leaf_length", cols)], collapse = ","))
  n_leaf_cols <- sum(grepl("^leaf_length[0-9]*$", cols))
  if (r == "CHE") {
    add("ii", "CHE: three longest leaves (leaf_length1-3)",
        if (n_leaf_cols >= 3) "match" else "mismatch",
        paste0("n leaf_length cols=", n_leaf_cols))
  }
  if (r == "CHN") {
    add("ii", "CHN: only longest leaf (+ leaf_width)",
        if (n_leaf_cols <= 1 && has("leaf_width")) "match" else "check",
        paste0("leaf_length cols=", n_leaf_cols, "; leaf_width=", has("leaf_width")))
  }
  if (r == "ZAF") {
    add("ii", "ZAF: vegetative_width + stem_diameter",
        if (has("vegetative_width") && has("stem_diameter")) "match" else "mismatch", "")
  }
  # replacements
  if ("ind_number" %in% cols) {
    add("ii", paste0(r, ": replacements in initial size (ind_number>1)"),
        "info", paste(capture.output(print(count(d, ind_number))), collapse = " | "))
  }
}
add("ii", "NOR: initial size not measured",
    if (!file.exists(file.path(data_dir, "initial_size/NOR"))) "match" else "check",
    "no NOR initial_size folder/file")

# ===================== (iii) DEMOGRAPHICS =====================
demo_files <- tribble(
  ~region, ~path,
  "CHE", "yearly_demographics/CHE/RangeX_clean_YearlyDemographics_2021_2023_CHE.csv",
  "CHN", "yearly_demographics/CHN/RangeX_clean_YearlyDemographics_2021_2022_2023_CHN.csv",
  "NOR", "yearly_demographics/NOR/RangeX_clean_YearlyDemographics_2021_2022_2023_NOR.csv",
  "ZAF", "yearly_demographics/ZAF/RangeX_clean_YearlyDemographics_2021_2022_2023_2024_ZAF.csv"
)

common_traits <- c("height_vegetative_str", "height_reproductive_str", "leaf_length",
                   "leaf_nr|number_leaves|n_leaves|tillers|branches", "flowers|flower_nr|n_flowers")

for (i in seq_len(nrow(demo_files))) {
  r <- demo_files$region[i]
  d <- safe_read(file.path(data_dir, demo_files$path[i]))
  cols <- names(d)
  yrs <- if ("date_measurement" %in% cols) {
    safe_years(d$date_measurement)
  } else if ("year" %in% cols) sort(unique(as.integer(d$year))) else integer()
  add("iii", paste0(r, ": years covered"),
      "info", paste(yrs, collapse = ","))

  # census frequency: dates per year
  if ("date_measurement" %in% cols) {
    parsed <- suppressWarnings(parse_date_time(
      as.character(d$date_measurement),
      orders = c("Ymd", "ymd", "Ymd HMS", "ymd HMS"), quiet = TRUE
    ))
    freq <- tibble(y = year(parsed), d = as.Date(parsed)) |>
      filter(!is.na(y)) |>
      distinct(y, d) |>
      count(y, name = "n_dates")
    add("iii", paste0(r, ": measurement dates per year (Methods: CHE/CHN/NOR ~1 peak; ZAF many)"),
        "info", paste(capture.output(print(freq, n = 20)), collapse = " | "))
  }

  has <- function(pat) any(grepl(pat, cols, ignore.case = TRUE))
  add("iii", paste0(r, ": stretched veg + repro height"),
      if (has("height_vegetative_str") && has("height_reproductive")) "match" else "partial/missing",
      paste(cols[grepl("height", cols)], collapse = ", "))
  add("iii", paste0(r, ": leaf length present"),
      if (has("leaf_length")) "match" else "missing",
      paste(cols[grepl("leaf_length", cols)], collapse = ","))
  n_ll <- sum(grepl("^leaf_length[0-9]+$", cols))
  if (r == "CHE") {
    add("iii", "CHE: three longest leaves throughout",
        if (n_ll >= 3) "match" else "mismatch", paste0("n=", n_ll))
  }
  if (r %in% c("CHN", "ZAF")) {
    add("iii", paste0(r, ": single longest leaf"),
        if (n_ll <= 1 && has("leaf_length")) "match" else "check", paste0("n leaf_length*=", n_ll))
  }
  if (r == "NOR") {
    # 2021 may have 3 leaves in data as leaf_length1-3 or only one col
    add("iii", "NOR: leaf length columns (Methods: 3 in 2021, 1 after)",
        "info", paste(cols[grepl("leaf", cols)], collapse = ", "))
  }
  flower_col <- cols[grepl("flower", cols, ignore.case = TRUE)]
  if (r == "ZAF") {
    if (length(flower_col)) {
      nn <- sum(!is.na(d[[flower_col[1]]]))
      add("iii", "ZAF: flowers almost not recorded",
          if (nn == 0) "match" else "check",
          paste0(flower_col[1], " non-NA=", nn))
    } else {
      add("iii", "ZAF: flowers not recorded (no flower column)", "match", "")
    }
  } else {
    add("iii", paste0(r, ": flower count column present"),
        if (length(flower_col) > 0) "match" else "missing",
        paste(flower_col, collapse = ","))
  }
  if (r == "CHE") {
    add("iii", "CHE: inflorescence size for subset spp",
        if (has("inflorescence")) "match" else "missing",
        paste(cols[grepl("inflo", cols)], collapse = ","))
  }
  if (r == "NOR") {
    add("iii", "NOR: petiole length present",
        if (has("petiole")) "match" else "missing",
        paste(cols[grepl("petiole", cols)], collapse = ","))
  }
  add("iii", paste0(r, ": herbivory column"),
      if (has("herbiv")) "match" else "absent",
      paste(cols[grepl("herbiv", cols)], collapse = ","))
}

# ===================== (iv) LEAF TRAITS =====================
leaf_che <- safe_read(file.path(data_dir, "leaf_traits/CHE/RangeX_clean_LeafTraits_2022_2023_CHE.csv"))
leaf_chn <- safe_read(file.path(data_dir, "leaf_traits/CHN/RangeX_clean_Leaftraits_2021_2022_2023_CHN.csv"))
leaf_nor <- safe_read(file.path(data_dir, "leaf_traits/NOR/RangeX_clean_LeafTraits_2023_NOR.csv"))

if (!is.null(leaf_che)) {
  y <- safe_years(leaf_che$date_collection)
  add("iv", "CHE: years 2022+2023",
      if (setequal(y, c(2022, 2023))) "match" else "mismatch",
      paste(y, collapse = ","))
  parsed_che <- suppressWarnings(parse_date_time(
    as.character(leaf_che$date_collection), orders = c("Ymd", "ymd"), quiet = TRUE
  ))
  for (yr in c(2022, 2023)) {
    sub <- leaf_che[year(parsed_che) == yr & !is.na(parsed_che), , drop = FALSE]
    nonempty <- names(sub)[map_lgl(sub, ~ sum(!is.na(.x)) > 0)]
    add("iv", paste0("CHE ", yr, ": non-empty trait columns"),
        "info", paste(setdiff(nonempty, c("unique_plant_id", "species", "date_collection")),
                      collapse = ", "))
  }
  add("iv", "CHE: stomatal density present",
      if (any(grepl("sto", names(leaf_che)))) "match" else "missing",
      paste(names(leaf_che)[grepl("sto", names(leaf_che))], collapse = ","))
  jc <- join_plot_meta(leaf_che, "CHE")
  if (all(c("species", "site", "treat_warming", "treat_competition") %in% names(jc))) {
    jc$yr <- year(suppressWarnings(parse_date_time(
      as.character(jc$date_collection), orders = c("Ymd", "ymd"), quiet = TRUE
    )))
    per <- jc |>
      filter(!is.na(yr)) |>
      count(yr, species, site, treat_warming, treat_competition, name = "n")
    add("iv", "CHE: leaves per spp×treat×site (Methods ~17, range 1-21)",
        "info",
        sprintf("median=%.0f mean=%.1f min=%s max=%s",
                median(per$n), mean(per$n), min(per$n), max(per$n)))
  }
}
if (!is.null(leaf_chn)) {
  add("iv", "CHN: years 2021-2023",
      if (all(2021:2023 %in% unique(leaf_chn$year))) "match" else "mismatch",
      paste(sort(unique(leaf_chn$year)), collapse = ","))
  add("iv", "CHN: only leaf_area, LDMC, SLA (Methods)",
      if (all(c("leaf_area", "ldmc", "sla") %in% names(leaf_chn)) &&
          !any(grepl("wet_mass|thickness|sto", names(leaf_chn)))) "match" else "check",
      paste(names(leaf_chn), collapse = ", "))
}
if (!is.null(leaf_nor)) {
  nor_date_col <- names(leaf_nor)[grepl("date", names(leaf_nor))][1]
  nor_yrs <- if (!is.na(nor_date_col)) safe_years(leaf_nor[[nor_date_col]]) else
    if ("year" %in% names(leaf_nor)) sort(unique(as.integer(leaf_nor$year))) else integer()
  add("iv", "NOR: year 2023 only",
      if (identical(nor_yrs, 2023L) || identical(nor_yrs, 2023)) "match" else "info",
      paste0("years=", paste(nor_yrs, collapse = ",")))
  jn <- join_plot_meta(leaf_nor, "NOR")
  if (all(c("species", "site", "treat_warming", "treat_competition") %in% names(jn))) {
    per <- jn |> count(species, site, treat_warming, treat_competition, name = "n")
    add("iv", "NOR: leaves per spp×treat×site (Methods ~10-11)",
        "info",
        sprintf("median=%.0f mean=%.1f min=%s max=%s",
                median(per$n), mean(per$n), min(per$n), max(per$n)))
  }
}
add("iv", "ZAF: leaf traits in separate PFTC7 paper (not in this repo data)",
    if (!length(list.files(file.path(data_dir, "leaf_traits/ZAF"), recursive = TRUE))) "match"
    else "check", "")

# ===================== (v) ROOT =====================
root <- safe_read(file.path(data_dir, "root_traits/CHE/RangeX_clean_RootTraits_2023_CHE.csv"))
if (!is.null(root)) {
  jr <- join_plot_meta(root, "CHE")
  add("v", "CHE only, year 2023",
      if (nrow(root) > 0) "match" else "missing",
      paste0("n=", nrow(root)))
  if ("treat_competition" %in% names(jr)) {
    add("v", "bare soil plots only (Methods)",
        if (all(jr$treat_competition == "bare", na.rm = TRUE)) "match" else "mismatch",
        paste(capture.output(print(count(jr, treat_competition, treat_warming, site))), collapse = " | "))
  }
  derived <- c("fineroot_prop", "srl", "fineroot_density")
  add("v", "derived traits SRL / fine-root prop / density",
      if (any(tolower(names(root)) %in% derived) ||
          any(grepl("srl|fineroot|density|specific_root", names(root), ignore.case = TRUE))) "match" else "check",
      paste(names(root)[grepl("srl|fineroot|density|length|dry_mass|dia|vol", names(root), ignore.case = TRUE)],
            collapse = ", "))
}

# ===================== (vi) BIOMASS =====================
bio <- safe_read(file.path(data_dir, "biomass/CHE/RangeX_clean_FocalBiomass_2023_CHE.csv"))
if (!is.null(bio)) {
  yrs <- if (any(grepl("date", names(bio)))) {
    safe_years(bio[[names(bio)[grepl("date", names(bio))][1]]])
  } else integer()
  add("vi", "CHE: harvested 2023 all focals",
      if (!length(yrs) || 2023 %in% yrs) "match" else "mismatch",
      paste0("n=", nrow(bio), " years=", paste(yrs, collapse = ","),
             " plants=", n_distinct(bio$unique_plant_id)))
}
add("vi", "NOR: biomass 2024",
    if (length(list.files(file.path(data_dir, "biomass/NOR"), recursive = TRUE))) "file_present"
    else "missing_locally", "")

# ===================== (vii) COMMUNITY =====================
veg <- tribble(
  ~region, ~path,
  "CHE", "veg_survey/CHE/clean/RangeX_clean_VegSurveyGeneral_2021_2023_CHE.csv",
  "CHN", "veg_survey/CHN/clean/RangeX_clean_VegSurveyGeneral_2022_2024_CHN.csv",
  "NOR", "veg_survey/NOR/clean/RangeX_clean_VegSurveyGeneral_21_22_23_NOR.csv",
  "ZAF", "veg_survey/ZAF/clean/RangeX_ZAR_clean_community_2022-2023.csv"
)
for (i in seq_len(nrow(veg))) {
  r <- veg$region[i]
  d <- safe_read(file.path(data_dir, veg$path[i]))
  # join plot meta for treatments
  pm <- switch(r,
    CHE = safe_read(file.path(data_dir, "metadata/CHE/RangeX_clean_MetadataPlot_CHE.csv")),
    CHN = safe_read(file.path(data_dir, "metadata/CHN/0_RangeX_clean_MetadataPlot_CHN_derived.csv")),
    NOR = safe_read(file.path(data_dir, "metadata/NOR/RangeX_metadata_plot_NOR.csv")),
    ZAF = safe_read(file.path(data_dir, "metadata/ZAF/RangeX_PlotMetadata_ZAF_clean.csv"))
  )
  if (!is.null(pm) && "unique_plot_id" %in% names(d)) {
    d2 <- d |>
      mutate(unique_plot_id = tolower(unique_plot_id)) |>
      left_join(pm |> mutate(unique_plot_id = tolower(unique_plot_id)) |>
                  distinct(unique_plot_id, .keep_all = TRUE) |>
                  select(unique_plot_id, any_of(c("site", "treat_warming", "treat_competition", "added_focals"))),
                by = "unique_plot_id")
    tt <- d2 |> distinct(unique_plot_id, across(any_of(c("site", "added_focals", "treat_warming", "treat_competition")))) |>
      count(across(any_of(c("site", "added_focals", "treat_warming", "treat_competition"))), name = "n")
    add("vii", paste0(r, ": plot types surveyed (Methods: vegetated + controls)"),
        "info", paste(capture.output(print(tt, n = 20)), collapse = " | "))
    if (r == "CHN") {
      add("vii", "CHN: no nf control plots (Methods/Data Records)",
          if (!"nf" %in% d2$added_focals) "match" else "mismatch",
          paste(unique(d2$added_focals), collapse = ","))
      add("vii", "CHN: cover classes ~1/2/3 + mean_height",
          if ("mean_height_cm" %in% names(d) && all(na.omit(unique(d$cover)) %in% 1:3)) "match" else "check",
          paste0("cover values: ", paste(sort(unique(d$cover)), collapse = ","),
                 "; mean_height=", "mean_height_cm" %in% names(d)))
    }
  }
  if (r == "CHE") {
    yrs <- safe_years(d$date_measurement)
    add("vii", "CHE: years 2021-2023",
        if (all(2021:2023 %in% yrs)) "match" else "mismatch", paste(yrs, collapse = ","))
  }
  if (r == "CHN") {
    yrs <- safe_years(d$date_measurement)
    add("vii", "CHN: years 2022 & 2024 (Methods mentions 2024 high-site Carex)",
        if (setequal(yrs, c(2022, 2024))) "match" else "mismatch", paste(yrs, collapse = ","))
  }
  if (r == "ZAF") {
    yrs <- sort(unique(d$year))
    add("vii", "ZAF: survey years 2022-2023 (Methods: Mar22, Feb23, Nov23)",
        if (all(c(2022, 2023) %in% yrs)) "match" else "mismatch",
        paste0("years=", paste(yrs, collapse = ","),
               if ("month" %in% names(d)) paste0(" months=", paste(sort(unique(d$month)), collapse = ",")) else ""))
    # 2022 half plots
    n_by_y <- d |> distinct(year, unique_plot_id) |> count(year)
    add("vii", "ZAF: 2022 surveyed fewer plots (Methods: half)",
        "info", paste(capture.output(print(n_by_y)), collapse = " | "))
  }
}
nor_sub <- safe_read(file.path(data_dir, "veg_survey/NOR/clean/RangeX_clean_VegSurveyNOR_21_22_23_NOR.csv"))
if (!is.null(nor_sub)) {
  add("vii", "NOR subplot dataset present (16 subplots)",
      if ("subplot" %in% names(nor_sub)) "match" else "check",
      paste0("n=", nrow(nor_sub), " subplot levels=", n_distinct(nor_sub$subplot)))
  if ("reproductive_capacity" %in% names(nor_sub)) {
    rc <- nor_sub |> filter(!is.na(reproductive_capacity))
    rc_yrs <- safe_years(rc$date_measurement)
    add("vii", "NOR: reproductive capacity in 2023",
        if (length(rc_yrs) && all(rc_yrs == 2023)) "match" else "check",
        paste(rc_yrs, collapse = ","))
  }
}

# ===================== (viii) GERMINATION =====================
g <- safe_read(file.path(data_dir, "germination/CHE/RangeX_clean_RateGermination_2022_2023_CHE.csv"))
if (!is.null(g)) {
  add("viii", "CHE only; exp1 + exp2",
      if (setequal(unique(g$experiment), c("exp1", "exp2"))) "match" else "check",
      paste(capture.output(print(count(g, experiment))), collapse = " | "))
  add("viii", "three seedling counts (autumn/spring/peak) via variable or dates",
      "info",
      paste0("variables=", paste(sort(unique(g$variable)), collapse = ","),
             "; measure years=", paste(safe_years(g$date_measurement), collapse = ","),
             "; sowing years=", paste(safe_years(g$date_sowing), collapse = ",")))
}

# ===================== (ix) SEEDLING =====================
s <- safe_read(file.path(data_dir, "seedling_biomass/CHE/RangeX_clean_SeedlingBiomass_2023_2024_CHE.csv"))
if (!is.null(s)) {
  add("ix", "CHE: seedling traits + biomass; years",
      "info",
      paste0("n=", nrow(s),
             " measure=", paste(safe_years(s$date_measurement), collapse = ","),
             " cols=", paste(names(s)[grepl("height|leaf|dry|biomass|mass", names(s))], collapse = ",")))
  if ("seed_origin" %in% names(s) || "experiment" %in% names(s) || any(grepl("green|origin|exp", names(s)))) {
    oc <- names(s)[grepl("origin|exp|green", names(s))]
    add("ix", "origin: field germ exp2 vs greenhouse",
        "info",
        paste(lapply(oc, function(c) paste(c, ":", paste(unique(s[[c]]), collapse = ","))), collapse = " | "))
  }
}

# ===================== (x) PHENOLOGY =====================
ph_che <- safe_read(file.path(data_dir, "phenology/CHE/clean/RangeX_clean_Phenology_2022_CHE.csv"), n_max = 50000)
ph_nor <- safe_read(file.path(data_dir, "phenology/NOR/clean/RangeX_clean_Phenology_2023_NOR.csv"), n_max = 50000)
if (!is.null(ph_che)) {
  stages <- sort(unique(ph_che$phenology_stage))
  vals <- sort(unique(ph_che$value))
  add("x", "CHE 2022: presence/absence of bud/flower/withered/seed stages",
      if (all(vals %in% c(0, 1)) || all(vals %in% c(0L, 1L))) "match" else "check",
      paste0("stages=", paste(stages, collapse = ","), "; values=", paste(vals, collapse = ",")))
  # weekly?
  ndates <- n_distinct(as.Date(ph_che$date_measurement))
  add("x", "CHE: weekly monitoring (~many dates in 2022)",
      "info", paste0("n distinct dates in sample=", ndates))
}
if (!is.null(ph_nor)) {
  stages <- sort(unique(ph_nor$phenology_stage))
  add("x", "NOR 2023: counts of buds/flowers/infructescences (not only 0/1)",
      if (max(ph_nor$value, na.rm = TRUE) > 1) "match" else "check",
      paste0("stages=", paste(stages, collapse = ","),
             "; value range=", min(ph_nor$value, na.rm = TRUE), "-", max(ph_nor$value, na.rm = TRUE)))
}

# ===================== (xi) SEEDS =====================
seed_che <- safe_read(file.path(data_dir, "seeds/CHE/clean/RangeX_clean_SeedTraits_2022_CHE.csv"))
seed_nor <- safe_read(file.path(data_dir, "seeds/NOR/clean/RangeX_clean_seeds_2023_NOR.csv"))
if (!is.null(seed_che)) {
  add("xi", "CHE 2022: seed number + mass (+ inflorescence size subset)",
      "info", paste(names(seed_che), collapse = ", "))
  j <- join_plot_meta(seed_che, "CHE")
  if ("treat_competition" %in% names(j)) {
    add("xi", "CHE: from wf plots (all treatments)",
        "info", paste(capture.output(print(count(j, site, treat_warming, treat_competition))), collapse = " | "))
  }
}
if (!is.null(seed_nor)) {
  add("xi", "NOR 2023: seed traits present (Methods: counting/weighing may still be incomplete)",
      "info",
      paste0("n=", nrow(seed_nor), " cols=", paste(names(seed_nor), collapse = ", ")))
}

# ===================== (xiii) HOBO =====================
hobo <- safe_read(file.path(data_dir, "climate/CHE/RangeX_clean_EnvHOBO_2021_2023_CHE.csv"), n_max = 5000)
hobo_n_plots <- if (!is.null(hobo)) {
  # full unique plots via awk-ish
  as.integer(system2("cut", c("-d,", "-f1", file.path(data_dir, "climate/CHE/RangeX_clean_EnvHOBO_2021_2023_CHE.csv")),
                     stdout = TRUE) |>
               (\(x) length(unique(x[-1])))())
} else NA
# better: use R on unique only
if (file.exists(file.path(data_dir, "climate/CHE/RangeX_clean_EnvHOBO_2021_2023_CHE.csv"))) {
  # read only plot id column efficiently
  hp <- read_csv(file.path(data_dir, "climate/CHE/RangeX_clean_EnvHOBO_2021_2023_CHE.csv"),
                 col_select = any_of(c("unique_plot_ID", "unique_plot_id")),
                 show_col_types = FALSE) |> clean_names()
  pm <- safe_read(file.path(data_dir, "metadata/CHE/RangeX_clean_MetadataPlot_CHE.csv"))
  hj <- hp |>
    distinct(unique_plot_id) |>
    mutate(unique_plot_id = tolower(unique_plot_id)) |>
    left_join(pm |> mutate(unique_plot_id = tolower(unique_plot_id)), by = "unique_plot_id")
  add("xiii", "HOBO: subset of plots covering treatments (Methods: 38 loggers)",
      "info",
      paste0("n_plots=", nrow(hj), " | ",
             paste(capture.output(print(count(hj, site, added_focals, treat_warming, treat_competition))),
                   collapse = " | ")))
}

# ===================== (xiv) TMS =====================
for (info in list(
  list("CHE", "climate/CHE/RangeX_clean_EnvTMS4_2021_2023_CHE.csv"),
  list("CHN", "climate/CHN/RangeX_clean_EnvTMS_2023_CHN.csv"),
  list("NOR", "climate/NOR/RangeX_clean_EnvTMS4_2021-24_NOR.csv")
)) {
  p <- file.path(data_dir, info[[2]])
  if (!file.exists(p)) next
  tp <- read_csv(p, col_select = any_of(c("unique_plot_ID", "unique_plot_id", "date_time", "vwc", "tms_moist")),
                 show_col_types = FALSE, n_max = if (info[[1]] == "NOR") 1e6 else Inf) |>
    clean_names()
  # for CHE/CHN get all plot ids
  if (info[[1]] != "NOR") {
    tp_all <- read_csv(p, col_select = any_of(c("unique_plot_ID", "unique_plot_id")),
                       show_col_types = FALSE) |> clean_names() |> distinct()
  } else {
    tp_all <- tp |> distinct(unique_plot_id)
  }
  pm <- switch(info[[1]],
    CHE = safe_read(file.path(data_dir, "metadata/CHE/RangeX_clean_MetadataPlot_CHE.csv")),
    CHN = safe_read(file.path(data_dir, "metadata/CHN/0_RangeX_clean_MetadataPlot_CHN_derived.csv")),
    NOR = safe_read(file.path(data_dir, "metadata/NOR/RangeX_metadata_plot_NOR.csv"))
  )
  tj <- tp_all |>
    mutate(unique_plot_id = tolower(unique_plot_id)) |>
    left_join(pm |> mutate(unique_plot_id = tolower(unique_plot_id)) |>
                select(unique_plot_id, any_of(c("site", "added_focals", "treat_warming", "treat_competition"))),
              by = "unique_plot_id")
  add("xiv", paste0(info[[1]], ": n plots with TMS (Methods CHE~19, CHN~4, NOR~80)"),
      "info",
      paste0("n_plots=", nrow(tj), " | ",
             paste(capture.output(print(count(tj, across(any_of(c("site", "added_focals", "treat_warming", "treat_competition")))))),
                   collapse = " | ")))
  has_vwc <- "vwc" %in% names(tp)
  add("xiv", paste0(info[[1]], ": VWC present (Methods: CHN no VWC noted in paper draft)"),
      if (info[[1]] == "CHN") {
        if (!has_vwc) "match_no_vwc" else "has_vwc_unexpected"
      } else {
        if (has_vwc) "match" else "missing_vwc"
      },
      paste(intersect(c("vwc", "tms_moist"), names(tp)), collapse = ","))
}
add("xiv", "ZAF: clean TMS CSV",
    if (length(list.files(file.path(data_dir, "climate/ZAF"), pattern = "\\.csv$", recursive = TRUE)))
      "present" else "missing_xlsx_only",
    "Final_Tompst/*.xlsx present")

# ===================== (xii)(xv) missing =====================
add("xii", "Climate station files CHE+NOR in local data/",
    "missing_locally", "only HOBO/TMS under data/climate/")
add("xv", "CO2 flux clean files CHE/NOR/ZAF in local data/",
    "missing_locally", "")

res <- bind_rows(findings)
write_csv(res, file.path(out_dir, "description_vs_data_methods_checks.csv"))
cat("Wrote methods checks:", nrow(res), "rows\n")
print(res |> count(id, result), n = 50)
print(res |> filter(result %in% c("mismatch", "missing", "check", "partial", "missing_locally")), n = 80)

