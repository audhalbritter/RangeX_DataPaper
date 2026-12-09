---
title: "OSF Data Consistency Audit — Phase 1"
date: last-modified
format:
  html:
    embed-resources: true
    toc: true
    toc-depth: 3
    number-sections: false
    theme: cosmo
    code-fold: false
execute:
  echo: false
---

Generated: 2026-09-17 10:09:12 CEST

**Mode: report only.** No OSF files, clean datasets, or cleaning scripts were modified.

OSF project: [bg2mu](https://osf.io/bg2mu/overview)

Cells show **clean / raw** file presence. `NA` = dataset not expected for that region (Table 1).
`—` = expected but missing on OSF.

## Data availability (all regions)

| ID | Dataset | CHE | CHN | NOR | ZAF |
|----|---------|-----|-----|-----|-----|
| 0 | Metadata | clean / raw | clean / — | clean / raw | clean / raw |
| i | Survival | clean / raw | clean / — | clean / — | clean / — |
| ii | Initial planting size | clean / raw | clean / — | NA | — / — |
| iii | Yearly/repeated demographics | clean / raw | clean / raw | clean / raw | clean / raw |
| iv | Plant functional leaf traits | clean / raw | clean / — | clean / raw | NA |
| v | Root traits | clean / raw | NA | NA | NA |
| vi | Aboveground biomass | clean / raw | NA | — / — | NA |
| vii | Plant species community composition | clean / raw | clean / — | clean / raw | clean / raw |
| viii | Germination rate | clean / raw | NA | NA | NA |
| ix | Aboveground seedling biomass and traits | clean / raw | NA | NA | NA |
| x | Phenology | clean / raw | NA | clean / raw | NA |
| xi | Seeds number and mass | clean / raw | NA | clean / raw | NA |
| xii | Climate (climate station) | — / — | NA | clean / raw | NA |
| xiii | Soil temperature (HOBO) | clean / raw | NA | NA | NA |
| xiv | Microclimate (TMS4) | clean / raw | clean / — | clean / raw | clean / raw |
| xv | Ecosystem CO2 fluxes | clean / raw | NA | clean / raw | clean / raw |

CSV: `reports/data_availability_by_region.csv`

## Cleaning code availability (all regions)

Status: `available` / `partial` / `missing` / `NA` (dataset not in that region).
Scripts were not executed in this phase — this is presence in the git repo only.

| ID | Dataset | CHE | CHN | NOR | ZAF |
|----|---------|-----|-----|-----|-----|
| 0 | Metadata | partial | missing | missing | available |
| i | Survival | available | missing | missing | missing |
| ii | Initial planting size | available | missing | NA | missing |
| iii | Yearly/repeated demographics | available | missing | partial | partial |
| iv | Plant functional leaf traits | available | missing | missing | NA |
| v | Root traits | available | NA | NA | NA |
| vi | Aboveground biomass | available | NA | missing | NA |
| vii | Plant species community composition | available | missing | missing | partial |
| viii | Germination rate | available | NA | NA | NA |
| ix | Aboveground seedling biomass and traits | available | NA | NA | NA |
| x | Phenology | available | NA | missing | NA |
| xi | Seeds number and mass | available | NA | missing | NA |
| xii | Climate (climate station) | missing | NA | missing | NA |
| xiii | Soil temperature (HOBO) | missing | NA | NA | NA |
| xiv | Microclimate (TMS4) | available | missing | missing | missing |
| xv | Ecosystem CO2 fluxes | missing | NA | missing | missing |

CSV: `reports/code_availability_by_region.csv`

## Naming (all regions)

Preferred clean pattern:

```
[roman]_RangeX_clean_<DatasetName>_<years>_<REGION>.csv
```

Example: `i_RangeX_clean_Survival_2021_2023_CHE.csv`

### Preferred dataset name tokens

| ID | Preferred token |
|----|-----------------|
| 0 | `Metadata` |
| i | `Survival` |
| ii | `InitialSize` |
| iii | `YearlyDemographics` |
| iv | `LeafTraits` |
| v | `RootTraits` |
| vi | `FocalBiomass` |
| vii | `VegSurvey` |
| viii | `RateGermination` |
| ix | `SeedlingBiomass` |
| x | `Phenology` |
| xi | `SeedTraits` |
| xii | `ClimateStation` |
| xiii | `EnvHOBO` |
| xiv | `EnvTMS` |
| xv | `carbonfluxes` |

### Checks across clean tabular files on OSF

- Files checked: **54**
- Starts with `RangeX_` (optional roman prefix allowed): **51** / 54
- Contains `clean` in the filename: **47** / 54
- Contains region code (CHE/CHN/NOR/ZAF) in the filename: **47** / 54
- Contains year(s) (`20xx` or abbreviated year runs): **42** / 54
- Contains expected dataset name token: **51** / 54
- Has roman-numeral prefix (`i_`, `ii_`, …): **1** / 54
- Matches preferred pattern overall: **38** / 54

### Dataset name tokens used (by dataset)

| ID | Preferred | Files with token | Files with year | Token variants found |
|----|-----------|-----------------:|----------------:|----------------------|
| 0 | `Metadata` | 9/9 | 0/9 | Metadata |
| i | `Survival` | 4/4 | 4/4 | Survival |
| ii | `InitialSize` | 2/2 | 2/2 | InitialSize |
| iii | `YearlyDemographics` | 4/4 | 4/4 | YearlyDemographics |
| iv | `LeafTraits` | 3/3 | 3/3 | LeafTraits |
| ix | `SeedlingBiomass` | 1/1 | 1/1 | SeedlingBiomass |
| v | `RootTraits` | 1/1 | 1/1 | RootTraits |
| vi | `FocalBiomass` | 1/1 | 1/1 | FocalBiomass |
| vii | `VegSurvey` | 5/5 | 5/5 | community, VegSurvey |
| viii | `RateGermination` | 1/1 | 1/1 | RateGermination |
| x | `Phenology` | 2/2 | 2/2 | Phenology |
| xi | `SeedTraits` | 2/2 | 2/2 | seeds, SeedTraits |
| xii | `ClimateStation` | 9/9 | 9/9 | climate_station, ClimateStation |
| xiii | `EnvHOBO` | 1/1 | 1/1 | EnvHOBO |
| xiv | `EnvTMS` | 3/6 | 6/6 | EnvTMS, EnvTMS4 |

### Findings

- **Roman prefixes are almost never used** (only Survival for CHE currently uses `i_`).
- **Most clean files start with `RangeX_` and include `clean`.**
- **Years:** most focal datasets include `20xx` year(s). Metadata often has **no year** (may be intentional). NOR veg survey uses abbreviated years (`21_22_23`). ZAF Tompst dumps use year-only names (`d_2022.xlsx`).
- **Dataset name consistency:** core names like `Survival`, `YearlyDemographics`, `InitialSize` are shared. Inconsistencies include `LeafTraits` vs `Leaftraits`, `SeedTraits` vs `seeds`, `VegSurveyGeneral` vs `community`, `EnvTMS4` vs `EnvTMS`, and climate files mixing `climate_station` and `EnvClimateStation`.

#### Inconsistent dataset name tokens across files

- `vii` (preferred `VegSurvey`): community / VegSurvey
- `xi` (preferred `SeedTraits`): seeds / SeedTraits

#### Missing preferred/alias dataset name token

- `ZAF` / `xiv` (expected ~`EnvTMS`): `d_2024.xlsx`
- `ZAF` / `xiv` (expected ~`EnvTMS`): `d_2022.xlsx`
- `ZAF` / `xiv` (expected ~`EnvTMS`): `d_2023.xlsx`

#### Missing year(s) in filename

- `CHN` / `0`: `RangeX_clean_MetadataPlot_CHN.csv`
- `CHN` / `0`: `RangeX_clean_MetadataFocal_CHN.csv`
- `CHE` / `0`: `RangeX_clean_MetadataPlot_CHE.csv`
- `CHE` / `0`: `RangeX_clean_MetadataFocal_CHE.csv`
- `NOR` / `0`: `RangeX_metadata_focal_NOR.csv`
- `NOR` / `0`: `RangeX_metadata_plot_NOR.csv`
- `ZAF` / `0`: `RangeX_PlotMetadata_ZAF_clean.csv`
- `ZAF` / `0`: `RangeX_FocalMetadata_ZAF_clean.csv`
- `ZAF` / `0`: `RangeX_metadata_focal_ZAF.csv`
- `?` / `0`: `RangeX_metadata_plot_carbonfluxes.xlsx`
- `?` / `xv`: `RangeX_clean_soil_measurements_carbonfluxes.xlsx`
- `?` / `xv`: `RangeX_clean_carbonfluxes.xlsx`

#### Does not start with RangeX_ (after optional roman prefix)

- `ZAF`: `d_2024.xlsx`
- `ZAF`: `d_2022.xlsx`
- `ZAF`: `d_2023.xlsx`

#### Missing `clean` in filename

- `ZAF`: `d_2024.xlsx`
- `ZAF`: `d_2022.xlsx`
- `ZAF`: `d_2023.xlsx`
- `NOR`: `RangeX_metadata_focal_NOR.csv`
- `NOR`: `RangeX_metadata_plot_NOR.csv`
- `ZAF`: `RangeX_metadata_focal_ZAF.csv`
- `?`: `RangeX_metadata_plot_carbonfluxes.xlsx`

#### Missing region code in filename

- `ZAF`: `RangeX_ZAR_clean_community_2022-2023.csv`
- `ZAF`: `d_2024.xlsx`
- `ZAF`: `d_2022.xlsx`
- `ZAF`: `d_2023.xlsx`

## Mergeability and ID links (local clean data)

Expected keys by level:

- **Site** (climate station): `region`, `site`, `date`/`date_time`
- **Plot community**: `region`, `site`, `block_id`, `plot_id`, `treat_warming`, `treat_competition`, `added_focals`, `unique_plot_id`, `date`
- **Plot sensors** (HOBO, TMS, carbon fluxes): `unique_plot_id`, `date`/`date_time`
- **Focal measurements**: `unique_plant_id`, `species`, `date` (design columns come from focal metadata via the plant ID)
- **Focal metadata**: originals (`block_id_original`, `plot_id_original`, `position_id_original`) + harmonised (`block_id`, `position_id`, treatments, `unique_plot_id`, `unique_plant_id`, `species`, `functional_group`, `ind_number`, `date_planting`)
- **Plot metadata**: originals + harmonised block/plot, treatments, `unique_plot_id`

Per-file columns: **Missing variables** = expected keys absent in that file; **Name differences** = column set differs from other regions for the same dataset; **Value / content issues** = ID values that do not link to metadata, or categorical spellings outside the shared vocabulary (`site` hi/lo, `treat_warming` ambi/warm, `treat_competition` bare/vege, `added_focals` nf/wf).

#### `0` — Metadata (focal_plot)

- Overall: **incomplete** — 8 file(s) in CHE, CHN, NOR, ZAF

| Region | File | Status | Missing variables | Name differences | Value / content issues |
|--------|------|--------|-------------------|------------------|------------------------|
| CHE | `RangeX_clean_MetadataFocal_CHE.csv` | complete | — | — | — |
| CHE | `RangeX_clean_MetadataPlot_CHE.csv` | complete | — | — | — |
| CHN | `RangeX_clean_MetadataFocal_CHN.csv` | complete | — | — | — |
| CHN | `RangeX_clean_MetadataPlot_CHN.csv` | complete | — | — | — |
| ZAF | `RangeX_FocalMetadata_ZAF_clean.csv` | incomplete | functional_group, ind_number, date | missing vs other regions: date_planting, functional_group, ind_number; extra vs other regions: unique_position_id, plant_id_original, planting_date | — |
| ZAF | `RangeX_PlotMetadata_ZAF_clean.csv` | complete | — | — | — |
| NOR | `RangeX_metadata_focal_NOR.csv` | complete | — | — | — |
| NOR | `RangeX_metadata_plot_NOR.csv` | complete | — | — | — |

#### `i` — Survival (focal)

- Overall: **incomplete** — 4 file(s) in CHE, CHN, NOR, ZAF

| Region | File | Status | Missing variables | Name differences | Value / content issues |
|--------|------|--------|-------------------|------------------|------------------------|
| CHE | `RangeX_clean_Survival_2021_2023_CHE.csv` | complete | — | — | — |
| CHN | `RangeX_clean_Survival_2021_2022_2023_CHN.csv` | complete | — | missing vs other regions: value, variable; extra vs other regions: survival | — |
| NOR | `RangeX_clean_Survival_2021_2022_2023_NOR.csv` | complete | — | — | unique_plant_id matches metadata only after dropping trailing .ind |
| ZAF | `RangeX_clean_Survival_2021_2022_2023_2024_ZAF.csv` | incomplete | — | — | 22 unique_plant_id value(s) not in focal metadata |

Class mismatches for key columns across regions:

| Column | Class by region |
|--------|-----------------|
| `date` | CHE: date; CHN: date-like character; NOR: date; ZAF: date |

#### `ii` — Initial planting size (focal)

- Overall: **incomplete** — 3 file(s) in CHE, CHN, ZAF

| Region | File | Status | Missing variables | Name differences | Value / content issues |
|--------|------|--------|-------------------|------------------|------------------------|
| CHE | `RangeX_clean_InitialSize_2021_CHE.csv` | complete | — | missing vs other regions: stem_diameter | — |
| CHN | `RangeX_clean_InitialSize_2021_CHN.csv` | complete | — | extra vs other regions: country, leaf_width; `region` stored as `Country`/`country` | — |
| ZAF | `RangeX_clean_InitialSize_2021_ZAF.csv` | incomplete | — | — | 22 unique_plant_id value(s) not in focal metadata |

Class mismatches for key columns across regions:

| Column | Class by region |
|--------|-----------------|
| `date` | CHE: date; CHN: date-like character; ZAF: date |

#### `iii` — Yearly/repeated demographics (focal)

- Overall: **incomplete** — 4 file(s) in CHE, CHN, NOR, ZAF

| Region | File | Status | Missing variables | Name differences | Value / content issues |
|--------|------|--------|-------------------|------------------|------------------------|
| CHE | `RangeX_clean_YearlyDemographics_2021_2023_CHE.csv` | complete | — | missing vs other regions: height_total; extra vs other regions: height_nathan, number_leafclusters | — |
| CHN | `RangeX_clean_YearlyDemographics_2021_2022_2023_CHN.csv` | complete | — | — | — |
| NOR | `RangeX_clean_YearlyDemographics_2021_2022_2023_NOR.csv` | complete | — | — | unique_plant_id matches metadata only after dropping trailing .ind |
| ZAF | `RangeX_clean_YearlyDemographics_2021_2022_2023_2024_ZAF.csv` | incomplete | — | — | 22 unique_plant_id value(s) not in focal metadata |

Class mismatches for key columns across regions:

| Column | Class by region |
|--------|-----------------|
| `date` | CHE: date; CHN: date-like character; NOR: date; ZAF: date |

#### `iv` — Plant functional leaf traits (focal)

- Overall: **complete** — 3 file(s) in CHE, CHN, NOR

| Region | File | Status | Missing variables | Name differences | Value / content issues |
|--------|------|--------|-------------------|------------------|------------------------|
| CHE | `RangeX_clean_LeafTraits_2022_2023_CHE.csv` | complete | — | — | — |
| CHN | `RangeX_clean_Leaftraits_2021_2022_2023_CHN.csv` | complete | — | missing vs other regions: c_n, c13, date_collection, dry_mass, leaf_thickness, sto_density_bot, sto_density_top, wet_mass; extra vs other regions: site, year, collector | — |
| NOR | `RangeX_clean_LeafTraits_2023_NOR.csv` | complete | — | — | unique_plant_id matches metadata only after dropping trailing .ind |

Class mismatches for key columns across regions:

| Column | Class by region |
|--------|-----------------|
| `date` | CHE: date; CHN: numeric; NOR: date |

#### `v` — Root traits (focal)

- Overall: **complete** — 1 file(s) in CHE

| Region | File | Status | Missing variables | Name differences | Value / content issues |
|--------|------|--------|-------------------|------------------|------------------------|
| CHE | `RangeX_clean_RootTraits_2023_CHE.csv` | complete | — | — | — |

#### `vi` — Aboveground biomass (focal)

- Overall: **complete** — 1 file(s) in CHE

| Region | File | Status | Missing variables | Name differences | Value / content issues |
|--------|------|--------|-------------------|------------------|------------------------|
| CHE | `RangeX_clean_FocalBiomass_2023_CHE.csv` | complete | — | — | — |

#### `vii` — Plant species community composition (plot)

- Overall: **incomplete** — 5 file(s) in CHE, CHN, NOR, ZAF

| Region | File | Status | Missing variables | Name differences | Value / content issues |
|--------|------|--------|-------------------|------------------|------------------------|
| CHE | `RangeX_clean_VegSurveyGeneral_2021_2023_CHE.csv` | incomplete | region, site, block_id, plot_id, treat_warming, treat_competition, added_focals | — | — |
| CHN | `RangeX_clean_VegSurveyGeneral_2022_2024_CHN.csv` | incomplete | region, site, block_id, plot_id, treat_warming, treat_competition, added_focals | extra vs other regions: mean_height_cm | — |
| NOR | `RangeX_clean_VegSurveyGeneral_21_22_23_NOR.csv` | incomplete | region, site, block_id, plot_id, treat_warming, treat_competition, added_focals | — | — |
| NOR | `RangeX_clean_VegSurveyNOR_21_22_23_NOR.csv` | incomplete | region, site, block_id, plot_id, treat_warming, treat_competition, added_focals | missing vs other regions: only_focals; extra vs other regions: subplot, reproductive_capacity | — |
| ZAF | `RangeX_ZAR_clean_community_2022-2023.csv` | complete | — | missing vs other regions: collector, date_measurement, only_focals; extra vs other regions: year, month, region, site, block_id, plot_id, treat_warming, treat_competition, added_focals, group, remark | — |

Class mismatches for key columns across regions:

| Column | Class by region |
|--------|-----------------|
| `date` | CHE: date; CHN: character; NOR: date; ZAF: numeric |

#### `viii` — Germination rate (focal)

- Overall: **complete** — 1 file(s) in CHE

| Region | File | Status | Missing variables | Name differences | Value / content issues |
|--------|------|--------|-------------------|------------------|------------------------|
| CHE | `RangeX_clean_RateGermination_2022_2023_CHE.csv` | complete | — | — | — |

#### `ix` — Aboveground seedling biomass and traits (focal)

- Overall: **complete** — 1 file(s) in CHE

| Region | File | Status | Missing variables | Name differences | Value / content issues |
|--------|------|--------|-------------------|------------------|------------------------|
| CHE | `RangeX_clean_SeedlingBiomass_2023_2024_CHE.csv` | complete | — | — | — |

#### `x` — Phenology (focal)

- Overall: **complete** — 2 file(s) in CHE, NOR

| Region | File | Status | Missing variables | Name differences | Value / content issues |
|--------|------|--------|-------------------|------------------|------------------------|
| CHE | `RangeX_clean_Phenology_2022_CHE.csv` | complete | — | — | — |
| NOR | `RangeX_clean_Phenology_2023_NOR.csv` | complete | — | — | unique_plant_id matches metadata only after dropping trailing .ind |

#### `xi` — Seeds number and mass (focal)

- Overall: **complete** — 2 file(s) in CHE, NOR

| Region | File | Status | Missing variables | Name differences | Value / content issues |
|--------|------|--------|-------------------|------------------|------------------------|
| CHE | `RangeX_clean_SeedTraits_2022_CHE.csv` | complete | — | — | — |
| NOR | `RangeX_clean_seeds_2023_NOR.csv` | complete | — | — | unique_plant_id matches metadata only after dropping trailing .ind |

#### `xii` — Climate (climate station) (site)

- No local clean file to check (No local clean file available to check mergeability.).

#### `xiii` — Soil temperature (HOBO) (plot)

- Overall: **complete** — 1 file(s) in CHE

| Region | File | Status | Missing variables | Name differences | Value / content issues |
|--------|------|--------|-------------------|------------------|------------------------|
| CHE | `RangeX_clean_EnvHOBO_2021_2023_CHE.csv` | complete | — | — | — |

#### `xiv` — Microclimate (TMS4) (plot)

- Overall: **complete** — 3 file(s) in CHE, CHN, NOR

| Region | File | Status | Missing variables | Name differences | Value / content issues |
|--------|------|--------|-------------------|------------------|------------------------|
| CHE | `RangeX_clean_EnvTMS4_2021_2023_CHE.csv` | complete | — | — | — |
| CHN | `RangeX_clean_EnvTMS_2023_CHN.csv` | complete | — | missing vs other regions: vwc | — |
| NOR | `RangeX_clean_EnvTMS4_2021-24_NOR.csv` | complete | — | — | — |

#### `xv` — Ecosystem CO2 fluxes (plot)

- No local clean file to check (No local clean file available to check mergeability.).

### Metadata consistency (mismatches only)

All metadata columns were compared across regions. Only differences are listed.

#### Class mismatches

| Role | Column | Class by region |
|------|--------|-----------------|
| metadata_focal | `block_id` | CHE: character; CHN: numeric; NOR: numeric; ZAF: character |
| metadata_focal | `date_planting` | CHE: date; CHN: date-like character; NOR: date |
| metadata_focal | `plot_id_original` | CHE: numeric; CHN: numeric; NOR: character; ZAF: numeric |
| metadata_focal | `position_id` | CHE: character; CHN: numeric; NOR: numeric; ZAF: character |
| metadata_focal | `position_id_original` | CHE: numeric; CHN: numeric; NOR: character; ZAF: numeric |
| metadata_plot | `block_id` | CHE: character; CHN: numeric; NOR: numeric; ZAF: character |
| metadata_plot | `plot_id_original` | CHE: numeric; CHN: numeric; NOR: character; ZAF: numeric |

#### Harmonised `block_id` coding

Regions do not use the same style:

- CHE: zero-padded (01, 02, …) (`01, 02, 03, 04, 05, 06, 07, 08, 09, 10`)
- CHN: unpadded (1, 2, …) (`1, 2, 3, 4, 5`)
- ZAF: zero-padded (01, 02, …) (`01, 02, 03, 04, 05, 06, 07, 08, 09, 10`)
- NOR: unpadded (1, 2, …) (`1, 10, 2, 3, 4, 5, 6, 7, 8, 9`)

#### `functional_group` (focal metadata)

- CHE: `forb, graminoid, legume`
- CHN: `forb, geophyte`
- ZAF: **missing**
- NOR: `forb, graminoid, legume`

## Deferred

- Paper data dictionaries vs clean columns (Phase 2)
- Paper narrative claims vs data (Phase 2)

## Supporting files

- `reports/osf_consistency_phase1.html` (self-contained, shareable)
- `reports/expected_datasets_table1.csv`
- `reports/osf_inventory.csv`
- `reports/presence_matrix.csv`
- `reports/data_availability_by_region.csv`
- `reports/code_availability_by_region.csv`
- `reports/cleaning_code_matrix.csv`
- `reports/naming_dataset_tokens.csv`
- `reports/mergeability_by_dataset.csv`
- `reports/mergeability_by_file.csv`
- `reports/metadata_class_mismatches.csv`
- `reports/metadata_value_mismatches.csv`
- `reports/metadata_block_id_styles.csv`
- `reports/schema_types.csv`
- `reports/issues.csv`

