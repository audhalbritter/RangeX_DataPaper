---
title: "OSF Consistency Audit — Phase 2: Data dictionaries"
format:
  html:
    embed-resources: true
    toc: true
    toc-depth: 2
    theme: cosmo
---

Generated: 2026-10-09 14:33:36 CEST

Complete dictionaries were **remade from clean data** in `data/` and saved to [`dictionaries_from_data.xlsx`](dictionaries_from_data.xlsx) (one sheet per dictionary).

`variable_type` and `range_or_levels` always come from the data. `description`, `units`, and `how_measured` are filled from the paper when the variable exists there.

Linking / design variables are only in the metadata dictionary sheet.

Below: for each dictionary, whether each variable is in the **clean data** and/or the **paper** dictionary.

**Regions** = which country file(s) contain the column (may still be all-NA).

## `0` — Metadata / linking variables

| Variable | Clean data | Paper | Regions | Note |
|----------|:----------:|:-----:|---------|------|
| `added_focals` | ✓ | ✓ | CHE, CHN, NOR |  |
| `block_id` | ✓ | ✓ | CHE, CHN, NOR |  |
| `block_id_original` | ✓ | ✓ | CHE, CHN, NOR |  |
| `block_number` | ✓ | — | CHE | in clean data only (CHE) |
| `comment` | ✓ | — | CHE | in clean data only (CHE) |
| `country` | ✓ | — | CHE | in clean data only (CHE) |
| `date_planting` | ✓ | ✓ | CHE, CHN, NOR |  |
| `functional_group` | ✓ | ✓ | CHE, CHN, NOR |  |
| `ind_number` | ✓ | ✓ | CHE, CHN, NOR |  |
| `plant_id` | ✓ | — | CHE | in clean data only (CHE) |
| `planting_date` | ✓ | — | CHE | in clean data only (CHE) |
| `plot_id_original` | ✓ | ✓ | CHE, CHN, NOR |  |
| `plot_number` | ✓ | — | CHE | in clean data only (CHE) |
| `position` | ✓ | — | CHE | in clean data only (CHE) |
| `position_id` | ✓ | ✓ | CHE, CHN, NOR |  |
| `position_id_original` | ✓ | ✓ | CHE, CHN, NOR |  |
| `region` | ✓ | ✓ | CHE, CHN, NOR |  |
| `site` | ✓ | ✓ | CHE, CHN, NOR |  |
| `species` | ✓ | ✓ | CHE, CHN, NOR |  |
| `treat_competition` | ✓ | ✓ | CHE, CHN, NOR |  |
| `treat_warming` | ✓ | ✓ | CHE, CHN, NOR |  |
| `unique_plant_id` | ✓ | ✓ | CHE, CHN, NOR |  |
| `unique_plot_id` | ✓ | ✓ | CHE, CHN, NOR |  |

## `i` — Survival

| Variable | Clean data | Paper | Regions | Note |
|----------|:----------:|:-----:|---------|------|
| `collector` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `date_measurement` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `date_planting` | ✓ | ✓ | CHE, CHN, NOR, ZAF | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `species` | ✓ | ✓ | CHE, CHN, NOR, ZAF | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `survival` | ✓ | — | CHN | in clean data only (CHN) |
| `unique_plant_id` | ✓ | ✓ | CHE, CHN, NOR, ZAF | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `value` | ✓ | ✓ | CHE, NOR, ZAF |  |
| `variable` | ✓ | ✓ | CHE, NOR, ZAF |  |

## `ii` — Initial planting size

| Variable | Clean data | Paper | Regions | Note |
|----------|:----------:|:-----:|---------|------|
| `collector` | ✓ | ✓ | CHE, CHN, ZAF |  |
| `country` | ✓ | — | CHN | in clean data only (CHN) |
| `date_measurement` | ✓ | ✓ | CHE, CHN, ZAF |  |
| `date_planting` | ✓ | ✓ | CHE, CHN, ZAF | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `functional_group` | ✓ | ✓ | CHE, CHN, ZAF | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `height_vegetative_str` | ✓ | ✓ | CHE, CHN, ZAF |  |
| `ind_number` | ✓ | ✓ | CHE, CHN, ZAF | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `leaf_length1` | ✓ | ✓ | CHE, CHN, ZAF |  |
| `leaf_length2` | ✓ | ✓ | CHE, CHN, ZAF |  |
| `leaf_length3` | ✓ | ✓ | CHE, CHN, ZAF |  |
| `leaf_width` | ✓ | ✓ | CHN |  |
| `number_leaves` | ✓ | ✓ | CHE, CHN, ZAF |  |
| `species` | ✓ | ✓ | CHE, CHN, ZAF | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `stem_diameter` | ✓ | ✓ | CHN, ZAF |  |
| `unique_plant_id` | ✓ | ✓ | CHE, CHN, ZAF | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `vegetative_width` | ✓ | ✓ | CHE, CHN, ZAF |  |

## `iii` — Yearly/repeated demographics

| Variable | Clean data | Paper | Regions | Note |
|----------|:----------:|:-----:|---------|------|
| `collector` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `date_measurement` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `date_planting` | ✓ | ✓ | CHE, CHN, NOR, ZAF | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `functional_group` | ✓ | ✓ | CHE, CHN, NOR, ZAF | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `height_nathan` | ✓ | — | CHE | in clean data only (CHE; column present but all NA) |
| `height_reproductive` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `height_reproductive_str` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `height_total` | ✓ | ✓ | CHN, NOR, ZAF |  |
| `height_vegetative` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `height_vegetative_str` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `herbivory` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `leaf_length1` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `leaf_length2` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `leaf_length3` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `leaf_width` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `mean_inflorescence_size` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `number_branches` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `number_flowers` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `number_leafclusters` | ✓ | — | CHE | in clean data only (CHE; column present but all NA) |
| `number_leaves` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `number_tillers` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `petiole_length` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `species` | ✓ | ✓ | CHE, CHN, NOR, ZAF | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `stem_diameter` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `survival` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |
| `unique_plant_id` | ✓ | ✓ | CHE, CHN, NOR, ZAF | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `vegetative_width` | ✓ | ✓ | CHE, CHN, NOR, ZAF |  |

## `iv` — Plant functional leaf traits

| Variable | Clean data | Paper | Regions | Note |
|----------|:----------:|:-----:|---------|------|
| `c_n` | ✓ | — | CHE, NOR | in clean data only (CHE, NOR; column present but all NA) |
| `c13` | ✓ | — | CHE, NOR | in clean data only (CHE, NOR; column present but all NA) |
| `collector` | ✓ | ✓ | CHN |  |
| `date_collection` | ✓ | ✓ | CHE, NOR |  |
| `dry_mass` | ✓ | ✓ | CHE, NOR |  |
| `functional_group` | — | ✓ | — | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `ldmc` | ✓ | ✓ | CHE, CHN, NOR |  |
| `leaf_area` | ✓ | ✓ | CHE, CHN, NOR |  |
| `leaf_thickness` | ✓ | ✓ | CHE, NOR |  |
| `site` | ✓ | — | CHN | linking variable in clean data (covered by metadata dictionary) |
| `sla` | ✓ | ✓ | CHE, CHN, NOR |  |
| `species` | ✓ | ✓ | CHE, CHN, NOR | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `sto_density_bot` | ✓ | — | CHE, NOR | in clean data only (CHE, NOR) |
| `sto_density_top` | ✓ | — | CHE, NOR | in clean data only (CHE, NOR) |
| `stomatal_density_bottom` | — | ✓ | — | in paper only |
| `stomatal_density_top` | — | ✓ | — | in paper only |
| `unique_plant_id` | ✓ | ✓ | CHE, CHN, NOR | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `wet_mass` | ✓ | ✓ | CHE, NOR |  |
| `year` | ✓ | — | CHN | in clean data only (CHN) |

## `v` — Root traits

| Variable | Clean data | Paper | Regions | Note |
|----------|:----------:|:-----:|---------|------|
| `date_collection` | ✓ | ✓ | CHE |  |
| `dia_sample_fine` | ✓ | ✓ | CHE |  |
| `dry_mass_complete` | ✓ | ✓ | CHE |  |
| `dry_mass_sample_fine` | ✓ | ✓ | CHE |  |
| `fineroot_density` | ✓ | ✓ | CHE |  |
| `fineroot_prop` | ✓ | ✓ | CHE |  |
| `length_sample_fine` | ✓ | ✓ | CHE |  |
| `length_sample_total` | ✓ | ✓ | CHE |  |
| `parea_sample_fine` | ✓ | ✓ | CHE |  |
| `sarea_sample_fine` | ✓ | ✓ | CHE |  |
| `species` | ✓ | ✓ | CHE | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `srl` | ✓ | ✓ | CHE |  |
| `unique_plant_id` | ✓ | ✓ | CHE | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `vol_sample_fine` | ✓ | ✓ | CHE |  |

## `vi` — Aboveground biomass

| Variable | Clean data | Paper | Regions | Note |
|----------|:----------:|:-----:|---------|------|
| `date_collection` | ✓ | ✓ | CHE |  |
| `dry_mass` | ✓ | ✓ | CHE |  |
| `species` | ✓ | ✓ | CHE | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `unique_plant_id` | ✓ | ✓ | CHE | linking variable (omit from this dataset dictionary; see metadata sheet) |

## `vii` — Plant species community composition (VegSurveyGeneral)

| Variable | Clean data | Paper | Regions | Note |
|----------|:----------:|:-----:|---------|------|
| `added_focals` | ✓ | — | ZAF | linking variable in clean data (covered by metadata dictionary) |
| `block_id` | ✓ | — | ZAF | linking variable in clean data (covered by metadata dictionary) |
| `collector` | ✓ | — | CHE, CHN, NOR | in clean data only (CHE, CHN, NOR) |
| `cover` | ✓ | — | CHE, CHN, NOR, ZAF | in clean data only (CHE, CHN, NOR, ZAF) |
| `date_measurement` | ✓ | — | CHE, CHN, NOR | in clean data only (CHE, CHN, NOR) |
| `group` | ✓ | — | ZAF | in clean data only (ZAF) |
| `mean_height_cm` | ✓ | — | CHN | in clean data only (CHN) |
| `month` | ✓ | — | ZAF | in clean data only (ZAF) |
| `only_focals` | ✓ | — | CHE, CHN, NOR | in clean data only (CHE, CHN, NOR) |
| `plot_id` | ✓ | — | ZAF | linking variable in clean data (covered by metadata dictionary) |
| `region` | ✓ | — | ZAF | linking variable in clean data (covered by metadata dictionary) |
| `remark` | ✓ | — | ZAF | in clean data only (ZAF) |
| `site` | ✓ | — | ZAF | linking variable in clean data (covered by metadata dictionary) |
| `species` | ✓ | — | CHE, CHN, NOR, ZAF | linking variable in clean data (covered by metadata dictionary) |
| `treat_competition` | ✓ | — | ZAF | linking variable in clean data (covered by metadata dictionary) |
| `treat_warming` | ✓ | — | ZAF | linking variable in clean data (covered by metadata dictionary) |
| `unique_plot_id` | ✓ | — | CHE, CHN, NOR, ZAF | linking variable in clean data (covered by metadata dictionary) |
| `year` | ✓ | — | ZAF | in clean data only (ZAF) |

## `vii_nor` — Plant species community composition (VegSurveyNOR)

| Variable | Clean data | Paper | Regions | Note |
|----------|:----------:|:-----:|---------|------|
| `collector` | ✓ | ✓ | NOR |  |
| `cover` | ✓ | ✓ | NOR |  |
| `date_measurement` | ✓ | ✓ | NOR |  |
| `reproductive_capacity` | ✓ | ✓ | NOR |  |
| `species` | ✓ | ✓ | NOR | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `subplot` | ✓ | ✓ | NOR |  |
| `unique_plant_id` | — | ✓ | — | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `unique_plot_id` | ✓ | — | NOR | linking variable in clean data (covered by metadata dictionary) |

## `viii` — Germination rate

| Variable | Clean data | Paper | Regions | Note |
|----------|:----------:|:-----:|---------|------|
| `collector` | ✓ | ✓ | CHE |  |
| `date_measured` | — | ✓ | — | in paper only |
| `date_measurement` | ✓ | — | CHE | in clean data only (CHE) |
| `date_sowing` | ✓ | ✓ | CHE |  |
| `experiment` | ✓ | ✓ | CHE |  |
| `functional_group` | ✓ | ✓ | CHE | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `germination_position_id` | ✓ | ✓ | CHE |  |
| `mean_seedno` | ✓ | ✓ | CHE |  |
| `seed_origin` | ✓ | ✓ | CHE |  |
| `species` | ✓ | ✓ | CHE | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `value` | ✓ | ✓ | CHE |  |
| `variable` | ✓ | ✓ | CHE |  |

## `ix` — Aboveground seedling biomass and traits

| Variable | Clean data | Paper | Regions | Note |
|----------|:----------:|:-----:|---------|------|
| `collector` | ✓ | ✓ | CHE |  |
| `date_measurement` | ✓ | ✓ | CHE |  |
| `date_sowing` | ✓ | ✓ | CHE |  |
| `dry_mass` | ✓ | ✓ | CHE |  |
| `functional_group` | ✓ | ✓ | CHE | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `germination_position_id` | ✓ | ✓ | CHE |  |
| `germination_seedling_id` | ✓ | ✓ | CHE |  |
| `height_vegetative_str` | ✓ | ✓ | CHE |  |
| `leaf_length1` | ✓ | ✓ | CHE |  |
| `leaf_length2` | ✓ | ✓ | CHE |  |
| `leaf_length3` | ✓ | ✓ | CHE |  |
| `number_leaves` | ✓ | ✓ | CHE |  |
| `seed_origin` | ✓ | ✓ | CHE |  |
| `species` | ✓ | ✓ | CHE | linking variable (omit from this dataset dictionary; see metadata sheet) |

## `x` — Phenology

| Variable | Clean data | Paper | Regions | Note |
|----------|:----------:|:-----:|---------|------|
| `collector` | ✓ | ✓ | CHE, NOR |  |
| `date_measurement` | ✓ | ✓ | CHE, NOR |  |
| `phenology_stage` | ✓ | ✓ | CHE, NOR |  |
| `species` | ✓ | ✓ | CHE, NOR | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `unique_plant_id` | ✓ | ✓ | CHE, NOR | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `value` | ✓ | ✓ | CHE, NOR |  |

## `xi` — Seeds number and mass

| Variable | Clean data | Paper | Regions | Note |
|----------|:----------:|:-----:|---------|------|
| `counter` | ✓ | ✓ | CHE, NOR |  |
| `date_collection` | ✓ | ✓ | CHE, NOR |  |
| `inflorescence_size` | ✓ | ✓ | CHE, NOR |  |
| `no_seeds` | ✓ | ✓ | CHE, NOR |  |
| `seedweight` | ✓ | ✓ | CHE, NOR |  |
| `species` | ✓ | ✓ | CHE, NOR | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `unique_plant_id` | ✓ | ✓ | CHE, NOR | linking variable (omit from this dataset dictionary; see metadata sheet) |

## `xii` — Climate (climate station)

No local clean data for this dataset. Paper dictionary has 9 variable(s).

| Variable | Clean data | Paper | Regions | Note |
|----------|:----------:|:-----:|---------|------|
| `air_temp_avg` | — | ✓ | — | in paper only |
| `date_time` | — | ✓ | — | in paper only |
| `humidity_avg` | — | ✓ | — | in paper only |
| `radiation_avg` | — | ✓ | — | in paper only |
| `rainfall` | — | ✓ | — | in paper only |
| `region` | — | ✓ | — | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `site` | — | ✓ | — | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `wind_dir_avg` | — | ✓ | — | in paper only |
| `wind_spd_avg` | — | ✓ | — | in paper only |

## `xiii` — Soil temperature (HOBO)

| Variable | Clean data | Paper | Regions | Note |
|----------|:----------:|:-----:|---------|------|
| `date_time` | ✓ | ✓ | CHE |  |
| `temperature` | ✓ | ✓ | CHE |  |
| `timezone` | ✓ | ✓ | CHE |  |
| `unique_plot_id` | ✓ | ✓ | CHE | linking variable (omit from this dataset dictionary; see metadata sheet) |

## `xiv` — Microclimate (TMS4)

| Variable | Clean data | Paper | Regions | Note |
|----------|:----------:|:-----:|---------|------|
| `date_time` | ✓ | ✓ | CHE, CHN, NOR |  |
| `timezone` | — | ✓ | — | in paper only |
| `tms_moist` | ✓ | ✓ | CHE, CHN, NOR |  |
| `tms_t1` | ✓ | ✓ | CHE, CHN, NOR |  |
| `tms_t2` | ✓ | ✓ | CHE, CHN, NOR |  |
| `tms_t3` | ✓ | ✓ | CHE, CHN, NOR |  |
| `unique_plot_id` | ✓ | ✓ | CHE, CHN, NOR | linking variable (omit from this dataset dictionary; see metadata sheet) |
| `vwc` | ✓ | ✓ | CHE, NOR |  |

## `xv` — Ecosystem CO2 fluxes

No local clean data for this dataset. Paper dictionary has 19 variable(s).

| Variable | Clean data | Paper | Regions | Note |
|----------|:----------:|:-----:|---------|------|
| `air_moist` | — | ✓ | — | in paper only |
| `air_pressure` | — | ✓ | — | in paper only |
| `air_temp` | — | ✓ | — | in paper only |
| `chamber_volume` | — | ✓ | — | in paper only |
| `co2_conc` | — | ✓ | — | in paper only |
| `co2_flux` | — | ✓ | — | in paper only |
| `co2_slope` | — | ✓ | — | in paper only |
| `date_soil_measurements_only` | — | ✓ | — | in paper only |
| `datetime` | — | ✓ | — | in paper only |
| `end_time` | — | ✓ | — | in paper only |
| `flux_id` | — | ✓ | — | in paper only |
| `light_intensity` | — | ✓ | — | in paper only |
| `measurement_area` | — | ✓ | — | in paper only |
| `soil_moist` | — | ✓ | — | in paper only |
| `soil_temp` | — | ✓ | — | in paper only |
| `start_time` | — | ✓ | — | in paper only |
| `time` | — | ✓ | — | in paper only |
| `time_point` | — | ✓ | — | in paper only |
| `unique_plot_id` | — | ✓ | — | linking variable (omit from this dataset dictionary; see metadata sheet) |

