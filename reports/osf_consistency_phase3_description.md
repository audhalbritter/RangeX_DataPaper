---
title: "Description vs data consistency — Phase 3"
date: last-modified
format:
  html:
    embed-resources: true
    toc: true
    toc-depth: 3
    theme: cosmo
execute:
  echo: false
---

Generated: 2026-10-09

**Mode: report only.** For each dataset, checks three layers against clean files under `data/`:

1. **Methods** (data collection: what / where / when / which treatments)
2. **Table 1** (n, years, site/treatments coding)
3. **Data Records** (summary prose)

Scripts: `code/audit_description_vs_data.R`, `code/audit_methods_vs_data.R`  
CSVs: `reports/description_vs_data_audit.csv`, `reports/description_vs_data_methods_checks.csv`

## Overall verdict

| Layer | Status |
|-------|--------|
| **Table 1 n** | Mostly **match** |
| **Methods** | Mostly **match**; notable gaps for ZAF demographics (stretched height), ZAF community (which year had fewer plots), NOR TMS years, missing climate/flux files |
| **Data Records** | Often **broken** (copy-paste leaf-trait numbers, `xxx` placeholders) |

---

## (0) Metadata

**Methods / Data Records:** all regions provide plot-level + focal-level metadata; replacements tracked with index.

| Region | Plot | Focal | Notes |
|--------|------|------:|-------|
| CHE | 76 plots | 2166 (1800 originals) | replacements present |
| CHN | derived **26** plots (plant-level file has 546 rows) | 546 | |
| NOR | 80 | 1800 | |
| ZAF | 80 | 1154 / 21 spp | survival/demo use **705** / 19 spp |

---

## (i) Survival

### Methods → data

| Claim | Result | Evidence |
|-------|--------|----------|
| All regions, 2021–2023; ZAF continues to 2025 | **match** | CHE/CHN/NOR: 2021–2023; ZAF: 2021–2025 |
| All **wf** plots (lo: 2 treat; hi: 4 treat) | **match** | CHE 60 plots; CHN 26; NOR 60 (from plant IDs); ZAF 58 with meta join |
| CHE: spring + peak | **match** | `spring_survival`, `peak_survival` |
| CHN/NOR: once at peak | **match** | `peak_survival` only |
| ZAF: continuous / frequent monitoring | **match** | variable `survived_to_next`; many dates |

### Table 1 → data

| Region | Paper n | Data n | Years | Status |
|--------|--------:|-------:|-------|--------|
| CHE | 9,144 | 9,144 | 2021–2023 | **match** |
| CHN | 1,638 | 1,638 | 2021–2023 | **match** |
| NOR | 5,400 | 5,400 | 2021–2023 | **match** |
| ZAF | 10,505 | 10,505 | 2021–2025 | **match** |

### Data Records

- Opening text wrongly uses leaf-trait sample sizes (1,292 / 1,638 / 597).
- “16,182 observations” omits ZAF → with ZAF = **26,687**.

---

## (ii) Initial planting size

### Methods → data

| Claim | Result | Evidence |
|-------|--------|----------|
| wf plots; ~summer 2021; replacements added | **mostly match** | CHE/CHN: 2021; ZAF: 2021–2022; CHE has `ind_number` 1–4 |
| Height + leaf length + n leaves in all measuring regions | **partial (ZAF)** | CHE/CHN OK; ZAF `leaf_length1` almost empty (6/705 non-NA) |
| Leaf width **China only** | **match** | CHN has `leaf_width` (546); others no/empty |
| Vegetative width + stem diameter **ZAF only** | **match** | present in ZAF |
| CHE: 3 longest leaves; CHN: 1 longest | **match** | CHE: 3 filled cols; CHN: only `leaf_length1` filled (cols 2–3 empty schema) |
| NOR not measured | **match** | no NOR file |

### Table 1 → data

| Region | Paper n | Data n | Years | Status |
|--------|--------:|-------:|-------|--------|
| CHE | 1,873 | 1,873 | 2021 | **match** |
| CHN | 546 | 546 | 2021 | **match** |
| ZAF | 705 | 705 | 2021–2022 | **match** |
| NOR | NA | — | — | **OK** |

### Data Records

- Same copy-paste leaf-trait numbers; incorrectly mentions Norway.

---

## (iii) Yearly / repeated demographics

### Methods → data

| Claim | Result | Evidence |
|-------|--------|----------|
| wf; ≥1×/year; CHE/CHN/NOR at peak | **match** | years present; CHE dates are mid/late summer clusters (multiple field days / year) |
| ZAF monthly/bimonthly through growing seasons to 2024+ | **match** | years 2021–2025; many census dates |
| All regions: stretched veg/repro height, leaf length, leaf/tiller/branch counts, flowers | **mismatch (ZAF height)** | ZAF fills `height_vegetative` / `vegetative_width`, but **`height_vegetative_str` = all NA**; flowers all NA (**OK** per “almost none flowered”) |
| CHE: 3 longest leaves; CHN/ZAF: 1 longest | **match** | only `leaf_length1` filled in CHN/ZAF |
| NOR: 3 leaves in 2021, 1 after | **schema OK** | columns `leaf_length1–3` present (worth confirming 2022+ emptiness in Usage Notes) |
| NOR petiole for selected spp | **match** | `petiole_length` present |
| CHE inflorescence size | **match** | `mean_inflorescence_size` |
| Herbivory 0/1 | **present as column** | filled in CHE/CHN/NOR; ZAF column all NA |

### Table 1 → data

| Region | Paper n | Data n | Years | Status |
|--------|--------:|-------:|-------|--------|
| CHE | 5,400 | 5,400 | 2021–2023 | **match** |
| CHN | 1,638 | 1,638 | 2021–2023 | **match** |
| NOR | 5,400 | 5,400 | 2021–2023 | **match** |
| ZAF | 12,588 | 12,588 | 2021–2025 | **match** |

### Data Records

- Again pastes leaf-trait n’s; ZAF “until 2025” is correct.

---

## (iv) Plant functional leaf traits

### Methods → data

| Claim | Result | Evidence |
|-------|--------|----------|
| CHE 2022+2023; 2022 only wet/dry/area | **match** | 2022: wet, dry, area, SLA, LDMC; thickness & stomata empty. 2023: thickness + stomata filled |
| Stomatal density Switzerland only | **match** | CHE has `sto_density_*`; CHN does not |
| CHN 2021–2023; only area, LDMC, SLA | **match** | columns exactly those |
| NOR 2023; ~10 leaves / spp×treat×site | **match** | median **10** (9–10) across 60 combos; n = 597 |
| ZAF in separate PFTC7 paper | **match** | no ZAF leaf file here |
| CHE ~17 leaves / combo (range 1–21) | **lower in data** | median **12**, mean 10.9, max 15 |

### Table 1 → data

| Region | Paper n | Data n | Years | Status |
|--------|--------:|-------:|-------|--------|
| CHE | 1,292 | 1,292 | 2022–2023 | **match** |
| CHN | 1,638 | 1,638 | 2021–2023 | **match** |
| NOR | 597 | 597 | 2023 | **match** |

### Data Records

- Total “1,889” wrong (sum = **3,527**). Opening “subset in 2023” undersells multi-year CHE/CHN.

---

## (v) Root traits

### Methods → data

| Claim | Result | Evidence |
|-------|--------|----------|
| CHE 2023; bare soil only; subset | **match** | n = 119; all `treat_competition == bare` |
| Derived SRL / fine-root prop / density | **match** | length/mass/diameter/volume columns present |

### Table 1 / Data Records

- Table 1 n = 119 **match**.
- Data Records: “1889 leaf traits” → fix to **119 root** observations.

---

## (vi) Aboveground biomass

### Methods → data

| Claim | Result | Evidence |
|-------|--------|----------|
| CHE 2023 all focals | **match** | n = 1,377 plants in 2023 |
| NOR 2024 | **missing locally** | no NOR biomass file under `data/` |

### Table 1

- CHE 1,377 **match**; NOR year claimed 2024 but n blank / file missing locally.

---

## (vii) Plant species community composition

### Methods → data

| Claim | Result | Evidence |
|-------|--------|----------|
| Vegetated + control plots; CHE/NOR 2021–2023 | **match** | CHE includes nf + wf; years OK |
| CHN: no nf controls; cover classes 1/2/3 + mean height; 2022 & 2024 | **match** | `added_focals` = wf only; cover ∈ {1,2,3}; `mean_height_cm`; years 2022,2024 |
| NOR subplot dataset (16 subplots); repro capacity in 2023 | **match / nuance** | 16 subplot levels; `reproductive_capacity` column exists all years but **positive values only in 2023** |
| ZAF: Mar 2022, Feb 2023, Nov 2023 | **match** | months march / february / november |
| ZAF: **2022 only half the plots** | **mismatch** | data: **2022 = 80 plots**, 2023 = 51 (Feb 50 + Nov 40). Opposite of Methods |

### Table 1 → data (n currently blank — fill these)

| Region | Data n | Years | Taxa (data) | Taxa (Data Records) |
|--------|-------:|-------|------------:|--------------------:|
| CHE | 7,052 | 2021–2023 | 156 | 156 ✓ |
| CHN | 450 | 2022, 2024 | 62 | 52 ✗ |
| NOR general | 4,602 | 2021–2023 | 148 | 134 ✗ |
| ZAF | 1,264 | 2022–2023 | 81 | 76 ✗ |
| NOR subplot | 35,677 | 2021–2023 | 142 | 134 / 35,676 |

Data Records “China 2022 only” **wrong** (Table 1 correctly has 2022 & 2024). Union taxa ≈ **415** vs paper “389”; total rows 13,368 vs “15,909”.

---

## (viii) Germination rate

### Methods → data

| Claim | Result | Evidence |
|-------|--------|----------|
| CHE only; exp1 (2021/22) + exp2 (2022/23) | **match** | `exp1` 5,400; `exp2` 2,250 |
| Three counts: autumn, spring, peak | **match** | `autumn_count`, `spring_count`, `peak_count` |
| Measurement spans 2021–2023 | **match** | sowing 2021–2022; measure 2021–2023 |

### Table 1 / Data Records

- Exp n’s **match**. Table 1 “2021–2023” OK; Data Records “2022 and 2023” understates exp1 2021 counts.

---

## (ix) Aboveground seedling traits and biomass

### Methods → data

| Claim | Result | Evidence |
|-------|--------|----------|
| CHE; germ exp 2 + greenhouse; height/leaves + dry mass | **match** | trait + mass columns; `seed_origin` = collected/commercial |
| Timing | **years in data 2023–2024** | Table 1 says 2023 only |

### Table 1

- n **336 vs 335** (off by 1); update years to 2023–2024.

---

## (x) Phenology

### Methods → data

| Claim | Result | Evidence |
|-------|--------|----------|
| CHE 2022 weekly; presence/absence of 4 stages | **match** | stages buds/open/withered/seeds; values almost only 0/1 (1 typo `11`; some NA) |
| NOR 2023 biweekly; **counts** | **match** | `number_buds`, `number_flowers`, etc.; values > 1 |

### Table 1

- CHE 146,400 / NOR 84,000 **exact match**.

---

## (xi) Seeds number and mass

### Methods → data

| Claim | Result | Evidence |
|-------|--------|----------|
| CHE 2022 from wf plots; seed number + mass (+ inflorescence size) | **match** | columns present; all 6 wf treatments |
| NOR 2023; counting/weighing may still be incomplete (Methods) | **file present** | n = 336; same general structure — confirm completeness vs Methods caveat |

### Table 1

- CHE 480 / NOR 336 **match**.

---

## (xii) Climate (climate station)

### Methods

- CHE + NOR stations 2021–2023 (NOR ongoing).

### Data

- **No climate-station clean CSV** under local `data/climate/` (only HOBO/TMS).
- Cannot verify Methods variables locally; Data Records give detailed NOR station stats.

---

## (xiii) Soil temperature (HOBO)

### Methods → data

| Claim | Result | Evidence |
|-------|--------|----------|
| CHE 2021–2023; subset covering all treatments; **38 loggers** | **match** | **38** unique plots; treatments include hi nf/wf × ambi/warm × vege/bare and lo wf |
| n observations | **match** | 1,312,833 |

---

## (xiv) Microclimate (TMS4)

### Methods → data

| Claim | Result | Evidence |
|-------|--------|----------|
| CHE ~19 loggers, all treatments | **match** | **19** plots |
| CHN **4** loggers (hi warm vege+bare wf; lo vege+bare wf); no VWC | **match** | 4 plots; no `vwc` column |
| NOR ~80 loggers (one / plot); VWC | **match** | **80** plots; `vwc` present |
| Years 2021–2023 (global Methods) | **mismatch NOR** | NOR data: **2021, 2022, 2024** (no 2023) — loggers removed in winter may explain gap, but Table 1 also says 2021–2023 |
| ZAF 2022–2024; 6 hi + 2 lo | **downloaded; not correct yet** | `data/climate/ZAF/RangeX_clean_EnvTMS4_ZAF_2022-2024.csv`: n = **664,893**; **6** plots (wf only); nf loggers missing/mis-mapped |

### Table 1 n

- CHE / CHN / NOR n **match**.
- ZAF Table 1 **524,211** matches the older yearly xlsx files (`d_2022/2023/2024.xlsx`), **not** the new clean CSV (664,893).

---

## (xv) Ecosystem CO₂ fluxes

### Methods

- High-elevation plots excluding planted bare soil; CHE/NOR Jul–Aug 2023; ZAF Dec 2023–Jan 2024; two rounds.

### Data

- **No clean files locally** — Methods cannot be checked against data here.

---

## Priority edits for the paper

1. **Data Records (i)–(iv):** replace copy-pasted leaf-trait numbers; fill `xxx`.
2. **Methods (iii) ZAF:** say realized/`height_vegetative` (not stretched), or fix data to include stretched height.
3. **Methods (vii) ZAF:** correct which year had fewer plots (data: fewer in **2023**, not 2022).
4. **Methods/Table 1 (xiv) NOR:** years = 2021, 2022, 2024 (or recover 2023).
5. **Table 1 (vii):** fill community n’s; refresh taxon counts.
6. **Table 1 (ix):** n = 335; years 2023–2024.
7. Add / link clean files for **climate station**, **ZAF TMS**, **NOR biomass**, **CO₂ fluxes**.
8. Align “15 vs 16 datasets” (metadata as 0).
