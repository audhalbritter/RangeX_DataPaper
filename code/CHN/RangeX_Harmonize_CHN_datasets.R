################################################################################
### CHN DATASET HARMONISATION — RUNNER #########################################
################################################################################

### Date last modified  : 09.12.2026
### Purpose             : Run all local post-OSF harmonisation steps for China
###                       clean datasets that needed format fixes for the
###                       RangeX data paper.
###
### Steps
###   1. Plot metadata: collapse plant-level duplicate rows -> 26 unique plots
###      (code/CHN/RangeX_Harmonize_MetadataPlot_CHN.R)
###   2. Survival: convert wide `survival` -> long variable/value peak_survival
###      (code/CHN/RangeX_Harmonize_Survival_CHN.R)
###
### Run from the RangeX_DataPaper project root:
###   Rscript code/CHN/RangeX_Harmonize_CHN_datasets.R

################################################################################

message("=== 1/2 Metadata plot deduplication ===")
source("code/CHN/RangeX_Harmonize_MetadataPlot_CHN.R", local = TRUE)

message("\n=== 2/2 Survival long-format harmonisation ===")
source("code/CHN/RangeX_Harmonize_Survival_CHN.R", local = TRUE)

message("\nAll CHN harmonisation steps finished.")
