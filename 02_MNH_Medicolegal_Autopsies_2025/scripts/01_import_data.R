# ==============================================================================
# 01_import_data.R
# Project: 02_MNH_Medicolegal_Autopsies_2025
# Responsibility: Import raw intake dataset unchanged and preserve exact snapshot
# Input:  data/raw/MNH_Autopsy_Data_n202.csv
# Output: results/rds/data_01_imported.rds
# QA Reference: 02_PART_IMPORT/06-importing-clinical-data.qmd
# ==============================================================================

if (!exists("config")) source(here::here("scripts", "00_setup_config.R"), encoding = "UTF-8")

if (!file.exists(config$raw_data_file)) {
  stop("Raw dataset not found at: ", config$raw_data_file, call. = FALSE)
}

data_01_imported <- readr::read_csv(
  file           = config$raw_data_file,
  na             = c("", "NA", "N/A"),
  col_types      = readr::cols(.default = readr::col_guess(), autopsy_date = readr::col_character()),
  show_col_types = FALSE
)

message(sprintf(
  "[01_import_data] Imported %d rows x %d columns from %s",
  nrow(data_01_imported), ncol(data_01_imported), basename(config$raw_data_file)
))

save_checkpoint(data_01_imported, config$rds$raw, rds_dir = config$dirs$rds)
