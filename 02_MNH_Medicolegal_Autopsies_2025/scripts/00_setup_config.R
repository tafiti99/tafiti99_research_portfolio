# ==============================================================================
# 00_setup_config.R
# Project: 02_MNH_Medicolegal_Autopsies_2025
# Responsibility: Load core packages (here, tidyverse), set R options, define
#                 centralized paths, RDS checkpoint registry, and study settings
# Output: `config` object in environment + results/rds/config_00.rds
# QA Reference: 01_PART_FOUNDATIONS/02-ethics-reproducibility-fair-data.qmd
# ==============================================================================

suppressPackageStartupMessages({
  library(here)
  library(tidyverse)
})

options(stringsAsFactors = FALSE, scipen = 999, width = 120)

source(here::here("R", "helper_functions.R"), encoding = "UTF-8")

config <- list(
  project_id     = "02",
  project_slug   = "02_MNH_Medicolegal_Autopsies_2025",
  study_title    = paste0(
    "Patterns of Injuries and Causes of Death Among Medico-Legal Autopsies ",
    "Conducted at Muhimbili National Hospital"
  ),
  alpha          = 0.05,
  ci_level       = 0.95,
  skew_threshold = 0.5,
  seed           = 2026L,
  fisher_B       = 100000L,
  raw_data_file  = here::here("data", "raw", "MNH_Autopsy_Data_n202.csv"),
  codebook_file  = here::here("resources", "codebook", "MNH_Autopsy_Master_Metadata_v1.xlsx"),
  blueprint_file = here::here("resources", "analysis_blueprint", "MNH_Autopsy_Chapter4_Blueprint_v1.xlsx"),
  dirs = list(
    raw       = here::here("data", "raw"),
    interim   = here::here("data", "interim"),
    processed = here::here("data", "processed"),
    rds       = here::here("results", "rds"),
    tables    = here::here("results", "tables"),
    logs      = here::here("results", "logs"),
    figures   = here::here("figures"),
    diag_fig  = here::here("figures", "diagnostics"),
    reports   = here::here("reports")
  ),
  rds = list(
    config  = "config_00.rds",
    raw     = "data_01_imported.rds",
    ready   = "data_02_analysis_ready.rds",
    descr   = "results_03_descriptive.rds",
    bivar   = "results_04_bivariate.rds",
    tbl_fig = "results_06_tables_figures.rds",
    qa      = "qa_07_validation_report.rds"
  ),
  injury_vars = list(
    head_neck   = c("skull_fracture", "epidural", "subdural", "subarachnoid",
                    "intracerebral", "brain_injury", "cervical_neck"),
    chest       = c("rib_fracture", "flail_chest", "hemothorax", "pneumothorax",
                    "lung_injury", "heart_vessel"),
    abdomen     = c("liver_injury", "spleen_injury", "kidney_injury",
                    "gi_injury", "intraabd_bleeding"),
    extremities = c("upper_limb_fracture", "lower_limb_fracture", "limb_vascular")
  )
)

config$all_injury_vars <- unlist(config$injury_vars, use.names = FALSE)

invisible(lapply(config$dirs, dir.create, recursive = TRUE, showWarnings = FALSE))

save_checkpoint(config, config$rds$config, rds_dir = config$dirs$rds)
