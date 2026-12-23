# Patterns of Injuries and Causes of Death Among Medico-Legal Autopsies Conducted at Muhimbili National Hospital

> **Project ID:** `02`  
> **Project Slug:** `02_MNH_Medicolegal_Autopsies_2025`  
> **Study Design:** Retrospective descriptive study (MNH medico-legal autopsy records; observed record dates: Jan 2024 – Feb 2025)  
> **Source Dataset (Stage 01):** `data/raw/MNH_Autopsy_Data_n202.csv` (N = 202 intake records → N = 189 analytical sample; valid cause of death n = 182)  
> **Core Packages:** `here`, `tidyverse` *(plus `flextable`, `officer`, `scales` for reporting)*  
> **Quality-Check Reference:** `TAFITI99_SPSS_R_HEALTH_RESEARCH/01_MANUSCRIPT` & prior approved TAFITI99 scripts  
> **Current Stage:** `07. QA & Reporting Complete (V1.1 Audited; Ready for Stage 08 Decision)`

---

## 1. Study Objectives
- **Broad Objective:** To determine the pattern of injuries and causes of death among medico-legal autopsies conducted at Muhimbili National Hospital.
- **Specific Objectives:**
  1. To determine the demographic profile (age and sex) of medico-legal death cases autopsied at Muhimbili National Hospital.
  2. To identify the specific causes of death (e.g., road traffic collisions, assaults, gunshot wounds, falls) for medico-legal death cases at Muhimbili National Hospital.
  3. To characterize the anatomical patterns of fatal injuries (head/neck, chest, abdomen, extremities, polytrauma) and evaluate associations between cause of death and injury patterns.

---

## 2. Project Folder Structure

```text
02_MNH_Medicolegal_Autopsies_2025/
├── 02_MNH_Medicolegal_Autopsies_2025.Rproj
├── README.md
├── run_all.R
├── renv.lock
├── .Rprofile
├── session_info.txt
├── resources/
│   ├── proposal/MWIMBAGE_Research_Proposal.docx
│   ├── metadata/
│   ├── codebook/
│   └── analysis_blueprint/
├── data/
│   ├── raw/MNH_Autopsy_Data_n202.csv
│   ├── interim/
│   └── processed/
├── R/
│   └── helper_functions.R
├── scripts/
│   ├── 00_setup_config.R
│   ├── 01_import_data.R
│   ├── 02_validate_clean_derive.R
│   ├── 03_descriptive_analysis.R
│   ├── 04_bivariate_analysis.R
│   ├── 06_tables_figures.R              # (05_multivariable_analysis.R omitted — descriptive/bivariate design)
│   └── 07_quality_assurance.R
├── results/
│   ├── rds/
│   ├── tables/
│   └── logs/
├── figures/
│   └── diagnostics/
├── reports/
│   ├── Chapter4_Results.qmd             # Renders BOTH .docx and .html
│   └── reference.docx
└── publish/
    └── README.md
```

---

## 3. Replication
Open `02_MNH_Medicolegal_Autopsies_2025.Rproj` in RStudio, restore packages with `renv::restore()`, and run:
```r
source("run_all.R")
```
