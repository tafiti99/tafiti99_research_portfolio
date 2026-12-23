# Chapter 4 Results Blueprint — `02_MNH_Medicolegal_Autopsies_2025` (v1.0)

> **Authoritative Workbook:** `resources/analysis_blueprint/MNH_Autopsy_Chapter4_Blueprint_v1.xlsx` (11 sheets)
> **Design & Scope (Option A):** Retrospective descriptive core (Tables 4.1–4.3) + focused Proposal Section 3.6 bivariate associations (Table 4.4). Multivariable Script `05` omitted.
> **Display Rule:** Final Quarto Chapter 4 tables contain **publishable columns only** (no `Variable ID` column; internal mapping lives in `Internal_Variable_Map`).

## 1. Chapter 4 Display Order
| Order | Section | Display | Content |
| :---: | :---: | :--- | :--- |
| 1 | 4.1 | **—** | Introduction: state study focus (5-year MNH medico-legal autopsy review), 3 specific objectives, and final verified analytical sample N. |
| 2 | 4.2 | **Figure 4.1** | Case selection flow (Intake records -> Excluded with logged reasons -> Final analytical sample N). |
| 3 | 4.3 | **Table 4.1 & Figure 4.2** | Objective 1: Demographic profile (age continuous summary, 5 age groups, sex, M:F ratio) in one Overall column + Age–Sex Population Pyramid. |
| 4 | 4.4 | **Table 4.2 & Figure 4.3** | Objective 2: Manner of death (Panel A) and ranked specific causes of death (Panel B) with 95% Wilson CIs + brief prose summary of narrative final causes. |
| 5 | 4.5 | **Table 4.3 & Figure 4.4** | Objective 3: Anatomical injury patterns — 4 major regions (Panel A, non-mutually exclusive), 21 specific injuries grouped by region (Panel B, non-mutually exclusive), and multi-region severity/polytrauma (Panel C, mutually exclusive). |
| 6 | 4.6 | **Table 4.4 & Figure 4.5** | Bivariate associations (Proposal Section 3.6): Cause of Death x Injury Severity/Polytrauma (Section A), Cause of Death x each Anatomical Region Yes/No (Section B), and Cause of Death x Sex/Age Group (Section C) + Severity-by-Cause Heatmap. |

## 2. Script-to-RDS Checkpoint Map (`00`–`07`, `05` Omitted)
| Order | Script / File | Input(s) | Output(s) |
| :---: | :--- | :--- | :--- |
| 00 | `scripts/00_setup_config.R` | `Project root` | `results/rds/config_00.rds` |
| 01 | `scripts/01_import_data.R` | `data/raw/MNH_Autopsy_Data_n202.csv` | `results/rds/data_01_imported.rds` |
| 02 | `scripts/02_validate_clean_derive.R` | `results/rds/data_01_imported.rds` | `results/rds/data_02_analysis_ready.rds` |
| 03 | `scripts/03_descriptive_analysis.R` | `results/rds/data_02_analysis_ready.rds` | `results/rds/results_03_descriptive.rds` |
| 04 | `scripts/04_bivariate_analysis.R` | `results/rds/data_02_analysis_ready.rds` | `results/rds/results_04_bivariate.rds` |
| 05 | `(OMITTED — Optional)` | `—` | `—` |
| 06 | `scripts/06_tables_figures.R` | `results_03_descriptive.rds; results_04_bivariate.rds` | `results/rds/results_06_tables_figures.rds` |
| 07 | `scripts/07_quality_assurance.R` | `All checkpoints` | `results/rds/qa_07_validation_report.rds` |
| 08 | `reports/Chapter4_Results.qmd` | `results_03, 04, 06 .rds + figures/` | `reports/Chapter4_Results.docx & .html` |
