# ==============================================================================
# 07_quality_assurance.R
# Project: 02_MNH_Medicolegal_Autopsies_2025
# Responsibility: Automated 12-point quality assurance verifying sample sizes,
#                 denominators, 100% sums, Wilson CIs, bivariate outputs,
#                 absence of Variable ID columns, and publication PNG integrity
# Input:  All verified .rds checkpoints + results/logs/cleaning_log.csv + figures/
# Output: results/rds/qa_07_validation_report.rds + results/logs/qa_report.md
# QA Reference: 06_PART_REPORT/18-interpreting-output.qmd,
#               20-writing-results-for-journals.qmd
# ==============================================================================

if (!exists("config")) source(here::here("scripts", "00_setup_config.R"), encoding = "UTF-8")

d_imp     <- load_checkpoint(config$rds$raw,     rds_dir = config$dirs$rds)
d_ready   <- load_checkpoint(config$rds$ready,   rds_dir = config$dirs$rds)
r_desc    <- load_checkpoint(config$rds$descr,   rds_dir = config$dirs$rds)
r_biv     <- load_checkpoint(config$rds$bivar,   rds_dir = config$dirs$rds)
r_tf      <- load_checkpoint(config$rds$tbl_fig, rds_dir = config$dirs$rds)
clean_log <- readr::read_csv(file.path(config$dirs$logs, "cleaning_log.csv"), show_col_types = FALSE)

ci_valid <- function(df) {
  all(df$ci_low >= 0 & df$ci_low <= df$pct + 1e-6 &
      df$pct <= df$ci_high + 1e-6 & df$ci_high <= 100)
}

no_var_id_cols <- all(map_lgl(
  r_tf$table_dfs,
  ~ all(!str_detect(names(.x), regex("variable\\s*id", ignore_case = TRUE)))
))

fig_files <- unlist(r_tf$figure_paths, use.names = FALSE)
figs_ok   <- all(file.exists(fig_files) & file.info(fig_files)$size > 10000)

qa_checks <- tibble::tribble(
  ~check, ~passed, ~details,
  "1. Intake N matches cleaning_log initial n_before",
  identical(as.integer(nrow(d_imp)), as.integer(clean_log$n_before[1])),
  sprintf("imported=%d, log_start=%d", nrow(d_imp), clean_log$n_before[1]),

  "2. Final analytical N matches descriptive checkpoint",
  identical(as.integer(nrow(d_ready)), as.integer(r_desc$n_analytical)),
  sprintf("analysis_ready=%d, descriptive=%d", nrow(d_ready), r_desc$n_analytical),

  "3. Zero duplicate study_id and autopsy_no in analytical sample",
  n_distinct(d_ready$study_id) == nrow(d_ready) && n_distinct(d_ready$autopsy_no) == nrow(d_ready),
  sprintf("unique_id=%d, unique_pm=%d, N=%d",
          n_distinct(d_ready$study_id), n_distinct(d_ready$autopsy_no), nrow(d_ready)),

  "4. Sex percentages sum to 100.0%",
  abs(sum(r_desc$sex_table$pct) - 100) < 0.01,
  sprintf("sum=%.2f%%", sum(r_desc$sex_table$pct)),

  "5. Manner of death percentages sum to 100.0%",
  abs(sum(r_desc$manner_table$pct) - 100) < 0.01,
  sprintf("sum=%.2f%% (N=%d)", sum(r_desc$manner_table$pct), r_desc$manner_table$valid_n[1]),

  "6. Specific cause of death percentages sum to 100.0% within valid n",
  abs(sum(r_desc$cause_table$pct) - 100) < 0.01,
  sprintf("sum=%.2f%% (valid n=%d)", sum(r_desc$cause_table$pct), r_desc$n_valid_cause),

  "7. Injury severity percentages sum to 100.0% (mutually exclusive)",
  abs(sum(r_desc$injury_severity_table$pct) - 100) < 0.01,
  sprintf("sum=%.2f%%", sum(r_desc$injury_severity_table$pct)),

  "8. Multiple-response regional percentages exceed 100% (non-mutually exclusive)",
  sum(r_desc$region_table$pct) > 100,
  sprintf("sum=%.1f%% (expected >100%%)", sum(r_desc$region_table$pct)),

  "9. All Wilson 95% CIs bounded cleanly within [0, 100] and bracket point estimates",
  ci_valid(r_desc$manner_table) && ci_valid(r_desc$cause_table) &&
    ci_valid(r_desc$region_table) && ci_valid(r_desc$injury_severity_table),
  "Verified across manner, cause, region, and severity tables",

  "10. All 8 bivariate tests have valid p-values [0,1] and Cramer's V [0,1]",
  nrow(r_biv$summary_table) == 8L &&
    all(r_biv$summary_table$p_value >= 0 & r_biv$summary_table$p_value <= 1) &&
    all(r_biv$summary_table$cramers_v >= 0 & r_biv$summary_table$cramers_v <= 1),
  sprintf("n_tests=%d, valid_n=%d", nrow(r_biv$summary_table), unique(r_biv$summary_table$valid_n)[1]),

  "11. Zero Variable ID columns in final publishable Tables 4.1-4.4",
  no_var_id_cols,
  "All 4 display table headers verified clean",

  "12. All 5 publication PNG figures exist and are >10 KB",
  figs_ok,
  sprintf("%d / %d PNG figures verified", sum(file.exists(fig_files)), length(fig_files))
)

qa_07_validation_report <- list(
  timestamp     = Sys.time(),
  n_imported    = nrow(d_imp),
  n_excluded    = nrow(d_imp) - nrow(d_ready),
  n_ready       = nrow(d_ready),
  n_valid_cause = r_desc$n_valid_cause,
  checks        = qa_checks,
  all_passed    = all(qa_checks$passed)
)

save_checkpoint(qa_07_validation_report, config$rds$qa, rds_dir = config$dirs$rds)

qa_md <- c(
  "# Stage 07 Quality Assurance Report - `02_MNH_Medicolegal_Autopsies_2025`",
  "",
  sprintf("- **Timestamp:** %s", format(qa_07_validation_report$timestamp, "%Y-%m-%d %H:%M:%S")),
  sprintf("- **Intake N:** %d | **Excluded:** %d | **Final Analytical N:** %d | **Valid Specific Cause n:** %d",
          qa_07_validation_report$n_imported, qa_07_validation_report$n_excluded,
          qa_07_validation_report$n_ready, qa_07_validation_report$n_valid_cause),
  sprintf("- **All 12 Automated QA Checks Passed:** **%s**", ifelse(qa_07_validation_report$all_passed, "YES", "NO")),
  "",
  "| QA Check | Passed | Details |",
  "| :--- | :---: | :--- |",
  sprintf("| %s | %s | %s |", qa_checks$check, ifelse(qa_checks$passed, "PASS", "FAIL"), qa_checks$details)
)
writeLines(qa_md, file.path(config$dirs$logs, "qa_report.md"), useBytes = TRUE)

if (!qa_07_validation_report$all_passed) {
  stop("[07_quality_assurance] One or more QA checks FAILED. Inspect results/logs/qa_report.md.", call. = FALSE)
}

message(sprintf(
  "[07_quality_assurance] ALL %d / %d QA CHECKS PASSED. Report written to results/logs/qa_report.md",
  sum(qa_checks$passed), nrow(qa_checks)
))
