# ==============================================================================
# run_all.R
# Project: 02_MNH_Medicolegal_Autopsies_2025 (TAFITI99 Workbench V1.1)
# Master Sequential Pipeline Runner
# ==============================================================================

t_start <- Sys.time()
cat("\n", strrep("=", 78), "\n", sep = "")
cat("TAFITI99 REPRODUCIBLE PIPELINE RUNNER: 02_MNH_Medicolegal_Autopsies_2025\n")
cat("Started at:", format(t_start, "%Y-%m-%d %H:%M:%S"), "\n")
cat(strrep("=", 78), "\n\n", sep = "")

# 1. Upfront package availability check
req_packages <- c("here", "tidyverse", "flextable", "officer", "scales")
missing_pkgs <- req_packages[!vapply(req_packages, requireNamespace, quietly = TRUE, FUN.VALUE = logical(1))]
if (length(missing_pkgs) > 0) {
  stop(sprintf(
    "Missing required R package(s): %s\nInstall them or run renv::restore() before proceeding.",
    paste(missing_pkgs, collapse = ", ")
  ), call. = FALSE)
}

# 2. Sequential pipeline scripts
scripts <- list(
  list(path = file.path("scripts", "00_setup_config.R"),           optional = FALSE),
  list(path = file.path("scripts", "01_import_data.R"),            optional = FALSE),
  list(path = file.path("scripts", "02_validate_clean_derive.R"),  optional = FALSE),
  list(path = file.path("scripts", "03_descriptive_analysis.R"),   optional = FALSE),
  list(path = file.path("scripts", "04_bivariate_analysis.R"),     optional = FALSE),
  list(path = file.path("scripts", "05_multivariable_analysis.R"), optional = TRUE),
  list(path = file.path("scripts", "06_tables_figures.R"),         optional = FALSE),
  list(path = file.path("scripts", "07_quality_assurance.R"),      optional = FALSE)
)

for (s in scripts) {
  s_path <- here::here(s$path)
  if (!file.exists(s_path)) {
    if (isTRUE(s$optional)) {
      cat("--> Skipping optional script (not in study plan):", s$path, "\n")
      next
    }
    stop(paste("Required pipeline script not found:", s_path), call. = FALSE)
  }
  cat("--> Running:", s$path, "\n")
  source(s_path, encoding = "UTF-8")
}

# 3. Record R session info for reproducibility
capture.output(sessionInfo(), file = here::here("session_info.txt"))
cat("--> Updated session_info.txt\n")

# 4. Render Quarto report to BOTH docx and html
qmd_path <- here::here("reports", "Chapter4_Results.qmd")
if (file.exists(qmd_path)) {
  cat("--> Rendering Quarto report (docx + html):", qmd_path, "\n")
  if (requireNamespace("quarto", quietly = TRUE)) {
    quarto::quarto_render(qmd_path, output_format = "all", quiet = FALSE)
  } else {
    system2("quarto", args = c("render", shQuote(qmd_path), "--to", "all"))
  }
  cat("  [success] Rendered Chapter4_Results.docx and Chapter4_Results.html\n")
} else {
  warning("reports/Chapter4_Results.qmd not found; skipping Quarto render.")
}

t_end <- Sys.time()
cat("\n", strrep("=", 78), "\n", sep = "")
cat("PIPELINE COMPLETED in", round(difftime(t_end, t_start, units = "secs"), 1), "seconds.\n")
cat("Finished at:", format(t_end, "%Y-%m-%d %H:%M:%S"), "\n")
cat(strrep("=", 78), "\n\n", sep = "")
