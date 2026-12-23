# ==============================================================================
# R/helper_functions.R
# Project: 02_MNH_Medicolegal_Autopsies_2025
# Reusable helper functions shared across scripts/00-07 and Chapter4_Results.qmd
# Pure ASCII / Unicode escapes used throughout for Windows & UTF-8 safety.
# ==============================================================================

#' Save an RDS checkpoint with console logging
save_checkpoint <- function(obj, filename, rds_dir = here::here("results", "rds")) {
  dir.create(rds_dir, recursive = TRUE, showWarnings = FALSE)
  out_path <- file.path(rds_dir, filename)
  saveRDS(obj, out_path)
  message(sprintf("[checkpoint saved] %s", out_path))
  invisible(out_path)
}

#' Load an RDS checkpoint with clear error message if missing
load_checkpoint <- function(filename, rds_dir = here::here("results", "rds")) {
  in_path <- file.path(rds_dir, filename)
  if (!file.exists(in_path)) {
    stop(sprintf(
      "Required checkpoint not found: %s. Run the preceding pipeline script first.",
      in_path
    ), call. = FALSE)
  }
  readRDS(in_path)
}

#' Format p-value per APA 7th / biomedical reporting standards
fmt_p <- function(p, digits = 3) {
  ifelse(
    is.na(p), "NA",
    ifelse(p < 0.001, "<0.001", sprintf(paste0("%.", digits, "f"), p))
  )
}

#' Format count and percentage as "n (xx.x%)"
fmt_n_pct <- function(n, denom, digits = 1) {
  pct <- ifelse(denom > 0, (n / denom) * 100, NA_real_)
  sprintf(paste0("%d (%.", digits, "f%%)"), n, pct)
}

#' Compute sample skewness (moment estimator; Book Ch. 7 |skewness| < 0.5 rule)
sample_skewness <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  if (n < 3) return(NA_real_)
  m <- mean(x)
  s <- stats::sd(x)
  if (is.na(s) || s == 0) return(0)
  mean(((x - m) / s)^3)
}

#' Compute Wilson score confidence interval for a proportion (0-100% scale)
wilson_ci_pct <- function(x, n, conf_level = 0.95) {
  z <- stats::qnorm(1 - (1 - conf_level) / 2)
  p <- ifelse(n > 0, x / n, NA_real_)
  denom  <- 1 + (z^2 / n)
  center <- (p + (z^2) / (2 * n)) / denom
  half   <- (z * sqrt((p * (1 - p) / n) + (z^2 / (4 * n^2)))) / denom
  tibble::tibble(
    ci_low  = pmax(0, (center - half) * 100),
    ci_high = pmin(100, (center + half) * 100)
  )
}

#' Compute Phi (2x2) or Cramer's V (>2x2) effect size from a 2D contingency table
assoc_effect_size <- function(tab) {
  n <- sum(tab)
  k <- min(nrow(tab), ncol(tab))
  if (n == 0 || k <= 1) {
    return(list(name = "Cram\u00e9r's V", value = NA_real_))
  }
  chi_stat <- unname(suppressWarnings(stats::chisq.test(tab, correct = FALSE)$statistic))
  val <- sqrt(chi_stat / (n * (k - 1)))
  nm  <- if (nrow(tab) == 2 && ncol(tab) == 2) "Phi (\u03c6)" else "Cram\u00e9r's V"
  list(name = nm, value = val)
}

#' Write a structured audit log CSV (validation or cleaning)
append_audit_log <- function(log_df, filename, logs_dir = here::here("results", "logs")) {
  dir.create(logs_dir, recursive = TRUE, showWarnings = FALSE)
  out_path <- file.path(logs_dir, filename)
  utils::write.csv(log_df, out_path, row.names = FALSE)
  message(sprintf("[log written] %s (%d rows)", out_path, nrow(log_df)))
  invisible(out_path)
}

#' Clean publication ggplot2 theme (TAFITI99 standard)
theme_tafiti99 <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title       = ggplot2::element_text(face = "bold", size = base_size + 1),
      plot.subtitle    = ggplot2::element_text(color = "#4A5568"),
      axis.title       = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position  = "bottom"
    )
}

#' Apply clean APA-style borders and typography to a flextable
style_apa_flextable <- function(ft, font_name = "Times New Roman", font_size = 10) {
  ft |>
    flextable::font(fontname = font_name, part = "all") |>
    flextable::fontsize(size = font_size, part = "all") |>
    flextable::bold(part = "header") |>
    flextable::border_remove() |>
    flextable::hline_top(part = "header", border = officer::fp_border(width = 1.5)) |>
    flextable::hline_bottom(part = "header", border = officer::fp_border(width = 1)) |>
    flextable::hline_bottom(part = "body", border = officer::fp_border(width = 1.5)) |>
    flextable::autofit()
}
