# ==============================================================================
# 04_bivariate_analysis.R
# Project: 02_MNH_Medicolegal_Autopsies_2025
# Responsibility: Focused bivariate associations per Proposal Section 3.6 &
#                 Blueprint Option 1 (ungrouped cause_specific + Chi-square;
#                 tries EXACT Fisher's test first before Monte Carlo B=100,000
#                 fallback, matching Group E & Book Chapter 11 standards)
# Input:  results/rds/data_02_analysis_ready.rds
# Output: results/rds/results_04_bivariate.rds
# QA Reference: 05_PART_ANALYZE/11-chi-square-and-fisher-exact.qmd
# ==============================================================================

if (!exists("config")) source(here::here("scripts", "00_setup_config.R"), encoding = "UTF-8")

df_ready <- load_checkpoint(config$rds$ready, rds_dir = config$dirs$rds)

df_biv <- df_ready |>
  mutate(
    region_head_neck_f   = factor(region_head_neck,   levels = c(0L, 1L), labels = c("Absent", "Present")),
    region_chest_f       = factor(region_chest,       levels = c(0L, 1L), labels = c("Absent", "Present")),
    region_abdomen_f     = factor(region_abdomen,     levels = c(0L, 1L), labels = c("Absent", "Present")),
    region_extremities_f = factor(region_extremities, levels = c(0L, 1L), labels = c("Absent", "Present"))
  )

run_cat_association <- function(df, var_row, var_col, section_label, test_label,
                                seed = config$seed, B = config$fisher_B) {
  sub_df <- df |>
    select(row_var = all_of(var_row), col_var = all_of(var_col)) |>
    filter(!is.na(row_var), !is.na(col_var)) |>
    mutate(
      row_var = droplevels(as.factor(row_var)),
      col_var = droplevels(as.factor(col_var))
    )

  tab     <- table(sub_df$row_var, sub_df$col_var)
  n_valid <- sum(tab)

  chi_res <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
  exp_cnt <- chi_res$expected
  pct_lt5 <- mean(exp_cnt < 5) * 100
  min_exp <- min(exp_cnt)
  chi_ok  <- (pct_lt5 <= 20) && (min_exp >= 1)

  if (chi_ok) {
    method_used <- "Pearson's Chi-square"
    stat_label  <- sprintf("\u03c7\u00b2(%d) = %.2f", unname(chi_res$parameter), unname(chi_res$statistic))
    p_val       <- unname(chi_res$p.value)
  } else {
    # Try EXACT Fisher's test first; fall back to Monte Carlo only if workspace overflows
    exact_try <- tryCatch(
      list(ok = TRUE, res = stats::fisher.test(tab, workspace = 2e7)),
      error = function(e) list(ok = FALSE, res = NULL)
    )
    if (isTRUE(exact_try$ok)) {
      method_used <- "Fisher's exact test"
      stat_label  <- "Fisher's exact test"
      p_val       <- unname(exact_try$res$p.value)
    } else {
      set.seed(seed)
      fish_mc     <- stats::fisher.test(tab, simulate.p.value = TRUE, B = B)
      method_used <- sprintf("Fisher's exact (Monte Carlo, B = %s)", format(B, big.mark = ","))
      stat_label  <- method_used
      p_val       <- unname(fish_mc$p.value)
    }
  }

  eff <- assoc_effect_size(tab)

  crosstab_df <- sub_df |>
    count(row_var, col_var, .drop = FALSE, name = "n") |>
    group_by(row_var) |>
    mutate(
      row_total = sum(n),
      row_pct   = ifelse(row_total > 0, (n / row_total) * 100, NA_real_),
      n_pct     = fmt_n_pct(n, row_total)
    ) |>
    ungroup()

  summary_row <- tibble(
    section            = section_label,
    association        = test_label,
    row_variable       = var_row,
    col_variable       = var_col,
    valid_n            = as.integer(n_valid),
    table_dim          = sprintf("%dx%d", nrow(tab), ncol(tab)),
    pct_expected_lt5   = round(pct_lt5, 1),
    min_expected       = round(min_exp, 2),
    chi_assumption_met = chi_ok,
    method             = method_used,
    statistic_display  = stat_label,
    effect_name        = eff$name,
    cramers_v          = round(eff$value, 3),
    p_value            = p_val,
    p_display          = fmt_p(p_val)
  )

  list(summary = summary_row, table = tab, crosstab = crosstab_df)
}

# ==============================================================================
# EXECUTE ALL 8 BLUEPRINT BIVARIATE TESTS (Sections A, B, C)
# ==============================================================================
tests <- list(
  sev_by_cause = run_cat_association(
    df_biv, "cause_specific", "injury_severity",
    "Section A: Injury Severity & Polytrauma by Cause of Death",
    "Injury Severity (0 / 1 / 2 / \u22653 regions) \u00d7 Specific Cause of Death"
  ),
  poly_by_cause = run_cat_association(
    df_biv, "cause_specific", "polytrauma_status",
    "Section A: Injury Severity & Polytrauma by Cause of Death",
    "Polytrauma Status (0 / 1\u20132 / \u22653 regions) \u00d7 Specific Cause of Death"
  ),
  head_by_cause = run_cat_association(
    df_biv, "cause_specific", "region_head_neck_f",
    "Section B: Anatomical Region Involvement (Yes/No) by Cause of Death",
    "Head & Neck Injury (Present vs. Absent) \u00d7 Specific Cause of Death"
  ),
  chest_by_cause = run_cat_association(
    df_biv, "cause_specific", "region_chest_f",
    "Section B: Anatomical Region Involvement (Yes/No) by Cause of Death",
    "Chest Injury (Present vs. Absent) \u00d7 Specific Cause of Death"
  ),
  abdomen_by_cause = run_cat_association(
    df_biv, "cause_specific", "region_abdomen_f",
    "Section B: Anatomical Region Involvement (Yes/No) by Cause of Death",
    "Abdominal Injury (Present vs. Absent) \u00d7 Specific Cause of Death"
  ),
  extremities_by_cause = run_cat_association(
    df_biv, "cause_specific", "region_extremities_f",
    "Section B: Anatomical Region Involvement (Yes/No) by Cause of Death",
    "Extremity Injury (Present vs. Absent) \u00d7 Specific Cause of Death"
  ),
  cause_by_sex = run_cat_association(
    df_biv, "cause_specific", "sex",
    "Section C: Specific Cause of Death by Demographic Profile",
    "Specific Cause of Death \u00d7 Sex (Male vs. Female)"
  ),
  cause_by_age = run_cat_association(
    df_biv, "cause_specific", "age_group",
    "Section C: Specific Cause of Death by Demographic Profile",
    "Specific Cause of Death \u00d7 Age Group (5 categories)"
  )
)

bivariate_summary_table <- map_dfr(tests, "summary")

top5_causes <- df_biv |>
  filter(!is.na(cause_specific)) |>
  count(cause_specific, sort = TRUE) |>
  slice_head(n = 5) |>
  pull(cause_specific)

severity_heatmap_data <- df_biv |>
  filter(cause_specific %in% top5_causes) |>
  mutate(cause_specific = droplevels(cause_specific)) |>
  count(cause_specific, injury_severity, .drop = FALSE, name = "n") |>
  group_by(cause_specific) |>
  mutate(
    cause_total = sum(n),
    row_pct     = (n / cause_total) * 100
  ) |>
  ungroup()

results_04_bivariate <- list(
  summary_table         = bivariate_summary_table,
  detailed_tests        = tests,
  severity_heatmap_data = severity_heatmap_data,
  top5_causes           = as.character(top5_causes)
)

n_exact <- sum(bivariate_summary_table$method == "Fisher's exact test")
n_mc    <- sum(str_detect(bivariate_summary_table$method, "Monte Carlo"))
message(sprintf(
  "[04_bivariate_analysis] Complete: %d tests | Exact Fisher: %d | Monte Carlo Fisher: %d | Chi-sq: %d",
  nrow(bivariate_summary_table), n_exact, n_mc, sum(bivariate_summary_table$chi_assumption_met)
))

save_checkpoint(results_04_bivariate, config$rds$bivar, rds_dir = config$dirs$rds)
