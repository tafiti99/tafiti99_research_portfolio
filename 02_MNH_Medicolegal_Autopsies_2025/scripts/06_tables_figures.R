# ==============================================================================
# 06_tables_figures.R
# Project: 02_MNH_Medicolegal_Autopsies_2025
# Responsibility:
#   1. Build publication-ready APA 7th flextable objects (Tables 4.1-4.4;
#      publishable columns ONLY -- zero Variable ID columns, dynamic bold rows)
#   2. Export clean CSV summary tables to results/tables/
#   3. Generate 5 publication-grade 300 DPI APA 7th PNG figures in figures/
# Input:  results/rds/data_01_imported.rds, data_02_analysis_ready.rds,
#         results_03_descriptive.rds, results_04_bivariate.rds
# Output: results/rds/results_06_tables_figures.rds + CSV tables + 5 PNG figures
# QA Reference: 03_PART_EXPLORATION/08-data-visualization.qmd,
#               06_PART_REPORT/19-publication-ready-tables.qmd
# ==============================================================================

if (!exists("config")) source(here::here("scripts", "00_setup_config.R"), encoding = "UTF-8")

suppressPackageStartupMessages({
  library(flextable)
  library(officer)
})

d_imp    <- load_checkpoint(config$rds$raw,   rds_dir = config$dirs$rds)
d_ready  <- load_checkpoint(config$rds$ready, rds_dir = config$dirs$rds)
res_desc <- load_checkpoint(config$rds$descr, rds_dir = config$dirs$rds)
res_biv  <- load_checkpoint(config$rds$bivar, rds_dir = config$dirs$rds)

n_imp       <- nrow(d_imp)
n_ready     <- nrow(d_ready)
n_excluded  <- n_imp - n_ready
n_valid_cod <- res_desc$n_valid_cause
n_miss_cod  <- n_ready - n_valid_cod

theme_apa7 <- function(base_size = 11) {
  ggplot2::theme_classic(base_size = base_size, base_family = "sans") +
    ggplot2::theme(
      axis.line        = ggplot2::element_line(color = "black", linewidth = 0.5),
      axis.ticks       = ggplot2::element_line(color = "black"),
      axis.text        = ggplot2::element_text(color = "black"),
      axis.title       = ggplot2::element_text(color = "black", face = "bold"),
      legend.position  = "bottom",
      legend.title     = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      plot.title       = ggplot2::element_blank(),
      plot.margin      = ggplot2::margin(10, 14, 10, 10)
    )
}

# ==============================================================================
# PART 1: PUBLICATION-READY APA 7TH TABLES (Tables 4.1-4.4 -- NO Variable ID)
# ==============================================================================

# --- Table 4.1: Demographic Profile (Dynamic bold row detection) --------------
age_s <- res_desc$age_summary
t41_df <- bind_rows(
  tibble(
    Characteristic = "Age, years \u2014 Median (IQR) [Min\u2013Max]",
    Overall        = sprintf(
      "%.1f (%.1f\u2013%.1f) [%d\u2013%d]",
      age_s$median, age_s$q1, age_s$q3, age_s$min, age_s$max
    )
  ),
  tibble(Characteristic = "Age group, n (%)", Overall = ""),
  res_desc$age_group_table |>
    transmute(Characteristic = paste0("   ", as.character(category)), Overall = n_pct),
  tibble(Characteristic = "Sex, n (%)", Overall = ""),
  res_desc$sex_table |>
    transmute(Characteristic = paste0("   ", as.character(category)), Overall = n_pct),
  tibble(
    Characteristic = "Male-to-Female Ratio",
    Overall        = sprintf("%.2f : 1", res_desc$male_to_female_ratio)
  )
)
names(t41_df)[2] <- sprintf("Overall (N = %d)", n_ready)
t41_bold_rows <- which(t41_df[[2]] == "" | t41_df$Characteristic == "Male-to-Female Ratio")

t41_note <- paste0(
  sprintf("Note. Age was non-normally distributed (skewness = %.2f; Shapiro\u2013Wilk W = %.3f, p = %s); ",
          age_s$skewness, age_s$shapiro_w, fmt_p(age_s$shapiro_p)),
  sprintf("median and interquartile range (Q1\u2013Q3) are reported as the primary continuous summary "),
  sprintf("(mean = %.1f, SD = %.1f years). No demographic values were missing.", age_s$mean, age_s$sd)
)

ft_4_1 <- flextable::flextable(t41_df) |>
  style_apa_flextable() |>
  flextable::bold(i = t41_bold_rows, j = 1) |>
  flextable::align(j = 2, align = "right", part = "all") |>
  flextable::add_footer_lines(t41_note) |>
  flextable::italic(part = "footer") |>
  flextable::fontsize(size = 9, part = "footer")

readr::write_csv(t41_df, file.path(config$dirs$tables, "Table_4_1_Demographics.csv"))

# --- Table 4.2: Manner & Specific Causes of Death -----------------------------
t42_df <- bind_rows(
  tibble(
    `Manner / Specific Cause of Death` = sprintf("Panel A: Manner of Death (valid n = %d)", n_ready),
    `Frequency, n (%)` = "",
    `95% CI (Wilson)`  = ""
  ),
  res_desc$manner_table |>
    transmute(
      `Manner / Specific Cause of Death` = paste0("   ", as.character(category)),
      `Frequency, n (%)`                 = n_pct,
      `95% CI (Wilson)`                  = ci_95
    ),
  tibble(
    `Manner / Specific Cause of Death` = sprintf("Panel B: Specific Cause of Death (valid n = %d)", n_valid_cod),
    `Frequency, n (%)` = "",
    `95% CI (Wilson)`  = ""
  ),
  res_desc$cause_table |>
    transmute(
      `Manner / Specific Cause of Death` = paste0("   ", as.character(category)),
      `Frequency, n (%)`                 = n_pct,
      `95% CI (Wilson)`                  = ci_95
    )
)
t42_bold_rows <- which(t42_df$`Frequency, n (%)` == "")

t42_note <- paste0(
  "Note. Both panels are mutually exclusive and sum to 100.0% within their valid denominators. ",
  sprintf("In Panel B, %d cases had missing or invalid specific cause codes and are excluded ", n_miss_cod),
  "from Panel B percentages; Poisoning, Electrocution, and Other had 0 valid cases."
)

ft_4_2 <- flextable::flextable(t42_df) |>
  style_apa_flextable() |>
  flextable::bold(i = t42_bold_rows, j = 1) |>
  flextable::align(j = 2:3, align = "right", part = "all") |>
  flextable::add_footer_lines(t42_note) |>
  flextable::italic(part = "footer") |>
  flextable::fontsize(size = 9, part = "footer")

readr::write_csv(t42_df, file.path(config$dirs$tables, "Table_4_2_Causes_Manner.csv"))

# --- Table 4.3: Anatomical Injury Patterns & Polytrauma -----------------------
t43_panel_a <- bind_rows(
  tibble(`Anatomical Region / Injury Category` = "Panel A: Major Anatomical Regions Injured (multiple-response)",
         `Frequency, n (%)` = "", `95% CI (Wilson)` = ""),
  res_desc$region_table |>
    transmute(`Anatomical Region / Injury Category` = paste0("   ", region),
              `Frequency, n (%)` = n_pct, `95% CI (Wilson)` = ci_95)
)

t43_panel_b <- bind_rows(
  tibble(`Anatomical Region / Injury Category` = "Panel B: Specific Injury Indicators by Region (multiple-response)",
         `Frequency, n (%)` = "", `95% CI (Wilson)` = ""),
  res_desc$injury_table |>
    transmute(`Anatomical Region / Injury Category` = sprintf("   %s (%s)", label, region),
              `Frequency, n (%)` = n_pct, `95% CI (Wilson)` = ci_95)
)

t43_panel_c <- bind_rows(
  tibble(`Anatomical Region / Injury Category` = "Panel C: Multi-Region Burden & Polytrauma (mutually exclusive)",
         `Frequency, n (%)` = "", `95% CI (Wilson)` = ""),
  res_desc$injury_severity_table |>
    transmute(`Anatomical Region / Injury Category` = paste0("   ", as.character(category)),
              `Frequency, n (%)` = n_pct, `95% CI (Wilson)` = ci_95)
)

t43_df        <- bind_rows(t43_panel_a, t43_panel_b, t43_panel_c)
t43_bold_rows <- which(t43_df$`Frequency, n (%)` == "")

t43_note <- paste0(
  sprintf("Note. Denominator for all rows is N = %d. Panels A and B reflect multiple-response ", n_ready),
  "autopsy checklist indicators (a single case may have multiple injuries); therefore, ",
  "percentages do not sum to 100%. Panel C is mutually exclusive and sums to 100.0%."
)

ft_4_3 <- flextable::flextable(t43_df) |>
  style_apa_flextable() |>
  flextable::bold(i = t43_bold_rows, j = 1) |>
  flextable::align(j = 2:3, align = "right", part = "all") |>
  flextable::add_footer_lines(t43_note) |>
  flextable::italic(part = "footer") |>
  flextable::fontsize(size = 9, part = "footer")

readr::write_csv(t43_df, file.path(config$dirs$tables, "Table_4_3_Injury_Patterns.csv"))

# --- Table 4.4: Focused Bivariate Associations (Option 1) ---------------------
biv_sum      <- res_biv$summary_table
t44_sections <- unique(biv_sum$section)
eff_col_name <- "Cram\u00e9r's V"

t44_blocks <- map(t44_sections, function(sec) {
  hdr <- tibble(`Association Tested` = sec, `Valid n` = "", `Test Method` = "",
                eff = "", `P-value` = "")
  names(hdr)[4] <- eff_col_name
  dat <- biv_sum |>
    filter(section == sec) |>
    transmute(
      `Association Tested` = paste0("   ", association),
      `Valid n`            = as.character(valid_n),
      `Test Method`        = statistic_display,
      eff                  = sprintf("%.3f", cramers_v),
      `P-value`            = p_display
    )
  names(dat)[4] <- eff_col_name
  bind_rows(hdr, dat)
})
t44_df        <- bind_rows(t44_blocks)
t44_bold_rows <- which(t44_df$`Valid n` == "")

t44_note <- paste0(
  "Note. Pearson's Chi-square expected-count assumptions were checked for every table; ",
  "because >20% of expected cells were <5 across all 8 tables, exact Fisher's test ",
  "(workspace = 2e7) was attempted first, with Monte Carlo simulation (B = 100,000, seed = 2026) ",
  "applied only where exact computation exceeded workspace limits. Associations are observational ",
  "and do not imply causality."
)

ft_4_4 <- flextable::flextable(t44_df) |>
  style_apa_flextable() |>
  flextable::bold(i = t44_bold_rows, j = 1) |>
  flextable::align(j = c(2, 4, 5), align = "right", part = "all") |>
  flextable::add_footer_lines(t44_note) |>
  flextable::italic(part = "footer") |>
  flextable::fontsize(size = 9, part = "footer")

readr::write_csv(t44_df, file.path(config$dirs$tables, "Table_4_4_Bivariate.csv"))

# ==============================================================================
# PART 2: PUBLICATION-GRADE APA 7TH FIGURES (300 DPI PNGs in figures/)
# ==============================================================================

# --- Figure 4.1: Dynamic Case Selection Flow Diagram --------------------------
flow_boxes <- tibble::tribble(
  ~xmin, ~xmax, ~ymin, ~ymax, ~xmid, ~ymid, ~label,
  1.0,   5.6,   7.8,   9.4,   3.3,   8.6,
  sprintf("Records identified in MNH autopsy dataset\n(n = %d)", n_imp),
  1.0,   5.6,   5.0,   6.6,   3.3,   5.8,
  sprintf("Records screened against eligibility criteria\n(Proposal Section 3.3; n = %d)", n_imp),
  6.4,   11.2,  4.8,   6.8,   8.8,   5.8,
  sprintf("Excluded (n = %d):\nInvalid / non-medicolegal manner of death\n(natural or unclassifiable cases)", n_excluded),
  1.0,   5.6,   1.8,   3.6,   3.3,   2.7,
  sprintf("Final analytical sample included\n(N = %d)\n[Valid specific cause of death: n = %d]", n_ready, n_valid_cod)
)

fig_4_1 <- ggplot() +
  geom_rect(data = flow_boxes,
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            fill = "white", color = "black", linewidth = 0.7) +
  geom_text(data = flow_boxes, aes(x = xmid, y = ymid, label = label),
            size = 3.5, lineheight = 1.2, color = "black") +
  geom_segment(aes(x = 3.3, y = 7.8, xend = 3.3, yend = 6.6),
               arrow = arrow(length = unit(0.22, "cm"), type = "closed"), linewidth = 0.7) +
  geom_segment(aes(x = 5.6, y = 5.8, xend = 6.4, yend = 5.8),
               arrow = arrow(length = unit(0.22, "cm"), type = "closed"), linewidth = 0.7) +
  geom_segment(aes(x = 3.3, y = 5.0, xend = 3.3, yend = 3.6),
               arrow = arrow(length = unit(0.22, "cm"), type = "closed"), linewidth = 0.7) +
  coord_cartesian(xlim = c(0.5, 11.6), ylim = c(1.2, 9.8), expand = FALSE) +
  theme_void(base_size = 11) +
  theme(plot.background = element_rect(fill = "white", color = NA))

ggsave(file.path(config$dirs$figures, "Figure_4_1_Case_Flow.png"),
       plot = fig_4_1, width = 7.5, height = 4.6, dpi = 300, bg = "white")

# --- Figure 4.2: Age-Sex Population Pyramid -----------------------------------
pyr_df <- res_desc$age_sex_pyramid_data |>
  mutate(plot_n = if_else(sex == "Male", -n, n))

max_n <- max(res_desc$age_sex_pyramid_data$n, na.rm = TRUE)
fig_4_2 <- ggplot(pyr_df, aes(x = age_group, y = plot_n, fill = sex)) +
  geom_col(width = 0.7, color = "black", linewidth = 0.4) +
  geom_hline(yintercept = 0, color = "black", linewidth = 0.5) +
  coord_flip() +
  scale_y_continuous(
    labels = function(x) abs(x),
    limits = c(-max_n * 1.15, max_n * 1.15),
    breaks = scales::pretty_breaks(n = 6)
  ) +
  scale_fill_manual(values = c("Male" = "#4A4A4A", "Female" = "#D3D3D3")) +
  labs(x = "Age Group", y = "Number of Cases (n)") +
  theme_apa7()

ggsave(file.path(config$dirs$figures, "Figure_4_2_Age_Sex_Pyramid.png"),
       plot = fig_4_2, width = 6.8, height = 4.4, dpi = 300, bg = "white")

# --- Figure 4.3: Specific Causes of Death with 95% Wilson CIs -----------------
fig_4_3 <- res_desc$cause_table |>
  mutate(category = fct_reorder(category, pct)) |>
  ggplot(aes(x = category, y = pct)) +
  geom_col(fill = "#4A4A4A", color = "black", width = 0.68, linewidth = 0.4) +
  geom_errorbar(aes(ymin = ci_low, ymax = ci_high), width = 0.22, linewidth = 0.5) +
  geom_text(aes(y = ci_high + 2.2, label = sprintf("%.1f%%", pct)), hjust = 0, size = 3.3) +
  coord_flip() +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(x = "Specific Cause of Death", y = "Percentage of Valid Cases (%, 95% Wilson CI)") +
  theme_apa7()

ggsave(file.path(config$dirs$figures, "Figure_4_3_Causes_of_Death.png"),
       plot = fig_4_3, width = 7.2, height = 4.5, dpi = 300, bg = "white")

# --- Figure 4.4: Specific Injury Types Grouped by Anatomical Region -----------
fig_4_4 <- res_desc$injury_table |>
  mutate(
    region = factor(region, levels = c("Head & Neck", "Chest", "Abdomen", "Extremities")),
    label  = fct_reorder(label, pct)
  ) |>
  ggplot(aes(x = label, y = pct, fill = region)) +
  geom_col(color = "black", width = 0.72, linewidth = 0.35) +
  coord_flip() +
  scale_fill_manual(values = c(
    "Head & Neck" = "#2B2B2B",
    "Chest"       = "#6E6E6E",
    "Abdomen"     = "#A6A6A6",
    "Extremities" = "#E0E0E0"
  )) +
  scale_y_continuous(limits = c(0, max(res_desc$injury_table$pct) * 1.15)) +
  labs(x = "Specific Injury Indicator", y = "Percentage of Autopsy Cases (%)") +
  theme_apa7(base_size = 10)

ggsave(file.path(config$dirs$figures, "Figure_4_4_Injury_Patterns.png"),
       plot = fig_4_4, width = 7.5, height = 6.0, dpi = 300, bg = "white")

# --- Figure 4.5: Injury Severity by Top 5 Specific Causes Heatmap -------------
short_levels <- str_replace(res_biv$top5_causes, "Road Traffic Collision \\(RTC\\)", "RTC")
fig_4_5 <- res_biv$severity_heatmap_data |>
  mutate(
    cause_short = str_replace(as.character(cause_specific), "Road Traffic Collision \\(RTC\\)", "RTC"),
    cause_short = factor(cause_short, levels = short_levels),
    text_col    = if_else(row_pct >= 55, "white", "black")
  ) |>
  ggplot(aes(x = cause_short, y = injury_severity, fill = row_pct)) +
  geom_tile(color = "black", linewidth = 0.5) +
  geom_text(aes(label = sprintf("%.1f%%\n(n=%d)", row_pct, n), color = text_col),
            size = 3.2, fontface = "bold", show.legend = FALSE) +
  scale_fill_gradient(low = "#FFFFFF", high = "#333333", name = "Row %") +
  scale_color_identity() +
  labs(x = "Top 5 Specific Causes of Death", y = "Injury Severity") +
  theme_apa7(base_size = 10) +
  theme(
    axis.line    = element_blank(),
    axis.ticks   = element_blank(),
    axis.text.x  = element_text(angle = 15, hjust = 1),
    axis.title.x = element_text(margin = margin(t = 10)),
    legend.title = element_text(face = "bold", size = 9, vjust = 0.8)
  )

ggsave(file.path(config$dirs$figures, "Figure_4_5_Severity_Cause_Heatmap.png"),
       plot = fig_4_5, width = 7.6, height = 4.9, dpi = 300, bg = "white")

# ==============================================================================
# SAVE CHECKPOINT
# ==============================================================================
results_06_tables_figures <- list(
  tables = list(
    table_4_1 = ft_4_1,
    table_4_2 = ft_4_2,
    table_4_3 = ft_4_3,
    table_4_4 = ft_4_4
  ),
  table_dfs = list(
    table_4_1 = t41_df,
    table_4_2 = t42_df,
    table_4_3 = t43_df,
    table_4_4 = t44_df
  ),
  figure_paths = list(
    fig_4_1 = here::here("figures", "Figure_4_1_Case_Flow.png"),
    fig_4_2 = here::here("figures", "Figure_4_2_Age_Sex_Pyramid.png"),
    fig_4_3 = here::here("figures", "Figure_4_3_Causes_of_Death.png"),
    fig_4_4 = here::here("figures", "Figure_4_4_Injury_Patterns.png"),
    fig_4_5 = here::here("figures", "Figure_4_5_Severity_Cause_Heatmap.png")
  )
)

message("[06_tables_figures] Built 4 APA flextables (dynamic bold rows, zero Variable ID) and 5 PNG figures.")
save_checkpoint(results_06_tables_figures, config$rds$tbl_fig, rds_dir = config$dirs$rds)
