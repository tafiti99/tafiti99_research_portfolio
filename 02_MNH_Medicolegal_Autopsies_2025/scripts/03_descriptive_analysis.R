# ==============================================================================
# 03_descriptive_analysis.R
# Project: 02_MNH_Medicolegal_Autopsies_2025
# Responsibility: Compute verified descriptive statistics & Wilson 95% CIs for
#                 Objectives 1, 2, and 3 per MNH_Autopsy_Chapter4_Blueprint_v1.xlsx
# Input:  results/rds/data_02_analysis_ready.rds
# Output: results/rds/results_03_descriptive.rds
# QA Reference: 03_PART_EXPLORATION/07-descriptive-statistics.qmd
# ==============================================================================

if (!exists("config")) source(here::here("scripts", "00_setup_config.R"), encoding = "UTF-8")

df_ready <- load_checkpoint(config$rds$ready, rds_dir = config$dirs$rds)
n_total  <- nrow(df_ready)

summarise_cat <- function(df, var_sym, drop_zero = FALSE) {
  var_name <- rlang::as_name(rlang::enquo(var_sym))
  df_valid <- df |> filter(!is.na({{ var_sym }}))
  n_valid  <- nrow(df_valid)
  n_miss   <- nrow(df) - n_valid

  tbl <- df_valid |>
    count(category = {{ var_sym }}, .drop = drop_zero, name = "n") |>
    mutate(
      valid_n   = n_valid,
      missing_n = n_miss,
      pct       = (n / n_valid) * 100
    )

  ci_df <- wilson_ci_pct(tbl$n, tbl$valid_n, conf_level = config$ci_level)
  bind_cols(tbl, ci_df) |>
    mutate(
      n_pct    = fmt_n_pct(n, valid_n),
      ci_95    = sprintf("%.1f\u2013%.1f%%", ci_low, ci_high),
      variable = var_name
    )
}

# ==============================================================================
# OBJECTIVE 1: DEMOGRAPHIC PROFILE & RECORD WINDOW (Table 4.1 & Figure 4.2)
# ==============================================================================
shapiro_age <- stats::shapiro.test(df_ready$age_years)
skew_age    <- sample_skewness(df_ready$age_years)

date_window <- list(
  min_date = min(df_ready$autopsy_date, na.rm = TRUE),
  max_date = max(df_ready$autopsy_date, na.rm = TRUE),
  by_year  = df_ready |>
    mutate(year = format(autopsy_date, "%Y")) |>
    count(year, name = "n")
)

age_summary <- df_ready |>
  summarise(
    n_valid         = sum(!is.na(age_years)),
    n_missing       = sum(is.na(age_years)),
    median          = median(age_years, na.rm = TRUE),
    q1              = unname(quantile(age_years, 0.25, na.rm = TRUE)),
    q3              = unname(quantile(age_years, 0.75, na.rm = TRUE)),
    iqr             = IQR(age_years, na.rm = TRUE),
    mean            = mean(age_years, na.rm = TRUE),
    sd              = sd(age_years, na.rm = TRUE),
    min             = min(age_years, na.rm = TRUE),
    max             = max(age_years, na.rm = TRUE),
    skewness        = skew_age,
    shapiro_w       = unname(shapiro_age$statistic),
    shapiro_p       = shapiro_age$p.value,
    primary_summary = if_else(
      shapiro_p < config$alpha | abs(skewness) >= config$skew_threshold,
      "Median (IQR)",
      "Mean (SD)"
    )
  )

age_group_table <- summarise_cat(df_ready, age_group, drop_zero = FALSE)
sex_table       <- summarise_cat(df_ready, sex, drop_zero = FALSE)

n_male   <- sex_table$n[sex_table$category == "Male"]
n_female <- sex_table$n[sex_table$category == "Female"]
male_to_female_ratio <- if_else(n_female > 0, n_male / n_female, NA_real_)

age_sex_pyramid_data <- df_ready |>
  filter(!is.na(age_group), !is.na(sex)) |>
  count(age_group, sex, .drop = FALSE, name = "n") |>
  mutate(pct_of_total = (n / n_total) * 100)

# ==============================================================================
# OBJECTIVE 2: MANNER & SPECIFIC CAUSES OF DEATH (Table 4.2 & Figure 4.3)
# ==============================================================================
manner_table <- summarise_cat(df_ready, manner_death, drop_zero = FALSE)

cause_table <- summarise_cat(df_ready, cause_specific, drop_zero = TRUE) |>
  arrange(desc(n))

final_cause_top10 <- df_ready |>
  filter(!is.na(final_cause)) |>
  mutate(final_cause_clean = str_squish(final_cause)) |>
  count(final_cause_clean, sort = TRUE, name = "n") |>
  mutate(pct = (n / n_total) * 100) |>
  slice_head(n = 10)

notes_summary <- df_ready |>
  filter(!is.na(notes)) |>
  count(notes, sort = TRUE, name = "n")

# ==============================================================================
# OBJECTIVE 3: ANATOMICAL PATTERNS OF INJURIES (Table 4.3 & Figure 4.4)
# ==============================================================================
region_labels <- c(
  region_head_neck   = "Head & Neck",
  region_chest       = "Chest",
  region_abdomen     = "Abdomen",
  region_extremities = "Extremities"
)

region_table <- df_ready |>
  summarise(across(all_of(names(region_labels)), ~ sum(.x == 1L, na.rm = TRUE))) |>
  pivot_longer(everything(), names_to = "variable", values_to = "n") |>
  mutate(
    region  = unname(region_labels[variable]),
    valid_n = n_total,
    pct     = (n / valid_n) * 100
  )

region_table <- bind_cols(region_table, wilson_ci_pct(region_table$n, region_table$valid_n, config$ci_level)) |>
  mutate(
    n_pct = fmt_n_pct(n, valid_n),
    ci_95 = sprintf("%.1f\u2013%.1f%%", ci_low, ci_high)
  ) |>
  arrange(desc(n))

injury_meta <- tibble::tribble(
  ~variable,             ~label,                          ~region,
  "skull_fracture",      "Skull fracture",                "Head & Neck",
  "epidural",            "Epidural hematoma",             "Head & Neck",
  "subdural",            "Subdural hematoma",             "Head & Neck",
  "subarachnoid",        "Subarachnoid hemorrhage",       "Head & Neck",
  "intracerebral",       "Intracerebral hemorrhage",      "Head & Neck",
  "brain_injury",        "Brain parenchymal injury",      "Head & Neck",
  "cervical_neck",       "Cervical spine / neck injury",  "Head & Neck",
  "rib_fracture",        "Rib fracture(s)",               "Chest",
  "flail_chest",         "Flail chest",                   "Chest",
  "hemothorax",          "Hemothorax",                    "Chest",
  "pneumothorax",        "Pneumothorax",                  "Chest",
  "lung_injury",         "Lung injury",                   "Chest",
  "heart_vessel",        "Heart / great vessel injury",   "Chest",
  "liver_injury",        "Liver injury",                  "Abdomen",
  "spleen_injury",       "Spleen injury",                 "Abdomen",
  "kidney_injury",       "Kidney injury",                 "Abdomen",
  "gi_injury",           "Gastrointestinal injury",       "Abdomen",
  "intraabd_bleeding",   "Other intra-abdominal bleeding","Abdomen",
  "upper_limb_fracture", "Upper limb fracture(s)",        "Extremities",
  "lower_limb_fracture", "Lower limb fracture(s)",        "Extremities",
  "limb_vascular",       "Major limb vascular injury",    "Extremities"
)

injury_counts <- df_ready |>
  summarise(across(all_of(injury_meta$variable), ~ sum(.x == 1L, na.rm = TRUE))) |>
  pivot_longer(everything(), names_to = "variable", values_to = "n")

injury_table <- injury_meta |>
  left_join(injury_counts, by = "variable") |>
  mutate(
    valid_n = n_total,
    pct     = (n / valid_n) * 100
  )

injury_table <- bind_cols(injury_table, wilson_ci_pct(injury_table$n, injury_table$valid_n, config$ci_level)) |>
  mutate(
    n_pct = fmt_n_pct(n, valid_n),
    ci_95 = sprintf("%.1f\u2013%.1f%%", ci_low, ci_high)
  ) |>
  arrange(factor(region, levels = c("Head & Neck", "Chest", "Abdomen", "Extremities")), desc(n))

body_regions_table    <- summarise_cat(df_ready |> mutate(body_regions_f = factor(body_regions_calc, levels = 0:4)),
                                       body_regions_f, drop_zero = FALSE)
injury_severity_table <- summarise_cat(df_ready, injury_severity, drop_zero = FALSE)
polytrauma_table      <- summarise_cat(df_ready, polytrauma_status, drop_zero = FALSE)

results_03_descriptive <- list(
  n_analytical          = n_total,
  n_valid_cause         = sum(!is.na(df_ready$cause_specific)),
  date_window           = date_window,
  age_summary           = age_summary,
  age_group_table       = age_group_table,
  sex_table             = sex_table,
  male_to_female_ratio  = male_to_female_ratio,
  age_sex_pyramid_data  = age_sex_pyramid_data,
  manner_table          = manner_table,
  cause_table           = cause_table,
  final_cause_top10     = final_cause_top10,
  notes_summary         = notes_summary,
  region_table          = region_table,
  injury_table          = injury_table,
  body_regions_table    = body_regions_table,
  injury_severity_table = injury_severity_table,
  polytrauma_table      = polytrauma_table
)

message(sprintf(
  "[03_descriptive_analysis] Complete: N=%d | Median age=%.1f (IQR %.1f-%.1f, skew=%.2f) | Valid causes=%d",
  n_total, age_summary$median, age_summary$q1, age_summary$q3,
  age_summary$skewness, results_03_descriptive$n_valid_cause
))

save_checkpoint(results_03_descriptive, config$rds$descr, rds_dir = config$dirs$rds)
