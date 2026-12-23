# ==============================================================================
# 02_validate_clean_derive.R
# Project: 02_MNH_Medicolegal_Autopsies_2025
# Responsibility:
#   1. Validate raw data (types, missingness, duplicates, allowed ranges/codes)
#   2. Apply pre-specified cleaning & exclusion rules R001-R010 (all logged)
#   3. Derive V033-V040 per MNH_Autopsy_Master_Metadata_v1.xlsx
#   4. Save Stage 04 diagnostic plots (missingness & age normality check)
# Input:  results/rds/data_01_imported.rds
# Output: results/rds/data_02_analysis_ready.rds + logs + diagnostic PNGs
# QA Reference: 01_PART_FOUNDATIONS/04-understanding-variables.qmd,
#               04_PART_CLEANING/09-data-cleaning-and-wrangling.qmd,
#               04_PART_CLEANING/10-handling-missing-data.qmd
# ==============================================================================

if (!exists("config")) source(here::here("scripts", "00_setup_config.R"), encoding = "UTF-8")

df_raw <- load_checkpoint(config$rds$raw, rds_dir = config$dirs$rds)

# Pure helper (zero <<- side effects) to build one cleaning_log row
make_log_row <- function(step_id, rule_desc, n_before, n_after, n_affected) {
  tibble(
    step       = step_id,
    rule       = rule_desc,
    n_before   = as.integer(n_before),
    n_after    = as.integer(n_after),
    n_affected = as.integer(n_affected)
  )
}

# ==============================================================================
# 1. PRE-CLEANING VALIDATION AUDIT -> results/logs/validation_log.csv
# ==============================================================================
validation_log <- tibble(
  variable    = names(df_raw),
  class       = map_chr(df_raw, ~ paste(class(.x), collapse = "/")),
  n_total     = nrow(df_raw),
  n_missing   = map_int(df_raw, ~ sum(is.na(.x))),
  pct_missing = round(100 * n_missing / nrow(df_raw), 2),
  n_unique    = map_int(df_raw, ~ n_distinct(.x, na.rm = TRUE))
)
append_audit_log(validation_log, "validation_log.csv", logs_dir = config$dirs$logs)

diag_miss_plot <- validation_log |>
  mutate(variable = fct_reorder(variable, pct_missing)) |>
  ggplot(aes(x = variable, y = pct_missing)) +
  geom_col(fill = "#1F4E78", width = 0.7) +
  coord_flip() +
  labs(
    title    = "Diagnostic: Pre-Cleaning Missingness by Variable",
    subtitle = sprintf("Intake dataset: N = %d records, %d variables", nrow(df_raw), ncol(df_raw)),
    x        = NULL,
    y        = "Missing (%)"
  ) +
  theme_tafiti99(base_size = 9)

ggsave(
  filename = file.path(config$dirs$diag_fig, "diag_missingness.png"),
  plot     = diag_miss_plot,
  width    = 7, height = 6.5, dpi = 300, bg = "white"
)

# ==============================================================================
# 2. DOCUMENTED CLEANING & EXCLUSION RULES (R001-R010) -> cleaning_log.csv
# ==============================================================================
df_work <- df_raw
log_rows <- list()

# R009: Check exact duplicate rows
n_dup_rows <- sum(duplicated(df_work))
if (n_dup_rows > 0) {
  n_b <- nrow(df_work)
  df_work <- distinct(df_work)
  log_rows <- c(log_rows, list(make_log_row("R009", "Remove exact duplicate rows", n_b, nrow(df_work), n_dup_rows)))
} else {
  log_rows <- c(log_rows, list(make_log_row("R009", "Duplicate row check (0 duplicates found)", nrow(df_work), nrow(df_work), 0L)))
}

# R007: Normalize spacing in autopsy_no
orig_pm <- df_work$autopsy_no
df_work <- df_work |>
  mutate(
    autopsy_no = str_squish(as.character(autopsy_no)),
    autopsy_no = str_replace(autopsy_no, "^PM\\s*(\\d+)$", "PM \\1")
  )
n_pm_fixed <- sum(orig_pm != df_work$autopsy_no, na.rm = TRUE)
log_rows <- c(log_rows, list(make_log_row("R007", "Normalize autopsy_no spacing to 'PM <digits>'", nrow(df_work), nrow(df_work), n_pm_fixed)))

# R008: Parse autopsy_date robustly
raw_dates <- df_work$autopsy_date
parsed_dates <- as.Date(lubridate::parse_date_time(raw_dates, orders = c("mdy", "ymd", "dmy"), quiet = TRUE))
n_date_fail <- sum(!is.na(raw_dates) & is.na(parsed_dates))
if (n_date_fail > 0) warning(sprintf("[R008] %d autopsy_date values failed parsing.", n_date_fail))
df_work <- df_work |> mutate(autopsy_date = parsed_dates)
log_rows <- c(log_rows, list(make_log_row("R008", "Parse autopsy_date to ISO Date (0 parse failures expected)", nrow(df_work), nrow(df_work), n_date_fail)))

# R004: Recode NA in Section C binary injury indicators (V009-V029) to 0L
n_inj_na <- sum(is.na(df_work[config$all_injury_vars]))
df_work <- df_work |>
  mutate(across(all_of(config$all_injury_vars), ~ if_else(is.na(.x), 0L, as.integer(.x))))
log_rows <- c(log_rows, list(make_log_row("R004", "Recode NA in Section C binary injury checkboxes to 0 (Absent)", nrow(df_work), nrow(df_work), n_inj_na)))

# R001: Eligibility filter -- manner_death must be in 1:4
n_b <- nrow(df_work)
n_invalid_manner <- sum(!(df_work$manner_death %in% 1:4) | is.na(df_work$manner_death))
df_work <- df_work |>
  mutate(manner_death = if_else(manner_death %in% 1:4, as.integer(manner_death), NA_integer_)) |>
  filter(!is.na(manner_death))
log_rows <- c(log_rows, list(make_log_row(
  "R001", "Exclude cases with invalid/non-medicolegal manner_death (outside 1-4) per Proposal Sec 3.3",
  n_b, nrow(df_work), n_invalid_manner
)))

# R002: Convert invalid cause_specific codes (outside 1:10) to NA
n_invalid_cause <- sum(!is.na(df_work$cause_specific) & !(df_work$cause_specific %in% 1:10))
df_work <- df_work |>
  mutate(cause_specific = if_else(cause_specific %in% 1:10, as.integer(cause_specific), NA_integer_))
log_rows <- c(log_rows, list(make_log_row("R002", "Convert out-of-range cause_specific codes (outside 1-10) to NA", nrow(df_work), nrow(df_work), n_invalid_cause)))

# R003: Conditional skip for cause_other
n_other_clean <- sum(as.character(df_work$cause_other) == "0", na.rm = TRUE)
df_work <- df_work |>
  mutate(cause_other = if_else(
    cause_specific == 10L & !is.na(cause_other) & as.character(cause_other) != "0",
    str_squish(as.character(cause_other)),
    NA_character_
  ))
log_rows <- c(log_rows, list(make_log_row("R003", "Set cause_other to NA unless cause_specific == 10 (Other)", nrow(df_work), nrow(df_work), n_other_clean)))

# R006: Check biological range for age_years (0-120)
n_age_oor <- sum(df_work$age_years < 0 | df_work$age_years > 120, na.rm = TRUE)
log_rows <- c(log_rows, list(make_log_row("R006", "Validate age_years within 0-120 years (out-of-range count)", nrow(df_work), nrow(df_work), n_age_oor)))

# R010: Standardize free-text notes
df_work <- df_work |>
  mutate(
    notes = str_to_lower(str_squish(as.character(notes))),
    notes = if_else(str_detect(notes, "alcohol"), "alcohol intoxication/consumption", notes)
  )
log_rows <- c(log_rows, list(make_log_row("R010", "Standardize whitespace/casing in free-text notes", nrow(df_work), nrow(df_work), sum(!is.na(df_work$notes)))))

# ==============================================================================
# 3. APPLY FACTOR LABELS & DERIVE V033-V040 (PURE ASCII UNICODE ESCAPES)
# ==============================================================================
age_levels <- c(
  "Child (0\u201317 years)",
  "Young Adult (18\u201329 years)",
  "Adult (30\u201344 years)",
  "Middle Age (45\u201364 years)",
  "Elderly (\u226565 years)"
)
sev_levels <- c(
  "No major injury (0 regions)",
  "Single region (1 region)",
  "Two regions (2 regions)",
  "Polytrauma (\u22653 regions)"
)
poly_levels <- c(
  "No major injury (0 regions)",
  "Single/Two regions (1\u20132 regions)",
  "Polytrauma (\u22653 regions)"
)

df_ready <- df_work |>
  rename(body_regions_raw = body_regions) |>
  mutate(
    sex = factor(sex, levels = c(1L, 2L), labels = c("Male", "Female")),
    manner_death = factor(
      manner_death,
      levels = 1:4,
      labels = c("Accident", "Homicide", "Suicide", "Undetermined")
    ),
    cause_specific = factor(
      cause_specific,
      levels = 1:10,
      labels = c(
        "Road Traffic Collision (RTC)",
        "Gunshot Wound",
        "Assault - Sharp Force",
        "Assault - Blunt Force",
        "Fall from Height",
        "Poisoning",
        "Burns / Thermal Injury",
        "Asphyxia",
        "Electrocution",
        "Other"
      )
    ),
    age_group = case_when(
      age_years >= 0  & age_years <= 17 ~ age_levels[1],
      age_years >= 18 & age_years <= 29 ~ age_levels[2],
      age_years >= 30 & age_years <= 44 ~ age_levels[3],
      age_years >= 45 & age_years <= 64 ~ age_levels[4],
      age_years >= 65                   ~ age_levels[5],
      TRUE                              ~ NA_character_
    ),
    age_group = factor(age_group, levels = age_levels),
    region_head_neck   = as.integer(if_any(all_of(config$injury_vars$head_neck),   ~ .x == 1L)),
    region_chest       = as.integer(if_any(all_of(config$injury_vars$chest),       ~ .x == 1L)),
    region_abdomen     = as.integer(if_any(all_of(config$injury_vars$abdomen),     ~ .x == 1L)),
    region_extremities = as.integer(if_any(all_of(config$injury_vars$extremities), ~ .x == 1L)),
    body_regions_calc  = region_head_neck + region_chest + region_abdomen + region_extremities,
    injury_severity = case_when(
      body_regions_calc == 0L ~ sev_levels[1],
      body_regions_calc == 1L ~ sev_levels[2],
      body_regions_calc == 2L ~ sev_levels[3],
      body_regions_calc >= 3L ~ sev_levels[4],
      TRUE                    ~ NA_character_
    ),
    injury_severity = factor(injury_severity, levels = sev_levels),
    polytrauma_status = case_when(
      body_regions_calc == 0L          ~ poly_levels[1],
      body_regions_calc %in% c(1L, 2L) ~ poly_levels[2],
      body_regions_calc >= 3L          ~ poly_levels[3],
      TRUE                             ~ NA_character_
    ),
    polytrauma_status = factor(polytrauma_status, levels = poly_levels)
  )

# R005: Audit manual body_regions_raw vs programmatic body_regions_calc
n_region_mismatch <- sum(df_ready$body_regions_raw != df_ready$body_regions_calc, na.rm = TRUE)
log_rows <- c(log_rows, list(make_log_row(
  "R005", "Recalculate body_regions_calc (0-4) from Section C flags (mismatches vs raw manual D1)",
  nrow(df_ready), nrow(df_ready), n_region_mismatch
)))

cleaning_log <- bind_rows(log_rows)
append_audit_log(cleaning_log, "cleaning_log.csv", logs_dir = config$dirs$logs)

# ==============================================================================
# 4. POST-CLEANING ASSERTIONS & AGE NORMALITY DIAGNOSTIC
# ==============================================================================
stopifnot(
  n_distinct(df_ready$study_id)     == nrow(df_ready),
  n_distinct(df_ready$autopsy_no)   == nrow(df_ready),
  all(df_ready$body_regions_calc %in% 0:4),
  sum(is.na(df_ready$manner_death)) == 0
)

shapiro_age <- stats::shapiro.test(df_ready$age_years)
skew_age    <- sample_skewness(df_ready$age_years)

age_diag_plot <- ggplot(df_ready, aes(x = age_years)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 5, fill = "#1F4E78", color = "white", alpha = 0.85) +
  geom_density(color = "#C0392B", linewidth = 0.9) +
  labs(
    title    = "Diagnostic: Age Distribution & Normality Check (Analytical Sample)",
    subtitle = sprintf(
      "N = %d | Median = %.1f (IQR %.1f\u2013%.1f) | Skewness = %.2f | Shapiro-Wilk W = %.3f, p = %s",
      nrow(df_ready),
      median(df_ready$age_years, na.rm = TRUE),
      quantile(df_ready$age_years, 0.25, na.rm = TRUE),
      quantile(df_ready$age_years, 0.75, na.rm = TRUE),
      skew_age,
      unname(shapiro_age$statistic),
      fmt_p(shapiro_age$p.value)
    ),
    x = "Age (years)",
    y = "Density"
  ) +
  theme_tafiti99(base_size = 10)

ggsave(
  filename = file.path(config$dirs$diag_fig, "diag_age_distribution.png"),
  plot     = age_diag_plot,
  width    = 7.5, height = 4.5, dpi = 300, bg = "white"
)

message(sprintf(
  "[02_validate_clean_derive] Complete: N_imported=%d -> N_ready=%d | Dates: %s to %s | Skew=%.2f | Shapiro p=%s",
  nrow(df_raw), nrow(df_ready),
  min(df_ready$autopsy_date, na.rm = TRUE), max(df_ready$autopsy_date, na.rm = TRUE),
  skew_age, fmt_p(shapiro_age$p.value)
))

save_checkpoint(df_ready, config$rds$ready, rds_dir = config$dirs$rds)
