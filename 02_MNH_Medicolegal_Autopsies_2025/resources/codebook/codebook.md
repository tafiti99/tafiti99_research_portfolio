# Codebook & Master Metadata — `02_MNH_Medicolegal_Autopsies_2025` (v1.0)

> **Authoritative Workbook:** `resources/codebook/MNH_Autopsy_Master_Metadata_v1.xlsx` (7 sheets)
> **Instrument Alignment:** Proposal Appendix I — **Sections A, B, C (`8.1`–`8.4`), and D** (32 raw columns + 8 derived variables = 40 total)
> **A Priori Rule:** Contains definitions and pre-specified validation/exclusion rules only (no post-analysis exclusion counts).

## 1. Raw Variables (`V001`–`V032` — Exact Proposal Appendix I Mapping)
| ID | Qn ID | Section | Variable | Type | Role | Label |
| :--- | :--- | :--- | :--- | :--- | :--- | :--- |
| `V001` | `A1` | Section A: General Information | `study_id` | identifier | identifier | Study ID / Case Number |
| `V002` | `A2` | Section A: General Information | `autopsy_no` | identifier | identifier | Autopsy Report Number |
| `V003` | `A3` | Section A: General Information | `autopsy_date` | date | metadata | Date of Autopsy |
| `V004` | `A4` | Section A: General Information | `age_years` | numeric | demographic | Age (Years) |
| `V005` | `A5` | Section A: General Information | `sex` | categorical | demographic | Sex |
| `V006` | `B1` | Section B: Circumstances of Death | `manner_death` | categorical | eligibility_and_outcome | Manner of Death (Select one) |
| `V007` | `B2` | Section B: Circumstances of Death | `cause_specific` | categorical | primary_outcome | Specific Cause of Death (Select primary cause) |
| `V008` | `B2b` | Section B: Circumstances of Death | `cause_other` | text | ancillary | Other Specific Cause (specify if B2 = 10) |
| `V009` | `C-8.1a` | Section C: Anatomical Pattern (8.1 Head & Neck) | `skull_fracture` | binary_multi | injury_indicator | Skull Fracture |
| `V010` | `C-8.1b` | Section C: Anatomical Pattern (8.1 Head & Neck) | `epidural` | binary_multi | injury_indicator | Intracranial Hemorrhage — Epidural Hematoma |
| `V011` | `C-8.1c` | Section C: Anatomical Pattern (8.1 Head & Neck) | `subdural` | binary_multi | injury_indicator | Intracranial Hemorrhage — Subdural Hematoma |
| `V012` | `C-8.1d` | Section C: Anatomical Pattern (8.1 Head & Neck) | `subarachnoid` | binary_multi | injury_indicator | Intracranial Hemorrhage — Subarachnoid Hemorrhage |
| `V013` | `C-8.1e` | Section C: Anatomical Pattern (8.1 Head & Neck) | `intracerebral` | binary_multi | injury_indicator | Intracranial Hemorrhage — Intracerebral Hemorrhage |
| `V014` | `C-8.1f` | Section C: Anatomical Pattern (8.1 Head & Neck) | `brain_injury` | binary_multi | injury_indicator | Brain Injury (contusion, laceration, edema) |
| `V015` | `C-8.1g` | Section C: Anatomical Pattern (8.1 Head & Neck) | `cervical_neck` | binary_multi | injury_indicator | Cervical Spine / Neck Injury |
| `V016` | `C-8.2a` | Section C: Anatomical Pattern (8.2 Chest) | `rib_fracture` | binary_multi | injury_indicator | Rib Fracture(s) |
| `V017` | `C-8.2b` | Section C: Anatomical Pattern (8.2 Chest) | `flail_chest` | binary_multi | injury_indicator | Flail Chest |
| `V018` | `C-8.2c` | Section C: Anatomical Pattern (8.2 Chest) | `hemothorax` | binary_multi | injury_indicator | Hemothorax (blood in chest cavity) |
| `V019` | `C-8.2d` | Section C: Anatomical Pattern (8.2 Chest) | `pneumothorax` | binary_multi | injury_indicator | Pneumothorax (air in chest cavity) |
| `V020` | `C-8.2e` | Section C: Anatomical Pattern (8.2 Chest) | `lung_injury` | binary_multi | injury_indicator | Lung Injury (contusion, laceration) |
| `V021` | `C-8.2f` | Section C: Anatomical Pattern (8.2 Chest) | `heart_vessel` | binary_multi | injury_indicator | Heart / Great Vessel Injury |
| `V022` | `C-8.3a` | Section C: Anatomical Pattern (8.3 Abdomen) | `liver_injury` | binary_multi | injury_indicator | Liver Injury (laceration, contusion) |
| `V023` | `C-8.3b` | Section C: Anatomical Pattern (8.3 Abdomen) | `spleen_injury` | binary_multi | injury_indicator | Spleen Injury (laceration, rupture) |
| `V024` | `C-8.3c` | Section C: Anatomical Pattern (8.3 Abdomen) | `kidney_injury` | binary_multi | injury_indicator | Kidney Injury |
| `V025` | `C-8.3d` | Section C: Anatomical Pattern (8.3 Abdomen) | `gi_injury` | binary_multi | injury_indicator | Gastrointestinal Injury (stomach, bowel perforation) |
| `V026` | `C-8.3e` | Section C: Anatomical Pattern (8.3 Abdomen) | `intraabd_bleeding` | binary_multi | injury_indicator | Other Intra-abdominal Bleeding |
| `V027` | `C-8.4a` | Section C: Anatomical Pattern (8.4 Extremities) | `upper_limb_fracture` | binary_multi | injury_indicator | Upper Limb Fracture(s) |
| `V028` | `C-8.4b` | Section C: Anatomical Pattern (8.4 Extremities) | `lower_limb_fracture` | binary_multi | injury_indicator | Lower Limb Fracture(s) |
| `V029` | `C-8.4c` | Section C: Anatomical Pattern (8.4 Extremities) | `limb_vascular` | binary_multi | injury_indicator | Major Vascular Injury in Limb(s) |
| `V030` | `D1` | Section D: Summary | `body_regions` | numeric | ancillary_audit | Total Number of Body Regions with Major Injuries (manual count, 0–4) |
| `V031` | `D2` | Section D: Summary | `final_cause` | text | narrative_summary | Final Cause of Death (narrative autopsy report summary) |
| `V032` | `D3` | Section D: Summary | `notes` | text | ancillary_text | Notes (other significant findings or co-morbidities) |

## 2. Derived Variables (`V033`–`V040`)
| ID | Variable | Operation | Definition |
| :--- | :--- | :--- | :--- |
| `V033` | `age_group` | categorize | 0–17 = Child; 18–29 = Young Adult; 30–44 = Adult; 45–64 = Middle Age; >=65 = Elderly. |
| `V034` | `region_head_neck` | any_binary | 1 if any Section C (8.1 Head & Neck) injury indicator = 1, else 0. |
| `V035` | `region_chest` | any_binary | 1 if any Section C (8.2 Chest) injury indicator = 1, else 0. |
| `V036` | `region_abdomen` | any_binary | 1 if any Section C (8.3 Abdomen) injury indicator = 1, else 0. |
| `V037` | `region_extremities` | any_binary | 1 if any Section C (8.4 Extremities) injury indicator = 1, else 0. |
| `V038` | `body_regions_calc` | sum | Programmatic count of major anatomical regions injured (0–4). |
| `V039` | `injury_severity` | categorize | 0 = No major injury; 1 = Single region; 2 = Two regions; >=3 = Polytrauma. |
| `V040` | `polytrauma_status` | collapse | 0 = No major injury; 1–2 = Single/Two regions; >=3 = Polytrauma (>=3 regions). |

## 3. Pre-Specified Validation & Cleaning Rules (`R001`–`R010`)
| Rule | Variable(s) | Action | Rule Description |
| :--- | :--- | :--- | :--- |
| `R001` | `V006` | `convert_to_NA_and_exclude` | Per Proposal Section 3.3, only unnatural medico-legal deaths (codes 1–4) are eligible. Values outside 1–4 or missing are converted to NA, logged in cleaning_log.csv, and excluded. |
| `R002` | `V007` | `convert_to_NA_and_log` | Allowed specific cause codes are 1–10. Any value outside 1–10 is converted to NA, logged in cleaning_log.csv, and excluded only from cause-specific denominators. |
| `R003` | `V008` | `require_if_10_else_NA` | cause_other applies only when cause_specific = 10 (Other). |
| `R004` | `V009..V029` | `recode_to_0_and_log` | Section C uses check-all-that-apply binary indicators (0=Absent, 1=Present). Any blank/NA cell is recoded to 0 (Absent) and explicitly logged in cleaning_log.csv. |
| `R005` | `V030` | `flag_and_recalculate` | Manual count of injured body regions must be 0–4. Preserve raw V030 for audit and derive V038 (body_regions_calc) programmatically from V034–V037. |
| `R006` | `V004` | `flag` | Age in completed years must be within plausible biological range 0–120. |
| `R007` | `V002` | `normalize_spacing_assert_unique` | Normalize whitespace in autopsy_no (e.g., trim double spaces) and verify uniqueness across records. |
| `R008` | `V003` | `parse_date_multi` | Parse date strings safely via lubridate::parse_date_time(orders = c('mdy','ymd','dmy')) and flag any unparseable dates. |
| `R009` | `V001` | `assert_unique` | Confirm zero duplicate study_id records. |
| `R010` | `V032` | `standardize_text` | Trim whitespace and standardize capitalization in free-text notes for descriptive review. |
