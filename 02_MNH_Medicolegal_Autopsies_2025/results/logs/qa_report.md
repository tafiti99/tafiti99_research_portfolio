# Stage 07 Quality Assurance Report - `02_MNH_Medicolegal_Autopsies_2025`

- **Timestamp:** 2026-12-20 16:10:39
- **Intake N:** 202 | **Excluded:** 13 | **Final Analytical N:** 189 | **Valid Specific Cause n:** 182
- **All 12 Automated QA Checks Passed:** **YES**

| QA Check | Passed | Details |
| :--- | :---: | :--- |
| 1. Intake N matches cleaning_log initial n_before | PASS | imported=202, log_start=202 |
| 2. Final analytical N matches descriptive checkpoint | PASS | analysis_ready=189, descriptive=189 |
| 3. Zero duplicate study_id and autopsy_no in analytical sample | PASS | unique_id=189, unique_pm=189, N=189 |
| 4. Sex percentages sum to 100.0% | PASS | sum=100.00% |
| 5. Manner of death percentages sum to 100.0% | PASS | sum=100.00% (N=189) |
| 6. Specific cause of death percentages sum to 100.0% within valid n | PASS | sum=100.00% (valid n=182) |
| 7. Injury severity percentages sum to 100.0% (mutually exclusive) | PASS | sum=100.00% |
| 8. Multiple-response regional percentages exceed 100% (non-mutually exclusive) | PASS | sum=151.3% (expected >100%) |
| 9. All Wilson 95% CIs bounded cleanly within [0, 100] and bracket point estimates | PASS | Verified across manner, cause, region, and severity tables |
| 10. All 8 bivariate tests have valid p-values [0,1] and Cramer's V [0,1] | PASS | n_tests=8, valid_n=182 |
| 11. Zero Variable ID columns in final publishable Tables 4.1-4.4 | PASS | All 4 display table headers verified clean |
| 12. All 5 publication PNG figures exist and are >10 KB | PASS | 5 / 5 PNG figures verified |
