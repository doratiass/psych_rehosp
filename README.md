# Predicting psychosis-related rehospitalization after a first psychosis hospitalization

## Study

This repository contains the analysis code for a retrospective cohort study of adults (18–65 years) with a first psychosis-related hospitalization in Clalit Health Services (CHS), Israel, with index admissions in 2016–2018. The outcome is a psychosis-related psychiatric rehospitalization within 5 years of discharge from the index admission. An XGBoost model built from routinely collected electronic health record data (demographics, diagnoses, health-care use, laboratory tests, medications and imaging) is compared, on the same held-out test-set patients, with rehospitalization risk estimated by psychiatrists who reviewed each case in a dedicated rating app (`ranking_app/`).

> **TODO(landmark-30d):** the outcome is now defined from a landmark at day 30 after discharge: patients who were rehospitalized, died or left CHS within 30 days of discharge are excluded, and events are qualifying rehospitalizations on days 31 to 5 years after discharge (`landmark_days` in `01 - data cleaning.R`). Post-discharge antipsychotic predictors use days 0–30 after discharge and end at the landmark. After the analysis is rerun, the manuscript must be updated: outcome definition in the Methods, the new exclusion in the Methods and flow diagram, Table 1 numbers, the description of the psychiatrist task (the patient was known to be alive, in CHS and not readmitted at day 30), and the "available at or before discharge" wording in the Discussion. All affected code is marked `TODO(landmark-30d)`.

## Scripts and run order

Run all scripts from the repository root.

| Step | Script | What it does |
|---|---|---|
| 0 | `00 - functions.R` | Packages, lookup tables (facilities, departments, referrals, visit types, ATC groups), model parameters, variable labels and helper functions for evaluation and plotting. Sourced by the other scripts. |
| 0 | `00 - labs.R` | Laboratory test dictionary and lab feature/QC helpers. Sourced by `01`. |
| 0 | `00 - diagnosis.R` | Reads the diagnoses extract, normalises ICD-10 codes and flags psychosis codes, mental-health groups and delirium/dementia/neurodegenerative codes. Writes `data/all_diag.RData`. |
| 1 | `01 - data cleaning.R` | Builds the cohort: index admission = earliest psychosis hospitalization in all available data, exclusion of any prior psychosis diagnosis and of prior or concurrent delirium/dementia/neurodegenerative disorders, 5-year outcome window from discharge with complete follow-up (day-30 landmark), predictor engineering. Writes `data/cohort.RData` and the flow-diagram counts. |
| 2 | `02 - model_fitting.R` | Table 1, train/test split (test set = the psychiatrist-rated patients, rebuilt from the rating files in `data/ranking/`), Boruta feature selection, XGBoost tuning (250-point space-filling grid, 10-fold CV) and final fit. |
| 3 | `03 - model evaluation.R` | Model vs psychiatrists on the same rated test patients: ROC-AUC with bootstrap CIs, calibration (Brier score, ICI, intercept, slope), inter-rater agreement (ICC), subgroup calibration-in-the-large and decision curve analysis. |
| 4 | `04 - model explanation.R` | SHAP importance and dependence plots (shapviz). |
| 6 | `06 - Supp.R` | Supplementary Table 3 (variable metadata), recalibration map of the model probabilities, random-outcome sanity check, and the patient export for the rating app. |

```r
source("00 - diagnosis.R")
source("01 - data cleaning.R")      # sources 00 - functions.R and 00 - labs.R
source("02 - model_fitting.R")
source("03 - model evaluation.R")
source("04 - model explanation.R")
source("06 - Supp.R")
```

Scripts `03`, `04` and `06` load `data/model_data.RData` themselves and can be run on their own once `02` has been run. `02` is computationally heavy (Boruta and a 64-worker tuning cluster; change `cores` to suit the machine).

**Train/test split.** The original 75/25 random split was made before a seed was set and cannot be regenerated. All test-set patients were rated in the rating app, so `02` rebuilds the test set from the rated case IDs with `rsample::make_splits()`. It reports how many rated IDs are still in the cohort and writes `export/split_summary.csv`.

## Outputs

| File | Script | Manuscript item |
|---|---|---|
| `export/consort.txt` | 01 | Patient flow diagram (counts for every exclusion step) |
| `export/tbl_1.docx` | 02 | Table 1 |
| `export/split_summary.csv` | 02 | Train/test sizes and event rates |
| `export/ml_vs_md_rating_design.csv` | 03 | Psychiatrist rating design (ratings per psychiatrist, cases rated by all three) |
| `export/ml_vs_md_performance.csv` | 03 | Discrimination and calibration metrics, model vs psychiatrists |
| `export/fig1.pdf` | 03 | Fig. 1: ROC curves and calibration plot |
| `export/fig2.pdf` | 03 | Fig. 2: decision curve analysis |
| `export/fig3.pdf` | 03 | Fig. 3: subgroup calibration-in-the-large |
| `export/fig4.pdf` | 04 | Fig. 4: SHAP importance and dependence plots |
| `export/supp_tbl_3_variables.csv` | 06 | Supplementary Table 3: variables, types and values |
| `export/model_recalibration.csv` | 06 | Map from raw to recalibrated model probability |
| `export/random_outcome_check.csv` | 06 | ROC-AUC against a permuted test-set outcome (expected ≈ 0.5) |
| `export/ranking_app_patients.csv` | 06 | Rating-app input built from the real test set (secure server only; copy to the app's data folder) |
| `export/xgb_model.json`, `data/final_xgb_fit.rds` | 02 | Final fitted model |
| `export/session_info_*.txt` | all | R session information for each run |
| `data/all_diag.RData`, `data/cohort.RData`, `data/model_data.RData`, `data/rating_data.RData`, `data/lab_qc_*.csv` | 00–03 | Intermediate patient-level data (never committed) |

## Configuration

| Environment variable | Used by | Default | Meaning |
|---|---|---|---|
| `PSYCH_REHOSP_RAW` | `00 - diagnosis.R`, `01 - data cleaning.R` | `data/raw` | Folder with the raw parquet extracts |
| `PSYCH_REHOSP_RLIB` | `00 - functions.R`, `00 - diagnosis.R` | not set | Optional extra R library path, added with `.libPaths()` |
| `PSYCH_RANKING_APP_ROOT` | `ranking_app/` | shared project folder | Folder holding the rating app's `data/` directory |

Other inputs expected in `data/`: `drug_class.csv` (antipsychotic generation by ATC code) and the psychiatrist rating files in `data/ranking/`.

Key cohort parameters at the top of `01 - data cleaning.R`: `fu_y = 5` (`f_u_time = 365.25 * fu_y` days), `landmark_days = 30`, `post_hosp_med_days = 30`, `prior_psych_grace_days = 0`, `cohort_year_min = 2016`, `cohort_year_max = 2018`, `end_fu_date = 2023-12-31`.

## Software

The analysis was run in R 4.2.3. Main packages: `arrow`, `tidyverse`, `tidymodels` (`rsample`, `recipes`, `parsnip`, `tune`, `workflows`, `yardstick`), `xgboost`, `Boruta`, `doParallel`, `future`/`furrr`, `janitor`, `gtsummary`, `gt`, `ggpubr`, `probably`, `dcurves`, `betacal`, `lme4`, `ggrepel`, `scales`, `shapviz`, `survival`, `survminer`. Rating app: `shiny`, `bslib`, `glue`. The exact versions of each run are written to `export/session_info_*.txt`.

## Rating app

`ranking_app/` is the Shiny app the psychiatrists used to rate each test-set patient's rehospitalization risk. To run it with the bundled mock data:

```r
Sys.setenv(PSYCH_RANKING_APP_ROOT = normalizePath("ranking_app"))
shiny::runApp("ranking_app")
```

`ranking_app/data/patients.csv` contains **mock data only** (all IDs start with `MOCK_`); `ranking_app/data/users.csv` lists the reviewer accounts. Rating files written by the app (`ranking_<user>.csv`) are not tracked.

## Data availability

The data belong to Clalit Health Services and cannot be shared. No patient-level data are included in this repository; `data/` and `export/` are excluded from version control. The only data files in the repository are the mock rating-app files described above.

## Citation

_Citation to be added on publication._
