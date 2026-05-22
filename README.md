# Psychiatric Rehospitalization Prediction Workflow

## Overview

This repository implements an R-based data science workflow for preparing a psychiatric hospitalization cohort and modeling psychiatric rehospitalization risk. Based on the available scripts, the analysis workflow appears to create a cleaned cohort from electronic health record-style extracts, engineer demographic and clinical predictors, fit an XGBoost classification model for a 5-year rehospitalization outcome, evaluate discrimination and calibration, generate manuscript-style tables and figures, and prepare a Shiny reviewer app for human probability ranking.

The repository does not include the raw clinical data. Scientific interpretation, clinical framing, and any manuscript conclusions should be confirmed with the Principal Investigator and domain experts.

## My Role

The data scientist / analyst role in this repository includes data processing, feature engineering, computational analysis, model fitting, model evaluation, output generation, Shiny app support, code organization, and documentation. This README does not describe the analyst as the Principal Investigator.

## Repository Structure

- `00 - labs.R`: Laboratory test mapping dictionary and lab feature-engineering helpers.
- `01 - data cleaning.R`: Builds the cleaned analytic cohort from raw parquet extracts and supporting lookup files.
- `02 - model_fitting.R`: Creates the modeling dataset, performs Boruta feature selection, tunes an XGBoost model, and saves modeling objects.
- `03 - model evaluation.R`: Generates Table 1, ROC/calibration outputs, SHAP summaries, and saved evaluation artifacts.
- `04 - Supp.R`: Generates supplemental variable metadata, a Kaplan-Meier figure, a randomized-outcome check, and ranking-app patient exports.
- `ranking_app/`: Shiny reviewer app for collecting human risk rankings on prepared patient cases.
- `export/`: Generated output location used by the scripts.
- `data/`: Expected generated data location for `.RData` objects; not included with the raw repository checkout.
- `Classification/data/raw/`: Expected local raw-data location used by `01 - data cleaning.R`.

## Data

The workflow expects raw parquet files with demographic, diagnosis, admission, membership/death, utilization, laboratory, pathology, medication, and imaging data. The main raw files referenced in the scripts include:

- `demographics_static.parquet`
- `diagnoses.parquet`
- `admissions.parquet`
- `mental_health_admissions.parquet`
- `entitlement.parquet`
- `demographics_event.parquet`
- `decease.parquet`
- `ed_visits.parquet`
- `mental_health_ed_visits.parquet`
- `mental_health_visits.parquet`
- `visits.parquet`
- `visits_para.parquet`
- `outpatient_clinic_visits.parquet`
- `lab_results.parquet`
- `lab_results_pathology.parquet`
- `inpatient_medications.parquet`
- `medication.parquet`
- `imaging_external.parquet`
- `imaging_mor.parquet`
- `imaging_with_dicom.parquet`

The code also expects `drug_class.csv`. The main variable groups include demographics, admission characteristics, psychiatric and non-psychiatric diagnoses, prior healthcare utilization, lab results, medication exposure, pathology, imaging, and discharge/post-discharge medication features. The modeling outcome is defined in the scripts as psychiatric rehospitalization within a 5-year follow-up horizon.

## Analysis Workflow

1. Load package dependencies and lab mapping helpers.
2. Build reference lookup tables for facilities, departments, referrals, diagnoses, and medication groupings.
3. Load and clean demographic, diagnosis, admission, membership, death, utilization, laboratory, pathology, medication, and imaging extracts.
4. Apply the cohort construction logic and derive index admission and outcome timing fields.
5. Engineer model predictors from prior diagnoses, visits, labs, medications, pathology, imaging, and hospitalization features.
6. Save the cleaned cohort to `data/cohort.RData`.
7. Create the 5-year modeling outcome, filter eligible records, and prepare the modeling dataset.
8. Split data into training and test sets, create 10-fold cross-validation folds, run Boruta feature selection, tune an XGBoost model, and save model objects to `data/model_data.RData`.
9. Generate descriptive Table 1, bootstrap ROC/PR summaries, ROC and calibration plots, SHAP explanation plots, and evaluation objects.
10. Generate supplemental metadata and ranking-app patient export data.
11. Run the Shiny reviewer app when `ranking_app/data/patients.csv` and `ranking_app/data/users.csv` are available.

## How to Run

Run scripts from the repository root in this order:

```r
source("00 - labs.R")              # optional; sourced by script 01
source("01 - data cleaning.R")
source("02 - model_fitting.R")
source("03 - model evaluation.R")
source("04 - Supp.R")
```

The main required packages are `arrow`, `tidyverse`, `purrr`, `furrr`, `future`, `tidymodels`, `Boruta`, `doParallel`, `xgboost`, `gtsummary`, `flextable`, `ggpubr`, `modelr`, `probably`, `shapviz`, `survival`, `survminer`, `shiny`, `bslib`, `glue`, `tibble`, and `janitor`.

The model-fitting script is computationally intensive because it runs Boruta feature selection and a 250-point XGBoost tuning grid over 10-fold cross-validation.

To run the reviewer app after preparing app data:

```r
setwd("ranking_app")
shiny::runApp(".")
```

The reviewer app defaults to a shared app path in `ranking_app/R/storage.R`. Set `PSYCH_RANKING_APP_ROOT` if the app data are stored in a different local or shared folder.

## Outputs

The scripts write the following outputs:

- `data/cohort.RData`: Cleaned analytic cohort.
- `data/model_data.RData`: Modeling dataset, split objects, feature-selection results, recipe/workflow objects, tuning results, and fitted XGBoost objects.
- `data/roc_data.RData`: Bootstrap metric summaries and ROC/calibration plot objects.
- `export/tbl_1.docx`: Descriptive Table 1.
- `export/fig1.pdf`: ROC and calibration figure.
- `export/fig2.pdf`: SHAP explanation figure.
- `export/supp_tbl_1.csv`: Supplemental variable metadata table.
- `ranking_app/data/patients.csv`: Prepared test patient rows for the reviewer app.
- Reviewer ranking CSV files exported from the Shiny app.

## Reproducibility Notes

- Random seeds are set in the workflow, including `45`, `2020`, `1234`, `3`, and `4`.
- Raw data are expected under `Classification/data/raw/`; this path may need local adjustment.
- `drug_class.csv` is required by the medication feature-engineering step.
- `data/` and `export/` are generated output folders and may not exist in a fresh checkout.
- `03 - model evaluation.R` depends on `data/model_data.RData` from script 02.
- `04 - Supp.R` depends on both `data/cohort.RData` and `data/model_data.RData`.
- Package versions are not pinned in a lockfile in the tracked repository.
- Parallel processing uses available local cores, so runtime and resource use may vary by machine.
- The reviewer app requires `ranking_app/data/patients.csv` and `ranking_app/data/users.csv`.

## Limitations

The repository implements computational data preparation and prediction modeling code; it does not by itself establish causal conclusions. The analysis depends on the availability, completeness, and schema stability of the source data files. Cohort definitions, predictor definitions, outcome definitions, and clinical interpretation should be reviewed with the PI and relevant clinical/domain experts before reporting or publication.

## Contact / Citation

Add project contact, manuscript citation, data access, and acknowledgement details here when available.
