# ============================================================================ #
# Script: 02 - model_fitting.R
# Purpose: Prepare the modeling dataset, run Boruta feature selection, tune an
#          XGBoost classifier, and save fitted modeling objects for evaluation.
# Inputs: data/cohort.RData produced by 01 - data cleaning.R.
# Outputs: data/model_data.RData containing the modeling data split, feature
#          selection output, XGBoost workflow, tuning results, and final fits.
# Notes: Preserves the existing 5-year follow-up definition, seeds, recipe steps,
#        Boruta settings, tuning grid, and model evaluation metrics.
# ============================================================================ #

# ============================================================================ #
# Load Packages ----------------------------------------------------------------
# ============================================================================ #
library(tidyverse)
library(tidymodels)
library(Boruta)
library(doParallel)

# ============================================================================ #
# Definitions and Settings ----------------------------------------------------
# ============================================================================ #
# ---------------------------------------------------------------------------- #
## Define Model-Specific Parameters and Functions -----------------------------
# ---------------------------------------------------------------------------- #
thresh_other <- 0.2 # Threshold for grouping infrequent levels to "other_combined"

# new_sep_names: Custom function for dummy variable naming
new_sep_names <- function(var, lvl, ordinal) {
  dummy_names(var = var, lvl = lvl, ordinal = ordinal, sep = "_@_")
}

derive_followup_outcome <- function(data, followup_days) {
  data %>%
    mutate(
      outcome = factor(
        case_when(
          event == 1 & time <= followup_days ~ 1,
          time >= followup_days ~ 0
        ),
        levels = c("1", "0")
      )
    )
}

# Standardize parallel processing
ctl_grid <- control_grid(
  save_pred = TRUE,
  save_workflow = TRUE,
  parallel_over = "everything", # Explicitly state parallel strategy
  verbose = TRUE
)

# ============================================================================ #
# Build Model Data Frame -------------------------------------------------------
# ============================================================================ #
load("data/cohort.RData")

fu_y <- 5
f_u_time <- 365 * fu_y

# ---------------------------------------------------------------------------- #
## Cohort filtration -----------------------------------------------------------
# ---------------------------------------------------------------------------- #

derive_followup_outcome(cohort, f_u_time) %>%
  filter(adms_year <= 2023 - fu_y) %>%
  nrow()

derive_followup_outcome(cohort, f_u_time) %>%
  filter(
    is.na(outcome),
    adms_year <= 2023 - fu_y
  ) %>%
  group_by(outcome_fac) %>%
  summarise(n = n())

ml_df <- derive_followup_outcome(cohort, f_u_time) %>%
  filter(
    !is.na(outcome),
    adms_year <= 2023 - fu_y
  ) %>%
  select(
    -event,
    -time,
    -adms_year,
    -starts_with("adm_"),
    -starts_with("rehosp_"),
    -starts_with("outcome_"),
    -starts_with("encounter_"),
    -starts_with("death_")
  ) %>%
  mutate_if(is.logical, as.factor) %>%
  mutate_if(is.numeric, ~ ifelse(.x == -9, NA, .x))

# ---------------------------------------------------------------------------- #
## Create ML Data --------------------------------------------------------------
# ---------------------------------------------------------------------------- #
# Create stratified train/test split and cross-validation folds
set.seed(2020)
df_split <- initial_split(ml_df, strata = outcome) # Ensure balanced outcomes
df_train <- training(df_split)
df_test <- testing(df_split)
df_train_cv <- vfold_cv(df_train, v = 10, strata = outcome)

# ============================================================================ #
# Fit XGBoost model ------------------------------------------------------------
# ============================================================================ #
# ---------------------------------------------------------------------------- #
## Run Boruta Feature Selection  -----------------------------------------------
# ---------------------------------------------------------------------------- #
boruta_df <- df_train %>%
  mutate_if(is.factor, as.character) %>%
  mutate_if(is.logical, as.character) %>%
  mutate_if(is.character, ~ replace_na(.x, "NA")) %>%
  mutate_if(is.numeric, ~ replace_na(.x, -9)) %>%
  mutate(outcome = factor(outcome)) %>%
  select(-id, -dmg_birth_date, -diag_facility)

# doTrace = 2 gives you a progress bar (essential for 500 features)
# maxRuns = 200 allows the algorithm enough iterations to resolve "Tentative" features
set.seed(1234)
boruta_output <- Boruta(
  outcome ~ .,
  data = boruta_df,
  doTrace = 2,
  maxRuns = 200
)
print(boruta_output)
plot(boruta_output)

bot_var <- getSelectedAttributes(boruta_output, withTentative = TRUE)

core_predictors <- c(
  "dmg_sex",
  "dmg_birth_place",
  "dmg_sector",
  "dmg_ses",
  "dmg_periphery"
)

f_chr <- paste(
  "outcome ~",
  paste(unique(c(core_predictors, bot_var)), collapse = " + ")
)

# ---------------------------------------------------------------------------- #
## Recipe ----------------------------------------------------------------------
# ---------------------------------------------------------------------------- #
xgb_rec <- recipe(as.formula(f_chr), data = df_train) %>%
  step_date(
    all_date_predictors(),
    features = c("month", "dow"),
    keep_original_cols = FALSE
  ) %>%
  step_zv(all_predictors()) %>%
  step_novel(all_nominal_predictors()) %>%
  step_other(all_nominal_predictors(), threshold = thresh_other) %>%
  step_unknown(all_nominal_predictors()) %>%
  step_dummy(all_nominal_predictors(), one_hot = TRUE, naming = new_sep_names)

# ---------------------------------------------------------------------------- #
## Model spec ------------------------------------------------------------------
# ---------------------------------------------------------------------------- #
xgb_spec_stumps <- boost_tree(
  trees = tune(),
  tree_depth = tune(),
  min_n = tune(),
  loss_reduction = tune(),
  sample_size = tune(),
  mtry = tune(),
  learn_rate = tune()
) %>%
  set_engine(
    "xgboost",
    objective = "binary:logistic",
    eval_metric = "auc",
    nthread = parallel::detectCores()
  ) %>%
  set_mode("classification")

xgb_wf <- workflow() %>%
  add_recipe(xgb_rec) %>%
  add_model(xgb_spec_stumps)

# ---------------------------------------------------------------------------- #
## Tuning grid  ----------------------------------------------------------------
# ---------------------------------------------------------------------------- #
# Define parameter set and ranges
param_set <- parameters(
  trees(),
  tree_depth(),
  learn_rate(),          # log10 scale (10^-5 to 10^-1) -> we'll refine below
  min_n(),
  loss_reduction(),
  sample_prop(),
  mtry()
)

# Finalize mtry based on training data AFTER recipe (important!)
set.seed(3)
mtry_final <- finalize(mtry(), df_train %>% select(-outcome, -id))

param_set <- update(param_set, mtry = mtry_final)

set.seed(4)
xgb_grid <- grid_space_filling(param_set, size = 250)
#xgb_grid <- grid_latin_hypercube(param_set, size = 250)

# ---------------------------------------------------------------------------- #
## Hyper parameter tuning ------------------------------------------------------
# ---------------------------------------------------------------------------- #
cores <- parallel::detectCores(logical = FALSE)
cl <- makePSOCKcluster(cores)
registerDoParallel(cl)

set.seed(2020)
xgb_res <- tune_grid(
  xgb_wf,
  resamples = df_train_cv,
  grid      = xgb_grid,
  metrics   = metric_set(roc_auc, pr_auc, mn_log_loss, brier_class),
  control   = ctl_grid
)

stopCluster(cl)

autoplot(xgb_res)

# ---------------------------------------------------------------------------- #
## Final fit -------------------------------------------------------------------
# ---------------------------------------------------------------------------- #
xgb_best <- select_best(xgb_res, metric = "roc_auc")

final_xgb <- finalize_workflow(xgb_wf, xgb_best)

final_xgb_fit <- last_fit(
  final_xgb,
  split   = df_split,
  metrics = metric_set(roc_auc, pr_auc, accuracy, sens, spec)
)

collect_metrics(final_xgb_fit)

# Fit finalized model on training data for SHAP analysis (for later use)
cl <- makeCluster(cores)
registerDoParallel(cl)

set.seed(2020)
xgb_train_fit <- fit_resamples(
  final_xgb,
  resamples = df_train_cv,
  metrics = metric_set(roc_auc, accuracy, sens, spec),
  control = ctl_grid
)

stopCluster(cl)

# ============================================================================ #
# Save model data --------------------------------------------------------------
# ============================================================================ #
dir.create("data", recursive = TRUE, showWarnings = FALSE)

save(
  fu_y,
  f_u_time,
  thresh_other,
  new_sep_names,
  ml_df,
  df_split,
  df_train,
  df_test,
  df_train_cv,
  bot_var,
  core_predictors,
  f_chr,
  xgb_rec,
  xgb_spec_stumps,
  xgb_wf,
  xgb_grid,
  xgb_res,
  final_xgb,
  final_xgb_fit,
  xgb_train_fit,
  file = file.path("data", "model_data.RData")
)

