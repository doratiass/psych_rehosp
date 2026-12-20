# ============================================================================ #
# Script: 06 - Supp.R
# Purpose: Supplementary outputs: variable metadata (Supplementary Table 3),
#          recalibration map of the model probabilities, a random-outcome
#          sanity check, and the patient export for the rating app.
# Inputs: data/model_data.RData (from 02 - model_fitting.R).
# Outputs: export/supp_tbl_3_variables.csv, export/model_recalibration.csv,
#          export/random_outcome_check.csv, export/ranking_app_patients.csv.
# ============================================================================ #

# ============================================================================ #
# Load Required Packages
# ============================================================================ #
source("00 - functions.R")   # tidyverse, tidymodels, thresh_other, new_sep_names, n_boot
library(probably)            # cal_apply(), cal_estimate_logistic()
library(survival)
library(survminer)
dir.create("export", showWarnings = FALSE, recursive = TRUE)

# ml_df, df_train, df_test, xgb_rec, final_xgb_fit, xgb_train_fit
load("data/model_data.RData")

# ============================================================================ #
# Supplementary Table 3: variable metadata --------------------------------------
# ============================================================================ #
describe_df_base <- function(df, max_levels = 50, digits = 3) {
  type_of <- function(x) {
    if (is.factor(x)) "factor"
    else if (is.character(x)) "character"
    else if (is.logical(x)) "logical"
    else if (inherits(x, "Date")) "Date"
    else if (inherits(x, c("POSIXct","POSIXt"))) "datetime"
    else if (is.integer(x)) "integer"
    else if (is.numeric(x)) "numeric"
    else class(x)[1]
  }
  
  values_of <- function(x) {
    if (is.factor(x)) {
      lv <- levels(x)
      if (length(lv) <= max_levels) paste(lv, collapse = "; ")
      else paste0(paste(lv[1:max_levels], collapse = "; "), "; ... (", length(lv), " levels)")
    } else if (is.character(x)) {
      ux <- sort(unique(x[!is.na(x)]))
      if (length(ux) == 0) NA_character_
      else if (length(ux) <= max_levels) paste(ux, collapse = "; ")
      else paste0(paste(ux[1:max_levels], collapse = "; "), "; ... (", length(ux), " unique)")
    } else if (inherits(x, "Date") || inherits(x, c("POSIXct","POSIXt"))) {
      if (all(is.na(x))) NA_character_
      else paste0(format(min(x, na.rm = TRUE)), " to ", format(max(x, na.rm = TRUE)))
    } else if (is.numeric(x)) {
      if (all(is.na(x))) NA_character_
      else paste0(
        format(round(min(x, na.rm = TRUE), digits), trim = TRUE),
        " to ",
        format(round(max(x, na.rm = TRUE), digits), trim = TRUE)
      )
    } else if (is.logical(x)) {
      ux <- sort(unique(x[!is.na(x)]))
      if (length(ux) == 0) NA_character_ else paste(ux, collapse = "; ")
    } else {
      NA_character_
    }
  }
  
  out <- lapply(names(df), function(nm) {
    x <- df[[nm]]
    data.frame(
      variable_name = nm,
      variable_type = type_of(x),
      values        = values_of(x),
      stringsAsFactors = FALSE
    )
  })
  
  do.call(rbind, out)
}

# usage:
meta_tbl <- describe_df_base(ml_df %>% select(-id))
write_csv(meta_tbl, "export/supp_tbl_3_variables.csv")

# ============================================================================ #
# Model prob calibration -------------------------------------------------------
# ============================================================================ #
tibble(
  `.pred_1` = seq(0,1,0.001)
) %>%
  mutate(`.pred_0` = 1-`.pred_1`) %>% 
  cal_apply(cal_estimate_logistic(xgb_train_fit)) %>%
  write_csv("export/model_recalibration.csv")

# ============================================================================ #
# Random-outcome sanity check --------------------------------------------------
# ============================================================================ #
# Permute the outcome in the test set; the model's ROC-AUC against a random
# outcome should be ~0.5 (CI covering 0.5).
random_check_seed <- 2024

# Same baking as in 04 - model explanation.R: recipe prepped on the training data
xgb_rec_prep <- prep(xgb_rec, training = df_train)

set.seed(random_check_seed)
ran_test <- df_test %>%
  mutate(outcome = sample(outcome))   # keeps factor levels c("1", "0")

ran_test_x <- bake(
  xgb_rec_prep,
  has_role("predictor"),
  new_data = ran_test,
  composition = "matrix"
)

raw_pred <- predict(extract_fit_engine(final_xgb_fit), ran_test_x)

# Orientation of the raw booster output depends on the parsnip/xgboost versions:
# older parsnip codes the first outcome level ("1") as 0, so the booster returns
# P(outcome == "0") and .pred_1 = 1 - raw; recent versions (e.g. parsnip 1.6 +
# xgboost 3.x) return P(outcome == "1") directly. Resolve it from the fitted
# workflow's own probabilities (which do not depend on the permuted outcome).
wf_pred_1 <- predict(extract_workflow(final_xgb_fit), ran_test, type = "prob")$.pred_1
if (isTRUE(all.equal(raw_pred, wf_pred_1, tolerance = 1e-6))) {
  ran_test$.pred_1 <- raw_pred
} else if (isTRUE(all.equal(1 - raw_pred, wf_pred_1, tolerance = 1e-6))) {
  ran_test$.pred_1 <- 1 - raw_pred
} else {
  stop("Raw XGBoost predictions do not match the workflow probabilities: check the baking.")
}

set.seed(random_check_seed)
bs_ran <- bootstraps(ran_test, times = n_boot)

ran_auc_boot <- map_dbl(
  bs_ran$splits,
  ~ roc_auc(analysis(.x), truth = outcome, .pred_1, event_level = "first")$.estimate
)

random_outcome_check <- tibble(
  check = "ROC-AUC of model predictions vs permuted test-set outcome",
  n = nrow(ran_test),
  n_events = sum(ran_test$outcome == "1"),
  auc = roc_auc(ran_test, truth = outcome, .pred_1, event_level = "first")$.estimate,
  auc_boot_mean = mean(ran_auc_boot, na.rm = TRUE),
  ci_lower = quantile(ran_auc_boot, 0.025, na.rm = TRUE, names = FALSE),
  ci_upper = quantile(ran_auc_boot, 0.975, na.rm = TRUE, names = FALSE),
  n_boot = n_boot,
  seed = random_check_seed
)
print(random_outcome_check)
write_csv(random_outcome_check, "export/random_outcome_check.csv")

# ============================================================================ #
# Test for rank app ------------------------------------------------------------
# ============================================================================ #
nominal_predictors_except_diag <- df_train %>%
  select(
    where(~ is.character(.x) | is.factor(.x)),
    -diag_facility, -id
  ) %>%
  colnames()

test_app_prep <- recipe(outcome ~ ., data = df_train) %>%
  update_role(id, new_role = "ID") %>%
  step_date(all_date_predictors(), features = c("month", "dow"), keep_original_cols = FALSE) %>% 
  step_zv(all_predictors()) %>%
  step_novel(all_nominal_predictors()) %>%
  step_other(all_of(nominal_predictors_except_diag), threshold = thresh_other) %>%
  # step_other(all_nominal_predictors(), threshold = thresh_other) %>%
  step_unknown(all_nominal_predictors()) %>%
  step_dummy(all_nominal_predictors(), one_hot = TRUE, naming = new_sep_names) %>%
  prep(strings_as_factors = FALSE)

test_app <- bake(
  test_app_prep,
  #has_role("predictor"),
  new_data = df_test,
  composition = "tibble"
) %>%
  mutate(model_prediction = predict(final_xgb_fit %>% extract_workflow(), df_test, type = "prob")$.pred_1)



# Real patient-level rows: write to export/ (git-ignored), NOT to the tracked
# mock file ranking_app/data/patients.csv. On the secure server, copy this file
# to <PSYCH_RANKING_APP_ROOT>/data/patients.csv to run the rating app.
write_csv(test_app, "export/ranking_app_patients.csv")

writeLines(capture.output(sessionInfo()), "export/session_info_06_supp.txt")
