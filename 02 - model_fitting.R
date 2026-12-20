# ============================================================================ #
# Script: 02 - model_fitting.R
# Purpose: Build the modelling data frame, Table 1, the train/test split
#          (reconstructed from the psychiatrist-rated case IDs), Boruta feature
#          selection, XGBoost tuning and the final fit.
# Inputs: data/cohort.RData, data/ranking/*.csv (psychiatrist rating files).
# Outputs: export/tbl_1.docx, export/split_summary.csv, data/model_data.RData,
#          data/final_xgb_fit.rds, export/xgb_model.json.
# ============================================================================ #

# ============================================================================ #
# Load Required Packages
# ============================================================================ #
source("00 - functions.R")
library(gtsummary)
library(Boruta)
library(doParallel)
dir.create("data", showWarnings = FALSE, recursive = TRUE)
dir.create("export", showWarnings = FALSE, recursive = TRUE)

# ============================================================================ #
# Build Model Data Frame -------------------------------------------------------
# ============================================================================ #
# Load data and prepare for modeling
load("data/cohort.RData")

ml_df <- cohort %>%
  mutate(outcome = factor(outcome, levels = c("1", "0"))) %>%
  select(-event, -time,
         -dmg_status,
         -adms_year,
         -starts_with("adm_"),
         -starts_with("rehosp_"),
         -starts_with("outcome_"),
         -starts_with("encounter_"),
         -starts_with("death_")) %>%
  mutate_if(is.logical, as.factor) %>%
  mutate_if(is.numeric, ~ ifelse(.x == -9, NA, .x))


# ---------------------------------------------------------------------------- #
## Table 1 ------------------------------------------------------------
# ---------------------------------------------------------------------------- #

tbl_1_var <- c("adms_age", "dmg_sex", "dmg_birth_place", 
               "dmg_sector", "dmg_ses", "adms_department", "adms_ref", 
               "adms_release", "adms_length",
               "diag_schizophrenia_spectrum", "diag_mood", "diag_substance_related",
               "diag_organic_cognitive")

(tbl_1 <- ml_df %>%
    mutate(outcome = ifelse(outcome == "1", "Rehospitalized", "Control"),
           adms_release =ifelse(adms_release == "Unknown", NA, 
                                as.character(adms_release)
           )) %>%
    select(outcome, all_of(tbl_1_var)) %>%
    rename_all(function(x) sapply(x, label_get, USE.NAMES = FALSE)) %>%
    tbl_summary(
      by = outcome,
      value = list(
        label_get("dmg_sex") ~ "Male",
        label_get("dmg_birth_place") ~ "Israel",
        label_get("diag_schizophrenia_spectrum") ~ "TRUE",
        label_get("diag_mood") ~ "TRUE",
        label_get("diag_substance_related") ~ "TRUE",
        label_get("diag_organic_cognitive") ~ "TRUE"
      ),
      missing = "no"
    ) %>%
    add_n(statistic = "{n_miss} ({p_miss})") %>%
    add_overall() %>%
    modify_header(n = "**Missing**"))

# Export Table 1 as a Word document
tbl_1 %>%
  as_gt() %>%
  gt::gtsave(filename = "export/tbl_1.docx")


# ---------------------------------------------------------------------------- #
## Create ML Data --------------------------------------------------------------
# ---------------------------------------------------------------------------- #
# HOW THE TRAIN/TEST SPLIT IS RECONSTRUCTED
# The original 75/25 random split was made with
#   initial_split(ml_df, strata = outcome)
# BEFORE set.seed() was called, so it cannot be regenerated. Every patient in
# that test set was exported to the psychiatrist rating app (ranking_app/) and
# rated. The test set is therefore rebuilt from the rated case IDs in
# data/ranking/*.csv with rsample::make_splits():
#   test  = patients in the current ml_df whose id was rated;
#   train = all other patients in the current ml_df.
# Consequences: rated patients who are no longer in the cohort (after cohort or
# outcome changes) drop out of the test set, and patients who are newly
# eligible (never part of the original split) go to the training set.
set.seed(2020)

rank_path <- "data/ranking"
rankers <- list.files(rank_path, pattern = "\\.csv$", full.names = TRUE)
if (length(rankers) == 0) {
  stop("No rating files found in ", rank_path, ": the test set cannot be rebuilt.")
}
ratings_raw <- map_dfr(rankers, ~read_csv(.x, show_col_types = FALSE,
                                          col_types = cols(.default = col_character())))

# Validate the rating files
stopifnot("case_id" %in% names(ratings_raw))
ratings_raw <- ratings_raw %>%
  mutate(case_id = str_squish(case_id))
n_missing_case_id <- sum(is.na(ratings_raw$case_id) | ratings_raw$case_id == "")
if (n_missing_case_id > 0) {
  stop(n_missing_case_id, " rating rows have a missing case_id.")
}
stopifnot(!anyDuplicated(ml_df$id))

rated_ids <- unique(ratings_raw$case_id)
rated_in_cohort <- intersect(rated_ids, ml_df$id)
rated_not_in_cohort <- setdiff(rated_ids, ml_df$id)
message(
  "Rating files: ", length(rankers), "; unique rated case IDs: ", length(rated_ids),
  "; in current ml_df (test set): ", length(rated_in_cohort),
  "; rated but no longer in the cohort: ", length(rated_not_in_cohort),
  " (earlier runs: 447 rated, 433 linked; expected to change after the cohort/outcome fixes)."
)

df_split <- rsample::make_splits(
  x = list(
    analysis   = which(!ml_df$id %in% rated_ids),
    assessment = which(ml_df$id %in% rated_ids)
  ),
  data = ml_df
)

df_train <- training(df_split)
df_test <- testing(df_split)

# Split checks: no overlap, and train + test cover ml_df exactly
stopifnot(
  length(intersect(df_train$id, df_test$id)) == 0,
  nrow(df_train) + nrow(df_test) == nrow(ml_df),
  setequal(c(df_train$id, df_test$id), ml_df$id),
  setequal(df_test$id, rated_in_cohort)
)

split_summary <- bind_rows(
  df_train %>% mutate(set = "train"),
  df_test %>% mutate(set = "test")
) %>%
  group_by(set) %>%
  summarise(
    n = n(),
    n_events = sum(outcome == "1"),
    pct_events = round(100 * n_events / n, 1),
    .groups = "drop"
  ) %>%
  mutate(
    n_rated_ids = length(rated_ids),
    n_rated_not_in_cohort = length(rated_not_in_cohort)
  ) %>%
  arrange(desc(set))
print(split_summary)
write_csv(split_summary, file.path("export", "split_summary.csv"))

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
boruta_output <- Boruta(outcome~.,data=boruta_df,doTrace=2, maxRuns = 200)
print(boruta_output)
plot(boruta_output)
(bot_var <- getSelectedAttributes(boruta_output, withTentative = TRUE))
f_chr <- paste("outcome ~", paste(unique(c("dmg_sex", "dmg_birth_place", 
                                           "dmg_sector", "dmg_ses", "dmg_periphery",
                                           "diag_schizophrenia_spectrum",
                                           "diag_substance_related",
                                           "diag_organic_cognitive",
                                           "diag_mood",
                                           bot_var)),
                                  collapse = " + "))

# ---------------------------------------------------------------------------- #
## Recipe ----------------------------------------------------------------------
# ---------------------------------------------------------------------------- #
xgb_rec <- recipe(as.formula(f_chr), data = df_train) %>%
  step_date(all_date_predictors(), features = c("month", "dow"), keep_original_cols = FALSE) %>% 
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
    nthread = 1#parallel::detectCores()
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
cores <- 64#parallel::detectCores(logical = FALSE)
cl <- makePSOCKcluster(cores)
registerDoParallel(cl)

set.seed(2020)
xgb_res <- tune_grid(
  xgb_wf,
  resamples = df_train_cv,
  grid      = xgb_grid,
  metrics   = metric_set(roc_auc),#, pr_auc, mn_log_loss, brier_class),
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
save(ml_df, df_split, df_train, df_test,
     df_train_cv, bot_var, f_chr, xgb_rec,
     xgb_spec_stumps, xgb_wf, xgb_grid,
     xgb_res, final_xgb, final_xgb_fit,
     xgb_train_fit, file = file.path("data","model_data.RData"))

xgb_engine <- extract_fit_engine(final_xgb_fit)
xgboost::xgb.save(xgb_engine, file.path("export","xgb_model.json"))
saveRDS(final_xgb_fit, file.path("data","final_xgb_fit.rds"))

writeLines(capture.output(sessionInfo()), "export/session_info_02_model_fitting.txt")

