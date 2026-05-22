# ============================================================================ #
# Script: 04 - Supp.R
# Purpose: Generate supplemental metadata, supplemental survival plots,
#          randomized-outcome checks, and ranking-app patient export data.
# Inputs: data/cohort.RData and data/model_data.RData produced by scripts 01
#         and 02.
# Outputs: export/supp_tbl_1.csv and ranking_app/data/patients.csv.
# Notes: Supplemental analyses reuse the same outcome horizon, recipe settings,
#        model objects, and split objects defined in the main workflow.
# ============================================================================ #

# ============================================================================ #
# Load Packages and Model Objects ---------------------------------------------
# ============================================================================ #
library(tidyverse)
library(tidymodels)
library(survival)
library(survminer)

load("data/cohort.RData")
load("data/model_data.RData")

dir.create("export", recursive = TRUE, showWarnings = FALSE)
dir.create(file.path("ranking_app", "data"), recursive = TRUE, showWarnings = FALSE)

if (!exists("fu_y")) {
  fu_y <- 5
}
if (!exists("f_u_time")) {
  f_u_time <- 365 * fu_y
}
if (!exists("thresh_other")) {
  thresh_other <- 0.2
}
if (!exists("new_sep_names")) {
  new_sep_names <- function(var, lvl, ordinal) {
    dummy_names(var = var, lvl = lvl, ordinal = ordinal, sep = "_@_")
  }
}
if (!exists("xgb_rec_prep")) {
  xgb_rec_prep <- prep(xgb_rec)
}

bootstrap_roc <- function(splits) {
  x <- analysis(splits)
  roc_auc(x, outcome, .pred_1, event_level = "first")$.estimate
}

# ============================================================================ #
# Generate Supplemental Variable Metadata -------------------------------------
# ============================================================================ #
describe_df_base <- function(df, max_levels = 50, digits = 3) {
  type_of <- function(x) {
    if (is.factor(x)) {
      "factor"
    } else if (is.character(x)) {
      "character"
    } else if (is.logical(x)) {
      "logical"
    } else if (inherits(x, "Date")) {
      "Date"
    } else if (inherits(x, c("POSIXct", "POSIXt"))) {
      "datetime"
    } else if (is.integer(x)) {
      "integer"
    } else if (is.numeric(x)) {
      "numeric"
    } else {
      class(x)[1]
    }
  }

  values_of <- function(x) {
    if (is.factor(x)) {
      lv <- levels(x)
      if (length(lv) <= max_levels) {
        paste(lv, collapse = "; ")
      } else {
        paste0(
          paste(lv[1:max_levels], collapse = "; "),
          "; ... (",
          length(lv),
          " levels)"
        )
      }
    } else if (is.character(x)) {
      ux <- sort(unique(x[!is.na(x)]))
      if (length(ux) == 0) {
        NA_character_
      } else if (length(ux) <= max_levels) {
        paste(ux, collapse = "; ")
      } else {
        paste0(
          paste(ux[1:max_levels], collapse = "; "),
          "; ... (",
          length(ux),
          " unique)"
        )
      }
    } else if (inherits(x, "Date") || inherits(x, c("POSIXct", "POSIXt"))) {
      if (all(is.na(x))) {
        NA_character_
      } else {
        paste0(
          format(min(x, na.rm = TRUE)),
          " to ",
          format(max(x, na.rm = TRUE))
        )
      }
    } else if (is.numeric(x)) {
      if (all(is.na(x))) {
        NA_character_
      } else {
        paste0(
          format(round(min(x, na.rm = TRUE), digits), trim = TRUE),
          " to ",
          format(round(max(x, na.rm = TRUE), digits), trim = TRUE)
        )
      }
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
      values = values_of(x),
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, out)
}

meta_tbl <- describe_df_base(ml_df %>% select(-id))
write_csv(meta_tbl, "export/supp_tbl_1.csv")

# ============================================================================ #
# Generate Supplemental Kaplan-Meier Figure -----------------------------------
# ============================================================================ #
# Compare observed time-to-readmission curves by sex for the same modeling
# horizon used in the primary model.
km_df <- cohort %>%
  mutate(
    outcome = case_when(
      event == 1 & time <= f_u_time ~ 1,
      TRUE ~ 0
    )
  ) %>%
  filter(!is.na(outcome), !is.na(time), adms_year <= 2023 - fu_y) %>%
  # +     filter(!is.na(outcome)) %>%
  # +     filter(time >= 0, outcome %in% c(0, 1))
  select(
    -event,
    -adms_year,
    -starts_with("adm_"),
    -starts_with("rehosp_"),
    -starts_with("outcome_"),
    -starts_with("encounter_"),
    -starts_with("death_")
  ) %>%
  mutate_if(is.logical, as.factor) %>%
  mutate_if(is.numeric, ~ ifelse(.x == -9, NA, .x))

fit <- survfit(Surv(time, outcome) ~ dmg_sex, data = km_df)

ggsurvplot(
  fit,
  data = km_df,
  #  pval = TRUE,           # Add log-rank p-value
  conf.int = TRUE, # Add confidence intervals
  risk.table = TRUE, # Add risk table
  xlim = c(0, 364 * 5), # Set x-axis limit
  break.time.by = 182,
  xlab = "Time (days)",
  ylab = "Survival Probability",
  title = "Kaplan-Meier Curve"
)

# ============================================================================ #
# Randomized-Outcome Check -----------------------------------------------------
# ============================================================================ #
ran_test <- df_test %>%
  mutate(outcome = sample(df_test$outcome))


bs_ran <- bootstraps(
  ran_test %>%
    mutate(
      .pred_1 = 1 -
        predict(
          extract_fit_engine(final_xgb_fit),
          ran_test %>%
            bake(
              xgb_rec_prep,
              has_role("predictor"),
              new_data = .,
              composition = "matrix"
            )
        )
    ),
  times = 1000
)

sum_models_ran <- bs_ran %>%
  mutate(
    roc = map_dbl(splits, bootstrap_roc)
  ) %>%
  pivot_longer(cols = !c(splits, id), values_to = "val", names_to = "par") %>%
  group_by(par) %>%
  mutate(model = "Randomized outcome")

sum_models_ran %>%
  filter(par == "roc") %>%
  group_by(model) %>%
  summarise(
    mean = mean(val),
    ul = quantile(val, 0.975),
    ll = quantile(val, 0.025)
  )

# ============================================================================ #
# Export Test Data for Ranking App --------------------------------------------
# ============================================================================ #
nominal_predictors_except_diag <- df_train %>%
  select(
    where(~ is.character(.x) | is.factor(.x)),
    -diag_facility,
    -id
  ) %>%
  colnames()

test_app_prep <- recipe(outcome ~ ., data = df_train) %>%
  update_role(id, new_role = "ID") %>%
  step_date(
    all_date_predictors(),
    features = c("month", "dow"),
    keep_original_cols = FALSE
  ) %>%
  step_zv(all_predictors()) %>%
  step_novel(all_nominal_predictors()) %>%
  step_other(
    all_of(nominal_predictors_except_diag),
    threshold = thresh_other
  ) %>%
  # step_other(all_nominal_predictors(), threshold = thresh_other) %>%
  step_unknown(all_nominal_predictors()) %>%
  step_dummy(
    all_nominal_predictors(),
    one_hot = TRUE,
    naming = new_sep_names
  ) %>%
  prep(strings_as_factors = FALSE)

test_app <- bake(
  test_app_prep,
  #has_role("predictor"),
  new_data = df_test,
  composition = "tibble"
) %>%
  mutate(
    model_prediction = predict(
      final_xgb_fit %>% extract_workflow(),
      df_test,
      type = "prob"
    )$.pred_1
  )


write_csv(test_app, "ranking_app/data/patients.csv")
