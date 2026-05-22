# ============================================================================ #
# Script: 03 - model_assesment.R
# Description: This script is used for discrimination and calibration assessment.
# It computes bootstrap metrics for ROC and PR, builds ROC and PR curves for each model,
# and generates calibration plots using SCAM for both train and test data.
# ============================================================================ #

# ============================================================================ #
# Load Required Packages
# ============================================================================ #
library(tidyverse)
library(tidymodels)
library(gtsummary)
library(flextable)
library(ggpubr)
library(modelr)
library(probably)
library(shapviz)
set.seed(45)
cat("\f")

# ============================================================================ #
# Theme and Functions ----------------------------------------------------------
# ============================================================================ #

# -----------------------------------------------------------------------------#
## Theme definitions -----------------------------------------------------------
# -----------------------------------------------------------------------------#
# Define a consistent ggplot theme for visualizations
plot_theme <- theme(
  # Optionally, set the font family for text (commented out here).
  # text = element_text(family = "Gill Sans"),
  plot.title = element_text(size = 25, hjust = 0.5), # Large, centered plot titles.
  axis.title = element_text(size = 17), # Axis title text size.
  axis.text = element_text(size = 15), # Axis tick label size.
  legend.text = element_text(size = 15), # Legend text size.
  strip.text = element_text(size = 15)
) # Facet label text size.

color_pal <- 'Set1' # Color palette to be used in plots.

line_size <- 1.2 # Standard thickness for lines in plots.
leg_size_4 <- 16 # Likely used for setting legend text size in certain plots.

# -----------------------------------------------------------------------------#
## Variable Labeling Dictionary ------------------------------------------------
# Description: Maps original variable names to more descriptive, human-readable labels.
# -----------------------------------------------------------------------------#

vars_dict <- tibble(
  # ED utilization (mental health)
  "er_mh_n"        = "Mental health ED visits (count)",
  "er_mh_diff_fac" = "Mental health ED visits at different facilities (count)",
  
  # Labs during index hospitalization
  "labs_hosp_val_hem_01_hemoglobin"  = "Hemoglobin during hospitalization",
  "labs_hosp_val_hem_03_mcv"         = "MCV during hospitalization",
  "labs_hosp_val_hem_04_rdw"         = "RDW during hospitalization",
  "labs_hosp_val_inf_01_wbc"         = "WBC during hospitalization",
  "labs_hosp_val_inf_02_neutrophils" = "Neutrophils during hospitalization",
  "labs_hosp_val_inf_03_lymphocytes" = "Lymphocytes during hospitalization",
  "labs_hosp_val_inf_04_eosinophils" = "Eosinophils during hospitalization",
  "labs_hosp_val_met_01_glucose"     = "Glucose during hospitalization",
  "labs_hosp_val_ren_01_creatinine"  = "Creatinine during hospitalization",
  "labs_hosp_val_ren_02_urea"        = "Urea/BUN during hospitalization",
  "labs_hosp_val_inf_05_crp"         = "CRP during hospitalization",
  
  # Medications
  "med_in_hosp_antipsychotics" = "Meds in hospitalization: antipsychotics",
  "med_in_hosp_cardiovascular" = "Meds in hospitalization: cardiovascular drugs",
  
  "med_post_hosp_diazepines_oxazepines_thiazepines_and_oxepines" =
    "Post-discharge meds: benzodiazepines",
  "med_post_hosp_thioxanthene_derivatives" = "Post-discharge meds: thioxanthene derivatives",
  "med_post_hosp_fga" = "Post-discharge meds: FGA",
  "med_post_hosp_sga" = "Post-discharge meds: SGA",
  "med_post_hosp_n_antipsychotics" = "Post-discharge antipsychotic (count)",
  "med_post_hosp_n_inj"            = "Post-discharge long-acting injectable antipsychotic administrations (count)",
  "med_post_hosp_none"             = "No antipsychotic treatment recorded post-discharge",
  
  # Imaging
  "img_in_head" = "Head imaging performed during index hospitalization",

  # Admission / hospitalization characteristics
  "adms_age"    = "Age (years)",
  "adms_time"   = "Time of admission",
  "adms_length" = "Length of stay (days)",
  "adms_dow" = "Admission day of the week",
  "adms_month" = "Admission month",
  
  # Demographics (one-hot encoded)
  "dmg_sex" = "Sex (M)",
  "dmg_sex_@_Female"   = "Sex: Female",
  "dmg_sex_@_Male"     = "Sex: Male",
  "dmg_sex_@_other"    = "Sex: Other",
  "dmg_sex_@_unknown"  = "Sex: Unknown",
  
  "dmg_birth_place" = "Born in Israel",
  "dmg_birth_place_@_Abroad"  = "Birthplace: Abroad",
  "dmg_birth_place_@_Israel"  = "Birthplace: Israel",
  "dmg_birth_place_@_other"   = "Birthplace: Other",
  "dmg_birth_place_@_unknown" = "Birthplace: Unknown",
  
  "dmg_sector" = "Demographic sector",
  "dmg_sector_@_General"  = "Population sector: General",
  "dmg_sector_@_other"    = "Population sector: Other",
  "dmg_sector_@_unknown"  = "Population sector: Unknown",
  
  "dmg_ses" = "Socioeconomic status",
  "dmg_ses_@_Low"      = "Socioeconomic status: Low",
  "dmg_ses_@_Medium"   = "Socioeconomic status: Medium",
  "dmg_ses_@_other"    = "Socioeconomic status: Other",
  "dmg_ses_@_unknown"  = "Socioeconomic status: Unknown",
  
  "dmg_periphery_@_Medium"       = "Periphery index: Medium",
  "dmg_periphery_@_Very.central" = "Periphery index: Very central",
  "dmg_periphery_@_other"        = "Periphery index: Other",
  "dmg_periphery_@_unknown"      = "Periphery index: Unknown",
  
  # Admission department
  "adms_department" = "Admission department",
  "adms_department_@_Internal.medicine" = "Admission: Internal medicine",
  "adms_department_@_Mental.health"     = "Admission: Psychiatric ward",
  "adms_department_@_other"             = "Admission: Other",
  "adms_department_@_unknown"           = "Admission: Unknown",
  
  # Admission source / referral
  "adms_ref" = "Admission refference",
  "adms_ref_@_ER"      = "Admission source: Emergency department",
  "adms_ref_@_Other"   = "Admission source: Other",
  "adms_ref_@_other"   = "Admission source: Other (alt coding)",
  "adms_ref_@_unknown" = "Admission source: Unknown",
  
  # Admission diagnosis
  "diag_psychosis_non_organic" = "Index admission diagnosis: non-organic psychotic disorder",
  "diag_mood" = "Index admission diagnosis: mood (affective) disorder",
  "diag_substance_use" = "Index admission diagnosis: substance use disorder",
  "diag_organic_cognitive" = "Index admission diagnosis: organic cognitive/mental disorder",
  "diag_psychosis_organic" = "Index admission diagnosis: organic psychotic disorder",
  
  # Discharge disposition
  "adms_release" = "Discharge",
  "adms_release_@_Discharge...home" = "Discharge destination: Home",
  "adms_release_@_Transfer"         = "Discharge destination: Transfer",
  "adms_release_@_other"            = "Discharge destination: Other",
  "adms_release_@_unknown"          = "Discharge destination: Unknown"
) %>%
  pivot_longer(
    cols = 1:ncol(.),
    names_to  = "var",
    values_to = "name"
  )




# -----------------------------------------------------------------------------#
# Function: label_get
# Description: Returns the descriptive label for a variable if it exists in the
#              vars_dict; otherwise, returns the original variable name.
# -----------------------------------------------------------------------------#
label_get <- function(x) {
  ifelse(
    x %in% vars_dict$var,
    vars_dict[vars_dict$var == x, "name", drop = TRUE],
    x
  )
}

# -----------------------------------------------------------------------------#
# Function: vars_label
# Description: Applies label_get to each element of a vector of variable names.
# -----------------------------------------------------------------------------#
vars_label <- function(x) {
  sapply(x, label_get, USE.NAMES = FALSE)
}

# -----------------------------------------------------------------------------#
# Function: var_get
# Description: Retrieves the original variable name given a descriptive label.
# -----------------------------------------------------------------------------#
var_get <- function(x) {
  ifelse(
    x %in% vars_dict$name,
    vars_dict[vars_dict$name == x, "var", drop = TRUE],
    x
  )
}

# -----------------------------------------------------------------------------#
# Function: bootstrap_pr
#
# Purpose:
#   - Computes the Precision-Recall AUC (area under the curve) for a given set of
#     bootstrap resamples.
#
# Arguments:
#   - splits: A resampling object (typically from tidymodels) containing training data.
#
# Details:
#   - The function extracts the analysis (training) set from the splits and then
#     calculates the PR AUC using the outcome and the predicted probability (.pred_centenarian).
#
# Usage:
#   - Used for evaluating model performance on bootstrap samples.
# -----------------------------------------------------------------------------#
bootstrap_pr <- function(splits) {
  x <- analysis(splits) # Extract the analysis (training) set.
  pr_auc(x, outcome, .pred_1, event_level = "first")$.estimate # Calculate and return the PR AUC.
}

# -----------------------------------------------------------------------------#
# Function: bootstrap_roc
#
# Purpose:
#   - Computes the ROC AUC (area under the receiver operating characteristic curve)
#     for a given set of bootstrap resamples.
#
# Arguments:
#   - splits: A resampling object containing the training data.
#
# Details:
#   - Similar to bootstrap_pr, it extracts the analysis set and computes the ROC AUC.
#
# Usage:
#   - Used for evaluating model performance with respect to ROC.
# -----------------------------------------------------------------------------#
bootstrap_roc <- function(splits) {
  x <- analysis(splits) # Extract the analysis (training) set.
  roc_auc(x, outcome, .pred_1, event_level = "first")$.estimate # Calculate and return the ROC AUC.
}

# -----------------------------------------------------------------------------#
# Function: cal_plot
#
# Purpose:
#   - Generates a calibration plot for three models (Logistic reg, LASSO, XGBoost)
#     either on the training or test data. Optionally applies Platt scaling (via
#     isotonic regression) for recalibration.
#
# Arguments:
#   - final_fit: A list of fitted models used to generate predictions on test data.
#   - train_fit: A list of fitted models used to generate predictions on training data.
#   - split: A character string, either "train" or "test", indicating which dataset's
#            predictions to plot.
#   - plat: A boolean flag indicating whether to apply Platt scaling (isotonic recalibration).
#
# Details:
#   - Depending on the 'split' and 'plat' parameters, the function collects predictions,
#     optionally applies calibration adjustments, and labels each model accordingly.
#   - Nested helper functions (coef_int and coef_slope) compute the intercept and slope
#     from a simple linear regression of observed outcomes on predictions, which are used
#     for annotating the plot.
#
# Returns:
#   - A ggplot object that visualizes the calibration curves for the three models.
# -----------------------------------------------------------------------------#
cal_plot <- function(
    final_fit,
    train_fit,
    # split = c("train", "test"),
    plat = TRUE
) {
  
  if (plat) {
    # For training set with Platt scaling: adjust predictions using isotonic calibration.
    df <- bind_rows(train_fit %>%
                      collect_predictions() %>%
                      cal_apply(cal_estimate_logistic(train_fit)) %>%
                      mutate(set = "Train",
                             inx = 1),
                    final_fit %>%
                      collect_predictions() %>%
                      cal_apply(cal_estimate_logistic(train_fit)) %>%
                      mutate(set = "Test",
                             inx = 2))
  } else {
    # For training set without calibration adjustment.
    df <- bind_rows(train_fit %>%
                      collect_predictions() %>%
                      mutate(set = "Train",
                             inx = 1),
                    final_fit %>%
                      collect_predictions() %>%
                      mutate(set = "Test",
                             inx = 2))
  }
  
  
  # Nested helper function: coef_int
  # Computes the intercept of the linear model regressing observed outcome on predictions.
  coef_int <- function(y, x) {
    z = tibble(x = x, y = y)
    lm_cal <- lm(y ~ x, data = z)
    return(round(lm_cal$coefficients[1], 2))
  }
  
  # Nested helper function: coef_slope
  # Computes the slope of the linear model regressing observed outcome on predictions.
  coef_slope <- function(y, x) {
    z = tibble(x = x, y = y)
    lm_cal <- lm(y ~ x, data = z)
    return(round(lm_cal$coefficients[2], 2))
  }
  
  # Compute regression coefficients for annotations on the calibration plot.
  plot_txt <- df %>%
    mutate(outcome = as.numeric(outcome == "1")) %>% # Convert outcome to binary (1 if centenarian)
    group_by(set, inx) %>%
    summarise(
      int = coef_int(outcome, `.pred_1`),
      slope = coef_slope(outcome, `.pred_1`)
    ) %>%
    mutate(
      txt = paste0(set, ", int: ", int, ", slope ", slope)
    )
  
  # Create the calibration plot using ggplot2.
  df %>%
    mutate(outcome = as.numeric(outcome == "1")) %>% # Ensure outcome is binary
    ggplot(aes(.pred_1, outcome, color = set)) +
    geom_rug(color = "grey", sides = "tb", alpha = 0.2) + # Add a rug plot for density visualization.
    geom_smooth(
      linewidth = line_size,
      method = "loess",
      se = TRUE,
      fullrange = TRUE
    ) + # Draw smooth calibration curves.
    geom_abline(intercept = 0, slope = 1, linetype = "longdash") + # Add a reference line for perfect calibration.
    geom_point(
      data = plot_txt,
      aes(x = 0.5, y = 0.2 - 0.05 * inx),
      shape = 15,
      size = 3
    ) + # Plot points for annotations.
    geom_text(
      data = plot_txt,
      aes(x = 0.53, y = 0.2 - 0.05 * inx, label = txt, size = 15),
      color = "black",
      hjust = 0
    ) + # Add text annotations with computed coefficients.
    labs(x = "Predicted risk", y = "Observed proportion") +
    theme_bw() +
    coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
    theme(
      legend.position = "none",
      legend.title = element_blank()
    ) -> plot # Store the plot object.
  
  return(plot) # Return the calibration plot.
}

# ============================================================================ #
# Table 1 ------------------------------------------------------------
# ============================================================================ #

tbl_1_var <- c("adms_age", "dmg_sex", "dmg_birth_place", 
               "dmg_sector", "dmg_ses", "adms_department", "adms_ref", 
               "adms_release", "adms_length",
               "diag_psychosis_non_organic", "diag_mood", "diag_substance_use",
               "diag_organic_cognitive", "diag_psychosis_organic")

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
       label_get("diag_psychosis_non_organic") ~ "TRUE",
       label_get("diag_mood") ~ "TRUE",
       label_get("diag_substance_use") ~ "TRUE",
       label_get("diag_organic_cognitive") ~ "TRUE",
       label_get("diag_psychosis_organic") ~ "TRUE"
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

# ============================================================================ #
# Figure 1 ---------------------------------------------------------------------
# ============================================================================ #
# -----------------------------------------------------------------------------#
## Summarise Metrics -----------------------------------------------------------
# -----------------------------------------------------------------------------#
model_list <- list(xgb_train_fit, final_xgb_fit)
model_names <- c("Train", "Test")
sum_models_list <- list()

for (i in 1:length(model_list)) {
  bs_df <- bootstraps(model_list[[i]] %>% collect_predictions(), times = 1000)
  
  par_sum <- bs_df %>%
    mutate(
      pr = map_dbl(splits, bootstrap_pr),
      roc = map_dbl(splits, bootstrap_roc)
    ) %>%
    pivot_longer(cols = !c(splits, id), values_to = "val", names_to = "par") %>%
    group_by(par) %>%
    mutate(model = model_names[i])
  
  sum_models_list <- append(sum_models_list, list(par_sum))
}

sum_models <- bind_rows(sum_models_list)

sum_models %>%
  filter(par == "roc") %>%
  group_by(model) %>%
  summarise(
    mean = mean(val),
    ul = quantile(val, 0.975),
    ll = quantile(val, 0.025)
  ) -> roc_bootstrap

# -----------------------------------------------------------------------------#
## Build ROC Curves ------------------------------------------------------------
# -----------------------------------------------------------------------------#
xgb_roc_train <- xgb_train_fit %>%
  collect_predictions() %>%
  roc_curve(outcome, .pred_1, event_level = "first") %>%
  mutate(
    model = paste0(
      roc_bootstrap[2, 1],
      " - ",
      sprintf(roc_bootstrap[2, 2], fmt = '%#.3f'),
      " (",
      sprintf(roc_bootstrap[2, 4, drop = TRUE], fmt = '%#.3f'),
      "-",
      sprintf(roc_bootstrap[2, 3, drop = TRUE], fmt = '%#.3f'),
      ")"
    ),
    inx = 1
  )

xgb_roc_test <- final_xgb_fit %>%
  collect_predictions() %>%
  roc_curve(outcome, .pred_1, event_level = "first") %>%
  mutate(
    model = paste0(
      roc_bootstrap[1, 1],
      " - ",
      sprintf(roc_bootstrap[1, 2], fmt = '%#.3f'),
      " (",
      sprintf(roc_bootstrap[1, 4, drop = TRUE], fmt = '%#.3f'),
      "-",
      sprintf(roc_bootstrap[1, 3, drop = TRUE], fmt = '%#.3f'),
      ")"
    ),
    inx = 2
  )

# ---------------------------------------------------------------------------- #
## ROC Plot -------------------------------------------------------------------
# ---------------------------------------------------------------------------- #
roc_plot <- rbind(xgb_roc_train, xgb_roc_test) %>%
  ggplot(aes(x = 1 - specificity, y = sensitivity, color = model)) +
  geom_abline(
    lty = 2,
    alpha = 0.5,
    color = "gray50",
    linewidth = line_size
  ) +
  geom_path(linewidth = line_size) +
  geom_point(aes(x = 0.5, y = 0.2 - 0.05 * inx), shape = 15, size = 3) +
  geom_text(
    aes(x = 0.53, y = 0.2 - 0.05 * inx, label = model, size = 15),
    color = "black",
    hjust = 0,
    check_overlap = TRUE
  ) +
  coord_equal() +
  theme_bw() +
  plot_theme +
  scale_color_brewer(palette = color_pal) +
  theme(legend.position = "none", legend.title = element_blank())

# ---------------------------------------------------------------------------- #
## Calibration Plots ----------------------------------------------------------
# ---------------------------------------------------------------------------- #
calib_plot <- cal_plot(final_xgb_fit, xgb_train_fit) +
  plot_theme +
  scale_color_brewer(palette = color_pal)

# -----------------------------------------------------------------------------#
## Final Plot ------------------------------------------------------------------
# -----------------------------------------------------------------------------#
sums_plot <- ggarrange(
  roc_plot,
  calib_plot,
  labels = "AUTO", # Automatic labels for subplots
  ncol = 2
)

sums_plot

# -----------------------------------------------------------------------------#
## Save Outputs ----------------------------------------------------------------
# -----------------------------------------------------------------------------#
ggsave(
  filename = file.path("export", "fig1.pdf"),
  plot = ggplot2::last_plot(),
  width = 32,
  height = 16,
  dpi = 300,
  units = "cm",
  bg = "white"
)

save(
  sum_models, roc_bootstrap,
  xgb_roc_train, xgb_roc_test,
  roc_plot,
  calib_plot,
  file = "data/roc_data.RData"
)

# ============================================================================ #
# Figure 2 ---------------------------------------------------------------------
# ============================================================================ #
# ---------------------------------------------------------------------------- #
## SHAP data -------------------------------------------------------------------
# ---------------------------------------------------------------------------- #
xgb_shap_data <- bake(
  xgb_rec %>%
    prep(),
  has_role("predictor"),
  new_data = df_train,
  composition = "matrix"
)

shap_xgb <- shapviz(
  extract_fit_engine(final_xgb_fit),
  X_pred = xgb_shap_data,
  interactions = TRUE
)

# ---------------------------------------------------------------------------- #
## Figures ---------------------------------------------------------------------
# ---------------------------------------------------------------------------- #
shap_imp_bar_xgb <- sv_importance(
  shap_xgb,
  kind = "bar",
  show_numbers = TRUE,
  max_display = 15
)  +
  scale_y_discrete(labels = vars_label) +
  theme_classic() +
  plot_theme

shap_imp_bee_xgb <- sv_importance(
  shap_xgb,
  kind = "beeswarm",
  show_numbers = FALSE,
  max_display = 15
)  +
  scale_y_discrete(labels = vars_label) +
  theme_classic() +
  plot_theme


ggarrange(shap_imp_bar_xgb, 
          shap_imp_bee_xgb + 
            rremove("y.axis") + 
            rremove("y.text") + 
            rremove("y.ticks"),
          labels = "AUTO",
          ncol = 2, nrow = 1)

# ---------------------------------------------------------------------------- #
## Dependence plots ------------------------------------------------------------
# ---------------------------------------------------------------------------- #
dep_plot <- function(var, shap = shap_xgb, col = "dmg_sex_@_Male", x_lim = NULL) {
  if (is.null(x_lim)) {
    x_lim <- c(min(shap$X[var], na.rm = TRUE), max(shap$X[var], na.rm = TRUE))
  }
  shap$X$`dmg_sex_@_Male` <- factor(ifelse(shap$X$`dmg_sex_@_Male`==1, "Male", "Female"))
  sv_dependence(
    shap,
    v = var,
    color_var = col,
    alpha = 0.5,
    interactions = FALSE
  ) -> dp_line_1
  
  sv_dependence(
    shap,
    v = var,
    color_var = NULL,
    alpha = 0.5,
    interactions = TRUE
  ) -> dps_int_line_1
  
  dp_line_1 +
   # scale_color_brewer(palette = color_pal) +
    geom_line(data = dps_int_line_1$data, color = "black", linewidth = 1) +
    coord_cartesian(xlim = x_lim) +
    labs(x = label_get(var),
         color = "Sex") +
    theme_classic(base_size = 14) +
    plot_theme +
    theme(legend.position = "bottom")
}

# ---------------------------------------------------------------------------- #
## Figures ---------------------------------------------------------------------
# ---------------------------------------------------------------------------- #
ggarrange(ggarrange(shap_imp_bar_xgb, 
                    shap_imp_bee_xgb + 
                      rremove("y.axis") + 
                      rremove("y.text") + 
                      rremove("y.ticks"),
                    labels = "AUTO",
                    ncol = 2, nrow = 1),
          ggarrange(
            dep_plot("adms_age"),
            dep_plot("adms_length", x_lim = c(0,100)),
            labels = c("C", "D"),
            common.legend = TRUE,
            legend = "bottom",
            
            ncol = 2,
            nrow = 1
          ),
          nrow = 2,
          font.label = list(size = 20, color = "black", face = "bold")
          )


ggsave(filename = file.path("export","fig2.pdf"), plot = ggplot2::last_plot(), 
       width = 40, height = 26, dpi = 300, units = "cm", bg = "white")
