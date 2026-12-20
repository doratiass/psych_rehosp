# ============================================================================ #
# Script: 03 - model evaluation.R
# Purpose: Compare the XGBoost model with psychiatrist-estimated risk on the
#          same rated test-set patients: ROC-AUC (bootstrap CIs), calibration
#          (Brier, ICI, intercept, slope), inter-rater agreement (ICC),
#          subgroup calibration-in-the-large and decision curve analysis.
# Inputs: data/model_data.RData (from 02 - model_fitting.R) and the
#         psychiatrist rating CSV files in data/ranking/.
# Outputs: export/ml_vs_md_rating_design.csv, export/ml_vs_md_performance.csv,
#          data/rating_data.RData,
#          export/fig1.pdf (Fig. 1: ROC + calibration),
#          export/fig2.pdf (Fig. 2: decision curve analysis),
#          export/fig3.pdf (Fig. 3: subgroup calibration-in-the-large).
# Notes: The psychiatrist-rating design is partially crossed. Most patients were
#        rated by one psychiatrist, while a selected subgroup was rated by all
#        three psychiatrists. The fair primary comparison is therefore restricted
#        to patients with psychiatrist ratings, ML predictions, and observed
#        outcomes.
# ============================================================================ #

# ============================================================================ #
# Load Packages ----------------------------------------------------------------
# ============================================================================ #
source("00 - functions.R")
library(ggpubr)
library(probably)
library(dcurves)
library(betacal)
library(lme4)
library(ggrepel)
library(scales)
dir.create("data", showWarnings = FALSE, recursive = TRUE)
dir.create("export", showWarnings = FALSE, recursive = TRUE)

# final_xgb_fit, xgb_train_fit, df_test, ... (from 02 - model_fitting.R)
load("data/model_data.RData")

set.seed(45)
cat("\f")


# ============================================================================ #
# Create prediction DF ---------------------------------------------------------
# ============================================================================ #
# ---------------------------------------------------------------------------- #
## Load Psychiatrist Ratings ---------------------------------------------------
# ---------------------------------------------------------------------------- #

# TODO(landmark-30d): the outcome is now a qualifying rehospitalization on days
# 31 to 5 years after discharge, among patients alive, in CHS and not readmitted
# at day 30. The manuscript's description of the psychiatrist task must state
# this (the ratings were collected before the landmark was introduced), and the
# rated patients excluded by the landmark drop out of this comparison.
rank_path <- "data/ranking"
rankers <- list.files(rank_path)

ratings_raw <- map_dfr(rankers, ~read_csv(file.path(rank_path, .x), show_col_types = FALSE,
                                          col_types = cols(.default = col_character())))

ratings_clean <- ratings_raw %>%
  mutate(
    user_display_name = str_squish(as.character(user_display_name)),
    user_file_name = str_squish(as.character(user_file_name)),
    case_id = str_squish(as.character(case_id)),
    rating = suppressWarnings(as.numeric(rating)),
    timestamp = parse_datetime_col(timestamp),
    case_started_at = parse_datetime_col(case_started_at),
    case_saved_at = parse_datetime_col(case_saved_at),
    time_to_rating_seconds = suppressWarnings(
      as.numeric(time_to_rating_seconds)
    ),
    rating_exclusion_reason = case_when(
      is.na(case_id) | case_id == "" ~ "missing_case_id",
      is.na(user_file_name) | user_file_name == "" ~ "missing_user_file_name",
      is.na(rating) ~ "missing_rating",
      TRUE ~ NA_character_
    )
  )

ratings_valid <- ratings_clean %>%
  filter(is.na(rating_exclusion_reason)) %>%
  arrange(
    user_file_name,
    case_id,
    desc(case_saved_at),
    desc(timestamp)
  ) %>%
  distinct(user_file_name, case_id, .keep_all = TRUE)

# ---------------------------------------------------------------------------- #
## Load ML Predictions -------------------------------------------------
# ---------------------------------------------------------------------------- #
ml_predictions <- bind_cols(
  testing(final_xgb_fit$splits[[1]]) %>%
    select(case_id = id, med_post_hosp_n_antipsychotics),
  collect_predictions(final_xgb_fit) %>%
    cal_apply(cal_estimate_logistic(xgb_train_fit, smooth = TRUE)) %>%
    select(ml_pred = .pred_1, outcome)
) %>%
  mutate(outcome_num = as.numeric(ifelse(outcome=="1",1,0)))

# ---------------------------------------------------------------------------- #
## Rating Design Summary --------------------------------------------------------
# ---------------------------------------------------------------------------- #
case_rating_counts <- ratings_valid %>%
  group_by(case_id) %>%
  summarise(
    n_raters = n_distinct(user_file_name),
    .groups = "drop"
  )

rating_design_by_psychiatrist <- ratings_valid %>%
  group_by(user_display_name, user_file_name) %>%
  summarise(
    n_ratings = n(),
    n_unique_cases = n_distinct(case_id),
    rating_median = safe_median(rating),
    rating_q1 = safe_quantile(rating, 0.25),
    rating_q3 = safe_quantile(rating, 0.75),
    time_seconds_median = safe_median(time_to_rating_seconds),
    time_seconds_q1 = safe_quantile(time_to_rating_seconds, 0.25),
    time_seconds_q3 = safe_quantile(time_to_rating_seconds, 0.75),
    .groups = "drop"
  ) %>%
  mutate(
    summary_type = "psychiatrist",
    cases_rated_once = NA_integer_,
    cases_rated_by_all_three = NA_integer_,
    total_rated_cases = NA_integer_,
    total_linked_cases = NA_integer_
  ) %>%
  select(summary_type, everything())

rating_design_overall <- tibble(
  summary_type = "overall",
  user_display_name = "All psychiatrists",
  user_file_name = "all",
  n_ratings = nrow(ratings_valid),
  n_unique_cases = n_distinct(ratings_valid$case_id),
  rating_median = safe_median(ratings_valid$rating),
  rating_q1 = safe_quantile(ratings_valid$rating, 0.25),
  rating_q3 = safe_quantile(ratings_valid$rating, 0.75),
  time_seconds_median = safe_median(ratings_valid$time_to_rating_seconds),
  time_seconds_q1 = safe_quantile(ratings_valid$time_to_rating_seconds, 0.25),
  time_seconds_q3 = safe_quantile(ratings_valid$time_to_rating_seconds, 0.75),
  cases_rated_once = sum(case_rating_counts$n_raters == 1),
  cases_rated_by_all_three = sum(case_rating_counts$n_raters == 3),
  total_rated_cases = n_distinct(ratings_valid$case_id),
  total_linked_cases = n_distinct(
    intersect(ratings_valid$case_id, ml_predictions$case_id)
  )
)

rating_design_summary <- bind_rows(
  rating_design_by_psychiatrist,
  rating_design_overall
)

write_csv(rating_design_summary, "export/ml_vs_md_rating_design.csv")

# ---------------------------------------------------------------------------- #
## Patient-Level Psychiatrist Benchmark ----------------------------------------
# ---------------------------------------------------------------------------- #
# The primary human benchmark uses the available rating for singly rated patients
# and the mean rating for patients rated by all three psychiatrists. Rare partial
# multi-rater cases, if present, are kept and clearly flagged.

md_patient_scores <- ratings_valid %>%
  group_by(case_id) %>%
  summarise(
    n_raters = n_distinct(user_file_name),
    raters = paste(sort(unique(user_file_name)), collapse = "; "),
    md_score_mean = mean(rating, na.rm = TRUE),
    md_score_median = median(rating, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    rating_design = case_when(
      n_raters == 1 ~ "one_psychiatrist",
      n_raters == 3 ~ "three_psychiatrists",
      TRUE ~ paste0(n_raters, "_psychiatrists")
    )
  )

# ---------------------------------------------------------------------------- #
## ICC - rating agreement ----------------------------------------
# ---------------------------------------------------------------------------- #

# Clean and keep one rating per psychiatrist-case pair
ratings_clean <- ratings_valid %>%
  mutate(
    rating = as.numeric(rating),
    rating_pct = rating * 100
  ) %>%
  filter(!is.na(user_file_name), !is.na(case_id), !is.na(rating_pct)) %>%
  group_by(case_id, user_file_name) %>%
  summarise(rating_pct = mean(rating_pct), .groups = "drop")

# Keep the subset reviewed by all three psychiatrists
shared_ratings <- ratings_clean %>%
  group_by(case_id) %>%
  filter(n_distinct(user_file_name) == 3) %>%
  ungroup() %>%
  mutate(
    case_id = factor(case_id),
    user_file_name = factor(user_file_name)
  )

# Mixed-effects model:
# rating = overall mean + patient random effect + psychiatrist random effect + residual noise
icc_model <- lmer(
  rating_pct ~ 1 + (1 | case_id) + (1 | user_file_name),
  data = shared_ratings,
  REML = TRUE
)

# Extract variance components
(var_comp <- as.data.frame(VarCorr(icc_model)))

var_patient <- var_comp %>%
  filter(grp == "case_id") %>%
  pull(vcov)

var_doctor <- var_comp %>%
  filter(grp == "user_file_name") %>%
  pull(vcov)

var_residual <- var_comp %>%
  filter(grp == "Residual") %>%
  pull(vcov)

(icc_patient <- var_patient / (var_patient + var_doctor + var_residual))

doctor_variance_share <- var_doctor / (var_patient + var_doctor + var_residual)

icc_results <- tibble(
  variance_patient = var_patient,
  variance_psychiatrist = var_doctor,
  variance_residual = var_residual,
  ICC_patient = icc_patient,
  psychiatrist_variance_share = doctor_variance_share
)

icc_results

plot_df <- shared_ratings %>%
  group_by(case_id) %>%
  mutate(mean_rating = mean(rating_pct)) %>%
  ungroup() %>%
  mutate(case_id_ordered = fct_reorder(case_id, mean_rating))

ggplot(plot_df, aes(x = case_id_ordered, y = rating_pct, color = user_file_name)) +
  geom_line(aes(group = case_id_ordered), color = "grey70", linewidth = 0.5) +
  geom_point(size = 2.5, alpha = 0.9) +
  labs(
    x = "Patient case, ordered by mean psychiatrist-estimated risk",
    y = "Psychiatrist-estimated 5-year rehospitalization risk (%)",
    color = "Psychiatrist"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )


# ---------------------------------------------------------------------------- #
## Join Psychiatrist Benchmark with ML Predictions -----------------------------
# ---------------------------------------------------------------------------- #

analysis_df <- md_patient_scores %>%
  inner_join(ml_predictions, by = "case_id") %>%
  filter(
    !is.na(outcome),
    !is.na(outcome_num),
    !is.na(ml_pred),
    !is.na(md_score_mean)
  )

# ============================================================================ #
# Discrimination Analysis ------------------------------------------------------
# ============================================================================ #
# ML and psychiatrist ROC-AUC are estimated on the exact same patients. The AUC
# difference is ML AUC minus the primary psychiatrist benchmark AUC.

primary_ml_auc <- auc_estimate(analysis_df, "ml_pred")
primary_md_auc <- auc_estimate(analysis_df, "md_score_mean")

auc_bootstrap <- bootstrap_auc(
  analysis_df,
  md_score_col = "md_score_mean",
  n_boot = n_boot
)

ml_ci <- ci_quantiles(auc_bootstrap$ml_auc)
md_ci <- ci_quantiles(auc_bootstrap$md_auc)
diff_ci <- ci_quantiles(auc_bootstrap$auc_difference)

performance_discrimination <- tibble(
  analysis = "discrimination",
  model = c(
    "ML predicted risk",
    "Psychiatrist rating",
    "Difference: ML minus psychiatrist"
  ),
  metric = "roc_auc",
  estimate = c(
    primary_ml_auc,
    primary_md_auc,
    primary_ml_auc - primary_md_auc
  ),
  ci_lower = c(ml_ci[[1]], md_ci[[1]], diff_ci[[1]]),
  ci_upper = c(ml_ci[[2]], md_ci[[2]], diff_ci[[2]]),
  n_patients = nrow(analysis_df),
  n_events = sum(analysis_df$outcome_num == 1),
  n_boot = n_boot
)

# -----------------------------------------------------------------------------#
## Build ROC Curves ------------------------------------------------------------
# -----------------------------------------------------------------------------#
performance_discrimination

roc_ml <- analysis_df %>%
  roc_curve(outcome, ml_pred, event_level = "first") %>%
  mutate(
    model = paste0(
      performance_discrimination[1, 2],
      " - ",
      sprintf(performance_discrimination[1, 4], fmt = '%#.3f'),
      " (",
      sprintf(performance_discrimination[1, 5, drop = TRUE], fmt = '%#.3f'),
      "-",
      sprintf(performance_discrimination[1, 6, drop = TRUE], fmt = '%#.3f'),
      ")"
    ),
    inx = 1
  )

roc_md <- analysis_df %>%
  roc_curve(outcome, md_score_mean, event_level = "first") %>%
  mutate(
    model = paste0(
      performance_discrimination[2, 2],
      " - ",
      sprintf(performance_discrimination[2, 4], fmt = '%#.3f'),
      " (",
      sprintf(performance_discrimination[2, 5, drop = TRUE], fmt = '%#.3f'),
      "-",
      sprintf(performance_discrimination[2, 6, drop = TRUE], fmt = '%#.3f'),
      ")"
    ),
    inx = 2
  )

# ---------------------------------------------------------------------------- #
## ROC Plot -------------------------------------------------------------------
# ---------------------------------------------------------------------------- #
roc_plot <- rbind(roc_ml, roc_md) %>%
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

# ============================================================================ #
# Calibration Analysis ---------------------------------------------------------
# ============================================================================ #
# Psychiatrist ratings are used on their original 0-1 scale. The difference is
# ML minus psychiatrist; for Brier score and ICI, negative values favor ML.

calibration_estimates <- calibration_pair(
  analysis_df,
  ml_prob_col = "ml_pred",
  md_prob_col = "md_score_mean"
)

calibration_bootstrap <- bootstrap_calibration(
  analysis_df,
  ml_prob_col = "ml_pred",
  md_prob_col = "md_score_mean",
  n_boot = n_boot
)

calibration_ci <- calibration_ci_summary(calibration_bootstrap)

performance_calibration <- calibration_performance_table(
  calibration_estimates = calibration_estimates,
  calibration_ci = calibration_ci,
  n_patients = nrow(analysis_df),
  n_events = sum(analysis_df$outcome_num == 1),
  n_boot = n_boot
)

primary_performance <- bind_rows(
  performance_discrimination,
  performance_calibration
)

write_csv(primary_performance, "export/ml_vs_md_performance.csv")


save(analysis_df, file = file.path("data","rating_data.RData"))

# ---------------------------------------------------------------------------- #
## Calibration Plots ----------------------------------------------------------
# ---------------------------------------------------------------------------- #
calib_plot <- cal_plot_ml_md(analysis_df) +
  plot_theme +
  scale_color_brewer(palette = color_pal)

# ============================================================================ #
# Figure 1 ---------------------------------------------------------------------
# ============================================================================ #
sums_plot <- ggarrange(
  roc_plot,
  calib_plot,
  labels = "AUTO", # Automatic labels for subplots
  ncol = 2
)

sums_plot

ggsave(
  filename = file.path("export", "fig1.pdf"),
  plot = sums_plot,
  width = 40,
  height = 20,
  dpi = 300,
  units = "cm",
  bg = "white"
)

# ============================================================================ #
# Figure 3: subgroup calibration-in-the-large ----------------------------------
# ============================================================================ #
fair_df <- left_join(
  testing(final_xgb_fit$splits[[1]]),
  analysis_df %>% select(id = case_id, md_pred = md_score_mean, ml_pred)
) %>%
  transmute(
    dmg_sex, dmg_sector, dmg_ses, dmg_periphery, outcome,dmg_birth_place,
    #dmg_immigration = ifelse(dmg_immigration == "TRUE", "Immigrant", "Non-immigrant"),
    outcome_num = as.numeric(as.character(outcome)),
    age_group = as.character(cut(
      adms_age,
      breaks = c(-Inf, 24, 34, 44, 54, Inf),
      labels = c("18-24", "25-34", "35-44", "45-54", "55-65"),
      right = TRUE
    )),
    ml_pred,
    md_pred ,
    pred_class = factor(
      if_else(ml_pred >= 0.3, 1, 0),
      levels = c(0, 1)
    ),
    lp = qlogis(ml_pred)
  )

prot_var <- list(Sector = "dmg_sector",
                 Sex = "dmg_sex",
                 SES = "dmg_ses",
                 Periphery = "dmg_periphery",
                 Age = "age_group",
                 `Birth Place` = "dmg_birth_place")

ml_group_cal <- group_cal(fair_df, prot_var, xmin = 0.15, xmax = 0.6) +
  ggtitle("Machine-learning model")
md_group_cal <- group_cal(fair_df, prot_var, pred_col = "md_pred", xmin = 0.15, xmax = 0.6) +
  ggtitle("Psychiatrists-estimated risk")

fig3_plot <- ggpubr::ggarrange(
  ml_group_cal,
  md_group_cal,
  nrow = 1
)
fig3_plot

# Manuscript Fig. 3 (was saved as fig2.pdf)
ggsave(filename = file.path("export","fig3.pdf"), plot = fig3_plot,
       width = 35, height = 20, dpi = 300, units = "cm", bg = "white")

# ============================================================================ #
# Figure 2: decision curve analysis (DCA) --------------------------------------
# ============================================================================ #

dc_plot_df <- dcurves::dca(
  outcome_num ~ md_score_mean +
    ml_pred +
    med_post_hosp_n_antipsychotics,
  data = analysis_df,
  as_probability = c("med_post_hosp_n_antipsychotics")
) %>%
  standardized_net_benefit() %>%
  as_tibble() %>%
  mutate(
    label = factor(
      case_when(
        label == "md_score_mean" ~ "Psychiatrists ratings",
        label == "ml_pred" ~ "Model predictions",
        label == "med_post_hosp_n_antipsychotics" ~ "Post-discharge antipsychotic (count)",
        label == "Treat All" ~ "Assume everyone will be rehospitalized",
        label == "Treat None" ~ "Assume no one will be rehospitalized",
        TRUE ~ label
      ),
      levels = c(
        "Model predictions",
        "Psychiatrists ratings",
        "Post-discharge antipsychotic (count)",
        "Assume everyone will be rehospitalized",
        "Assume no one will be rehospitalized"
      )
    ),
    inx = as.numeric(label)
  ) %>%
  dplyr::filter(!is.na(standardized_net_benefit))

fig2_plot <- dc_plot_df %>%
  ggplot(aes(x = threshold, y = standardized_net_benefit, color = label)) +
  # geom_area(
  #   data = dc_plot_df %>%
  #     filter(
  #       label %in%
  #         c("Penalized Logistic Regression", "XGBoost", "Neural Network")
  #     ),
  #   aes(fill = label, group = label),
  #   alpha = 0.5,
  #   position = 'identity'
  # ) +
  geom_line(aes(linetype = label), linewidth = 1) +
  scale_linetype_manual(
    values = c("solid", "solid", "solid", "solid", "solid", "solid")
  ) +
  coord_equal(ylim = c(-0.05, 1.02), xlim = c(-0.05, 1.02)) +
  geom_point(aes(x = 0.25, y = 1.05 - 0.05 * inx), shape = 15, size = 3) +
  geom_text(
    aes(x = 0.3, y = 1.05 - 0.05 * inx, label = label, size = 15),
    color = "black",
    hjust = 0,
    check_overlap = T
  ) +
  scale_x_continuous(
    labels = scales::percent_format(accuracy = 1),
    sec.axis = sec_axis(
      ~.,
      name = "Benefit:Cost Ratio",
      breaks = c(0.05, 0.25, 0.5, 0.75, 0.95),
      labels = c('1/19', '1/3', '1/1', '3/1', '19/1')
    )
  ) +
  labs(
    x = "Threshold Probability",
    y = "Standardized Net Benefit",
    color = ""
  ) +
  theme_bw() +
  plot_theme +
  scale_color_brewer(palette = color_pal) +
  theme(legend.position = "none")
fig2_plot

# Manuscript Fig. 2 (was saved as fig3.pdf)
ggsave(
  filename = file.path("export", "fig2.pdf"),
  plot = fig2_plot,
  width = 20,
  height = 20,
  dpi = 300,
  units = "cm",
  bg = "white"
)

writeLines(capture.output(sessionInfo()), "export/session_info_03_model_evaluation.txt")
