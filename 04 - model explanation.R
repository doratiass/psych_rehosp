# ============================================================================ #
# Script: 04 - model explanation.R
# Purpose: Explain the final XGBoost model with SHAP values (shapviz):
#          global importance (bar + beeswarm) and dependence plots for age and
#          length of stay, computed on the training data.
# Inputs: data/model_data.RData (from 02 - model_fitting.R).
# Outputs: export/fig4.pdf (manuscript Fig. 4: SHAP).
# ============================================================================ #

# ============================================================================ #
# Load Required Packages
# ============================================================================ #
source("00 - functions.R")
library(shapviz)
library(ggpubr)
set.seed(45)
cat("\f")

# ============================================================================ #
# Figure 4 ---------------------------------------------------------------------
# ============================================================================ #
# ---------------------------------------------------------------------------- #
## SHAP data -------------------------------------------------------------------
# ---------------------------------------------------------------------------- #
fitted_wf <- extract_workflow(final_xgb_fit)

fitted_rec <- extract_recipe(
  fitted_wf,
  estimated = TRUE
)

xgb_shap_data <- bake(
  fitted_rec,
  new_data = df_train,
  has_role("predictor"),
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
  labs(
    x = "Mean absolute SHAP value",
    y = NULL
  ) +
  theme_classic() +
  plot_theme

shap_imp_bee_xgb <- sv_importance(
  shap_xgb,
  kind = "beeswarm",
  show_numbers = FALSE,
  max_display = 15
)  +
  scale_y_discrete(labels = vars_label) +
  labs(
    x = "SHAP value (log-odds)",
    y = NULL,
    color = "Feature value"
  ) +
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
    labs(
      x = label_get(var),
      y = "SHAP value (log-odds)",
      color = "Sex"
    ) +
    plot_theme +
    theme(legend.position = "bottom")
}

# ---------------------------------------------------------------------------- #
## Figures ---------------------------------------------------------------------
# ---------------------------------------------------------------------------- #
legend_theme <- theme(
  legend.text  = element_text(size = 16),
  legend.title = element_text(size = 18, face = "bold"),
  legend.key.size = grid::unit(1.2, "cm")
)

fig4_plot <- ggarrange(ggarrange(shap_imp_bar_xgb,
                                 shap_imp_bee_xgb +
                                   rremove("y.axis") +
                                   rremove("y.text") +
                                   rremove("y.ticks"),
                                 labels = "AUTO",
                                 ncol = 2, nrow = 1),
                       ggarrange(
                         dep_plot("adms_age") + legend_theme,
                         dep_plot("adms_length", x_lim = c(0,120)) + legend_theme,
                         labels = c("C", "D"),
                         common.legend = TRUE,
                         legend = "bottom",
                         
                         ncol = 2,
                         nrow = 1
                       ),
                       nrow = 2,
                       font.label = list(size = 20, color = "black", face = "bold")
)
fig4_plot

ggsave(filename = file.path("export","fig4.pdf"), plot = fig4_plot,
       width = 40, height = 26, dpi = 300, units = "cm", bg = "white")

writeLines(capture.output(sessionInfo()), "export/session_info_04_model_explanation.txt")

