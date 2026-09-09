# ============================================================================ #
# Script: 03 - model_assesment.R
# Description: This script is used for discrimination and calibration assessment.
# It computes bootstrap metrics for ROC and PR, builds ROC and PR curves for each model,
# and generates calibration plots using SCAM for both train and test data.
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
legend_theme <- theme(
  legend.text  = element_text(size = 16),
  legend.title = element_text(size = 18, face = "bold"),
  legend.key.size = grid::unit(1.2, "cm")
)

ggarrange(ggarrange(shap_imp_bar_xgb, 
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


ggsave(filename = file.path("export","fig4.pdf"), plot = ggplot2::last_plot(), 
       width = 40, height = 26, dpi = 300, units = "cm", bg = "white")
