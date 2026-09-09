# ============================================================================ #
# Script: ranking_app/app.R
# Purpose: Launch the Shiny reviewer app used to collect human probability
#          rankings for model-generated patient cases.
# Inputs: ranking_app/R modules and patient/user CSV files resolved by
#         ranking_app/R/storage.R.
# Outputs: Interactive Shiny app; reviewer rankings are exported by user action.
# Notes: Run from the ranking_app directory so relative source paths resolve.
# ============================================================================ #

# ============================================================================ #
# Load Packages and Modules ----------------------------------------------------
# ============================================================================ #
library(shiny)
library(bslib)
library(tidyverse)
library(glue)

source("R/session.R")
source("R/storage.R")
source("R/patient_display.R")
source("R/ui.R")
source("R/server.R")

# ============================================================================ #
# Initialize App Data ----------------------------------------------------------
# ============================================================================ #
initialize_storage()

patients <- load_patient_data()
predictor_names <- setdiff(
  names(patients),
  c("id", "outcome", "model_prediction")
)
predictor_spec <- build_predictor_spec(predictor_names)

# ============================================================================ #
# Define UI and Launch App -----------------------------------------------------
# ============================================================================ #
ui <- fluidPage(
  theme = clinical_app_theme(),
  title = "Psychiatric Readmission Rating",
  clinical_app_styles(),
  exit_shutdown_script(),
  raw_data_details_script(),
  assessment_slider_touch_script(),
  uiOutput("main_ui")
)

shinyApp(ui, app_server(predictor_spec))
