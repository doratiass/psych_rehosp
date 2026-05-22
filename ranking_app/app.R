library(shiny)
library(bslib)
library(tidyverse)
library(glue)

source("R/session.R")
source("R/storage.R")
source("R/patient_display.R")
source("R/ui.R")
source("R/server.R")

initialize_storage()

patients <- load_patient_data()
predictor_names <- setdiff(
  names(patients),
  c("id", "outcome", "model_prediction")
)
predictor_spec <- build_predictor_spec(predictor_names)

ui <- fluidPage(
  theme = clinical_app_theme(),
  title = "Psychiatric Readmission Rating",
  clinical_app_styles(),
  exit_shutdown_script(),
  uiOutput("main_ui")
)

shinyApp(ui, app_server(predictor_spec))
