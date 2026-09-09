# ============================================================================ #
# Script: ranking_app/R/patient_display.R
# Purpose: Define predictor metadata and helper functions for displaying patient
#          features as reviewer-facing narratives and structured raw data.
# Inputs: Predictor names from ranking_app/data/patients.csv and single patient
#         rows selected by the reviewer app.
# Outputs: Predictor specification tables, narrative summaries, formatted values,
#          and raw-data UI sections.
# Notes: Display labels and grouping are presentation metadata only; they do not
#        change model inputs or patient-level values.
# ============================================================================ #

# ============================================================================ #
# Load Packages ----------------------------------------------------------------
# ============================================================================ #
library(tibble)

# ============================================================================ #
# Predictor Metadata -----------------------------------------------------------
# ============================================================================ #
# A single source of truth for all predictor metadata, grouping, UI limits,
# and categorical mappings.
PREDICTOR_CONFIG <- tribble(
  ~field_name                                                    , ~type         , ~input_kind     , ~label                                  , ~display_label           , ~section                                 , ~subsection                 , ~description                                                                                       , ~min , ~max , ~step , ~plausible_min , ~plausible_max , ~example_value       , ~default_value , ~display_values                                                                                    , ~display_labels                                                                                             , ~display_to_model                                                       , ~display_order ,

  # === Admission ===
  "adms_age"                                                     , "numeric"     , "numeric"       , "Age at admission (Years)"              , "Age"                    , "Demographics and Mental Health history" , "Demographic profile"       , "Patient's age at the time of the index admission in years."                                       ,    0 ,  120 , 1     , 18             ,             65 , "24"                 , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,
  "adms_length"                                                  , "numeric"     , "integer"       , "Length of stay (Days)"                 , "Length of stay"         , "Admission"                              , "Admission characteristics" , "Total duration of the index hospital admission in days."                                          ,    0 , NA   , 1     ,  0             ,            800 , "14"                 , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,
  "adms_time"                                                    , "numeric"     , "numeric"       , "Time of admission (Hour)"              , "Admit Hour"             , "Admission"                              , "Admission characteristics" , "Hour of the day when the patient was admitted (0-23)."                                            , NA   , NA   , 1     ,  0             ,             24 , "3"                  , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,
  "adms_department"                                              , "categorical" , "select"        , "Admission department"                  , "Admit Dept"             , "Admission"                              , "Admission characteristics" , "The hospital department to which the patient was initially admitted."                             , NA   , NA   , NA    , NA             , NA             , "Psychiatric ward"   , NA_character_  , list(c("", "Psychiatric ward", "Internal Medicine", "Other"))                                      , list(c("Select...", "Psychiatric ward", "Internal Medicine", "Other"))                                      , list(c("unknown", "Mental.health", "Internal.medicine", "other"))       , NA_real_       ,
  "adms_ref"                                                     , "categorical" , "select"        , "Admission referral source"             , "Referral Source"        , "Admission"                              , "Admission characteristics" , "The setting or authority that referred the patient for admission (e.g., ER, court order)."        , NA   , NA   , NA    , NA             , NA             , "ER"                 , NA_character_  , list(c("", "ER", "Other hospital / court referral", "Other"))                                      , list(c("Select...", "ER", "Other hospital / court referral", "Other"))                                      , list(c("unknown", "ER", "other", "Other"))                              , NA_real_       ,
  "adms_release"                                                 , "categorical" , "select"        , "Discharge disposition"                 , "Discharge Disp"         , "Admission"                              , "Admission characteristics" , "The destination or formal status of the patient upon discharge from the hospital."                , NA   , NA   , NA    , NA             , NA             , "Discharged Home"    , NA_character_  , list(c("", "Discharged Home", "Transfer to another hospital", "Discharge against medical advise")) , list(c("Select...", "Discharged Home", "Transfer to another hospital", "Discharge against medical advise")) , list(c("unknown", "Discharge...home", "Transfer", "other"))             , NA_real_       ,

  # === Demographics and Mental Health History ===
  "dmg_sex"                                                      , "categorical" , "select"        , "Sex"                                   , "Sex"                    , "Demographics and Mental Health history" , "Demographic profile"       , "Biological sex of the patient."                                                                   , NA   , NA   , NA    , NA             , NA             , "Male"               , NA_character_  , list(c("", "Male", "Female"))                                                                      , list(c("Select...", "Male", "Female"))                                                                      , list(c("unknown", "Male", "Female"))                                    , NA_real_       ,
  "dmg_birth_place"                                              , "categorical" , "select"        , "Birth place"                           , "Birthplace"             , "Demographics and Mental Health history" , "Demographic profile"       , "Patient's geographic origin of birth (Israel vs. Abroad)."                                        , NA   , NA   , NA    , NA             , NA             , "Israel"             , NA_character_  , list(c("", "Israel", "Abroad"))                                                                    , list(c("Select...", "Israel", "Abroad"))                                                                    , list(c("unknown", "Israel", "Abroad"))                                  , NA_real_       ,
  "dmg_sector"                                                   , "categorical" , "select"        , "Population sector"                     , "Sector"                 , "Demographics and Mental Health history" , "Demographic profile"       , "Demographic population sector as defined in the EMR."                                             , NA   , NA   , NA    , NA             , NA             , "General population" , NA_character_  , list(c("", "General population", "Other"))                                                         , list(c("Select...", "General population", "Other"))                                                         , list(c("unknown", "General", "other"))                                  , NA_real_       ,
  "dmg_ses"                                                      , "categorical" , "select"        , "Socioeconomic status (SES)"            , "SES"                    , "Demographics and Mental Health history" , "Demographic profile"       , "Socioeconomic status index based on the patient's residential area."                              , NA   , NA   , NA    , NA             , NA             , "Medium"             , NA_character_  , list(c("", "Low", "Medium", "High"))                                                               , list(c("Select...", "Low", "Medium", "High"))                                                               , list(c("unknown", "Low", "Medium", "other"))                            , NA_real_       ,
  "dmg_periphery"                                                , "categorical" , "select"        , "Periphery index"                       , "Periphery"              , "Demographics and Mental Health history" , "Demographic profile"       , "Geographic centrality or periphery level of the patient's primary residence."                     , NA   , NA   , NA    , NA             , NA             , "Medium"             , NA_character_  , list(c("", "Very low", "Low", "Medium", "Central", "Very central"))                                , list(c("Select...", "Very low", "Low", "Medium", "Central", "Very central"))                                , list(c("unknown", "other", "other", "Medium", "other", "Very.central")) , NA_real_       ,
  "er_mh_n"                                                      , "numeric"     , "integer"       , "Prior mental health ER visits"         , "Prior MH ER visits"     , "Demographics and Mental Health history" , "Mental health ER history"  , "Total number of mental health-related emergency room visits prior to the index admission."        ,    0 , NA   , 1     ,  0             ,             20 , "2"                  , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,
  "er_mh_diff_fac"                                               , "numeric"     , "integer"       , "Distinct mental health ER facilities"  , "Distinct MH ERs"        , "Demographics and Mental Health history" , "Mental health ER history"  , "Number of distinct emergency room facilities visited by the patient for mental health reasons."   ,    0 , NA   , 1     ,  0             ,              2 , "1"                  , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,

  # === In Hospital Data ===
  "img_in_head"                                                  , "numeric"     , "binary_toggle" , "Head imaging performed"                , "Head Imaging"           , "In hospital data"                       , "Imaging"                   , "Indicates whether a head imaging procedure (e.g., CT, MRI) was performed during the admission."   , NA   , NA   , NA    ,  0             ,             15 , "1"                  , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,
  "med_in_hosp_antipsychotics"                                   , "numeric"     , "integer"       , "In-hospital antipsychotics (n)"        , "In-hosp Antipsychotics" , "In hospital data"                       , "In-hospital medication"    , "Total count of antipsychotic medications administered during the hospital stay."                  ,    0 ,  600 , 1     ,  0             ,            600 , "1"                  , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,
  "med_in_hosp_cardiovascular"                                   , "numeric"     , "integer"       , "In-hospital cardiovascular agents (n)" , "In-hosp Cardio Agents"  , "In hospital data"                       , "In-hospital medication"    , "Total count of cardiovascular medications administered during the hospital stay."                 ,    0 ,  250 , 1     ,  0             ,            300 , "0"                  , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,
  "labs_hosp_val_hem_01_hemoglobin"                              , "numeric"     , "numeric"       , "Hemoglobin (g/dL)"                     , "Hemoglobin"             , "In hospital data"                       , "Lab tests"                 , "Hemoglobin level measured during admission (g/dL)."                                               ,    0 , NA   , 0.1   ,  4             ,             20 , "13.2"               , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,
  "labs_hosp_val_hem_03_mcv"                                     , "numeric"     , "numeric"       , "Mean corpuscular volume (fL)"          , "MCV"                    , "In hospital data"                       , "Lab tests"                 , "Mean corpuscular volume (MCV) measured during admission (fL)."                                    ,    0 , NA   , 0.1   , 60             ,            110 , "89.0"               , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,
  "labs_hosp_val_hem_04_rdw"                                     , "numeric"     , "numeric"       , "Red cell distribution width (%)"       , "RDW"                    , "In hospital data"                       , "Lab tests"                 , "Red cell distribution width (RDW) measured during admission (%)."                                 ,    0 , NA   , 0.1   , 10             ,             50 , "13.5"               , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,
  "labs_hosp_val_inf_01_wbc"                                     , "numeric"     , "numeric"       , "White blood cell count (10^3/uL)"      , "WBC"                    , "In hospital data"                       , "Lab tests"                 , "White blood cell (WBC) count measured during admission (10^3/uL)."                                ,    0 , NA   , 0.1   ,  0.5           ,             50 , "8.4"                , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,
  "labs_hosp_val_inf_02_neutrophils"                             , "numeric"     , "numeric"       , "Neutrophils"                           , "Neutrophils"            , "In hospital data"                       , "Lab tests"                 , "Absolute neutrophil count measured during admission."                                             ,    0 , NA   , 0.1   ,  0             ,             30 , "4.9"                , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,
  "labs_hosp_val_inf_03_lymphocytes"                             , "numeric"     , "numeric"       , "Lymphocytes"                           , "Lymphocytes"            , "In hospital data"                       , "Lab tests"                 , "Absolute lymphocyte count measured during admission."                                             ,    0 , NA   , 0.1   ,  0             ,             10 , "2.2"                , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,
  "labs_hosp_val_inf_04_eosinophils"                             , "numeric"     , "numeric"       , "Eosinophils"                           , "Eosinophils"            , "In hospital data"                       , "Lab tests"                 , "Absolute eosinophil count measured during admission."                                             ,    0 , NA   , 0.1   ,  0             ,              5 , "0.2"                , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,
  "labs_hosp_val_inf_05_crp"                                     , "numeric"     , "numeric"       , "C-reactive protein (mg/L)"             , "CRP"                    , "In hospital data"                       , "Lab tests"                 , "C-reactive protein (CRP) level measured during admission (mg/L)."                                 ,    0 , NA   , 0.1   ,  0             ,            250 , "5"                  , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,
  "labs_hosp_val_met_01_glucose"                                 , "numeric"     , "numeric"       , "Glucose (mg/dL)"                       , "Glucose"                , "In hospital data"                       , "Lab tests"                 , "Blood glucose level measured during admission (mg/dL)."                                           ,    0 , NA   , 0.1   , 20             ,            600 , "92"                 , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,
  "labs_hosp_val_ren_01_creatinine"                              , "numeric"     , "numeric"       , "Creatinine (mg/dL)"                    , "Creatinine"             , "In hospital data"                       , "Lab tests"                 , "Serum creatinine level measured during admission (mg/dL)."                                        ,    0 , NA   , 0.01  ,  0.1           ,             15 , "0.9"                , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,
  "labs_hosp_val_ren_02_urea"                                    , "numeric"     , "numeric"       , "Urea / BUN (mg/dL)"                    , "Urea"                   , "In hospital data"                       , "Lab tests"                 , "Blood urea nitrogen or serum urea level measured during admission (mg/dL)."                       ,    0 , NA   , 0.1   ,  1             ,            200 , "28"                 , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,

  # === Discharge Medications ===
  "med_post_hosp_fga"                                            , "numeric"     , "integer"       , "1st-generation antipsychotic types"    , "FGA medication types"   , "Discharge medications"                  , "Post-discharge medication" , "Number of first-generation (typical) antipsychotic medication types prescribed at or after discharge." ,    0 , NA   , 1     ,  0             ,              3 , "0"                  , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    ,              3 ,
  "med_post_hosp_sga"                                            , "numeric"     , "integer"       , "2nd-generation antipsychotic types"    , "SGA medication types"   , "Discharge medications"                  , "Post-discharge medication" , "Number of second-generation (atypical) antipsychotic medication types prescribed at or after discharge." ,    0 , NA   , 1     ,  0             ,              3 , "1"                  , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    ,              4 ,
  "med_post_hosp_none"                                           , "numeric"     , "binary_toggle" , "No post-discharge psychiatric meds"    , "No psychiatric medications post-discharge", "Discharge medications"           , "Post-discharge medication" , "Indicates if the patient did not purchase or receive any psychiatric medications post-discharge." , NA   , NA   , NA    , NA             , NA             , "1"                  , "1"            , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    ,              1 ,
  "med_post_hosp_n_inj"                                          , "numeric"     , "integer"       , "Long-acting injectable medication types" , "LAI medication types" , "Discharge medications"                  , "Post-discharge medication" , "Number of long-acting injectable (LAI) psychiatric medication types prescribed."                  ,    0 , NA   , 1     ,  0             ,             25 , "0"                  , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    ,              7 ,
  "med_post_hosp_n_antipsychotics"                               , "numeric"     , "integer"       , "Distinct antipsychotics prescribed"    , "Distinct antipsychotics", "Discharge medications"                  , "Post-discharge medication" , "Total number of distinct antipsychotic medications prescribed post-discharge."                    ,    0 , NA   , 1     ,  0             ,              5 , "1"                  , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    ,              2 ,
  "med_post_hosp_diazepines_oxazepines_thiazepines_and_oxepines" , "numeric"     , "integer"       , "Benzodiazepine / Z-drug medication types", "BZD/Z-drug medication types", "Discharge medications"                , "Post-discharge medication" , "Number of prescribed diazepine, oxazepine, thiazepine, and oxepine medication types."             ,    0 , NA   , 1     ,  0             ,             50 , "0"                  , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    ,              5 ,
  "med_post_hosp_thioxanthene_derivatives"                       , "numeric"     , "integer"       , "Thioxanthene derivative medication types", "Thioxanthene medication types", "Discharge medications"              , "Post-discharge medication" , "Number of thioxanthene derivative medication types prescribed."                                   ,    0 , NA   , 1     ,  0             ,             15 , "0"                  , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    ,              6
)

SECTION_PREFIX_RULES <- tribble(
  ~prefix              , ~section                                        , ~subsection                                      , ~formatter_type             , ~missing_label,
  "past_diag_time_"    , "Past medical history (pre-index admission)"    , "Prior diagnoses"                               , "prior_diagnosis_time"      , "No prior diagnosis recorded",
  "visit_type_"        , "Past medical history (pre-index admission)"    , "Prior healthcare utilization"                   , "count"                     , NA_character_,
  "labs_val_"          , "Past medical history (pre-index admission)"    , "Prior laboratory results"                       , "numeric"                   , NA_character_,
  "med_out_time_"      , "Past medical history (pre-index admission)"    , "Prior outpatient medication exposure"           , "prior_medication_time"     , "No prior purchase recorded",
  "diag_facility_"     , "Index admission"                              , "Admission characteristics and diagnoses"        , "dummy_category"            , "No",
  "adms_department_"   , "Index admission"                              , "Admission characteristics and diagnoses"        , "dummy_category"            , "No",
  "adms_ref_"          , "Index admission"                              , "Admission characteristics and diagnoses"        , "dummy_category"            , "No",
  "adms_release_"      , "Index admission"                              , "Admission characteristics and diagnoses"        , "dummy_category"            , "No",
  "diag_"              , "Index admission"                              , "Admission characteristics and diagnoses"        , "diagnosis_presence"        , "No",
  "labs_hosp_val_"     , "Index admission"                              , "Laboratory results during index admission"      , "numeric"                   , NA_character_,
  "med_in_hosp_"       , "Index admission"                              , "Medications during index admission"             , "count"                     , NA_character_,
  "img_in_"            , "Index admission"                              , "Imaging during index admission"                 , "count"                     , NA_character_,
  "dmg_"               , "Demographics"                                 , "Demographic profile"                            , "demographic"               , NA_character_
)

DUMMY_DISPLAY_PREFIXES <- tribble(
  ~prefix                  , ~label,
  "diag_facility_"         , "Facility",
  "dmg_birth_date_month_"  , "Birth date month",
  "dmg_birth_date_dow_"    , "Birth date day of week",
  "dmg_birth_place_"       , "Birth place",
  "dmg_immigration_"       , "Immigration",
  "dmg_residency_"         , "Residency",
  "dmg_periphery_"         , "Periphery",
  "dmg_sector_"            , "Sector",
  "dmg_status_"            , "Status",
  "dmg_ses_"               , "SES",
  "dmg_sex_"               , "Sex",
  "adms_department_"       , "Department",
  "adms_ref_"              , "Referral",
  "adms_release_"          , "Release"
)

INDEX_ADMISSION_OVERVIEW_SUBSECTION <- "Admission characteristics and diagnoses"

DISPLAY_SECTION_ORDER <- c(
  "Index admission",
  "Demographics",
  "Past medical history (pre-index admission)",
  "Discharge / post-discharge medications"
)

# ============================================================================ #
# Lab Reference Ranges ---------------------------------------------------------
# ============================================================================ #
empty_lab_reference_ranges <- function() {
  tibble(
    displayed_test = character(),
    min_normal = numeric(),
    max_normal = numeric(),
    lab_key = character()
  )
}

normalize_lab_reference_label <- function(label) {
  label <- if (is.null(label)) "" else label
  stringr::str_to_lower(stringr::str_squish(as.character(label)))
}

LAB_REFERENCE_RANGES <- tribble(
  ~displayed_test, ~min_normal, ~max_normal,
  "TSH", 0.35, 4.94,
  "Prolactin", 2.0, 25.0,
  "Hemoglobin", 12.0, 18.0,
  "Platelets", 150.0, 450.0,
  "MCV", 80.0, 100.0,
  "RDW", 11.5, 14.5,
  "WBC", 4.5, 11.0,
  "Neutrophils", 1.5, 8.0,
  "Lymphocytes", 1.0, 4.8,
  "Eosinophils", 0.0, 0.8,
  "CRP", 0.0, 0.5,
  "ALT", 7.0, 55.0,
  "ALP", 40.0, 129.0,
  "Bilirubin", 0.1, 1.2,
  "Albumin", 3.5, 5.0,
  "Glucose", 70.0, 100.0,
  "Cholesterol", NA_real_, 200.0,
  "LDL", NA_real_, 130.0,
  "HDL", 40.0, NA_real_,
  "Triglycerides", NA_real_, 150.0,
  "B12", 160.0, 950.0,
  "Creatinine", 0.6, 1.2,
  "Urea", 7.0, 55.0,
  "Sodium", 135.0, 145.0,
  "Potassium", 3.4, 5.2
)
LAB_REFERENCE_RANGES$lab_key <- normalize_lab_reference_label(
  LAB_REFERENCE_RANGES$displayed_test
)

load_lab_reference_ranges <- function(...) {
  LAB_REFERENCE_RANGES
}

format_lab_reference_value <- function(value) {
  format(
    value,
    trim = TRUE,
    scientific = FALSE,
    drop0trailing = TRUE
  )
}

lab_reference_range_text <- function(label, lab_reference_ranges = NULL) {
  if (is.null(lab_reference_ranges) || nrow(lab_reference_ranges) == 0) {
    return(NULL)
  }

  lab_key <- normalize_lab_reference_label(label)
  reference <- lab_reference_ranges %>%
    filter(.data$lab_key == .env$lab_key) %>%
    slice_head(n = 1)
  if (nrow(reference) == 0) {
    return(NULL)
  }

  min_normal <- reference$min_normal[[1]]
  max_normal <- reference$max_normal[[1]]
  has_min <- !is.na(min_normal)
  has_max <- !is.na(max_normal)

  if (has_min && has_max) {
    return(as.character(glue::glue(
      "{format_lab_reference_value(min_normal)}–{format_lab_reference_value(max_normal)}"
    )))
  }
  if (has_max) {
    return(as.character(glue::glue(
      "≤ {format_lab_reference_value(max_normal)}"
    )))
  }
  if (has_min) {
    return(as.character(glue::glue(
      "≥ {format_lab_reference_value(min_normal)}"
    )))
  }

  NULL
}

lab_reference_tooltip <- function(label, lab_reference_ranges = NULL) {
  range_text <- lab_reference_range_text(label, lab_reference_ranges)
  if (is.null(range_text)) {
    return(NULL)
  }

  as.character(glue::glue("Normal reference range: {range_text}"))
}

raw_data_label_span <- function(label, lab_reference_ranges = NULL) {
  range_text <- lab_reference_range_text(label, lab_reference_ranges)

  if (is.null(range_text)) {
    return(tags$span(
      class = "raw-data-label fw-semibold text-muted",
      label
    ))
  }

  tags$span(
    class = "raw-data-label fw-semibold text-muted",
    tags$span(class = "lab-reference-name", label),
    tags$span(
      class = "lab-reference-range",
      paste("Normal:", range_text)
    )
  )
}

# ============================================================================ #
# Build Predictor Specification ------------------------------------------------
# ============================================================================ #
build_predictor_spec <- function(predictor_names) {
  stopifnot(is.character(predictor_names))
  if (length(predictor_names) == 0) {
    return(tibble(
      field_name = character(),
      raw_columns = list(),
      levels = list(),
      type = character(),
      input_kind = character(),
      label = character(),
      display_label = character(),
      section = character(),
      subsection = character()
    ))
  }

  # Distinguish categorical (_@_ format) and numeric
  categorical_raw <- predictor_names[str_detect(predictor_names, "_@_")]

  # Aggregate raw columns and levels for categoricals
  categorical_spec <- tibble(raw_name = categorical_raw) %>%
    tidyr::separate(
      col = raw_name,
      into = c("field_name", "level"),
      sep = "_@_",
      remove = FALSE
    ) %>%
    group_by(field_name) %>%
    summarise(
      raw_columns = list(raw_name),
      levels = list(level),
      .groups = "drop"
    )

  categorical_fields <- categorical_spec$field_name %||% character(0)
  numeric_raw <- predictor_names[!str_detect(predictor_names, "_@_")]
  numeric_raw <- setdiff(numeric_raw, categorical_fields)

  # Base numerics
  numeric_spec <- tibble(
    field_name = numeric_raw,
    raw_columns = map(field_name, ~.x),
    levels = map(field_name, ~ character(0))
  )

  base_spec <- bind_rows(numeric_spec, categorical_spec)

  # Join with the central PREDICTOR_CONFIG tribble
  spec <- base_spec %>%
    left_join(PREDICTOR_CONFIG, by = "field_name") %>%
    # Provide robust fallbacks if a feature exists in the model but is missing from the config
    mutate(
      type = coalesce(
        type,
        if_else(map_lgl(levels, ~ length(.x) > 0), "categorical", "numeric")
      ),
      label = coalesce(label, field_name),
      display_label = coalesce(display_label, label),
      section = coalesce(section, "Other"),
      subsection = coalesce(subsection, "Other"),
      input_kind = coalesce(
        input_kind,
        if_else(type == "categorical", "select", "numeric")
      )
    ) %>%
    apply_display_grouping()

  diagnosis_fields <- startsWith(spec$field_name, "diag_")
  if (any(diagnosis_fields)) {
    spec$display_values[diagnosis_fields] <- purrr::map(
      spec$display_values[diagnosis_fields],
      ~ c("", "Yes", "No")
    )
    spec$display_labels[diagnosis_fields] <- purrr::map(
      spec$display_labels[diagnosis_fields],
      ~ c("Select...", "Yes", "No")
    )
    spec$display_to_model[diagnosis_fields] <- purrr::map(
      spec$display_to_model[diagnosis_fields],
      ~ c("unknown", "other", "FALSE.")
    )
  }

  # Assign proper names internally for mapping lookups in categoricals using pmap (avoids rowwise NULL errors)
  spec <- spec %>%
    mutate(
      display_values = purrr::pmap(
        list(type, levels, display_values),
        function(t, l, dv) {
          if (t == "categorical" && is.null(dv)) c("", unlist(l)) else dv
        }
      ),
      display_labels = purrr::pmap(
        list(type, levels, display_labels),
        function(t, l, dl) {
          if (t == "categorical" && is.null(dl)) {
            c(
              "Select...",
              stringr::str_squish(stringr::str_replace_all(
                unlist(l),
                "\\.",
                " "
              ))
            )
          } else {
            dl
          }
        }
      ),
      display_to_model = purrr::pmap(
        list(type, levels, display_to_model, display_values),
        function(t, l, dtm, dv) {
          if (t == "categorical" && !is.null(dtm)) {
            # Bind labels natively to display keys for UI mapping
            stats::setNames(unlist(dtm), unlist(dv))
          } else if (t == "categorical" && is.null(dtm)) {
            # Fallback mapping
            l_un <- unlist(l)
            fallback_map <- c(
              if ("unknown" %in% l_un) "unknown" else l_un[1],
              l_un
            )
            stats::setNames(fallback_map, unlist(dv))
          } else {
            dtm
          }
        }
      )
    )

  spec %>%
    mutate(
      section = factor(section, levels = unique(c(DISPLAY_SECTION_ORDER, section)))
    ) %>%
    arrange(
      section,
      subsection,
      is.na(raw_data_display_order(field_name)),
      raw_data_display_order(field_name),
      is.na(display_order),
      display_order,
      field_name
    ) %>%
    mutate(section = as.character(section))
}

# ============================================================================ #
# Value Formatting Utilities ---------------------------------------------------
# ============================================================================ #

match_display_group <- function(var_name) {
  matches <- which(startsWith(var_name, SECTION_PREFIX_RULES$prefix))
  if (length(matches) == 0) {
    return(NULL)
  }

  SECTION_PREFIX_RULES[matches[which.max(nchar(SECTION_PREFIX_RULES$prefix[matches]))], ]
}

match_dummy_display_prefix <- function(field) {
  matches <- which(startsWith(field, DUMMY_DISPLAY_PREFIXES$prefix))
  if (length(matches) == 0) {
    return(NULL)
  }

  DUMMY_DISPLAY_PREFIXES[
    matches[which.max(nchar(DUMMY_DISPLAY_PREFIXES$prefix[matches]))],
  ]
}

normalize_legacy_section <- function(section) {
  section <- section %||% "Other"

  case_when(
    section == "Demographics and Mental Health history" ~ "Demographics",
    section == "Admission" ~ "Index admission",
    section == "In hospital data" ~ "Index admission",
    section == "Discharge medications" ~ "Discharge / post-discharge medications",
    TRUE ~ section
  )
}

normalize_display_subsection <- function(field, section, subsection) {
  rule <- match_display_group(field)
  subsection <- if (!is.null(rule)) {
    rule$subsection[[1]]
  } else {
    subsection %||% "Other"
  }

  if (
    identical(section, "Index admission") &&
      subsection %in% c("Admission characteristics", "Diagnoses during index admission")
  ) {
    return(INDEX_ADMISSION_OVERVIEW_SUBSECTION)
  }

  subsection
}

raw_data_display_order <- function(field) {
  case_when(
    startsWith(field, "diag_facility_") ~ 1,
    field == "adms_department" | startsWith(field, "adms_department_") ~ 2,
    field == "adms_ref" | startsWith(field, "adms_ref_") ~ 3,
    field == "adms_release" | startsWith(field, "adms_release_") ~ 4,
    field == "adms_length" ~ 5,
    startsWith(field, "diag_") ~ 100,
    TRUE ~ NA_real_
  )
}

display_formatter_type <- function(field) {
  rule <- match_display_group(field)
  if (is.null(rule)) {
    return(NA_character_)
  }

  rule$formatter_type[[1]]
}

display_missing_label <- function(field) {
  rule <- match_display_group(field)
  if (is.null(rule)) {
    return(NA_character_)
  }

  rule$missing_label[[1]]
}

apply_display_grouping <- function(spec) {
  if (is.null(spec) || nrow(spec) == 0) {
    return(spec)
  }

  spec %>%
    mutate(
      section = purrr::map2_chr(
        field_name,
        section,
        function(field, current_section) {
          rule <- match_display_group(field)
          if (!is.null(rule)) {
            return(rule$section[[1]])
          }

          normalize_legacy_section(current_section)
        }
      ),
      subsection = purrr::pmap_chr(
        list(field_name, section, subsection),
        function(field, current_section, current_subsection) {
          normalize_display_subsection(field, current_section, current_subsection)
        }
      ),
      display_label = purrr::map2_chr(
        field_name,
        display_label,
        function(field, current_label) {
          clean_variable_label(field, current_label)
        }
      )
    )
}

clean_variable_label <- function(field, fallback_label = NULL) {
  rule <- match_display_group(field)
  if (is.null(rule)) {
    return(fallback_label %||% field)
  }

  prefix <- rule$prefix[[1]]
  stem <- stringr::str_remove(field, paste0("^", prefix))
  stem_label <- clean_display_stem(stem)

  switch(
    rule$formatter_type[[1]],
    prior_diagnosis_time = display_label_for_binary_presence(field),
    prior_medication_time = display_label_for_binary_presence(field),
    diagnosis_presence = dummy_field_to_display_label(field, fallback_label),
    dummy_category = dummy_field_to_display_label(field, fallback_label),
    demographic = readable_demographic_label(field, fallback_label, stem_label),
    count = count_variable_label(prefix, stem, stem_label),
    numeric = stem_label,
    fallback_label %||% stem_label
  )
}

clean_display_stem <- function(stem) {
  stem <- stringr::str_remove(stem, "^[a-z]+_[0-9]+_")
  stem <- stringr::str_replace_all(stem, "_", " ")
  stem <- stringr::str_squish(stem)

  if (identical(stem, "")) {
    return(stem)
  }

  words <- unlist(strsplit(stem, " ", fixed = TRUE))
  paste(vapply(words, clean_display_word, character(1)), collapse = " ")
}

clean_display_word <- function(word) {
  lower_word <- tolower(word)
  acronyms <- c(
    "alt", "ast", "bun", "cbc", "crp", "egfr", "er", "fga", "ggt", "hdl",
    "hba1c", "lai", "ldl", "mch", "mchc", "mcv", "pt", "ptt", "rdw", "rbc",
    "ses", "sga", "tsh", "wbc"
  )

  if (lower_word %in% acronyms) {
    return(toupper(lower_word))
  }

  stringr::str_to_sentence(lower_word)
}

diagnosis_concept_label <- function(stem) {
  labels <- c(
    adhd = "ADHD",
    mood = "mood disorder",
    organic_cognitive = "organic cognitive disorder",
    psychosis_non_organic = "non-organic psychosis",
    psychosis_organic = "organic psychosis",
    substance_use = "substance use disorder"
  )

  label <- unname(labels[stem])
  if (!is.na(label)) {
    return(label)
  }

  tolower(clean_display_stem(stem))
}

capitalize_first <- function(value) {
  if (is.na(value) || !nzchar(value)) {
    return(value)
  }

  paste0(toupper(substr(value, 1, 1)), substr(value, 2, nchar(value)))
}

strip_dummy_truth_suffix <- function(stem) {
  stringr::str_remove(stem, "_(true|yes|present|1)$")
}

dummy_field_to_display_label <- function(field, existing_label = NULL) {
  dummy_prefix <- match_dummy_display_prefix(field)
  if (!is.null(dummy_prefix)) {
    stem <- stringr::str_remove(field, paste0("^", dummy_prefix$prefix[[1]]))
    category <- clean_display_stem(strip_dummy_truth_suffix(stem))
    return(glue("{dummy_prefix$label[[1]]} - {category}"))
  }

  if (startsWith(field, "diag_")) {
    stem <- stringr::str_remove(field, "^diag_")
    return(capitalize_first(diagnosis_concept_label(strip_dummy_truth_suffix(stem))))
  }

  existing_label %||% field
}

is_dummy_display_field <- function(field) {
  !is.null(match_dummy_display_prefix(field))
}

readable_demographic_label <- function(field, fallback_label = NULL, stem_label = NULL) {
  if (is_dummy_display_field(field)) {
    return(dummy_field_to_display_label(field, fallback_label))
  }

  if (!is.null(fallback_label) && !identical(fallback_label, field)) {
    return(fallback_label)
  }

  stem_label %||% clean_display_stem(stringr::str_remove(field, "^dmg_"))
}

medication_class_label <- function(stem) {
  labels <- c(
    antidepressants = "antidepressant",
    antipsychotics = "antipsychotic",
    anxiolytics = "anxiolytic",
    cardiovascular = "cardiovascular medication",
    hypnotics_and_sedatives = "hypnotic or sedative"
  )

  label <- unname(labels[stem])
  if (!is.na(label)) {
    return(label)
  }

  tolower(clean_display_stem(stem))
}

display_label_for_binary_presence <- function(field, row_meta = NULL) {
  if (startsWith(field, "past_diag_time_")) {
    stem <- stringr::str_remove(field, "^past_diag_time_")
    return(capitalize_first(diagnosis_concept_label(stem)))
  }

  if (startsWith(field, "med_out_time_")) {
    stem <- stringr::str_remove(field, "^med_out_time_")
    return(capitalize_first(medication_class_label(stem)))
  }

  if (!is.null(row_meta) && "display_label" %in% names(row_meta)) {
    return(row_meta$display_label[[1]])
  }

  field
}

raw_data_display_label <- function(field, row_meta = NULL) {
  existing_label <- if (!is.null(row_meta) && "display_label" %in% names(row_meta)) {
    row_meta$display_label[[1]]
  } else {
    NULL
  }

  if (is_dummy_display_field(field) || startsWith(field, "diag_")) {
    return(dummy_field_to_display_label(field, existing_label))
  }

  if (startsWith(field, "past_diag_time_") || startsWith(field, "med_out_time_")) {
    return(display_label_for_binary_presence(field, row_meta))
  }

  existing_label %||% field
}

count_variable_label <- function(prefix, stem, stem_label) {
  if (identical(prefix, "visit_type_")) {
    visit_labels <- c(
      mental_health = "Mental health visits",
      nursing = "Nursing visits",
      outpatient_clinics = "Outpatient clinic visits",
      para = "Paramedical visits",
      primary_medicine = "Primary medicine visits",
      specialized_medicine = "Specialized medicine visits"
    )

    label <- unname(visit_labels[stem])
    return(if (!is.na(label)) label else paste(stem_label, "visits"))
  }

  if (identical(prefix, "med_in_hosp_")) {
    return(glue("{clean_display_stem(stem)} during admission"))
  }

  if (identical(prefix, "img_in_")) {
    return(glue("{stem_label} imaging"))
  }

  stem_label
}

is_missing_display_value <- function(value) {
  if (is.null(value) || length(value) == 0 || all(is.na(value))) {
    return(TRUE)
  }

  value_chr <- as.character(round1(value[[1]]))
  is.na(value_chr) ||
    value_chr == "" ||
    identical(tolower(value_chr), "unknown")
}

extract_dummy_level <- function(raw_column, field) {
  prefix_len <- nchar(paste0(field, "_@_"))
  substr(raw_column, prefix_len + 1, nchar(raw_column))
}

field_spec_row <- function(field, spec) {
  if (is.null(spec) || !("field_name" %in% names(spec))) {
    return(NULL)
  }

  out <- spec %>% filter(field_name == field)
  if (nrow(out) == 0) NULL else out[1, ]
}

extract_field_value <- function(row, field, spec = NULL) {
  if (field %in% names(row)) {
    return(row[[field]][[1]])
  }

  spec_row <- field_spec_row(field, spec)
  raw_columns <- if (!is.null(spec_row) && "raw_columns" %in% names(spec_row)) {
    unlist(spec_row$raw_columns)
  } else {
    character(0)
  }

  if (length(raw_columns) == 0) {
    raw_columns <- names(row)[startsWith(names(row), paste0(field, "_@_"))]
  }

  raw_columns <- raw_columns[raw_columns %in% names(row)]
  if (length(raw_columns) == 0) {
    return(NA)
  }

  raw_values <- unlist(row[raw_columns], use.names = FALSE)
  raw_numeric <- suppressWarnings(as.numeric(raw_values))
  raw_logical <- suppressWarnings(as.logical(raw_values))
  is_active <- (!is.na(raw_numeric) & raw_numeric == 1) |
    (!is.na(raw_logical) & raw_logical)

  active_columns <- raw_columns[is_active]
  if (length(active_columns) == 0) {
    return(NA)
  }

  extract_dummy_level(active_columns[[1]], field)
}

format_value <- function(value, field = NULL, spec = NULL) {
  formatter_type <- if (is.null(field)) NA_character_ else display_formatter_type(field)

  if (identical(formatter_type, "diagnosis_presence")) {
    return(format_diagnosis_presence(value))
  }

  if (is_missing_display_value(value)) {
    missing_label <- if (is.null(field)) NA_character_ else display_missing_label(field)
    if (!is.na(missing_label) && nzchar(missing_label)) {
      return(missing_label)
    }

    return(NA_character_)
  }

  value_chr <- as.character(round1(value[[1]]))
  if (identical(formatter_type, "prior_diagnosis_time")) {
    return(glue("{value_chr} before index admission"))
  }
  if (identical(formatter_type, "prior_medication_time")) {
    return(glue("{value_chr} before index admission"))
  }

  if (is.null(field)) {
    return(value_chr)
  }

  spec_row <- field_spec_row(field, spec)
  if (is.null(spec_row) || !identical(spec_row$type[[1]], "categorical")) {
    return(value_chr)
  }

  display_values <- unlist(spec_row$display_values)
  display_labels <- unlist(spec_row$display_labels)
  display_to_model <- unlist(spec_row$display_to_model)

  if (length(display_to_model) > 0) {
    model_index <- match(value_chr, unname(display_to_model))
    if (!is.na(model_index) && length(display_values) >= model_index) {
      return(display_values[[model_index]])
    }
  }

  if (length(display_values) > 0 && value_chr %in% display_values) {
    label_index <- match(value_chr, display_values)
    if (length(display_labels) >= label_index) {
      return(display_labels[[label_index]])
    }
  }

  stringr::str_squish(stringr::str_replace_all(value_chr, "\\.", " "))
}

format_diagnosis_presence <- function(value) {
  if (is.null(value) || length(value) == 0 || all(is.na(value))) {
    return("No")
  }

  value_chr <- tolower(stringr::str_squish(as.character(value[[1]])))
  value_chr <- stringr::str_remove_all(value_chr, "\\.")

  case_when(
    value_chr %in% c("", "false", "unknown", "0", "no", "absent") ~ "No",
    value_chr %in% c("true", "other", "1", "yes", "present") ~ "Yes",
    TRUE ~ "Yes"
  )
}

is_positive_dummy_value <- function(value) {
  if (is_missing_display_value(value)) {
    return(FALSE)
  }

  value_num <- suppressWarnings(as.numeric(value[[1]]))
  if (!is.na(value_num)) {
    return(value_num > 0)
  }

  value_chr <- tolower(stringr::str_squish(as.character(value[[1]])))
  value_chr <- stringr::str_remove_all(value_chr, "\\.")
  value_chr %in% c("true", "yes", "present", "other")
}

dummy_field_category_stem <- function(field) {
  dummy_prefix <- match_dummy_display_prefix(field)
  if (!is.null(dummy_prefix)) {
    return(stringr::str_remove(field, paste0("^", dummy_prefix$prefix[[1]])))
  }

  if (startsWith(field, "diag_")) {
    return(stringr::str_remove(field, "^diag_"))
  }

  field
}

is_omitted_dummy_category <- function(field) {
  if (!is_dummy_display_field(field) && !startsWith(field, "diag_")) {
    return(FALSE)
  }

  category <- tolower(dummy_field_category_stem(field))
  stringr::str_detect(category, "(^|_)(unknown|missing|false|no|absent|none|na)$")
}

is_positive_only_field <- function(field, subsection = NULL) {
  startsWith(field, "past_diag_time_") ||
    startsWith(field, "med_out_time_") ||
    startsWith(field, "diag_") ||
    startsWith(field, "img_in_") ||
    startsWith(field, "med_in_hosp_") ||
    startsWith(field, "med_post_hosp_") ||
    is_dummy_display_field(field)
}

is_hidden_raw_data_field <- function(field, display_label = NULL) {
  normalized_label <- tolower(stringr::str_squish(display_label %||% ""))
  field %in% c("adms_time", "adms_hour", "admission_hour") ||
    normalized_label %in% c("admit hour", "admission hour", "time of admission (hour)")
}

is_positive_display_value <- function(value, field, predictor_spec = NULL) {
  if (is_missing_display_value(value)) {
    return(FALSE)
  }

  value_chr <- tolower(stringr::str_squish(as.character(value[[1]])))
  value_chr <- stringr::str_remove_all(value_chr, "\\.")

  if (startsWith(field, "past_diag_time_") || startsWith(field, "med_out_time_")) {
    return(!value_chr %in% c("", "no", "false", "absent", "unknown", "none"))
  }

  if (
    startsWith(field, "diag_") ||
    startsWith(field, "img_in_") ||
      startsWith(field, "med_in_hosp_") ||
      startsWith(field, "med_post_hosp_") ||
      is_dummy_display_field(field)
  ) {
    return(is_positive_dummy_value(value))
  }

  TRUE
}

should_show_raw_data_row <- function(patient_row, row_meta, predictor_spec) {
  field <- row_meta$field_name[[1]]
  label <- row_meta$display_label[[1]]
  subsection <- row_meta$subsection[[1]]

  if (is_hidden_raw_data_field(field, label) || is_omitted_dummy_category(field)) {
    return(FALSE)
  }

  if (!is_positive_only_field(field, subsection)) {
    return(TRUE)
  }

  value <- extract_field_value(patient_row, field, predictor_spec)
  is_positive_display_value(value, field, predictor_spec)
}

should_omit_value_for_field <- function(field, subsection = NULL) {
  is_positive_only_field(field, subsection)
}

format_raw_data_value <- function(value, field, predictor_spec = NULL) {
  if (startsWith(field, "past_diag_time_") || startsWith(field, "med_out_time_")) {
    return("Yes")
  }

  spec_row <- field_spec_row(field, predictor_spec)
  if (
    !is.null(spec_row) &&
      "input_kind" %in% names(spec_row) &&
      identical(spec_row$input_kind[[1]], "binary_toggle")
  ) {
    return(if (is_positive_display_value(value, field, predictor_spec)) "Yes" else "No")
  }

  format_value(value, field, predictor_spec)
}

pick_first_non_missing <- function(row, fields, spec = NULL) {
  for (field in fields) {
    value <- extract_field_value(row, field, spec)
    if (!is_missing_display_value(value)) {
      return(value)
    }
  }

  NA
}

get_patient_sex_label <- function(patient_row, predictor_spec = NULL) {
  female_positive <- is_positive_dummy_value(
    extract_field_value(patient_row, "dmg_sex_female", predictor_spec)
  )
  male_positive <- is_positive_dummy_value(
    extract_field_value(patient_row, "dmg_sex_male", predictor_spec)
  )

  if (female_positive && male_positive) {
    return(NA_character_)
  }
  if (female_positive) {
    return("female")
  }
  if (male_positive) {
    return("male")
  }

  sex <- extract_field_value(patient_row, "dmg_sex", predictor_spec)
  if (is_missing_display_value(sex)) {
    return(NA_character_)
  }

  sex_label <- tolower(format_value(sex, "dmg_sex", predictor_spec))
  if (sex_label %in% c("female", "male")) sex_label else NA_character_
}

# ============================================================================ #
# Narrative Generator ----------------------------------------------------------
# ============================================================================ #
generate_narrative_summary <- function(patient_row, predictor_spec = NULL) {
  age <- pick_first_non_missing(patient_row, c("adms_age"), predictor_spec)
  sex <- get_patient_sex_label(patient_row, predictor_spec)
  birthplace <- pick_first_non_missing(
    patient_row,
    c("dmg_birth_place"),
    predictor_spec
  )
  sector <- pick_first_non_missing(patient_row, c("dmg_sector"), predictor_spec)
  ses <- pick_first_non_missing(patient_row, c("dmg_ses"), predictor_spec)
  periphery <- pick_first_non_missing(
    patient_row,
    c("dmg_periphery"),
    predictor_spec
  )

  mh_er <- pick_first_non_missing(patient_row, c("er_mh_n"), predictor_spec)
  mh_er_fac <- pick_first_non_missing(
    patient_row,
    c("er_mh_diff_fac"),
    predictor_spec
  )

  dept <- pick_first_non_missing(
    patient_row,
    c("adms_department"),
    predictor_spec
  )
  ref <- pick_first_non_missing(patient_row, c("adms_ref"), predictor_spec)
  admit_time <- pick_first_non_missing(
    patient_row,
    c("adms_time"),
    predictor_spec
  )
  los <- pick_first_non_missing(patient_row, c("adms_length"), predictor_spec)
  release <- pick_first_non_missing(
    patient_row,
    c("adms_release"),
    predictor_spec
  )

  total_ap <- pick_first_non_missing(
    patient_row,
    c("med_post_hosp_n_antipsychotics"),
    predictor_spec
  )
  fga <- pick_first_non_missing(
    patient_row,
    c("med_post_hosp_fga"),
    predictor_spec
  )
  sga <- pick_first_non_missing(
    patient_row,
    c("med_post_hosp_sga"),
    predictor_spec
  )
  inj <- pick_first_non_missing(
    patient_row,
    c("med_post_hosp_n_inj"),
    predictor_spec
  )
  no_meds <- pick_first_non_missing(
    patient_row,
    c("med_post_hosp_none"),
    predictor_spec
  )

  fmt <- function(value, field = NULL) {
    format_value(value, field, predictor_spec)
  }

  fmt_time <- function(x) {
    if (is_missing_display_value(x)) {
      return(NA_character_)
    }

    x_num <- suppressWarnings(as.numeric(x))
    if (is.na(x_num)) {
      return(as.character(x))
    }

    hours <- floor(x_num)
    minutes <- round((x_num - hours) * 60)
    if (minutes == 60) {
      hours <- hours + 1
      minutes <- 0
    }

    sprintf("%02d:%02d", hours %% 24, minutes)
  }

  plural_n <- function(n, singular, plural = NULL) {
    if (is_missing_display_value(n)) {
      return(NA_character_)
    }

    n_num <- suppressWarnings(as.numeric(n))
    if (is.na(n_num)) {
      return(NA_character_)
    }

    label <- if (abs(n_num - 1) < 1e-9) {
      singular
    } else {
      plural %||% paste0(singular, "s")
    }

    glue("{fmt(n_num)} {label}")
  }

  is_positive_count <- function(value) {
    value_num <- suppressWarnings(as.numeric(value))
    !is.na(value_num) && value_num > 0
  }

  join_with_and <- function(parts) {
    parts <- parts[!is.na(parts) & parts != ""]
    if (length(parts) <= 1) {
      return(parts)
    }
    if (length(parts) == 2) {
      return(paste(parts, collapse = " and "))
    }

    paste0(
      paste(parts[-length(parts)], collapse = ", "),
      ", and ",
      parts[[length(parts)]]
    )
  }

  subject_pronoun <- function(sex_value) {
    sex_clean <- tolower(sex_value)

    case_when(
      sex_clean == "male" ~ "he",
      sex_clean == "female" ~ "she",
      TRUE ~ "they"
    )
  }

  intro_parts <- c()
  if (!is.na(age)) {
    intro_parts <- c(intro_parts, glue("A {fmt(age)}-year-old"))
  } else {
    intro_parts <- c(intro_parts, "A")
  }
  if (!is.na(sex)) {
    intro_parts <- c(intro_parts, sex)
  }
  intro_parts <- c(intro_parts, "patient")

  background_parts <- c()
  if (!is.na(birthplace)) {
    background_parts <- c(
      background_parts,
      glue("born in {fmt(birthplace, 'dmg_birth_place')}")
    )
  }
  if (!is.na(sector)) {
    background_parts <- c(
      background_parts,
      glue("of the {fmt(sector, 'dmg_sector')} sector")
    )
  }
  if (!is.na(ses)) {
    background_parts <- c(
      background_parts,
      glue("from {fmt(ses, 'dmg_ses')} SES")
    )
  }
  if (!is.na(periphery)) {
    background_parts <- c(
      background_parts,
      glue("with a {fmt(periphery, 'dmg_periphery')} periphery score")
    )
  }

  p1 <- paste0(
    paste(intro_parts, collapse = " "),
    if (length(background_parts) > 0) {
      paste0(", ", paste(background_parts, collapse = ", "), ".")
    } else {
      "."
    }
  )

  pronoun <- subject_pronoun(sex)
  history_bits <- c()
  if (!is.na(mh_er)) {
    history_bits <- c(
      history_bits,
      plural_n(mh_er, "psychotic-related ER visit")
    )
  }
  if (!is.na(mh_er_fac)) {
    history_bits <- c(
      history_bits,
      glue("in {plural_n(mh_er_fac, 'distinct ER')}")
    )
  }
  p2 <- if (length(history_bits) > 0) {
    glue(
      "Prior to this admission, {pronoun} had {paste(history_bits, collapse = ' ')}."
    )
  } else {
    NULL
  }

  dept_fmt <- fmt(dept, "adms_department")
  ref_fmt <- fmt(ref, "adms_ref")
  release_fmt <- fmt(release, "adms_release")
  time_fmt <- fmt_time(admit_time)

  p3_intro <- if (!is.na(dept_fmt)) {
    glue("Index Admission details: the patient was admitted to the {dept_fmt}.")
  } else {
    "Index Admission details:"
  }

  if (!is.na(ref_fmt)) {
    ref_article <- ifelse(
      stringr::str_detect(tolower(ref_fmt), "^(the |an |a )"),
      ref_fmt,
      paste("the", ref_fmt)
    )
    p3_ref <- glue("For this index admission, the patient was referred from {ref_article}")
  } else {
    p3_ref <- "For this index admission, the patient was referred"
  }
  if (!is.na(time_fmt)) {
    p3_ref <- glue("{p3_ref} on {time_fmt}")
  }

  p3_details <- c()
  if (!is.na(los)) {
    p3_details <- c(p3_details, glue("the length of stay was {fmt(los)} days"))
  }
  if (!is.na(release_fmt)) {
    p3_details <- c(
      p3_details,
      glue("after which the patient was {release_fmt}")
    )
  }
  p3 <- paste(
    p3_intro,
    paste0(paste(c(p3_ref, p3_details), collapse = ", "), ".")
  )

  p4 <- NULL
  if (isTRUE(as.logical(suppressWarnings(as.numeric(no_meds))))) {
    p4 <- "Post-discharge, no psychiatric medications were recorded."
  } else {
    regimen_bits <- c()
    if (is_positive_count(fga)) {
      regimen_bits <- c(
        regimen_bits,
        glue(
          "{plural_n(fga, 'FGA medication type')}"
        )
      )
    }
    if (is_positive_count(sga)) {
      regimen_bits <- c(
        regimen_bits,
        glue(
          "{plural_n(sga, 'SGA medication type')}"
        )
      )
    }
    if (is_positive_count(inj)) {
      regimen_bits <- c(
        regimen_bits,
        glue(
          "{plural_n(inj, 'long-acting injectable medication type')}"
        )
      )
    }

    if (is_positive_count(total_ap)) {
      p4 <- glue(
        "Post-discharge, the patient was prescribed {plural_n(total_ap, 'distinct antipsychotic medication')}"
      )
      if (length(regimen_bits) > 0) {
        p4 <- paste0(p4, "; of these, ", join_with_and(regimen_bits))
      }
      p4 <- paste0(p4, ".")
    } else if (length(regimen_bits) > 0) {
      p4 <- glue(
        "Post-discharge, the recorded antipsychotic regimen included {paste(regimen_bits, collapse = ', ')}."
      )
    } else if (!is.na(total_ap)) {
      p4 <- "Post-discharge, no antipsychotic medications were recorded."
    }
  }

  paragraphs <- c(p1, p2, p3, p4)
  paragraphs <- paragraphs[!is.na(paragraphs) & paragraphs != ""]

  tagList(purrr::map(paragraphs, ~ p(class = "lead mb-2", .x)))
}


# ============================================================================ #
# Expandable Raw Data Display --------------------------------------------------
# ============================================================================ #
raw_data_row_ui <- function(patient_row, row_meta, predictor_spec, lab_reference_ranges = NULL) {
  field <- row_meta$field_name[[1]]
  subsection <- row_meta$subsection[[1]]
  label <- raw_data_display_label(field, row_meta)

  if (should_omit_value_for_field(field, subsection)) {
    return(
      tags$div(
        class = "raw-data-row raw-data-positive-row border-bottom py-2",
        raw_data_label_span(label, lab_reference_ranges)
      )
    )
  }

  val <- extract_field_value(patient_row, field, predictor_spec)
  val_display <- format_raw_data_value(val, field, predictor_spec)
  if (is.na(val_display)) {
    val_display <- "Missing"
  }

  value_class <- if (identical(val_display, "Missing")) {
    "raw-data-value raw-data-missing"
  } else {
    "raw-data-value"
  }

  tags$div(
    class = "raw-data-row d-flex justify-content-between border-bottom py-2",
    raw_data_label_span(label, lab_reference_ranges),
    tags$span(class = value_class, val_display)
  )
}

raw_data_subsection_panel <- function(
    subsection,
    subsection_rows,
    patient_row,
    predictor_spec,
    lab_reference_ranges = NULL
) {
  items <- purrr::map(seq_len(nrow(subsection_rows)), function(i) {
    raw_data_row_ui(
      patient_row,
      subsection_rows[i, ],
      predictor_spec,
      lab_reference_ranges
    )
  })

  tags$details(
    class = "raw-data-collapse-panel raw-data-subsection-panel",
    tags$summary(class = "raw-data-collapse-summary", shiny::icon("list-ul"), " ", subsection),
    tags$div(class = "raw-data-collapse-body", tagList(items))
  )
}

raw_data_subsection_collapse <- function(
    section_rows,
    patient_row,
    predictor_spec,
    lab_reference_ranges = NULL
) {
  subsections <- unique(section_rows$subsection)

  tags$div(
    class = "raw-data-subsection-collapse",
    purrr::map(subsections, function(subsec) {
      sub_rows <- section_rows %>% filter(subsection == subsec)
      raw_data_subsection_panel(
        subsec,
        sub_rows,
        patient_row,
        predictor_spec,
        lab_reference_ranges
      )
    })
  )
}

generate_raw_data_display <- function(
    patient_row,
    predictor_spec,
    lab_reference_ranges = load_lab_reference_ranges()
) {
  if (is.null(predictor_spec) || nrow(predictor_spec) == 0) {
    return(
      card(
        class = "app-card",
        card_body(
          p(
            class = "text-muted mb-0",
            "No additional clinical predictor fields are available for this case."
          )
        )
      )
    )
  }

  configured_other_fields <- PREDICTOR_CONFIG %>%
    filter(normalize_legacy_section(section) == "Other") %>%
    pull(field_name)
  display_spec <- predictor_spec %>%
    filter(section != "Other" | field_name %in% configured_other_fields)
  keep_rows <- purrr::map_lgl(seq_len(nrow(display_spec)), function(i) {
    should_show_raw_data_row(patient_row, display_spec[i, ], predictor_spec)
  })
  display_spec <- display_spec[keep_rows, , drop = FALSE]

  if (nrow(display_spec) == 0) {
    return(
      card(
        class = "app-card",
        card_body(
          p(
            class = "text-muted mb-0",
            "No additional clinical predictor fields are available for this case."
          )
        )
      )
    )
  }

  sections <- unique(display_spec$section)

  tags$div(
    id = "raw_data_sections",
    class = "raw-data-main-collapse",
    purrr::map(sections, function(sec) {
      sec_rows <- display_spec %>% filter(section == sec)

      tags$details(
        class = "raw-data-collapse-panel raw-data-section-panel",
        tags$summary(class = "raw-data-collapse-summary", shiny::icon("folder-open"), " ", sec),
        tags$div(
          class = "raw-data-collapse-body",
          raw_data_subsection_collapse(
            sec_rows,
            patient_row,
            predictor_spec,
            lab_reference_ranges
          )
        )
      )
    })
  )
}
