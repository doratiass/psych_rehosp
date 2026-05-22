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
  "adms_age"                                                     , "numeric"     , "numeric"       , "Age at admission (Years)"              , "Age"                    , "Admission"                              , "Admission characteristics" , "Patient's age at the time of the index admission in years."                                       ,    0 ,  120 , 1     , 18             ,             65 , "24"                 , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,
  "adms_length"                                                  , "numeric"     , "integer"       , "Length of stay (Days)"                 , "LOS"                    , "Admission"                              , "Admission characteristics" , "Total duration of the index hospital admission in days."                                          ,    0 , NA   , 1     ,  0             ,            800 , "14"                 , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    , NA_real_       ,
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
  "med_post_hosp_fga"                                            , "numeric"     , "integer"       , "1st-generation antipsychotics (n)"     , "FGA"                    , "Discharge medications"                  , "Post-discharge medication" , "Number of first-generation (typical) antipsychotics prescribed at or after discharge."            ,    0 , NA   , 1     ,  0             ,              3 , "0"                  , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    ,              3 ,
  "med_post_hosp_sga"                                            , "numeric"     , "integer"       , "2nd-generation antipsychotics (n)"     , "SGA"                    , "Discharge medications"                  , "Post-discharge medication" , "Number of second-generation (atypical) antipsychotics prescribed at or after discharge."          ,    0 , NA   , 1     ,  0             ,              3 , "1"                  , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    ,              4 ,
  "med_post_hosp_none"                                           , "numeric"     , "binary_toggle" , "No post-discharge psychiatric meds"    , "No Post-d/c Meds"       , "Discharge medications"                  , "Post-discharge medication" , "Indicates if the patient did not purchase or receive any psychiatric medications post-discharge." , NA   , NA   , NA    , NA             , NA             , "1"                  , "1"            , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    ,              1 ,
  "med_post_hosp_n_inj"                                          , "numeric"     , "integer"       , "Long-acting injectables (n)"           , "LAI"                    , "Discharge medications"                  , "Post-discharge medication" , "Number of long-acting injectable (LAI) psychiatric medications prescribed."                       ,    0 , NA   , 1     ,  0             ,             25 , "0"                  , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    ,              7 ,
  "med_post_hosp_n_antipsychotics"                               , "numeric"     , "integer"       , "Total antipsychotics prescribed (n)"   , "Total Antipsychotics"   , "Discharge medications"                  , "Post-discharge medication" , "Total number of distinct antipsychotic medications prescribed post-discharge."                    ,    0 , NA   , 1     ,  0             ,              5 , "1"                  , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    ,              2 ,
  "med_post_hosp_diazepines_oxazepines_thiazepines_and_oxepines" , "numeric"     , "integer"       , "Benzodiazepines / Z-drugs (n)"         , "BZDs/Z-drugs"           , "Discharge medications"                  , "Post-discharge medication" , "Number of prescribed diazepines, oxazepines, thiazepines, and oxepines."                          ,    0 , NA   , 1     ,  0             ,             50 , "0"                  , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    ,              5 ,
  "med_post_hosp_thioxanthene_derivatives"                       , "numeric"     , "integer"       , "Thioxanthene derivatives (n)"          , "Thioxanthenes"          , "Discharge medications"                  , "Post-discharge medication" , "Number of thioxanthene derivative medications prescribed."                                        ,    0 , NA   , 1     ,  0             ,             15 , "0"                  , NA_character_  , NULL                                                                                               , NULL                                                                                                        , NULL                                                                    ,              6
)

SECTION_PREFIX_RULES <- tribble(
  ~prefix              , ~section                                        , ~subsection                                      , ~formatter_type             , ~missing_label,
  "past_diag_time_"    , "Past medical history (pre-index admission)"    , "Prior diagnoses"                               , "prior_diagnosis_time"      , "No prior diagnosis recorded",
  "visit_type_"        , "Past medical history (pre-index admission)"    , "Prior healthcare utilization"                   , "count"                     , NA_character_,
  "labs_val_"          , "Past medical history (pre-index admission)"    , "Prior laboratory results"                       , "numeric"                   , NA_character_,
  "med_out_time_"      , "Past medical history (pre-index admission)"    , "Prior outpatient medication exposure"           , "prior_medication_time"     , "No prior purchase recorded",
  "diag_"              , "Index admission"                              , "Diagnoses during index admission"               , "diagnosis_presence"        , "No",
  "labs_hosp_val_"     , "Index admission"                              , "Laboratory results during index admission"      , "numeric"                   , NA_character_,
  "med_in_hosp_"       , "Index admission"                              , "Medications during index admission"             , "count"                     , NA_character_,
  "img_in_"            , "Index admission"                              , "Imaging during index admission"                 , "count"                     , NA_character_
)

DISPLAY_SECTION_ORDER <- c(
  "Demographics",
  "Past medical history (pre-index admission)",
  "Index admission",
  "Discharge / post-discharge medications",
  "Other"
)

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
      subsection = purrr::map2_chr(
        field_name,
        subsection,
        function(field, current_subsection) {
          rule <- match_display_group(field)
          if (!is.null(rule)) {
            return(rule$subsection[[1]])
          }

          current_subsection %||% "Other"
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
    prior_diagnosis_time = glue("Time since prior {diagnosis_concept_label(stem)} diagnosis"),
    prior_medication_time = glue("Time since last outpatient {medication_class_label(stem)} purchase"),
    diagnosis_presence = glue("{stringr::str_to_sentence(diagnosis_concept_label(stem))} diagnosis during admission"),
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
    "alt", "ast", "bun", "cbc", "crp", "egfr", "ggt", "hdl", "hba1c",
    "ldl", "mch", "mchc", "mcv", "pt", "ptt", "rdw", "rbc", "tsh", "wbc"
  )

  if (lower_word %in% acronyms) {
    return(toupper(lower_word))
  }

  stringr::str_to_sentence(lower_word)
}

diagnosis_concept_label <- function(stem) {
  labels <- c(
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

pick_first_non_missing <- function(row, fields, spec = NULL) {
  for (field in fields) {
    value <- extract_field_value(row, field, spec)
    if (!is_missing_display_value(value)) {
      return(value)
    }
  }

  NA
}

# ============================================================================ #
# Narrative Generator ----------------------------------------------------------
# ============================================================================ #
generate_narrative_summary <- function(patient_row, predictor_spec = NULL) {
  age <- pick_first_non_missing(patient_row, c("adms_age"), predictor_spec)
  sex <- pick_first_non_missing(patient_row, c("dmg_sex"), predictor_spec)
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
    sex_clean <- tolower(fmt(sex_value, "dmg_sex"))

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
    intro_parts <- c(intro_parts, fmt(sex, "dmg_sex"))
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
      plural_n(mh_er, "mental health-related ER visit")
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
    glue("The index admission was to the {dept_fmt}.")
  } else {
    "The index admission."
  }

  if (!is.na(ref_fmt)) {
    ref_article <- ifelse(
      stringr::str_detect(tolower(ref_fmt), "^(the |an |a )"),
      ref_fmt,
      paste("the", ref_fmt)
    )
    p3_ref <- glue("The patient was referred from {ref_article}")
  } else {
    p3_ref <- "The patient was referred"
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
    p4 <- "At discharge, no psychiatric medications were recorded."
  } else {
    regimen_bits <- c()
    if (!is.na(fga)) {
      fga_count <- suppressWarnings(as.numeric(fga))
      regimen_bits <- c(
        regimen_bits,
        glue(
          "{fmt(fga)} {ifelse(!is.na(fga_count) && fga_count == 1, 'was', 'were')} FGA"
        )
      )
    }
    if (!is.na(sga)) {
      sga_count <- suppressWarnings(as.numeric(sga))
      regimen_bits <- c(
        regimen_bits,
        glue(
          "{fmt(sga)} {ifelse(!is.na(sga_count) && sga_count == 1, 'was', 'were')} SGA"
        )
      )
    }
    if (!is.na(inj)) {
      inj_count <- suppressWarnings(as.numeric(inj))
      regimen_bits <- c(
        regimen_bits,
        glue(
          "{fmt(inj)} {ifelse(!is.na(inj_count) && inj_count == 1, 'was a long-acting injectable', 'were long-acting injectables')}"
        )
      )
    }

    if (!is.na(total_ap)) {
      p4 <- glue(
        "At discharge, the patient was prescribed {fmt(total_ap)} antipsychotic medication(s)"
      )
      if (length(regimen_bits) > 0) {
        p4 <- paste0(p4, "; of these, ", join_with_and(regimen_bits))
      }
      p4 <- paste0(p4, ".")
    } else if (length(regimen_bits) > 0) {
      p4 <- glue(
        "At discharge, the recorded antipsychotic regimen included {paste(regimen_bits, collapse = ', ')}."
      )
    }
  }

  paragraphs <- c(p1, p2, p3, p4)
  paragraphs <- paragraphs[!is.na(paragraphs) & paragraphs != ""]

  tagList(purrr::map(paragraphs, ~ p(class = "lead mb-2", .x)))
}


# ============================================================================ #
# Expandable Raw Data Display --------------------------------------------------
# ============================================================================ #
raw_data_row_ui <- function(patient_row, row_meta, predictor_spec) {
  field <- row_meta$field_name
  label <- row_meta$display_label

  val <- extract_field_value(patient_row, field, predictor_spec)
  val_display <- format_value(val, field, predictor_spec)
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
    tags$span(
      class = "raw-data-label fw-semibold text-muted",
      label
    ),
    tags$span(class = value_class, val_display)
  )
}

raw_data_subsection_panel <- function(subsection, subsection_rows, patient_row, predictor_spec) {
  items <- purrr::map(seq_len(nrow(subsection_rows)), function(i) {
    raw_data_row_ui(patient_row, subsection_rows[i, ], predictor_spec)
  })

  tags$details(
    class = "raw-data-collapse-panel",
    open = "open",
    tags$summary(class = "raw-data-collapse-summary", shiny::icon("list-ul"), " ", subsection),
    tags$div(class = "raw-data-collapse-body", tagList(items))
  )
}

raw_data_subsection_collapse <- function(section_rows, patient_row, predictor_spec) {
  subsections <- unique(section_rows$subsection)

  tags$div(
    class = "raw-data-subsection-collapse",
    purrr::map(subsections, function(subsec) {
      sub_rows <- section_rows %>% filter(subsection == subsec)
      raw_data_subsection_panel(subsec, sub_rows, patient_row, predictor_spec)
    })
  )
}

generate_raw_data_display <- function(patient_row, predictor_spec) {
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

  # Get unique sections from the config
  sections <- unique(predictor_spec$section)

  tags$div(
    id = "raw_data_sections",
    class = "raw-data-main-collapse",
    purrr::map(sections, function(sec) {
      sec_rows <- predictor_spec %>% filter(section == sec)

      tags$details(
        class = "raw-data-collapse-panel",
        open = if (identical(sec, "Index admission")) "open" else NULL,
        tags$summary(class = "raw-data-collapse-summary", shiny::icon("folder-open"), " ", sec),
        tags$div(
          class = "raw-data-collapse-body",
          raw_data_subsection_collapse(sec_rows, patient_row, predictor_spec)
        )
      )
    })
  )
}
