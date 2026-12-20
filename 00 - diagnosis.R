# ============================================================================ #
# Script: 00 - diagnosis.R
# Purpose: Read diagnoses.parquet, split multi-code rows, normalise ICD-10
#          codes and flag psychosis codes, mental-health groups and the
#          delirium/dementia/neurodegenerative exclusion codes.
# Output: data/all_diag.RData (used by 01 - data cleaning.R).
# ============================================================================ #

# ============================================================================ #
# Load Required Packages
# ============================================================================ #
# Optional custom R library: set PSYCH_REHOSP_RLIB (see 00 - functions.R).
rlib <- Sys.getenv("PSYCH_REHOSP_RLIB", "")
if (nzchar(rlib)) .libPaths(c(rlib, .libPaths()))
rm(rlib)
# Raw parquet extracts: set PSYCH_REHOSP_RAW (default data/raw).
df_path <- Sys.getenv("PSYCH_REHOSP_RAW", "data/raw")
dir.create("data", showWarnings = FALSE, recursive = TRUE)
dir.create("export", showWarnings = FALSE, recursive = TRUE)
library(tidyverse)
library(arrow)
library(purrr)
library(furrr)
library(forcats)
library(future)
set.seed(45)
cat("\f")

# =========================================================
# 1. Regular expressions
# =========================================================

# Direct/non-substance-related psychosis
# Applied to diag_icd_clean, not diag_icd_raw
psych_direct_regex <- paste0(
  "^(?:",
  "F062",                              # F06.2
  "|F068",                             # F06.8
  "|F09",
  
  # Include the three-character category and eligible descendants
  "|F20(?:[0-689][A-Z0-9]*)?",         # F20, F20.0-.6, F20.8, F20.9
  # also F20.81, F20.89, etc.
  "|F22(?:[089][A-Z0-9]*)?",           # F22, F22.0, F22.8, F22.9
  "|F23(?:[0-389][A-Z0-9]*)?",         # F23, F23.0-.3, F23.8, F23.9
  "|F24",
  "|F25(?:[0-289][A-Z0-9]*)?",         # F25, F25.0-.2, F25.8, F25.9
  "|F28",
  "|F29",
  
  "|F30[289][A-Z0-9]*",                # F30.2, F30.8, F30.9
  "|F31[25][A-Z0-9]*",                 # F31.2, F31.5
  "|F323[A-Z0-9]*",                    # F32.3
  "|F333[A-Z0-9]*",                    # F33.3
  "|F531[A-Z0-9]*",                    # F53.1
  ")$"
)

# Substance-related psychosis
# Applied to diag_icd_clean
psych_substance_regex <- paste0(
  "^(?:",
  
  # WHO ICD-10 F10.5-F19.5 and descendant codes
  # Examples: F105, F125, F195, F1950
  "F1[0-9]5[0-9]*",
  
  # ICD-10-CM substance-induced psychotic disorders
  # Examples:
  # F12.159 -> F12159
  # F15.259 -> F15259
  # F19.959 -> F19959
  "|F1[0-9][129]5(?:0|1|9)?",
  
  # Additional requested codes after normalization
  "|F107",                              # F10.7
  "|F1[1-9]07",                        # F11.07-F19.07
  ")$"
)

facility_lkp <- tribble(
  ~hebrew,                ~facility_eng,                                         ~type,
  "מאיר",                "Meir Medical Center",                                  "General",
  "בילינסון",            "Rabin MC – Beilinson",                                 "General",
  "השרון",               "Rabin MC – HaSharon",                                  "General",
  "קפלן",               "Kaplan Medical Center",                                "General",
  "העמק",               "Emek (HaEmek) Medical Center",                         "General",
  "כרמל",               "Carmel Medical Center",                                "General",
  "סורוקה",             "Soroka University Medical Center",                     "General",
  "יוספטל",             "Yoseftal Medical Center",                              "General",
  "נהריה",              "Galilee MC (Nahariya)",                                "General",
  "פוריה",              "Poriya Medical Center",                                "General",
  "צפת",                "Ziv Medical Center (Safed)",                           "General",
  "ברזילי",             "Barzilai Medical Center",                              "General",
  "איכילוב",            "Tel-Aviv Sourasky (Ichilov) Medical Center",           "General",
  "שיבא - תל השומר",     "Sheba Medical Center (Tel HaShomer)",                 "General",
  "בני ציון",           "Bnei-Zion Medical Center",                             "General",
  "רמבם",               "Rambam Health Care Campus",                            "General",
  "שערי צדק",           "Shaare Zedek Medical Center",                          "General",
  "וולפסון",            "Wolfson Medical Center",                               "General",
  "הלל יפה",            "Hillel Yaffe Medical Center",                          "General",
  "לניאדו",             "Laniado Hospital",                                     "General",
  "בית לוינשטיין",      "Loewenstein Rehabilitation Center",                    "Rehab",
  "הרצפלד",             "Herzfeld Geriatric Medical Center",                    "Geriatric",
  "בית רבקה",           "Beit Rivka Geriatric Rehabilitation",                  "Geriatric",
  "שניידר",             "Schneider Children’s Medical Center",                  "Children",
  "שלוותה",             "Shalvata Mental Health Center",                        "Psychiatric",
  "טלביה",             "Tablia Mental Health Center",                        "Psychiatric",
  "שער מנשה",           "Sha'ar Menashe Mental Health Center",                  "Psychiatric",
  "כפר שאול",           "Kfar Shaul Mental Health Center",                      "Psychiatric",
  "פרדסיה לב השרון",     "Lev HaSharon Mental Health Center (Pardesiya)",        "Psychiatric",
  "מזרע",               "Mazor Mental Health Center (Acre)",                    "Psychiatric",
  "מעלה הכרמל",         "Ma'ale HaCarmel Mental Health Center",                 "Psychiatric",
  "אברבנאל",            "Abarbanel Mental Health Center",                       "Psychiatric",
  "הר הצופים",          "Hadassah – Mount Scopus",                              "General",
  "עין כרם",            "Hadassah – Ein Kerem",                                 "General",
  "באר שבע",            "Soroka University Medical Center",                      "General",
  "קהילה",              "Community",                                            "Community",
  "רשם כרוני",          "Registry",                                             "Registry",
  "נהריה",                "Galilee MC (Nahariya)",                      "General",
  "אסף הרופא",            "Shamir (Assaf Harofeh) Medical Center",      "General",
  "אסותא",                "Assuta Medical Centers",                     "General",
  "אסותא אשדוד בח",                "Assuta Medical Centers",                     "General",
  "אברבנל",              "Abarbanel Mental Health Center",             "Psychiatric",
  "מרכז קהילתי לבריאות הנפש - יפו",              "TLV community Mental Health Center",             "Psychiatric",
  "גהה",              "Geha Mental Health Center",             "Psychiatric",
  "מעיני הישועה",         "Maayanei HaYeshua Medical Center",           "General",
  "צרפתי נצרת",           "Hospital Nazareth",                   "General",
  "סקוטי נצרת",           "Hospital Nazareth",  "General",
  "משפ קדושה נצרת",       "Hospital Nazareth",  "General",
  "פלימן",                "Fliman Geriatric Center (Haifa)",            "Geriatric",
  "שמואל הרופא",          "Shmuel Harofeh Geriatric Center",            "Geriatric",
  "איתנים",               "Eitanim Mental Health Center",               "Psychiatric"
) %>%
  distinct()

###
###
all_diag_wide <- read_parquet(
  file.path(df_path, "diagnoses.parquet"),
  as_data_frame = FALSE) %>% 
  collect() %>%
  mutate(facility = case_when(
    str_detect(facility_diagnoses_facility,"קהילה") ~ "קהילה",
    str_detect(facility_diagnoses_facility,"רשם כרוני") ~ "רשם כרוני",
    str_detect(facility_diagnoses_facility,"פסיכ.") ~ "באר שבע",
    str_detect(facility_diagnoses_facility,"הכרמל") ~ "מעלה הכרמל",
    TRUE ~ str_split_i(facility_diagnoses_facility,"_",2)
  )) %>%
  left_join(facility_lkp , by = c("facility" = "hebrew")) %>% 
  transmute( 
    id = patient_id,
    encounter_id,
    age = age_at_diagnosis,
    type = factor(diagnosis_type_description), #TODO can use `data_source` or `condition_type_source`
    start_date = as_date(start_date), 
    end_date = as_date(end_date), 
    icd = diagnoses_icd10_code,
    block = diagnoses_block,
    chapter = diagnoses_chapter,
    category = diagnoses_category,
    subcategory = diagnoses_subcategory,
    #TODO should include severity = factor(severity),
    profession = factor(visit_profession), #TODO recode for later use 
    #TODO not sure if to include `note` 
    #psych = grepl(psych_code, diagnoses_icd10_code),
    facility = factor(facility_eng)
  ) %>%
  rename_with(~ paste0("diag_", .x)) %>% 
  rename(id = diag_id,
         encounter_id = diag_encounter_id)

summary(all_diag_wide)

### convert diagnoses to long ----
# ---- parallel setup (16 cores) ----
plan(multisession, workers = 16)

# If df is large, you may need to increase this (optional):
# options(future.globals.maxSize = 8 * 1024^3)  # 8 GB

split_expand_all_cols <- function(df, sep_regex = "\\s*;\\s*") {
  cols <- names(df)
  
  # future_pmap() iterates over rows (one element per column per row), in parallel
  pieces <- future_pmap(df[cols], function(...) {
    row_vals <- list(...)
    
    # split each column value by ';' (with optional surrounding spaces)
    splits <- lapply(row_vals, function(x) {
      str_split(as.character(x), sep_regex, simplify = FALSE)[[1]]
    })
    
    # align by position across columns (pad shorter ones with NA)
    n <- max(lengths(splits))
    splits <- lapply(splits, function(v) c(v, rep(NA_character_, n - length(v))))
    
    as_tibble(setNames(splits, cols))
  })
  
  bind_rows(pieces)
}

# ---- usage ----
all_diag_long <- split_expand_all_cols(all_diag_wide %>% filter(str_detect(diag_category, ";"))) %>%
  mutate(diag_age = as.numeric(diag_age),
         diag_start_date = as.Date(diag_start_date),
         diag_end_date = as.Date(diag_end_date)) %>%
  fill(id, encounter_id, .direction = "down") %>% 
  group_by(id, encounter_id) %>%
  fill(everything(), .direction = "down") %>%
  ungroup() %>%
  distinct()

plan(sequential)

all_diag <- bind_rows(all_diag_wide %>% filter(!str_detect(diag_category, ";")),
                      all_diag_long) %>%
  mutate(
    # Preserve the original code
    diag_icd_raw = diag_icd,
    
    # Normalize once: F31.2 -> F312
    diag_icd_clean = diag_icd %>%
      as.character() %>%
      str_to_upper() %>%
      str_trim() %>%
      str_replace_all("[^A-Z0-9]", "") %>%
      na_if(""),
    
    # Identify values such as "Not specified"
    diag_icd_valid = str_detect(
      diag_icd_clean,
      "^[A-Z][0-9]{2}"
    ),
    
    # Convenient three-character category:
    # F20.9 -> F20; F19.959 -> F19
    diag_icd_3char = if_else(
      diag_icd_valid,
      str_sub(diag_icd_clean, 1, 3),
      NA_character_
    )
  ) %>%
  
  # Calculate the principal psychosis flags once
  mutate(
    diag_psych_direct = grepl(
      psych_direct_regex,
      diag_icd_clean,
      perl = TRUE
    ),
    
    diag_psych_substance = grepl(
      psych_substance_regex,
      diag_icd_clean,
      perl = TRUE
    ),
    
    diag_psych_candidate =
      diag_psych_direct |
      diag_psych_substance 
  ) %>%
  
  # Code-level psychosis status
  mutate(
    diag_psych_code_class = case_when(
      diag_psych_substance ~
        "direct_substance_psychosis",
      
      diag_psych_direct ~
        "direct_psychosis",
      
      TRUE ~
        "not_psychosis"
    )
  ) %>%
  
  # Etiological/diagnostic psychosis category
  mutate(
    diag_psych_etiology = case_when(
      diag_psych_substance ~
        "substance_induced",
      
      diag_psych_direct &
        str_detect(diag_icd_clean, "^F06(?:0|2)") ~
        "organic_or_medical",
      
      diag_psych_direct &
        str_detect(
          diag_icd_clean,
          "^(?:F302|F312|F315|F323|F333)"
        ) ~
        "affective_psychosis",
      
      diag_psych_direct &
        str_detect(diag_icd_clean, "^F20") ~
        "schizophrenia",
      
      diag_psych_direct &
        str_detect(
          diag_icd_clean,
          "^F2(?:2|3|4|5|8|9)"
        ) ~
        "other_nonaffective_psychosis",
      
      diag_psych_direct &
        str_detect(diag_icd_clean, "^F531") ~
        "possible_postpartum_psychosis",
      
      diag_psych_direct &
        str_detect(diag_icd_clean, "^F21") ~
        "schizotypal_not_confirmed_psychosis",
      
      diag_psych_direct &
        str_detect(diag_icd_clean, "^F20(?:5|6)") ~
        "residual_or_simple_schizophrenia",
      
      diag_psych_direct &
        str_detect(diag_icd_clean, "^F31") ~
        "bipolar_psychosis_not_explicit",
      
      TRUE ~
        NA_character_
    )
  ) %>%
  
  # Delirium and neurodegenerative review flags
  mutate(
    diag_delirium =
      str_detect(diag_icd_clean, "^F05"),
    
    diag_substance_withdrawal_delirium =
      str_detect(diag_icd_clean, "^F1[0-9]4"),
    
    diag_dementia =
      str_detect(diag_icd_clean, "^F0[0-3]"),
    
    diag_neurodegenerative =
      str_detect(
        diag_icd_clean,
        "^(?:G10|G20|G30|G310|G3183)"
      ),
    
    diag_ex_neuro =
      diag_delirium |
      diag_substance_withdrawal_delirium |
      diag_dementia |
      diag_neurodegenerative,
    
    diag_mh_group = case_when(
      str_detect(diag_icd_clean, "^F0[0-9]") ~
        "organic_cognitive",
      
      str_detect(diag_icd_clean, "^F1[0-9]") ~
        "substance_related",
      
      str_detect(diag_icd_clean, "^F2[0-9]") ~
        "schizophrenia_spectrum",
      
      str_detect(diag_icd_clean, "^F3[0-9]") ~
        "mood",
      
      str_detect(diag_icd_clean, "^F4[0-9]") ~
        "anxiety_stress_somatoform",
      
      str_detect(diag_icd_clean, "^F5[0-9]") ~
        "behavioral_syndromes",
      
      str_detect(diag_icd_clean, "^F6[0-9]") ~
        "personality",
      
      str_detect(diag_icd_clean, "^F7[0-9]") ~
        "intellectual_disability",
      
      str_detect(diag_icd_clean, "^F8[0-9]") ~
        "developmental_disorders",
      
      str_detect(diag_icd_clean, "^F90") ~
        "ADHD",
      
      str_detect(diag_icd_clean, "^F9[1-8]") ~
        "other_childhood_onset",
      
      diag_icd_clean == "F99" ~
        "mental_disorder_NOS",
      
      str_detect(diag_icd_clean, "^F[0-9]{2}") ~
        "other_mental_health",
      
      TRUE ~
        "non_mental_health"
    ),
    
    diag_mh_group = factor(
      diag_mh_group,
      levels = c(
        "organic_cognitive",
        "substance_related",
        "schizophrenia_spectrum",
        "mood",
        "anxiety_stress_somatoform",
        "behavioral_syndromes",
        "personality",
        "intellectual_disability",
        "developmental_disorders",
        "ADHD",
        "other_childhood_onset",
        "mental_disorder_NOS",
        "other_mental_health",
        "non_mental_health"
      )
    )
  )


save(all_diag, file = "data/all_diag.RData")

# QC

all_diag %>%
  filter(diag_mh_group == "schizophrenia_spectrum") %>%
  
  count(
    diag_psych_direct, diag_icd_raw, diag_icd_clean
   # sort = TRUE
  )

all_diag %>%
  filter(diag_psych_candidate) %>%
  count(
    diag_icd_raw,
    diag_icd_clean,
    diag_psych_code_class,
    diag_psych_etiology,
    sort = TRUE
  ) %>%
  print(n = 100)


all_diag %>%
  filter(
    !diag_icd_valid |
      is.na(diag_icd_clean)
  ) %>%
  count(
    diag_icd_raw,
    sort = TRUE
  ) %>%
  print(n = 100)

writeLines(capture.output(sessionInfo()), "export/session_info_00_diagnosis.txt")
