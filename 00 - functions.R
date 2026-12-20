# ============================================================================ #
# Script: 00 - functions.R
# Purpose: Shared packages, lookup tables, parameters, labels and helper
#          functions; sourced by scripts 01-06.
# ============================================================================ #

# Optional custom R library (e.g. on the secure research server): set the
# environment variable PSYCH_REHOSP_RLIB to its path. Otherwise the default
# library paths are used.
rlib <- Sys.getenv("PSYCH_REHOSP_RLIB", "")
if (nzchar(rlib)) .libPaths(c(rlib, .libPaths()))
rm(rlib)

library(tidyverse)
library(tidymodels)

#==============================================================================#
# 01 - data cleaning -----
#==============================================================================#


## print the values of each column in a nicely organised tibble 
lev_look <- function(p, col) {unique(collect(p)[,col]) %>% print(n=100)}

# ──────────────────────────────────────────────────────────────
## Reference (lookup) tables ----
#    – one row per unique Hebrew source string
# ──────────────────────────────────────────────────────────────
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

dept_lkp <- tribble(
  ~hebrew,               ~department,
  "יולדות וחדר ילדות",         "Obstetrics",
  "מיון יולדות",               "Obstetrics",
  "מיון כירורגי",              "Surgery",
  "מיון נשים",                 "Gynecology",
  "מיון פנימי",                "General",
  "רפואה דחופה",               "General",
  "מחלקה לרפואה דחופה קורונה", "General",
  "רפואה דחופה כירורגיה",      "Surgery - other",
  "חדר מיון א",                "General",
  "מיון אורתופדי",             "Orthopedeic",
  "מיון אורולוגי",             "Surgery - other",
  "מיון עיניים",               "Ophtalmology",
  "מיון פה ולסת",              "Surgery - other",
  "מיון עור",                  "General",
  "מלר\"ד נפגעי תקיפה מינית",  "General",
  "מיון אא\"ג",                "Surgery - other",
  "רפואה דחופה מהלכים",        "General",
  "חדר מיון",                  "General",
  "מיון טראומה",               "Surgery - other",
  "מלרד זיהומים",              "General",
  "מיון ילדים",                "General",
  "מחלקה/מרפאה לא ידועה",      "General",
  "חדר לידה",                  "Obstetrics",
  "מרפ אבחון מהיר",            "General",
  "מלרד - זיהומי א ילדים",     "General",
  "השהייה",                    "General",
  "מיון חרום",                 "General",
  "מיון אונקולוגיה",           "General",
  "‎מיון ילדים א",             "General",
  "חדר מיון ב",                "General",
  "מיון ראות",                 "General",
  "טיפול נמרץ לב ביניים",      "General",
  "המטולוגיה",                 "General",
  "מיון נפרולוגי",             "General",  
  "רפואה דחופה פסיכיאטריה א",  "Psych",
  "מיון נפש",                  "Psych",
  "רפואה דחופה פסיכיאטריה ב",  "Psych",
  "מיון נפש ילדים",            "Psych",
  "מיון פנימי",                "General"
) %>%
  distinct()

ref_lkp  <- tribble(
  ~hebrew,              ~referrer,
  "רופא מטפל",          "Doctor",
  "על דעת עצמו",        "No refferal",
  "רופא אחר",           "Doctor",
  "-1 לא רשום",         "No refferal",
  "מד\"א - אתר צבורי",  "MDA",
  "מרפאה לבריאות הנפש", "Psychiatric",
  "מוסד פסיכיאטרי",     "Psychiatric",
  "בי\"ח פסיכי. אחר",   "Psychiatric",
  "CALL כללית",         "Nurse",
  "אחות",               "Nurse",
  "מוסד אחר",           "Other facility",
  "המעביד",             "Other facility",
  "מר\"מ יוספטל",       "Other facility",
  "מד\"א",              "MDA",
  "רופא מד\"א",         "MDA",
  "מוסד סיעודי",        "Nursing home",
  "בית אבות",           "Nursing home",
  "דיור מוגן",          "Nursing home",
  "הוסטל",              "Other facility",
  "יחידה בבי\"ח",       "Other facility",
  "בית חולים אחר",      "Other facility",
  "מרפאות חוץ",         "Other facility",
  "שרות בתי הסוהר",     "Police & Prison",
  "לשכת הבריאות המ",    "Other facility",
  "מיון נשים",          "Doctor",
  "משטרה",              "Police & Prison",
  "מוזמן",              "Other facility",
  "מיון - כללי",        "Other facility",
  "הוראת בד-פסיכי מ",   "Psychiatric",
  "צבא",                "Other facility",
  "חדר לידה יולדות",    "Doctor",
  "מקרה חירום",         "Other facility",
  "מלר\"ד",             "Other facility",
  "אמבולטוריה",         "Other facility",
  "הוראת אשפוז פסיכ מ", "Psychiatric",
  "פנימיה",             "Other facility",
  "צו הסתכלות",         "Order - obs",
  "משפחה,חבר,שכן",      "Family and friends",
  "צו אשפוז ביה\"מש",    "Order - court",
  "צו אשפוז נוער",      "Order - youth",
  "שרותי רווחה",        "Social services",
  "הוראת מנהל נוער",    "Order - youth manager"
)

visit_prof_lkp <- tribble(
  ~hebrew,                         ~visit_prof,
  "אורטופדיה",                   "Orthopedics",
  "סיעוד אורתופדיה",             "Orthopedics",
  "טכנאות אורתופדיה",            "Orthopedics",
  "פנימית",                      "Internal Medicine",
  "פנימית מיעצת",                "Internal Medicine",
  "סיעוד פנימית מיעצת",          "Internal Medicine",
  "מחלות פנימיות",               "Internal Medicine",
  "רופא ברפואה משלימה",          "Complementary / CAM",
  "מטפל ברפואה משלימה",          "Complementary / CAM",
  "טכנאי ריאה",                  "Pulmonology",
  "טכנאות נוירולוגיה",           "Neurology",
  "סיעוד נוירולוגיה",            "Neurology",
  "רופא כללי",                   "Primary care",
  "סיעוד רפואה ראשונית",         "Primary care",
  "מומחיות סיעוד בקהילה",        "Primary care",
  "סיעוד מר''מ/מיון קהיל",       "Primary care",
  "סטג'רית בסיעוד(בשכר)",        "Primary care",
  "סיעוד כללי",                  "Primary care",
  "אורטופטיקה",                  "Ophthalmology",
  "עיניים",                      "Ophthalmology",
  "סיעוד עיניים",                "Ophthalmology",
  "כירורגיה + טראומה",           "Surgery / Trauma",
  "כירורגיה כללית",              "Surgery / Trauma",
  "סיעוד כירורגיה",              "Surgery / Trauma",
  "טראומטולוגיה",                "Surgery / Trauma",
  "סיעוד שד",                    "Surgery / Trauma",
  "סיעוד פרוקטולוגיה",           "Surgery / Trauma",
  "פרוקטולוגיה",                 "Surgery / Trauma",
  "א.א.ג",                       "ENT",
  "סיעוד א.א.ג",                 "ENT",
  "גסטרו",                       "Gastroenterology",
  "גאסטרואנטרולוגיה",            "Gastroenterology",
  "סיעוד גסטרו",                 "Gastroenterology",
  "נוירולוגיה",                  "Neurology",
  "פיזיקלית ושיקום",             "Exercise / Rehab",
  "פיזיולוג/שיקום",              "Exercise / Rehab",
  "אימון כושר",                  "Exercise / Rehab",
  "קרדיולוגיה כולל ילדי",        "Cardiology",
  "סיעוד קרדיולוגיה",            "Cardiology",
  "טכנאי קרדיולוגיה",            "Cardiology",
  "ריאות",                       "Pulmonology",
  "סיעוד ריאות",                 "Pulmonology",
  "עור",                         "Dermatology",
  "סיעוד עור",                   "Dermatology",
  "כלי דם",                      "Vascular surgery",
  "אנדוקרינולוגיה",              "Endocrinology / Diabetes",
  "סוכרת",                       "Endocrinology / Diabetes",
  "מומחיות סיעוד סוכרת",         "Endocrinology / Diabetes",
  "סיעוד סוכרת",                 "Endocrinology / Diabetes",
  "מטפל ברגל סכרתית",            "Endocrinology / Diabetes",
  "סכרת",                        "Endocrinology / Diabetes",
  "סיעוד אנדוקרינולוגיה",        "Endocrinology / Diabetes",
  "ילוד ונשים",                  "Ob/Gyn",
  "סיעוד נשים",                  "Ob/Gyn",
  "יילוד ונשים",                 "Ob/Gyn",
  "הריון רב סיכון",              "Ob/Gyn",
  "מרפאת פוריות",                "Ob/Gyn",
  "זיהומולוגיה",                 "Infectious diseases",
  "נוירוכירורגיה",               "Neurosurgery",
  "פלסטיקה",                     "Plastic surgery",
  "סיעוד פלסטיקה",               "Plastic surgery",
  "כירורגית בית חזה",            "Thoracic surgery",
  "מרפאת כאב",                   "Pain & Palliation",
  "סיעוד כאב",                   "Pain & Palliation",
  "מומחיות סיעוד פלאטבי",        "Pain & Palliation",
  "סיעוד פליאטיבי",              "Pain & Palliation",
  "רפואת שיניים",                "Dentistry",
  "ילדים",                       "Pediatrics",
  "ילדים מייעצת",                "Pediatrics",
  "פסיכיאטריה",                  "Psychiatry",
  "סיעוד ב''נ",                  "Psychiatry",
  "עבודה סוציאלית ב''נ",         "Social work",
  "פסיכולוג קליני ברה''נ",       "Psychology",
  "רפוי בעיסוק-ברה''נ",          "Occupational therapy",
  "פסיכיאטריה לילד",             "Psychiatry",
  "קרימינולוג קליני",            "Psychology",
  "תזונה ודיאטה ברה''נ",         "Dietitian / Nutrition",
  "מטפלים בהבעה ויצירה",         "Psychology",
  "פסיכולוג רפואי/שיקום",        "Psychology",
  "פסיכולוגיה",                  "Psychology",
  "אימון חוסן",                  "Psychology",
  "עבודה סוציאלית",              "Social work",
  "קלינאות תקשורת",              "Speech therapy",
  "ריפוי בעיסוק",                "Occupational therapy",
  "פיזיותרפיה",                  "Physiotherapy",
  "תזונה ודיאטה",                "Dietitian / Nutrition",
  "רוקח קליני",                  "Pharmacy",
  "רוקח הדרכה רוקחית",           "Pharmacy",
  "דימות",                       "Imaging / Radiology",
  "אורולוגיה",                   "Urology",
  "סיעוד אורולוגיה",             "Urology",
  "נפרולוגיה",                   "Nephrology",
  "סיעוד נפרולוגיה",             "Nephrology",
  "המטולוגיה",                   "Hematology",
  "אונקולוגיה",                  "Oncology",
  "סיעוד אונקולוגיה",            "Oncology",
  "אלרגיה ואימונולוגיה",         "Allergy / Immunology",
  "סיעוד אלרגיה",                "Allergy / Immunology",
  "ריאומטולוגיה",                "Rheumatology",
  "מומ סיעוד בפצע וסטומ",        "Wound care",
  "סיעוד פצע קשה ריפוי",         "Wound care",
  "גנטיקה קלינית",               "Genetics",
  "סיעוד מידע גנטי",             "Genetics",
  "גריאטריה",                    "Geriatrics",
  "סיעוד גריאטריה",              "Geriatrics",
  "מומחיות סיעוד גריאטר",        "Geriatrics"
) %>%
  distinct(hebrew, .keep_all = TRUE)

visit_type_lkp <- tribble(
  ~hebrew,            ~visit_type,
  "1",                "Primary Medicine",
  "2",                "Specilized Medicine",
  "3",                "Mental health",
  "4",                "Nursing",
  "מקצ'בריאות נוסף",  "Para"
) %>%
  distinct(hebrew, .keep_all = TRUE)

atc_dict <- tribble(
  ~atc1_letter, ~atc1_name,
  "A", "metabolism (A)",
  "B", "blood (B)",
  "C", "cardiovascular (C)",
  "D", "dermatologicals (D)",
  "G", "genito-urinary (G)",
  "H", "hormonal (H)",
  "J", "antiinfectives (J)",
  "L", "antineoplastic immunomodulating (L)",
  "M", "musculo-skeletal (M)",
  "N", "nervous system (N)",
  "P", "antiparasitic (P)",
  "R", "respiratory (R)",
  "S", "sensory (S)",
  "V", "various (V)"
)

# ──────────────────────────────────────────────────────────────────────────────
# collapse → wide counts ───────────────────────────────────────────────────────
# ──────────────────────────────────────────────────────────────────────────────
count_to_wide <- function(df, var, prefix, window = FALSE) {
  if (window) {
    df %>%
      count(id, window, {{ var }}) %>%
      pivot_wider(
        names_from  = c(window,{{ var }}),
        values_from = n,
        names_prefix = prefix,
        values_fill  = 0
      ) %>%
      janitor::clean_names()
  } else {
    df %>%
      count(id, {{ var }}) %>%
      pivot_wider(
        names_from  = {{ var }},
        values_from = n,
        names_prefix = prefix,
        values_fill  = 0
      ) %>%
      janitor::clean_names()
  }
  
}

# ============================================================================ #
# 02 - model_fitting ----------------------------------------------------
# ============================================================================ #
# ---------------------------------------------------------------------------- #
## Define Model-Specific Parameters and Functions -----------------------------
# ---------------------------------------------------------------------------- #
thresh_other <- 0.2 # Threshold for grouping infrequent levels to "other_combined"

# new_sep_names: Custom function for dummy variable naming
new_sep_names <- function(var, lvl, ordinal) {
  dummy_names(var = var, lvl = lvl, ordinal = ordinal, sep = "_@_")
}

# Standardize parallel processing
ctl_grid <- control_grid(
  save_pred = TRUE, 
  save_workflow = TRUE,
  parallel_over = "everything"
)


# ============================================================================ #
# 03 - model evaluation ----------------------------------------------------
# ============================================================================ #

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
    "Medications at discharge: benzodiazepines",
  "med_post_hosp_thioxanthene_derivatives" = "Medications at discharge: thioxanthene derivatives",
  "med_post_hosp_fga" = "Medications at discharge: FGA",
  "med_post_hosp_sga" = "Medications at discharge: SGA",
  "med_post_hosp_n_antipsychotics" = "Antipsychotic at discharge (count)",
  "med_post_hosp_n_inj"            = "Long-acting injectable antipsychotic administrations at discharge (count)",
  "med_post_hosp_none"             = "No antipsychotic treatment at discharge ",
  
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
  
  # Prior diagnosis timing
  "past_diag_time_diseases_of_the_genitourinary_system" =
    "Prior genitourinary disease diagnosis",
  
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
  "diag_schizophrenia_spectrum_@_TRUE." = "Index admission diagnosis: schizophrenia spectrum",
  
  # Discharge disposition
  "adms_release" = "Discharge",
  "adms_release_@_Discharge...home" = "Discharge destination: Home",
  "adms_release_@_Transfer"         = "Discharge destination: Transfer",
  "adms_release_@_other"            = "Discharge destination: Other",
  "adms_release_@_unknown"          = "Discharge destination: Unknown",
  
  # Outpatient visits
  "visit_type_primary_medicine"  = "Primary care visits",
  "visit_type_outpatient_clinics" = "Specialty outpatient visits",
  
  # Medication history
  "med_out_time_cardiovascular"  = "Cardiovascular medication use"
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


n_boot <- 1000

plot_theme <- theme(
  plot.title = element_text(size = 20, hjust = 0.5),
  axis.title = element_text(size = 15),
  axis.text = element_text(size = 13),
  legend.text = element_text(size = 13),
  strip.text = element_text(size = 13)
)

color_pal <- "Set1"
line_size <- 1.2

parse_datetime_col <- function(x) {
  readr::parse_datetime(
    x,
    format = "",
    locale = locale(tz = "UTC"),
    na = c("", "NA")
  )
}

safe_median <- function(x) {
  if (all(is.na(x))) {
    return(NA_real_)
  }
  
  median(x, na.rm = TRUE)
}

safe_quantile <- function(x, prob) {
  if (all(is.na(x))) {
    return(NA_real_)
  }
  
  unname(quantile(x, prob, na.rm = TRUE))
}

auc_estimate <- function(data, score_col) {
  if (
    nrow(data) == 0 ||
    n_distinct(data$outcome[!is.na(data$outcome)]) < 2 ||
    n_distinct(data[[score_col]][!is.na(data[[score_col]])]) < 2
  ) {
    return(NA_real_)
  }
  
  roc_auc(
    data,
    truth = outcome,
    !!sym(score_col),
    event_level = "first"
  )$.estimate
}

bootstrap_auc <- function(data, md_score_col = "md_score_mean", n_boot = 1000) {
  map_dfr(seq_len(n_boot), function(i) {
    boot_df <- data[sample.int(nrow(data), replace = TRUE), ]
    
    ml_auc <- auc_estimate(boot_df, "ml_pred")
    md_auc <- auc_estimate(boot_df, md_score_col)
    
    tibble(
      boot = i,
      ml_auc = ml_auc,
      md_auc = md_auc,
      auc_difference = ml_auc - md_auc
    )
  })
}

ci_quantiles <- function(x) {
  if (all(is.na(x))) {
    return(c(NA_real_, NA_real_))
  }
  
  quantile(x, probs = c(0.025, 0.975), na.rm = TRUE, names = FALSE)
}



clamp_prob <- function(p) {
  pmin(pmax(p, 1e-6), 1 - 1e-6)
}

ici_estimate <- function(y, p) {
  # Integrated calibration index: mean absolute distance between predicted risk
  # and smoothed observed risk.
  cal_df <- tibble(
    y = y,
    p = clamp_prob(p)
  ) %>%
    drop_na()
  
  if (nrow(cal_df) == 0) {
    return(NA_real_)
  }
  
  if (nrow(cal_df) < 5 || n_distinct(cal_df$p) < 3) {
    return(mean(abs(mean(cal_df$y, na.rm = TRUE) - cal_df$p), na.rm = TRUE))
  }
  
  cal_smooth <- lowess(cal_df$p, cal_df$y, f = 2 / 3, iter = 0)
  observed_smoothed <- approx(
    x = cal_smooth$x,
    y = cal_smooth$y,
    xout = cal_df$p,
    rule = 2,
    ties = mean
  )$y
  observed_smoothed <- pmin(pmax(observed_smoothed, 0), 1)
  
  mean(abs(observed_smoothed - cal_df$p), na.rm = TRUE)
}

calibration_measures <- function(data, prob_col) {
  p <- clamp_prob(data[[prob_col]])
  y <- data$outcome_num

  tibble(
    metric = c("brier_score", "ici", "int", "slope"),
    estimate = c(
      mean((y - p)^2, na.rm = TRUE),
      ici_estimate(y, p),
      coef_int(y, p),
      coef_slope(y, p)
    )
  )
}

bootstrap_calibration <- function(
    data,
    ml_prob_col = "ml_pred",
    md_prob_col = "md_score_mean",
    n_boot = 1000
) {
  map_dfr(seq_len(n_boot), function(i) {
    boot_df <- data[sample.int(nrow(data), replace = TRUE), ]
    
    ml_measures <- calibration_measures(boot_df, ml_prob_col) %>%
      rename(ml_estimate = estimate)
    md_measures <- calibration_measures(boot_df, md_prob_col) %>%
      rename(md_estimate = estimate)
    
    ml_measures %>%
      inner_join(md_measures, by = "metric") %>%
      mutate(calibration_difference = ml_estimate - md_estimate) %>%
      mutate(boot = i)
  })
}

calibration_pair <- function(
    data,
    ml_prob_col = "ml_pred",
    md_prob_col = "md_score_mean"
) {
  ml_measures <- calibration_measures(data, ml_prob_col) %>%
    rename(ml_estimate = estimate)
  md_measures <- calibration_measures(data, md_prob_col) %>%
    rename(md_estimate = estimate)
  
  ml_measures %>%
    inner_join(md_measures, by = "metric") %>%
    mutate(calibration_difference = ml_estimate - md_estimate)
}

calibration_ci_summary <- function(calibration_bootstrap) {
  calibration_bootstrap %>%
    group_by(metric) %>%
    summarise(
      ml_ci_lower = ci_quantiles(ml_estimate)[[1]],
      ml_ci_upper = ci_quantiles(ml_estimate)[[2]],
      md_ci_lower = ci_quantiles(md_estimate)[[1]],
      md_ci_upper = ci_quantiles(md_estimate)[[2]],
      diff_ci_lower = ci_quantiles(calibration_difference)[[1]],
      diff_ci_upper = ci_quantiles(calibration_difference)[[2]],
      .groups = "drop"
    )
}

calibration_performance_table <- function(
    calibration_estimates,
    calibration_ci,
    n_patients,
    n_events,
    n_boot
) {
  calibration_estimates <- calibration_estimates %>%
    left_join(calibration_ci, by = "metric")
  
  bind_rows(
    calibration_estimates %>%
      transmute(
        analysis = "calibration",
        model = "ML predicted risk",
        metric = metric,
        estimate = ml_estimate,
        ci_lower = ml_ci_lower,
        ci_upper = ml_ci_upper
      ),
    calibration_estimates %>%
      transmute(
        analysis = "calibration",
        model = "Psychiatrist rating",
        metric = metric,
        estimate = md_estimate,
        ci_lower = md_ci_lower,
        ci_upper = md_ci_upper
      ),
    calibration_estimates %>%
      transmute(
        analysis = "calibration",
        model = "Difference: ML minus psychiatrist",
        metric = metric,
        estimate = calibration_difference,
        ci_lower = diff_ci_lower,
        ci_upper = diff_ci_upper
      )
  ) %>%
    mutate(
      n_patients = n_patients,
      n_events = n_events,
      n_boot = n_boot
    )
}

# Computes the intercept of the linear model regressing observed outcome on predictions.
coef_int <- function(y, x) {
  z = tibble(x = x, y = y)
  lm_cal <- lm(y ~ x, data = z)
  return(round(lm_cal$coefficients[1], 2))
}

# Computes the slope of the linear model regressing observed outcome on predictions.
coef_slope <- function(y, x) {
  z = tibble(x = x, y = y)
  lm_cal <- lm(y ~ x, data = z)
  return(round(lm_cal$coefficients[2], 2))
}

cal_plot_ml_md <- function(
    df
) {
  
  
  df <- bind_rows(df %>%
                    transmute(set = "ML predicted risk",
                              pred = ml_pred,
                              outcome = as.numeric(outcome == "1"),
                              inx = 1),
                  df %>%
                    transmute(set = "Psychiatrist rating",
                              pred = md_score_mean,
                              outcome = as.numeric(outcome == "1"),
                              inx = 2))
  
  # Compute regression coefficients for annotations on the calibration plot.
  plot_txt <- df %>%
    group_by(set, inx) %>%
    summarise(
      int = coef_int(outcome, pred),
      slope = coef_slope(outcome, pred)
    ) %>%
    mutate(
      txt = paste0(set, ", int: ", int, ", slope ", slope)
    )
  
  # Create the calibration plot using ggplot2.
  df %>%
    ggplot(aes(pred, outcome, color = set)) +
    geom_rug(aes(color = set), sides = "tb", alpha = 0.2) + # Add a rug plot for density visualization.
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







group_cal <- function(df, protected_groups, pred_col = "ml_pred", xmin = 0.2, xmax = 0.6) {
  
  fair_df <- purrr::imap_dfr(protected_groups, function(group_vars, group_name) {
    df %>%
      group_by(across(all_of(group_vars))) %>%
      summarise(
        n = n(),
        events = sum(outcome_num, na.rm = TRUE),
        obs = mean(outcome_num, na.rm = TRUE),
        pred = mean(.data[[pred_col]], na.rm = TRUE),
        sd = sd(outcome_num, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        obs_lower = obs - (sd/sqrt(n)),
        obs_upper = obs + (sd/sqrt(n)),
      ) %>%
      #select(-sd) %>%
      mutate(group = group_name, .before = 1) %>%
      rename(subgroup = all_of(group_vars))
  }) %>%
    mutate(
      subgroup = as.character(subgroup),
      calib_error = obs - pred
    )
  
  fair_df %>%
    ggplot(aes(pred, obs)) +
    geom_abline(
      slope = 1,
      intercept = 0,
      linetype = "dashed",
      color = "grey55",
      linewidth = 0.4
    ) +
    geom_errorbar(
      aes(ymin = obs_lower, ymax = obs_upper),
      color = "gray",
      alpha = 0.8,
      width = 0.025,
      linewidth = 0.6
    ) +
    geom_point(
      aes(size = n, color = group),
      alpha = 0.85
    ) +
    ggrepel::geom_text_repel(
      aes(label = subgroup),
      size = 3.2,
      max.overlaps = Inf,
      box.padding = 0.5,
      point.padding = 0.15,
      show.legend = FALSE
    ) +
    scale_color_brewer(palette = "Dark2") +
    scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    coord_equal(xlim = c(xmin, xmax), ylim = c(xmin, xmax)) +
    facet_wrap(~ group) +
    labs(
      x = "Mean predicted rehospitalization risk",
      y = "Observed rehospitalization rate"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      legend.position = "bottom",
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold")
    ) +
    guides(size = "none",
           color = "none")
}