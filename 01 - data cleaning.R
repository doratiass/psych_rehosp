# ============================================================================ #
# Script: 01 - data cleaning.R
# Purpose: Build the analytic cohort for psychiatric rehospitalization modeling
#          from raw demographic, diagnosis, admission, utilization, laboratory,
#          medication, pathology, and imaging tables.
# Inputs: Raw parquet files under Classification/data/raw, drug_class.csv, and
#         lab mapping helpers from 00 - labs.R.
# Outputs: data/cohort.RData containing the cleaned cohort object.
# Notes: Preserves the existing inclusion/exclusion criteria, outcome
#        definitions, feature engineering windows, and transformation logic.
# ============================================================================ #

# ============================================================================ #
# Load Packages and Helpers ----------------------------------------------------
# ============================================================================ #
library(arrow)
library(tidyverse)
library(purrr)
library(furrr)
library(future)

source("00 - labs.R")

set.seed(45)
cat("\f")

# ============================================================================ #
# Define Paths and Helper Functions -------------------------------------------
# ============================================================================ #

# Path to the raw parquet extracts. Adjust locally if the raw data are stored
# outside the repository checkout.
df_path <- file.path("Classification", "data", "raw")

## print the values of each column in a nicely organised tibble
lev_look <- function(p, col) {
  unique(collect(p)[, col]) %>% print(n = 100)
}

# ---------------------------------------------------------------------------- #
## Define Reference Lookup Tables ---------------------------------------------
# ---------------------------------------------------------------------------- #
# Each lookup table maps raw Hebrew source strings to analysis-friendly
# categories used throughout the cohort construction workflow.
facility_lkp <- tribble(
  ~hebrew                          , ~facility_eng                                   , ~type         ,
  "מאיר"                           , "Meir Medical Center"                           , "General"     ,
  "בילינסון"                       , "Rabin MC – Beilinson"                          , "General"     ,
  "השרון"                          , "Rabin MC – HaSharon"                           , "General"     ,
  "קפלן"                           , "Kaplan Medical Center"                         , "General"     ,
  "העמק"                           , "Emek (HaEmek) Medical Center"                  , "General"     ,
  "כרמל"                           , "Carmel Medical Center"                         , "General"     ,
  "סורוקה"                         , "Soroka University Medical Center"              , "General"     ,
  "יוספטל"                         , "Yoseftal Medical Center"                       , "General"     ,
  "נהריה"                          , "Galilee MC (Nahariya)"                         , "General"     ,
  "פוריה"                          , "Poriya Medical Center"                         , "General"     ,
  "צפת"                            , "Ziv Medical Center (Safed)"                    , "General"     ,
  "ברזילי"                         , "Barzilai Medical Center"                       , "General"     ,
  "איכילוב"                        , "Tel-Aviv Sourasky (Ichilov) Medical Center"    , "General"     ,
  "שיבא - תל השומר"                , "Sheba Medical Center (Tel HaShomer)"           , "General"     ,
  "בני ציון"                       , "Bnei-Zion Medical Center"                      , "General"     ,
  "רמבם"                           , "Rambam Health Care Campus"                     , "General"     ,
  "שערי צדק"                       , "Shaare Zedek Medical Center"                   , "General"     ,
  "וולפסון"                        , "Wolfson Medical Center"                        , "General"     ,
  "הלל יפה"                        , "Hillel Yaffe Medical Center"                   , "General"     ,
  "לניאדו"                         , "Laniado Hospital"                              , "General"     ,
  "בית לוינשטיין"                  , "Loewenstein Rehabilitation Center"             , "Rehab"       ,
  "הרצפלד"                         , "Herzfeld Geriatric Medical Center"             , "Geriatric"   ,
  "בית רבקה"                       , "Beit Rivka Geriatric Rehabilitation"           , "Geriatric"   ,
  "שניידר"                         , "Schneider Children’s Medical Center"           , "Children"    ,
  "שלוותה"                         , "Shalvata Mental Health Center"                 , "Psychiatric" ,
  "טלביה"                          , "Tablia Mental Health Center"                   , "Psychiatric" ,
  "שער מנשה"                       , "Sha'ar Menashe Mental Health Center"           , "Psychiatric" ,
  "כפר שאול"                       , "Kfar Shaul Mental Health Center"               , "Psychiatric" ,
  "פרדסיה לב השרון"                , "Lev HaSharon Mental Health Center (Pardesiya)" , "Psychiatric" ,
  "מזרע"                           , "Mazor Mental Health Center (Acre)"             , "Psychiatric" ,
  "מעלה הכרמל"                     , "Ma'ale HaCarmel Mental Health Center"          , "Psychiatric" ,
  "אברבנאל"                        , "Abarbanel Mental Health Center"                , "Psychiatric" ,
  "הר הצופים"                      , "Hadassah – Mount Scopus"                       , "General"     ,
  "עין כרם"                        , "Hadassah – Ein Kerem"                          , "General"     ,
  "באר שבע"                        , "Soroka University Medical Center"              , "General"     ,
  "קהילה"                          , "Community"                                     , "Community"   ,
  "רשם כרוני"                      , "Registry"                                      , "Registry"    ,
  "נהריה"                          , "Galilee MC (Nahariya)"                         , "General"     ,
  "אסף הרופא"                      , "Shamir (Assaf Harofeh) Medical Center"         , "General"     ,
  "אסותא"                          , "Assuta Medical Centers"                        , "General"     ,
  "אסותא אשדוד בח"                 , "Assuta Medical Centers"                        , "General"     ,
  "אברבנל"                         , "Abarbanel Mental Health Center"                , "Psychiatric" ,
  "מרכז קהילתי לבריאות הנפש - יפו" , "TLV community Mental Health Center"            , "Psychiatric" ,
  "גהה"                            , "Geha Mental Health Center"                     , "Psychiatric" ,
  "מעיני הישועה"                   , "Maayanei HaYeshua Medical Center"              , "General"     ,
  "צרפתי נצרת"                     , "Hospital Nazareth"                             , "General"     ,
  "סקוטי נצרת"                     , "Hospital Nazareth"                             , "General"     ,
  "משפ קדושה נצרת"                 , "Hospital Nazareth"                             , "General"     ,
  "פלימן"                          , "Fliman Geriatric Center (Haifa)"               , "Geriatric"   ,
  "שמואל הרופא"                    , "Shmuel Harofeh Geriatric Center"               , "Geriatric"   ,
  "איתנים"                         , "Eitanim Mental Health Center"                  , "Psychiatric"
) %>%
  distinct()

dept_lkp <- tribble(
  ~hebrew                     , ~department       ,
  "יולדות וחדר ילדות"         , "Obstetrics"      ,
  "מיון יולדות"               , "Obstetrics"      ,
  "מיון כירורגי"              , "Surgery"         ,
  "מיון נשים"                 , "Gynecology"      ,
  "מיון פנימי"                , "General"         ,
  "רפואה דחופה"               , "General"         ,
  "מחלקה לרפואה דחופה קורונה" , "General"         ,
  "רפואה דחופה כירורגיה"      , "Surgery - other" ,
  "חדר מיון א"                , "General"         ,
  "מיון אורתופדי"             , "Orthopedeic"     ,
  "מיון אורולוגי"             , "Surgery - other" ,
  "מיון עיניים"               , "Ophtalmology"    ,
  "מיון פה ולסת"              , "Surgery - other" ,
  "מיון עור"                  , "General"         ,
  "מלר\"ד נפגעי תקיפה מינית"  , "General"         ,
  "מיון אא\"ג"                , "Surgery - other" ,
  "רפואה דחופה מהלכים"        , "General"         ,
  "חדר מיון"                  , "General"         ,
  "מיון טראומה"               , "Surgery - other" ,
  "מלרד זיהומים"              , "General"         ,
  "מיון ילדים"                , "General"         ,
  "מחלקה/מרפאה לא ידועה"      , "General"         ,
  "חדר לידה"                  , "Obstetrics"      ,
  "מרפ אבחון מהיר"            , "General"         ,
  "מלרד - זיהומי א ילדים"     , "General"         ,
  "השהייה"                    , "General"         ,
  "מיון חרום"                 , "General"         ,
  "מיון אונקולוגיה"           , "General"         ,
  "‎מיון ילדים א"             , "General"         ,
  "חדר מיון ב"                , "General"         ,
  "מיון ראות"                 , "General"         ,
  "טיפול נמרץ לב ביניים"      , "General"         ,
  "המטולוגיה"                 , "General"         ,
  "מיון נפרולוגי"             , "General"         ,
  "רפואה דחופה פסיכיאטריה א"  , "Psych"           ,
  "מיון נפש"                  , "Psych"           ,
  "רפואה דחופה פסיכיאטריה ב"  , "Psych"           ,
  "מיון נפש ילדים"            , "Psych"           ,
  "מיון פנימי"                , "General"
) %>%
  distinct()

ref_lkp <- tribble(
  ~hebrew              , ~referrer               ,
  "רופא מטפל"          , "Doctor"                ,
  "על דעת עצמו"        , "No refferal"           ,
  "רופא אחר"           , "Doctor"                ,
  "-1 לא רשום"         , "No refferal"           ,
  "מד\"א - אתר צבורי"  , "MDA"                   ,
  "מרפאה לבריאות הנפש" , "Psychiatric"           ,
  "מוסד פסיכיאטרי"     , "Psychiatric"           ,
  "בי\"ח פסיכי. אחר"   , "Psychiatric"           ,
  "CALL כללית"         , "Nurse"                 ,
  "אחות"               , "Nurse"                 ,
  "מוסד אחר"           , "Other facility"        ,
  "המעביד"             , "Other facility"        ,
  "מר\"מ יוספטל"       , "Other facility"        ,
  "מד\"א"              , "MDA"                   ,
  "רופא מד\"א"         , "MDA"                   ,
  "מוסד סיעודי"        , "Nursing home"          ,
  "בית אבות"           , "Nursing home"          ,
  "דיור מוגן"          , "Nursing home"          ,
  "הוסטל"              , "Other facility"        ,
  "יחידה בבי\"ח"       , "Other facility"        ,
  "בית חולים אחר"      , "Other facility"        ,
  "מרפאות חוץ"         , "Other facility"        ,
  "שרות בתי הסוהר"     , "Police & Prison"       ,
  "לשכת הבריאות המ"    , "Other facility"        ,
  "מיון נשים"          , "Doctor"                ,
  "משטרה"              , "Police & Prison"       ,
  "מוזמן"              , "Other facility"        ,
  "מיון - כללי"        , "Other facility"        ,
  "הוראת בד-פסיכי מ"   , "Psychiatric"           ,
  "צבא"                , "Other facility"        ,
  "חדר לידה יולדות"    , "Doctor"                ,
  "מקרה חירום"         , "Other facility"        ,
  "מלר\"ד"             , "Other facility"        ,
  "אמבולטוריה"         , "Other facility"        ,
  "הוראת אשפוז פסיכ מ" , "Psychiatric"           ,
  "פנימיה"             , "Other facility"        ,
  "צו הסתכלות"         , "Order - obs"           ,
  "משפחה,חבר,שכן"      , "Family and friends"    ,
  "צו אשפוז ביה\"מש"   , "Order - court"         ,
  "צו אשפוז נוער"      , "Order - youth"         ,
  "שרותי רווחה"        , "Social services"       ,
  "הוראת מנהל נוער"    , "Order - youth manager"
)

visit_prof_lkp <- tribble(
  ~hebrew                 , ~visit_prof                ,
  "אורטופדיה"             , "Orthopedics"              ,
  "סיעוד אורתופדיה"       , "Orthopedics"              ,
  "טכנאות אורתופדיה"      , "Orthopedics"              ,
  "פנימית"                , "Internal Medicine"        ,
  "פנימית מיעצת"          , "Internal Medicine"        ,
  "סיעוד פנימית מיעצת"    , "Internal Medicine"        ,
  "מחלות פנימיות"         , "Internal Medicine"        ,
  "רופא ברפואה משלימה"    , "Complementary / CAM"      ,
  "מטפל ברפואה משלימה"    , "Complementary / CAM"      ,
  "טכנאי ריאה"            , "Pulmonology"              ,
  "טכנאות נוירולוגיה"     , "Neurology"                ,
  "סיעוד נוירולוגיה"      , "Neurology"                ,
  "רופא כללי"             , "Primary care"             ,
  "סיעוד רפואה ראשונית"   , "Primary care"             ,
  "מומחיות סיעוד בקהילה"  , "Primary care"             ,
  "סיעוד מר''מ/מיון קהיל" , "Primary care"             ,
  "סטג'רית בסיעוד(בשכר)"  , "Primary care"             ,
  "סיעוד כללי"            , "Primary care"             ,
  "אורטופטיקה"            , "Ophthalmology"            ,
  "עיניים"                , "Ophthalmology"            ,
  "סיעוד עיניים"          , "Ophthalmology"            ,
  "כירורגיה + טראומה"     , "Surgery / Trauma"         ,
  "כירורגיה כללית"        , "Surgery / Trauma"         ,
  "סיעוד כירורגיה"        , "Surgery / Trauma"         ,
  "טראומטולוגיה"          , "Surgery / Trauma"         ,
  "סיעוד שד"              , "Surgery / Trauma"         ,
  "סיעוד פרוקטולוגיה"     , "Surgery / Trauma"         ,
  "פרוקטולוגיה"           , "Surgery / Trauma"         ,
  "א.א.ג"                 , "ENT"                      ,
  "סיעוד א.א.ג"           , "ENT"                      ,
  "גסטרו"                 , "Gastroenterology"         ,
  "גאסטרואנטרולוגיה"      , "Gastroenterology"         ,
  "סיעוד גסטרו"           , "Gastroenterology"         ,
  "נוירולוגיה"            , "Neurology"                ,
  "פיזיקלית ושיקום"       , "Exercise / Rehab"         ,
  "פיזיולוג/שיקום"        , "Exercise / Rehab"         ,
  "אימון כושר"            , "Exercise / Rehab"         ,
  "קרדיולוגיה כולל ילדי"  , "Cardiology"               ,
  "סיעוד קרדיולוגיה"      , "Cardiology"               ,
  "טכנאי קרדיולוגיה"      , "Cardiology"               ,
  "ריאות"                 , "Pulmonology"              ,
  "סיעוד ריאות"           , "Pulmonology"              ,
  "עור"                   , "Dermatology"              ,
  "סיעוד עור"             , "Dermatology"              ,
  "כלי דם"                , "Vascular surgery"         ,
  "אנדוקרינולוגיה"        , "Endocrinology / Diabetes" ,
  "סוכרת"                 , "Endocrinology / Diabetes" ,
  "מומחיות סיעוד סוכרת"   , "Endocrinology / Diabetes" ,
  "סיעוד סוכרת"           , "Endocrinology / Diabetes" ,
  "מטפל ברגל סכרתית"      , "Endocrinology / Diabetes" ,
  "סכרת"                  , "Endocrinology / Diabetes" ,
  "סיעוד אנדוקרינולוגיה"  , "Endocrinology / Diabetes" ,
  "ילוד ונשים"            , "Ob/Gyn"                   ,
  "סיעוד נשים"            , "Ob/Gyn"                   ,
  "יילוד ונשים"           , "Ob/Gyn"                   ,
  "הריון רב סיכון"        , "Ob/Gyn"                   ,
  "מרפאת פוריות"          , "Ob/Gyn"                   ,
  "זיהומולוגיה"           , "Infectious diseases"      ,
  "נוירוכירורגיה"         , "Neurosurgery"             ,
  "פלסטיקה"               , "Plastic surgery"          ,
  "סיעוד פלסטיקה"         , "Plastic surgery"          ,
  "כירורגית בית חזה"      , "Thoracic surgery"         ,
  "מרפאת כאב"             , "Pain & Palliation"        ,
  "סיעוד כאב"             , "Pain & Palliation"        ,
  "מומחיות סיעוד פלאטבי"  , "Pain & Palliation"        ,
  "סיעוד פליאטיבי"        , "Pain & Palliation"        ,
  "רפואת שיניים"          , "Dentistry"                ,
  "ילדים"                 , "Pediatrics"               ,
  "ילדים מייעצת"          , "Pediatrics"               ,
  "פסיכיאטריה"            , "Psychiatry"               ,
  "סיעוד ב''נ"            , "Psychiatry"               ,
  "עבודה סוציאלית ב''נ"   , "Social work"              ,
  "פסיכולוג קליני ברה''נ" , "Psychology"               ,
  "רפוי בעיסוק-ברה''נ"    , "Occupational therapy"     ,
  "פסיכיאטריה לילד"       , "Psychiatry"               ,
  "קרימינולוג קליני"      , "Psychology"               ,
  "תזונה ודיאטה ברה''נ"   , "Dietitian / Nutrition"    ,
  "מטפלים בהבעה ויצירה"   , "Psychology"               ,
  "פסיכולוג רפואי/שיקום"  , "Psychology"               ,
  "פסיכולוגיה"            , "Psychology"               ,
  "אימון חוסן"            , "Psychology"               ,
  "עבודה סוציאלית"        , "Social work"              ,
  "קלינאות תקשורת"        , "Speech therapy"           ,
  "ריפוי בעיסוק"          , "Occupational therapy"     ,
  "פיזיותרפיה"            , "Physiotherapy"            ,
  "תזונה ודיאטה"          , "Dietitian / Nutrition"    ,
  "רוקח קליני"            , "Pharmacy"                 ,
  "רוקח הדרכה רוקחית"     , "Pharmacy"                 ,
  "דימות"                 , "Imaging / Radiology"      ,
  "אורולוגיה"             , "Urology"                  ,
  "סיעוד אורולוגיה"       , "Urology"                  ,
  "נפרולוגיה"             , "Nephrology"               ,
  "סיעוד נפרולוגיה"       , "Nephrology"               ,
  "המטולוגיה"             , "Hematology"               ,
  "אונקולוגיה"            , "Oncology"                 ,
  "סיעוד אונקולוגיה"      , "Oncology"                 ,
  "אלרגיה ואימונולוגיה"   , "Allergy / Immunology"     ,
  "סיעוד אלרגיה"          , "Allergy / Immunology"     ,
  "ריאומטולוגיה"          , "Rheumatology"             ,
  "מומ סיעוד בפצע וסטומ"  , "Wound care"               ,
  "סיעוד פצע קשה ריפוי"   , "Wound care"               ,
  "גנטיקה קלינית"         , "Genetics"                 ,
  "סיעוד מידע גנטי"       , "Genetics"                 ,
  "גריאטריה"              , "Geriatrics"               ,
  "סיעוד גריאטריה"        , "Geriatrics"               ,
  "מומחיות סיעוד גריאטר"  , "Geriatrics"
) %>%
  distinct(hebrew, .keep_all = TRUE)

visit_type_lkp <- tribble(
  ~hebrew           , ~visit_type           ,
  "1"               , "Primary Medicine"    ,
  "2"               , "Specilized Medicine" ,
  "3"               , "Mental health"       ,
  "4"               , "Nursing"             ,
  "מקצ'בריאות נוסף" , "Para"
) %>%
  distinct(hebrew, .keep_all = TRUE)

atc_dict <- tribble(
  ~atc1_letter , ~atc1_name                            ,
  "A"          , "metabolism (A)"                      ,
  "B"          , "blood (B)"                           ,
  "C"          , "cardiovascular (C)"                  ,
  "D"          , "dermatologicals (D)"                 ,
  "G"          , "genito-urinary (G)"                  ,
  "H"          , "hormonal (H)"                        ,
  "J"          , "antiinfectives (J)"                  ,
  "L"          , "antineoplastic immunomodulating (L)" ,
  "M"          , "musculo-skeletal (M)"                ,
  "N"          , "nervous system (N)"                  ,
  "P"          , "antiparasitic (P)"                   ,
  "R"          , "respiratory (R)"                     ,
  "S"          , "sensory (S)"                         ,
  "V"          , "various (V)"
)

# ---------------------------------------------------------------------------- #
## Collapse Long Tables to Wide Counts ----------------------------------------
# ---------------------------------------------------------------------------- #
count_to_wide <- function(df, var, prefix, window = FALSE) {
  if (window) {
    df %>%
      count(id, window, {{ var }}) %>%
      pivot_wider(
        names_from = c(window, {{ var }}),
        values_from = n,
        names_prefix = prefix,
        values_fill = 0
      ) %>%
      janitor::clean_names()
  } else {
    df %>%
      count(id, {{ var }}) %>%
      pivot_wider(
        names_from = {{ var }},
        values_from = n,
        names_prefix = prefix,
        values_fill = 0
      ) %>%
      janitor::clean_names()
  }
}

# ============================================================================ #
# Cohort Creation --------------------------------------------------------------
# ============================================================================ #

# ---------------------------------------------------------------------------- #
## Load and Clean Demographics -------------------------------------------------
# ---------------------------------------------------------------------------- #

# Specify the file location and create a parquet object
p_dmg <- read_parquet(
  file.path(df_path, "demographics_static.parquet"),
  as_data_frame = FALSE
) # saving with `p_` prefix for parquet

# First inspection of the data structure
p_dmg %>%
  collect() %>% #convert parquet files to data frames
  glimpse()

# Is `mailing_language` and `marketing_sector` different?
table(collect(p_dmg)$mailing_language, collect(p_dmg)$marketing_sector)

# Inspect values of each column
lev_look(p_dmg, "marketing_sector")

# Clean this df and create factors
dmg <- p_dmg %>%
  collect() %>%
  transmute(
    #sometimes easier for me than mutate and than dropping the unnecessary columns
    id = patient_id,
    sex = factor(gender_english_description),
    birth_date = as_date(birth_date),
    # remove the hh:mm:ss to prevent comparisons when comparing dates to to hours
    birth_place = factor(ifelse(country == "ישראל", "Israel", "Abroad")), #TODO maybe expand
    # Sometimes during the cleaning process I'll have an idea for later use or I'll
    # be unsure of what the best way to handle the variable so I'll leave a `#TODO`
    # reference to know I should come back to it later
    immigration = !is.na(immigration_date),
    sector = factor(case_when(
      mailing_language == "אנגלית" ~ "Other", #TODO might remove
      mailing_language == "עברית-מגזר חרדי" ~ "Other",
      mailing_language == "ערבית" ~ "Arab",
      mailing_language == "רוסית" ~ "General",
      mailing_language == "עברית" ~ "General",
    )),
    ses = factor(
      socioeconomic_score_five_level_scale,
      levels = c("Very Low", "Low", "Medium", "High", "Very High"),
      ordered = TRUE
    ) # since it's and ordinal variables there might be
    # beneficial to define it as one. might change later
  ) %>%
  rename_with(~ paste0("dmg_", .x)) %>% # renaming the variables, might help
  # later with data handling using select commends
  #`select(all_of(starts_with("dmg_")))`
  rename(id = dmg_id)

# Inspect cleaning process
summary(dmg)

# ---------------------------------------------------------------------------- #
## Load and Prepare Diagnoses --------------------------------------------------
# ---------------------------------------------------------------------------- #
psych_code <- "F06\\.[2,8]|F09|F19\\.959|F2[0-9]|F30\\.[2,8,9]|F31\\.[2,5]|F32\\.3|F33\\.3|F53\\.1"

p_diag <- read_parquet(
  file.path(df_path, "diagnoses.parquet"),
  as_data_frame = FALSE
)

p_diag %>%
  head(n = 100) %>%
  collect() %>%
  glimpse()

lev_look(p_diag, "diagnosis_type_description")

all_diag_wide <- p_diag %>%
  collect() %>%
  mutate(
    facility = case_when(
      str_detect(facility_diagnoses_facility, "קהילה") ~ "קהילה",
      str_detect(facility_diagnoses_facility, "רשם כרוני") ~ "רשם כרוני",
      str_detect(facility_diagnoses_facility, "פסיכ.") ~ "באר שבע",
      str_detect(facility_diagnoses_facility, "הכרמל") ~ "מעלה הכרמל",
      TRUE ~ str_split_i(facility_diagnoses_facility, "_", 2)
    )
  ) %>%
  left_join(facility_lkp, by = c("facility" = "hebrew")) %>%
  transmute(
    id = patient_id,
    encounter_id,
    age = age_at_diagnosis,
    type = factor(diagnosis_type_description), #TODO can use `data_source` or `condition_type_source`
    start_date = as_date(start_date),
    end_date = as_date(end_date),
    icd = diagnoses_icd10_code,
    desc = diagnosis_original_description,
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
  rename(id = diag_id, encounter_id = diag_encounter_id)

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
    splits <- lapply(splits, function(v) {
      c(v, rep(NA_character_, n - length(v)))
    })

    as_tibble(setNames(splits, cols))
  })

  bind_rows(pieces)
}

# ---- usage ----
all_diag_long <- split_expand_all_cols(
  all_diag_wide %>% filter(str_detect(diag_category, ";"))
) %>%
  mutate(
    diag_age = as.numeric(diag_age),
    diag_start_date = as.Date(diag_start_date),
    diag_end_date = as.Date(diag_end_date)
  )

plan(sequential)

all_diag <- bind_rows(
  all_diag_wide %>% filter(!str_detect(diag_category, ";")),
  all_diag_long %>%
    fill(id, diag_start_date, diag_type, diag_age, .direction = "down") %>%
    group_by(id, diag_start_date, diag_type, diag_age) %>%
    #arrange(desc(!is.na(id)), .by_group = TRUE) %>%
    # fill id + all other columns downward within the group
    fill(everything(), .direction = "down") %>%
    ungroup()
) %>%
  group_by(id, diag_start_date) %>%
  arrange(.by_group = TRUE) %>%
  mutate(
    diag_psych = grepl(psych_code, diag_icd),
    diag_mh_group = factor(case_when(
      str_detect(diag_icd, "^F2[0-9]") ~ "psychosis_non_organic",
      diag_icd %in% c("F06.0", "F06.2") ~ "psychosis_organic",
      str_detect(diag_icd, "^F1[0-9]") ~ "substance_use",
      str_detect(diag_icd, "^F3[0-9]") ~ "mood",
      str_detect(diag_icd, "^F4[0-9]") ~ "anxiety_stress_somatoform",
      str_detect(diag_icd, "^F5[0-9]") ~ "behavioral_syndromes",
      str_detect(diag_icd, "^F6[0-9]") ~ "personality",
      str_detect(diag_icd, "^F7[0-9]") ~ "intellectual_disability",
      str_detect(diag_icd, "^F8[0-9]") ~ "developmental_disorders",
      str_detect(diag_icd, "^F90") ~ "ADHD",
      str_detect(diag_icd, "^F9[1-8]") ~ "other_childhood_onset",
      diag_icd == "F99" ~ "mental_disorder_NOS",
      str_detect(diag_icd, "^F0[0-9]") ~ "organic_cognitive",
      TRUE ~ "non_mh"
    ))
  ) %>%
  ungroup()

# Inspecting interesting patient
# all_diag %>%
#   filter(id == "0x0056B6EC01B23E20A3A4BBB43AA5B7E23A727130") %>%
#   View()

psych_diag <- all_diag %>%
  filter(diag_psych)

mental_diag <- all_diag %>%
  filter(diag_chapter == "Mental, Behavioral and Neurodevelopmental disorders")

#psych_diag %>% distinct(diag_desc) %>% write_csv("exclude_psych.csv")
# ex_psych <- read_csv("exclude_psych.csv")
#
# psych_diag <- psych_diag %>%
#   filter(!(diag_desc %in% ex_psych$Column2))

summary(mental_diag)

# ---------------------------------------------------------------------------- #
## Load and Clean Admissions ---------------------------------------------------
# ---------------------------------------------------------------------------- #
p_adm <- read_parquet(
  file.path(df_path, "admissions.parquet"),
  as_data_frame = FALSE
)

p_adm %>%
  collect() %>%
  glimpse()

gen_adm <- p_adm %>%
  collect() %>%
  transmute(
    id = patient_id,
    encounter_id,
    start_time = admission_start_date,
    start_date = as_date(admission_start_date),
    end_date = as_date(admission_end_date),
    age = age_at_event,
    int_facility = facility,
    mh_facility = FALSE,
    reason = admissionreasondesc,
    department = department_classification_description,
    profession = department_profession_description,
    division = department_division_description,
    ref = referrer_description,
    release = release_state_description,
    # icd = diagnoses_icd10_code,
    # psych = grepl(psych_code, diagnoses_icd10_code),
  ) %>%
  rename_with(~ paste0("adm_", .x)) %>%
  rename(id = adm_id, encounter_id = adm_encounter_id)

summary(gen_adm)

p_adm_mh <- read_parquet(
  file.path(df_path, "mental_health_admissions.parquet"),
  as_data_frame = FALSE
)

p_adm_mh %>%
  collect() %>%
  glimpse()

lev_look(p_adm_mh, "first_department_classification_description")

mh_adm <- p_adm_mh %>%
  collect() %>%
  transmute(
    id = patient_id,
    encounter_id,
    start_time = admission_start_date,
    start_date = as_date(admission_start_date),
    end_date = as_date(admission_end_date),
    age = age_at_event,
    int_facility = facility,
    mh_facility = TRUE,
    reason = admissionreasondesc,
    department = first_department_classification_description,
    profession = first_department_profession_description,
    division = first_department_division_description,
    ref = referrer_description,
    release = releasedstatusdesc
  ) %>%
  rename_with(~ paste0("adm_", .x)) %>%
  rename(id = adm_id, encounter_id = adm_encounter_id)

summary(mh_adm)

all_adm <- bind_rows(gen_adm, mh_adm) %>%
  mutate(
    adm_int_facility = case_when(
      str_detect(adm_int_facility, "פסיכ.") ~ "באר שבע",
      str_detect(adm_int_facility, "המרכז לבריאות הנפש מ") ~ "מעלה הכרמל",
      TRUE ~ adm_int_facility
    )
  ) %>%
  left_join(
    facility_lkp %>% select(hebrew, adm_facility = facility_eng),
    by = c("adm_int_facility" = "hebrew")
  ) %>%
  select(-adm_int_facility)

# ---------------------------------------------------------------------------- #
## Define Index and Outcome Admissions ----------------------------------------
# ---------------------------------------------------------------------------- #
# combine diagnosis with admissions
psyc_diag_adm <- left_join(
  psych_diag %>%
    filter(diag_type %in% c("Inpatient diagnoses")) %>%
    count(id, encounter_id, diag_start_date, diag_facility, diag_mh_group) %>%
    pivot_wider(
      names_from = diag_mh_group,
      values_from = n,
      names_prefix = "diag_"
    ) %>%
    mutate(
      across(
        -c("id", "encounter_id", "diag_start_date", "diag_facility"),
        ~ !is.na(.x)
      )
    ),
  all_adm,
  by = c("id", "encounter_id", "diag_facility" = "adm_facility"),
  relationship = "many-to-many"
)

summary(psyc_diag_adm)

# find first psychiatric diagnoses
first_psych_diag <- psych_diag %>%
  group_by(id) %>%
  summarise(first_psych_date = min(diag_start_date)) %>%
  ungroup()

# first_psych_diag %>%
#   left_join(dmg %>% select(id, dmg_birth_date)) %>%
#   mutate(age = as.numeric(first_psych_date - dmg_birth_date) / 365.5) %>%
#   filter(between(year(first_psych_date), 2016, 2023),
#          between(age, 18,65)) %>%
#   summary()

end_fu_date <- as.Date("2023-10-07")

first_psych_adm <- psyc_diag_adm %>%
  left_join(first_psych_diag, by = "id") %>%
  filter(adm_start_date <= first_psych_date, adm_start_date < end_fu_date) %>%
  group_by(id) %>%
  filter(adm_start_date == min(adm_start_date)) %>%
  summarise(
    first_psych_date = min(first_psych_date),
    adm_age = min(adm_age),
    adm_start_time = min(adm_start_time),
    adm_start_date = min(adm_start_date),
    adm_end_date = max(adm_end_date),
    adm_division = factor(case_when(
      any(adm_division == "בריאות הנפש") ~ "Mental health",
      any(adm_division == "ממושכות") ~ "Prolonged",
      any(adm_division == "ילדים") ~ "Other",
      any(adm_division == "פנימית") ~ "Internal medicine",
      any(adm_division == "כירורגית") ~ "Surgery",
      any(adm_division == "נשים ויולדות") ~ "Other",
      TRUE ~ "Other"
    )),
    adm_ref = factor(case_when(
      any(adm_ref == "הוראת בד-פסיכ מ") ~ "Court",
      any(adm_ref == "הוראת אש-פסיכ מ") ~ "Court",
      any(adm_ref == "צו הסתכלות") ~ "Court",
      any(adm_ref == "משטרה") ~ "Court",
      any(adm_ref == "אושפז בהסכמה") ~ "Self admission",
      any(adm_ref == "על דעת עצמו") ~ "Self admission",
      any(adm_ref == "שרותי רווחה") ~ "Court",
      any(adm_ref == "בי\"ח אחר") ~ "Hospital",
      any(adm_ref == "מיון") ~ "ER",
      any(adm_ref == "מיון חירום") ~ "ER",
      any(adm_ref == "יחידה בבי\"ח") ~ "Hospital",
      TRUE ~ "Other"
    )),
    adm_release = factor(case_when(
      any(adm_release == "שוחרר לביתו") ~ "Discharge - home",
      any(
        adm_release == "בנגוד לשקול רפואי"
      ) ~ "Discharge - against medical advise",
      any(
        adm_release == "שחרור מנהלי בצו"
      ) ~ "Discharge - against medical advise",
      any(adm_release == "שוחרר להוסטל") ~ "Discharge - home",
      any(
        adm_release == "ועדה פסיכ' מחוזי"
      ) ~ "Discharge - against medical advise",
      any(adm_release == "בריחה") ~ "Discharge - against medical advise",
      any(
        adm_release == "עזב במהלך הטיפול"
      ) ~ "Discharge - against medical advise",
      any(adm_release == "עבר לנפרומור/נפרולייף") ~ "Transfer",
      any(adm_release == "עבר לפריטונאלית") ~ "Transfer",
      any(adm_release == "ל ב\"ח שיקומי") ~ "Transfer",
      any(adm_release == "מח שקומי ביח כללי") ~ "Transfer",
      any(adm_release == "העברה לב\"ח אחר") ~ "Transfer",
      any(adm_release == "ל ב\"ח פסיכ") ~ "Transfer",
      any(adm_release == "ל ב\"ח מח. ממושכות") ~ "Transfer",
      any(adm_release == "ממשיך בטיפול") ~ "Transfer",
      TRUE ~ "Unknown"
    )),
    diag_facility = diag_facility[1],
    diag_psychosis_non_organic = any(diag_psychosis_non_organic),
    diag_mood = any(diag_mood),
    diag_substance_use = any(diag_substance_use),
    diag_organic_cognitive = any(diag_organic_cognitive),
    diag_psychosis_non_organic = any(diag_psychosis_non_organic),
    diag_psychosis_organic = any(diag_psychosis_organic),
    .groups = "drop"
  ) %>%
  mutate(
    adm_length = as.numeric(adm_end_date - adm_start_date, units = "days"),
    .after = adm_end_date
  )

## find outcome admission ----
end_date <- read_parquet(
  file.path(df_path, "entitlement.parquet"),
  as_data_frame = FALSE
) %>%
  collect() %>%
  left_join(
    first_psych_adm %>%
      select(
        id,
        start_first_adm = adm_start_date,
        end_first_adm = adm_end_date
      ),
    by = c("patient_id" = "id")
  ) %>%
  filter(membership_end_date >= end_first_adm) %>%
  transmute(
    id = patient_id,
    membership_end_date = as.Date(membership_end_date)
  ) %>%
  distinct()

sec_psych_adm <- psyc_diag_adm %>%
  mutate(
    psych_dep = case_when(
      adm_department %in% c("נפש - ילדים", "פסיכיאטריה") ~ TRUE,
      TRUE ~ FALSE
    )
  ) %>%
  filter(psych_dep | adm_mh_facility) %>%
  left_join(
    first_psych_adm %>%
      select(id, start_first_adm = adm_start_date, end_first_adm = adm_end_date)
  ) %>%
  left_join(end_date) %>%
  filter(adm_start_date > end_first_adm, adm_start_date < end_fu_date) %>%
  filter(is.na(membership_end_date) | membership_end_date >= adm_start_date) %>%
  group_by(id) %>%
  arrange(id, adm_start_date) %>%
  transmute(
    id,
    rehosp_id = encounter_id,
    rehosp_date = adm_start_date,
    rehosp_facility = diag_facility,
    outcome_diff = as.numeric(adm_start_date - end_first_adm, units = "days")
  ) %>%
  filter(outcome_diff > 0) %>%
  slice_head(n = 1) %>%
  ungroup()

## Fix dmg dates ----
dmg_event <- read_parquet(
  file.path(df_path, "demographics_event.parquet"),
  as_data_frame = FALSE
) %>%
  collect() %>%
  left_join(
    first_psych_adm %>% select(id, adm_start_date),
    by = c("patient_id" = "id")
  ) %>%
  transmute(
    id = patient_id,
    event_date = as.Date(event_date),
    # adm_start_date,
    sector = factor(case_when(
      sector_group == "כללי" ~ "General",
      sector_group == "מגזר ערבי" ~ "Arab",
      sector_group == "אחר" ~ "Other",
      TRUE ~ "Other"
    )),
    residency = factor(case_when(
      residency_type == "ישוב לא יהודי" ~ "Non jewish",
      residency_type == "ערים גדולות" ~ "Big cities",
      residency_type == "מועצות ועיירות" ~ "Town",
      residency_type == "ערים קטנות" ~ "Small cities",
      residency_type == "קיבוצים" ~ "Kibutz",
      residency_type == "מושבים וכפרים" ~ "Villege"
    )),
    periphery = factor(case_when(
      periphery == "פריפריאלי מאוד" ~ "Very",
      periphery == "פריפריאלי" ~ "Little",
      periphery == "בינוני" ~ "Medium",
      periphery == "מרכזי" ~ "central",
      periphery == "מרכזי מאוד" ~ "Very central"
    )),
    status = factor(case_when(
      social_security_status == "מבוטל" ~ "Cancelled",
      social_security_status == "פעיל" ~ "Active",
      social_security_status == "ממתין" ~ "Waiting",
      social_security_status == "ממתין לבטו" ~ "Waiting",
      social_security_status == "מוקפא" ~ "Frozen",
      social_security_status == "ממתין מקפא" ~ "Frozen"
    )),
    diff = as.numeric(adm_start_date - event_date, units = "days")
  ) %>%
  arrange(id, event_date)

dmg_event_start <- dmg_event %>%
  filter(diff >= -90) %>%
  group_by(id) %>%
  filter(diff == min(diff)) %>%
  ungroup() %>%
  select(-event_date, -diff)

death_date <- read_parquet(
  file.path(df_path, "decease.parquet"),
  as_data_frame = FALSE
) %>%
  collect() %>%
  transmute(
    id = patient_id,
    death_date = as_date(deceased_date)
  )

## Combine cohort ----
cohort <- dmg %>%
  left_join(dmg_event_start) %>%
  right_join(first_psych_adm, by = "id") %>%
  left_join(sec_psych_adm, by = "id") %>%
  left_join(death_date) %>%
  left_join(end_date) %>%
  mutate(
    dmg_sector = ifelse(
      !is.na(sector),
      as.character(sector),
      as.character(dmg_sector)
    )
  ) %>%
  # filter(adm_start_date >= first_psych_date) %>%
  # group_by(id) %>%
  # filter(adm_start_date == min(adm_start_date)) %>%
  # distinct(id, .keep_all = TRUE) %>%
  # ungroup() %>%
  filter(
    adm_age >= 18,
    adm_age <= 65,
    year(adm_start_date) < 2024,
    year(adm_start_date) >= 2016
  ) %>%
  distinct(id, .keep_all = TRUE) %>%
  mutate(
    outcome_date = pmin(
      rehosp_date,
      death_date,
      end_fu_date,
      membership_end_date,
      na.rm = TRUE
    ),
    outcome_fac = factor(case_when(
      !is.na(rehosp_date) & rehosp_date == outcome_date ~ "rehospitalization",
      !is.na(death_date) & death_date == outcome_date ~ "censored - death",
      end_fu_date == outcome_date ~ "censored - end of study",
      membership_end_date == outcome_date ~ "censored - left CHS"
    )),
    outcome = case_when(
      !is.na(rehosp_date) & rehosp_date == outcome_date ~ 1,
      TRUE ~ 0
    ),
    outcome_diff = as.numeric(outcome_date - adm_end_date, units = "days")
  ) %>%
  rename(
    dmg_residency = residency,
    dmg_periphery = periphery,
    dmg_status = status
  ) %>%
  select(-first_psych_date, -sector)

# ============================================================================ #
# Feature Engineering ----------------------------------------------------------
# ============================================================================ #
co_mor_years <- 2

# ---------------------------------------------------------------------------- #
## Prepare Prior Diagnoses / Comorbidities ------------------------------------
# ---------------------------------------------------------------------------- #
past_diag_other <- all_diag %>%
  filter(id %in% cohort$id) %>%
  transmute(
    id,
    start_date = diag_start_date,
    diag = diag_chapter,
    diff = as.numeric(cohort$adm_start_date[match(id, cohort$id)] - start_date)
  ) %>%
  filter(
    between(diff, 1, 364 * co_mor_years),
    diag != "Mental, Behavioral and Neurodevelopmental disorders"
  ) %>%
  group_by(id, diag) %>%
  summarise(n = n(), time = min(diff), .groups = "drop") %>%
  pivot_wider(
    id_cols = id,
    values_from = c(time), #n,
    names_from = diag,
    names_glue = "past_diag_{.value}_{diag}"
  ) %>%
  janitor::clean_names()

past_diag_mh <- mental_diag %>%
  filter(id %in% cohort$id) %>%
  transmute(
    id,
    start_date = diag_start_date,
    diag = diag_mh_group,
    diff = as.numeric(cohort$adm_start_date[match(id, cohort$id)] - start_date)
  ) %>%
  filter(diff > 1) %>%
  group_by(id, diag) %>%
  summarise(n = n(), time = min(diff), .groups = "drop") %>%
  pivot_wider(
    id_cols = id,
    values_from = c(time), #n,
    names_from = diag,
    names_glue = "past_diag_{.value}_{diag}"
  ) %>%
  janitor::clean_names()


cohort <- cohort %>%
  left_join(past_diag_other, by = "id") %>%
  left_join(past_diag_mh, by = "id") %>%
  mutate(
    across(starts_with("past_diag_time"), ~ replace_na(.x, -9))
  ) #%>%
# mutate(
#   across(starts_with("past_diag_"),
#          ~ replace_na(.x, 0))
# )

# ---------------------------------------------------------------------------- #
## Summarize Emergency Department Visits --------------------------------------
# ---------------------------------------------------------------------------- #
### ED visits ----
# Read & pre-process
er_visits <- read_parquet(file.path(df_path, "ed_visits.parquet")) %>%
  filter(patient_id %in% cohort$id) %>%
  collect() %>%
  mutate(
    start_date = as_date(start_date),
    psych = str_detect(diagnoses_icd10_code, psych_code),
    diff = as.numeric(
      cohort$adm_start_date[match(patient_id, cohort$id)] - start_date
    )
  ) %>%
  filter(between(diff, 1, 364 * co_mor_years)) %>%
  # map Hebrew → English using simple joins
  left_join(dept_lkp, by = c("department" = "hebrew")) %>%
  left_join(ref_lkp, by = c("referrer_description" = "hebrew")) %>%
  left_join(
    facility_lkp %>% select(hebrew, facility_eng),
    by = c("facility" = "hebrew")
  ) %>%
  transmute(
    id = patient_id,
    # window = factor(case_when(
    #   diff <= 30 ~ "30d",
    #   diff <= 182 ~ "6m",
    #   TRUE ~ "1y"
    # )),
    start_date,
    psych,
    facility = factor(facility_eng),
    department = factor(department.y),
    ref = factor(referrer)
  )

### Mental health ED visits ----
# Read & pre-process
er_mh_visits <- read_parquet(
  file.path(df_path, "mental_health_ed_visits.parquet"),
  as_data_frame = FALSE
) %>%
  filter(patient_id %in% cohort$id) %>%
  collect() %>%
  mutate(
    start_date = as_date(start_date),
    psych = str_detect(diagnoses_icd10_code, psych_code),
    diff = as.numeric(
      cohort$adm_start_date[match(patient_id, cohort$id)] - start_date
    )
  ) %>%
  filter(between(diff, 1, 364 * co_mor_years)) %>%
  # map Hebrew → English using simple joins
  left_join(dept_lkp, by = c("department" = "hebrew")) %>%
  left_join(ref_lkp, by = c("referrer_description" = "hebrew")) %>%
  left_join(
    facility_lkp %>% select(hebrew, facility_eng),
    by = c("facility" = "hebrew")
  ) %>%
  transmute(
    id = patient_id,
    # window = factor(case_when(
    #   diff <= 30 ~ "30d",
    #   diff <= 182 ~ "6m",
    #   TRUE ~ "1y"
    # )),
    start_date,
    psych = ifelse(is.na(psych), FALSE, psych),
    facility = factor(facility_eng),
    department = factor(department.y),
    ref = factor(referrer)
  )

cohort <- cohort %>%
  left_join(
    er_visits %>%
      group_by(id) %>%
      summarise(er_n = n(), er_diff_fac = length(unique(facility)))
  ) %>%
  left_join(
    er_mh_visits %>%
      group_by(id) %>%
      summarise(er_mh_n = n(), er_mh_diff_fac = length(unique(facility)))
  ) %>%
  mutate(
    across(starts_with("er_"), ~ replace_na(.x, 0))
  )


# ---------------------------------------------------------------------------- #
## Summarize Clinic and Outpatient Visits -------------------------------------
# ---------------------------------------------------------------------------- #
### Mental health clinic visits ----
mh_visits <- read_parquet(
  file.path(df_path, "mental_health_visits.parquet"),
  as_data_frame = FALSE
) %>%
  filter(patient_id %in% cohort$id) %>%
  collect() %>%
  mutate(
    visit_date = as_date(visit_date),
    diff = as.numeric(
      cohort$adm_start_date[match(patient_id, cohort$id)] - visit_date
    )
  ) %>%
  filter(between(diff, 1, 364 * co_mor_years)) %>%
  left_join(visit_prof_lkp, by = c("visit_profession" = "hebrew")) %>%
  left_join(visit_type_lkp, by = c("visit_profession_type" = "hebrew")) %>%
  transmute(
    id = patient_id,
    # window = factor(case_when(
    #   diff <= 30 ~ "30d",
    #   diff <= 182 ~ "6m",
    #   TRUE ~ "1y"
    # )),
    visit_date,
    visit_prof = factor(visit_prof),
    visit_type = factor(visit_type),
    visit_present = factor(case_when(
      encountercode_patient_presence == "ביקור בנוכחות המטופל" ~ "Present",
      encountercode_patient_presence == "ביקור בהיעדר מטופל" ~ "not present",
      TRUE ~ "Unknown"
    )),
    visit_home = factor(case_when(
      encountercode_home_visit == "ביקור בית" ~ "Home",
      encountercode_home_visit == "ביקור במתקן רפואי" ~ "Medical facility",
      TRUE ~ "Unknown"
    ))
  )

### Clinic visits ----
gen_visits <- read_parquet(
  file.path(df_path, "visits.parquet"),
  as_data_frame = FALSE
) %>%
  filter(patient_id %in% cohort$id) %>%
  collect() %>%
  mutate(
    visit_date = as_date(visit_date),
    diff = as.numeric(
      cohort$adm_start_date[match(patient_id, cohort$id)] - visit_date
    )
  ) %>%
  filter(between(diff, 1, 364 * co_mor_years)) %>%
  left_join(visit_prof_lkp, by = c("visit_profession" = "hebrew")) %>%
  left_join(visit_type_lkp, by = c("visit_profession_type" = "hebrew")) %>%
  transmute(
    id = patient_id,
    # window = factor(case_when(
    #   diff <= 30 ~ "30d",
    #   diff <= 182 ~ "6m",
    #   TRUE ~ "1y"
    # )),
    visit_date,
    visit_prof = factor(visit_prof),
    visit_type = factor(visit_type),
    visit_present = factor(case_when(
      encountercode_patient_presence == "ביקור בנוכחות המטופל" ~ "Present",
      encountercode_patient_presence == "ביקור בהיעדר מטופל" ~ "not present",
      TRUE ~ "Unknown"
    )),
    visit_home = factor(case_when(
      encountercode_home_visit == "ביקור בית" ~ "Home",
      encountercode_home_visit == "ביקור במתקן רפואי" ~ "Medical facility",
      TRUE ~ "Unknown"
    ))
  )

### Para visits ----
para_visits <- read_parquet(
  file.path(df_path, "visits_para.parquet"),
  as_data_frame = FALSE
) %>%
  filter(patient_id %in% cohort$id) %>%
  collect() %>%
  mutate(
    visit_date = as_date(visit_date),
    diff = as.numeric(
      cohort$adm_start_date[match(patient_id, cohort$id)] - visit_date
    )
  ) %>%
  filter(between(diff, 1, 364 * co_mor_years)) %>%
  left_join(visit_prof_lkp, by = c("visit_profession" = "hebrew")) %>%
  left_join(visit_type_lkp, by = c("visit_profession_type" = "hebrew")) %>%
  transmute(
    id = patient_id,
    # window = factor(case_when(
    #   diff <= 30 ~ "30d",
    #   diff <= 182 ~ "6m",
    #   TRUE ~ "1y"
    # )),
    visit_date,
    visit_prof = factor(visit_prof),
    visit_type = factor(visit_type),
    visit_present = factor(case_when(
      encountercode_patient_presence == "ביקור בנוכחות המטופל" ~ "Present",
      encountercode_patient_presence == "ביקור בהיעדר מטופל" ~ "not present",
      TRUE ~ "Unknown"
    )),
    visit_home = factor(case_when(
      encountercode_home_visit == "ביקור בית" ~ "Home",
      encountercode_home_visit == "ביקור במתקן רפואי" ~ "Medical facility",
      TRUE ~ "Unknown"
    ))
  )

### outpatient visits ----
out_visits <- read_parquet(
  file.path(df_path, "outpatient_clinic_visits.parquet"),
  as_data_frame = FALSE
) %>%
  collect() %>%
  transmute(
    id = patient_id,
    visit_date = as.Date(start_date),
    visit_prof = department,
    visit_type = "Outpatient clinics",
    visit_home = "Medical facility"
  )

all_visits <- bind_rows(gen_visits, mh_visits, para_visits, out_visits)

cohort <- cohort %>%
  left_join(count_to_wide(all_visits, visit_type, "visit_type_")) %>% #, TRUE
  mutate(
    across(starts_with("visit_"), ~ replace_na(.x, 0))
  )

# ---------------------------------------------------------------------------- #
## Create Laboratory Features --------------------------------------------------
# ---------------------------------------------------------------------------- #
# labs_res <- read_parquet(file.path(df_path, "lab_results.parquet"),
#                          as_data_frame = FALSE)  %>%
#   filter(patient_id %in% cohort$id) %>%
#   collect() %>%
#   mutate(
#     result_date     = as_date(result_date),
#     diff           = as.numeric(cohort$adm_start_date[match(patient_id, cohort$id)] - result_date)
#   ) %>%
#   filter(between(diff, 1, 364*co_mor_years)) %>%
#   create_lab_features() %>%
#   rename_with(~ paste0("labs_", .x),
#               starts_with("val")) %>%
#   rename_with(~ paste0("labs_", .x),
#               starts_with("flag")) %>%
#   rename_with(~ paste0("labs_", .x),
#               starts_with("time"))
#
# labs_hosp_res <- read_parquet(file.path(df_path, "lab_results.parquet"),
#                               as_data_frame = FALSE)  %>%
#   filter(patient_id %in% cohort$id) %>%
#   collect() %>%
#   mutate(
#     result_date     = as_date(result_date),
#     diff      = as.numeric(result_date - cohort$adm_start_date[match(patient_id, cohort$id)]),
#     diff_end        = as.numeric(cohort$adm_end_date[match(patient_id, cohort$id)] - result_date)
#   ) %>%
#   filter(diff >= 0,
#          diff_end >= 0) %>%
#   create_lab_features() %>%
#   rename_with(~ paste0("labs_hosp_", .x),
#               starts_with("val")) %>%
#   rename_with(~ paste0("labs_hosp_", .x),
#               starts_with("flag")) %>%
#   rename_with(~ paste0("labs_hosp_", .x),
#               starts_with("time"))
labs_res <- read_parquet(
  file.path(df_path, "lab_results.parquet"),
  as_data_frame = FALSE
) %>%
  filter(patient_id %in% cohort$id) %>%
  collect() %>%
  mutate(
    result_date = as_date(result_date),
    diff = as.numeric(
      cohort$adm_start_date[match(patient_id, cohort$id)] - result_date
    )
  ) %>%
  filter(between(diff, 1, 364 * co_mor_years)) %>%
  create_lab_features() %>%
  mutate_if(is.numeric, ~ ifelse(.x == -9, NA, .x)) %>%
  mutate(
    labs_time = pmin(!!!select(., contains("time")), na.rm = TRUE),
    labs_time = if_else(is.infinite(labs_time), NA_real_, labs_time)
  ) %>%
  rename_with(~ paste0("labs_", .x), starts_with("val")) %>%
  select(-contains("time_"), -contains("flag"))

labs_hosp_res <- read_parquet(
  file.path(df_path, "lab_results.parquet"),
  as_data_frame = FALSE
) %>%
  filter(patient_id %in% cohort$id) %>%
  collect() %>%
  mutate(
    result_date = as_date(result_date),
    diff = as.numeric(
      result_date - cohort$adm_start_date[match(patient_id, cohort$id)]
    ),
    diff_end = as.numeric(
      cohort$adm_end_date[match(patient_id, cohort$id)] - result_date
    )
  ) %>%
  filter(diff >= 0, diff_end >= 0) %>%
  create_lab_features() %>%
  mutate_if(is.numeric, ~ ifelse(.x == -9, NA, .x)) %>%
  mutate(
    labs_hosp_time = pmin(!!!select(., contains("time")), na.rm = TRUE),
    labs_hosp_time = if_else(
      is.infinite(labs_hosp_time),
      NA_real_,
      labs_hosp_time
    )
  ) %>%
  rename_with(~ paste0("labs_hosp_", .x), starts_with("val")) %>%
  select(-contains("time_"), -contains("flag"))


cohort <- cohort %>%
  left_join(labs_res, by = c("id" = "patient_id")) %>%
  left_join(labs_hosp_res, by = c("id" = "patient_id")) %>%
  mutate(
    across(starts_with("labs_"), ~ replace_na(.x, -9))
  )

# ---------------------------------------------------------------------------- #
## Create Pathology Features ---------------------------------------------------
# ---------------------------------------------------------------------------- #
pathology <- read_parquet(
  file.path(df_path, "lab_results_pathology.parquet"),
  as_data_frame = FALSE
) %>%
  filter(patient_id %in% cohort$id) %>%
  collect() %>%
  mutate(
    collection_date = as_date(collection_date),
    diff = as.numeric(
      cohort$adm_start_date[match(patient_id, cohort$id)] - collection_date
    )
  ) %>%
  filter(between(diff, 1, 364 * co_mor_years)) %>%
  transmute(
    id = patient_id,
    type = factor(
      case_when(
        lab_type == "ציטולוגיה" ~ "Cytology",
        lab_type == "פתולוגיה" ~ "Pathology",
      )
    ),
    result = factor(
      case_when(
        result_as_string == "ממאיר" ~ "Malignant",
        result_as_string == "שפיר" ~ "Benign",
        result_as_string == "לא ידוע" ~ "NA",
        result_as_string == "no result" ~ "NA"
      )
    )
  )

cohort <- cohort %>%
  left_join(count_to_wide(pathology, type, "path_count_")) %>%
  # left_join(count_to_wide(pathology, result, "path_") %>%
  #             select(id, path_malignant)) %>%
  mutate(
    across(starts_with("path_count_"), ~ replace_na(.x, 0))
  )
# ) %>%
# mutate(path_malignant = factor(case_when(
#   path_malignant > 0 ~ "Malignant",
#   path_malignant == 0 ~ "Benign",
#   TRUE ~ "Not-taken"
# )))

# ---------------------------------------------------------------------------- #
## Create Medication Features --------------------------------------------------
# ---------------------------------------------------------------------------- #
### Inpatient medications ----
in_med <- read_parquet(
  file.path(df_path, "inpatient_medications.parquet"),
  as_data_frame = FALSE
) %>%
  filter(patient_id %in% cohort$id) %>%
  collect() %>%
  transmute(
    id = patient_id,
    date_dispensed = as_date(medication_date),
    diff = as.numeric(
      cohort$adm_start_date[match(patient_id, cohort$id)] - date_dispensed
    ),
    atc1_txt = anatomical_main_group_atc1,
    atc3_txt = pharmacological_subgroup_atc3,
    atc5 = substance_atc5
  ) %>%
  filter(between(diff, 1, 364 * co_mor_years)) %>%
  mutate(
    # window = factor(case_when(
    #   diff <= 30 ~ "30d",
    #   diff <= 182 ~ "6m",
    #   TRUE ~ "1y"
    # )),
    is_N = str_detect(atc1_txt %||% "", "\\(N\\)"),
    src = if_else(is_N, atc3_txt, atc1_txt),
    src = str_replace_all(src %||% "", "\\s*;\\s*", ";")
  ) %>%
  separate_rows(src, sep = ";", convert = FALSE) %>%
  mutate(src = str_trim(src)) %>%
  mutate(
    code = str_remove_all(
      str_extract(src, "\\(([A-Z]\\d{0,2}[A-Z]?)\\)"),
      "[()]"
    ),
    atc1_letter = substr(code, 1, 1)
  )

in_hosp_med <- read_parquet(
  file.path(df_path, "inpatient_medications.parquet"),
  as_data_frame = FALSE
) %>%
  filter(patient_id %in% cohort$id) %>%
  collect() %>%
  transmute(
    id = patient_id,
    date_dispensed = as_date(medication_date),
    diff_start = as.numeric(
      date_dispensed - cohort$adm_start_date[match(patient_id, cohort$id)]
    ),
    diff_end = as.numeric(
      cohort$adm_end_date[match(patient_id, cohort$id)] - date_dispensed
    ),
    atc1_txt = anatomical_main_group_atc1,
    atc3_txt = pharmacological_subgroup_atc3,
    atc5 = substance_atc5
  ) %>%
  filter(diff_start >= 0, diff_end >= 0) %>%
  mutate(
    is_N = str_detect(atc1_txt %||% "", "\\(N\\)"),
    src = if_else(is_N, atc3_txt, atc1_txt),
    src = str_replace_all(src %||% "", "\\s*;\\s*", ";")
  ) %>%
  separate_rows(src, sep = ";", convert = FALSE) %>%
  mutate(src = str_trim(src)) %>%
  mutate(
    code = str_remove_all(
      str_extract(src, "\\(([A-Z]\\d{0,2}[A-Z]?)\\)"),
      "[()]"
    ),
    atc1_letter = substr(code, 1, 1)
  )

### Post hospitalization meds ----

drug_class <- read_csv("drug_class.csv", show_col_types = FALSE) %>%
  janitor::clean_names() %>%
  mutate(atc5 = str_remove_all(drug_code, "\xa0"))


first_gen <- drug_class %>%
  filter(generation == 1) %>%
  pull(atc5)

sec_gen <- drug_class %>%
  filter(generation == 2) %>%
  pull(atc5)

after_in_med <- read_parquet(
  file.path(df_path, "inpatient_medications.parquet"),
  as_data_frame = FALSE
) %>%
  filter(patient_id %in% cohort$id, str_detect(mapped_atc5_code, "^N05")) %>%
  collect() %>%
  transmute(
    id = patient_id,
    #adm_end = cohort$adm_end_date[match(patient_id, cohort$id)],
    date_dispensed = as_date(medication_date),
    diff = as.numeric(
      cohort$adm_end_date[match(patient_id, cohort$id)] - date_dispensed
    ),
    name = substance_atc5,
    atc5 = mapped_atc5_code,
    form
  ) %>%
  filter(between(diff, -30, 0)) %>%
  separate_rows(c(name, atc5), sep = ";", convert = FALSE) %>%
  mutate(atc5 = str_trim(atc5), name = str_remove(name, "\\s*\\([^)]*\\)"))

after_out_med <- read_parquet(
  file.path(df_path, "medication.parquet"),
  as_data_frame = FALSE
) %>%
  filter(patient_id %in% cohort$id, str_detect(mapped_atc5_code, "^N05")) %>%
  collect() %>%
  transmute(
    id = patient_id,
    #adm_end = cohort$adm_end_date[match(patient_id, cohort$id)],
    date_dispensed = as_date(date_dispensed),
    diff = as.numeric(
      cohort$adm_end_date[match(patient_id, cohort$id)] - date_dispensed
    ),
    name = substance_atc5,
    atc5 = mapped_atc5_code,
    form
  ) %>%
  filter(between(diff, -30, 0)) %>%
  separate_rows(c(name, atc5), sep = ";", convert = FALSE) %>%
  mutate(atc5 = str_trim(atc5), name = str_remove(name, "\\s*\\([^)]*\\)"))

post_med <- bind_rows(after_in_med, after_out_med) %>%
  filter(str_detect(atc5, "^N05A") & !atc5 %in% c("N05AN01", "N05AB04")) %>%
  mutate(
    drug_group = case_when(
      str_detect(atc5, "^N05AH02") ~ "clozapine",
      str_detect(atc5, "^N05AA") ~ " Phenothiazines with aliphatic side-chain",
      str_detect(atc5, "^N05AB") ~ " Phenothiazines with piperazine structure",
      str_detect(atc5, "^N05AC") ~ "Phenothiazines with piperidine structure",
      str_detect(atc5, "^N05AD") ~ " Butyrophenone derivatives",
      str_detect(atc5, "^N05AE") ~ "Indole derivatives",
      str_detect(atc5, "^N05AF") ~ " Thioxanthene derivatives",
      str_detect(atc5, "^N05AG") ~ "Diphenylbutylpiperidine derivatives",
      str_detect(
        atc5,
        "^N05AH"
      ) ~ " Diazepines, oxazepines, thiazepines and oxepines",
      str_detect(atc5, "^N05AL") ~ "Benzamides",
      str_detect(atc5, "^N05AX") ~ "Other antipsychotics",
      TRUE ~ "other"
    ),
    first_gen = atc5 %in% first_gen,
    sec_gen = atc5 %in% sec_gen,
    inj = form %in% c("INJ", "VIA", "INF")
  )

post_hosp_med <- count_to_wide(post_med, drug_group, "med_post_hosp_")

post_hosp_med_sum <- post_med %>%
  group_by(id) %>%
  summarize(
    # med_post_hosp_risperidone = as.integer(any(drug_group == "risperidone")),
    # med_post_hosp_olanzapine = as.integer(any(drug_group == "olanzapine")),
    # med_post_hosp_quetiapine = as.integer(any(drug_group == "quetiapine")),
    # med_post_hosp_aripiprazole = as.integer(any(drug_group == "aripiprazole")),
    # med_post_hosp_haloperidol = as.integer(any(drug_group == "haloperidol")),
    # med_post_hosp_clozapine = as.integer(any(drug_group == "clozapine")),
    # med_post_hosp_other = as.integer(any(drug_group == "other")),
    med_post_hosp_fga = as.integer(any(first_gen)),
    med_post_hosp_sga = as.integer(any(sec_gen)),
    med_post_hosp_n_antipsychotics = n_distinct(atc5),
    med_post_hosp_n_inj = sum(inj),
    .groups = "drop"
  )

### Outpatient medications ----
out_med <- read_parquet(
  file.path(df_path, "medication.parquet"),
  as_data_frame = FALSE
) %>%
  filter(patient_id %in% cohort$id) %>%
  collect() %>%
  transmute(
    id = patient_id,
    date_dispensed = as_date(date_dispensed),
    diff = as.numeric(
      cohort$adm_start_date[match(patient_id, cohort$id)] - date_dispensed
    ),
    atc1_txt = anatomical_main_group_atc1,
    atc3_txt = pharmacological_subgroup_atc3,
    atc5 = substance_atc5
  ) %>%
  filter(between(diff, 1, 364 * co_mor_years)) %>%
  mutate(
    # window = factor(case_when(
    #   diff <= 30 ~ "30d",
    #   diff <= 182 ~ "6m",
    #   TRUE ~ "1y"
    # )),
    is_N = str_detect(atc1_txt %||% "", "\\(N\\)"),
    src = if_else(is_N, atc3_txt, atc1_txt),
    src = str_replace_all(src %||% "", "\\s*;\\s*", ";")
  ) %>%
  separate_rows(src, sep = ";", convert = FALSE) %>%
  mutate(src = str_trim(src)) %>%
  mutate(
    code = str_remove_all(
      str_extract(src, "\\(([A-Z]\\d{0,2}[A-Z]?)\\)"),
      "[()]"
    ),
    atc1_letter = substr(code, 1, 1)
  )

### Filter N meds ----
min_n <- 800
keep_N_codes <- bind_rows(out_med, in_med) %>%
  filter(is_N, nchar(code) >= 3) %>%
  count(code, sort = TRUE) %>%
  filter(n >= min_n) %>%
  pull(code)

in_med_long <- in_med %>%
  left_join(atc_dict, by = "atc1_letter") %>%
  mutate(
    final_atc = case_when(
      is_N & code %in% keep_N_codes ~ src, # keep the ATC3 name (e.g., "antidepressants (N06A)")
      is_N ~ "Other N", # rare N codes collapsed
      TRUE ~ coalesce(atc1_name, "various (V)") # ATC1 name by letter
    )
  ) %>%
  mutate(final_atc = str_trim(str_remove(final_atc, "\\s*\\([^)]*\\)")))

in_hosp_med_long <- in_hosp_med %>%
  left_join(atc_dict, by = "atc1_letter") %>%
  mutate(
    final_atc = case_when(
      is_N & code %in% keep_N_codes ~ src, # keep the ATC3 name (e.g., "antidepressants (N06A)")
      is_N ~ "Other N", # rare N codes collapsed
      TRUE ~ coalesce(atc1_name, "various (V)") # ATC1 name by letter
    )
  ) %>%
  mutate(final_atc = str_trim(str_remove(final_atc, "\\s*\\([^)]*\\)")))

out_med_long <- out_med %>%
  left_join(atc_dict, by = "atc1_letter") %>%
  mutate(
    final_atc = case_when(
      is_N & code %in% keep_N_codes ~ src, # keep the ATC3 name (e.g., "antidepressants (N06A)")
      is_N ~ "Other N", # rare N codes collapsed
      TRUE ~ coalesce(atc1_name, "various (V)") # ATC1 name by letter
    )
  ) %>%
  mutate(final_atc = str_trim(str_remove(final_atc, "\\s*\\([^)]*\\)")))

med_cols <- post_hosp_med %>%
  select(-id) %>%
  colnames()

cohort <- cohort %>%
  left_join(
    out_med_long %>%
      group_by(id, final_atc) %>%
      summarise(
        #n = n(),
        time = min(diff),
        .groups = "drop"
      ) %>%
      pivot_wider(
        names_from = final_atc,
        values_from = c(time), #n,
        names_glue = "med_out_{.value}_{final_atc}"
      ) %>%
      janitor::clean_names()
  ) %>% #, TRUE
  left_join(count_to_wide(in_hosp_med_long, final_atc, "med_in_hosp_")) %>%
  left_join(post_hosp_med) %>%
  left_join(post_hosp_med_sum) %>%
  mutate(
    med_post_hosp_none = if_else(if_all(all_of(med_cols), is.na), 1L, 0L)
  ) %>%
  mutate(
    across(starts_with("med_out_time"), ~ replace_na(.x, -9))
  ) %>%
  mutate(
    across(starts_with("med_"), ~ replace_na(.x, 0))
  )

# ---------------------------------------------------------------------------- #
## Create Imaging Features -----------------------------------------------------
# ---------------------------------------------------------------------------- #
#TODO devide by body part
xr_ex <- read_parquet(
  file.path(df_path, "imaging_external.parquet"),
  as_data_frame = FALSE
) %>%
  filter(patient_id %in% cohort$id) %>%
  collect() %>%
  transmute(
    id = patient_id,
    study_date = as_date(study_date),
    diff = as.numeric(
      cohort$adm_start_date[match(patient_id, cohort$id)] - study_date
    ),
    type = case_when(
      imaging_type == "רנטגן-צילום" ~ "Xray",
      imaging_type == "US אחר" ~ "US",
      imaging_type == "ממוגרפיה" ~ "MG",
      imaging_type == "מיפוי לב" ~ "NM_C",
      imaging_type == "שאר מיפויים" ~ "NM",
      imaging_type == "US נשים ויילוד" ~ "US_W",
      imaging_type == "רנטגן-שיקוף" ~ "RF",
      TRUE ~ imaging_type
    )
  ) %>%
  filter(between(diff, 1, 364 * co_mor_years)) # %>%
# mutate(    window = factor(case_when(
#   diff <= 30 ~ "30d",
#   diff <= 182 ~ "6m",
#   TRUE ~ "1y"
# )))

xr_mor <- read_parquet(
  file.path(df_path, "imaging_mor.parquet"),
  as_data_frame = FALSE
) %>%
  filter(patient_id %in% cohort$id) %>%
  collect() %>%
  transmute(
    id = patient_id,
    study_date = as_date(study_date),
    diff = as.numeric(
      cohort$adm_start_date[match(patient_id, cohort$id)] - study_date
    ),
    type = case_when(
      str_detect(studytype, regex("^CT", ignore_case = TRUE)) ~ "CT",
      str_detect(studytype, regex("^MR", ignore_case = TRUE)) ~ "MRI",
      str_detect(studytype, regex("^SR", ignore_case = TRUE)) ~ "MRI",
      str_detect(studytype, regex("^US", ignore_case = TRUE)) ~ "US",
      str_detect(studytype, regex("^ECGCT", ignore_case = TRUE)) ~ "US_C",
      str_detect(studytype, regex("MG", ignore_case = TRUE)) ~ "MG",
      str_detect(studytype, regex("^OT", ignore_case = TRUE)) ~ "DXA",
      TRUE ~ studytype
    )
  ) %>%
  filter(between(diff, 1, 364 * co_mor_years)) #%>%
# mutate(    window = factor(case_when(
#   diff <= 30 ~ "30d",
#   diff <= 182 ~ "6m",
#   TRUE ~ "1y"
# )))

xr_dicom <- read_parquet(
  file.path(df_path, "imaging_with_dicom.parquet"),
  as_data_frame = FALSE
) %>%
  filter(
    patient_id %in% cohort$id,
    !str_detect(devicetypedesc, regex("OT", ignore_case = TRUE)),
    !str_detect(devicetypedesc, regex("אור גלוי", ignore_case = TRUE))
  ) %>%
  collect() %>%
  transmute(
    id = patient_id,
    study_date = as_date(imaging_start_date),
    diff = as.numeric(
      cohort$adm_start_date[match(patient_id, cohort$id)] - study_date
    ),
    bodypart = factor(bodypartdesc),
    type = case_when(
      str_detect(devicetypedesc, regex("CT", ignore_case = TRUE)) ~ "CT",
      str_detect(devicetypedesc, regex("CR", ignore_case = TRUE)) ~ "Xray",
      str_detect(devicetypedesc, regex("MR", ignore_case = TRUE)) ~ "MRI",
      str_detect(devicetypedesc, regex("USW", ignore_case = TRUE)) ~ "US_W",
      str_detect(devicetypedesc, regex("US", ignore_case = TRUE)) ~ "US",
      str_detect(devicetypedesc, regex("USC", ignore_case = TRUE)) ~ "US_C",
      str_detect(devicetypedesc, regex("MG", ignore_case = TRUE)) ~ "MG",
      str_detect(devicetypedesc, regex("BMD", ignore_case = TRUE)) ~ "DXA",
      str_detect(devicetypedesc, regex("XA", ignore_case = TRUE)) ~ "XA",
      str_detect(devicetypedesc, regex("RF", ignore_case = TRUE)) ~ "RF",
      str_detect(devicetypedesc, regex("NM", ignore_case = TRUE)) &
        str_detect(
          servicecodedesc,
          regex("CARD|מיפוי לב", ignore_case = TRUE)
        ) ~ "NM_C",
      str_detect(devicetypedesc, regex("NM", ignore_case = TRUE)) ~ "NM",
      str_detect(devicetypedesc, regex("OP", ignore_case = TRUE)) ~ "OP",
      TRUE ~ devicetypedesc
    )
  ) %>%
  filter(between(diff, 1, 364 * co_mor_years)) # %>%
# mutate(    window = factor(case_when(
#   diff <= 30 ~ "30d",
#   diff <= 182 ~ "6m",
#   TRUE ~ "1y"
# )))

xr_inpatient <- read_parquet(
  file.path(df_path, "imaging_with_dicom.parquet"),
  as_data_frame = FALSE
) %>%
  filter(
    patient_id %in% cohort$id,
    !str_detect(devicetypedesc, regex("OT", ignore_case = TRUE)),
    !str_detect(devicetypedesc, regex("אור גלוי", ignore_case = TRUE))
  ) %>%
  collect() %>%
  transmute(
    id = patient_id,
    study_date = as_date(imaging_start_date),
    diff_start = as.numeric(
      study_date - cohort$adm_start_date[match(patient_id, cohort$id)]
    ),
    diff_end = as.numeric(
      cohort$adm_end_date[match(patient_id, cohort$id)] - study_date
    ),
    bodypart = factor(bodypartdesc),
    type = case_when(
      str_detect(devicetypedesc, regex("CT", ignore_case = TRUE)) ~ "CT",
      str_detect(devicetypedesc, regex("CR", ignore_case = TRUE)) ~ "Xray",
      str_detect(devicetypedesc, regex("MR", ignore_case = TRUE)) ~ "MRI",
      str_detect(devicetypedesc, regex("USW", ignore_case = TRUE)) ~ "US_W",
      str_detect(devicetypedesc, regex("US", ignore_case = TRUE)) ~ "US",
      str_detect(devicetypedesc, regex("USC", ignore_case = TRUE)) ~ "US_C",
      str_detect(devicetypedesc, regex("MG", ignore_case = TRUE)) ~ "MG",
      str_detect(devicetypedesc, regex("BMD", ignore_case = TRUE)) ~ "DXA",
      str_detect(devicetypedesc, regex("XA", ignore_case = TRUE)) ~ "XA",
      str_detect(devicetypedesc, regex("RF", ignore_case = TRUE)) ~ "RF",
      str_detect(devicetypedesc, regex("NM", ignore_case = TRUE)) &
        str_detect(
          servicecodedesc,
          regex("CARD|מיפוי לב", ignore_case = TRUE)
        ) ~ "NM_C",
      str_detect(devicetypedesc, regex("NM", ignore_case = TRUE)) ~ "NM",
      str_detect(devicetypedesc, regex("OP", ignore_case = TRUE)) ~ "OP",
      TRUE ~ devicetypedesc
    )
  ) %>%
  filter(diff_start >= 0, diff_end >= 0)

cohort <- cohort %>%
  #left_join(count_to_wide(bind_rows(xr_ex, xr_mor, xr_dicom), type, "img_out_")) %>% #, TRUE
  left_join(count_to_wide(xr_dicom, bodypart, "img_out_")) %>% #, TRUE
  # left_join(count_to_wide(xr_inpatient, type, "img_in_")) %>%
  left_join(count_to_wide(xr_inpatient, bodypart, "img_in_")) %>%
  mutate(
    across(starts_with("img_"), ~ replace_na(.x, 0))
  )

# ============================================================================ #
# Cohort Finalization ----------------------------------------------------------
# ============================================================================ #

# ---------------------------------------------------------------------------- #
## Standardize Admission Fields ------------------------------------------------
# ---------------------------------------------------------------------------- #
adms <- cohort %>%
  transmute(
    id,
    adms_age = adm_age,
    adms_dow = wday(adm_start_date, label = TRUE, locale = "En-us"),
    adms_time = hour(adm_start_time),
    adms_month = month(adm_start_time),
    adms_year = year(adm_start_time),
    adms_department = factor(adm_division),
    adms_ref = adm_ref,
    adms_release = adm_release,
    adms_length = adm_length
  )


# ---------------------------------------------------------------------------- #
## Create Final Analysis Cohort ------------------------------------------------
# ---------------------------------------------------------------------------- #
cohort <- cohort %>%
  left_join(adms) %>%
  filter(
    outcome_diff > 0 #,
    #  id %in% chs_id
  ) %>%
  mutate(
    time = as.numeric(outcome_diff), #-29
    event = as.integer(outcome),
  ) %>% # Ensure correct outcome reference level
  select(
    -membership_end_date,
    -starts_with("adm_"),
    -starts_with("rehosp_"),
    #    -starts_with("outcome"),
    -starts_with("encounter_"),
    -starts_with("death_")
  )

# ---------------------------------------------------------------------------- #
## Save Outputs ----------------------------------------------------------------
# ---------------------------------------------------------------------------- #
dir.create("data", recursive = TRUE, showWarnings = FALSE)
save(cohort, file = "data/cohort.RData")
