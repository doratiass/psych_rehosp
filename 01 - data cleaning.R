# ============================================================================ #
# Script: 01 - data cleaning.R
# Purpose: Build the analytic cohort (first psychosis-related hospitalization,
#          2016-2018), define the 5-year rehospitalization outcome, engineer
#          predictors, and write data/cohort.RData and export/consort.txt.
# ============================================================================ #

# ============================================================================ #
# Load Required Packages
# ============================================================================ #
# Raw parquet extracts. Set PSYCH_REHOSP_RAW to the raw-data folder on the
# secure server; defaults to data/raw relative to the repository root.
df_path <- Sys.getenv("PSYCH_REHOSP_RAW", "data/raw")
dir.create("data", showWarnings = FALSE, recursive = TRUE)
dir.create("export", showWarnings = FALSE, recursive = TRUE)
source("00 - functions.R")
source("00 - labs.R")
library(arrow)
library(purrr)
library(furrr)
library(future)

set.seed(45)
cat("\f")

#==============================================================================#
# Cohort creation ####
#==============================================================================#
# ──────────────────────────────────────────────────────────────────────────────
## Defenitions ####
# ──────────────────────────────────────────────────────────────────────────────
fu_y <- 5
cohort_year_max <- 2023 -fu_y
cohort_year_min <- 2016
# Outcome horizon in days, counted from discharge of the index admission
# (time zero = adm_end_date). The outcome window ends at adm_end_date + f_u_time.
f_u_time <- 365.25*fu_y
end_fu_date <- as.Date("2023-12-31")
co_mor_years <- 2

# TODO(landmark-30d): new landmark at day 30 after discharge. Patients with a
# qualifying rehospitalization, death or CHS disenrolment within the first
# `landmark_days` are excluded, and events are qualifying rehospitalizations on
# days (landmark_days + 1) to f_u_time after discharge. Manuscript to update
# after rerun: Methods outcome definition ("days 31 to 5 years after
# discharge"), exclusion of patients with events/censoring in the first 30 days,
# flow diagram and Table 1 numbers, description of the psychiatrist task (the
# patient was known to be alive, in CHS and not readmitted at day 30), and the
# "available at or before discharge" wording in the Discussion.
landmark_days <- 30

# TODO(landmark-30d): post-discharge antipsychotic predictors (med_post_hosp_*)
# use dispensations on days 0..post_hosp_med_days after discharge. This window
# must end at or before the landmark so the predictors cannot see the outcome.
post_hosp_med_days <- 30
stopifnot(post_hosp_med_days <= landmark_days)

# Number of days before the index admission start date that still count as the
# same psychotic episode when looking for a prior psychosis diagnosis (e.g. an
# ED diagnosis the day before admission). 0 = any psychosis diagnosis dated
# before the admission start date excludes the patient.
prior_psych_grace_days <- 0

# Flow-diagram (CONSORT) log: every exclusion step appends a sentence to
# `ex_mes`, which is written to export/consort.txt at the end of the script.
log_step <- function(ex_mes, ...) {
  msg <- paste(...)
  message(msg)
  paste(ex_mes, msg)
}

# ──────────────────────────────────────────────────────────────────────────────
## Demographics ####
# ──────────────────────────────────────────────────────────────────────────────

# Specify the file location and create a parquet object
p_dmg <- read_parquet(file.path(df_path, "demographics_static.parquet"),
                      as_data_frame = FALSE) # saving with `p_` prefix for parquet

# First inspection of the data structure 
p_dmg %>% 
  collect() %>% #convert parquet files to data frames
  glimpse()

# Is `mailing_language` and `marketing_sector` different?
table(collect(p_dmg)$mailing_language, collect(p_dmg)$marketing_sector)

# Inspect values of each column 
lev_look(p_dmg,"marketing_sector")

# Clean this df and create factors
dmg <- p_dmg %>%
  collect() %>%
  transmute( #sometimes easier for me than mutate and than dropping the unnecessary columns 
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
      mailing_language == "אנגלית" ~ "General", #TODO might remove
      mailing_language == "עברית-מגזר חרדי" ~ "General",
      mailing_language == "ערבית" ~ "Arab",
      mailing_language == "רוסית" ~ "General",
      mailing_language == "עברית" ~ "General",
    )),
    ses = factor(
      socioeconomic_score_three_level_scale,
      levels = c("Low", "Medium", "High"), # "Very Low", , "Very High"
      ordered = TRUE) # since it's and ordinal variables there might be 
    # beneficial to define it as one. might change later
  ) %>%
  rename_with(~ paste0("dmg_", .x)) %>% # renaming the variables, might help 
  # later with data handling using select commends 
  #`select(all_of(starts_with("dmg_")))`
  rename(id = dmg_id)

# Inspect cleaning process
summary(dmg)

# ──────────────────────────────────────────────────────────────────────────────
## Diagnoses ####
# ──────────────────────────────────────────────────────────────────────────────
load("data/all_diag.RData")

# Inspecting interesting patient
# all_diag %>%
#   filter(id == "0x0056B6EC01B23E20A3A4BBB43AA5B7E23A727130") %>%
#   View()

psych_diag <- all_diag %>%
  filter(diag_psych_code_class %in% c("direct_psychosis","direct_substance_psychosis"))

mental_diag <- all_diag %>%
  filter(diag_chapter == "Mental, Behavioral and Neurodevelopmental disorders")

#psych_diag %>% distinct(diag_desc) %>% write_csv("exclude_psych.csv")
# ex_psych <- read_csv("exclude_psych.csv")
# 
# psych_diag <- psych_diag %>%
#   filter(!(diag_desc %in% ex_psych$Column2))

summary(mental_diag)

# ──────────────────────────────────────────────────────────────────────────────
## Admissions ####
# ──────────────────────────────────────────────────────────────────────────────
p_adm <- read_parquet(file.path(df_path, "admissions.parquet"),
                      as_data_frame = FALSE)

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
    release = release_state_description
  ) %>%
  rename_with(~ paste0("adm_", .x)) %>%
  rename(id = adm_id,
         encounter_id = adm_encounter_id)

summary(gen_adm)

p_adm_mh <- read_parquet(file.path(df_path, "mental_health_admissions.parquet"),
                         as_data_frame = FALSE)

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
  rename(id = adm_id,
         encounter_id = adm_encounter_id)

summary(mh_adm)

all_adm <- bind_rows(gen_adm, mh_adm) %>%
  mutate(adm_int_facility = case_when(
    str_detect(adm_int_facility,"פסיכ.") ~ "באר שבע",
    str_detect(adm_int_facility,"המרכז לבריאות הנפש מ") ~ "מעלה הכרמל",
    TRUE ~ adm_int_facility
  )) %>%
  left_join(facility_lkp %>% select(hebrew, adm_facility = facility_eng), 
            by = c("adm_int_facility" = "hebrew")) %>%
  select(-adm_int_facility)

# ──────────────────────────────────────────────────────────────────────────────
## Find first admission  ####
# ──────────────────────────────────────────────────────────────────────────────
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
      across(-c("id", "encounter_id", "diag_start_date", "diag_facility"),
             ~ !is.na(.x))           
    ), 
  all_adm,
  by = c("id",
         "encounter_id",
         "diag_facility" = "adm_facility"),
  relationship = "many-to-many") 

summary(psyc_diag_adm)


psych_adm_window <- psyc_diag_adm %>%
  left_join(dmg %>% select(id, dmg_birth_date)) %>%
  mutate(age = as.numeric(adm_start_date - dmg_birth_date) / 365.5) %>%
  filter(year(adm_start_date) <= cohort_year_max,
         year(adm_start_date) >= cohort_year_min,
         age <= 65,
         age >= 18) %>%
  select(-age)

psych_adm_num <- psych_adm_window %>%
  distinct(encounter_id) %>%
  nrow()
psych_adm_pat_num <- n_distinct(psych_adm_window$id)

ex_mes <- paste("There were", psych_adm_num,
                "psychosis hospitalizations between",
                cohort_year_min, "and",
                cohort_year_max, "in", psych_adm_pat_num, "patients aged 18-65.")


# find first psychiatric diagnoses
first_psych_diag <- psych_diag %>%
  group_by(id) %>%
  summarise(first_psych_date = min(diag_start_date)) %>%
  ungroup()

# Index admission = the patient's EARLIEST qualifying psychosis hospitalization
# across all available data (not only 2016-2018). The 2016-2018 and age
# restrictions are applied afterwards, so a patient first hospitalized for
# psychosis in, e.g., 2012 cannot receive a 2017 index admission.
# (Replaces the former 3-year washout:
#  `first_psych_date < adm_start_date - years(3) | first_psych_date >= adm_start_date`.)
index_adm_rows <- psyc_diag_adm %>%
  filter(!is.na(adm_start_date),
         adm_start_date <= end_fu_date) %>%
  group_by(id) %>%
  filter(adm_start_date == min(adm_start_date)) %>%
  ungroup()

# Prior psychosis: any psychosis diagnosis (psych_diag, any setting) dated
# before the index admission start date minus `prior_psych_grace_days`.
# Diagnoses recorded on the index admission's own encounter(s) are part of the
# index episode and are not counted as prior.
prior_psych <- psych_diag %>%
  select(id, encounter_id, diag_start_date) %>%
  inner_join(index_adm_rows %>% distinct(id, index_start_date = adm_start_date),
             by = "id") %>%
  anti_join(index_adm_rows %>% distinct(id, encounter_id),
            by = c("id", "encounter_id"), na_matches = "never") %>%
  filter(diag_start_date < index_start_date - prior_psych_grace_days) %>%
  distinct(id) %>%
  mutate(prior_psych = TRUE)

first_psych_adm_all <- index_adm_rows %>%
  left_join(first_psych_diag,
            by = "id") %>%
  group_by(id) %>%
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
      any(adm_ref == "הוראת אש-פסיכ מ")~ "Court",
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
      any(adm_release == "בנגוד לשקול רפואי") ~ "Discharge - against medical advise",
      any(adm_release == "שחרור מנהלי בצו") ~ "Discharge - against medical advise",
      any(adm_release == "שוחרר להוסטל") ~ "Discharge - home",
      any(adm_release == "ועדה פסיכ' מחוזי") ~  "Discharge - against medical advise",
      any(adm_release == "בריחה") ~ "Discharge - against medical advise",
      any(adm_release == "עזב במהלך הטיפול") ~ "Discharge - against medical advise",
      any(adm_release == "עבר לנפרומור/נפרולייף") ~ "Transfer",
      any(adm_release == "עבר לפריטונאלית") ~ "Transfer",
      any(adm_release == "ל ב\"ח שיקומי") ~ "Transfer",
      any(adm_release == "מח שקומי ביח כללי") ~ "Transfer",
      any(adm_release == "העברה לב\"ח אחר") ~ "Transfer",
      any(adm_release == "ל ב\"ח פסיכ") ~ "Transfer",
      any(adm_release == "ל ב\"ח מח. ממושכות") ~ "Transfer",
      any(adm_release == "ממשיך בטיפול") ~"Transfer",
      TRUE ~ "Unknown"
    )),
    diag_facility = diag_facility[1],
    diag_schizophrenia_spectrum = any(diag_schizophrenia_spectrum),
    diag_substance_related = any(diag_substance_related),
    diag_organic_cognitive = any(diag_organic_cognitive),
    diag_mood = any(diag_mood),
    .groups = "drop"
  ) %>%
  mutate(adm_length = as.numeric(adm_end_date - adm_start_date, units = "days"),
         .after = adm_end_date) %>%
  left_join(prior_psych, by = "id") %>%
  mutate(prior_psych = replace_na(prior_psych, FALSE))

# Flow-diagram counts among patients with >=1 psychosis hospitalization in the
# cohort years (age 18-65): (a) an earlier psychosis hospitalization exists, so
# the index admission falls before the window; (b) the earliest psychosis
# hospitalization is in the window but a psychosis diagnosis predates it.
window_first_adm <- psych_adm_window %>%
  group_by(id) %>%
  summarise(first_window_adm = min(adm_start_date), .groups = "drop") %>%
  left_join(first_psych_adm_all %>% select(id, adm_start_date, prior_psych),
            by = "id")
n_prior_psych_hosp <- sum(window_first_adm$adm_start_date < window_first_adm$first_window_adm,
                          na.rm = TRUE)
n_prior_psych_diag <- sum(window_first_adm$adm_start_date >= window_first_adm$first_window_adm &
                            window_first_adm$prior_psych, na.rm = TRUE)

message("Prior psychosis (any year): ", sum(first_psych_adm_all$prior_psych),
        " of ", nrow(first_psych_adm_all),
        " patients with a psychosis hospitalization excluded (grace = ",
        prior_psych_grace_days, " days).")
ex_mes <- log_step(ex_mes, "Of these patients,", n_prior_psych_hosp,
                   "were excluded because of an earlier psychosis hospitalization and",
                   n_prior_psych_diag,
                   "because of a psychosis diagnosis recorded before their first psychosis hospitalization",
                   paste0("(grace period ", prior_psych_grace_days, " days)."))

first_psych_adm <- first_psych_adm_all %>%
  filter(!prior_psych) %>%
  select(-prior_psych)


## find outcome admission ----
end_date <- read_parquet(file.path(df_path, "entitlement.parquet"),
                         as_data_frame = FALSE)  %>% 
  collect()  %>%
  left_join(first_psych_adm %>% select(id, start_first_adm = adm_start_date,
                                       end_first_adm = adm_end_date),
            by = c("patient_id" = "id")) %>% 
  filter(membership_end_date >= end_first_adm) %>%
  transmute(id = patient_id,
            membership_end_date = as.Date(membership_end_date)) %>%
  group_by(id) %>%
  filter(membership_end_date == min(membership_end_date)) %>%
  ungroup() %>%
  distinct()

sec_psych_adm <- psyc_diag_adm %>%
  mutate(psych_dep = case_when(
    adm_department %in% c("נפש - ילדים", "פסיכיאטריה") ~ TRUE,
    TRUE ~ FALSE
  )) %>% 
  filter(psych_dep | adm_mh_facility) %>%
  left_join(first_psych_adm %>% select(id, start_first_adm = adm_start_date,
                                       end_first_adm = adm_end_date)) %>%
  left_join(end_date) %>%
  # First qualifying rehospitalization after index discharge (any time up to
  # end_fu_date). The 5-year window and the day-30 landmark are applied in the
  # cohort step below; keeping the first one is enough because a first
  # rehospitalization within the landmark excludes the patient.
  filter(adm_start_date > end_first_adm,
         adm_start_date <= end_fu_date) %>%
  filter(is.na(membership_end_date) | membership_end_date >= adm_start_date) %>%
  group_by(id) %>%
  arrange(id, adm_start_date) %>%
  transmute(
    id, rehosp_id = encounter_id,
    rehosp_date = adm_start_date,
    rehosp_facility = diag_facility,
    outcome_diff = as.numeric(adm_start_date - end_first_adm, units = "days")
  ) %>% 
  filter(outcome_diff > 0) %>% 
  slice_head(n=1) %>%
  ungroup()

## Fix dmg dates ----
dmg_event <- read_parquet(file.path(df_path, "demographics_event.parquet"),
                          as_data_frame = FALSE) %>%
  collect() %>%
  left_join(first_psych_adm %>% select(id, adm_start_date), by = c("patient_id" = "id")) %>%
  transmute(
    id = patient_id,
    event_date = as.Date(event_date),
    # adm_start_date,
    sector = factor(case_when(
      sector_group == "כללי" ~ "General",
      sector_group == "מגזר ערבי" ~ "Arab",
      sector_group == "אחר" ~ "General",
      TRUE ~ "General"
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
    diff = as.numeric(adm_start_date - event_date, units = "days")) %>%
  arrange(id, event_date)

dmg_event_start <- dmg_event %>%
  filter(diff >= -90) %>% 
  group_by(id) %>%
  filter(diff == min(diff)) %>%
  ungroup() %>%
  select(-event_date, -diff)

death_date <- read_parquet(file.path(df_path, "decease.parquet"),
                           as_data_frame = FALSE)  %>% 
  collect() %>% 
  transmute(
    id = patient_id,
    death_date = as_date(deceased_date)
  )

## Combine cohort ----
cohort <- dmg %>%
  left_join(dmg_event_start) %>%
  right_join(first_psych_adm, by = "id") %>%
  left_join(sec_psych_adm, 
            by = "id") %>%
  left_join(death_date) %>%
  left_join(end_date) %>%
  mutate(dmg_sector = ifelse(!is.na(sector), as.character(sector), as.character(dmg_sector))) %>%
  # filter(adm_start_date >= first_psych_date) %>%
  # group_by(id) %>%
  # filter(adm_start_date == min(adm_start_date)) %>%
  # distinct(id, .keep_all = TRUE) %>%
  # ungroup() %>%
  filter(adm_age >= 18,
         adm_age <= 65,
         year(adm_start_date) < 2024,
         year(adm_start_date) >= 2016) %>%
  distinct(id, .keep_all = TRUE) %>%
  mutate(
    # Time zero = discharge from the index admission. The outcome window ends
    # at adm_end_date + f_u_time (5 years); events after it are ignored.
    outcome_window_end = adm_end_date + f_u_time,
    rehosp_in_window = !is.na(rehosp_date) & rehosp_date <= outcome_window_end,
    # Earliest of: qualifying rehospitalization inside the window, death,
    # leaving CHS, or the end of the window. Rehospitalizations after leaving
    # CHS are already removed in `sec_psych_adm`.
    outcome_date = pmin(if_else(rehosp_in_window, rehosp_date, as.Date(NA)),
                        death_date, membership_end_date, outcome_window_end,
                        na.rm = TRUE),
    outcome_fac = factor(case_when(
      rehosp_in_window & rehosp_date == outcome_date ~ "rehospitalization",
      !is.na(death_date) & death_date == outcome_date ~ "censored - death",
      !is.na(membership_end_date) & membership_end_date == outcome_date ~ "censored - left CHS",
      TRUE ~ "end of follow-up window"
    )),
    # Days from discharge to outcome_date; never exceeds f_u_time.
    outcome_diff = as.numeric(outcome_date - adm_end_date, units = "days"),
    # TODO(landmark-30d): an event is a qualifying rehospitalization on days
    # (landmark_days + 1) .. f_u_time after discharge. Patients whose first
    # rehospitalization / death / disenrolment is on day <= landmark_days are
    # flagged here and excluded in "Cohort Finalization". Methods must say
    # "days 31 to 5 years after discharge".
    outcome = case_when(
      outcome_fac == "rehospitalization" & outcome_diff > landmark_days ~ 1,
      TRUE ~ 0
    ),
    # Exclusion flags, applied (and counted) in "Cohort Finalization".
    # (a) The 5-year window extends beyond the end of data: follow-up cannot be
    #     complete. (A missing discharge date is also treated as incomplete; such
    #     rows were previously dropped silently by `filter(outcome_diff > 0)`.)
    excl_incomplete_window = is.na(outcome_window_end) | outcome_window_end > end_fu_date,
    # (b) TODO(landmark-30d): rehospitalized, died or left CHS within the
    #     landmark (includes deaths/disenrolment before discharge).
    excl_landmark = case_when(
      outcome_diff > landmark_days ~ NA_character_,
      outcome_fac == "rehospitalization" ~ "rehospitalization",
      outcome_fac == "censored - death" ~ "death",
      outcome_fac == "censored - left CHS" ~ "left CHS"
    ),
    # (c) Died or left CHS before the end of the window and before any
    #     qualifying rehospitalization: no complete follow-up for a non-event.
    excl_censored = outcome_fac %in% c("censored - death", "censored - left CHS")
  ) %>%
  rename(dmg_residency = residency,
         dmg_periphery = periphery,
         dmg_status = status) %>%
  select(-first_psych_date, -sector)

#==============================================================================#
# Features engineering ####
#==============================================================================#
co_mor_years <- 2

# ──────────────────────────────────────────────────────────────────────────────
## Co-Morbidities ####
# ──────────────────────────────────────────────────────────────────────────────
past_diag_other <- all_diag %>%
  filter(id %in% cohort$id) %>%
  transmute(
    id,
    start_date     = diag_start_date,
    diag          = diag_chapter,
    diff           = as.numeric(cohort$adm_start_date[match(id, cohort$id)] - start_date)
  ) %>%
  filter(between(diff, 1, 364*co_mor_years),
         diag != "Mental, Behavioral and Neurodevelopmental disorders") %>%
  group_by(id, diag) %>%
  summarise(n = n(),
            time = min(diff),
            .groups = "drop") %>%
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
    start_date     = diag_start_date,
    diag          = diag_mh_group,
    diff           = as.numeric(cohort$adm_start_date[match(id, cohort$id)] - start_date)
  ) %>%
  filter(diff > 1) %>%
  group_by(id, diag) %>%
  summarise(n = n(),
            time = min(diff),
            .groups = "drop") %>%
  pivot_wider(
    id_cols = id,
    values_from = c(time), #n,
    names_from = diag,
    names_glue = "past_diag_{.value}_{diag}"
  ) %>%
  janitor::clean_names()

# Exclusion criterion (Methods): prior OR concurrent delirium, dementia or
# neurodegenerative disorder. Uses ALL available history before the index
# admission plus diagnoses dated during the index admission
# (adm_start_date .. adm_end_date), i.e. any diagnosis dated on or before the
# index discharge date. (Previously only days 1..728 before admission.)
# The column keeps its name `past_diag_ex_neuro` for compatibility.
past_diag_neuro <- all_diag %>%
  filter(id %in% cohort$id) %>%
  transmute(
    id,
    start_date     = diag_start_date,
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
    # days from the diagnosis to index DISCHARGE; >= 0 = before or during index admission
    diff_end       = as.numeric(cohort$adm_end_date[match(id, cohort$id)] - start_date)
  ) %>%
  filter(diff_end >= 0) %>%
  group_by(id) %>%
  summarise(past_diag_ex_neuro = any(diag_delirium,
                                     diag_substance_withdrawal_delirium,
                                     diag_dementia,
                                     diag_neurodegenerative,na.rm = TRUE),
            .groups = "drop") %>%
  janitor::clean_names()

cohort <- cohort %>%
  left_join(past_diag_other, by = "id") %>%
  left_join(past_diag_mh, by = "id") %>%
  left_join(past_diag_neuro, by = "id") %>%
  mutate(
    across(starts_with("past_diag_time"),
           ~ replace_na(.x, -9)),
    past_diag_ex_neuro = replace_na(past_diag_ex_neuro, FALSE)
  )

# ──────────────────────────────────────────────────────────────────────────────
## ER visits ####
# ──────────────────────────────────────────────────────────────────────────────
### ED visits ----
# Read & pre-process
er_visits <- read_parquet(file.path(df_path, "ed_visits.parquet")) %>%
  filter(patient_id %in% cohort$id) %>%
  collect() %>%
  mutate(
    start_date     = as_date(start_date),
    #    psych          = str_detect(diagnoses_icd10_code, psych_code),
    diff           = as.numeric(cohort$adm_start_date[match(patient_id, cohort$id)] - start_date)
  ) %>%
  filter(between(diff, 1, 364*co_mor_years)) %>%
  # map Hebrew → English using simple joins
  left_join(dept_lkp, by = c("department" = "hebrew")) %>%
  left_join(ref_lkp,  by = c("referrer_description" = "hebrew")) %>%
  left_join(facility_lkp %>% select(hebrew, facility_eng), 
            by = c("facility" = "hebrew")) %>%
  transmute(
    id         = patient_id,
    # window = factor(case_when(
    #   diff <= 30 ~ "30d",
    #   diff <= 182 ~ "6m",
    #   TRUE ~ "1y"
    # )),
    start_date,
    #   psych,
    facility = factor(facility_eng),
    department = factor(department.y),
    ref        = factor(referrer)
  )

### Mental health ED visits ----
# Read & pre-process
er_mh_visits <- read_parquet(file.path(df_path, "mental_health_ed_visits.parquet"),
                             as_data_frame = FALSE)  %>% 
  filter(patient_id %in% cohort$id) %>%
  collect() %>% 
  mutate(
    start_date     = as_date(start_date),
    #   psych          = str_detect(diagnoses_icd10_code, psych_code),
    diff           = as.numeric(cohort$adm_start_date[match(patient_id, cohort$id)] - start_date)
  ) %>%
  filter(between(diff, 1, 364*co_mor_years)) %>%
  # map Hebrew → English using simple joins
  left_join(dept_lkp, by = c("department" = "hebrew")) %>%
  left_join(ref_lkp,  by = c("referrer_description" = "hebrew")) %>%
  left_join(facility_lkp %>% select(hebrew, facility_eng), 
            by = c("facility" = "hebrew")) %>%
  transmute(
    id         = patient_id,
    # window = factor(case_when(
    #   diff <= 30 ~ "30d",
    #   diff <= 182 ~ "6m",
    #   TRUE ~ "1y"
    # )),
    start_date,
    #  psych = ifelse(is.na(psych), FALSE, psych),
    facility = factor(facility_eng),
    department = factor(department.y),
    ref        = factor(referrer)
  )

cohort <- cohort %>%
  left_join(er_visits %>%
              group_by(id) %>%
              summarise(er_n = n(),
                        er_diff_fac = length(unique(facility)))) %>%
  left_join(er_mh_visits %>%
              group_by(id) %>%
              summarise(er_mh_n = n(),
                        er_mh_diff_fac = length(unique(facility)))) %>%
  mutate(
    across(starts_with("er_"),
           ~ replace_na(.x, 0))           
  )


# ──────────────────────────────────────────────────────────────────────────────
## Clinic visits ####
# ──────────────────────────────────────────────────────────────────────────────
### Mental health clinic visits ----
mh_visits <- read_parquet(file.path(df_path, "mental_health_visits.parquet"),
                          as_data_frame = FALSE)  %>% 
  filter(patient_id %in% cohort$id) %>%
  collect() %>% 
  mutate(
    visit_date     = as_date(visit_date),
    diff           = as.numeric(cohort$adm_start_date[match(patient_id, cohort$id)] - visit_date)
  ) %>%
  filter(between(diff, 1, 364*co_mor_years)) %>%
  left_join(visit_prof_lkp, by = c("visit_profession" = "hebrew")) %>% 
  left_join(visit_type_lkp, by = c("visit_profession_type" = "hebrew")) %>%
  transmute(
    id         = patient_id,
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
gen_visits <- read_parquet(file.path(df_path, "visits.parquet"),
                           as_data_frame = FALSE)  %>% 
  filter(patient_id %in% cohort$id) %>%
  collect() %>% 
  mutate(
    visit_date     = as_date(visit_date),
    diff           = as.numeric(cohort$adm_start_date[match(patient_id, cohort$id)] - visit_date)
  ) %>%
  filter(between(diff, 1, 364*co_mor_years)) %>%
  left_join(visit_prof_lkp, by = c("visit_profession" = "hebrew")) %>% 
  left_join(visit_type_lkp, by = c("visit_profession_type" = "hebrew")) %>% 
  transmute(
    id         = patient_id,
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
para_visits <- read_parquet(file.path(df_path, "visits_para.parquet"),
                            as_data_frame = FALSE)  %>% 
  filter(patient_id %in% cohort$id) %>%
  collect() %>% 
  mutate(
    visit_date     = as_date(visit_date),
    diff           = as.numeric(cohort$adm_start_date[match(patient_id, cohort$id)] - visit_date)
  ) %>%
  filter(between(diff, 1, 364*co_mor_years)) %>%
  left_join(visit_prof_lkp, by = c("visit_profession" = "hebrew")) %>% 
  left_join(visit_type_lkp, by = c("visit_profession_type" = "hebrew")) %>% 
  transmute(
    id         = patient_id,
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
out_visits <- read_parquet(file.path(df_path, "outpatient_clinic_visits.parquet"),
                           as_data_frame = FALSE)  %>% 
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
    across(starts_with("visit_"),
           ~ replace_na(.x, 0))           
  )

# ──────────────────────────────────────────────────────────────────────────────
## Labs ####
# ──────────────────────────────────────────────────────────────────────────────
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
labs_res <- read_parquet(file.path(df_path, "lab_results.parquet"),
                         as_data_frame = FALSE)  %>% 
  filter(patient_id %in% cohort$id) %>%
  collect() %>%
  mutate(
    result_date     = as_date(result_date),
    diff           = as.numeric(cohort$adm_start_date[match(patient_id, cohort$id)] - result_date)
  ) %>%
  filter(between(diff, 1, 364*co_mor_years)) %>%
  create_lab_features() %>%
  mutate_if(is.numeric, ~ ifelse(.x == -9, NA, .x)) %>%
  mutate(
    labs_time = pmin(!!!select(., contains("time")), na.rm = TRUE),
    labs_time = if_else(is.infinite(labs_time), NA_real_, labs_time)
  ) %>%
  rename_with(~ paste0("labs_", .x),
              starts_with("val")) %>%
  select(-contains("time_"), -contains("flag"))

labs_hosp_res <- read_parquet(file.path(df_path, "lab_results.parquet"),
                              as_data_frame = FALSE)  %>% 
  filter(patient_id %in% cohort$id) %>%
  collect() %>%
  mutate(
    result_date     = as_date(result_date),
    diff      = as.numeric(result_date - cohort$adm_start_date[match(patient_id, cohort$id)]),
    diff_end        = as.numeric(cohort$adm_end_date[match(patient_id, cohort$id)] - result_date)
  ) %>%
  filter(diff >= 0,
         diff_end >= 0) %>%
  create_lab_features() %>%
  mutate_if(is.numeric, ~ ifelse(.x == -9, NA, .x)) %>%
  mutate(
    labs_hosp_time = pmin(!!!select(., contains("time")), na.rm = TRUE),
    labs_hosp_time = if_else(is.infinite(labs_hosp_time), NA_real_, labs_hosp_time)
  ) %>%
  rename_with(~ paste0("labs_hosp_", .x),
              starts_with("val")) %>%
  select(-contains("time_"), -contains("flag"))

### Clean impposible values ----

labs_joint <- full_join(labs_res,labs_hosp_res)



lab_cols <- names(labs_joint) |> 
  str_subset("^labs_(val|hosp_val)_")

labs_long <- labs_joint |>
  select(patient_id, all_of(lab_cols)) |>
  pivot_longer(
    cols = all_of(lab_cols),
    names_to = "lab_variable",
    values_to = "raw_value"
  ) |>
  mutate(
    lab_stem = case_when(
      str_starts(lab_variable, "labs_val_") ~ str_remove(lab_variable, "^labs_val_"),
      str_starts(lab_variable, "labs_hosp_val_") ~ str_remove(lab_variable, "^labs_hosp_val_"),
      TRUE ~ NA_character_
    ),
    lab_timing = case_when(
      str_starts(lab_variable, "labs_val_") ~ "pre_index",
      str_starts(lab_variable, "labs_hosp_val_") ~ "index_hospitalization",
      TRUE ~ NA_character_
    )
  )

labs_clean_long <- labs_long |>
  mutate(
    clean_value = map2_dbl(raw_value, lab_stem, clean_lab_value),
    
    qc_action = case_when(
      is.na(raw_value) ~ "missing_original",
      is.na(clean_value) & !is.na(raw_value) ~ "set_to_missing",
      !is.na(clean_value) & !is.na(raw_value) & abs(clean_value - raw_value) > 1e-8 ~ "corrected",
      TRUE ~ "kept"
    ),
    
    correction_ratio = clean_value / raw_value
  )

lab_qc_changes <- labs_clean_long |>
  filter(qc_action %in% c("corrected", "set_to_missing")) |>
  arrange(lab_variable, desc(abs(raw_value))) |>
  select(
    patient_id,
    lab_timing,
    lab_variable,
    lab_stem,
    raw_value,
    clean_value,
    qc_action,
    correction_ratio
  )

lab_qc_changes |> 
  count(lab_variable, qc_action, sort = TRUE)

write_csv(lab_qc_changes, file.path("data","lab_qc_changed_values.csv"))

lab_qc_summary <- labs_clean_long |>
  group_by(lab_variable, lab_stem, lab_timing) |>
  summarise(
    n_total = n(),
    n_non_missing_raw = sum(!is.na(raw_value)),
    n_missing_raw = sum(is.na(raw_value)),
    n_corrected = sum(qc_action == "corrected"),
    n_set_to_missing = sum(qc_action == "set_to_missing"),
    pct_corrected = 100 * n_corrected / n_non_missing_raw,
    pct_set_to_missing = 100 * n_set_to_missing / n_non_missing_raw,
    raw_min = suppressWarnings(min(raw_value, na.rm = TRUE)),
    raw_max = suppressWarnings(max(raw_value, na.rm = TRUE)),
    clean_min = suppressWarnings(min(clean_value, na.rm = TRUE)),
    clean_max = suppressWarnings(max(clean_value, na.rm = TRUE)),
    .groups = "drop"
  ) |>
  mutate(
    across(
      c(raw_min, raw_max, clean_min, clean_max),
      ~ ifelse(is.infinite(.x), NA_real_, .x)
    )
  ) |>
  arrange(desc(n_set_to_missing + n_corrected))

lab_qc_summary

write_csv(lab_qc_summary, file.path("data","lab_qc_summary.csv"))

lab_qc_summary |>
  filter(pct_corrected > 1 | pct_set_to_missing > 1) |>
  arrange(desc(pct_corrected + pct_set_to_missing))

labs_clean_wide <- labs_clean_long |>
  select(patient_id, lab_variable, clean_value) |>
  pivot_wider(
    names_from = lab_variable,
    values_from = clean_value
  )

df_labs_clean <- labs_joint |>
  select(-all_of(lab_cols)) |>
  left_join(labs_clean_wide, by = "patient_id")

df_labs_clean |>
  select(patient_id, all_of(lab_cols)) |>
  summary()

### Join ----
cohort <- cohort %>%
  left_join(df_labs_clean, by = c("id"="patient_id")) %>%
  mutate(
    across(starts_with("labs_"),
           ~ replace_na(.x, -9))           
  )

# ──────────────────────────────────────────────────────────────────────────────
## Pathology ####
# ──────────────────────────────────────────────────────────────────────────────
pathology <- read_parquet(file.path(df_path, "lab_results_pathology.parquet"),
                          as_data_frame = FALSE)  %>% 
  filter(patient_id %in% cohort$id) %>%
  collect() %>% 
  mutate(
    collection_date     = as_date(collection_date),
    diff           = as.numeric(cohort$adm_start_date[match(patient_id, cohort$id)] - collection_date)
  ) %>%
  filter(between(diff, 1, 364*co_mor_years)) %>%
  transmute(
    id         = patient_id,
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
      ))
  )

cohort <- cohort %>%
  left_join(count_to_wide(pathology, type, "path_count_")) %>%
  # left_join(count_to_wide(pathology, result, "path_") %>% 
  #             select(id, path_malignant)) %>%
  mutate(
    across(starts_with("path_count_"),
           ~ replace_na(.x, 0))   
  )
# ) %>%
# mutate(path_malignant = factor(case_when(
#   path_malignant > 0 ~ "Malignant",
#   path_malignant == 0 ~ "Benign",
#   TRUE ~ "Not-taken"
# )))

# ──────────────────────────────────────────────────────────────────────────────
## Medications ####
# ──────────────────────────────────────────────────────────────────────────────
### Inpatient medications ----
in_med <- read_parquet(file.path(df_path, "inpatient_medications.parquet"),
                       as_data_frame = FALSE)  %>% 
  filter(patient_id %in% cohort$id) %>%
  collect() %>% 
  transmute(
    id = patient_id,
    date_dispensed     = as_date(medication_date),
    diff           = as.numeric(cohort$adm_start_date[match(patient_id, cohort$id)] - date_dispensed),
    atc1_txt = anatomical_main_group_atc1,    
    atc3_txt = pharmacological_subgroup_atc3,
    atc5 = substance_atc5
  ) %>%
  filter(between(diff, 1, 364*co_mor_years)) %>%
  mutate(
    # window = factor(case_when(
    #   diff <= 30 ~ "30d",
    #   diff <= 182 ~ "6m",
    #   TRUE ~ "1y"
    # )),
    is_N = str_detect(atc1_txt %||% "", "\\(N\\)"),
    src   = if_else(is_N, atc3_txt, atc1_txt),
    src   = str_replace_all(src %||% "", "\\s*;\\s*", ";")
  ) %>%
  separate_rows(src, sep = ";", convert = FALSE) %>%
  mutate(src = str_trim(src)) %>%
  mutate(
    code = str_remove_all(str_extract(src, "\\(([A-Z]\\d{0,2}[A-Z]?)\\)"), "[()]"),
    atc1_letter = substr(code, 1, 1))

in_hosp_med <- read_parquet(file.path(df_path, "inpatient_medications.parquet"),
                            as_data_frame = FALSE)  %>% 
  filter(patient_id %in% cohort$id) %>%
  collect() %>% 
  transmute(
    id = patient_id,
    date_dispensed     = as_date(medication_date),
    diff_start      = as.numeric(date_dispensed - cohort$adm_start_date[match(patient_id, cohort$id)]),
    diff_end        = as.numeric(cohort$adm_end_date[match(patient_id, cohort$id)] - date_dispensed),
    atc1_txt = anatomical_main_group_atc1,    
    atc3_txt = pharmacological_subgroup_atc3,
    atc5 = substance_atc5
  ) %>%
  filter(diff_start >= 0,
         diff_end >= 0) %>%
  mutate(
    is_N = str_detect(atc1_txt %||% "", "\\(N\\)"),
    src   = if_else(is_N, atc3_txt, atc1_txt),
    src   = str_replace_all(src %||% "", "\\s*;\\s*", ";")
  ) %>%
  separate_rows(src, sep = ";", convert = FALSE) %>%
  mutate(src = str_trim(src)) %>%
  mutate(
    code = str_remove_all(str_extract(src, "\\(([A-Z]\\d{0,2}[A-Z]?)\\)"), "[()]"),
    atc1_letter = substr(code, 1, 1)
  ) 

### Post hospitalization meds ----

drug_class <- read_csv("data/drug_class.csv", show_col_types = FALSE) %>%
  janitor::clean_names() %>%
  mutate(atc5 = str_remove_all(drug_code, "\xa0"))


first_gen <- drug_class %>%
  filter(generation == 1) %>%
  pull(atc5)

sec_gen <- drug_class %>%
  filter(generation == 2) %>%
  pull(atc5)

after_in_med <- read_parquet(file.path(df_path, "inpatient_medications.parquet"),
                             as_data_frame = FALSE)  %>% 
  filter(patient_id %in% cohort$id,
         str_detect(mapped_atc5_code, "^N05")) %>%
  collect() %>% 
  transmute(
    id = patient_id,
    #adm_end = cohort$adm_end_date[match(patient_id, cohort$id)],
    date_dispensed     = as_date(medication_date),
    diff           = as.numeric(cohort$adm_end_date[match(patient_id, cohort$id)] - date_dispensed),
    name = substance_atc5,
    atc5 = mapped_atc5_code,
    form
  ) %>%
  filter(between(diff, -14, 0)) %>%
  separate_rows(c(name,atc5), sep = ";", convert = FALSE) %>%
  mutate(atc5 = str_trim(atc5),
         name = str_remove(name, "\\s*\\([^)]*\\)"))

after_out_med <- read_parquet(file.path(df_path, "medication.parquet"),
                              as_data_frame = FALSE)  %>% 
  filter(patient_id %in% cohort$id,
         str_detect(mapped_atc5_code, "^N05")) %>%
  collect() %>% 
  transmute(
    id = patient_id,
    #adm_end = cohort$adm_end_date[match(patient_id, cohort$id)],
    date_dispensed     = as_date(date_dispensed),
    diff           = as.numeric(cohort$adm_end_date[match(patient_id, cohort$id)] - date_dispensed),
    name = substance_atc5,
    atc5 = mapped_atc5_code,
    form
  ) %>%
  # TODO(landmark-30d): days 0..post_hosp_med_days (= 30) after discharge; ends
  # at the landmark, so these predictors are known at day 30. Discussion wording
  # "available at or before discharge" must change accordingly.
  filter(between(diff, -post_hosp_med_days, 0)) %>%
  separate_rows(c(name,atc5), sep = ";", convert = FALSE) %>%
  mutate(atc5 = str_trim(atc5),
         name = str_remove(name, "\\s*\\([^)]*\\)"))

# TODO(landmark-30d): guard - the predictor window must never extend past the landmark.
stopifnot(all(-after_out_med$diff <= landmark_days))

post_med <- bind_rows(after_out_med) %>% #after_in_med
  filter(str_detect(atc5, "^N05A") & !atc5 %in% c("N05AN01","N05AB04")) %>%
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
      str_detect(atc5, "^N05AH") ~ " Diazepines, oxazepines, thiazepines and oxepines",
      str_detect(atc5, "^N05AL") ~ "Benzamides",
      str_detect(atc5, "^N05AX") ~ "Other antipsychotics",
      TRUE ~ "other"
    ),
    first_gen = atc5 %in% first_gen,
    sec_gen = atc5 %in% sec_gen,
    inj = form %in% c("INJ","VIA","INF")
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
out_med <- read_parquet(file.path(df_path, "medication.parquet"),
                        as_data_frame = FALSE)  %>% 
  filter(patient_id %in% cohort$id) %>%
  collect() %>% 
  transmute(
    id = patient_id,
    date_dispensed     = as_date(date_dispensed),
    diff           = as.numeric(cohort$adm_start_date[match(patient_id, cohort$id)] - date_dispensed),
    atc1_txt = anatomical_main_group_atc1,    
    atc3_txt = pharmacological_subgroup_atc3,
    atc5 = substance_atc5
  ) %>%
  filter(between(diff, 1, 364*co_mor_years)) %>%
  mutate(
    # window = factor(case_when(
    #   diff <= 30 ~ "30d",
    #   diff <= 182 ~ "6m",
    #   TRUE ~ "1y"
    # )),
    is_N = str_detect(atc1_txt %||% "", "\\(N\\)"),
    src   = if_else(is_N, atc3_txt, atc1_txt),
    src   = str_replace_all(src %||% "", "\\s*;\\s*", ";")
  ) %>%
  separate_rows(src, sep = ";", convert = FALSE) %>%
  mutate(src = str_trim(src)) %>%
  mutate(
    code = str_remove_all(str_extract(src, "\\(([A-Z]\\d{0,2}[A-Z]?)\\)"), "[()]"),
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
      is_N & code %in% keep_N_codes ~ src,                           # keep the ATC3 name (e.g., "antidepressants (N06A)")
      is_N                           ~ "Other N",                     # rare N codes collapsed
      TRUE                           ~ coalesce(atc1_name, "various (V)")  # ATC1 name by letter
    )
  ) %>%
  mutate(final_atc = str_trim(str_remove(final_atc, "\\s*\\([^)]*\\)")))

in_hosp_med_long <- in_hosp_med %>%
  left_join(atc_dict, by = "atc1_letter") %>%
  mutate(
    final_atc = case_when(
      is_N & code %in% keep_N_codes ~ src,                           # keep the ATC3 name (e.g., "antidepressants (N06A)")
      is_N                           ~ "Other N",                     # rare N codes collapsed
      TRUE                           ~ coalesce(atc1_name, "various (V)")  # ATC1 name by letter
    )
  ) %>%
  mutate(final_atc = str_trim(str_remove(final_atc, "\\s*\\([^)]*\\)")))

out_med_long <- out_med %>%
  left_join(atc_dict, by = "atc1_letter") %>%
  mutate(
    final_atc = case_when(
      is_N & code %in% keep_N_codes ~ src,                           # keep the ATC3 name (e.g., "antidepressants (N06A)")
      is_N                           ~ "Other N",                     # rare N codes collapsed
      TRUE                           ~ coalesce(atc1_name, "various (V)")  # ATC1 name by letter
    )
  ) %>%
  mutate(final_atc = str_trim(str_remove(final_atc, "\\s*\\([^)]*\\)"))) 

med_cols <- post_hosp_med %>%
  select(-id) %>%
  colnames()

cohort <- cohort %>%
  left_join(out_med_long %>%
              group_by(id, final_atc) %>%
              summarise(#n = n(),
                time = min(diff),
                .groups = "drop") %>%
              pivot_wider(
                names_from  = final_atc,
                values_from = c(time), #n,
                names_glue = "med_out_{.value}_{final_atc}"
              ) %>%
              janitor::clean_names()) %>% #, TRUE
  left_join(count_to_wide(in_hosp_med_long, final_atc, "med_in_hosp_")) %>% 
  left_join(post_hosp_med) %>%
  left_join(post_hosp_med_sum) %>%
  mutate(med_post_hosp_none = if_else(if_all(all_of(med_cols), is.na), 1L, 0L)) %>%
  mutate(
    across(starts_with("med_out_time"),
           ~ replace_na(.x, -9))           
  ) %>%
  mutate(
    across(starts_with("med_"),
           ~ replace_na(.x, 0))           
  ) 

# ──────────────────────────────────────────────────────────────────────────────
## Imaging ####
# ──────────────────────────────────────────────────────────────────────────────
#TODO devide by body part
xr_ex <- read_parquet(file.path(df_path, "imaging_external.parquet"),
                      as_data_frame = FALSE)  %>% 
  filter(patient_id %in% cohort$id) %>%
  collect() %>% 
  transmute(
    id = patient_id,
    study_date     = as_date(study_date),
    diff           = as.numeric(cohort$adm_start_date[match(patient_id, cohort$id)] - study_date),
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
  filter(between(diff, 1, 364*co_mor_years))# %>%
# mutate(    window = factor(case_when(
#   diff <= 30 ~ "30d",
#   diff <= 182 ~ "6m",
#   TRUE ~ "1y"
# )))

xr_mor <- read_parquet(file.path(df_path, "imaging_mor.parquet"),
                       as_data_frame = FALSE)  %>% 
  filter(patient_id %in% cohort$id) %>%
  collect() %>% 
  transmute(
    id = patient_id,
    study_date     = as_date(study_date),
    diff           = as.numeric(cohort$adm_start_date[match(patient_id, cohort$id)] - study_date),
    type = case_when(
      str_detect(studytype, regex("^CT",  ignore_case = TRUE)) ~ "CT",
      str_detect(studytype, regex("^MR", ignore_case = TRUE)) ~ "MRI",
      str_detect(studytype, regex("^SR", ignore_case = TRUE)) ~ "MRI",
      str_detect(studytype, regex("^US", ignore_case = TRUE)) ~ "US",
      str_detect(studytype, regex("^ECGCT", ignore_case = TRUE)) ~ "US_C",
      str_detect(studytype, regex("MG", ignore_case = TRUE)) ~ "MG",
      str_detect(studytype, regex("^OT", ignore_case = TRUE)) ~ "DXA",
      TRUE ~ studytype
    ) 
  ) %>%
  filter(between(diff, 1, 364*co_mor_years)) #%>%
# mutate(    window = factor(case_when(
#   diff <= 30 ~ "30d",
#   diff <= 182 ~ "6m",
#   TRUE ~ "1y"
# )))

xr_dicom <- read_parquet(file.path(df_path, "imaging_with_dicom.parquet"),
                         as_data_frame = FALSE)  %>% 
  filter(patient_id %in% cohort$id,
         !str_detect(devicetypedesc, regex("OT", ignore_case = TRUE)),
         !str_detect(devicetypedesc, regex("אור גלוי", ignore_case = TRUE))) %>%
  collect() %>% 
  transmute(
    id = patient_id,
    study_date     = as_date(imaging_start_date),
    diff           = as.numeric(cohort$adm_start_date[match(patient_id, cohort$id)] - study_date),
    bodypart = factor(bodypartdesc),
    type = case_when(
      str_detect(devicetypedesc, regex("CT",  ignore_case = TRUE)) ~ "CT",
      str_detect(devicetypedesc, regex("CR",  ignore_case = TRUE)) ~ "Xray",
      str_detect(devicetypedesc, regex("MR", ignore_case = TRUE)) ~ "MRI",
      str_detect(devicetypedesc, regex("USW", ignore_case = TRUE)) ~ "US_W",
      str_detect(devicetypedesc, regex("US", ignore_case = TRUE)) ~ "US",
      str_detect(devicetypedesc, regex("USC", ignore_case = TRUE)) ~ "US_C",
      str_detect(devicetypedesc, regex("MG", ignore_case = TRUE)) ~ "MG",
      str_detect(devicetypedesc, regex("BMD", ignore_case = TRUE)) ~ "DXA",
      str_detect(devicetypedesc, regex("XA", ignore_case = TRUE)) ~ "XA",
      str_detect(devicetypedesc, regex("RF", ignore_case = TRUE)) ~ "RF",
      str_detect(devicetypedesc, regex("NM", ignore_case = TRUE)) & str_detect(servicecodedesc, regex("CARD|מיפוי לב", ignore_case = TRUE)) ~ "NM_C",
      str_detect(devicetypedesc, regex("NM", ignore_case = TRUE)) ~ "NM",
      str_detect(devicetypedesc, regex("OP", ignore_case = TRUE)) ~ "OP",
      TRUE ~ devicetypedesc
    ) 
  ) %>%
  filter(between(diff, 1, 364*co_mor_years))# %>%
# mutate(    window = factor(case_when(
#   diff <= 30 ~ "30d",
#   diff <= 182 ~ "6m",
#   TRUE ~ "1y"
# )))

xr_inpatient <- read_parquet(file.path(df_path, "imaging_with_dicom.parquet"),
                             as_data_frame = FALSE)  %>% 
  filter(patient_id %in% cohort$id,
         !str_detect(devicetypedesc, regex("OT", ignore_case = TRUE)),
         !str_detect(devicetypedesc, regex("אור גלוי", ignore_case = TRUE))) %>%
  collect() %>% 
  transmute(
    id = patient_id,
    study_date     = as_date(imaging_start_date),
    diff_start      = as.numeric(study_date - cohort$adm_start_date[match(patient_id, cohort$id)]),
    diff_end        = as.numeric(cohort$adm_end_date[match(patient_id, cohort$id)] - study_date),
    bodypart = factor(bodypartdesc),
    type = case_when(
      str_detect(devicetypedesc, regex("CT",  ignore_case = TRUE)) ~ "CT",
      str_detect(devicetypedesc, regex("CR",  ignore_case = TRUE)) ~ "Xray",
      str_detect(devicetypedesc, regex("MR", ignore_case = TRUE)) ~ "MRI",
      str_detect(devicetypedesc, regex("USW", ignore_case = TRUE)) ~ "US_W",
      str_detect(devicetypedesc, regex("US", ignore_case = TRUE)) ~ "US",
      str_detect(devicetypedesc, regex("USC", ignore_case = TRUE)) ~ "US_C",
      str_detect(devicetypedesc, regex("MG", ignore_case = TRUE)) ~ "MG",
      str_detect(devicetypedesc, regex("BMD", ignore_case = TRUE)) ~ "DXA",
      str_detect(devicetypedesc, regex("XA", ignore_case = TRUE)) ~ "XA",
      str_detect(devicetypedesc, regex("RF", ignore_case = TRUE)) ~ "RF",
      str_detect(devicetypedesc, regex("NM", ignore_case = TRUE)) & str_detect(servicecodedesc, regex("CARD|מיפוי לב", ignore_case = TRUE)) ~ "NM_C",
      str_detect(devicetypedesc, regex("NM", ignore_case = TRUE)) ~ "NM",
      str_detect(devicetypedesc, regex("OP", ignore_case = TRUE)) ~ "OP",
      TRUE ~ devicetypedesc
    ) 
  ) %>%
  filter(diff_start >= 0,
         diff_end >= 0) 

cohort <- cohort %>%
  #left_join(count_to_wide(bind_rows(xr_ex, xr_mor, xr_dicom), type, "img_out_")) %>% #, TRUE
  left_join(count_to_wide(xr_dicom, bodypart, "img_out_")) %>% #, TRUE
  # left_join(count_to_wide(xr_inpatient, type, "img_in_")) %>%
  left_join(count_to_wide(xr_inpatient, bodypart, "img_in_")) %>%
  mutate(
    across(starts_with("img_"),
           ~ replace_na(.x, 0))           
  )

#==============================================================================#
# Cohort Finalization ####
#==============================================================================#
# ──────────────────────────────────────────────────────────────────────────────
## Fix addmission ####
# ──────────────────────────────────────────────────────────────────────────────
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


# ──────────────────────────────────────────────────────────────────────────────
## Final cohort ####
# ──────────────────────────────────────────────────────────────────────────────
cohort <- cohort %>%
  left_join(adms) %>%
  # NOTE: the former `filter(outcome_diff > 0)` is replaced by the explicit,
  # counted exclusions below (deaths/disenrolment before discharge now fall
  # under the landmark exclusion; missing discharge dates under (a)).
  mutate(
    # Days from index discharge to rehospitalization / end of window (<= f_u_time).
    # TODO(landmark-30d): time since the landmark is `time - landmark_days`.
    time  = as.numeric(outcome_diff),
    event = as.integer(outcome),
    dmg_ses = factor(case_when(
      dmg_ses == "Very High" ~ "High",
      dmg_ses == "Very Low" ~ "Low",
      TRUE ~ as.character(dmg_ses)
    ), 
    levels = c("Low", "Medium", "High"), 
    ordered = TRUE),
    dmg_periphery = factor(case_when(
      dmg_periphery == "Very central" ~ "central",
      dmg_periphery == "Very" ~ "Little",
      TRUE ~ as.character(dmg_periphery)
    ), 
    levels = c("Little", "Medium", "central"),
    ordered = TRUE)
  ) %>% # Ensure correct outcome reference level
  select(-membership_end_date,
         -starts_with("adm_"),
         -starts_with("rehosp_"),
         #    -starts_with("outcome"),
         -starts_with("encounter_"),
         -starts_with("death_")) %>%
  filter(adms_year <= cohort_year_max,
         adms_year >= cohort_year_min)

ex_mes <- log_step(ex_mes, "This left", nrow(cohort),
                   "patients with a first psychosis hospitalization between",
                   cohort_year_min, "and", cohort_year_max, "at age 18-65.")

# ──────────────────────────────────────────────────────────────────────────────
## Exclusions (in flow-diagram order) ####
# ──────────────────────────────────────────────────────────────────────────────
### Prior or concurrent delirium / dementia / neurodegenerative disorder ----
n_ex_neuro <- sum(cohort$past_diag_ex_neuro)
ex_mes <- log_step(ex_mes, n_ex_neuro,
                   "had prior or concurrent delirium, dementia or a neurodegenerative disorder and were excluded.")
cohort <- cohort %>%
  filter(!past_diag_ex_neuro)

### Incomplete follow-up window ----
# adm_end_date + f_u_time > end_fu_date: the full window cannot be observed.
n_ex_incomplete <- sum(cohort$excl_incomplete_window)
ex_mes <- log_step(ex_mes, n_ex_incomplete,
                   "were excluded because their", paste0(fu_y, "-year"),
                   "follow-up window ended after", format(end_fu_date),
                   "(incomplete follow-up).")
cohort <- cohort %>%
  filter(!excl_incomplete_window)

### TODO(landmark-30d): events or censoring within the landmark ----
# Flow diagram and Table 1 numbers change; Methods must describe this exclusion.
n_ex_lm_rehosp <- sum(cohort$excl_landmark == "rehospitalization", na.rm = TRUE)
n_ex_lm_death  <- sum(cohort$excl_landmark == "death", na.rm = TRUE)
n_ex_lm_left   <- sum(cohort$excl_landmark == "left CHS", na.rm = TRUE)
ex_mes <- log_step(ex_mes, "Within", landmark_days, "days of discharge (landmark),",
                   n_ex_lm_rehosp, "patients were rehospitalized,",
                   n_ex_lm_death, "died and", n_ex_lm_left,
                   "left CHS; they were excluded.")
cohort <- cohort %>%
  filter(is.na(excl_landmark))

### Died / left CHS before the end of the window, without an event ----
fu_total <- nrow(cohort)
fu_died <- sum(cohort$excl_censored & cohort$outcome_fac == "censored - death")
fu_left <- sum(cohort$excl_censored & cohort$outcome_fac == "censored - left CHS")

ex_mes <- log_step(ex_mes, "During the", paste0(fu_y, "-year"), "window and before any rehospitalization,",
                   fu_died, "(", round(100*fu_died/fu_total,2),"%) died and",
                   fu_left, "(", round(100*fu_left/fu_total,2),"%) left CHS; they were excluded.")

cohort <- cohort %>%
  filter(!excl_censored)

### Checks on the final outcome definition ----
stopifnot(
  all(cohort$outcome_fac %in% c("rehospitalization", "end of follow-up window")),
  all((cohort$outcome == 1) == (cohort$outcome_fac == "rehospitalization")),
  all(cohort$time <= f_u_time),
  all(cohort$time > landmark_days),  # TODO(landmark-30d)
  all(cohort$outcome_window_end <= end_fu_date),
  !anyDuplicated(cohort$id)
)

ex_mes <- log_step(ex_mes, "A total of", nrow(cohort), "patients were analyzed, of whom",
                   sum(cohort$outcome == 1),
                   "(", round(100*mean(cohort$outcome == 1), 2), "%) were rehospitalized",
                   "between day", landmark_days + 1, "and", fu_y, "years after discharge.")
writeLines(ex_mes, "export/consort.txt")

# Exclusion flags are not predictors: drop them before saving.
cohort <- cohort %>%
  select(-starts_with("excl_"))

# Save final cohort ----
save(cohort, file = "data/cohort.RData")

writeLines(capture.output(sessionInfo()), "export/session_info_01_data_cleaning.txt")