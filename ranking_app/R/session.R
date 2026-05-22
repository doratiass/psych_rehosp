# ============================================================================ #
# Script: ranking_app/R/session.R
# Purpose: Provide local reviewer-session helpers for assigning cases,
#          resuming progress, validating ratings, and selecting active cases.
# Inputs: Patient rows, active user metadata, and in-memory ranking records.
# Outputs: Assigned patient subsets, progress indices, and validated ratings.
# Notes: Geha cases are shown to all reviewers; non-Geha cases are partitioned
#        deterministically across active users.
# ============================================================================ #

# ============================================================================ #
# General Helpers --------------------------------------------------------------
# ============================================================================ #

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) y else x
}

# ============================================================================ #
# Case Assignment and Session Progress ----------------------------------------
# ============================================================================ #

assign_cases_to_user <- function(data, users, current_user) {
  current_user <- as_local_user(current_user)
  users <- as_tibble(users)
  if (!"user_id" %in% names(users)) {
    users$user_id <- users$user_file_name %||% users$display_name
  }

  user_ids <- sanitize_username(users$user_id)
  current_user_id <- sanitize_username(current_user$user_id[[1]])
  user_index <- match(current_user_id, user_ids)
  if (is.na(user_index)) {
    stop("Current user is not included in the active user list.", call. = FALSE)
  }

  n_users <- length(user_ids)
  stable_id_cols <- intersect(c("patient_id", "case_id", "id"), names(data))
  fallback_id_cols <- grep("(^id$|_id$|patient|case)", names(data), value = TRUE, ignore.case = TRUE)
  order_cols <- unique(c(stable_id_cols, fallback_id_cols))

  ordered_data <- data %>%
    mutate(.case_assignment_order = row_number())

  if (length(order_cols) > 0) {
    ordered_data <- ordered_data %>%
      arrange(across(all_of(order_cols)), .data$.case_assignment_order)
  }

  is_geha_case <- if ("diag_facility_geha_mental_health_center" %in% names(ordered_data)) {
    coalesce(ordered_data$diag_facility_geha_mental_health_center == 1, FALSE)
  } else {
    rep(FALSE, nrow(ordered_data))
  }

  ordered_data <- ordered_data %>%
    mutate(.is_geha_case = is_geha_case)

  geha_cases <- ordered_data %>%
    filter(.data$.is_geha_case)
  assigned_non_geha <- ordered_data %>%
    filter(!.data$.is_geha_case) %>%
    mutate(.assignment_user_index = ((row_number() - 1L) %% n_users) + 1L) %>%
    filter(.data$.assignment_user_index == user_index)

  bind_rows(geha_cases, assigned_non_geha) %>%
    arrange(.data$.case_assignment_order) %>%
    select(-any_of(c(".case_assignment_order", ".is_geha_case", ".assignment_user_index")))
}

load_review_patients <- function(user, paths = PATHS, users = load_user_list(paths$users)) {
  force(user)
  patients <- load_patient_data(paths$patients)
  assign_cases_to_user(patients, users, user)
}

derive_user_progress <- function(user, patient_ids, user_rankings = read_user_rankings(user)) {
  completed_ids <- user_rankings$case_id
  list(
    completed_ids = completed_ids,
    next_index = derive_next_case_index(patient_ids, user_rankings)
  )
}

# ============================================================================ #
# Active Case and Rating Helpers ----------------------------------------------
# ============================================================================ #

find_current_user_rating <- function(patient_id, user_rankings) {
  current <- user_rankings %>%
    filter(.data$case_id == as.character(patient_id)) %>%
    slice_tail(n = 1)

  if (nrow(current) == 0) NA_real_ else current$rating[[1]]
}

valid_rating_value <- function(value) {
  value <- suppressWarnings(as.numeric(value))
  !is.na(value) && value >= 0 && value <= 100
}

active_patient_row <- function(app_state) {
  req(app_state$patients)
  req(app_state$current_idx >= 1, app_state$current_idx <= app_state$total_patients)
  app_state$patients[app_state$current_idx, , drop = FALSE]
}
