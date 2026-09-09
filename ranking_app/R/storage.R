# ============================================================================ #
# Script: ranking_app/R/storage.R
# Purpose: Define reviewer-app paths, load patient/user CSV files, normalize
#          users, and build/read/write ranking exports.
# Inputs: ranking_app/data/patients.csv, ranking_app/data/users.csv, and optional
#         existing reviewer ranking CSV files.
# Outputs: In-memory patient/user/ranking objects and user-exported ranking CSVs.
# Notes: Set PSYCH_RANKING_APP_ROOT to override the default shared app path.
# ============================================================================ #

# ============================================================================ #
# Path and Schema Definitions --------------------------------------------------
# ============================================================================ #

APP_TIMEZONE <- "Asia/Jerusalem"

DEFAULT_APP_ROOT <- file.path(
  "",
  "",
  "10.100.117.220",
  "Projects$",
  "R09-Geha",
  "R09-Psychosis_Rehospitaliz_Predict_Amir",
  "Classification",
  "ranking_app"
)

APP_ROOT <- Sys.getenv(
  "PSYCH_RANKING_APP_ROOT",
  unset = DEFAULT_APP_ROOT
)
DATA_DIR <- file.path(APP_ROOT, "data")

PATHS <- list(
  patients = file.path(DATA_DIR, "patients.csv"),
  users = file.path(DATA_DIR, "users.csv")
)

USER_RANKING_COLUMNS <- c(
  "user_display_name",
  "user_file_name",
  "case_id",
  "rating",
  "timestamp",
  "case_started_at",
  "case_saved_at",
  "time_to_rating_seconds",
  "notes"
)

USER_RANKING_REQUIRED_COLUMNS <- c(
  "user_display_name",
  "user_file_name",
  "case_id",
  "rating",
  "timestamp",
  "notes"
)

iso_timestamp <- function(time = Sys.time()) {
  format(as.POSIXct(time, tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

# ============================================================================ #
# General Helpers --------------------------------------------------------------
# ============================================================================ #

csv_locale <- function(tz = "UTC") {
  readr::locale(encoding = "UTF-8", tz = tz)
}

round1 <- function(x) {
  if (is.numeric(x)) round(x, 1) else x
}

round_rating <- function(x) {
  round(suppressWarnings(as.numeric(x)), 3)
}

optional_iso_timestamp <- function(time) {
  if (is.null(time) || length(time) == 0 || all(is.na(time))) {
    return(NA_character_)
  }

  iso_timestamp(time[[1]])
}

round_numeric_columns <- function(data) {
  data %>% mutate(across(where(is.numeric), round1))
}

sanitize_username <- function(display_name) {
  normalized <- as.character(display_name %||% "")
  normalized <- stringr::str_squish(normalized)
  normalized <- iconv(normalized, from = "", to = "ASCII//TRANSLIT", sub = "")
  normalized <- normalized %>%
    stringr::str_to_lower() %>%
    stringr::str_replace_all("[^a-z0-9]+", "_") %>%
    stringr::str_replace_all("_+", "_") %>%
    stringr::str_replace_all("^_+|_+$", "")

  ifelse(is.na(normalized) | normalized == "", "user", normalized)
}

normalize_user_id <- sanitize_username

local_user_record <- function(
  display_name,
  user_file_name = sanitize_username(display_name),
  user_id = user_file_name
) {
  display_name <- stringr::str_squish(as.character(display_name %||% ""))
  user_file_name <- sanitize_username(user_file_name)
  user_id <- sanitize_username(user_id)

  tibble(
    user_id = user_id,
    display_name = display_name,
    user_file_name = user_file_name,
    role = "reviewer",
    active = TRUE
  )
}

normalize_csv_column_names <- function(data) {
  names(data) <- sanitize_username(names(data))
  data
}

# ============================================================================ #
# User and Patient Loading -----------------------------------------------------
# ============================================================================ #

load_user_list <- function(file_path = PATHS$users) {
  if (!file.exists(file_path)) {
    stop(
      glue::glue(
        "User list file not found at {file_path}. Please add users.csv to the app data folder."
      ),
      call. = FALSE
    )
  }

  users <- readr::read_csv(
    file_path,
    show_col_types = FALSE,
    locale = csv_locale(APP_TIMEZONE)
  )
  users <- normalize_csv_column_names(users)
  validate_required_columns(users, c("display_name"), "users.csv")
  if (!"user_file_name" %in% names(users)) {
    users$user_file_name <- sanitize_username(users$display_name)
  }
  if (!"user_id" %in% names(users)) {
    users$user_id <- users$user_file_name
  }
  if (!"role" %in% names(users)) {
    users$role <- "reviewer"
  }
  if (!"active" %in% names(users)) {
    users$active <- TRUE
  }

  users <- users %>%
    mutate(
      display_name = stringr::str_squish(as.character(.data$display_name)),
      user_file_name = sanitize_username(.data$user_file_name),
      user_id = sanitize_username(.data$user_id),
      role = as.character(.data$role),
      active = as.logical(.data$active)
    ) %>%
    filter(
      .data$active,
      nzchar(.data$display_name),
      nzchar(.data$user_file_name)
    ) %>%
    distinct(.data$user_id, .keep_all = TRUE) %>%
    arrange(.data$display_name)

  if (nrow(users) == 0) {
    stop(
      "users.csv does not contain any active users with a display_name.",
      call. = FALSE
    )
  }

  users
}

find_user_by_id <- function(users, user_id) {
  target_user_id <- sanitize_username(user_id)
  selected <- users %>%
    filter(.data$user_id == target_user_id) %>%
    slice_head(n = 1)

  if (nrow(selected) == 0) {
    stop("Please choose a valid user.", call. = FALSE)
  }
  selected
}

find_user_by_file_name <- function(users, user_file_name) {
  target_file_name <- sanitize_username(user_file_name)
  selected <- users %>%
    filter(.data$user_file_name == target_file_name) %>%
    slice_head(n = 1)

  if (nrow(selected) == 0) {
    stop("Please choose a valid user.", call. = FALSE)
  }
  selected
}

ensure_storage_dirs <- function(paths = PATHS) {
  # Runtime reviewer data are intentionally kept in memory only.
  # The shared/local app folder does not need writeable storage during use.
  invisible(TRUE)
}

replace_file <- function(tmp, path) {
  ok <- file.copy(
    tmp,
    path,
    overwrite = TRUE,
    copy.mode = FALSE,
    copy.date = FALSE
  )
  unlink(tmp)
  if (!isTRUE(ok)) {
    stop(
      glue::glue(
        "Failed to replace {path}. Close the file if it is open and try again."
      ),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

with_file_lock <- function(path, expr, timeout_sec = 10) {
  lock_dir <- paste0(path, ".lock")
  start <- Sys.time()
  repeat {
    if (dir.create(lock_dir, recursive = TRUE, showWarnings = FALSE)) {
      on.exit(unlink(lock_dir, recursive = TRUE), add = TRUE)
      return(force(expr))
    }
    if (as.numeric(difftime(Sys.time(), start, units = "secs")) > timeout_sec) {
      stop(glue::glue("Timed out waiting for file lock: {path}"), call. = FALSE)
    }
    Sys.sleep(0.05)
  }
}

validate_required_columns <- function(data, required_columns, label = "data") {
  missing <- setdiff(required_columns, names(data))
  if (length(missing) > 0) {
    stop(
      glue::glue(
        "{label} is missing required columns: {paste(missing, collapse = ', ')}"
      ),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

first_or_default <- function(x, default = NA_character_) {
  if (is.null(x) || length(x) == 0 || is.na(x[[1]])) default else x[[1]]
}

initialize_storage <- function(paths = PATHS) {
  force(paths)
  invisible(TRUE)
}

read_current_user <- function(paths = PATHS) {
  force(paths)
  NULL
}

write_current_user <- function(display_name, paths = PATHS) {
  force(paths)
  display_name <- stringr::str_squish(as.character(display_name %||% ""))
  if (!nzchar(display_name)) {
    stop("Please enter your name.", call. = FALSE)
  }

  local_user_record(display_name)
}

forget_current_user <- function(paths = PATHS) {
  force(paths)
  invisible(TRUE)
}

clear_current_user <- forget_current_user

delete_user_data <- function(user, paths = PATHS) {
  force(user)
  force(paths)
  invisible(TRUE)
}

load_patient_data <- function(file_path = PATHS$patients) {
  if (!file.exists(file_path)) {
    stop(
      "Patient data file not found. Please run scripts/generate_mock_data.R first.",
      call. = FALSE
    )
  }
  patients <- readr::read_csv(
    file_path,
    show_col_types = FALSE,
    locale = csv_locale(APP_TIMEZONE)
  ) %>%
    janitor::clean_names()

  validate_required_columns(patients, c("id"), "patients.csv")
  patients <- patients %>% mutate(id = as.character(id))
  if (any(is.na(patients$id) | patients$id == "")) {
    stop("patients.csv contains missing or blank patient ids.", call. = FALSE)
  }
  if (anyDuplicated(patients$id) > 0) {
    stop("patients.csv contains duplicate patient ids.", call. = FALSE)
  }
  round_numeric_columns(patients)
}

user_ranking_file_path <- function(user_file_name, paths = PATHS) {
  force(paths)
  paste0("user_rank_", sanitize_username(user_file_name), ".csv")
}

get_user_rank_path <- user_ranking_file_path

# ============================================================================ #
# Ranking Data Helpers ---------------------------------------------------------
# ============================================================================ #

empty_user_rankings <- function() {
  tibble(
    user_display_name = character(),
    user_file_name = character(),
    case_id = character(),
    rating = numeric(),
    timestamp = character(),
    case_started_at = character(),
    case_saved_at = character(),
    time_to_rating_seconds = numeric(),
    notes = character()
  )
}

coerce_user_rankings <- function(rankings, user = NULL) {
  if ("rating_value" %in% names(rankings) && !"rating" %in% names(rankings)) {
    rankings$rating <- rankings$rating_value
  }
  if ("saved_at" %in% names(rankings) && !"timestamp" %in% names(rankings)) {
    rankings$timestamp <- rankings$saved_at
  }

  for (col in USER_RANKING_COLUMNS) {
    if (!col %in% names(rankings)) {
      rankings[[col]] <- NA
    }
  }

  default_display_name <- if (is.null(user)) {
    NA_character_
  } else {
    first_or_default(user$display_name, NA_character_)
  }
  default_file_name <- if (is.null(user)) {
    NA_character_
  } else {
    first_or_default(
      user$user_file_name,
      first_or_default(user$user_id, NA_character_)
    )
  }

  rankings %>%
    mutate(
      user_display_name = coalesce(
        as.character(.data$user_display_name),
        default_display_name
      ),
      user_file_name = sanitize_username(coalesce(
        as.character(.data$user_file_name),
        default_file_name
      )),
      rating = round_rating(.data$rating),
      timestamp = as.character(.data$timestamp),
      case_started_at = as.character(.data$case_started_at),
      case_saved_at = as.character(.data$case_saved_at),
      time_to_rating_seconds = suppressWarnings(as.numeric(
        .data$time_to_rating_seconds
      )),
      notes = as.character(.data$notes)
    ) %>%
    transmute(
      user_display_name = .data$user_display_name,
      user_file_name = .data$user_file_name,
      case_id = as.character(.data$case_id),
      rating = .data$rating,
      timestamp = .data$timestamp,
      case_started_at = .data$case_started_at,
      case_saved_at = .data$case_saved_at,
      time_to_rating_seconds = .data$time_to_rating_seconds,
      notes = as.character(.data$notes)
    ) %>%
    filter(!is.na(.data$case_id), .data$case_id != "", !is.na(.data$rating)) %>%
    arrange(desc(.data$timestamp)) %>%
    distinct(.data$case_id, .keep_all = TRUE) %>%
    arrange(.data$case_id)
}

write_user_rankings <- function(user, rankings, paths = PATHS) {
  force(paths)
  user <- as_local_user(user)
  rankings <- coerce_user_rankings(rankings, user)
  invisible(rankings)
}

as_local_user <- function(user) {
  if (is.data.frame(user)) {
    user_file_name <- if ("user_file_name" %in% names(user)) {
      first_or_default(user$user_file_name, NA_character_)
    } else {
      first_or_default(user$user_id, NA_character_)
    }
    return(local_user_record(
      first_or_default(user$display_name, user_file_name),
      user_file_name,
      first_or_default(user$user_id, user_file_name)
    ))
  }

  user_file_name <- sanitize_username(as.character(user %||% "user"))
  local_user_record(user_file_name, user_file_name)
}

migrate_legacy_rating_events_to_user_rankings <- function(user, paths = PATHS) {
  force(user)
  force(paths)
  invisible(FALSE)
}

read_user_rankings <- function(user, paths = PATHS) {
  loaded <- load_existing_ranking(user, paths)
  loaded$rankings
}

update_user_case_rating <- function(
  user,
  case_id,
  rating_value,
  notes = NA_character_,
  rankings = empty_user_rankings(),
  paths = PATHS,
  case_started_at = NA,
  case_saved_at = Sys.time(),
  time_to_rating_seconds = NA_real_
) {
  rating_value <- suppressWarnings(as.numeric(rating_value))
  if (is.na(rating_value) || rating_value < 0 || rating_value > 1) {
    stop(
      "rating_value must be a numeric probability from 0 to 1.",
      call. = FALSE
    )
  }
  rating_value <- round_rating(rating_value)
  saved_at <- case_saved_at %||% Sys.time()
  elapsed_seconds <- suppressWarnings(as.numeric(
    first_or_default(time_to_rating_seconds, NA_real_)
  ))
  if (
    is.na(elapsed_seconds) &&
      !is.null(case_started_at) &&
      length(case_started_at) > 0 &&
      !all(is.na(case_started_at)) &&
      length(saved_at) > 0 &&
      !all(is.na(saved_at))
  ) {
    elapsed_seconds <- as.numeric(difftime(
      saved_at[[1]],
      case_started_at[[1]],
      units = "secs"
    ))
  }
  if (!is.na(elapsed_seconds)) {
    elapsed_seconds <- max(elapsed_seconds, 0)
  }

  force(paths)
  user <- as_local_user(user)
  rankings <- coerce_user_rankings(rankings, user)

  updated_row <- tibble(
    user_display_name = user$display_name[[1]],
    user_file_name = user$user_file_name[[1]],
    case_id = as.character(case_id[[1]]),
    rating = rating_value,
    timestamp = optional_iso_timestamp(saved_at),
    case_started_at = optional_iso_timestamp(case_started_at),
    case_saved_at = optional_iso_timestamp(saved_at),
    time_to_rating_seconds = elapsed_seconds,
    notes = as.character(notes %||% NA_character_)
  )

  rankings %>%
    filter(.data$case_id != updated_row$case_id[[1]]) %>%
    bind_rows(updated_row) %>%
    arrange(.data$case_id)
}

derive_next_case_index <- function(patient_ids, user_rankings) {
  completed_ids <- unique(as.character(user_rankings$case_id))
  next_index <- which(!as.character(patient_ids) %in% completed_ids)[1]
  next_index %||% (length(patient_ids) + 1L)
}

get_next_case_index <- derive_next_case_index

get_resume_position <- function(patient_ids, rankings) {
  derive_next_case_index(patient_ids, rankings)
}

# ============================================================================ #
# Ranking File Discovery and Export -------------------------------------------
# ============================================================================ #

get_default_save_dir <- function() {
  if (!dir.exists(DATA_DIR)) {
    dir.create(DATA_DIR, recursive = TRUE, showWarnings = FALSE)
  }
  normalizePath(DATA_DIR, winslash = "/", mustWork = FALSE)
}

default_ranking_filename <- function(user) {
  user <- as_local_user(user)
  paste0("ranking_", user$user_file_name[[1]], ".csv")
}

get_ranking_search_dirs <- function(paths = PATHS) {
  force(paths)
  search_dirs <- unique(c(
    dirname(paths$users),
    dirname(paths$patients),
    DATA_DIR
  ))
  search_dirs <- search_dirs[dir.exists(search_dirs)]

  if (length(search_dirs) == 0) {
    return(character())
  }

  normalizePath(search_dirs, winslash = "/", mustWork = FALSE)
}

ranking_file_patterns <- function(user) {
  user <- as_local_user(user)
  username <- user$user_file_name[[1]]
  c(
    paste0("^ranking_", username, "\\.csv$"),
    paste0("^user_rank_", username, "\\.csv$")
  )
}

find_existing_ranking_file <- function(user, paths = PATHS) {
  candidates <- candidate_ranking_files(user, paths)
  if (length(candidates) == 0) {
    return(NA_character_)
  }
  candidates[[1]]
}

candidate_ranking_files <- function(user, paths = PATHS) {
  force(paths)
  search_dirs <- get_ranking_search_dirs(paths)
  if (length(search_dirs) == 0) {
    return(character())
  }

  patterns <- ranking_file_patterns(user)
  candidates_by_dir <- lapply(search_dirs, function(dir) {
    files <- list.files(
      dir,
      pattern = "\\.csv$",
      full.names = TRUE,
      ignore.case = TRUE
    )
    candidates <- files[vapply(
      basename(files),
      function(name) {
        any(vapply(patterns, grepl, logical(1), x = name, ignore.case = TRUE))
      },
      logical(1)
    )]
    candidates <- unique(candidates[file.exists(candidates)])
    if (length(candidates) == 0) {
      return(character())
    }

    info <- file.info(candidates)
    candidates[order(info$mtime, decreasing = TRUE)]
  })

  unlist(candidates_by_dir, use.names = FALSE)
}

validate_ranking_file <- function(df, user = NULL) {
  df <- as_tibble(df)
  if ("rating_value" %in% names(df) && !"rating" %in% names(df)) {
    df$rating <- df$rating_value
  }
  if ("saved_at" %in% names(df) && !"timestamp" %in% names(df)) {
    df$timestamp <- df$saved_at
  }

  missing <- setdiff(USER_RANKING_REQUIRED_COLUMNS, names(df))
  if (length(missing) > 0) {
    return(list(
      valid = FALSE,
      message = paste("missing columns:", paste(missing, collapse = ", "))
    ))
  }

  coerced <- coerce_user_rankings(df, user)
  if (!is.null(user) && nrow(coerced) > 0) {
    expected <- as_local_user(user)$user_file_name[[1]]
    mismatched <- coerced %>%
      filter(!is.na(.data$user_file_name), .data$user_file_name != expected)
    if (nrow(mismatched) > 0) {
      return(list(valid = FALSE, message = "file belongs to a different user"))
    }
  }

  list(valid = TRUE, message = "", rankings = coerced)
}

load_existing_ranking <- function(user, paths = PATHS) {
  user <- as_local_user(user)
  candidates <- candidate_ranking_files(user, paths)
  if (length(candidates) == 0) {
    return(list(
      rankings = empty_user_rankings(),
      path = NA_character_,
      warning = NULL
    ))
  }

  warnings <- character()
  for (path in candidates) {
    loaded <- tryCatch(
      {
        raw <- readr::read_csv(
          path,
          show_col_types = FALSE,
          col_types = readr::cols(.default = readr::col_character()),
          locale = csv_locale()
        )
        checked <- validate_ranking_file(raw, user)
        if (!isTRUE(checked$valid)) {
          warnings <<- c(warnings, paste(basename(path), checked$message))
          NULL
        } else {
          list(rankings = checked$rankings, path = path, warning = NULL)
        }
      },
      error = function(err) {
        warnings <<- c(warnings, paste(basename(path), conditionMessage(err)))
        NULL
      }
    )

    if (!is.null(loaded)) {
      if (length(warnings) > 0) {
        loaded$warning <- paste(
          "One or more ranking files were skipped before resuming from the most recent valid file:",
          paste(warnings, collapse = "; ")
        )
      }
      return(loaded)
    }
  }

  list(
    rankings = empty_user_rankings(),
    path = candidates[[1]],
    warning = paste(
      "Existing ranking files were ignored because none were valid:",
      paste(warnings, collapse = "; ")
    )
  )
}

ensure_csv_extension <- function(path) {
  if (is.null(path) || length(path) == 0 || !nzchar(path[[1]])) {
    return("")
  }

  path <- path[[1]]
  if (!grepl("\\.csv$", path, ignore.case = TRUE)) {
    path <- paste0(path, ".csv")
  }
  normalizePath(path, winslash = "/", mustWork = FALSE)
}

build_ranking_export <- function(user, rankings) {
  user <- as_local_user(user)
  rankings <- coerce_user_rankings(rankings, user)
  if (nrow(rankings) == 0) {
    return(rankings)
  }

  rankings %>%
    arrange(.data$case_id) %>%
    transmute(
      user_display_name = .data$user_display_name,
      user_file_name = .data$user_file_name,
      case_id = .data$case_id,
      rating = .data$rating,
      timestamp = .data$timestamp,
      case_started_at = .data$case_started_at,
      case_saved_at = .data$case_saved_at,
      time_to_rating_seconds = .data$time_to_rating_seconds,
      notes = .data$notes
    )
}

create_topmost_dialog_parent <- function() {
  parent <- tcltk::tktoplevel()
  tcltk::tkwm.title(parent, "Save ranking results")
  tcltk::tkwm.geometry(parent, "+100+100")
  tcltk::tcl("wm", "attributes", parent, "-topmost", 1)
  tcltk::tcl("raise", parent)
  tcltk::tkfocus(parent)
  tcltk::tcl("update")
  tcltk::tkwm.withdraw(parent)
  parent
}

prompt_save_file <- function(user) {
  initial_dir <- get_default_save_dir()
  initial_file <- default_ranking_filename(user)

  if (
    .Platform$OS.type == "windows" && requireNamespace("tcltk", quietly = TRUE)
  ) {
    parent <- create_topmost_dialog_parent()
    on.exit(try(tcltk::tkdestroy(parent), silent = TRUE), add = TRUE)

    selected <- tcltk::tkgetSaveFile(
      parent = parent,
      initialdir = initial_dir,
      initialfile = initial_file,
      defaultextension = ".csv",
      filetypes = "{{CSV files} {.csv}} {{All files} {*}}",
      title = "Save ranking results"
    )
    return(ensure_csv_extension(as.character(selected)))
  }

  # Non-Windows fallback keeps development/testing usable; production launch is Windows.
  file.path(initial_dir, initial_file)
}

save_ranking_export <- function(user, rankings, path) {
  export_data <- build_ranking_export(user, rankings)
  if (nrow(export_data) == 0) {
    stop("There are no rankings to export.", call. = FALSE)
  }

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(export_data, path, na = "")
  invisible(normalizePath(path, winslash = "/", mustWork = FALSE))
}
