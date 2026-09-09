# ============================================================================ #
# Script: ranking_app/scripts/export_results.R
# Purpose: Collect reviewer ranking CSV files and export a timestamped combined
#          rankings file.
# Inputs: Ranking CSV files discovered under ranking_app/app_data/users and
#         storage/session helpers from the reviewer app.
# Outputs: ranking_app/data/exports/user_rankings_<timestamp>.csv.
# Notes: Intended for administrative export of reviewer outputs; no model
#        scoring or scientific analysis is performed here.
# ============================================================================ #

# ============================================================================ #
# Resolve App Root and Load Dependencies --------------------------------------
# ============================================================================ #
script_file_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
APP_ROOT <- if (length(script_file_arg) > 0) {
  normalizePath(
    file.path(dirname(sub("^--file=", "", script_file_arg[[1]])), ".."),
    winslash = "/",
    mustWork = FALSE
  )
} else {
  normalizePath(getwd(), winslash = "/", mustWork = FALSE)
}

required_packages <- c("dplyr", "purrr", "readr", "stringr", "tibble", "glue")
missing_packages <- setdiff(required_packages, rownames(utils::installed.packages()))
if (length(missing_packages) > 0) {
  stop("Missing required R packages: ", paste(missing_packages, collapse = ", "), call. = FALSE)
}
suppressPackageStartupMessages(
  invisible(lapply(required_packages, library, character.only = TRUE))
)

source(file.path(APP_ROOT, "R", "session.R"), encoding = "UTF-8")
source(file.path(APP_ROOT, "R", "storage.R"), encoding = "UTF-8")

initialize_storage()

# ============================================================================ #
# Export Rankings --------------------------------------------------------------
# ============================================================================ #

export_user_rankings <- function() {
  legacy_rankings_dir <- file.path(APP_ROOT, "app_data", "users")
  ranking_files <- list.files(
    legacy_rankings_dir,
    pattern = "^user_rank_.*\\.csv$",
    full.names = TRUE
  )

  rankings <- if (length(ranking_files) == 0) {
    empty_user_rankings()
  } else {
    purrr::map_dfr(ranking_files, function(path) {
      raw <- readr::read_csv(
        path,
        show_col_types = FALSE,
        col_types = cols(.default = col_character()),
        locale = csv_locale()
      )
      coerce_user_rankings(raw)
    })
  }

  export_dir <- file.path(DATA_DIR, "exports")
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)
  export_file <- file.path(
    export_dir,
    paste0(
      "user_rankings_",
      format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC"),
      ".csv"
    )
  )

  rankings <- rankings %>%
    mutate(
      rating = round_rating(.data$rating),
      time_to_rating_seconds = suppressWarnings(as.numeric(.data$time_to_rating_seconds))
    ) %>%
    select(all_of(USER_RANKING_COLUMNS))

  readr::write_csv(rankings, export_file)
  message("Success. User rankings exported to: ", export_file)
  invisible(export_file)
}

export_user_rankings()
