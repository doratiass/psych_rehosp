# ============================================================================ #
# Script: ranking_app/R/server.R
# Purpose: Wire the reviewer-app server logic, including login, session resume,
#          case navigation, rating capture, and final export.
# Inputs: Predictor metadata, patient rows, user list, and in-memory ratings.
# Outputs: Reactive UI state and user-selected ranking CSV exports.
# Notes: The Home Screen and Change User actions remain intentionally separate;
#        changing users clears only the current in-memory session.
# ============================================================================ #

# ============================================================================ #
# Server Definition ------------------------------------------------------------
# ============================================================================ #

app_server <- function(predictor_spec) {
  force(predictor_spec)
  function(input, output, session) {
    app_state <- reactiveValues(
      user = NULL,
      patients = NULL,
      predictor_spec = predictor_spec,
      current_idx = 1,
      total_patients = 0,
      user_rankings = empty_user_rankings(),
      users = load_user_list(),
      resume_file = NA_character_
    )

    active_session_user <- reactiveVal(NULL)
    screen <- reactiveVal("home")
    login_error <- reactiveVal(NULL)
    assessment_warning <- reactiveVal(NULL)
    assessment_touched <- reactiveVal(FALSE)
    case_started_at <- reactiveVal(NULL)

    active_user <- reactive({
      active_session_user()
    })

    has_active_case <- function() {
      isolate(
        !is.null(app_state$user) &&
          !is.null(app_state$patients) &&
          app_state$current_idx >= 1 &&
          app_state$current_idx <= app_state$total_patients
      )
    }

    reset_case_timer_after_flush <- function() {
      session$onFlushed(function() {
        if (has_active_case()) {
          case_started_at(Sys.time())
        } else {
          case_started_at(NULL)
        }
      }, once = TRUE)
    }

    load_app_data <- function() {
      patients <- load_patient_data()
      app_state$patients <- patients
      app_state$total_patients <- nrow(patients)
      predictor_names <- setdiff(names(patients), c("id", "outcome", "model_prediction"))
      app_state$predictor_spec <- build_predictor_spec(predictor_names)
      app_state$users <- load_user_list()
    }

    load_app_data()

    set_active_session_user <- function(user) {
      user <- user[1, , drop = FALSE]
      active_session_user(user)
      app_state$user <- user
    }

    clear_login_state <- function() {
      clear_current_user()
      active_session_user(NULL)
      app_state$user <- NULL
      app_state$current_idx <- 1
      app_state$user_rankings <- empty_user_rankings()
      app_state$resume_file <- NA_character_
      login_error(NULL)
      assessment_warning(NULL)
      assessment_touched(FALSE)
      case_started_at(NULL)
    }

    start_session_for_user <- function(user) {
      user <- as_local_user(user)
      set_active_session_user(user)
      app_state$patients <- load_review_patients(user, users = app_state$users)
      app_state$total_patients <- nrow(app_state$patients)
      loaded <- load_existing_ranking(user)
      app_state$user_rankings <- loaded$rankings
      app_state$resume_file <- loaded$path
      if (!is.null(loaded$warning)) {
        showNotification(loaded$warning, type = "warning", duration = NULL)
      } else if (!is.na(loaded$path) && nzchar(loaded$path)) {
        showNotification(paste("Resumed rankings from", loaded$path), type = "message", duration = 6)
      }
      user
    }

    login_reviewer <- function(user) {
      user <- start_session_for_user(user)
      app_state$current_idx <- get_resume_position(app_state$patients$id, app_state$user_rankings)
      assessment_warning(NULL)
      assessment_touched(FALSE)
      screen("review")
      reset_case_timer_after_flush()
      showNotification(paste("Signed in as", user$display_name[[1]]), type = "message")
    }

    output$login_account_message <- renderUI({
      err <- login_error()
      if (!is.null(err) && nzchar(err)) {
        return(div(class = "alert alert-danger py-2 mb-3", err))
      }

      p(class = "text-muted mb-3", "Choose your assigned user name to begin or resume your ranking file.")
    })

    output$assessment_validation_message <- renderUI({
      warning <- assessment_warning()
      if (is.null(warning) || !nzchar(warning)) {
        return(NULL)
      }

      div(class = "alert alert-warning py-2 mb-3", warning)
    })

    output$main_ui <- renderUI({
      user <- active_user()
      app_state$user <- user

      if (identical(screen(), "home") || is.null(user)) {
        return(home_ui(app_state$users))
      }

      if (app_state$current_idx > app_state$total_patients) {
        return(completion_ui(app_state))
      }

      row <- active_patient_row(app_state)
      saved_prediction <- find_current_user_rating(row$id, app_state$user_rankings)
      saved_prediction_for_slider <- ifelse(is.na(saved_prediction), NA_real_, saved_prediction * 100)
      review_ui(app_state, saved_prediction_for_slider)
    })

    observeEvent(input$btn_login, {
      user <- tryCatch(
        find_user_by_id(app_state$users, input$user_id %||% ""),
        error = function(err) {
          login_error(conditionMessage(err))
          NULL
        }
      )
      if (is.null(user)) {
        return()
      }

      login_error(NULL)
      login_reviewer(user)
    })

    observeEvent(input$btn_home, {
      screen("home")
      login_error(NULL)
      assessment_warning(NULL)
      assessment_touched(FALSE)
      case_started_at(NULL)
    })

    observeEvent(input$btn_change_user, {
      user <- active_user()
      req(user)
      showModal(modalDialog(
        title = "Change user?",
        p("Changing user will clear the current in-memory rankings for this session. Are you sure you want to continue?"),
        footer = tagList(
          modalButton("Cancel"),
          actionButton("btn_confirm_change_user", "Confirm change user", class = "btn-danger")
        ),
        easyClose = TRUE
      ))
    })

    observeEvent(input$btn_confirm_change_user, {
      clear_login_state()
      screen("home")
      removeModal()
      showNotification("Current in-memory rankings were cleared.", type = "message")
    })

    save_current_rating <- function(advance_after_save = FALSE) {
      user <- active_user()
      req(user, app_state$patients)
      app_state$user <- user

      if (!isTRUE(assessment_touched())) {
        warning <- "Please adjust the probability estimate before saving this patient."
        assessment_warning(warning)
        showNotification(warning, type = "warning")
        return(FALSE)
      }

      pred <- input$prediction_input
      if (!valid_rating_value(pred)) {
        warning <- "Please select a valid probability between 0 and 100."
        assessment_warning(warning)
        showNotification(warning, type = "error")
        return(FALSE)
      }

      assessment_warning(NULL)
      current_patient_id <- app_state$patients$id[app_state$current_idx]
      started_at <- case_started_at()
      saved_at <- Sys.time()
      elapsed_seconds <- if (
        is.null(started_at) ||
          length(started_at) == 0 ||
          all(is.na(started_at))
      ) {
        NA_real_
      } else {
        as.numeric(difftime(saved_at, started_at, units = "secs"))
      }
      app_state$user_rankings <- update_user_case_rating(
        user = user,
        case_id = current_patient_id,
        rating_value = round_rating(as.numeric(pred) / 100),
        rankings = app_state$user_rankings,
        case_started_at = started_at,
        case_saved_at = saved_at,
        time_to_rating_seconds = elapsed_seconds
      )

      if (advance_after_save) {
        app_state$current_idx <- app_state$current_idx + 1
      }
      TRUE
    }

    observeEvent(input$btn_save_next, {
      save_current_rating(advance_after_save = TRUE)
    })

    observeEvent(input$probability_touched, {
      assessment_touched(TRUE)
      assessment_warning(NULL)
    })

    observeEvent(input$btn_previous, {
      req(app_state$user)
      if (app_state$current_idx <= 1) {
        showNotification("You are already on the first case.", type = "message")
        return()
      }
      app_state$current_idx <- app_state$current_idx - 1
    })

    observeEvent(input$btn_next, {
      req(app_state$user)
      if (app_state$current_idx >= app_state$total_patients) {
        app_state$current_idx <- app_state$total_patients + 1
        return()
      }
      app_state$current_idx <- app_state$current_idx + 1
    })

    observeEvent(app_state$current_idx, {
      req(app_state$user, app_state$patients)
      assessment_warning(NULL)
      assessment_touched(FALSE)
      if (app_state$current_idx > app_state$total_patients) {
        case_started_at(NULL)
        return()
      }
      patient_id <- app_state$patients$id[app_state$current_idx]
      saved_prediction <- find_current_user_rating(patient_id, app_state$user_rankings)
      slider_value <- ifelse(is.na(saved_prediction), 50, saved_prediction * 100)
      session$onFlushed(function() {
        updateSliderInput(session, "prediction_input", value = slider_value)
        case_started_at(Sys.time())
      }, once = TRUE)
    })

    observeEvent(input$btn_previous_from_completion, {
      req(app_state$user)
      app_state$current_idx <- max(1, app_state$total_patients)
    })

    close_reviewer_app <- function(result = NA_character_) {
      # Ask the browser to close while the websocket is still alive, then stop
      # Shiny shortly after the flush so Rscript can return to the .bat launcher.
      session$sendCustomMessage("closeAppWindow", list())
      session$onFlushed(function() {
        later::later(function() {
          try(session$close(), silent = TRUE)
          stopApp(result)
        }, delay = 0.75)
      }, once = TRUE)
      TRUE
    }

    save_and_exit <- function() {
      user <- active_user()
      req(user)

      export_data <- build_ranking_export(user, app_state$user_rankings)
      if (nrow(export_data) == 0) {
        return(close_reviewer_app())
      }

      save_path <- tryCatch(
        prompt_save_file(user),
        error = function(err) {
          showNotification(
            paste("Could not open the Save As dialog:", conditionMessage(err)),
            type = "error",
            duration = NULL
          )
          ""
        }
      )

      if (!nzchar(save_path)) {
        showNotification("Save was canceled. The app will remain open.", type = "warning")
        return(FALSE)
      }

      saved_path <- tryCatch(
        save_ranking_export(user, export_data, save_path),
        error = function(err) {
          showNotification(
            paste("Could not save ranking results:", conditionMessage(err)),
            type = "error",
            duration = NULL
          )
          NULL
        }
      )

      if (is.null(saved_path)) {
        return(FALSE)
      }

      showNotification(
        paste("Ranking results saved to", saved_path),
        type = "message",
        duration = 4
      )

      close_reviewer_app(saved_path)
    }

    observeEvent(input$btn_exit_program, {
      save_and_exit()
    })

    screen("home")
  }
}
