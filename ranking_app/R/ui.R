# Application and reviewer UI.

clinical_app_theme <- function() {
  bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#2f6f73",
    secondary = "#637381",
    success = "#2f8f5b",
    info = "#3b82a0",
    base_font = font_collection(
      "-apple-system",
      "BlinkMacSystemFont",
      "Segoe UI",
      "Roboto",
      "Arial",
      "sans-serif"
    ),
    heading_font = font_collection(
      "-apple-system",
      "BlinkMacSystemFont",
      "Segoe UI",
      "Roboto",
      "Arial",
      "sans-serif"
    )
  )
}

clinical_app_styles <- function() {
  tags$head(
    tags$style(HTML(
      "
      body {
        background: #f6f8f9;
        color: #1f2933;
      }

      .app-shell {
        max-width: 1200px;
      }

      .login-shell {
        max-width: 820px;
      }

      .app-card,
      .card {
        border: 1px solid #d9e2e7;
        border-radius: 8px;
        box-shadow: 0 10px 24px rgba(31, 41, 51, 0.06);
      }

      .card-header {
        border-top-left-radius: 8px !important;
        border-top-right-radius: 8px !important;
        font-weight: 650;
      }

      .case-title {
        letter-spacing: 0;
      }

      .case-badge {
        background: #e7f3f4;
        color: #1d5559;
        border: 1px solid #bfdadc;
      }

      .clinical-summary p {
        font-size: 1.03rem;
        line-height: 1.62;
      }

      .raw-data-row {
        gap: 1rem;
      }

      .raw-data-sidebar {
        position: sticky;
        top: 1rem;
        max-height: calc(100vh - 2rem);
        overflow-y: auto;
        padding-right: 0.25rem;
      }

      .raw-data-collapse-panel {
        background: #ffffff;
        border: 1px solid #d9e2e7;
        border-radius: 8px;
        box-shadow: 0 10px 24px rgba(31, 41, 51, 0.06);
        margin-bottom: 1rem;
        overflow: hidden;
      }

      .raw-data-collapse-summary {
        background: #f8f9fa;
        cursor: pointer;
        font-weight: 700;
        list-style: none;
        padding: 0.75rem 1rem;
      }

      .raw-data-collapse-summary::-webkit-details-marker {
        display: none;
      }

      .raw-data-collapse-body {
        padding: 0.5rem 1rem;
      }

      .raw-data-label {
        min-width: 42%;
      }

      .raw-data-value {
        text-align: right;
        color: #243b53;
      }

      .raw-data-missing {
        color: #8a98a8;
        font-style: italic;
      }

      .assessment-help {
        max-width: 62rem;
      }

      .btn {
        border-radius: 8px;
        font-weight: 600;
      }

      .irs--shiny .irs-bar,
      .irs--shiny .irs-single {
        background: #2f6f73;
        border-color: #2f6f73;
      }

      @media (max-width: 991.98px) {
        .raw-data-sidebar {
          max-height: none;
          overflow-y: visible;
          padding-right: 0;
          position: static;
        }

        .raw-data-value {
          text-align: left;
        }

        .case-toolbar {
          align-items: flex-start !important;
          flex-direction: column;
        }
      }
    "
    ))
  )
}

exit_shutdown_script <- function() {
  tags$script(HTML(
    "
    Shiny.addCustomMessageHandler('closeAppWindow', function(message) {
      // The launcher opens the app in a dedicated Chrome app window. Closing from
      // the client first lets the browser disappear before the server stops.
      window.open('', '_self');
      window.close();
    });
    "
  ))
}


home_ui <- function(users) {
  user_choices <- stats::setNames(users$user_id, users$display_name)
  div(
    class = "container login-shell mt-5",
    div(
      class = "text-center mb-4",
      h2("Welcome", class = "mb-2"),
      p(
        class = "text-muted mb-0",
        "Choose your assigned user name to begin."
      )
    ),
    card(
      class = "app-card mx-auto",
      style = "max-width: 560px;",
      card_header(class = "bg-primary text-white", "Choose Your Name"),
      card_body(
        p(
          class = "text-muted",
          "If a ranking file is available, your previous ratings will be loaded automatically."
        ),
        selectInput(
          "user_id",
          "User name",
          choices = user_choices,
          selected = if (length(user_choices) > 0) user_choices[[1]] else character()
        ),
        uiOutput("login_account_message"),
        actionButton("btn_login", "Start", class = "btn-success w-100 mt-2")
      )
    )
  )
}

review_ui <- function(app_state, saved_prediction = NA_real_) {
  row <- active_patient_row(app_state)
  slider_value <- ifelse(is.na(saved_prediction), 50, saved_prediction)
  
  div(
    class = "container-fluid app-shell mt-3 mb-5",
    case_header_ui(app_state, row),
    div(
      class = "row g-4 align-items-start",
      div(
        class = "col-lg-4",
        div(
          class = "raw-data-sidebar",
          h5("Detailed Clinical Data", class = "mb-3 text-muted"),
          generate_raw_data_display(row, app_state$predictor_spec)
        )
      ),
      div(
        class = "col-lg-8",
        card(
          class = "app-card clinical-summary",
          card_header(
            class = "bg-primary text-white",
            icon("user-md"),
            " Clinical Summary"
          ),
          card_body(generate_narrative_summary(row, app_state$predictor_spec))
        ),
        assessment_card_ui(slider_value)
      )
    )
  )
}

case_header_ui <- function(app_state, row) {
  div(
    class = "case-toolbar d-flex justify-content-between align-items-center mb-3",
    div(
      h3(paste("Reviewing Patient ID:", row$id), class = "case-title m-0"),
      div(
        class = "text-muted",
        glue::glue("Signed in as {app_state$user$display_name[[1]]}")
      )
    ),
    div(
      class = "d-flex gap-2 align-items-center",
      actionButton(
        "btn_home",
        "Home Screen",
        class = "btn-outline-secondary btn-sm"
      ),
      actionButton(
        "btn_exit_program",
        "Exit Program",
        class = "btn-danger btn-sm"
      ),
      span(
        class = "badge case-badge fs-6 px-3 py-2",
        glue::glue("Case {app_state$current_idx} of {app_state$total_patients}")
      )
    )
  )
}

assessment_card_ui <- function(slider_value) {
  card(
    class = "app-card border-primary mt-4",
    card_header(class = "bg-primary text-white", "Your Assessment"),
    card_body(
      p(
        class = "text-muted assessment-help",
        "Estimate this patient's probability of psychiatric readmission within 5 years, based only on the clinical information shown here."
      ),
      sliderInput(
        "prediction_input",
        "Estimated Probability (0 - 100%)",
        min = 0,
        max = 100,
        value = slider_value,
        step = 1,
        post = "%"
      ),
      hr(),
      div(
        class = "d-grid gap-2",
        actionButton(
          "btn_save_next",
          "Save & Next Patient",
          class = "btn-success btn-lg",
          icon = icon("arrow-right")
        ),
        div(
          class = "d-flex gap-2",
          actionButton(
            "btn_previous",
            "Previous Case",
            class = "btn-outline-secondary flex-fill",
            icon = icon("arrow-left")
          ),
          actionButton(
            "btn_next",
            "Next Case",
            class = "btn-outline-primary flex-fill",
            icon = icon("arrow-right")
          )
        )
      )
    )
  )
}

completion_ui <- function(app_state) {
  div(
    class = "container mt-5 text-center",
    card(
      class = "app-card",
      card_body(
        h2("Thank You", class = "text-success mb-3"),
        p(
          class = "fs-4",
          glue::glue(
            "{app_state$user$display_name[[1]]}, you have completed all patient reviews."
          )
        ),
        actionButton(
          "btn_previous_from_completion",
          "Back to Last Case",
          class = "btn-outline-primary mb-4",
          icon = icon("arrow-left")
        ),
        actionButton(
          "btn_home",
          "Home Screen",
          class = "btn-outline-secondary mb-4 ms-2"
        ),
        actionButton(
          "btn_exit_program",
          "Exit Program",
          class = "btn-danger mb-4 ms-2"
        ),
        br(),
        icon("check-circle", class = "text-success", style = "font-size: 5rem;")
      )
    )
  )
}
