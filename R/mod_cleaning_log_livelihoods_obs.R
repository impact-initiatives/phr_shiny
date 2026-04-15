#' cleaning_log_livelihoods_obs UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_cleaning_log_livelihoods_obs_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(), br(), br(),

    # --- Action buttons row ---
    fluidRow(
      column(12,
             actionButton(ns("generate_log"), "Generate Initial Log", class = "btn-primary"),
             actionButton(ns("validate_log"), "Validate Log", class = "btn-success"),
             actionButton(ns("export_log"), "Export Log", class = "btn-warning")
      )
    ),

    br(), br(), br(),

    # --- Scrollable rhandsontable row ---
    fluidRow(
      column(12,
             h4("Cleaning Log", style = "margin-top: 15px;"),
             div(
               style = "overflow-x: auto; overflow-y: auto; width: 100%; height: 500px;",
               rhandsontable::rHandsontableOutput(ns("log_table"))
             )
      )
    )

  )
}

#' cleaning_log_livelihoods_obs Server Functions
#'
#' @noRd
mod_cleaning_log_livelihoods_obs_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    # Initial data
    log_data <- reactiveVal({
      data.frame(
        ID = 1:50,
        Variable = paste0("var", 1:50),
        Issue = sample(c("Missing", "Outlier", "Inconsistent", "Duplicate", "Other"), 50, replace = TRUE),
        Comment = paste("Comment", 1:50),
        Status = sample(c("Open", "Resolved", "Pending"), 50, replace = TRUE),
        AssignedTo = sample(c("Alice", "Bob", "Charlie", "Dana", "Eve"), 50, replace = TRUE),
        DateLogged = Sys.Date() - sample(1:100, 50, replace = TRUE),
        stringsAsFactors = FALSE
      )
    })


    # Render rhandsontable with full width
    output$log_table <- rhandsontable::renderRHandsontable({
      rhandsontable::rhandsontable(log_data(), rowHeaders = NULL) %>%
        rhandsontable::hot_table(stretchH = "all")  # Stretch columns to fill container
    })

    # =====================================================
    # --- Observer: Capture Table Edits --------------------
    # =====================================================
    observe({
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          if (is.null(input$log_table)) {
            return(NULL)
          }
        }, step = "mod_cleaning_log_livelihoods_obs_server/observe_capture_edits/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          updated <- rhandsontable::hot_to_r(input$log_table)
          log_data(updated)
        }, step = "mod_cleaning_log_livelihoods_obs_server/observe_capture_edits/Core Logic")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = "mod_cleaning_log_livelihoods_obs_server/observe_capture_edits",
      hint = "Ensure log_data() is initialized and input$log_table is valid."
      )
    })

    # =====================================================
    # --- Observer: Generate Initial Log -------------------
    # =====================================================
    observeEvent(input$generate_log, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # Validation placeholder
        }, step = "mod_cleaning_log_livelihoods_obs_server/observeEvent_generate_log/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          showNotification("Generate Initial Log clicked", type = "message")
        }, step = "mod_cleaning_log_livelihoods_obs_server/observeEvent_generate_log/Core Logic")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = "mod_cleaning_log_livelihoods_obs_server/observeEvent_generate_log",
      hint = "Check log generation parameters."
      )
    })

    # =====================================================
    # --- Observer: Validate Log ---------------------------
    # =====================================================
    observeEvent(input$validate_log, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # Validation placeholder
        }, step = "mod_cleaning_log_livelihoods_obs_server/observeEvent_validate_log/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          showNotification("Validate Log clicked", type = "message")
        }, step = "mod_cleaning_log_livelihoods_obs_server/observeEvent_validate_log/Core Logic")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = "mod_cleaning_log_livelihoods_obs_server/observeEvent_validate_log",
      hint = "Check validation parameters."
      )
    })

    # =====================================================
    # --- Observer: Export Log -----------------------------
    # =====================================================
    observeEvent(input$export_log, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # Validation placeholder
        }, step = "mod_cleaning_log_livelihoods_obs_server/observeEvent_export_log/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          showNotification("Export Log clicked", type = "message")
        }, step = "mod_cleaning_log_livelihoods_obs_server/observeEvent_export_log/Core Logic")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = "mod_cleaning_log_livelihoods_obs_server/observeEvent_export_log",
      hint = "Check export parameters."
      )
    })

  })
}

## To be copied in the UI
# mod_cleaning_log_livelihoods_obs_ui("cleaning_log_livelihoods_obs_1")

## To be copied in the server
# mod_cleaning_log_livelihoods_obs_server("cleaning_log_livelihoods_obs_1")
