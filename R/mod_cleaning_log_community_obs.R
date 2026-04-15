#' cleaning_log_community_obs UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_cleaning_log_community_obs_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(),

    # --- Top toolbar row: left and right aligned groups ---
    fluidRow(
      column(
        12,
        div(
          style = "display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 10px;",

          # --- Left group: main actions + checkbox ---
          div(
            style = "display: flex; align-items: center; gap: 8px;",
            actionButton(ns("generate_log"), "Generate Initial Log", class = "btn-primary"),
            actionButton(ns("validate_log"), "Validate Log", class = "btn-success"),
            actionButton(ns("export_log"), "Export Log", class = "btn-warning"),
            checkboxInput(ns("log_complete"), "Cleaning Log Complete", value = FALSE)
          ),

          # --- Right group: add/remove rows ---
          div(
            style = "display: flex; align-items: center; gap: 8px;",
            actionButton(ns("add_rows"), "Add 5 Rows", class = "btn-info"),
            actionButton(ns("remove_row"), "Remove Last Row", class = "btn-danger")
          )
        )
      )
    ),

    br(),

    # --- Scrollable rhandsontable row ---
    fluidRow(
      column(
        12,
        h4("Community Observation Cleaning Log", style = "margin-top: 15px;"),
        div(
          style = "overflow-x: auto; width: 100%;",
          rhandsontable::rHandsontableOutput(ns("log_table"))
        )
      )
    )

  )
}

#' cleaning_log_community_obs Server Functions
#'
#' @noRd
mod_cleaning_log_community_obs_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # --- Reactive data store ---
    log_data <- reactiveVal({
      data.frame(
        ID = 1:20,
        Variable = paste0("var", 1:20),
        Issue = sample(c("Missing", "Outlier", "Inconsistent", "Duplicate", "Other"), 20, replace = TRUE),
        Comment = paste("Comment", 1:20),
        Status = sample(c("Open", "Resolved", "Pending"), 20, replace = TRUE),
        AssignedTo = sample(c("Alice", "Bob", "Charlie", "Dana", "Eve"), 20, replace = TRUE),
        DateLogged = Sys.Date() - sample(1:100, 20, replace = TRUE),
        stringsAsFactors = FALSE
      )
    })


    # --- Render table (reactive to data changes) ---
    output$log_table <- rhandsontable::renderRHandsontable({
      req(log_data())
      data <- log_data()
      key <- digest::digest(data)

      rhandsontable::rhandsontable(
        data,
        rowHeaders = NULL,
        key = key,
        height = 500
      ) %>%
        rhandsontable::hot_table(
          stretchH = "all",
          columnSorting = TRUE,
          fixedRowsTop = 1
        ) %>%
        rhandsontable::hot_cols(
          manualColumnFreeze = TRUE
        )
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
          iphra_message(
          iphra_txt("Preparing to capture user edits from Community Observation Cleaning Log table."),
          origin = iphra_txt("Community Observation Cleaning Log: Capture Table Edits")
        )

        if (is.null(input$log_table)) {
          iphra_message(
            iphra_txt("No table edits detected. Exiting observer."),
            origin = iphra_txt("Community Observation Cleaning Log: Capture Table Edits")
          )
          return(NULL)
        }
        }, step = "mod_cleaning_log_community_obs_server/observe/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          updated <- rhandsontable::hot_to_r(input$log_table)
        log_data(updated)

        iphra_message(
          iphra_txt("Core Logic executed: Community Observation Cleaning Log table edits captured and reactive data updated."),
          origin = iphra_txt("Community Observation Cleaning Log: Capture Table Edits")
        )
        }, step = "mod_cleaning_log_community_obs_server/observe/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Community Observation Cleaning Log table edit observer executed successfully."),
          origin = iphra_txt("Community Observation Cleaning Log: Capture Table Edits")
        )
        }, step = "mod_cleaning_log_community_obs_server/observe/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Community Observation Cleaning Log: Capture Table Edits"),
      hint = iphra_txt("Ensure log_data() is initialized and input$log_table is valid before capturing edits.")
      )
    })

    # =====================================================
    # --- Observer: Add 5 Rows -----------------------------
    # =====================================================
    observeEvent(input$add_rows, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Preparing to add 5 new rows to Community Observation Cleaning Log table."),
          origin = iphra_txt("Community Observation Cleaning Log: Add Rows")
        )

        current_data <- log_data()
        iphra_assert(!is.null(current_data),
                     iphra_txt("No existing Community Observation Cleaning Log data found to append rows."))
        }, step = "mod_cleaning_log_community_obs_server/observeEvent_add_rows/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          updated_data <- add_rows_to_rhot(current_data, n = 5)
        log_data(updated_data)

        # --- Future: link appended rows to session state ---
        # session$userData$cleaning$community_obs$log_data <- updated_data

        iphra_message(
          iphra_txt("Core Logic executed: 5 new rows added successfully to Community Observation Cleaning Log table."),
          origin = iphra_txt("Community Observation Cleaning Log: Add Rows")
        )
        }, step = "mod_cleaning_log_community_obs_server/observeEvent_add_rows/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Add Rows observer executed successfully."),
          origin = iphra_txt("Community Observation Cleaning Log: Add Rows")
        )
        }, step = "mod_cleaning_log_community_obs_server/observeEvent_add_rows/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Community Observation Cleaning Log: Add Rows"),
      hint = iphra_txt("Ensure log_data() contains valid structure before appending rows.")
      )
    })


    # =====================================================
    # --- Observer: Remove Last Row ------------------------
    # =====================================================
    observeEvent(input$remove_row, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Preparing to remove the last row from Community Observation Cleaning Log table."),
          origin = iphra_txt("Community Observation Cleaning Log: Remove Last Row")
        )

        current_data <- log_data()
        iphra_assert(!is.null(current_data),
                     iphra_txt("No Community Observation Cleaning Log data found to remove a row."))
        iphra_assert(nrow(current_data) > 0,
                     iphra_txt("Community Observation Cleaning Log is empty — no rows to remove."))
        }, step = "mod_cleaning_log_community_obs_server/observeEvent_remove_row/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          updated_data <- remove_rows_to_rhot(current_data, n = 1)
        log_data(updated_data)

        # --- Future: link updated data to session state ---
        # session$userData$cleaning$community_obs$log_data <- updated_data

        iphra_message(
          iphra_txt("Core Logic executed: Last row removed successfully from Community Observation Cleaning Log table."),
          origin = iphra_txt("Community Observation Cleaning Log: Remove Last Row")
        )
        }, step = "mod_cleaning_log_community_obs_server/observeEvent_remove_row/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Remove Last Row observer executed successfully."),
          origin = iphra_txt("Community Observation Cleaning Log: Remove Last Row")
        )
        }, step = "mod_cleaning_log_community_obs_server/observeEvent_remove_row/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Community Observation Cleaning Log: Remove Last Row"),
      hint = iphra_txt("Ensure Community Observation Cleaning Log has at least one row before attempting to remove.")
      )
    })


    # =====================================================
    # --- Observer: Generate Initial Cleaning Log ----------
    # =====================================================
    observeEvent(input$generate_log, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Preparing to generate the initial Community Observation Cleaning Log."),
          origin = iphra_txt("Community Observation Cleaning Log: Generate Initial Log")
        )

        current_data <- log_data()
        iphra_assert(!is.null(current_data),
                     iphra_txt("No data available to generate Community Observation Cleaning Log."))
        }, step = "mod_cleaning_log_community_obs_server/observeEvent_generate_log/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          new_log <- current_data
        new_log$Status <- "Open"
        new_log$DateLogged <- Sys.Date()
        log_data(new_log)

        # --- Future: link generated log to session state ---
        # session$userData$cleaning$community_obs$log_data <- new_log

        iphra_message(
          iphra_txt("Core Logic executed: Initial Community Observation Cleaning Log generated successfully."),
          origin = iphra_txt("Community Observation Cleaning Log: Generate Initial Log")
        )
        }, step = "mod_cleaning_log_community_obs_server/observeEvent_generate_log/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Generate Initial Community Observation Cleaning Log observer executed successfully."),
          origin = iphra_txt("Community Observation Cleaning Log: Generate Initial Log")
        )
        }, step = "mod_cleaning_log_community_obs_server/observeEvent_generate_log/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Community Observation Cleaning Log: Generate Initial Log"),
      hint = iphra_txt("Ensure log_data() is properly initialized before generating a new log.")
      )
    })


    # =====================================================
    # --- Observer: Validate Cleaning Log -----------------
    # =====================================================
    observeEvent(input$validate_log, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Preparing to validate Community Observation Cleaning Log entries."),
          origin = iphra_txt("Community Observation Cleaning Log: Validate Log")
        )

        current_data <- log_data()
        iphra_assert(!is.null(current_data),
                     iphra_txt("No Community Observation Cleaning Log data found for validation."))
        iphra_assert("Status" %in% names(current_data),
                     iphra_txt("Missing 'Status' column in Community Observation Cleaning Log."))
        }, step = "mod_cleaning_log_community_obs_server/observeEvent_validate_log/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          missing_comments <- sum(current_data$Comment == "", na.rm = TRUE)

        # --- Future: link validation results to session state ---
        # session$userData$cleaning$community_obs$validation_result <- missing_comments

        if (missing_comments > 0) {
          iphra_message(
            iphra_txt(paste("Core Logic executed: Found", missing_comments,
                            "entries with missing comments.")),
            origin = iphra_txt("Community Observation Cleaning Log: Validate Log")
          )
        } else {
          iphra_message(
            iphra_txt("Core Logic executed: All Community Observation Cleaning Log entries passed validation."),
            origin = iphra_txt("Community Observation Cleaning Log: Validate Log")
          )
        }
        }, step = "mod_cleaning_log_community_obs_server/observeEvent_validate_log/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Validate Community Observation Cleaning Log observer executed successfully."),
          origin = iphra_txt("Community Observation Cleaning Log: Validate Log")
        )
        }, step = "mod_cleaning_log_community_obs_server/observeEvent_validate_log/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Community Observation Cleaning Log: Validate Log"),
      hint = iphra_txt("Ensure Community Observation Cleaning Log includes required fields before validation.")
      )
    })


    # =====================================================
    # --- Observer: Export Cleaning Log -------------------
    # =====================================================
    observeEvent(input$export_log, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Preparing Community Observation Cleaning Log for export."),
          origin = iphra_txt("Community Observation Cleaning Log: Export Log")
        )

        current_data <- log_data()
        iphra_assert(!is.null(current_data),
                     iphra_txt("No Community Observation Cleaning Log data available for export."))
        }, step = "mod_cleaning_log_community_obs_server/observeEvent_export_log/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          tmpfile <- tempfile(fileext = ".xlsx")
        openxlsx::write.xlsx(current_data, tmpfile)

        # --- Future: link export path to session state ---
        # session$userData$cleaning$community_obs$exports$log_path <- tmpfile

        iphra_message(
          iphra_txt("Core Logic executed: Community Observation Cleaning Log exported successfully."),
          origin = iphra_txt("Community Observation Cleaning Log: Export Log")
        )
        }, step = "mod_cleaning_log_community_obs_server/observeEvent_export_log/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt(paste("Export Community Observation Cleaning Log observer executed successfully. File saved to:",
                          tmpfile)),
          origin = iphra_txt("Community Observation Cleaning Log: Export Log")
        )
        }, step = "mod_cleaning_log_community_obs_server/observeEvent_export_log/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Community Observation Cleaning Log: Export Log"),
      hint = iphra_txt("Ensure write permissions exist for temporary export directory.")
      )
    })


    # =====================================================
    # --- Observer: Cleaning Log Complete Checkbox ----------
    # =====================================================
    observeEvent(input$log_complete, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Preparing to process Community Observation Cleaning Log completion status change."),
          origin = iphra_txt("Community Observation Cleaning Log: Completion Checkbox")
        )

        current_status <- input$log_complete
        iphra_assert(!is.null(current_status),
                     iphra_txt("Checkbox input value is NULL — cannot update status."))
        }, step = "mod_cleaning_log_community_obs_server/observeEvent_log_complete/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          if (isTRUE(current_status)) {
          iphra_message(
            iphra_txt("Core Logic executed: Community Observation Cleaning Log marked as COMPLETE by user."),
            origin = iphra_txt("Community Observation Cleaning Log: Completion Checkbox")
          )
          # session$userData$cleaning$community_obs$log_complete <- TRUE
        } else {
          iphra_message(
            iphra_txt("Core Logic executed: Community Observation Cleaning Log marked as INCOMPLETE by user."),
            origin = iphra_txt("Community Observation Cleaning Log: Completion Checkbox")
          )
          # session$userData$cleaning$community_obs$log_complete <- FALSE
        }
        }, step = "mod_cleaning_log_community_obs_server/observeEvent_log_complete/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt(paste("Community Observation Cleaning Log completion checkbox observer executed successfully. Current status:",
                          current_status)),
          origin = iphra_txt("Community Observation Cleaning Log: Completion Checkbox")
        )
        }, step = "mod_cleaning_log_community_obs_server/observeEvent_log_complete/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Community Observation Cleaning Log: Completion Checkbox"),
      hint = iphra_txt("Ensure checkbox input is properly initialized and reactive before updating completion status.")
      )
    })

  })
}

## To be copied in the UI
# mod_cleaning_log_community_obs_ui("cleaning_log_community_obs_1")

## To be copied in the server
# mod_cleaning_log_community_obs_server("cleaning_log_community_obs_1")
