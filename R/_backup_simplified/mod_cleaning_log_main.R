#' cleaning_log_main UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_cleaning_log_main_ui <- function(id) {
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
            actionButton(ns("validate_log"), "Apply Cleaning & Clean Data", class = "btn-success"),
            downloadButton(ns("export_log"), "Export Log", class = "btn-warning"),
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

    # --- Status message ---
    fluidRow(
      column(12, uiOutput(ns("pipeline_status")))
    ),

    br(),

    # --- Scrollable rhandsontable row ---
    fluidRow(
      column(
        12,
        h4("Cleaning Log", style = "margin-top: 15px;"),
        tags$p(
          style = "color: #666; font-size: 0.85em;",
          "Editable columns: ",
          tags$strong("new.value"), " (correction), ",
          tags$strong("changed"), " (yes / no), ",
          tags$strong("feedback"), " (reason). All other columns are read-only."
        ),
        div(
          style = "overflow-x: auto; width: 100%;",
          rhandsontable::rHandsontableOutput(ns("log_table"))
        )
      )
    )

  )
}

#' cleaning_log_main Server Functions
#'
#' @noRd
mod_cleaning_log_main_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Columns the user is allowed to edit in the rhandsontable ──────────────
    EDITABLE_COLS <- c("new.value", "changed", "feedback")

    # ── Pipeline status tracking ───────────────────────────────────────────────
    pipeline_state <- reactiveValues(
      standardized = FALSE,
      log_generated = FALSE,
      cleaned       = FALSE,
      message       = "No data imported yet. Go to Data Import first."
    )

    output$pipeline_status <- renderUI({
      color  <- if (pipeline_state$cleaned) "#d4edda" else if (pipeline_state$log_generated) "#fff3cd" else "#f8d7da"
      icon_s <- if (pipeline_state$standardized) "\u2705" else "\u274c"
      icon_l <- if (pipeline_state$log_generated) "\u2705" else "\u274c"
      icon_c <- if (pipeline_state$cleaned) "\u2705" else "\u274c"
      tags$div(
        style = paste0("padding: 8px 14px; background:", color, "; border-radius:4px; font-size:0.9em;"),
        tags$span(icon_s, " Standardized  "),
        tags$span(icon_l, " Log generated  "),
        tags$span(icon_c, " Data cleaned  "),
        tags$span(style = "margin-left:16px; color:#555;", pipeline_state$message)
      )
    })

    # ── Reactive store for the cleaning log data frame ─────────────────────────
    log_data <- reactiveVal(NULL)

    # ── Render rhandsontable ───────────────────────────────────────────────────
    output$log_table <- rhandsontable::renderRHandsontable({
      req(log_data())
      data <- log_data()
      all_cols     <- names(data)
      readonly_cols <- setdiff(all_cols, EDITABLE_COLS)

      ht <- rhandsontable::rhandsontable(
        data,
        rowHeaders = NULL,
        height     = 500
      ) %>%
        rhandsontable::hot_table(
          stretchH      = "all",
          columnSorting = TRUE
        ) %>%
        rhandsontable::hot_cols(manualColumnFreeze = TRUE)

      # Make non-editable columns read-only
      for (col in readonly_cols) {
        ht <- ht %>% rhandsontable::hot_col(col, readOnly = TRUE)
      }

      # "changed" column: dropdown yes/no
      if ("changed" %in% all_cols) {
        ht <- ht %>% rhandsontable::hot_col(
          "changed",
          type   = "dropdown",
          source = c("", "yes", "no"),
          strict = TRUE
        )
      }

      ht
    })

    # ── Capture table edits ────────────────────────────────────────────────────
    observe({
      req(input$log_table)
      iphra_try({
        updated <- rhandsontable::hot_to_r(input$log_table)
        log_data(updated)
      }, on_error = "warn", origin = "Cleaning Log: Capture Edits")
    })

    # ── Add / Remove rows ──────────────────────────────────────────────────────
    observeEvent(input$add_rows, {
      iphra_try({
        current <- log_data()
        iphra_assert(!is.null(current), "No log data to append rows to.")
        log_data(add_rows_to_rhot(current, n = 5))
      }, on_error = "warn", origin = "Cleaning Log: Add Rows")
    })

    observeEvent(input$remove_row, {
      iphra_try({
        current <- log_data()
        iphra_assert(!is.null(current) && nrow(current) > 0, "No rows to remove.")
        log_data(remove_rows_to_rhot(current, n = 1))
      }, on_error = "warn", origin = "Cleaning Log: Remove Row")
    })

    # =====================================================
    # --- Observer: Generate Initial Cleaning Log ----------
    # Calls phr $standardize() then $generate_cleaning_log()
    # =====================================================
    observeEvent(input$generate_log, {
      iphra_try({

        # ── 1. Get household_data object from session ──────────────────────────
        result <- iphra_try_step({
          hh_obj <- iphra_get_modules(session)$household_data
          iphra_assert(
            !is.null(hh_obj),
            "No household data found in session. Please import data first (Data Import tab)."
          )
          hh_obj
        }, step = "Get session object")
        if (iphra_failed(result)) return(result)
        hh_obj <- result

        # ── 2. Standardize ────────────────────────────────────────────────────
        result <- iphra_try_step({
          pipeline_state$message <- "Standardizing data..."
          hh_obj$standardize()
          pipeline_state$standardized <- TRUE
          pipeline_state$message <- "Standardization complete. Generating cleaning log..."
          iphra_message("Data standardized.", origin = "Cleaning Log: Generate")
        }, step = "Standardize")
        if (iphra_failed(result)) return(result)

        # ── 3. Generate cleaning log ───────────────────────────────────────────
        result <- iphra_try_step({
          hh_obj$generate_cleaning_log(stage = "standardized", overwrite = TRUE)
          cl_df <- hh_obj$cleaning_log$log_df

          iphra_assert(
            !is.null(cl_df) && nrow(cl_df) > 0,
            "Cleaning log generated but is empty — no issues detected in the data."
          )

          # Keep only user-relevant columns; ensure editable ones exist
          if (!"new.value" %in% names(cl_df)) cl_df$new.value <- NA_character_
          if (!"changed"   %in% names(cl_df)) cl_df$changed   <- ""
          if (!"feedback"  %in% names(cl_df)) cl_df$feedback  <- ""

          log_data(cl_df)
          pipeline_state$log_generated <- TRUE
          pipeline_state$message <- paste(
            "Cleaning log ready —", nrow(cl_df),
            "issues found. Edit new.value / changed / feedback, then click 'Apply Cleaning'."
          )
          iphra_message(paste("Cleaning log generated:", nrow(cl_df), "rows."), origin = "Cleaning Log: Generate")
        }, step = "Generate Cleaning Log")
        if (iphra_failed(result)) return(result)

        showNotification(
          paste("Cleaning log generated:", nrow(log_data()), "issues."),
          type = "message", duration = 4
        )

      },
      on_error = "warn",
      origin   = "Cleaning Log: Generate Initial Log",
      hint     = "Ensure household data was imported successfully before generating the log."
      )
    })

    # =====================================================
    # --- Observer: Apply Cleaning & Clean Data -----------
    # Syncs user edits back to phr object, then calls $clean()
    # =====================================================
    observeEvent(input$validate_log, {
      iphra_try({

        # ── 1. Pre-conditions ──────────────────────────────────────────────────
        result <- iphra_try_step({
          hh_obj <- iphra_get_modules(session)$household_data
          iphra_assert(!is.null(hh_obj),          "No household data in session.")
          iphra_assert(pipeline_state$log_generated, "Generate the cleaning log first.")
          edited_log <- log_data()
          iphra_assert(!is.null(edited_log),      "No log data found.")
          list(hh_obj = hh_obj, edited_log = edited_log)
        }, step = "Validation")
        if (iphra_failed(result)) return(result)
        hh_obj     <- result$hh_obj
        edited_log <- result$edited_log

        # ── 2. Sync edited table back into phr cleaning log object ────────────
        result <- iphra_try_step({
          hh_obj$cleaning_log$log_df <- edited_log
          iphra_message("User edits synced to phr cleaning log.", origin = "Cleaning Log: Apply")
        }, step = "Sync edits")
        if (iphra_failed(result)) return(result)

        # ── 3. Call $clean() ──────────────────────────────────────────────────
        result <- iphra_try_step({
          pipeline_state$message <- "Applying cleaning..."
          hh_obj$clean()
          pipeline_state$cleaned  <- TRUE
          pipeline_state$message  <- "Data cleaned successfully. Clean data is ready for quality checks and analysis."
          iphra_message("$clean() executed successfully.", origin = "Cleaning Log: Apply")
        }, step = "Clean data")
        if (iphra_failed(result)) return(result)

        # ── 4. Update session checkbox ─────────────────────────────────────────
        iphra_set_checkbox_status("cleaning", "main_cleaning_complete", TRUE, session)
        iphra_set_unsaved_changes(TRUE, session)

        showNotification(
          tagList(icon("check-circle"), " Data cleaned successfully!"),
          type = "message", duration = 4
        )

      },
      on_error = "warn",
      origin   = "Cleaning Log: Apply Cleaning",
      hint     = "Ensure the cleaning log has been generated and edited before applying."
      )
    })

    # =====================================================
    # --- Download Handler: Export Cleaning Log -----------
    # =====================================================
    output$export_log <- downloadHandler(
      filename = function() {
        paste0("cleaning_log_main_", format(Sys.Date(), "%Y%m%d"), ".xlsx")
      },
      content = function(file) {
        iphra_try({
          current <- log_data()
          iphra_assert(!is.null(current), "No cleaning log to export.")
          openxlsx::write.xlsx(current, file)
          iphra_message("Cleaning log exported.", origin = "Cleaning Log: Export")
        }, on_error = "warn", origin = "Cleaning Log: Export")
      }
    )

    # =====================================================
    # --- Observer: Cleaning Log Complete Checkbox --------
    # =====================================================
    observeEvent(input$log_complete, {
      iphra_try({
        iphra_set_checkbox_status(
          "cleaning", "main_cleaning_complete",
          isTRUE(input$log_complete), session
        )
        iphra_message(
          paste("Cleaning log completion status:", input$log_complete),
          origin = "Cleaning Log: Completion Checkbox"
        )
      }, on_error = "warn", origin = "Cleaning Log: Completion Checkbox")
    })

  })
}

## To be copied in the UI
# mod_cleaning_log_main_ui("cleaning_log_main_1")

## To be copied in the server
# mod_cleaning_log_main_server("cleaning_log_main_1")
