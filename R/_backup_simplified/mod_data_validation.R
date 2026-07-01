
#' data_validation UI Function
#'
#' @param id Internal parameter for {shiny}.
#' @noRd
mod_data_validation_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(),

    # ── Header ──────────────────────────────────────────────────────────────────
    fluidRow(
      column(
        width = 12,
        wellPanel(
          style = "background-color: #f0f4f8; padding: 12px 20px;",
          h4("Data Validation", style = "margin-top: 0;"),
          tags$p(
            style = "color: #555; font-size: 0.9em; margin-bottom: 6px;",
            "This step runs two checks on the data you imported:"
          ),
          tags$ol(
            style = "color: #555; font-size: 0.9em; margin-bottom: 10px;",
            tags$li(
              tags$strong("Integrity check (validate)"), " — confirms the file is a valid data frame, ",
              "the UUID column exists and has no duplicates, and required columns are present."
            ),
            tags$li(
              tags$strong("Schema mapping check (diagnose)"), " — for every variable phr expects ",
              "(e.g. cluster ID, FSL scores, health indicators), shows whether your column was found, ",
              "whether the coded values match, and whether the type is correct."
            )
          ),
          tags$p(
            style = "color: #555; font-size: 0.9em; margin-bottom: 14px;",
            "If issues are found, go to ",
            tags$strong("Settings → Repair Variable and Value Maps"),
            " to fix the column/value mappings, then run validation again. ",
            "Repeat until all critical variables are mapped before proceeding to cleaning."
          ),
          div(
            style = "display: flex; align-items: center; gap: 20px;",
            actionButton(
              ns("run_validation"),
              label = tagList(icon("search"), " Run Validation"),
              class = "btn-primary"
            ),
            checkboxInput(
              ns("validation_complete"),
              "Validation reviewed — ready to proceed to cleaning",
              value = FALSE,
              width = "auto"
            )
          )
        )
      )
    ),

    br(),

    # ── Integrity check result (validate) ────────────────────────────────────────
    fluidRow(
      column(
        width = 6,
        h5(icon("shield"), " Integrity Check"),
        tags$p(
          style = "color: #666; font-size: 0.85em;",
          "Checks UUID, required columns, variable map, value map consistency."
        ),
        uiOutput(ns("integrity_banner"))
      ),
      column(
        width = 6,
        h5(icon("table"), " Schema Coverage"),
        tags$p(
          style = "color: #666; font-size: 0.85em;",
          "Summary of how many schema variables were matched in your file."
        ),
        uiOutput(ns("coverage_cards"))
      )
    ),

    br(),

    # ── Action guidance ──────────────────────────────────────────────────────────
    fluidRow(
      column(width = 12, uiOutput(ns("action_guidance")))
    ),

    br(),

    # ── Schema diagnostic table ──────────────────────────────────────────────────
    fluidRow(
      column(
        width = 12,
        h5(icon("list"), " Schema Diagnostic — Column Mapping"),
        tags$p(
          style = "color: #666; font-size: 0.85em;",
          "One row per expected schema variable. ",
          tags$strong(style = "color: #2a7a2a;", "Green"), " = matched and OK.  ",
          tags$strong(style = "color: #c0392b;", "Red"), " = issue — see the Issues column for details."
        ),
        div(
          style = "margin-bottom: 8px;",
          checkboxInput(ns("show_issues_only"), "Show issues only", value = FALSE)
        ),
        DT::DTOutput(ns("diag_table"))
      )
    )
  )
}


#' data_validation Server Function
#'
#' @noRd
mod_data_validation_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    # ── Local state ──────────────────────────────────────────────────────────────
    val_state <- reactiveValues(
      done           = FALSE,
      int_passed     = NULL,   # TRUE/FALSE — validate() result
      int_message    = NULL,   # error/warning text from validate()
      diag_df        = NULL    # data.frame from data_diagnose()
    )

    # ── Run validation ───────────────────────────────────────────────────────────
    observeEvent(input$run_validation, {
      iphra_try({

        hh_obj <- iphra_get_modules(session)$household_data
        iphra_assert(
          !is.null(hh_obj),
          "No data found in session. Go to the Data Import tab and import your files first."
        )

        val_state$done        <- FALSE
        val_state$int_passed  <- NULL
        val_state$int_message <- NULL
        val_state$diag_df     <- NULL

        # ── 1. validate() — integrity check ─────────────────────────────────────
        passed <- tryCatch({
          hh_obj$validate(stage = "raw")
          TRUE
        }, error = function(e) {
          val_state$int_message <- conditionMessage(e)
          FALSE
        }, warning = function(w) {
          val_state$int_message <- conditionMessage(w)
          TRUE
        })
        val_state$int_passed <- passed

        # ── 2. data_diagnose() — schema mapping coverage ─────────────────────────
        diag <- tryCatch({
          hh_obj$data_diagnose(stage = "raw")
        }, error = function(e) {
          iphra_message(paste("data_diagnose() failed:", conditionMessage(e)), origin = "Validation")
          NULL
        })
        val_state$diag_df <- diag
        val_state$done    <- TRUE

        iphra_message(
          paste("Validation complete. Integrity:", if (passed) "PASSED" else "FAILED"),
          origin = "Data Validation"
        )

      }, on_error = "warn", origin = "Data Validation: Run")
    })

    # ── Integrity banner ─────────────────────────────────────────────────────────
    output$integrity_banner <- renderUI({
      if (!val_state$done) {
        return(tags$div(
          style = "padding: 10px 14px; background: #e9ecef; border-radius: 4px; color: #666;",
          "Not yet run."
        ))
      }

      if (isTRUE(val_state$int_passed)) {
        bg  <- "#d4edda"; ico <- icon("check-circle"); lbl <- "Passed"
      } else {
        bg  <- "#f8d7da"; ico <- icon("times-circle"); lbl <- "Failed"
      }

      tags$div(
        style = paste0("padding: 10px 14px; background:", bg, "; border-radius: 4px;"),
        ico, tags$strong(paste0(" ", lbl)),
        if (!is.null(val_state$int_message))
          tags$div(
            style = "margin-top: 6px; font-size: 0.85em; color: #555;",
            val_state$int_message
          )
      )
    })

    # ── Coverage summary cards ────────────────────────────────────────────────────
    output$coverage_cards <- renderUI({
      if (!val_state$done || is.null(val_state$diag_df)) {
        return(tags$div(
          style = "padding: 10px 14px; background: #e9ecef; border-radius: 4px; color: #666;",
          "Not yet run."
        ))
      }

      df <- val_state$diag_df
      n_total    <- length(unique(df$required_variable))
      n_ok       <- length(unique(df$required_variable[df$issues == "ok"]))
      n_unmapped <- length(unique(df$required_variable[grepl("not mapped|not in dataset", df$issues)]))
      n_type_err <- length(unique(df$required_variable[grepl("coercible", df$issues)]))

      card <- function(value, label, color) {
        tags$span(
          style = paste0(
            "display:inline-block; text-align:center; padding:8px 16px; ",
            "margin-right:8px; border-radius:5px; background:", color, ";"
          ),
          tags$div(style = "font-size:1.5em; font-weight:bold;", value),
          tags$div(style = "font-size:0.78em; color:#555;", label)
        )
      }

      tags$div(
        card(n_total,    "Expected",   "#e9ecef"),
        card(n_ok,       "Matched",    "#d4edda"),
        card(n_unmapped, "Unmapped",   if (n_unmapped > 0) "#f8d7da" else "#d4edda"),
        card(n_type_err, "Type errors",if (n_type_err  > 0) "#fff3cd" else "#d4edda")
      )
    })

    # ── Action guidance ──────────────────────────────────────────────────────────
    output$action_guidance <- renderUI({
      if (!val_state$done) return(NULL)

      df   <- val_state$diag_df
      msgs <- list()

      # Integrity failed → fix the file
      if (!isTRUE(val_state$int_passed)) {
        msgs <- c(msgs, list(tags$div(
          style = "padding: 8px 14px; background: #f8d7da; border-radius: 4px; margin-bottom: 8px;",
          icon("times-circle"), tags$strong(" Action required — fix the file:"),
          tags$ul(
            style = "margin: 6px 0 0 0;",
            tags$li("Check that the file has a UUID column with no duplicates or empty values."),
            tags$li("Ensure required columns are present."),
            tags$li("Re-upload the corrected file in the Data Import tab and import again.")
          )
        )))
      }

      if (!is.null(df)) {
        has_unmapped   <- any(grepl("variable not mapped|not in dataset", df$issues))
        has_val_issues <- any(grepl("value not mapped|mapped values not in dataset", df$issues))
        has_type_err   <- any(grepl("coercible", df$issues))

        # Column mapping issues → repair variable maps
        if (has_unmapped) {
          msgs <- c(msgs, list(tags$div(
            style = "padding: 8px 14px; background: #fff3cd; border-radius: 4px; margin-bottom: 8px;",
            icon("wrench"), tags$strong(" Action required — fix column mapping:"),
            tags$ul(
              style = "margin: 6px 0 0 0;",
              tags$li("Some expected variables could not be matched to your columns."),
              tags$li(tagList(
                "Go to ", tags$strong("Settings → Repair Variable and Value Maps → Household Data"),
                " and map each missing variable to the correct column in your file."
              )),
              tags$li("Then click 'Run Validation' again.")
            )
          )))
        }

        # Value mapping issues → repair value maps
        if (has_val_issues) {
          msgs <- c(msgs, list(tags$div(
            style = "padding: 8px 14px; background: #fff3cd; border-radius: 4px; margin-bottom: 8px;",
            icon("wrench"), tags$strong(" Action required — fix value mapping:"),
            tags$ul(
              style = "margin: 6px 0 0 0;",
              tags$li("Some expected coded values (e.g. yes/no codes, food groups) were not found in your data."),
              tags$li(tagList(
                "Go to ", tags$strong("Settings → Repair Variable and Value Maps → Household Data"),
                " and map each missing value to the code used in your file."
              )),
              tags$li("Then click 'Run Validation' again.")
            )
          )))
        }

        # Type errors → fix the data
        if (has_type_err) {
          msgs <- c(msgs, list(tags$div(
            style = "padding: 8px 14px; background: #fff3cd; border-radius: 4px; margin-bottom: 8px;",
            icon("exclamation-triangle"), tags$strong(" Action required — fix column types:"),
            tags$ul(
              style = "margin: 6px 0 0 0;",
              tags$li("One or more columns cannot be converted to the required type (e.g. text in a numeric column)."),
              tags$li("Check those columns in your original file, correct the values, and re-upload.")
            )
          )))
        }

        # All clear
        if (!has_unmapped && !has_val_issues && !has_type_err && isTRUE(val_state$int_passed)) {
          msgs <- c(msgs, list(tags$div(
            style = "padding: 8px 14px; background: #d4edda; border-radius: 4px; margin-bottom: 8px;",
            icon("check-circle"),
            tags$strong(" All checks passed."),
            " Tick the checkbox above and proceed to the Data Cleaning tab."
          )))
        }
      }

      if (length(msgs) == 0) return(NULL)
      tagList(msgs)
    })

    # ── Diagnostic table ─────────────────────────────────────────────────────────
    output$diag_table <- DT::renderDT({
      req(val_state$done, !is.null(val_state$diag_df))
      df <- val_state$diag_df

      if (isTRUE(input$show_issues_only)) {
        df <- df[df$issues != "ok", , drop = FALSE]
      }

      DT::datatable(
        df,
        options   = list(scrollX = TRUE, pageLength = 20, dom = "tip"),
        rownames  = FALSE,
        selection = "none"
      ) |>
        DT::formatStyle(
          "issues",
          backgroundColor = DT::styleEqual("ok", "#d4edda", default = "#f8d7da")
        ) |>
        DT::formatStyle(
          "safely_coercible",
          backgroundColor = DT::styleEqual(
            c(TRUE, FALSE),
            c("transparent", "#fff3cd")
          )
        )
    })

    # ── Validation complete checkbox ──────────────────────────────────────────────
    observeEvent(input$validation_complete, {
      iphra_try({
        iphra_set_checkbox_status("data", "validation_complete",
                                  isTRUE(input$validation_complete), session)
      }, on_error = "warn", origin = "Data Validation: Checkbox")
    })

  })
}
