#' analysis_qual_health UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
# ============================================================
# IPHRA Qualitative Analysis Module – HEALTH
# ============================================================

mod_analysis_qual_health_ui <- function(id) {
  ns <- NS(id)
  tagList(

    # --- CSS for alignment and styling (unchanged from template) ---
    shiny::tags$style("
      .htDimHeader { background-color: #e0e0e0 !important; font-weight: 600 !important; }
      .htSummaryEditable { background-color: white !important; }
      .htCore td { white-space: normal !important; word-wrap: break-word !important; }

      .fsl-row {
        display: flex;
        align-items: center;
        margin-bottom: 10px;
      }
      .fsl-label {
        flex: 1;
        font-weight: 600;
        padding-right: 8px;
      }
      .fsl-btn-col {
        width: 35px;
        text-align: center;
      }
      .fsl-icon-btn {
        width: 30px !important;
        height: 30px !important;
        padding: 3px !important;
      }

      /* --- Horizontal Generate + Export buttons --- */
      .btn-row {
        display: flex;
        align-items: center;
        gap: 10px;
        margin-bottom: 15px;
        flex-wrap: wrap;
      }
      .btn-row .btn {
        flex: 1;
        white-space: normal;
      }
    "),

    shiny::fluidRow(
      shiny::column(
        width = 3,
        br(),

        # ---- Generate / Export + Analysis Complete (unchanged) ----
        shiny::div(
          class = "btn-row",
          shiny::actionButton(
            ns("generate_qual_analysis"),
            "Generate Qualitative Analysis",
            icon = shiny::icon("gear"),
            class = "btn-primary"
          ),
          shiny::actionButton(
            ns("export_qual_analysis"),
            "Export Qualitative Analysis",
            icon = shiny::icon("file-export"),
            class = "btn-warning"
          ),
          shiny::div(
            style = "display: flex; align-items: center; margin-left: 8px;",
            shiny::checkboxInput(
              ns("analysis_complete"),
              label = "Analysis Complete",
              value = FALSE,
              width = "auto"
            )
          )
        ),

        # ---- Add / Remove Rows per Dimension (updated to HEALTH list) ----
        shiny::div(class = "fsl-row",
                   shiny::span(class = "fsl-label", "Mortality"),
                   shiny::div(class = "fsl-btn-col",
                              shiny::actionButton(ns("add_A"), NULL, icon = shiny::icon("plus"), class = "btn-success fsl-icon-btn")
                   ),
                   shiny::div(class = "fsl-btn-col",
                              shiny::actionButton(ns("remove_A"), NULL, icon = shiny::icon("minus"), class = "btn-danger fsl-icon-btn")
                   )
        ),
        shiny::div(class = "fsl-row",
                   shiny::span(class = "fsl-label", "Health Status"),
                   shiny::div(class = "fsl-btn-col",
                              shiny::actionButton(ns("add_B"), NULL, icon = shiny::icon("plus"), class = "btn-success fsl-icon-btn")
                   ),
                   shiny::div(class = "fsl-btn-col",
                              shiny::actionButton(ns("remove_B"), NULL, icon = shiny::icon("minus"), class = "btn-danger fsl-icon-btn")
                   )
        ),
        shiny::div(class = "fsl-row",
                   shiny::span(class = "fsl-label", "Exposure to Disease"),
                   shiny::div(class = "fsl-btn-col",
                              shiny::actionButton(ns("add_C"), NULL, icon = shiny::icon("plus"), class = "btn-success fsl-icon-btn")
                   ),
                   shiny::div(class = "fsl-btn-col",
                              shiny::actionButton(ns("remove_C"), NULL, icon = shiny::icon("minus"), class = "btn-danger fsl-icon-btn")
                   )
        ),
        shiny::div(class = "fsl-row",
                   shiny::span(class = "fsl-label", "Health Service Availability"),
                   shiny::div(class = "fsl-btn-col",
                              shiny::actionButton(ns("add_D"), NULL, icon = shiny::icon("plus"), class = "btn-success fsl-icon-btn")
                   ),
                   shiny::div(class = "fsl-btn-col",
                              shiny::actionButton(ns("remove_D"), NULL, icon = shiny::icon("minus"), class = "btn-danger fsl-icon-btn")
                   )
        ),
        shiny::div(class = "fsl-row",
                   shiny::span(class = "fsl-label", "Health Service Accessibility"),
                   shiny::div(class = "fsl-btn-col",
                              shiny::actionButton(ns("add_E"), NULL, icon = shiny::icon("plus"), class = "btn-success fsl-icon-btn")
                   ),
                   shiny::div(class = "fsl-btn-col",
                              shiny::actionButton(ns("remove_E"), NULL, icon = shiny::icon("minus"), class = "btn-danger fsl-icon-btn")
                   )
        ),
        shiny::div(class = "fsl-row",
                   shiny::span(class = "fsl-label", "Health Service Quality"),
                   shiny::div(class = "fsl-btn-col",
                              shiny::actionButton(ns("add_F"), NULL, icon = shiny::icon("plus"), class = "btn-success fsl-icon-btn")
                   ),
                   shiny::div(class = "fsl-btn-col",
                              shiny::actionButton(ns("remove_F"), NULL, icon = shiny::icon("minus"), class = "btn-danger fsl-icon-btn")
                   )
        ),
        shiny::div(class = "fsl-row",
                   shiny::span(class = "fsl-label", "Health Service Utilization"),
                   shiny::div(class = "fsl-btn-col",
                              shiny::actionButton(ns("add_G"), NULL, icon = shiny::icon("plus"), class = "btn-success fsl-icon-btn")
                   ),
                   shiny::div(class = "fsl-btn-col",
                              shiny::actionButton(ns("remove_G"), NULL, icon = shiny::icon("minus"), class = "btn-danger fsl-icon-btn")
                   )
        ),
        shiny::div(class = "fsl-row",
                   shiny::span(class = "fsl-label", "Coverage of Preventive Services"),
                   shiny::div(class = "fsl-btn-col",
                              shiny::actionButton(ns("add_H"), NULL, icon = shiny::icon("plus"), class = "btn-success fsl-icon-btn")
                   ),
                   shiny::div(class = "fsl-btn-col",
                              shiny::actionButton(ns("remove_H"), NULL, icon = shiny::icon("minus"), class = "btn-danger fsl-icon-btn")
                   )
        )
      ),

      # --- Table output (unchanged container height) ---
      shiny::column(
        width = 9,
        br(),
        shiny::div(
          rhandsontable::rHandsontableOutput(ns("table"), height = "1000px")
        )
      )
    )
  )
}

#' analysis_qual_health Server Functions
#'
#' @noRd
mod_analysis_qual_health_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ---- Reactives (unchanged) ----
    summary_cache <- shiny::reactiveValues()
    suspend_hot <- shiny::reactiveVal(FALSE)
    redraw_trigger <- shiny::reactiveVal(0)

    # ---- Initial dataset (dimensions list only changed) ----
    rv <- shiny::reactiveValues(
      df = data.frame(
        Dimension = rep(
          c(
            "Mortality", "Health Status", "Exposure to Disease",
            "Health Service Availability", "Health Service Accessibility",
            "Health Service Quality", "Health Service Utilization",
            "Coverage of Preventive Services"
          ),
          each = 2
        ),
        Code = rep(c("C1", "C2"), 8),
        Source1 = "", Source2 = "", Source3 = "", Source4 = "",
        Source5 = "", Source6 = "", Source7 = "", Source8 = "",
        Summary = "",
        stringsAsFactors = FALSE
      )
    )

    # ---- Render table (renderer restored exactly from template) ----
    output$table <- rhandsontable::renderRHandsontable({
      df <- rv$df
      merges_json <- compute_merges(
        df,
        group_col = "Dimension",
        merge_cols = c("Summary")
      )
      rhandsontable::rhandsontable(df, rowHeaders = NULL, width = "100%", height = 400) %>%
        rhandsontable::hot_col("Dimension", width = 140, readOnly = TRUE) %>%
        rhandsontable::hot_cols(
          colWidths = c(140, 140, rep(100, length(grep("Source", names(df)))), 200),
          renderer = "
            function(instance, td, row, col, prop, value, cellProperties) {
              Handsontable.renderers.TextRenderer.apply(this, arguments);
              td.style.whiteSpace = 'normal';
              td.style.wordWrap = 'break-word';

              var colName = instance.colToProp(col);
              var dimHere = instance.getDataAtCell(row, 0);
              var dimPrev = (row > 0) ? instance.getDataAtCell(row - 1, 0) : null;
              var isHeader = (row === 0) || (dimHere !== '' && dimHere !== null && dimHere !== dimPrev);

              // Dimension column: always read-only + greyed
              if (colName === 'Dimension') {
                td.style.backgroundColor = '#e0e0e0';
                td.style.fontWeight = 'bold';
                cellProperties.readOnly = true;
              }

              // Summary column: header row styled differently; only header row carries value
              if (colName === 'Summary') {
                if (isHeader) {
                  td.style.backgroundColor = '#f2f2f2';
                  td.style.color = '#333';
                } else {
                  td.style.backgroundColor = '#ffffff';
                  td.style.color = '#000';
                }
                cellProperties.readOnly = false;   // editable (header row kept via cache logic)
                return td;
              }

              // For header rows, non-Dimension & non-Summary cells are read-only + shaded
              var lastCol = instance.countCols() - 1;
              if (isHeader && col !== 0 && col !== lastCol) {
                td.style.backgroundColor = '#f0f0f0';
                td.style.color = '#000';
                cellProperties.readOnly = true;
              }

              return td;
            }"
        ) %>%
        rhandsontable::hot_table(
          stretchH = "none",
          colHeaders = names(df),
          fixedColumnsLeft = 2,
          manualColumnResize = TRUE,
          manualRowResize = TRUE
        ) %>%
        htmlwidgets::onRender(sprintf("
          function(el, x) {
            var hot = this.hot;
            hot.updateSettings({
              mergeCells: %s,
              autoWrapRow: true,
              autoWrapCol: true
            });
          }", merges_json))
    })

    # ---- Observe add/remove buttons (IPHRA Observe Template) ----
    groups <- c(
      "Mortality", "Health Status", "Exposure to Disease",
      "Health Service Availability", "Health Service Accessibility",
      "Health Service Quality", "Health Service Utilization",
      "Coverage of Preventive Services"
    )
    ids <- LETTERS[1:length(groups)]

    purrr::walk2(ids, groups, ~shiny::observeEvent(input[[paste0("add_", .x)]], {
      iphra_try({
        
        # ────────────────────────────────────────────────
        # --- Validation & Preconditions ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Adding new row for { .y }..."),
                      origin = "analysis_qual_health:add_row")
        }, step = "mod_analysis_qual_health_server/adding_rows/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # --- Core Logic / Main Functionality ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          rv <- add_row(
          rv = rv,
          group_value = .y,
          summary_cache = summary_cache,
          suspend_hot = suspend_hot,
          restore_cached_summaries = restore_cached_summaries,
          session = session,
          redraw_trigger = redraw_trigger,
          group_col = "Dimension",
          summary_cols = c("Summary")
        )
        }, step = "mod_analysis_qual_health_server/adding_rows/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # --- Result Handling / Output Actions ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Row successfully added for { .y }."),
                      origin = "analysis_qual_health:add_row")
        }, step = "mod_analysis_qual_health_server/adding_rows/Result Handling")
        if (iphra_failed(result)) return(result)

}, on_error = "warn",
      origin = "analysis_qual_health:add_row",
      hint = "Check add_row logic or inputs.")
    }))

    purrr::walk2(ids, groups, ~shiny::observeEvent(input[[paste0("remove_", .x)]], {
      iphra_try({
        
        # ────────────────────────────────────────────────
        # --- Validation & Preconditions ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Removing row from { .y }..."),
                      origin = "analysis_qual_health:remove_row")
        }, step = "mod_analysis_qual_health_server/removing_rows/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # --- Core Logic / Main Functionality ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          rv <- remove_row(
          rv = rv,
          group_value = .y,
          summary_cache = summary_cache,
          suspend_hot = suspend_hot,
          restore_cached_summaries = restore_cached_summaries,
          session = session,
          redraw_trigger = redraw_trigger,
          group_col = "Dimension",
          summary_cols = c("Summary")
        )
        }, step = "mod_analysis_qual_health_server/removing_rows/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # --- Result Handling / Output Actions ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Row successfully removed from { .y }."),
                      origin = "analysis_qual_health:remove_row")
        }, step = "mod_analysis_qual_health_server/removing_rows/Result Handling")
        if (iphra_failed(result)) return(result)

}, on_error = "warn",
      origin = "analysis_qual_health:remove_row",
      hint = "Check remove_row logic or inputs.")
    }))

    # ---- Dummy observers for buttons/checkbox (template-consistent) ----
    shiny::observeEvent(input$generate_qual_analysis, {
      iphra_try({
        # Validation & Preconditions
        iphra_message("Starting qualitative analysis generation...",
                      origin = "analysis_qual_health:generate")
        # Core Logic / Main Functionality
        # session$userData$analysis$generate_qualitative()  # future logic
        # Result Handling / Output Actions
        iphra_message("Qualitative analysis generated (dummy).",
                      origin = "analysis_qual_health:generate")
      }, on_error = "warn",
      origin = "analysis_qual_health:generate",
      hint = "Error in analysis generation.")
    })

    shiny::observeEvent(input$export_qual_analysis, {
      iphra_try({
        iphra_message("Preparing qualitative analysis export...",
                      origin = "analysis_qual_health:export")
        # session$userData$analysis$export_qualitative()    # future logic
        iphra_message("Qualitative analysis export complete (dummy).",
                      origin = "analysis_qual_health:export")
      }, on_error = "warn",
      origin = "analysis_qual_health:export",
      hint = "Error during export.")
    })

    shiny::observeEvent(input$analysis_complete, {
      iphra_try({
        # Validation & Preconditions
        status <- if (isTRUE(input$analysis_complete)) "checked" else "unchecked"
        iphra_message(iphra_txt("Analysis Complete checkbox { status }."),
                      origin = "analysis_qual_health:complete")
        # Core Logic / Main Functionality
        # session$userData$analysis$set_complete(status = input$analysis_complete)  # future logic
        # Result Handling / Output Actions
        iphra_message("Analysis completion state recorded (dummy).",
                      origin = "analysis_qual_health:complete")
      }, on_error = "warn",
      origin = "analysis_qual_health:complete",
      hint = "Checkbox state handling error.")
    })

    # ---- Cache and restore summaries (restored verbatim from template) ----
    table_debounced <- shiny::debounce(reactive(input$table), 100)
    shiny::observeEvent(table_debounced(), {
      if (is.null(table_debounced()) || isTRUE(suspend_hot())) return()
      df_new <- rhandsontable::hot_to_r(table_debounced())

      n_new <- nrow(df_new); n_old <- nrow(rv$df)
      if (n_old >= n_new) {
        df_new$Dimension <- rv$df$Dimension[seq_len(n_new)]
      } else {
        ext <- rep(tail(rv$df$Dimension, 1L), n_new - n_old)
        df_new$Dimension <- c(rv$df$Dimension, ext)
      }

      group_rows <- get_group_rows(df_new, group_col = "Dimension")
      changed <- FALSE
      for (dim in names(group_rows)) {
        rows <- group_rows[[dim]]
        if (length(rows) == 0) next
        top <- rows[1]
        rest <- if (length(rows) > 1) rows[-1] else integer(0)
        group_summaries <- trimws(df_new$Summary[rows])
        chosen <- if (!is.na(group_summaries[1]) && nzchar(group_summaries[1])) {
          group_summaries[1]
        } else {
          idx <- which(nzchar(group_summaries) & !is.na(group_summaries))
          if (length(idx)) group_summaries[idx[1]] else ""
        }

        if (!identical(df_new$Summary[top], chosen)) {
          df_new$Summary[top] <- chosen
          changed <- TRUE
        }
        if (length(rest)) {
          if (any(nzchar(df_new$Summary[rest]) | is.na(df_new$Summary[rest]))) {
            df_new$Summary[rest] <- ""
            changed <- TRUE
          }
        }

        if (nzchar(chosen)) {
          old_val <- summary_cache[[dim]]
          if (is.null(old_val) || !identical(old_val, chosen)) summary_cache[[dim]] <- chosen
        } else if (!is.null(summary_cache[[dim]]) && summary_cache[[dim]] != "") {
          df_new$Summary[top] <- summary_cache[[dim]]
          changed <- TRUE
        }
      }

      if (changed && !identical(df_new, rv$df)) {
        suspend_hot(TRUE)
        rv$df <- df_new
        session$onFlushed(function() suspend_hot(FALSE), once = TRUE)
      }

      rv <- restore_cached_summaries(rv, summary_cache, group_col = "Dimension", summary_col = "Summary")
    }, ignoreInit = TRUE)
  })
}

## To be copied in the UI
# mod_analysis_qual_health_ui("analysis_qual_health_1")

## To be copied in the server
# mod_analysis_qual_health_server("analysis_qual_health_1")

