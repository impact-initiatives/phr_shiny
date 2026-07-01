#' quality_fsl UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_quality_fsl_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(),

    # --- Row 1: Main Action Buttons + Checkbox ---
    fluidRow(
      column(
        width = 12,
        div(
          style = "display: flex; align-items: center; gap: 12px;",

          # Generate FSL Quality Report
          actionButton(
            ns("generate_fsl_quality"),
            "Generate FSL Quality Report",
            class = "btn-primary"
          ),

          # Export FSL Quality Report (downloadButton for real file export)
          downloadButton(
            ns("export_fsl_quality"),
            "Export FSL Quality Report",
            class = "btn-warning"
          ),

          # Inline checkbox aligned with buttons
          tags$div(
            style = "display: flex; align-items: center; margin-top: 3px;",
            tags$input(
              id = ns("quality_validated_fsl"),
              type = "checkbox",
              style = "margin-right: 6px;"
            ),
            tags$label(
              `for` = ns("quality_validated_fsl"),
              "Quality Validated",
              style = "margin-bottom: 0; font-weight: normal;"
            )
          )
        )
      )
    ),

    br(),

    # --- Pipeline status ---
    fluidRow(
      column(12, uiOutput(ns("quality_status")))
    ),

    br(),

    # --- Row 2: Table + Visualization ---
    fluidRow(

      # Column 1: Table Viewer
      column(
        width = 6,
        h4("FSL Quality Table Viewer"),
        fluidRow(
          column(
            width = 6,
            selectInput(
              ns("table_fsl_selector"),
              label = "Choose Table:",
              choices = c("No tables yet — generate report first"),
              selected = NULL
            )
          ),
          column(
            width = 6,
            selectInput(
              ns("select_strata_fsl"),
              label = "Select Strata:",
              choices = NULL
            )
          )
        ),
        br(),
        reactable::reactableOutput(ns("table_fsl_view"))
      ),

      # Column 2: Visualization
      column(
        width = 6,
        h4("FSL Quality — Penalty Score Overview"),
        plotOutput(ns("quality_plot_fsl"), height = "400px")
      )
    )
  )
}

#' quality_fsl Server Functions
#'
#' @noRd
mod_quality_fsl_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Local store for the analytics object ──────────────────────────────────
    fsl_analytics_obj <- reactiveVal(NULL)

    # ── Pipeline status ────────────────────────────────────────────────────────
    quality_state <- reactiveValues(
      generated = FALSE,
      score     = NA_real_,
      message   = "Run 'Generate FSL Quality Report' to start."
    )

    output$quality_status <- renderUI({
      color <- if (isTRUE(quality_state$generated)) "#d4edda" else "#fff3cd"
      tags$div(
        style = paste0("padding: 8px 14px; background:", color, "; border-radius:4px; font-size:0.9em;"),
        if (isTRUE(quality_state$generated))
          tags$span("\u2705 Quality checks complete  ")
        else
          tags$span("\u274c Quality checks not yet run  "),
        if (!is.na(quality_state$score))
          tags$strong(paste0(" | Overall score: ", round(quality_state$score * 100, 1), "%")),
        tags$span(style = "margin-left:16px; color:#555;", quality_state$message)
      )
    })

    # =====================================================
    # --- Observer: Generate FSL Quality Report -----------
    # =====================================================
    observeEvent(input$generate_fsl_quality, {
      iphra_try({

        # ── 1. Pre-conditions ────────────────────────────────────────────────
        result <- iphra_try_step({
          hh_obj <- iphra_get_modules(session)$household_data
          iphra_assert(!is.null(hh_obj), "No household data in session. Import data first.")

          # Use clean data if available, else fall back to standardized
          stage <- if (isTRUE(hh_obj$cleaned)) "clean" else {
            iphra_assert(isTRUE(hh_obj$standardized),
              "Data must be standardized (or cleaned) before running quality checks. Use the Cleaning Log tab first.")
            "standardized"
          }

          list(hh_obj = hh_obj, stage = stage)
        }, step = "Pre-conditions")
        if (iphra_failed(result)) return(result)
        hh_obj <- result$hh_obj
        stage  <- result$stage

        # ── 2. Generate analytics & run quality checks ───────────────────────
        result <- iphra_try_step({
          quality_state$message <- paste0("Generating FSL analytics from '", stage, "' data...")

          fsl_an <- hh_obj$generate_data_analytics(stage = stage, type = "fsl")
          iphra_assert(!is.null(fsl_an), "generate_data_analytics() returned NULL.")

          quality_state$message <- "Running FSL quality checks..."
          fsl_an$run_quality_checks()

          quality_state$score    <- fsl_an$overall_score
          quality_state$generated <- TRUE
          quality_state$message  <- paste0(
            "Quality checks complete on '", stage, "' data. ",
            length(fsl_an$plausibility_results), " checks run."
          )

          fsl_an
        }, step = "Run quality checks")
        if (iphra_failed(result)) return(result)
        fsl_an <- result

        # ── 3. Store & update UI ─────────────────────────────────────────────
        result <- iphra_try_step({
          # Store in session and local reactive
          iphra_set_module("fsl_analytics", fsl_an, session)
          fsl_analytics_obj(fsl_an)

          # Populate table selector with available plausibility tables
          plaus_tables <- names(fsl_an$tables[["plausibility"]])
          if (length(plaus_tables) == 0) plaus_tables <- character(0)

          # Also add any other top-level tables (base, survey_design, etc.)
          other_tables <- setdiff(names(fsl_an$tables), "plausibility")
          all_table_choices <- c(
            if (length(plaus_tables) > 0) setNames(
              paste0("plausibility__", plaus_tables), paste0("[Quality] ", plaus_tables)
            ),
            if (length(other_tables) > 0) setNames(
              other_tables, paste0("[Analysis] ", other_tables)
            )
          )

          if (length(all_table_choices) > 0) {
            updateSelectInput(session, "table_fsl_selector",
              choices  = all_table_choices,
              selected = all_table_choices[[1]]
            )
          } else {
            updateSelectInput(session, "table_fsl_selector",
              choices = c("No tables generated"),
              selected = "No tables generated"
            )
          }

          # Checkbox status
          iphra_set_checkbox_status("quality", "fsl_quality_complete", TRUE, session)
          iphra_set_unsaved_changes(TRUE, session)

          showNotification(
            paste0("FSL quality checks complete. Score: ",
              if (!is.na(fsl_an$overall_score)) paste0(round(fsl_an$overall_score * 100, 1), "%")
              else "N/A"
            ),
            type = "message", duration = 5
          )
          iphra_message("FSL quality checks completed.", origin = "Quality FSL: Generate")
        }, step = "Store results")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin   = "Quality FSL: Generate Report",
      hint     = "Ensure data has been imported and cleaned before generating quality report."
      )
    })

    # ── Reactive: get selected table ───────────────────────────────────────────
    selected_table_data <- reactive({
      req(fsl_analytics_obj())
      req(input$table_fsl_selector)
      fsl_an  <- fsl_analytics_obj()
      sel     <- input$table_fsl_selector

      if (startsWith(sel, "plausibility__")) {
        key <- sub("^plausibility__", "", sel)
        tbl <- fsl_an$tables[["plausibility"]][[key]]
      } else {
        tbl <- fsl_an$tables[[sel]]
      }

      # Coerce gt/flextable objects to data frame if needed
      if (inherits(tbl, "data.frame")) tbl
      else if (inherits(tbl, "gt_tbl")) NULL   # can't reactable a gt; show message
      else if (is.list(tbl)) as.data.frame(do.call(rbind, tbl))
      else NULL
    })

    # ── Update strata selector from penalty_summary ────────────────────────────
    observe({
      req(fsl_analytics_obj())
      fsl_an <- fsl_analytics_obj()
      penalty_tbl <- fsl_an$tables[["plausibility"]][["penalty_summary"]]
      if (!is.null(penalty_tbl) && is.data.frame(penalty_tbl)) {
        strata_col <- intersect(c("stratum", "strata", "Strata", "group"), names(penalty_tbl))
        if (length(strata_col) > 0) {
          strata_vals <- unique(penalty_tbl[[strata_col[1]]])
          strata_vals <- strata_vals[!is.na(strata_vals)]
          updateSelectInput(session, "select_strata_fsl",
            choices  = c("All", strata_vals),
            selected = "All"
          )
        }
      }
    })

    # ── Render table ───────────────────────────────────────────────────────────
    output$table_fsl_view <- reactable::renderReactable({
      tbl <- selected_table_data()
      req(!is.null(tbl) && nrow(tbl) > 0)

      # Optional strata filter
      if (!is.null(input$select_strata_fsl) && input$select_strata_fsl != "All") {
        strata_col <- intersect(c("stratum", "strata", "Strata", "group"), names(tbl))
        if (length(strata_col) > 0)
          tbl <- tbl[tbl[[strata_col[1]]] == input$select_strata_fsl, , drop = FALSE]
      }

      reactable::reactable(
        tbl,
        bordered    = TRUE,
        striped     = TRUE,
        highlight   = TRUE,
        resizable   = TRUE,
        pagination  = FALSE,
        style = list(height = "450px", overflowY = "auto", width = "100%", fontSize = "11px")
      )
    })

    # ── Render penalty score bar chart ─────────────────────────────────────────
    output$quality_plot_fsl <- renderPlot({
      req(fsl_analytics_obj())
      fsl_an <- fsl_analytics_obj()
      results <- fsl_an$plausibility_results
      req(length(results) > 0)

      # Build summary data frame for plotting
      df <- do.call(rbind, lapply(names(results), function(nm) {
        r <- results[[nm]]
        score_pct <- if (!is.null(r$penalty) && !is.null(r$max_penalty) && r$max_penalty > 0)
          round((1 - r$penalty / r$max_penalty) * 100, 1)
        else NA_real_
        data.frame(
          check    = if (!is.null(r$check_name)) r$check_name else nm,
          score    = score_pct,
          passed   = isTRUE(r$passed),
          stringsAsFactors = FALSE
        )
      }))
      df <- df[!is.na(df$score), , drop = FALSE]
      req(nrow(df) > 0)

      df$check <- factor(df$check, levels = df$check[order(df$score)])

      ggplot2::ggplot(df, ggplot2::aes(x = check, y = score, fill = passed)) +
        ggplot2::geom_col(width = 0.65) +
        ggplot2::geom_hline(yintercept = 80, linetype = "dashed", colour = "grey40") +
        ggplot2::scale_fill_manual(
          values = c("TRUE" = "#4CAF50", "FALSE" = "#F44336"),
          labels = c("TRUE" = "Passed", "FALSE" = "Failed"),
          name   = NULL
        ) +
        ggplot2::scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
        ggplot2::coord_flip() +
        ggplot2::labs(
          title = "FSL Quality Check Scores",
          x     = NULL,
          y     = "Score (%)"
        ) +
        ggplot2::theme_minimal(base_size = 12)
    })

    # =====================================================
    # --- Download Handler: Export FSL Quality Report ----
    # =====================================================
    output$export_fsl_quality <- downloadHandler(
      filename = function() {
        paste0("fsl_quality_report_", format(Sys.Date(), "%Y%m%d"), ".xlsx")
      },
      content = function(file) {
        iphra_try({
          fsl_an <- fsl_analytics_obj()
          iphra_assert(!is.null(fsl_an), "No FSL quality results to export. Run the report first.")

          plaus_tables <- fsl_an$tables[["plausibility"]]
          iphra_assert(
            !is.null(plaus_tables) && length(plaus_tables) > 0,
            "No plausibility tables found to export."
          )

          # Collect only data.frame sheets
          sheets <- Filter(is.data.frame, plaus_tables)
          iphra_assert(length(sheets) > 0, "No data frame tables available to export.")

          openxlsx::write.xlsx(sheets, file)
          iphra_message("FSL quality report exported.", origin = "Quality FSL: Export")
        }, on_error = "warn", origin = "Quality FSL: Export")
      }
    )

    # =====================================================
    # --- Observer: Quality Validated Checkbox -----------
    # =====================================================
    observeEvent(input$quality_validated_fsl, {
      iphra_try({
        iphra_set_checkbox_status(
          "quality", "fsl_quality_complete",
          isTRUE(input$quality_validated_fsl), session
        )
        iphra_message(
          paste("FSL quality validation status:", input$quality_validated_fsl),
          origin = "Quality FSL: Validation Checkbox"
        )
      }, on_error = "warn", origin = "Quality FSL: Validation Checkbox")
    })

  })
}

## To be copied in the UI
# mod_quality_fsl_ui("quality_fsl_1")

## To be copied in the server
# mod_quality_fsl_server("quality_fsl_1")
