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

    # --- Row 1: Action Buttons + Checkbox ---
    fluidRow(
      column(
        width = 12,
        div(
          style = "display: flex; align-items: center; gap: 12px; flex-wrap:wrap;",
          actionButton(ns("generate_fsl_quality"), "Generate FSL Quality Report", class = "btn-primary"),
          downloadButton(ns("export_fsl_quality"), "Export FSL Quality Report", class = "btn-warning"),
          downloadButton(ns("download_fsl_input_data"),
                         tagList(icon("table"), " Input Data (.xlsx)"),
                         class = "btn-default btn-sm",
                         title = "Download the standardized/clean dataset phr uses for FSL quality checks"),
          tags$div(
            style = "display: flex; align-items: center; margin-top: 3px;",
            tags$input(id = ns("quality_validated_fsl"), type = "checkbox", style = "margin-right: 6px;"),
            tags$label(`for` = ns("quality_validated_fsl"), "Quality Validated",
                       style = "margin-bottom: 0; font-weight: normal;")
          )
        )
      )
    ),

    br(),

    # --- Pipeline status ---
    fluidRow(column(12, uiOutput(ns("quality_status")))),

    br(),

    # --- Step-by-step tabset ---
    tabsetPanel(
      id = ns("fsl_tabs"),

      # ── Tab 1: Analysis Results ──────────────────────────────────────────────
      # \u2500\u2500 Tab 0: Mapping \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
      tabPanel(
        "Mapping",
        br(),
        tags$p(
          style = "color:#555; font-size:0.88em;",
          icon("info-circle"),
          " Shows the variable and value mappings phr will use after ",
          tags$code("standardize()"), ". ",
          "Rows with empty mapped column or codes indicate unmapped roles \u2014 ",
          "go to Data Validation to fix them before generating the report."
        ),
        fluidRow(
          column(
            width = 5,
            h5(style = "margin-top:0;", icon("arrows-h"), " Variable mapping (FSL roles)"),
            DT::DTOutput(ns("fsl_var_mapping_tbl"))
          ),
          column(
            width = 7,
            h5(style = "margin-top:0;", icon("exchange"), " Value mapping (FSL roles)"),
            DT::DTOutput(ns("fsl_val_mapping_tbl"))
          )
        ),
        br()
      ),

      tabPanel(
        "1 \u00b7 Analysis Results",
        br(),
        tabsetPanel(
          tabPanel(
            "Base (unweighted)",
            br(),
            rhandsontable::rHandsontableOutput(ns("analysis_base_table"))
          ),
          tabPanel(
            "Survey Design (weighted)",
            br(),
            rhandsontable::rHandsontableOutput(ns("analysis_survey_table"))
          )
        )
      ),

      # ── Tab 2: Plausibility Results ──────────────────────────────────────────
      tabPanel(
        "2 \u00b7 Plausibility Results",
        br(),
        fluidRow(
          column(
            width = 6,
            h4("All checks — summary"),
            rhandsontable::rHandsontableOutput(ns("plausibility_summary_table"))
          ),
          column(
            width = 6,
            h4("Penalty Score Overview"),
            plotOutput(ns("quality_plot_fsl"), height = "380px")
          )
        ),
        br(),
        downloadButton(ns("download_plaus_results"), "Download Plausibility Results (.xlsx)", class = "btn-sm btn-info"),
        br(), tags$hr(),
        h4("Inspect individual check"),
        fluidRow(
          column(
            width = 4,
            selectInput(ns("plaus_check_selector"), "Select check:",
                        choices = c("No results yet"))
          )
        ),
        verbatimTextOutput(ns("plaus_check_detail"))
      ),

      # ── Tab 3: Quality Issues Log ────────────────────────────────────────────
      tabPanel(
        "3 \u00b7 Quality Issues Log",
        br(),
        rhandsontable::rHandsontableOutput(ns("quality_issues_table"))
      ),

      # ── Tab 4: Plausibility Tables ───────────────────────────────────────────
      tabPanel(
        "4 \u00b7 Plausibility Tables",
        br(),
        fluidRow(
          column(
            width = 5,
            selectInput(ns("table_fsl_selector"), "Choose Table:",
                        choices = c("No tables yet \u2014 generate report first"))
          ),
          column(
            width = 4,
            selectInput(ns("select_strata_fsl"), "Filter by Strata:", choices = NULL)
          ),
          column(
            width = 3,
            br(),
            downloadButton(ns("download_all_plaus_tables"), "Download All Tables (.xlsx)", class = "btn-sm btn-info")
          )
        ),
        uiOutput(ns("table_fsl_view"))
      ),

      # ── Tab 5: Visualizations ────────────────────────────────────────────────
      tabPanel(
        "5 \u00b7 Visualizations",
        br(),
        fluidRow(
          column(
            width = 3,
            selectInput(ns("viz_group"), "Output Group:",
                        choices = c("overall", "enumerator", "strata", "base", "survey_design"))
          ),
          column(
            width = 3,
            uiOutput(ns("viz_subgroup_ui"))
          ),
          column(
            width = 6,
            selectInput(ns("viz_name"), "Select Plot:", choices = NULL)
          )
        ),
        fluidRow(
          column(
            width = 12,
            div(
              style = "display:flex; gap:8px; margin-bottom:10px;",
              downloadButton(ns("download_viz_plot"), "Download Plot (.png)",  class = "btn-sm btn-info"),
              downloadButton(ns("download_viz_data"), "Download Data (.xlsx)", class = "btn-sm btn-info")
            )
          )
        ),
        plotOutput(ns("viz_plot"), height = "520px", width = "100%")
      ),

      # ── Tab 6: Debug ─────────────────────────────────────────────────────────
      tabPanel(
        "Debug",
        br(),
        div(
          style = "display:flex; gap:10px; margin-bottom:10px;",
          downloadButton(ns("download_fsl_tables"),    "Download plausibility tables (.xlsx)", class = "btn-info btn-sm"),
          downloadButton(ns("download_fsl_base_data"), "Download fsl_an base data (.xlsx)",    class = "btn-info btn-sm")
        ),
        verbatimTextOutput(ns("fsl_obj_structure"))
      )
    ),

    br()
  )
}

#' quality_fsl Server Functions
#'
#' @noRd
mod_quality_fsl_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Suppress phr notifications during bulk operations ─────────────────────
    with_silent_notify <- function(expr) {
      shiny_ns <- asNamespace("shiny")
      old_fn   <- get("showNotification", envir = shiny_ns)
      unlockBinding("showNotification", shiny_ns)
      assign("showNotification", function(ui = "", type = "default", ...) {
        if (identical(type, "error")) old_fn(ui, type = type, ...)
        invisible(NULL)
      }, envir = shiny_ns)
      on.exit({
        assign("showNotification", old_fn, envir = shiny_ns)
        lockBinding("showNotification", shiny_ns)
      }, add = TRUE)
      force(expr)
    }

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

        result <- iphra_try_step({
          hh_obj <- iphra_get_modules(session)$household_data
          iphra_assert(!is.null(hh_obj), "No household data in session. Import data first.")
          stage <- if (isTRUE(hh_obj$cleaned)) "clean" else {
            iphra_assert(isTRUE(hh_obj$standardized),
              "Data must be standardized (or cleaned) before running quality checks.")
            "standardized"
          }
          list(hh_obj = hh_obj, stage = stage)
        }, step = "Pre-conditions")
        if (iphra_failed(result)) {
          err_raw    <- result$error %||% ""
          err_detail <- trimws(gsub("^\\[IPHRA::TryError\\]\\s*[^:]*:\\s*", "", err_raw))
          quality_state$message <- if (nzchar(err_detail))
            paste0("Generation failed: ", err_detail)
          else
            "Generation failed — see error notification above for details."
          return(invisible(NULL))
        }
        hh_obj <- result$hh_obj
        stage  <- result$stage

        # Enforce schema-numeric types before passing data to analytics
        # (add_fcs/add_rcsi may leave score columns as character if they fail silently)
        tryCatch({
          vsch_path <- file.path(system.file("resources", package = "phr"),
                                 "variable_schema_data_household_template.xlsx")
          if (file.exists(vsch_path)) {
            vsch <- tryCatch(as.data.frame(readxl::read_excel(vsch_path)),
                             error = function(e) NULL)
            if (!is.null(vsch) && all(c("variable", "type") %in% names(vsch))) {
              numeric_roles <- unique(trimws(as.character(vsch$variable[
                !is.na(vsch$type) & trimws(as.character(vsch$type)) == "numeric" &
                !is.na(vsch$variable) & nzchar(trimws(as.character(vsch$variable)))
              ])))
              target_field <- if (stage == "clean") "clean_data" else "standardized_data"
              stage_data   <- tryCatch(hh_obj[[target_field]], error = function(e) NULL)
              if (!is.null(stage_data) && is.data.frame(stage_data)) {
                for (col in numeric_roles) {
                  if (col %in% names(stage_data) && is.character(stage_data[[col]]))
                    hh_obj[[target_field]][[col]] <- suppressWarnings(as.numeric(stage_data[[col]]))
                }
              }
            }
          }
        }, error = function(e) NULL)

        result <- iphra_try_step({
          quality_state$message <- paste0("Generating FSL analytics from '", stage, "' data...")
          fsl_an <- with_silent_notify(
            hh_obj$generate_data_analytics(stage = stage, type = "fsl")
          )
          iphra_assert(!is.null(fsl_an), "generate_data_analytics() returned NULL.")

          quality_state$message <- "Step 1/3: run_analysis()..."
          with_silent_notify(fsl_an$run_analysis())

          quality_state$message <- "Step 2/3: run_quality_checks()..."
          with_silent_notify(fsl_an$run_quality_checks())

          quality_state$message <- "Step 3/3: run_outputs()..."
          with_silent_notify(fsl_an$run_outputs())

          quality_state$score     <- fsl_an$overall_score / 100
          quality_state$generated <- TRUE
          quality_state$message   <- paste0(
            "All steps complete on '", stage, "' data. ",
            length(fsl_an$plausibility_results), " checks run."
          )
          fsl_an
        }, step = "Run quality checks")
        if (iphra_failed(result)) {
          err <- result$error %||% "Unknown error."
          quality_state$message <- err
          showNotification(err, type = "error", duration = NULL)
          return(invisible(NULL))
        }
        fsl_an <- result

        result <- iphra_try_step({
          iphra_set_module("fsl_analytics", fsl_an, session)
          fsl_analytics_obj(fsl_an)

          # Plausibility check selector
          check_names <- names(fsl_an$plausibility_results)
          if (length(check_names) > 0)
            updateSelectInput(session, "plaus_check_selector",
              choices = check_names, selected = check_names[[1]])

          # Plausibility table selector
          plaus_tables <- names(fsl_an$tables[["plausibility"]])
          other_tables <- setdiff(names(fsl_an$tables), "plausibility")
          all_table_choices <- c(
            if (length(plaus_tables) > 0) setNames(
              paste0("plausibility__", plaus_tables), paste0("[Plausibility] ", plaus_tables)),
            if (length(other_tables) > 0) setNames(
              other_tables, paste0("[Other] ", other_tables))
          )
          if (length(all_table_choices) > 0)
            updateSelectInput(session, "table_fsl_selector",
              choices = all_table_choices, selected = all_table_choices[[1]])
          else
            updateSelectInput(session, "table_fsl_selector",
              choices = c("No tables generated"), selected = "No tables generated")

          iphra_set_checkbox_status("quality", "fsl_quality_complete", TRUE, session)
          iphra_set_unsaved_changes(TRUE, session)

          showNotification(
            paste0("FSL quality checks complete. Score: ",
              if (!is.na(fsl_an$overall_score)) paste0(round(fsl_an$overall_score, 1), "%") else "N/A"),
            type = "message", duration = 5
          )
          iphra_message("FSL quality checks completed.", origin = "Quality FSL: Generate")
        }, step = "Store results")
        if (iphra_failed(result)) {
          err <- result$error %||% "Unknown error."
          quality_state$message <- err
          showNotification(err, type = "error", duration = NULL)
          return(invisible(NULL))
        }

      },
      on_error = "warn",
      origin   = "Quality FSL: Generate Report",
      hint     = "Ensure data has been imported and cleaned before generating quality report."
      )
    })

    # =====================================================
    # --- Tab 1: Analysis Results -------------------------
    # =====================================================

    render_analysis_tab <- function(field_name) {
      rhandsontable::renderRHandsontable({
        req(fsl_analytics_obj())
        fsl_an <- fsl_analytics_obj()
        res    <- fsl_an$analysis_results
        validate(need(!is.null(res),
          "No analysis results yet — run 'Generate FSL Quality Report' first."))
        df <- res[[field_name]]
        validate(need(is.data.frame(df) && nrow(df) > 0,
          paste0("analysis_results$", field_name, " is empty or not a data frame.")))
        rhandsontable::rhandsontable(df, readOnly = TRUE, height = 450, width = "100%") |>
          rhandsontable::hot_table(stretchH = "all")
      })
    }

    output$analysis_base_table   <- render_analysis_tab("base")
    output$analysis_survey_table <- render_analysis_tab("survey_design")

    # =====================================================
    # --- Tab 2: Plausibility Results ---------------------
    # =====================================================

    output$plausibility_summary_table <- rhandsontable::renderRHandsontable({
      req(fsl_analytics_obj())
      results <- fsl_analytics_obj()$plausibility_results
      validate(need(length(results) > 0, "No plausibility results yet."))

      df <- do.call(rbind, lapply(names(results), function(nm) {
        r         <- results[[nm]]
        score_pct <- if (!is.null(r$penalty) && !is.null(r$max_penalty) && r$max_penalty > 0)
          round((1 - r$penalty / r$max_penalty) * 100, 1) else NA_real_
        data.frame(
          Check          = if (!is.null(r$check_name)) r$check_name else nm,
          Key            = nm,
          Penalty        = r$penalty     %||% NA_real_,
          Max_Penalty    = r$max_penalty %||% NA_real_,
          Score_pct      = score_pct,
          Test_statistic = round(r$test_statistic %||% NA_real_, 4),
          Status         = if (!is.na(score_pct)) ifelse(score_pct >= 80, "OK", "Issue") else "?",
          stringsAsFactors = FALSE
        )
      }))

      score_renderer <- htmlwidgets::JS("
        function(instance, td, row, col, prop, value, cellProperties) {
          Handsontable.renderers.NumericRenderer.apply(this, arguments);
          if (value !== null && value >= 80) {
            td.style.color = '#2e7d32'; td.style.fontWeight = 'bold';
          } else {
            td.style.color = '#c62828'; td.style.fontWeight = 'bold';
          }
        }
      ")
      status_renderer <- htmlwidgets::JS("
        function(instance, td, row, col, prop, value, cellProperties) {
          Handsontable.renderers.TextRenderer.apply(this, arguments);
          if (value === 'OK') {
            td.style.color = '#2e7d32'; td.style.fontWeight = 'bold';
          } else {
            td.style.color = '#c62828'; td.style.fontWeight = 'bold';
          }
        }
      ")

      rhandsontable::rhandsontable(df, readOnly = TRUE, height = 350, width = "100%") |>
        rhandsontable::hot_table(stretchH = "all") |>
        rhandsontable::hot_col("Score_pct", renderer = score_renderer) |>
        rhandsontable::hot_col("Status",    renderer = status_renderer)
    })

    output$quality_plot_fsl <- renderPlot({
      req(fsl_analytics_obj())
      results <- fsl_analytics_obj()$plausibility_results
      req(length(results) > 0)

      df <- do.call(rbind, lapply(names(results), function(nm) {
        r         <- results[[nm]]
        score_pct <- if (!is.null(r$penalty) && !is.null(r$max_penalty) && r$max_penalty > 0)
          round((1 - r$penalty / r$max_penalty) * 100, 1) else NA_real_
        data.frame(
          check  = if (!is.null(r$check_name)) r$check_name else nm,
          score  = score_pct,
          passed = !is.na(score_pct) && score_pct >= 80,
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
          labels = c("TRUE" = "\u2265 80% (OK)", "FALSE" = "< 80% (Issue)"),
          name   = NULL) +
        ggplot2::scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "FSL Quality Check Scores", x = NULL, y = "Score (%)") +
        ggplot2::theme_minimal(base_size = 12)
    })

    # Individual check detail
    output$plaus_check_detail <- renderPrint({
      req(fsl_analytics_obj())
      req(input$plaus_check_selector)
      results <- fsl_analytics_obj()$plausibility_results
      key     <- input$plaus_check_selector
      validate(need(key %in% names(results), paste0("Check '", key, "' not found.")))
      r <- results[[key]]
      cat(sprintf("=== plausibility_results[['%s']] ===\n\n", key))
      cat("Fields:", paste(names(r), collapse = ", "), "\n\n")
      for (nm in names(r)) {
        val <- r[[nm]]
        cat(sprintf("$%s: ", nm))
        if (is.data.frame(val)) {
          cat(sprintf("[data.frame %d x %d]\n", nrow(val), ncol(val)))
          print(head(val, 10))
        } else if (is.list(val) && length(val) > 0) {
          cat(sprintf("[list(%d)]\n", length(val)))
          str(val, max.level = 2)
        } else {
          cat(paste(format(val), collapse = " "), "\n")
        }
      }
    })

    # =====================================================
    # --- Tab 3: Quality Issues Log -----------------------
    # =====================================================

    output$quality_issues_table <- rhandsontable::renderRHandsontable({
      req(fsl_analytics_obj())
      fsl_an <- fsl_analytics_obj()
      log    <- fsl_an$quality_issues_log
      validate(need(!is.null(log) && (is.data.frame(log) || inherits(log, "tbl")),
        "quality_issues_log is empty or not yet populated."))
      df <- as.data.frame(log)
      validate(need(nrow(df) > 0, "quality_issues_log has 0 rows."))
      rhandsontable::rhandsontable(df, readOnly = TRUE, height = 500, width = "100%") |>
        rhandsontable::hot_table(stretchH = "all")
    })

    # =====================================================
    # --- Tab 4: Plausibility Tables ----------------------
    # =====================================================

    # Raw table object (preserved as-is — flextable, gt, or data frame)
    selected_table_raw <- reactive({
      req(fsl_analytics_obj())
      req(input$table_fsl_selector)
      fsl_an <- fsl_analytics_obj()
      sel    <- input$table_fsl_selector
      if (startsWith(sel, "plausibility__")) {
        key <- sub("^plausibility__", "", sel)
        fsl_an$tables[["plausibility"]][[key]]
      } else {
        fsl_an$tables[[sel]]
      }
    })

    # Plain data frame version (for strata filter UI)
    selected_table_data <- reactive({
      obj <- tryCatch(selected_table_raw(), error = function(e) NULL)
      if (is.null(obj)) return(NULL)
      if (is.data.frame(obj)) return(obj)
      if (inherits(obj, "flextable")) return(tryCatch(as.data.frame(obj$body$dataset), error = function(e) NULL))
      if (inherits(obj, "gt_tbl"))   return(tryCatch(as.data.frame(obj$`_data`),       error = function(e) NULL))
      NULL
    })

    observe({
      tbl <- selected_table_data()
      if (!is.null(tbl) && is.data.frame(tbl)) {
        strata_col <- intersect(c("stratum", "strata", "Strata", "group"), names(tbl))
        if (length(strata_col) > 0) {
          vals <- unique(tbl[[strata_col[1]]])
          vals <- vals[!is.na(vals)]
          updateSelectInput(session, "select_strata_fsl",
            choices = c("All", vals), selected = "All")
          return()
        }
      }
      updateSelectInput(session, "select_strata_fsl", choices = c("All"), selected = "All")
    })

    output$table_fsl_view <- renderUI({
      obj <- tryCatch(selected_table_raw(), error = function(e) NULL)
      req(!is.null(obj))

      # Flextable: render with full original formatting
      if (inherits(obj, "flextable")) {
        return(div(
          style = "overflow-x: auto; width: 100%;",
          flextable::htmltools_value(obj)
        ))
      }

      # gt table: render as HTML
      if (inherits(obj, "gt_tbl")) {
        return(div(
          style = "overflow-x: auto; width: 100%;",
          gt::as_raw_html(obj)
        ))
      }

      # Plain data frame: rhandsontable (with optional strata filter)
      if (is.data.frame(obj)) {
        tbl <- obj
        if (!is.null(input$select_strata_fsl) && input$select_strata_fsl != "All") {
          strata_col <- intersect(c("stratum", "strata", "Strata", "group"), names(tbl))
          if (length(strata_col) > 0)
            tbl <- tbl[tbl[[strata_col[1]]] == input$select_strata_fsl, , drop = FALSE]
        }
        req(nrow(tbl) > 0)
        hw <- rhandsontable::rhandsontable(tbl, readOnly = TRUE, height = 450, width = "100%") |>
          rhandsontable::hot_table(stretchH = "all")
        return(htmlwidgets::as.tags(hw))
      }

      validate(need(FALSE, paste0("Cannot display object of class: ", paste(class(obj), collapse = ", "))))
    })

    # =====================================================
    # --- Tab 5: Visualizations ---------------------------
    # =====================================================

    viz_group_items <- reactive({
      req(fsl_analytics_obj())
      req(input$viz_group)
      viz <- fsl_analytics_obj()$visualizations
      validate(need(!is.null(viz) && length(viz) > 0,
        "No visualizations yet — run 'Generate FSL Quality Report' first."))
      grp <- viz[[input$viz_group]]
      validate(need(!is.null(grp) && length(grp) > 0,
        paste0("No items in group '", input$viz_group, "'.")))
      grp
    })

    viz_has_subgroups <- reactive({
      items <- tryCatch(viz_group_items(), error = function(e) NULL)
      if (is.null(items) || length(items) == 0) return(FALSE)
      first <- items[[1]]
      is.list(first) && !inherits(first, "ggplot")
    })

    output$viz_subgroup_ui <- renderUI({
      if (!viz_has_subgroups()) return(NULL)
      items <- tryCatch(viz_group_items(), error = function(e) NULL)
      if (is.null(items)) return(NULL)
      selectInput(ns("viz_subgroup"),
        label   = paste0(tools::toTitleCase(input$viz_group), ":"),
        choices = names(items))
    })

    observe({
      items <- tryCatch(viz_group_items(), error = function(e) NULL)
      if (is.null(items)) return()
      if (viz_has_subgroups()) {
        sub_id <- input$viz_subgroup
        if (is.null(sub_id) || !sub_id %in% names(items)) return()
        sub_items <- items[[sub_id]]
        choices   <- if (is.list(sub_items) && length(sub_items) > 0) names(sub_items) else character(0)
      } else {
        choices <- names(items)
      }
      updateSelectInput(session, "viz_name",
        choices  = if (length(choices) > 0) choices else "No plots available",
        selected = if (length(choices) > 0) choices[[1]] else "No plots available")
    })

    # Reactive: current plot object (shared by render + downloads)
    current_viz_plot <- reactive({
      items <- viz_group_items()
      req(input$viz_name)
      req(input$viz_name != "No plots available")
      if (viz_has_subgroups()) {
        req(input$viz_subgroup)
        items[[input$viz_subgroup]][[input$viz_name]]
      } else {
        items[[input$viz_name]]
      }
    })

    output$viz_plot <- renderPlot({
      plot_obj <- current_viz_plot()
      validate(need(inherits(plot_obj, "ggplot"),
        paste0("'", input$viz_name, "' is not a ggplot (class: ",
               paste(class(plot_obj), collapse = ", "), ").")))
      print(plot_obj)
    }, res = 150)

    output$download_viz_plot <- downloadHandler(
      filename = function() {
        paste0(input$viz_name, "_", format(Sys.Date(), "%Y%m%d"), ".png")
      },
      content = function(file) {
        plot_obj <- tryCatch(current_viz_plot(), error = function(e) NULL)
        if (is.null(plot_obj) || !inherits(plot_obj, "ggplot")) {
          showNotification("No plot to download.", type = "warning")
          return()
        }
        ggplot2::ggsave(file, plot = plot_obj, device = "png",
                        width = 12, height = 7, dpi = 300, units = "in")
      }
    )

    output$download_viz_data <- downloadHandler(
      filename = function() {
        paste0(input$viz_name, "_data_", format(Sys.Date(), "%Y%m%d"), ".xlsx")
      },
      content = function(file) {
        plot_obj <- tryCatch(current_viz_plot(), error = function(e) NULL)
        if (is.null(plot_obj) || !inherits(plot_obj, "ggplot")) {
          showNotification("No plot data to download.", type = "warning")
          return()
        }
        df <- tryCatch(as.data.frame(plot_obj$data), error = function(e) NULL)
        if (is.null(df) || nrow(df) == 0) {
          showNotification("Plot has no underlying data frame.", type = "warning")
          return()
        }
        openxlsx::write.xlsx(df, file)
      }
    )

    # ── Shared helper: any table object → data frame ──────────────────────────
    .tbl_to_df <- function(x) {
      if (is.data.frame(x))         return(x)
      if (inherits(x, "flextable")) return(tryCatch(as.data.frame(x$body$dataset), error = function(e) NULL))
      if (inherits(x, "gt_tbl"))    return(tryCatch(as.data.frame(x$`_data`),      error = function(e) NULL))
      NULL
    }

    # ── Download: plausibility_results summary ─────────────────────────────────
    output$download_plaus_results <- downloadHandler(
      filename = function() paste0("plausibility_results_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content  = function(file) {
        fsl_an  <- fsl_analytics_obj()
        results <- fsl_an$plausibility_results
        if (is.null(results) || length(results) == 0) {
          showNotification("No plausibility results yet.", type = "warning"); return()
        }
        df <- do.call(rbind, lapply(names(results), function(nm) {
          r         <- results[[nm]]
          score_pct <- if (!is.null(r$penalty) && !is.null(r$max_penalty) && r$max_penalty > 0)
            round((1 - r$penalty / r$max_penalty) * 100, 1) else NA_real_
          data.frame(
            Check          = if (!is.null(r$check_name)) r$check_name else nm,
            Key            = nm,
            Penalty        = r$penalty        %||% NA_real_,
            Max_Penalty    = r$max_penalty    %||% NA_real_,
            Score_pct      = score_pct,
            Test_statistic = round(r$test_statistic %||% NA_real_, 4),
            P_value        = round(r$p_value        %||% NA_real_, 4),
            Status         = if (!is.na(score_pct)) ifelse(score_pct >= 80, "OK", "Issue") else "?",
            Message        = r$message %||% "",
            stringsAsFactors = FALSE
          )
        }))
        openxlsx::write.xlsx(list("Plausibility Results" = df), file)
      }
    )

    # ── Download: ALL plausibility tables ─────────────────────────────────────
    output$download_all_plaus_tables <- downloadHandler(
      filename = function() paste0("plausibility_tables_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content  = function(file) {
        fsl_an <- fsl_analytics_obj()
        plaus  <- fsl_an$tables[["plausibility"]]
        if (is.null(plaus) || length(plaus) == 0) {
          showNotification("No plausibility tables found.", type = "warning"); return()
        }
        sheets <- list()
        for (key in names(plaus)) {
          df <- .tbl_to_df(plaus[[key]])
          if (!is.null(df) && nrow(df) > 0) {
            # Excel sheet names max 31 chars
            label <- substr(key, 1, 31)
            # avoid duplicate sheet names by appending index if needed
            if (label %in% names(sheets)) label <- substr(paste0(key, "_", length(sheets) + 1), 1, 31)
            sheets[[label]] <- df
          }
        }
        if (length(sheets) == 0) {
          showNotification("No exportable tables found.", type = "warning"); return()
        }
        openxlsx::write.xlsx(sheets, file)
      }
    )

    # =====================================================
    # --- Export FSL Quality Report -----------------------
    # =====================================================
    # Exports: plausibility results summary + all 3 aggregate penalty tables
    output$export_fsl_quality <- downloadHandler(
      filename = function() paste0("fsl_quality_report_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content  = function(file) {
        fsl_an <- fsl_analytics_obj()
        if (is.null(fsl_an)) {
          showNotification("No FSL quality results to export. Run the report first.", type = "error")
          return(invisible(NULL))
        }

        sheets <- list()

        # Sheet 1: plausibility_results summary
        results <- fsl_an$plausibility_results
        if (!is.null(results) && length(results) > 0) {
          df_res <- do.call(rbind, lapply(names(results), function(nm) {
            r         <- results[[nm]]
            score_pct <- if (!is.null(r$penalty) && !is.null(r$max_penalty) && r$max_penalty > 0)
              round((1 - r$penalty / r$max_penalty) * 100, 1) else NA_real_
            data.frame(
              Check          = if (!is.null(r$check_name)) r$check_name else nm,
              Key            = nm,
              Penalty        = r$penalty        %||% NA_real_,
              Max_Penalty    = r$max_penalty    %||% NA_real_,
              Score_pct      = score_pct,
              Test_statistic = round(r$test_statistic %||% NA_real_, 4),
              P_value        = round(r$p_value        %||% NA_real_, 4),
              Status         = if (!is.na(score_pct)) ifelse(score_pct >= 80, "OK", "Issue") else "?",
              Message        = r$message %||% "",
              stringsAsFactors = FALSE
            )
          }))
          sheets[["Plausibility Results"]] <- df_res
        }

        # Sheets 2-4: aggregate penalty tables
        plaus_tables <- fsl_an$tables[["plausibility"]]
        if (!is.null(plaus_tables)) {
          target_keys  <- c("penalty_summary", "penalty_summary_by_enum_id", "penalty_summary_by_stratum")
          sheet_labels <- c("Overall Penalty", "Penalty by Enumerator", "Penalty by Stratum")
          for (i in seq_along(target_keys)) {
            df <- .tbl_to_df(plaus_tables[[target_keys[[i]]]])
            if (!is.null(df) && nrow(df) > 0) sheets[[sheet_labels[[i]]]] <- df
          }
        }

        if (length(sheets) == 0) {
          showNotification("Nothing to export — run the report first.", type = "error")
          return(invisible(NULL))
        }
        tryCatch(
          openxlsx::write.xlsx(sheets, file),
          error = function(e) showNotification(paste("Export failed:", conditionMessage(e)), type = "error")
        )
        iphra_message("FSL quality report exported.", origin = "Quality FSL: Export")
      }
    )

    # =====================================================
    # --- Observer: Quality Validated Checkbox -----------
    # =====================================================
    observeEvent(input$quality_validated_fsl, {
      iphra_try({
        iphra_set_checkbox_status("quality", "fsl_quality_complete",
          isTRUE(input$quality_validated_fsl), session)
        iphra_message(paste("FSL quality validation status:", input$quality_validated_fsl),
          origin = "Quality FSL: Validation Checkbox")
      }, on_error = "warn", origin = "Quality FSL: Validation Checkbox")
    })

    # =====================================================
    # --- Input Data download + Mapping tab ---------------
    # =====================================================

    # Download: standardized/clean dataset used by FSL quality checks
    output$download_fsl_input_data <- downloadHandler(
      filename = function() paste0("fsl_input_data_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content  = function(file) {
        hh_obj <- iphra_get_modules(session)$household_data
        if (is.null(hh_obj)) {
          showNotification("No data in session.", type = "warning"); return()
        }
        df <- tryCatch(hh_obj$get_data("clean"),         error = function(e) NULL)
        if (is.null(df) || !is.data.frame(df))
          df <- tryCatch(hh_obj$get_data("standardized"), error = function(e) NULL)
        if (is.null(df) || !is.data.frame(df)) {
          showNotification("No standardized/clean data. Run Data Validation first.",
                           type = "warning"); return()
        }
        tryCatch(
          openxlsx::write.xlsx(df, file),
          error = function(e)
            showNotification(paste("Export failed:", conditionMessage(e)), type = "error")
        )
      }
    )

    # Reactive: FSL variable_map + value_map as display data frames
    .fsl_mapping_dfs <- reactive({
      hh_obj <- iphra_get_modules(session)$household_data
      if (is.null(hh_obj)) return(list(var = NULL, val = NULL))

      # Load schema to get all canonical FSL roles and their canonical values
      phr_base <- system.file("resources", package = "phr")
      sf       <- file.path(phr_base, "variable_schema_data_household_template.xlsx")
      schema_roles <- character(0)
      schema_cvs   <- list()   # schema_cvs[[role]] = character vector of canonical values
      if (file.exists(sf)) {
        sdf <- tryCatch(as.data.frame(readxl::read_excel(sf)), error = function(e) NULL)
        if (!is.null(sdf) && "variable" %in% names(sdf)) {
          all_roles    <- unique(trimws(as.character(sdf$variable)))
          schema_roles <- grep("^fsl_", all_roles, value = TRUE)
          if ("value" %in% names(sdf)) {
            for (r in schema_roles) {
              rows <- sdf[!is.na(sdf$variable) & trimws(sdf$variable) == r &
                          !is.na(sdf$value)    & nzchar(trimws(as.character(sdf$value))), ]
              if (nrow(rows) > 0)
                schema_cvs[[r]] <- unique(trimws(as.character(rows$value)))
            }
          }
        }
      }

      vmap   <- tryCatch(hh_obj$variable_map, error = function(e) list())
      valmap <- tryCatch(hh_obj$value_map,    error = function(e) list())

      # All FSL roles: from schema + any extra that are in variable_map
      all_roles <- union(schema_roles, grep("^fsl_", names(vmap), value = TRUE))

      # Variable mapping table
      var_df <- do.call(rbind, lapply(all_roles, function(role) {
        col <- as.character(vmap[[role]] %||% "")
        data.frame(
          role          = role,
          mapped_column = col,
          status        = if (nzchar(col)) "mapped" else "not mapped",
          stringsAsFactors = FALSE
        )
      }))

      # Value mapping table: schema canonical values cross-referenced with value_map
      val_rows <- list()
      for (role in all_roles) {
        rv      <- valmap[[role]]
        cvs     <- union(schema_cvs[[role]], names(rv))
        if (length(cvs) == 0) next
        for (cv in cvs) {
          codes <- rv[[cv]]
          val_rows[[length(val_rows) + 1]] <- data.frame(
            role            = role,
            canonical_value = cv,
            mapped_codes    = if (!is.null(codes) && length(codes) > 0)
                                paste(codes, collapse = ", ") else "",
            stringsAsFactors = FALSE
          )
        }
      }
      val_df <- if (length(val_rows) > 0)
        do.call(rbind, val_rows)
      else
        data.frame(role=character(0), canonical_value=character(0), mapped_codes=character(0))

      list(var = var_df, val = val_df)
    })

    output$fsl_var_mapping_tbl <- DT::renderDT({
      d <- .fsl_mapping_dfs()$var
      req(!is.null(d) && nrow(d) > 0)
      DT::datatable(
        d,
        options  = list(pageLength = 30, dom = "ftp", scrollX = TRUE),
        rownames = FALSE
      ) |>
        DT::formatStyle(
          "status",
          color      = DT::styleEqual(c("mapped", "not mapped"), c("#2a7a2a", "#c00")),
          fontWeight = "bold"
        )
    })

    output$fsl_val_mapping_tbl <- DT::renderDT({
      d <- .fsl_mapping_dfs()$val
      req(!is.null(d) && nrow(d) > 0)
      DT::datatable(
        d,
        options  = list(pageLength = 30, dom = "ftp", scrollX = TRUE),
        rownames = FALSE
      ) |>
        DT::formatStyle(
          "mapped_codes",
          color = JS("value === '' ? 'red' : 'inherit'")
        )
    })

    # =====================================================
    # --- Debug tab ---------------------------------------
    # =====================================================
    output$fsl_obj_structure <- renderPrint({
      fsl_an <- fsl_analytics_obj()
      if (is.null(fsl_an)) { cat("fsl_an not generated yet.\n"); return(invisible()) }

      cat("=== overall_score ===\n")
      cat(fsl_an$overall_score, "\n\n")

      cat("=== analysis_results ===\n")
      ar <- fsl_an$analysis_results
      if (is.null(ar)) { cat("  (NULL)\n") } else {
        for (nm in names(ar)) {
          d <- ar[[nm]]
          if (is.data.frame(d)) cat(sprintf("  $analysis_results[['%s']]: %d rows x %d cols\n", nm, nrow(d), ncol(d)))
          else cat(sprintf("  $analysis_results[['%s']]: %s\n", nm, class(d)[[1]]))
        }
      }

      cat("\n=== plausibility_results ===\n")
      pr <- fsl_an$plausibility_results
      if (is.null(pr) || length(pr) == 0) { cat("  (empty)\n") } else {
        for (nm in names(pr)) {
          r <- pr[[nm]]
          cat(sprintf("  %s: penalty=%s/%s stat=%s  fields=[%s]\n",
            nm,
            r$penalty %||% NA, r$max_penalty %||% NA,
            round(r$test_statistic %||% NA_real_, 3),
            paste(names(r), collapse = ", ")))
        }
      }

      cat("\n=== quality_issues_log ===\n")
      qil <- fsl_an$quality_issues_log
      if (is.null(qil)) cat("  (NULL)\n")
      else cat(sprintf("  %d rows x %d cols — cols: %s\n",
        nrow(qil), ncol(qil), paste(names(qil), collapse = ", ")))

      cat("\n=== tables ===\n")
      tbls <- fsl_an$tables
      if (is.null(tbls)) { cat("  (NULL)\n") } else {
        cat("  top-level:", paste(names(tbls), collapse = ", "), "\n")
        for (nm in names(tbls)) {
          t <- tbls[[nm]]
          if (is.data.frame(t))
            cat(sprintf("  $tables[['%s']]: %d rows x %d cols\n", nm, nrow(t), ncol(t)))
          else if (is.list(t))
            cat(sprintf("  $tables[['%s']]: list(%d) — %s\n",
              nm, length(t), paste(head(names(t), 8), collapse = ", ")))
        }
      }

      cat("\n=== visualizations ===\n")
      viz <- fsl_an$visualizations
      if (is.null(viz) || length(viz) == 0) {
        cat("  (empty — run_outputs() not yet called)\n")
      } else {
        cat("  groups:", paste(names(viz), collapse = ", "), "\n")
        for (grp in names(viz)) {
          items <- viz[[grp]]
          if (!is.list(items)) next
          first      <- items[[1]]
          is_nested  <- is.list(first) && !inherits(first, "ggplot")
          if (is_nested)
            cat(sprintf("  $viz[['%s']]: %d subgroups (nested) — e.g. '%s' has plots: %s\n",
              grp, length(items), names(items)[[1]],
              paste(head(names(first), 5), collapse = ", ")))
          else
            cat(sprintf("  $viz[['%s']]: %d plots — %s\n",
              grp, length(items), paste(head(names(items), 6), collapse = ", ")))
        }
      }
    })

    # Debug tab: same as download_all_plaus_tables
    output$download_fsl_tables <- downloadHandler(
      filename = function() paste0("plausibility_tables_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content  = function(file) {
        fsl_an <- fsl_analytics_obj()
        if (is.null(fsl_an)) { showNotification("No FSL object yet.", type = "warning"); return() }
        plaus  <- fsl_an$tables[["plausibility"]]
        if (is.null(plaus) || length(plaus) == 0) {
          showNotification("No plausibility tables found.", type = "warning"); return()
        }
        sheets <- list()
        for (key in names(plaus)) {
          df    <- .tbl_to_df(plaus[[key]])
          if (!is.null(df) && nrow(df) > 0) {
            label <- substr(key, 1, 31)
            if (label %in% names(sheets)) label <- substr(paste0(key, "_", length(sheets) + 1), 1, 31)
            sheets[[label]] <- df
          }
        }
        if (length(sheets) == 0) { showNotification("No exportable tables found.", type = "warning"); return() }
        openxlsx::write.xlsx(sheets, file)
      }
    )

    output$download_fsl_base_data <- downloadHandler(
      filename = function() paste0("fsl_an_base_data_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content  = function(file) {
        fsl_an <- fsl_analytics_obj()
        if (is.null(fsl_an)) { showNotification("No FSL object yet.", type = "warning"); return() }
        base <- tryCatch({
          d <- fsl_an$data
          if (is.data.frame(d)) d
          else if (inherits(d, "tbl_svy") || inherits(d, "survey.design")) as.data.frame(d)
          else NULL
        }, error = function(e) NULL)
        if (is.null(base) || !is.data.frame(base)) {
          showNotification("Could not find base data frame in fsl_an.", type = "warning"); return()
        }
        openxlsx::write.xlsx(base, file)
      }
    )

  })
}

## To be copied in the UI
# mod_quality_fsl_ui("quality_fsl_1")

## To be copied in the server
# mod_quality_fsl_server("quality_fsl_1")
