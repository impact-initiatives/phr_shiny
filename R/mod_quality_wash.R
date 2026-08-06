#' WASH Quality Checks UI
#'
#' @description UI for running and reviewing WASH-sector quality-check
#'   analytics.
#'
#' @param id Module namespace id.
#'
#' @return A `shiny.tag.list` UI definition.
#' @export
mod_quality_wash_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(),

    fluidRow(
      column(width = 12,
        div(style = "display: flex; align-items: center; gap: 12px;",
          actionButton(ns("generate_wash_quality"), "Generate WASH Quality Report", class = "btn-primary"),
          downloadButton(ns("export_wash_quality"), "Export WASH Quality Report", class = "btn-warning"),
          div(style = "display: flex; align-items: center; margin-top: 3px;",
            tags$input(id = ns("quality_validated_wash"), type = "checkbox", style = "margin-right: 6px;"),
            tags$label(`for` = ns("quality_validated_wash"), "Quality Validated",
                       style = "margin-bottom: 0; font-weight: normal;"))
        )
      )
    ),

    br(),
    fluidRow(column(12, uiOutput(ns("quality_status")))),
    br(),

    tabsetPanel(
      id = ns("wash_tabs"),

      tabPanel("1 · Analysis Results", br(),
        tabsetPanel(
          tabPanel("Base (unweighted)",        br(), rhandsontable::rHandsontableOutput(ns("analysis_base_table"))),
          tabPanel("Survey Design (weighted)", br(), rhandsontable::rHandsontableOutput(ns("analysis_survey_table")))
        )
      ),

      tabPanel("2 · Plausibility Results", br(),
        fluidRow(
          column(width = 6, h4("All checks — summary"),
                 rhandsontable::rHandsontableOutput(ns("plausibility_summary_table"))),
          column(width = 6, h4("Penalty Score Overview"),
                 plotOutput(ns("quality_plot_wash"), height = "380px"))
        ),
        br(),
        downloadButton(ns("download_plaus_results"), "Download Plausibility Results (.xlsx)", class = "btn-sm btn-info"),
        br(), tags$hr(),
        h4("Inspect individual check"),
        fluidRow(column(width = 4,
          selectInput(ns("plaus_check_selector"), "Select check:", choices = c("No results yet")))),
        verbatimTextOutput(ns("plaus_check_detail"))
      ),

      tabPanel("3 · Quality Issues Log", br(),
        rhandsontable::rHandsontableOutput(ns("quality_issues_table"))
      ),

      tabPanel("4 · Plausibility Tables", br(),
        fluidRow(
          column(width = 5,
            selectInput(ns("table_wash_selector"), "Choose Table:",
                        choices = c("No tables yet — generate report first"))),
          column(width = 4,
            selectInput(ns("select_strata_wash"), "Filter by Strata:", choices = NULL)),
          column(width = 3, br(),
            downloadButton(ns("download_all_plaus_tables"), "Download All Tables (.xlsx)",
                           class = "btn-sm btn-info"))
        ),
        uiOutput(ns("table_wash_view"))
      ),

      tabPanel("5 · Visualizations", br(),
        fluidRow(
          column(width = 3, selectInput(ns("viz_group"), "Output Group:", choices = c("overall"))),
          column(width = 3, uiOutput(ns("viz_subgroup_ui"))),
          column(width = 6, selectInput(ns("viz_name"), "Select Plot:", choices = NULL))
        ),
        fluidRow(column(width = 12, div(style = "display:flex; gap:8px; margin-bottom:10px;",
          downloadButton(ns("download_viz_plot"), "Download Plot (.png)",  class = "btn-sm btn-info"),
          downloadButton(ns("download_viz_data"), "Download Data (.xlsx)", class = "btn-sm btn-info")))),
        plotOutput(ns("viz_plot"), height = "520px", width = "100%")
      ),

      tabPanel("Debug", br(),
        div(style = "display:flex; gap:10px; margin-bottom:10px;",
          downloadButton(ns("download_wash_tables"),    "Download plausibility tables (.xlsx)", class = "btn-info btn-sm"),
          downloadButton(ns("download_wash_base_data"), "Download wash_an base data (.xlsx)",   class = "btn-info btn-sm")),
        h6(icon("terminal"), " Session log"),
        verbatimTextOutput(ns("session_log_output")),
        tags$hr(),
        h6(icon("cube"), " Analytics object structure"),
        verbatimTextOutput(ns("wash_obj_structure"))
      )
    ),

    br()
  )
}


#' WASH Quality Checks Server
#'
#' @description Runs WASH-sector analytics/quality checks against the
#'   standardized household data.
#'
#' @param id Module namespace id.
#'
#' @return No return value; sets up reactive server logic as a side effect.
#' @export
mod_quality_wash_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    iphra_register_progress("quality", "wash_quality_complete", session)

    # ── Session log (visible in Debug tab) ───────────────────────────────────
    session_log <- reactiveVal(character(0))
    log_msg <- function(...) {
      msg <- paste0("[", format(Sys.time(), "%H:%M:%S"), "] ", paste(..., sep = " "))
      isolate(session_log(c(session_log(), msg)))
    }

    wash_analytics_obj <- reactiveVal(NULL)

    quality_state <- reactiveValues(
      generated = FALSE,
      score     = NA_real_,
      message   = "Run 'Generate WASH Quality Report' to start."
    )

    output$quality_status <- renderUI({
      color <- if (isTRUE(quality_state$generated)) "#d4edda" else "#fff3cd"
      tags$div(
        style = paste0("padding:8px 14px; background:", color, "; border-radius:4px; font-size:0.9em;"),
        if (isTRUE(quality_state$generated)) tags$span("✅ Quality checks complete  ")
        else                                 tags$span("❌ Quality checks not yet run  "),
        if (!is.na(quality_state$score))
          tags$strong(paste0(" | Overall score: ", round(quality_state$score * 100, 1), "%")),
        tags$span(style = "margin-left:16px; color:#555;", quality_state$message)
      )
    })

    # ── Flexible table helpers ────────────────────────────────────────────────
    .build_table_choices <- function(tables_list) {
      if (is.null(tables_list) || length(tables_list) == 0) return(character(0))
      choices <- character(0)
      for (key in names(tables_list)) {
        val <- tables_list[[key]]
        if (is.list(val) && !is.data.frame(val) &&
            !inherits(val, "flextable") && !inherits(val, "gt_tbl")) {
          for (sub_key in names(val))
            choices[paste0("[", key, "] ", sub_key)] <- paste0(key, "__", sub_key)
        } else {
          choices[paste0("[Other] ", key)] <- key
        }
      }
      choices
    }

    .get_table_obj <- function(an_obj, sel) {
      if (grepl("__", sel, fixed = TRUE)) {
        parts <- strsplit(sel, "__", fixed = TRUE)[[1]]
        an_obj$tables[[parts[1]]][[parts[2]]]
      } else {
        an_obj$tables[[sel]]
      }
    }

    .tbl_to_df <- function(x) {
      if (is.data.frame(x))         return(x)
      if (inherits(x, "flextable")) return(tryCatch(as.data.frame(x$body$dataset), error = function(e) NULL))
      if (inherits(x, "gt_tbl"))    return(tryCatch(as.data.frame(x$`_data`),      error = function(e) NULL))
      NULL
    }

    # ── Generate ──────────────────────────────────────────────────────────────
    observeEvent(input$generate_wash_quality, {
      session_log(character(0))  # clear log on each new attempt
      iphra_try({

        log_msg("=== WASH Quality Report: starting ===")

        result <- iphra_try_step({
          hh_obj <- iphra_get_modules(session)$household_data
          iphra_assert(!is.null(hh_obj), "No household data in session. Import data first.")
          stage <- if (isTRUE(hh_obj$cleaned)) "clean" else {
            iphra_assert(isTRUE(hh_obj$standardized),
              "Data must be standardized (or cleaned) before running quality checks.")
            "standardized"
          }
          log_msg("Pre-conditions OK — stage:", stage)
          list(hh_obj = hh_obj, stage = stage)
        }, step = "Pre-conditions")
        if (iphra_failed(result)) {
          err <- result$error %||% "unknown"
          log_msg("FAILED (Pre-conditions):", err)
          quality_state$message <- trimws(gsub("^\\[IPHRA::TryError\\]\\s*[^:]*:\\s*", "", err))
          return(invisible(NULL))
        }
        hh_obj <- result$hh_obj
        stage  <- result$stage

        # ── Pre-flight: check WASH analysis variables are in standardized data ──
        result <- iphra_try_step({
          std_data  <- hh_obj$get_data(stage)
          tmpl_path <- system.file("resources",
                                   "analysis_schema_quant_data_analysis_wash_template.xlsx",
                                   package = "phr")
          log_msg("Analysis schema path:", if (nzchar(tmpl_path)) tmpl_path else "(not found)")
          if (nzchar(tmpl_path) && file.exists(tmpl_path)) {
            schema_df <- tryCatch(as.data.frame(readxl::read_excel(tmpl_path)),
                                  error = function(e) NULL)
            if (!is.null(schema_df) && "var_name" %in% names(schema_df)) {
              needed  <- unique(na.omit(schema_df$var_name))
              missing <- needed[!needed %in% names(std_data)]
              log_msg("Required vars:", paste(needed, collapse = ", "))
              log_msg("Missing from", stage, "data:", if (length(missing) == 0) "none" else paste(missing, collapse = ", "))
              if (length(missing) == length(needed)) {
                iphra_assert(FALSE, paste0(
                  "None of the WASH analysis variables are present in the ", stage, " data: ",
                  paste(missing, collapse = ", "), ". ",
                  "Check your WASH variable mappings in the Data Validation tab."
                ))
              } else if (length(missing) > 0) {
                log_msg("WARNING:", length(missing), "variable(s) will be skipped.")
                iphra_warning(paste0(
                  length(missing), " WASH variable(s) missing and will be skipped: ",
                  paste(missing, collapse = ", "), "."
                ))
              }
            }
          }
          TRUE
        }, step = "Variable pre-flight check")
        if (iphra_failed(result)) {
          err <- result$error %||% "unknown"
          log_msg("FAILED (Variable pre-flight check):", err)
          quality_state$message <- trimws(gsub("^\\[IPHRA::TryError\\]\\s*[^:]*:\\s*", "", err))
          return(invisible(NULL))
        }

        result <- iphra_try_step({
          log_msg("Calling generate_data_analytics(type='wash', stage='", stage, "')...")
          quality_state$message <- paste0("Generating WASH analytics from '", stage, "' data...")
          wash_an <- iphra_with_silent_notify(session,
            hh_obj$generate_data_analytics(stage = stage, type = "wash"),
            keep_errors = TRUE
          )
          iphra_assert(!is.null(wash_an), "generate_data_analytics() returned NULL.")
          log_msg("generate_data_analytics() OK.")

          log_msg("Calling run_analysis()...")
          quality_state$message <- "Step 1/3: run_analysis()..."
          iphra_with_silent_notify(session, wash_an$run_analysis(), keep_errors = TRUE)
          log_msg("run_analysis() OK.")

          log_msg("Calling run_quality_checks()...")
          quality_state$message <- "Step 2/3: run_quality_checks()..."
          iphra_with_silent_notify(session, wash_an$run_quality_checks(), keep_errors = TRUE)
          log_msg("run_quality_checks() OK.")

          log_msg("Calling run_outputs()...")
          quality_state$message <- "Step 3/3: run_outputs()..."
          iphra_with_silent_notify(session, wash_an$run_outputs(), keep_errors = TRUE)
          log_msg("run_outputs() OK.")

          quality_state$score     <- tryCatch(wash_an$overall_score / 100, error = function(e) NA_real_)
          quality_state$generated <- TRUE
          quality_state$message   <- paste0("All steps complete on '", stage, "' data. ",
                                            length(wash_an$plausibility_results), " checks run.")
          log_msg("=== Complete. Checks:", length(wash_an$plausibility_results),
                  "| Score:", wash_an$overall_score %||% "NA")
          wash_an
        }, step = "Run quality checks")
        if (iphra_failed(result)) {
          err <- result$error %||% "unknown"
          log_msg("FAILED (Run quality checks):", err)
          quality_state$message <- "Generation failed — check the Debug tab for details."
          return(invisible(NULL))
        }
        wash_an <- result

        result <- iphra_try_step({
          iphra_set_module("wash_analytics", wash_an, session)
          wash_analytics_obj(wash_an)

          check_names <- names(wash_an$plausibility_results)
          if (length(check_names) > 0)
            updateSelectInput(session, "plaus_check_selector",
              choices = check_names, selected = check_names[[1]])

          all_choices <- .build_table_choices(wash_an$tables)
          if (length(all_choices) > 0)
            updateSelectInput(session, "table_wash_selector",
              choices = all_choices, selected = all_choices[[1]])
          else
            updateSelectInput(session, "table_wash_selector",
              choices = c("No tables generated"), selected = "No tables generated")

          viz_groups <- names(wash_an$visualizations)
          if (length(viz_groups) > 0)
            updateSelectInput(session, "viz_group", choices = viz_groups, selected = viz_groups[[1]])

          iphra_set_checkbox_status("quality", "wash_quality_complete", TRUE, session)
          iphra_set_unsaved_changes(TRUE, session)

          score_str <- if (!is.null(wash_an$overall_score) && !is.na(wash_an$overall_score))
            paste0(round(wash_an$overall_score, 1), "%") else "N/A"
          showNotification(paste0("WASH quality checks complete. Score: ", score_str),
                           type = "message", duration = 5)
        }, step = "Store results")
        if (iphra_failed(result)) {
          err <- result$error %||% "Unknown error."
          quality_state$message <- err
          showNotification(err, type = "error", duration = NULL)
          return(invisible(NULL))
        }

      }, on_error = "warn", origin = "Quality WASH: Generate Report",
         hint = "Ensure data has been imported and cleaned before generating quality report.")
    })

    # ── Tab 1: Analysis Results ───────────────────────────────────────────────
    render_analysis_tab <- function(field_name) {
      rhandsontable::renderRHandsontable({
        req(wash_analytics_obj())
        res <- wash_analytics_obj()$analysis_results
        validate(need(!is.null(res), "No analysis results yet."))
        df <- res[[field_name]]
        validate(need(is.data.frame(df) && nrow(df) > 0,
          paste0("analysis_results$", field_name, " is empty or not a data frame.")))
        rhandsontable::rhandsontable(df, readOnly = TRUE, height = 450, width = "100%") |>
          rhandsontable::hot_table(stretchH = "all")
      })
    }
    output$analysis_base_table   <- render_analysis_tab("base")
    output$analysis_survey_table <- render_analysis_tab("survey_design")

    # ── Tab 2: Plausibility Results ───────────────────────────────────────────
    .plaus_summary_df <- function(results) {
      do.call(rbind, lapply(names(results), function(nm) {
        r         <- results[[nm]]
        score_pct <- if (!is.null(r$penalty) && !is.null(r$max_penalty) && r$max_penalty > 0)
          round((1 - r$penalty / r$max_penalty) * 100, 1) else NA_real_
        data.frame(
          Check = if (!is.null(r$check_name)) r$check_name else nm, Key = nm,
          Penalty = r$penalty %||% NA_real_, Max_Penalty = r$max_penalty %||% NA_real_,
          Score_pct = score_pct, Test_statistic = round(r$test_statistic %||% NA_real_, 4),
          Status = if (!is.na(score_pct)) ifelse(score_pct >= 80, "OK", "Issue") else "?",
          stringsAsFactors = FALSE
        )
      }))
    }

    output$plausibility_summary_table <- rhandsontable::renderRHandsontable({
      req(wash_analytics_obj())
      results <- wash_analytics_obj()$plausibility_results
      validate(need(length(results) > 0, "No plausibility results yet."))
      df <- .plaus_summary_df(results)
      score_rnd  <- htmlwidgets::JS("function(instance,td,row,col,prop,value,cellProperties){Handsontable.renderers.NumericRenderer.apply(this,arguments);if(value!==null&&value>=80){td.style.color='#2e7d32';td.style.fontWeight='bold';}else{td.style.color='#c62828';td.style.fontWeight='bold';}}")
      status_rnd <- htmlwidgets::JS("function(instance,td,row,col,prop,value,cellProperties){Handsontable.renderers.TextRenderer.apply(this,arguments);if(value==='OK'){td.style.color='#2e7d32';td.style.fontWeight='bold';}else{td.style.color='#c62828';td.style.fontWeight='bold';}}")
      rhandsontable::rhandsontable(df, readOnly = TRUE, height = 350, width = "100%") |>
        rhandsontable::hot_table(stretchH = "all") |>
        rhandsontable::hot_col("Score_pct", renderer = score_rnd) |>
        rhandsontable::hot_col("Status",    renderer = status_rnd)
    })

    output$quality_plot_wash <- renderPlot({
      req(wash_analytics_obj())
      results <- wash_analytics_obj()$plausibility_results
      req(length(results) > 0)
      df <- .plaus_summary_df(results)[, c("Check", "Score_pct")]
      df$passed <- !is.na(df$Score_pct) & df$Score_pct >= 80
      df <- df[!is.na(df$Score_pct), , drop = FALSE]
      req(nrow(df) > 0)
      df$Check <- factor(df$Check, levels = df$Check[order(df$Score_pct)])
      ggplot2::ggplot(df, ggplot2::aes(x = Check, y = Score_pct, fill = passed)) +
        ggplot2::geom_col(width = 0.65) +
        ggplot2::geom_hline(yintercept = 80, linetype = "dashed", colour = "grey40") +
        ggplot2::scale_fill_manual(
          values = c("TRUE" = "#4CAF50", "FALSE" = "#F44336"),
          labels = c("TRUE" = "≥ 80% (OK)", "FALSE" = "< 80% (Issue)"), name = NULL) +
        ggplot2::scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "WASH Quality Check Scores", x = NULL, y = "Score (%)") +
        ggplot2::theme_minimal(base_size = 12)
    })

    output$plaus_check_detail <- renderPrint({
      req(wash_analytics_obj(), input$plaus_check_selector)
      results <- wash_analytics_obj()$plausibility_results
      key     <- input$plaus_check_selector
      validate(need(key %in% names(results), paste0("Check '", key, "' not found.")))
      r <- results[[key]]
      cat(sprintf("=== plausibility_results[['%s']] ===\n\nFields: %s\n\n", key, paste(names(r), collapse = ", ")))
      for (nm in names(r)) {
        val <- r[[nm]]; cat(sprintf("$%s: ", nm))
        if (is.data.frame(val)) cat(sprintf("[data.frame %d x %d]\n", nrow(val), ncol(val)))
        else if (is.list(val) && length(val) > 0) { cat(sprintf("[list(%d)]\n", length(val))); str(val, max.level = 2) }
        else cat(paste(format(val), collapse = " "), "\n")
      }
    })

    # ── Tab 3: Quality Issues Log ─────────────────────────────────────────────
    output$quality_issues_table <- rhandsontable::renderRHandsontable({
      req(wash_analytics_obj())
      log <- wash_analytics_obj()$quality_issues_log
      validate(need(!is.null(log) && (is.data.frame(log) || inherits(log, "tbl")),
        "quality_issues_log is empty or not yet populated."))
      df <- as.data.frame(log)
      validate(need(nrow(df) > 0, "quality_issues_log has 0 rows."))
      rhandsontable::rhandsontable(df, readOnly = TRUE, height = 500, width = "100%") |>
        rhandsontable::hot_table(stretchH = "all")
    })

    # ── Tab 4: Plausibility Tables ────────────────────────────────────────────
    selected_table_raw <- reactive({
      req(wash_analytics_obj(), input$table_wash_selector)
      .get_table_obj(wash_analytics_obj(), input$table_wash_selector)
    })

    selected_table_data <- reactive({
      obj <- tryCatch(selected_table_raw(), error = function(e) NULL)
      if (is.null(obj)) return(NULL)
      .tbl_to_df(obj)
    })

    observe({
      tbl <- selected_table_data()
      if (!is.null(tbl) && is.data.frame(tbl)) {
        strata_col <- intersect(c("stratum", "strata", "Strata", "group"), names(tbl))
        if (length(strata_col) > 0) {
          vals <- unique(tbl[[strata_col[1]]]); vals <- vals[!is.na(vals)]
          updateSelectInput(session, "select_strata_wash", choices = c("All", vals), selected = "All")
          return()
        }
      }
      updateSelectInput(session, "select_strata_wash", choices = c("All"), selected = "All")
    })

    output$table_wash_view <- renderUI({
      obj <- tryCatch(selected_table_raw(), error = function(e) NULL)
      req(!is.null(obj))
      if (inherits(obj, "flextable"))
        return(div(style = "overflow-x:auto;width:100%;", flextable::htmltools_value(obj)))
      if (inherits(obj, "gt_tbl"))
        return(div(style = "overflow-x:auto;width:100%;", gt::as_raw_html(obj)))
      if (is.data.frame(obj)) {
        tbl <- obj
        if (!is.null(input$select_strata_wash) && input$select_strata_wash != "All") {
          strata_col <- intersect(c("stratum", "strata", "Strata", "group"), names(tbl))
          if (length(strata_col) > 0)
            tbl <- tbl[tbl[[strata_col[1]]] == input$select_strata_wash, , drop = FALSE]
        }
        req(nrow(tbl) > 0)
        hw <- rhandsontable::rhandsontable(tbl, readOnly = TRUE, height = 450, width = "100%") |>
          rhandsontable::hot_table(stretchH = "all")
        return(htmlwidgets::as.tags(hw))
      }
      validate(need(FALSE, paste0("Cannot display: ", paste(class(obj), collapse = ", "))))
    })

    # ── Tab 5: Visualizations ─────────────────────────────────────────────────
    viz_group_items <- reactive({
      req(wash_analytics_obj(), input$viz_group)
      viz <- wash_analytics_obj()$visualizations
      validate(need(!is.null(viz) && length(viz) > 0, "No visualizations yet."))
      grp <- viz[[input$viz_group]]
      validate(need(!is.null(grp) && length(grp) > 0,
        paste0("No items in group '", input$viz_group, "'.")))
      grp
    })

    viz_has_subgroups <- reactive({
      items <- tryCatch(viz_group_items(), error = function(e) NULL)
      if (is.null(items) || length(items) == 0) return(FALSE)
      is.list(items[[1]]) && !inherits(items[[1]], "ggplot")
    })

    output$viz_subgroup_ui <- renderUI({
      if (!viz_has_subgroups()) return(NULL)
      items <- tryCatch(viz_group_items(), error = function(e) NULL)
      if (is.null(items)) return(NULL)
      selectInput(ns("viz_subgroup"), label = paste0(tools::toTitleCase(input$viz_group), ":"),
                  choices = names(items))
    })

    observe({
      items <- tryCatch(viz_group_items(), error = function(e) NULL)
      if (is.null(items)) return()
      choices <- if (viz_has_subgroups()) {
        sub_id <- input$viz_subgroup
        if (is.null(sub_id) || !sub_id %in% names(items)) return()
        names(items[[sub_id]])
      } else names(items)
      updateSelectInput(session, "viz_name",
        choices  = if (length(choices) > 0) choices else "No plots available",
        selected = if (length(choices) > 0) choices[[1]] else "No plots available")
    })

    current_viz_plot <- reactive({
      items <- viz_group_items()
      req(input$viz_name, input$viz_name != "No plots available")
      if (viz_has_subgroups()) { req(input$viz_subgroup); items[[input$viz_subgroup]][[input$viz_name]] }
      else items[[input$viz_name]]
    })

    output$viz_plot <- renderPlot({
      plot_obj <- current_viz_plot()
      validate(need(inherits(plot_obj, "ggplot"),
        paste0("'", input$viz_name, "' is not a ggplot.")))
      print(plot_obj)
    }, res = 150)

    output$download_viz_plot <- downloadHandler(
      filename = function() paste0(input$viz_name, "_", format(Sys.Date(), "%Y%m%d"), ".png"),
      content  = function(file) {
        plot_obj <- tryCatch(current_viz_plot(), error = function(e) NULL)
        if (!inherits(plot_obj, "ggplot")) { showNotification("No plot to download.", type = "warning"); return() }
        ggplot2::ggsave(file, plot = plot_obj, device = "png", width = 12, height = 7, dpi = 300, units = "in")
      })

    output$download_viz_data <- downloadHandler(
      filename = function() paste0(input$viz_name, "_data_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content  = function(file) {
        plot_obj <- tryCatch(current_viz_plot(), error = function(e) NULL)
        if (!inherits(plot_obj, "ggplot")) { showNotification("No plot data.", type = "warning"); return() }
        df <- tryCatch(as.data.frame(plot_obj$data), error = function(e) NULL)
        if (is.null(df) || nrow(df) == 0) { showNotification("Plot has no data frame.", type = "warning"); return() }
        openxlsx::write.xlsx(df, file)
      })

    # ── Downloads ─────────────────────────────────────────────────────────────
    .collect_all_tables <- function(tbl_list, prefix = "") {
      sheets <- list()
      for (key in names(tbl_list)) {
        val   <- tbl_list[[key]]
        label <- substr(paste0(prefix, key), 1, 31)
        if (is.list(val) && !is.data.frame(val) &&
            !inherits(val, "flextable") && !inherits(val, "gt_tbl")) {
          sub <- .collect_all_tables(val, paste0(prefix, key, "."))
          sheets <- c(sheets, sub)
        } else {
          df <- .tbl_to_df(val)
          if (!is.null(df) && nrow(df) > 0) {
            if (label %in% names(sheets)) label <- substr(paste0(label, "_", length(sheets) + 1), 1, 31)
            sheets[[label]] <- df
          }
        }
      }
      sheets
    }

    output$download_plaus_results <- downloadHandler(
      filename = function() paste0("wash_plausibility_results_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content  = function(file) {
        results <- wash_analytics_obj()$plausibility_results
        if (is.null(results) || length(results) == 0) {
          showNotification("No plausibility results yet.", type = "warning"); return()
        }
        df <- do.call(rbind, lapply(names(results), function(nm) {
          r         <- results[[nm]]
          score_pct <- if (!is.null(r$penalty) && !is.null(r$max_penalty) && r$max_penalty > 0)
            round((1 - r$penalty / r$max_penalty) * 100, 1) else NA_real_
          data.frame(
            Check = if (!is.null(r$check_name)) r$check_name else nm, Key = nm,
            Penalty = r$penalty %||% NA_real_, Max_Penalty = r$max_penalty %||% NA_real_,
            Score_pct = score_pct, Test_statistic = round(r$test_statistic %||% NA_real_, 4),
            P_value = round(r$p_value %||% NA_real_, 4),
            Status = if (!is.na(score_pct)) ifelse(score_pct >= 80, "OK", "Issue") else "?",
            Message = r$message %||% "", stringsAsFactors = FALSE
          )
        }))
        openxlsx::write.xlsx(list("Plausibility Results" = df), file)
      })

    output$download_all_plaus_tables <- downloadHandler(
      filename = function() paste0("wash_tables_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content  = function(file) {
        all_tables <- wash_analytics_obj()$tables
        if (is.null(all_tables) || length(all_tables) == 0) {
          showNotification("No tables found.", type = "warning"); return()
        }
        sheets <- .collect_all_tables(all_tables)
        if (length(sheets) == 0) { showNotification("No exportable tables found.", type = "warning"); return() }
        openxlsx::write.xlsx(sheets, file)
      })

    output$export_wash_quality <- downloadHandler(
      filename = function() paste0("wash_quality_report_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content  = function(file) {
        wash_an <- wash_analytics_obj()
        if (is.null(wash_an)) {
          showNotification("No WASH results. Run the report first.", type = "error")
          return(invisible(NULL))
        }
        sheets <- list()
        results <- wash_an$plausibility_results
        if (!is.null(results) && length(results) > 0) {
          sheets[["Plausibility Results"]] <- do.call(rbind, lapply(names(results), function(nm) {
            r         <- results[[nm]]
            score_pct <- if (!is.null(r$penalty) && !is.null(r$max_penalty) && r$max_penalty > 0)
              round((1 - r$penalty / r$max_penalty) * 100, 1) else NA_real_
            data.frame(
              Check = if (!is.null(r$check_name)) r$check_name else nm, Key = nm,
              Penalty = r$penalty %||% NA_real_, Max_Penalty = r$max_penalty %||% NA_real_,
              Score_pct = score_pct, Test_statistic = round(r$test_statistic %||% NA_real_, 4),
              P_value = round(r$p_value %||% NA_real_, 4),
              Status = if (!is.na(score_pct)) ifelse(score_pct >= 80, "OK", "Issue") else "?",
              Message = r$message %||% "", stringsAsFactors = FALSE
            )
          }))
        }
        if (!is.null(wash_an$tables)) sheets <- c(sheets, .collect_all_tables(wash_an$tables))
        if (length(sheets) == 0) {
          showNotification("Nothing to export — run the report first.", type = "error")
          return(invisible(NULL))
        }
        tryCatch(openxlsx::write.xlsx(sheets, file),
          error = function(e) showNotification(paste("Export failed:", conditionMessage(e)), type = "error"))
      })

    observeEvent(input$quality_validated_wash, {
      iphra_try({
        iphra_set_checkbox_status("quality", "wash_quality_complete",
          isTRUE(input$quality_validated_wash), session)
      }, on_error = "warn", origin = "Quality WASH: Validation Checkbox")
    })

    # ── Debug ─────────────────────────────────────────────────────────────────
    output$session_log_output <- renderPrint({
      msgs <- session_log()
      if (length(msgs) == 0) cat("(no steps run yet — click Generate to start)\n")
      else cat(paste(msgs, collapse = "\n"), "\n")
    })

    output$wash_obj_structure <- renderPrint({
      wash_an <- wash_analytics_obj()
      if (is.null(wash_an)) { cat("wash_an not generated yet.\n"); return(invisible()) }
      cat("=== overall_score ===\n"); cat(wash_an$overall_score %||% NA, "\n\n")
      cat("=== analysis_results ===\n")
      ar <- wash_an$analysis_results
      if (is.null(ar)) cat("  (NULL)\n")
      else for (nm in names(ar)) {
        d <- ar[[nm]]
        if (is.data.frame(d)) cat(sprintf("  $%s: %d x %d\n", nm, nrow(d), ncol(d)))
        else cat(sprintf("  $%s: %s\n", nm, class(d)[[1]]))
      }
      cat("\n=== plausibility_results ===\n")
      pr <- wash_an$plausibility_results
      if (is.null(pr) || length(pr) == 0) cat("  (empty)\n")
      else for (nm in names(pr)) {
        r <- pr[[nm]]
        cat(sprintf("  %s: penalty=%s/%s\n", nm, r$penalty %||% NA, r$max_penalty %||% NA))
      }
      cat("\n=== tables — top-level: ===\n")
      tbls <- wash_an$tables
      if (is.null(tbls)) cat("  (NULL)\n") else cat(" ", paste(names(tbls), collapse = ", "), "\n")
      cat("\n=== visualizations — groups: ===\n")
      viz <- wash_an$visualizations
      if (is.null(viz) || length(viz) == 0) cat("  (empty)\n")
      else cat(" ", paste(names(viz), collapse = ", "), "\n")
    })

    output$download_wash_tables <- downloadHandler(
      filename = function() paste0("wash_tables_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content  = function(file) {
        wash_an <- wash_analytics_obj()
        if (is.null(wash_an)) { showNotification("No WASH object yet.", type = "warning"); return() }
        sheets <- .collect_all_tables(wash_an$tables %||% list())
        if (length(sheets) == 0) { showNotification("No exportable tables found.", type = "warning"); return() }
        openxlsx::write.xlsx(sheets, file)
      })

    output$download_wash_base_data <- downloadHandler(
      filename = function() paste0("wash_an_base_data_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content  = function(file) {
        wash_an <- wash_analytics_obj()
        if (is.null(wash_an)) { showNotification("No WASH object yet.", type = "warning"); return() }
        base <- tryCatch(as.data.frame(wash_an$data), error = function(e) NULL)
        if (is.null(base)) { showNotification("Could not extract base data.", type = "warning"); return() }
        openxlsx::write.xlsx(base, file)
      })

  })
}
