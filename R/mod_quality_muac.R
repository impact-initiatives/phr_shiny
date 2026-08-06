#' MUAC/Nutrition Quality Checks UI
#'
#' @description UI for running and reviewing MUAC/anthropometry quality-check
#'   analytics. Uses the `NutritionIndividualData` analytics (type="nutrition"),
#'   which includes the anthropometry quality schema covering MUAC, WHZ, WAZ,
#'   HAZ. If only MUAC data was collected (no IYCF), the IYCF-specific checks
#'   simply return empty results.
#'
#' @param id Module namespace id.
#'
#' @return A `shiny.tag.list` UI definition.
#' @export
mod_quality_muac_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(),

    fluidRow(
      column(width = 12,
        wellPanel(
          style = "background:#fff8e1; padding:10px 16px; margin-bottom:4px;",
          tags$p(style = "margin:0; font-size:0.85em; color:#666;",
            icon("info-circle"),
            " MUAC quality checks run on the Nutrition/MUAC individual dataset using the",
            tags$code("\"nutrition\""), "analytics type. All anthropometric checks (MUAC, WHZ, WAZ, HAZ)",
            " are covered by the same analytics object as the Nutrition tab.")
        )
      )
    ),

    fluidRow(
      column(width = 12,
        div(style = "display: flex; align-items: center; gap: 12px;",
          actionButton(ns("generate_muac_quality"), "Generate MUAC Quality Report", class = "btn-primary"),
          downloadButton(ns("export_muac_quality"), "Export MUAC Quality Report", class = "btn-warning"),
          div(style = "display: flex; align-items: center; margin-top: 3px;",
            tags$input(id = ns("quality_validated_muac"), type = "checkbox", style = "margin-right: 6px;"),
            tags$label(`for` = ns("quality_validated_muac"), "Quality Validated",
                       style = "margin-bottom: 0; font-weight: normal;"))
        )
      )
    ),

    br(),
    fluidRow(column(12, uiOutput(ns("quality_status")))),
    br(),

    tabsetPanel(
      id = ns("muac_tabs"),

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
                 plotOutput(ns("quality_plot_muac"), height = "380px"))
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
            selectInput(ns("table_muac_selector"), "Choose Table:",
                        choices = c("No tables yet — generate report first"))),
          column(width = 4,
            selectInput(ns("select_strata_muac"), "Filter by Strata:", choices = NULL)),
          column(width = 3, br(),
            downloadButton(ns("download_all_plaus_tables"), "Download All Tables (.xlsx)",
                           class = "btn-sm btn-info"))
        ),
        uiOutput(ns("table_muac_view"))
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
          downloadButton(ns("download_muac_tables"),    "Download plausibility tables (.xlsx)", class = "btn-info btn-sm"),
          downloadButton(ns("download_muac_base_data"), "Download muac_an base data (.xlsx)",   class = "btn-info btn-sm")),
        verbatimTextOutput(ns("muac_obj_structure"))
      )
    ),

    br()
  )
}


#' MUAC/Nutrition Quality Checks Server
#'
#' @description Runs MUAC/anthropometry analytics/quality checks against the
#'   standardized household data.
#'
#' @param id Module namespace id.
#'
#' @return No return value; sets up reactive server logic as a side effect.
#' @export
mod_quality_muac_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    iphra_register_progress("quality", "muac_quality_complete", session)

    muac_analytics_obj <- reactiveVal(NULL)

    quality_state <- reactiveValues(
      generated = FALSE,
      score     = NA_real_,
      message   = "Run 'Generate MUAC Quality Report' to start."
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

    # ── Generate ──────────────────────────────────────────────────────────────
    observeEvent(input$generate_muac_quality, {
      iphra_try({

        result <- iphra_try_step({
          hh_obj <- iphra_get_modules(session)$household_data
          iphra_assert(!is.null(hh_obj), "No household data in session. Import data first.")
          nut_linked <- hh_obj$linked_objects[["nutrition"]]
          iphra_assert(!is.null(nut_linked),
            "No nutrition/MUAC data linked. Import nutrition/MUAC data in the Data Import tab.")
          nut_obj <- nut_linked$object
          iphra_assert(!is.null(nut_obj), "Nutrition/MUAC data object is NULL.")
          stage <- if (isTRUE(hh_obj$cleaned)) "clean" else {
            iphra_assert(isTRUE(hh_obj$standardized),
              "Data must be standardized (or cleaned) before running quality checks.")
            "standardized"
          }
          list(nut_obj = nut_obj, stage = stage)
        }, step = "Pre-conditions")
        if (iphra_failed(result)) {
          err <- result$error %||% "Unknown error."
          quality_state$message <- err
          showNotification(err, type = "error", duration = NULL)
          return(invisible(NULL))
        }
        nut_obj <- result$nut_obj
        stage   <- result$stage

        result <- iphra_try_step({
          quality_state$message <- paste0("Generating MUAC/Nutrition analytics from '", stage, "' data...")
          muac_an <- iphra_with_silent_notify(session,
            nut_obj$generate_data_analytics(stage = stage, type = "nutrition"),
            keep_errors = TRUE
          )
          iphra_assert(!is.null(muac_an), "generate_data_analytics() returned NULL.")

          quality_state$message <- "Step 1/3: run_analysis()..."
          iphra_with_silent_notify(session, muac_an$run_analysis(), keep_errors = TRUE)

          quality_state$message <- "Step 2/3: run_quality_checks()..."
          iphra_with_silent_notify(session, muac_an$run_quality_checks(), keep_errors = TRUE)

          quality_state$message <- "Step 3/3: run_outputs()..."
          iphra_with_silent_notify(session, muac_an$run_outputs(), keep_errors = TRUE)

          quality_state$score     <- tryCatch(muac_an$overall_score / 100, error = function(e) NA_real_)
          quality_state$generated <- TRUE
          quality_state$message   <- paste0("All steps complete on '", stage, "' data. ",
                                            length(muac_an$plausibility_results), " checks run.")
          muac_an
        }, step = "Run quality checks")
        if (iphra_failed(result)) {
          err <- result$error %||% "Unknown error."
          quality_state$message <- err
          showNotification(err, type = "error", duration = NULL)
          return(invisible(NULL))
        }
        muac_an <- result

        result <- iphra_try_step({
          iphra_set_module("muac_analytics", muac_an, session)
          muac_analytics_obj(muac_an)

          check_names <- names(muac_an$plausibility_results)
          if (length(check_names) > 0)
            updateSelectInput(session, "plaus_check_selector",
              choices = check_names, selected = check_names[[1]])

          all_choices <- .build_table_choices(muac_an$tables)
          if (length(all_choices) > 0)
            updateSelectInput(session, "table_muac_selector",
              choices = all_choices, selected = all_choices[[1]])
          else
            updateSelectInput(session, "table_muac_selector",
              choices = c("No tables generated"), selected = "No tables generated")

          viz_groups <- names(muac_an$visualizations)
          if (length(viz_groups) > 0)
            updateSelectInput(session, "viz_group", choices = viz_groups, selected = viz_groups[[1]])

          iphra_set_checkbox_status("quality", "muac_quality_complete", TRUE, session)
          iphra_set_unsaved_changes(TRUE, session)

          score_str <- if (!is.null(muac_an$overall_score) && !is.na(muac_an$overall_score))
            paste0(round(muac_an$overall_score, 1), "%") else "N/A"
          showNotification(paste0("MUAC quality checks complete. Score: ", score_str),
                           type = "message", duration = 5)
        }, step = "Store results")
        if (iphra_failed(result)) {
          err <- result$error %||% "Unknown error."
          quality_state$message <- err
          showNotification(err, type = "error", duration = NULL)
          return(invisible(NULL))
        }

      }, on_error = "warn", origin = "Quality MUAC: Generate Report",
         hint = "Ensure nutrition/MUAC data has been imported and the household data standardized.")
    })

    # ── Tab 1 ─────────────────────────────────────────────────────────────────
    render_analysis_tab <- function(field_name) {
      rhandsontable::renderRHandsontable({
        req(muac_analytics_obj())
        res <- muac_analytics_obj()$analysis_results
        validate(need(!is.null(res), "No analysis results yet."))
        df <- res[[field_name]]
        validate(need(is.data.frame(df) && nrow(df) > 0,
          paste0("analysis_results$", field_name, " is empty.")))
        rhandsontable::rhandsontable(df, readOnly = TRUE, height = 450, width = "100%") |>
          rhandsontable::hot_table(stretchH = "all")
      })
    }
    output$analysis_base_table   <- render_analysis_tab("base")
    output$analysis_survey_table <- render_analysis_tab("survey_design")

    # ── Tab 2 ─────────────────────────────────────────────────────────────────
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
      req(muac_analytics_obj())
      results <- muac_analytics_obj()$plausibility_results
      validate(need(length(results) > 0, "No plausibility results yet."))
      df <- .plaus_summary_df(results)
      score_rnd  <- htmlwidgets::JS("function(instance,td,row,col,prop,value,cellProperties){Handsontable.renderers.NumericRenderer.apply(this,arguments);if(value!==null&&value>=80){td.style.color='#2e7d32';td.style.fontWeight='bold';}else{td.style.color='#c62828';td.style.fontWeight='bold';}}")
      status_rnd <- htmlwidgets::JS("function(instance,td,row,col,prop,value,cellProperties){Handsontable.renderers.TextRenderer.apply(this,arguments);if(value==='OK'){td.style.color='#2e7d32';td.style.fontWeight='bold';}else{td.style.color='#c62828';td.style.fontWeight='bold';}}")
      rhandsontable::rhandsontable(df, readOnly = TRUE, height = 350, width = "100%") |>
        rhandsontable::hot_table(stretchH = "all") |>
        rhandsontable::hot_col("Score_pct", renderer = score_rnd) |>
        rhandsontable::hot_col("Status",    renderer = status_rnd)
    })

    output$quality_plot_muac <- renderPlot({
      req(muac_analytics_obj())
      results <- muac_analytics_obj()$plausibility_results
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
        ggplot2::labs(title = "MUAC Quality Check Scores", x = NULL, y = "Score (%)") +
        ggplot2::theme_minimal(base_size = 12)
    })

    output$plaus_check_detail <- renderPrint({
      req(muac_analytics_obj(), input$plaus_check_selector)
      results <- muac_analytics_obj()$plausibility_results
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

    # ── Tab 3 ─────────────────────────────────────────────────────────────────
    output$quality_issues_table <- rhandsontable::renderRHandsontable({
      req(muac_analytics_obj())
      log <- muac_analytics_obj()$quality_issues_log
      validate(need(!is.null(log) && (is.data.frame(log) || inherits(log, "tbl")),
        "quality_issues_log is empty or not yet populated."))
      df <- as.data.frame(log)
      validate(need(nrow(df) > 0, "quality_issues_log has 0 rows."))
      rhandsontable::rhandsontable(df, readOnly = TRUE, height = 500, width = "100%") |>
        rhandsontable::hot_table(stretchH = "all")
    })

    # ── Tab 4 ─────────────────────────────────────────────────────────────────
    selected_table_raw <- reactive({
      req(muac_analytics_obj(), input$table_muac_selector)
      .get_table_obj(muac_analytics_obj(), input$table_muac_selector)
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
          updateSelectInput(session, "select_strata_muac", choices = c("All", vals), selected = "All")
          return()
        }
      }
      updateSelectInput(session, "select_strata_muac", choices = c("All"), selected = "All")
    })

    output$table_muac_view <- renderUI({
      obj <- tryCatch(selected_table_raw(), error = function(e) NULL)
      req(!is.null(obj))
      if (inherits(obj, "flextable"))
        return(div(style = "overflow-x:auto;width:100%;", flextable::htmltools_value(obj)))
      if (inherits(obj, "gt_tbl"))
        return(div(style = "overflow-x:auto;width:100%;", gt::as_raw_html(obj)))
      if (is.data.frame(obj)) {
        tbl <- obj
        if (!is.null(input$select_strata_muac) && input$select_strata_muac != "All") {
          strata_col <- intersect(c("stratum", "strata", "Strata", "group"), names(tbl))
          if (length(strata_col) > 0)
            tbl <- tbl[tbl[[strata_col[1]]] == input$select_strata_muac, , drop = FALSE]
        }
        req(nrow(tbl) > 0)
        hw <- rhandsontable::rhandsontable(tbl, readOnly = TRUE, height = 450, width = "100%") |>
          rhandsontable::hot_table(stretchH = "all")
        return(htmlwidgets::as.tags(hw))
      }
      validate(need(FALSE, paste0("Cannot display: ", paste(class(obj), collapse = ", "))))
    })

    # ── Tab 5 ─────────────────────────────────────────────────────────────────
    viz_group_items <- reactive({
      req(muac_analytics_obj(), input$viz_group)
      viz <- muac_analytics_obj()$visualizations
      validate(need(!is.null(viz) && length(viz) > 0, "No visualizations yet."))
      grp <- viz[[input$viz_group]]
      validate(need(!is.null(grp) && length(grp) > 0, paste0("No items in group '", input$viz_group, "'.")))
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
      validate(need(inherits(plot_obj, "ggplot"), paste0("'", input$viz_name, "' is not a ggplot.")))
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
    output$download_plaus_results <- downloadHandler(
      filename = function() paste0("muac_plausibility_results_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content  = function(file) {
        results <- muac_analytics_obj()$plausibility_results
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
      filename = function() paste0("muac_tables_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content  = function(file) {
        all_tables <- muac_analytics_obj()$tables
        if (is.null(all_tables) || length(all_tables) == 0) {
          showNotification("No tables found.", type = "warning"); return()
        }
        sheets <- .collect_all_tables(all_tables)
        if (length(sheets) == 0) { showNotification("No exportable tables found.", type = "warning"); return() }
        openxlsx::write.xlsx(sheets, file)
      })

    output$export_muac_quality <- downloadHandler(
      filename = function() paste0("muac_quality_report_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content  = function(file) {
        muac_an <- muac_analytics_obj()
        if (is.null(muac_an)) {
          showNotification("No MUAC results. Run the report first.", type = "error")
          return(invisible(NULL))
        }
        sheets <- list()
        results <- muac_an$plausibility_results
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
        if (!is.null(muac_an$tables)) sheets <- c(sheets, .collect_all_tables(muac_an$tables))
        if (length(sheets) == 0) {
          showNotification("Nothing to export — run the report first.", type = "error")
          return(invisible(NULL))
        }
        tryCatch(openxlsx::write.xlsx(sheets, file),
          error = function(e) showNotification(paste("Export failed:", conditionMessage(e)), type = "error"))
      })

    observeEvent(input$quality_validated_muac, {
      iphra_try({
        iphra_set_checkbox_status("quality", "muac_quality_complete",
          isTRUE(input$quality_validated_muac), session)
      }, on_error = "warn", origin = "Quality MUAC: Validation Checkbox")
    })

    # ── Debug ─────────────────────────────────────────────────────────────────
    output$muac_obj_structure <- renderPrint({
      muac_an <- muac_analytics_obj()
      if (is.null(muac_an)) { cat("muac_an not generated yet.\n"); return(invisible()) }
      cat("=== overall_score ===\n"); cat(muac_an$overall_score %||% NA, "\n\n")
      cat("=== analysis_results ===\n")
      ar <- muac_an$analysis_results
      if (is.null(ar)) cat("  (NULL)\n")
      else for (nm in names(ar)) {
        d <- ar[[nm]]
        if (is.data.frame(d)) cat(sprintf("  $%s: %d x %d\n", nm, nrow(d), ncol(d)))
        else cat(sprintf("  $%s: %s\n", nm, class(d)[[1]]))
      }
      cat("\n=== plausibility_results ===\n")
      pr <- muac_an$plausibility_results
      if (is.null(pr) || length(pr) == 0) cat("  (empty)\n")
      else for (nm in names(pr)) {
        r <- pr[[nm]]
        cat(sprintf("  %s: penalty=%s/%s\n", nm, r$penalty %||% NA, r$max_penalty %||% NA))
      }
      cat("\n=== tables — top-level: ===\n")
      tbls <- muac_an$tables
      if (is.null(tbls)) cat("  (NULL)\n") else cat(" ", paste(names(tbls), collapse = ", "), "\n")
      cat("\n=== visualizations — groups: ===\n")
      viz <- muac_an$visualizations
      if (is.null(viz) || length(viz) == 0) cat("  (empty)\n")
      else cat(" ", paste(names(viz), collapse = ", "), "\n")
    })

    output$download_muac_tables <- downloadHandler(
      filename = function() paste0("muac_tables_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content  = function(file) {
        muac_an <- muac_analytics_obj()
        if (is.null(muac_an)) { showNotification("No MUAC object yet.", type = "warning"); return() }
        sheets <- .collect_all_tables(muac_an$tables %||% list())
        if (length(sheets) == 0) { showNotification("No exportable tables found.", type = "warning"); return() }
        openxlsx::write.xlsx(sheets, file)
      })

    output$download_muac_base_data <- downloadHandler(
      filename = function() paste0("muac_an_base_data_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content  = function(file) {
        muac_an <- muac_analytics_obj()
        if (is.null(muac_an)) { showNotification("No MUAC object yet.", type = "warning"); return() }
        base <- tryCatch(as.data.frame(muac_an$data), error = function(e) NULL)
        if (is.null(base)) { showNotification("Could not extract base data.", type = "warning"); return() }
        openxlsx::write.xlsx(base, file)
      })

  })
}
