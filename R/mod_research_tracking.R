#' research_tracking UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_research_tracking_ui <- function(id) {
  ns <- NS(id)
  tagList(
    shiny::fluidRow(
      shiny::column(
        width = 8,
        offset = 2,
        shiny::tags$div(
          class = "research-cycle",
          style = "font-size: 110%; margin-top: 20px;",
          shiny::uiOutput(ns("cycle_table"))
        )
      )
    )
  )
}

#' research_tracking Server Functions
#'
#' @noRd
mod_research_tracking_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    # ────────────────────────────────────────────────
    # 1️⃣ Placeholder: reactiveVal for completion status
    # ────────────────────────────────────────────────
    completed_status <- reactiveVal(c(
      TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, TRUE,
      TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, TRUE, TRUE, FALSE,
      FALSE, FALSE, FALSE, FALSE, FALSE
    ))

    # (Later, replace with session$userData$project$get_stage_completion())

    # ---------------------
    # Dummy dataset
    # ---------------------

    # Using reactiveVal() lets you modify stages later (e.g. update statuses or add actions)
    stages <- reactiveVal()

    # Initialize stages reactively once
    observe({
      df <- data.frame(
        Group = c(
          rep(iphra_txt("Planning and Design"), 7),
          rep(iphra_txt("Data Processing and Quality Control"), 9),
          rep(iphra_txt("Analysis and Reporting"), 5)
        ),
        Step = c(
          iphra_txt("Selecting Research Goals and Objectives"),
          rep(iphra_txt("Choosing Tools and Indicators"), 3),
          iphra_txt("Sample Size Calculations"),
          iphra_txt("Survey Planning"),
          iphra_txt("Sampling"),
          rep(iphra_txt("Data Import"), 3),
          iphra_txt("Data Collection Monitoring"),
          rep(iphra_txt("Data Cleaning"), 3),
          rep(iphra_txt("Quality Checks"), 2),
          iphra_txt("Analysis"),
          iphra_txt("Integrated Analysis"),
          rep(iphra_txt("Reporting"), 3)
        ),
        Substep = c(
          "", iphra_txt("Household Tools"), iphra_txt("Key Informant Tools"), iphra_txt("Observation Tools"),
          "", "", "",
          iphra_txt("Household Data"), iphra_txt("Key Informant Data"), iphra_txt("Observation Data"),
          "", iphra_txt("Household Data"), iphra_txt("Key Informant Data"), iphra_txt("Observation Data"),
          iphra_txt("Reports Generated"), iphra_txt("Quality Validated"),
          "", "", iphra_txt("Preliminary PPT"), iphra_txt("Preliminary Report"), iphra_txt("Final Report")
        ),
        Completed = completed_status(),  # ✅ now safe, inside observe()
        stringsAsFactors = FALSE
      )

      df$Actions <- ""
      stages(df)
    })

    # ────────────────────────────────────────────────
    # 3️⃣ Helper: create an action button HTML string
    # ────────────────────────────────────────────────
    make_btn <- function(id, label, color_class = "btn-secondary") {
      as.character(shiny::actionButton(
        ns(id), label,
        class = paste("btn", color_class, "btn-sm action-btn"),
        style = "min-width:130px;"
      ))
    }


    # ────────────────────────────────────────────────
    # 4️⃣ Populate the Actions column reactively
    # ────────────────────────────────────────────────
    observe({
      df <- stages()  # get a copy of the current table

      # Assign action buttons (safe because we modify a copy)
      df$Actions[df$Step == iphra_txt("Sampling")] <- make_btn("export_tor", iphra_txt("Export ToR"), "btn-success")

      df$Actions[df$Step == iphra_txt("Data Import") & df$Substep == iphra_txt("Observation Data")] <-
        make_btn("export_raw", iphra_txt("Export Raw Data"), "btn-info")

      df$Actions[df$Step == iphra_txt("Data Cleaning") & df$Substep == iphra_txt("Observation Data")] <- paste0(
        make_btn("export_clean", iphra_txt("Clean Data"), "btn-warning"), " ",
        make_btn("export_logs", iphra_txt("Logs"), "btn-secondary"), " ",
        make_btn("export_rqa", iphra_txt("RQA File"), "btn-primary")
      )

      df$Actions[df$Step == iphra_txt("Quality Checks") & df$Substep == iphra_txt("Reports Generated")] <- make_btn("export_quality", iphra_txt("Quality Report"), "btn-success")
      df$Actions[df$Step == iphra_txt("Analysis")] <- make_btn("export_analysis", iphra_txt("Analysis Results"), "btn-primary")
      df$Actions[df$Step == iphra_txt("Integrated Analysis")] <- make_btn("export_integrated", iphra_txt("Integrated Results"), "btn-info")
      df$Actions[df$Step == iphra_txt("Reporting") & df$Substep == iphra_txt("Preliminary PPT")] <- make_btn("export_ppt", iphra_txt("Prelim PPT"), "btn-success")
      df$Actions[df$Step == iphra_txt("Reporting") & df$Substep == iphra_txt("Preliminary Report")] <- make_btn("export_report", iphra_txt("Prelim Report"), "btn-warning")

      # Update the reactiveVal
      stages(df)
    })

    # ────────────────────────────────────────────────
    # 5️⃣ Render the research cycle table
    # ────────────────────────────────────────────────
    output$cycle_table <- shiny::renderUI({
      df <- stages()
      if (is.null(df)) return(NULL)

      compute_rowspan <- function(vec) {
        runs <- rle(vec)
        rep(runs$lengths, times = runs$lengths)
      }
      group_span <- compute_rowspan(df$Group)
      step_span <- compute_rowspan(df$Step)

      shiny::tagList(
        shiny::tags$style(HTML("
          table.research-table {
            width: 100%;
            border-collapse: collapse;
            border: 1px solid #ddd;
            background: #fff;
          }
          table.research-table th, table.research-table td {
            border: 1px solid #ddd;
            padding: 8px;
            vertical-align: middle;
          }
          table.research-table th {
            background-color: #f4f4f4;
            text-align: left;
            font-weight: 600;
          }
          table.research-table tr:nth-child(even) {
            background-color: #fafafa;
          }
          .action-btn {
            margin: 2px;
          }
        ")),
        shiny::tags$table(
          class = "research-table",
          shiny::tags$thead(
            shiny::tags$tr(
              shiny::tags$th("Group", style="width:25%;"),
              shiny::tags$th("Step", style="width:25%;"),
              shiny::tags$th("Sub-step", style="width:20%;"),
              shiny::tags$th("Status", style="text-align:center; width:10%;"),
              shiny::tags$th("Actions", style="text-align:center; width:20%;")
            )
          ),
          shiny::tags$tbody({
            rows <- list()
            skip_group <- NULL
            skip_step <- NULL
            for (i in seq_len(nrow(df))) {
              group_td <- if (is.null(skip_group) || skip_group == 0) {
                rowspan <- group_span[i]
                skip_group <- rowspan - 1
                shiny::tags$td(rowspan = rowspan, df$Group[i], style = "font-weight:bold; background:#f9f9f9;")
              } else {
                skip_group <- skip_group - 1
                NULL
              }

              step_td <- if (is.null(skip_step) || skip_step == 0) {
                rowspan <- step_span[i]
                skip_step <- rowspan - 1
                shiny::tags$td(rowspan = rowspan, df$Step[i], style = "background:#fcfcfc;")
              } else {
                skip_step <- skip_step - 1
                NULL
              }

              status_td <- shiny::tags$td(
                style = "text-align:center;",
                if (isTRUE(df$Completed[i])) {
                  shiny::tags$span("\u2714", style="color:green; font-size:18px; font-weight:bold;")
                } else {
                  shiny::tags$span("\u274C", style="color:red; font-size:18px; font-weight:bold;")
                }
              )

              rows[[i]] <- shiny::tags$tr(
                group_td,
                step_td,
                shiny::tags$td(df$Substep[i]),
                status_td,
                shiny::tags$td(HTML(df$Actions[i]), style="text-align:center;")
              )
            }
            rows
          })
        )
      )
    })

    # ---- Dummy observers for all action buttons ----
    observeEvent(input$export_tor, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(iphra_txt("Validation checks passed (dummy mode)."), origin = iphra_txt("Export ToR"))

        # ────────────────────────────────────────────────
        }, step = "mod_research_tracking_server/observeEvent_export_tor/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.5)  # Simulate processing delay
        fake_path <- tempfile(fileext = ".docx")
        iphra_message(paste(iphra_txt("Simulated ToR export to:"), fake_path), origin = iphra_txt("Export ToR"))

        # ────────────────────────────────────────────────
        }, step = "mod_research_tracking_server/observeEvent_export_tor/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # No explicit showNotification() needed — iphra_message already does it.
        iphra_message(iphra_txt("ToR export simulated successfully"), origin = iphra_txt("Export ToR"))

        # Return value (optional)
        fake_path
        }, step = "mod_research_tracking_server/observeEvent_export_tor/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",          # Warn and continue (default)
      origin = iphra_txt("Research Tracking: Export Raw Data"),
      hint = iphra_txt("Check export function or file paths if this fails.")  # Optional
      )
    })

    observeEvent(input$export_raw, {

      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(iphra_txt("Validation checks passed (dummy mode)."), origin = iphra_txt("Export Raw Data"))

        # ────────────────────────────────────────────────
        }, step = "mod_research_tracking_server/observeEvent_export_raw/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.5)  # Simulate processing delay
        fake_path <- tempfile(fileext = ".xlsx")
        iphra_message(paste(iphra_txt("Simulated Raw Data export to:"), fake_path), origin = iphra_txt("Export Raw Data"))

        # ────────────────────────────────────────────────
        }, step = "mod_research_tracking_server/observeEvent_export_raw/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # No explicit showNotification() needed — iphra_message already does it.
        iphra_message(iphra_txt("Raw Data export simulated successfully"), origin = iphra_txt("Export Raw Data"))

        # Return value (optional)
        fake_path
        }, step = "mod_research_tracking_server/observeEvent_export_raw/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",          # Warn and continue (default)
      origin = iphra_txt("Research Tracking: Export Raw Data"),
      hint = iphra_txt("Check export function or file paths if this fails.")  # Optional
      )

    })

    observeEvent(input$export_clean, {

      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(iphra_txt("Validation checks passed (dummy mode)."), origin = iphra_txt("Export Clean Data"))

        # ────────────────────────────────────────────────
        }, step = "mod_research_tracking_server/observeEvent_export_clean/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.5)  # Simulate processing delay
        fake_path <- tempfile(fileext = ".docx")
        iphra_message(paste(iphra_txt("Simulated Clean Data export to:"), fake_path), origin = iphra_txt("Export Clean Data"))

        # ────────────────────────────────────────────────
        }, step = "mod_research_tracking_server/observeEvent_export_clean/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # No explicit showNotification() needed — iphra_message already does it.
        iphra_message(iphra_txt("Clean Data export simulated successfully"), origin = iphra_txt("Export Clean Data"))

        # Return value (optional)
        fake_path
        }, step = "mod_research_tracking_server/observeEvent_export_clean/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",          # Warn and continue (default)
      origin = iphra_txt("Research Tracking: Export Clean Data"),
      hint = iphra_txt("Check export function or file paths if this fails.")  # Optional
      )

    })

    observeEvent(input$export_logs, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(iphra_txt("Validation checks passed (dummy mode)."), origin = iphra_txt("Export Cleaning Logs"))

        # ────────────────────────────────────────────────
        }, step = "mod_research_tracking_server/observeEvent_export_logs/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.5)  # Simulate processing delay
        fake_path <- tempfile(fileext = ".docx")
        iphra_message(paste(iphra_txt("Simulated Cleaning Logs export to:"), fake_path), origin = iphra_txt("Export Cleaning Logs"))

        # ────────────────────────────────────────────────
        }, step = "mod_research_tracking_server/observeEvent_export_logs/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # No explicit showNotification() needed — iphra_message already does it.
        iphra_message(iphra_txt("Cleaning Logs export simulated successfully"), origin = iphra_txt("Export Cleaning Logs"))

        # Return value (optional)
        fake_path
        }, step = "mod_research_tracking_server/observeEvent_export_logs/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",          # Warn and continue (default)
      origin = iphra_txt("Research Tracking: Export Cleaning Logs"),
      hint = iphra_txt("Check export function or file paths if this fails.")  # Optional
      )
    })

    observeEvent(input$export_rqa, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(iphra_txt("Validation checks passed (dummy mode)."), origin = iphra_txt("Export Package for Research Quality Assurance (RQA) team"))

        # ────────────────────────────────────────────────
        }, step = "mod_research_tracking_server/observeEvent_export_rqa/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.5)  # Simulate processing delay
        fake_path <- tempfile(fileext = ".docx")
        iphra_message(paste(iphra_txt("RQA Package export to:"), fake_path), origin = iphra_txt("Export Package for Research Quality Assurance (RQA) team"))

        # ────────────────────────────────────────────────
        }, step = "mod_research_tracking_server/observeEvent_export_rqa/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # No explicit showNotification() needed — iphra_message already does it.
        iphra_message(iphra_txt("RQA Package export simulated successfully"), origin = iphra_txt("Export Package for Research Quality Assurance (RQA) team"))

        # Return value (optional)
        fake_path
        }, step = "mod_research_tracking_server/observeEvent_export_rqa/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",          # Warn and continue (default)
      origin = iphra_txt("Research Tracking: RQA Package"),
      hint = iphra_txt("Check export function or file paths if this fails.")  # Optional
      )
    })

    observeEvent(input$export_quality, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(iphra_txt("Validation checks passed (dummy mode)."), origin = iphra_txt("Export Quality Reports"))

        # ────────────────────────────────────────────────
        }, step = "mod_research_tracking_server/observeEvent_export_quality/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.5)  # Simulate processing delay
        fake_path <- tempfile(fileext = ".docx")
        iphra_message(paste(iphra_txt("Quality Reports export to:"), fake_path), origin = iphra_txt("Export Quality Reports"))

        # ────────────────────────────────────────────────
        }, step = "mod_research_tracking_server/observeEvent_export_quality/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # No explicit showNotification() needed — iphra_message already does it.
        iphra_message(iphra_txt("Quality Reports export simulated successfully"), origin = iphra_txt("Export Quality Reports"))

        # Return value (optional)
        fake_path
        }, step = "mod_research_tracking_server/observeEvent_export_quality/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",          # Warn and continue (default)
      origin = iphra_txt("Research Tracking: RQA Package"),
      hint = iphra_txt("Check export function or file paths if this fails.")  # Optional
      )

    })

    observeEvent(input$export_analysis, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(iphra_txt("Validation checks passed (dummy mode)."), origin = iphra_txt("Export Analyses"))

        # ────────────────────────────────────────────────
        }, step = "mod_research_tracking_server/observeEvent_export_analysis/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.5)  # Simulate processing delay
        fake_path <- tempfile(fileext = ".docx")
        iphra_message(paste(iphra_txt("Analyses export to:"), fake_path), origin = iphra_txt("Export Analyses"))

        # ────────────────────────────────────────────────
        }, step = "mod_research_tracking_server/observeEvent_export_analysis/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # No explicit showNotification() needed — iphra_message already does it.
        iphra_message(iphra_txt("Analyses export simulated successfully"), origin = iphra_txt("Export Analyses"))

        # Return value (optional)
        fake_path
        }, step = "mod_research_tracking_server/observeEvent_export_analysis/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",          # Warn and continue (default)
      origin = iphra_txt("Research Tracking: Analyses"),
      hint = iphra_txt("Check export function or file paths if this fails.")  # Optional
      )
    })

    observeEvent(input$export_integrated, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(iphra_txt("Validation checks passed (dummy mode)."), origin = iphra_txt("Export Integrated Analysis"))

        # ────────────────────────────────────────────────
        }, step = "mod_research_tracking_server/observeEvent_export_integrated/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.5)  # Simulate processing delay
        fake_path <- tempfile(fileext = ".docx")
        iphra_message(paste(iphra_txt("Integrated Analysis export to:"), fake_path), origin = iphra_txt("Export Integrated Analysis"))

        # ────────────────────────────────────────────────
        }, step = "mod_research_tracking_server/observeEvent_export_integrated/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # No explicit showNotification() needed — iphra_message already does it.
        iphra_message(iphra_txt("Integrated Analysis export simulated successfully"), origin = iphra_txt("Export Integrated Analysis"))

        # Return value (optional)
        fake_path
        }, step = "mod_research_tracking_server/observeEvent_export_integrated/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",          # Warn and continue (default)
      origin = iphra_txt("Research Tracking: Integrated Analysis"),
      hint = iphra_txt("Check export function or file paths if this fails.")  # Optional
      )
    })

    observeEvent(input$export_ppt, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(iphra_txt("Validation checks passed (dummy mode)."), origin = iphra_txt("Export Preliminary PPT"))

        # ────────────────────────────────────────────────
        }, step = "mod_research_tracking_server/observeEvent_export_ppt/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.5)  # Simulate processing delay
        fake_path <- tempfile(fileext = ".docx")
        iphra_message(paste(iphra_txt("Preliminary PPT export to:"), fake_path), origin = iphra_txt("Export Preliminary PPT"))

        # ────────────────────────────────────────────────
        }, step = "mod_research_tracking_server/observeEvent_export_ppt/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # No explicit showNotification() needed — iphra_message already does it.
        iphra_message(iphra_txt("Preliminary PPT export simulated successfully"), origin = iphra_txt("Export Preliminary PPT"))

        # Return value (optional)
        fake_path
        }, step = "mod_research_tracking_server/observeEvent_export_ppt/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",          # Warn and continue (default)
      origin = iphra_txt("Research Tracking: Preliminary PPT"),
      hint = iphra_txt("Check export function or file paths if this fails.")  # Optional
      )
    })

    observeEvent(input$export_report, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(iphra_txt("Validation checks passed (dummy mode)."), origin = iphra_txt("Export Preliminary Report"))

        # ────────────────────────────────────────────────
        }, step = "mod_research_tracking_server/observeEvent_export_report/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.5)  # Simulate processing delay
        fake_path <- tempfile(fileext = ".docx")
        iphra_message(paste(iphra_txt("Preliminary Report export to:"), fake_path), origin = iphra_txt("Export Preliminary Report"))

        # ────────────────────────────────────────────────
        }, step = "mod_research_tracking_server/observeEvent_export_report/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # No explicit showNotification() needed — iphra_message already does it.
        iphra_message(iphra_txt("Preliminary Report export simulated successfully"), origin = iphra_txt("Export Preliminary Report"))

        # Return value (optional)
        fake_path
        }, step = "mod_research_tracking_server/observeEvent_export_report/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",          # Warn and continue (default)
      origin = iphra_txt("Research Tracking: Preliminary Report"),
      hint = iphra_txt("Check export function or file paths if this fails.")  # Optional
      )
    })


  })
}

## To be copied in the UI
# mod_research_tracking_ui("research_tracking_1")

## To be copied in the server
# mod_research_tracking_server("research_tracking_1")
