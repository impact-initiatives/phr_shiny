#' analysis_summary UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_analysis_summary_ui <- function(id) {
  ns <- NS(id)
  tagList(

    # --- Row 1: Two Columns ---
    fluidRow(

      # =====================================================
      # --- Column 1: Table & Report Section ---
      # =====================================================
      column(
        width = 6,

        # --- Row with buttons + simple checkbox ---
        div(
          style = "display: flex; align-items: center; gap: 10px; flex-wrap: wrap;",
          actionButton(ns("generate_report"), iphra_txt("Generate Analysis"), class = "btn-primary"),
          actionButton(ns("export_report"), iphra_txt("Export Analysis"), class = "btn-warning"),
          checkboxInput(
            ns('analysis_complete_a'),
            label = strong(iphra_txt('Analysis Complete')),
            value = FALSE,
            width = 'auto'
          )
        ),

        br(),

        # --- Disaggregation + Strata Inputs ---
        fluidRow(
          style = "display: flex; align-items: center; gap: 15px; flex-wrap: wrap;",
          div(
            style = "flex: 1;",
            selectInput(
              ns("table_a_selector"),
              label = iphra_txt("Choose Disaggregation:"),
              choices = c("Table A1", "Table A2", "Table A3"),
              selected = "Table A1"
            )
          ),
          div(
            style = "flex: 1;",
            selectInput(ns("select_strata_a"), iphra_txt("Select Strata:"), choices = NULL)
          )
        ),

        br(),
        reactable::reactableOutput(ns("table_a_view"))
      ),

      # =====================================================
      # --- Column 2: Visualization Section ---
      # =====================================================
      column(
        width = 6,
        br(),

        # --- Row with buttons ---
        div(
          style = "display: flex; align-items: center; gap: 10px; flex-wrap: wrap;",
          actionButton(ns("generate_graphic"), iphra_txt("Generate Graphic"), class = "btn-primary"),
          actionButton(ns("export_graphic"), iphra_txt("Export Graphic"), class = "btn-warning")
        ),

        br(),

        # --- Visualization Inputs ---
        fluidRow(
          column(
            width = 4,
            selectInput(
              ns("disaggregation_level"),
              label = iphra_txt("Select Disaggregation Level:"),
              choices = c(iphra_txt("National"), iphra_txt("Regional"), iphra_txt("District"))
            )
          ),
          column(
            width = 4,
            selectInput(
              ns("select_strata_b"),
              label = iphra_txt("Select Strata:"),
              choices = NULL
            )
          ),
          column(
            width = 4,
            selectInput(
              ns("viz_type"),
              label = iphra_txt("Visualization Type:"),
              choices = c(iphra_txt("Bar Plot"), iphra_txt("Line Plot"), iphra_txt("Heatmap"))
            )
          )
        ),

        plotOutput(ns("quality_plot"), height = "400px")
      )
    )
  )
}
#' analysis_summary Server Functions
#'
#' @noRd
mod_analysis_summary_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    # =====================================================
    # --- Dummy Data for Testing ---
    # =====================================================
    full_data_a <- reactive({
      data.frame(
        ID = 1:50,
        Strata = sample(c("Urban", "Rural", "Peri-Urban"), 50, replace = TRUE),
        Var1 = rnorm(50),
        Var2 = runif(50),
        Var3 = sample(LETTERS[1:5], 50, replace = TRUE),
        Var4 = sample(1:100, 50),
        Var5 = rbinom(50, 1, 0.5),
        Var6 = sample(c("Yes", "No"), 50, replace = TRUE),
        Var7 = rnorm(50),
        Var8 = sample(month.name, 50, replace = TRUE),
        Var9 = sample(c("Low", "Medium", "High"), 50, replace = TRUE),
        stringsAsFactors = FALSE
      )
    })

    # =====================================================
    # --- Observer: Update Strata Select Inputs (Table) ---
    # =====================================================
    observe({
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Preparing to update analysis strata selector options (Table)."),
          origin = iphra_txt("Analysis Summary: Table Strata Selector Update")
        )

        strata_a <- unique(full_data_a()$Strata)
        if (length(strata_a) == 0) return(NULL)
        }, step = "mod_analysis_summary_server/observe/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          updateSelectInput(session, "select_strata_a",
                          choices = c("All", strata_a),
                          selected = "All")

        # --- Future: link strata options to session state ---
        # session$userData$analysis_summary$strata_a <- strata_a

        iphra_message(
          iphra_txt("Core Logic executed: Table strata selector updated successfully."),
          origin = iphra_txt("Analysis Summary: Table Strata Selector Update")
        )
        }, step = "mod_analysis_summary_server/observe/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Table strata selector observer executed successfully."),
          origin = iphra_txt("Analysis Summary: Table Strata Selector Update")
        )
        }, step = "mod_analysis_summary_server/observe/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Summary: Table Strata Selector Update"),
      hint = iphra_txt("Ensure full_data_a() contains a valid 'Strata' column.")
      )
    })

    # =====================================================
    # --- Observer: Update Strata Select Inputs (Visualization) ---
    # =====================================================
    observe({
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Preparing to update visualization strata selector options."),
          origin = iphra_txt("Analysis Summary: Visualization Strata Selector Update")
        )

        # Dummy values for strata (for visualization selector)
        strata_b <- c("National", "Region 1", "Region 2", "Region 3", "District 1", "District 2")
        }, step = "mod_analysis_summary_server/observe_2/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          updateSelectInput(session, "select_strata_b",
                          choices = c("All", strata_b),
                          selected = "All")

        # --- Future: link visualization strata options to session state ---
        # session$userData$analysis_summary$strata_b <- strata_b

        iphra_message(
          iphra_txt("Core Logic executed: Visualization strata selector updated successfully."),
          origin = iphra_txt("Analysis Summary: Visualization Strata Selector Update")
        )
        }, step = "mod_analysis_summary_server/observe_2/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Visualization strata selector observer executed successfully."),
          origin = iphra_txt("Analysis Summary: Visualization Strata Selector Update")
        )
        }, step = "mod_analysis_summary_server/observe_2/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Summary: Visualization Strata Selector Update"),
      hint = iphra_txt("Ensure visualization strata list is correctly defined.")
      )
    })

    # =====================================================
    # --- Reactive Table Filtering ---
    # =====================================================
    filtered_data_a <- reactive({
      if (is.null(input$select_strata_a) || input$select_strata_a == "All") {
        full_data_a()
      } else {
        subset(full_data_a(), Strata == input$select_strata_a)
      }
    })

    # =====================================================
    # --- Render Table ---
    # =====================================================
    output$table_a_view <- reactable::renderReactable({
      reactable::reactable(
        filtered_data_a(),
        bordered = TRUE,
        striped = TRUE,
        highlight = TRUE,
        resizable = TRUE,
        pagination = FALSE,
        style = list(height = "450px", overflowY = "auto", width = "100%", fontSize = "11px")
      )
    })

    # =====================================================
    # --- Render Plot ---
    # =====================================================
    output$quality_plot <- renderPlot({
      disagg <- input$disaggregation_level
      viz_type <- input$viz_type
      df <- data.frame(Category = c("A", "B", "C"), Value = c(10, 20, 15))

      if (viz_type == "Bar Plot") {
        ggplot(df, aes(x = Category, y = Value, fill = Category)) +
          geom_bar(stat = "identity") +
          labs(title = paste("Bar Plot -", disagg))
      } else if (viz_type == "Line Plot") {
        ggplot(df, aes(x = Category, y = Value, group = 1)) +
          geom_line() + geom_point() +
          labs(title = paste("Line Plot -", disagg))
      } else {
        df_heat <- expand.grid(X = 1:3, Y = 1:3)
        df_heat$Z <- sample(1:100, 9)
        ggplot(df_heat, aes(x = X, y = Y, fill = Z)) +
          geom_tile() + labs(title = paste("Heatmap -", disagg))
      }
    })

    # =====================================================
    # --- Observer: Analysis Complete Checkbox ---
    # =====================================================
    observeEvent(input$analysis_complete_a, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Validation checks passed (dummy mode)."),
          origin = iphra_txt("Analysis Summary: Analysis Complete Toggle")
        )
        }, step = "mod_analysis_summary_server/observeEvent_analysis_complete_a/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          if (isTRUE(input$analysis_complete_a)) {
          # session$userData$analysis_summary$complete <- TRUE
          iphra_message(
            iphra_txt("Analysis Summary marked as COMPLETE ✅"),
            origin = iphra_txt("Analysis Summary: Analysis Complete Toggle")
          )
        } else {
          # session$userData$analysis_summary$complete <- FALSE
          iphra_message(
            iphra_txt("Analysis Summary marked as INCOMPLETE ❌"),
            origin = iphra_txt("Analysis Summary: Analysis Complete Toggle")
          )
        }

        iphra_message(
          iphra_txt("Core Logic executed: analysis completion state recorded successfully."),
          origin = iphra_txt("Analysis Summary: Analysis Complete Toggle")
        )
        }, step = "mod_analysis_summary_server/observeEvent_analysis_complete_a/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Analysis completion toggle observer executed successfully."),
          origin = iphra_txt("Analysis Summary: Analysis Complete Toggle")
        )
        }, step = "mod_analysis_summary_server/observeEvent_analysis_complete_a/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Summary: Analysis Complete Toggle"),
      hint = iphra_txt("Check event binding or session state if this toggle fails.")
      )
    })

    # =====================================================
    # --- Observer: Generate Analysis ---
    # =====================================================
    observeEvent(input$generate_report, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Validation checks passed (dummy mode)."),
          origin = iphra_txt("Analysis Summary: Generate Analysis")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_summary_server/observeEvent_generate_report/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.3)

        # --- Future: trigger summary computation and caching ---
        # session$userData$analysis_summary$report <- compute_analysis_report()

        iphra_message(
          iphra_txt("Core Logic executed: analysis generation simulated successfully."),
          origin = iphra_txt("Analysis Summary: Generate Analysis")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_summary_server/observeEvent_generate_report/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Analysis generation observer executed successfully (placeholder)."),
          origin = iphra_txt("Analysis Summary: Generate Analysis")
        )
        }, step = "mod_analysis_summary_server/observeEvent_generate_report/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Summary: Generate Analysis"),
      hint = iphra_txt("Check event binding or reactive computation logic if this fails.")
      )
    })


    # =====================================================
    # --- Observer: Export Analysis ---
    # =====================================================
    observeEvent(input$export_report, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("User initiated export of analysis results."),
          origin = iphra_txt("Analysis Summary: Export Analysis")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_summary_server/observeEvent_export_report/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.3)

        # --- Future: export analysis data to file ---
        # export_analysis_results(session$userData$analysis_summary$report)

        iphra_message(
          iphra_txt("Core Logic executed: analysis export simulated successfully."),
          origin = iphra_txt("Analysis Summary: Export Analysis")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_summary_server/observeEvent_export_report/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Analysis export observer executed successfully (placeholder)."),
          origin = iphra_txt("Analysis Summary: Export Analysis")
        )
        }, step = "mod_analysis_summary_server/observeEvent_export_report/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Summary: Export Analysis"),
      hint = iphra_txt("Verify that export logic and file paths are correctly configured.")
      )
    })


    # =====================================================
    # --- Observer: Generate Graphic ---
    # =====================================================
    observeEvent(input$generate_graphic, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Validation checks passed (dummy mode)."),
          origin = iphra_txt("Analysis Summary: Generate Graphic")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_summary_server/observeEvent_generate_graphic/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.3)

        # --- Future: trigger figure generation and cache result ---
        # session$userData$analysis_summary$graphic <- generate_summary_figure()

        iphra_message(
          iphra_txt("Core Logic executed: graphic generation simulated successfully."),
          origin = iphra_txt("Analysis Summary: Generate Graphic")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_summary_server/observeEvent_generate_graphic/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Graphic generation observer executed successfully (placeholder)."),
          origin = iphra_txt("Analysis Summary: Generate Graphic")
        )
        }, step = "mod_analysis_summary_server/observeEvent_generate_graphic/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Summary: Generate Graphic"),
      hint = iphra_txt("Check event binding or reactive computation logic if this fails.")
      )
    })


    # =====================================================
    # --- Observer: Export Graphic ---
    # =====================================================
    observeEvent(input$export_graphic, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("User initiated export of analysis graphic."),
          origin = iphra_txt("Analysis Summary: Export Graphic")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_summary_server/observeEvent_export_graphic/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.3)

        # --- Future: save figure to export path ---
        # export_analysis_figure(session$userData$analysis_summary$graphic)

        iphra_message(
          iphra_txt("Core Logic executed: graphic export simulated successfully."),
          origin = iphra_txt("Analysis Summary: Export Graphic")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_summary_server/observeEvent_export_graphic/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Graphic export observer executed successfully (placeholder)."),
          origin = iphra_txt("Analysis Summary: Export Graphic")
        )
        }, step = "mod_analysis_summary_server/observeEvent_export_graphic/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Summary: Export Graphic"),
      hint = iphra_txt("Verify that export logic and file paths are correctly configured.")
      )
    })

    # =====================================================
    # --- Observers for Dropdown Inputs (5) ---
    # =====================================================

    ## Table Disaggregation Dropdown
    observeEvent(input$table_a_selector, {
      iphra_try({
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt(paste("User selected disaggregation:", input$table_a_selector)),
          origin = iphra_txt("Analysis Summary: Table Disaggregation Selector")
        )
        }, step = "mod_analysis_summary_server/observeEvent_table_a_selector/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # session$userData$analysis_summary$table_disagg <- input$table_a_selector
        iphra_message(
          iphra_txt("Core Logic executed: Table disaggregation selection processed."),
          origin = iphra_txt("Analysis Summary: Table Disaggregation Selector")
        )
        }, step = "mod_analysis_summary_server/observeEvent_table_a_selector/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Table disaggregation selector observer executed successfully."),
          origin = iphra_txt("Analysis Summary: Table Disaggregation Selector")
        )
        }, step = "mod_analysis_summary_server/observeEvent_table_a_selector/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Summary: Table Disaggregation Selector"),
      hint = iphra_txt("Ensure dropdown binding is correct.")
      )
    })

    # =====================================================
    # --- Observer: Table Strata Dropdown ---
    # =====================================================
    observeEvent(input$select_strata_a, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt(paste("Validation passed. User selected table strata:", input$select_strata_a)),
          origin = iphra_txt("Analysis Summary: Table Strata Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_summary_server/observeEvent_select_strata_a/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: record table strata selection to session state ---
        # session$userData$analysis_summary$table_strata <- input$select_strata_a

        iphra_message(
          iphra_txt("Core Logic executed: Table strata selection recorded successfully."),
          origin = iphra_txt("Analysis Summary: Table Strata Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_summary_server/observeEvent_select_strata_a/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Table strata selection observer executed successfully."),
          origin = iphra_txt("Analysis Summary: Table Strata Selector")
        )
        }, step = "mod_analysis_summary_server/observeEvent_select_strata_a/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Summary: Table Strata Selector"),
      hint = iphra_txt("Ensure dropdown is correctly initialized and reactive.")
      )
    })


    # =====================================================
    # --- Observer: Visualization Disaggregation Level Dropdown ---
    # =====================================================
    observeEvent(input$disaggregation_level, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt(paste("Validation passed. User selected disaggregation level:", input$disaggregation_level)),
          origin = iphra_txt("Analysis Summary: Visualization Disaggregation Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_summary_server/observeEvent_disaggregation_level/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: record selected disaggregation level to session state ---
        # session$userData$analysis_summary$viz_disagg <- input$disaggregation_level

        iphra_message(
          iphra_txt("Core Logic executed: Visualization disaggregation level recorded successfully."),
          origin = iphra_txt("Analysis Summary: Visualization Disaggregation Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_summary_server/observeEvent_disaggregation_level/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Visualization disaggregation level observer executed successfully."),
          origin = iphra_txt("Analysis Summary: Visualization Disaggregation Selector")
        )
        }, step = "mod_analysis_summary_server/observeEvent_disaggregation_level/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Summary: Visualization Disaggregation Selector"),
      hint = iphra_txt("Ensure dropdown binding is reactive and initialized.")
      )
    })


    # =====================================================
    # --- Observer: Visualization Strata Dropdown ---
    # =====================================================
    observeEvent(input$select_strata_b, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt(paste("Validation passed. User selected visualization strata:", input$select_strata_b)),
          origin = iphra_txt("Analysis Summary: Visualization Strata Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_summary_server/observeEvent_select_strata_b/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: record selected visualization strata to session state ---
        # session$userData$analysis_summary$viz_strata <- input$select_strata_b

        iphra_message(
          iphra_txt("Core Logic executed: Visualization strata recorded successfully."),
          origin = iphra_txt("Analysis Summary: Visualization Strata Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_summary_server/observeEvent_select_strata_b/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Visualization strata observer executed successfully."),
          origin = iphra_txt("Analysis Summary: Visualization Strata Selector")
        )
        }, step = "mod_analysis_summary_server/observeEvent_select_strata_b/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Summary: Visualization Strata Selector"),
      hint = iphra_txt("Ensure dropdown options are populated and reactive.")
      )
    })


    # =====================================================
    # --- Observer: Visualization Type Dropdown ---
    # =====================================================
    observeEvent(input$viz_type, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt(paste("Validation passed. User selected visualization type:", input$viz_type)),
          origin = iphra_txt("Analysis Summary: Visualization Type Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_summary_server/observeEvent_viz_type/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: record selected visualization type to session state ---
        # session$userData$analysis_summary$viz_type <- input$viz_type

        iphra_message(
          iphra_txt("Core Logic executed: Visualization type recorded successfully."),
          origin = iphra_txt("Analysis Summary: Visualization Type Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_summary_server/observeEvent_viz_type/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Visualization type observer executed successfully."),
          origin = iphra_txt("Analysis Summary: Visualization Type Selector")
        )
        }, step = "mod_analysis_summary_server/observeEvent_viz_type/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Summary: Visualization Type Selector"),
      hint = iphra_txt("Ensure dropdown binding is correct and initialized.")
      )
    })
  })
}

## To be copied in the UI
# mod_analysis_summary_ui("analysis_summary_1")

## To be copied in the server
# mod_analysis_summary_server("analysis_summary_1")
