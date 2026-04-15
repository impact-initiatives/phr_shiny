#' analysis_fsl UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_analysis_fsl_ui <- function(id) {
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
          actionButton(ns("generate_report"), "Generate FSL Analysis", class = "btn-primary"),
          actionButton(ns("export_report"), "Export FSL Analysis", class = "btn-warning"),
          checkboxInput(
            ns('analysis_complete_a'),
            label = strong('FSL Analysis Complete'),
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
              label = "Choose Disaggregation:",
              choices = c("Food Consumption Score", "Household Income Source", "Livelihood Type"),
              selected = "Food Consumption Score"
            )
          ),
          div(
            style = "flex: 1;",
            selectInput(ns("select_strata_a"), "Select Strata:", choices = NULL)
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
          actionButton(ns("generate_graphic"), "Generate Graphic", class = "btn-primary"),
          actionButton(ns("export_graphic"), "Export Graphic", class = "btn-warning")
        ),

        br(),

        # --- Visualization Inputs ---
        fluidRow(
          column(
            width = 4,
            selectInput(
              ns("disaggregation_level"),
              label = "Select Disaggregation Level:",
              choices = c("National", "Regional", "District")
            )
          ),
          column(
            width = 4,
            selectInput(
              ns("select_strata_b"),
              label = "Select Strata:",
              choices = NULL
            )
          ),
          column(
            width = 4,
            selectInput(
              ns("viz_type"),
              label = "Visualization Type:",
              choices = c("Bar Plot", "Line Plot", "Heatmap")
            )
          )
        ),

        plotOutput(ns("quality_plot"), height = "400px")
      )
    )
  )
}

#' analysis_fsl Server Functions
#'
#' @noRd
mod_analysis_fsl_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # =====================================================
    # --- Dummy Data for Testing ---
    # =====================================================
    full_data_a <- reactive({
      data.frame(
        ID = 1:50,
        Strata = sample(c("Urban", "Rural", "Camp"), 50, replace = TRUE),
        FCS = round(runif(50, 0, 100), 1),
        IncomeSource = sample(c("Agriculture", "Casual Labor", "Remittances", "Trade"), 50, replace = TRUE),
        LivelihoodType = sample(c("Pastoralist", "Farmer", "Vendor", "Unemployed"), 50, replace = TRUE),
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
            iphra_txt("Preparing to update FSL table strata selector options."),
            origin = iphra_txt("Analysis FSL: Table Strata Selector Update")
          )

          strata_a <- unique(full_data_a()$Strata)
          if (length(strata_a) == 0) return(NULL)
          strata_a
        }, step = "Validation")
        if (iphra_failed(result)) return(result)
        strata_a <- result

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          updateSelectInput(session, "select_strata_a",
                            choices = c("All", strata_a),
                            selected = "All")

          # --- Future: link strata options to session state ---
          # session$userData$analysis_fsl$strata_a <- strata_a

          iphra_message(
            iphra_txt("Core Logic executed: FSL table strata selector updated successfully."),
            origin = iphra_txt("Analysis FSL: Table Strata Selector Update")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("FSL table strata selector observer executed successfully."),
            origin = iphra_txt("Analysis FSL: Table Strata Selector Update")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis FSL: Table Strata Selector Update"),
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
            iphra_txt("Preparing to update FSL visualization strata selector options."),
            origin = iphra_txt("Analysis FSL: Visualization Strata Selector Update")
          )

          # Dummy values for strata (for visualization selector)
          strata_b <- c("National", "Region 1", "Region 2", "Region 3")
          strata_b
        }, step = "Validation")
        if (iphra_failed(result)) return(result)
        strata_b <- result

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          updateSelectInput(session, "select_strata_b",
                            choices = c("All", strata_b),
                            selected = "All")

          # --- Future: link visualization strata options to session state ---
          # session$userData$analysis_fsl$strata_b <- strata_b

          iphra_message(
            iphra_txt("Core Logic executed: FSL visualization strata selector updated successfully."),
            origin = iphra_txt("Analysis FSL: Visualization Strata Selector Update")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("FSL visualization strata selector observer executed successfully."),
            origin = iphra_txt("Analysis FSL: Visualization Strata Selector Update")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis FSL: Visualization Strata Selector Update"),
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
        pagination = FALSE,
        resizable = TRUE,
        style = list(height = "450px", overflowY = "auto", width = "100%", fontSize = "11px")
      )
    })

    # =====================================================
    # --- Render Plot ---
    # =====================================================
    output$quality_plot <- renderPlot({
      disagg <- input$disaggregation_level
      viz_type <- input$viz_type
      df <- data.frame(Category = c("Acceptable", "Borderline", "Poor"),
                       Value = c(60, 25, 15))

      if (viz_type == "Bar Plot") {
        ggplot(df, aes(x = Category, y = Value, fill = Category)) +
          geom_bar(stat = "identity") +
          labs(title = paste("Food Consumption by Category -", disagg))
      } else if (viz_type == "Line Plot") {
        ggplot(df, aes(x = Category, y = Value, group = 1)) +
          geom_line() + geom_point() +
          labs(title = paste("Trend by FCS Category -", disagg))
      } else {
        ggplot(df, aes(x = Category, y = Value, fill = Category)) +
          geom_tile(aes(fill = Value)) +
          labs(title = paste("FCS Heatmap -", disagg))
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
            origin = iphra_txt("Analysis FSL: Analysis Complete Toggle")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          if (isTRUE(input$analysis_complete_a)) {
            # session$userData$analysis_fsl$complete <- TRUE
            iphra_message(
              iphra_txt("FSL analysis marked as COMPLETE ✅"),
              origin = iphra_txt("Analysis FSL: Analysis Complete Toggle")
            )
          } else {
            # session$userData$analysis_fsl$complete <- FALSE
            iphra_message(
              iphra_txt("FSL analysis marked as INCOMPLETE ❌"),
              origin = iphra_txt("Analysis FSL: Analysis Complete Toggle")
            )
          }

          iphra_message(
            iphra_txt("Core Logic executed: completion state recorded successfully."),
            origin = iphra_txt("Analysis FSL: Analysis Complete Toggle")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Completion toggle observer executed successfully."),
            origin = iphra_txt("Analysis FSL: Analysis Complete Toggle")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis FSL: Analysis Complete Toggle"),
      hint = iphra_txt("Check event binding or session state if this toggle fails.")
      )
    })


    # =====================================================
    # --- Observer: Generate FSL Analysis ---
    # =====================================================
    observeEvent(input$generate_report, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Validation checks passed (dummy mode)."),
            origin = iphra_txt("Analysis FSL: Generate Analysis")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          Sys.sleep(0.3)
          # --- Future: trigger FSL summary computation and caching ---
          # session$userData$analysis_fsl$report <- compute_fsl_analysis()

          iphra_message(
            iphra_txt("Core Logic executed: FSL analysis generation simulated successfully."),
            origin = iphra_txt("Analysis FSL: Generate Analysis")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("FSL analysis generation observer executed successfully (placeholder)."),
            origin = iphra_txt("Analysis FSL: Generate Analysis")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis FSL: Generate Analysis"),
      hint = iphra_txt("Check event binding or reactive computation logic if this fails.")
      )
    })


    # =====================================================
    # --- Observer: Export FSL Analysis ---
    # =====================================================
    observeEvent(input$export_report, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("User initiated export of FSL analysis results."),
            origin = iphra_txt("Analysis FSL: Export Analysis")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          Sys.sleep(0.3)
          # --- Future: export FSL analysis data to file ---
          # export_fsl_results(session$userData$analysis_fsl$report)

          iphra_message(
            iphra_txt("Core Logic executed: FSL analysis export simulated successfully."),
            origin = iphra_txt("Analysis FSL: Export Analysis")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("FSL analysis export observer executed successfully (placeholder)."),
            origin = iphra_txt("Analysis FSL: Export Analysis")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis FSL: Export Analysis"),
      hint = iphra_txt("Verify that export logic and file paths are correctly configured.")
      )
    })


    # =====================================================
    # --- Observer: Generate FSL Graphic ---
    # =====================================================
    observeEvent(input$generate_graphic, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Validation checks passed (dummy mode)."),
            origin = iphra_txt("Analysis FSL: Generate Graphic")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          Sys.sleep(0.3)
          # --- Future: trigger FSL graphic generation and cache result ---
          # session$userData$analysis_fsl$graphic <- generate_fsl_graphic()

          iphra_message(
            iphra_txt("Core Logic executed: FSL graphic generation simulated successfully."),
            origin = iphra_txt("Analysis FSL: Generate Graphic")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("FSL graphic generation observer executed successfully (placeholder)."),
            origin = iphra_txt("Analysis FSL: Generate Graphic")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis FSL: Generate Graphic"),
      hint = iphra_txt("Check event binding or reactive computation logic if this fails.")
      )
    })


    # =====================================================
    # --- Observer: Export FSL Graphic ---
    # =====================================================
    observeEvent(input$export_graphic, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("User initiated export of FSL analysis graphic."),
            origin = iphra_txt("Analysis FSL: Export Graphic")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          Sys.sleep(0.3)
          # --- Future: save figure to export path ---
          # export_fsl_figure(session$userData$analysis_fsl$graphic)

          iphra_message(
            iphra_txt("Core Logic executed: FSL graphic export simulated successfully."),
            origin = iphra_txt("Analysis FSL: Export Graphic")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("FSL graphic export observer executed successfully (placeholder)."),
            origin = iphra_txt("Analysis FSL: Export Graphic")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis FSL: Export Graphic"),
      hint = iphra_txt("Verify that export logic and file paths are correctly configured.")
      )
    })

    # =====================================================
    # --- Observer: Table Disaggregation Dropdown ---
    # =====================================================
    observeEvent(input$table_a_selector, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt(paste("Validation passed. User selected disaggregation:", input$table_a_selector)),
            origin = iphra_txt("Analysis FSL: Table Disaggregation Selector")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future: record selected table disaggregation in session state ---
          # session$userData$analysis_fsl$table_disagg <- input$table_a_selector

          iphra_message(
            iphra_txt("Core Logic executed: table disaggregation selection recorded successfully."),
            origin = iphra_txt("Analysis FSL: Table Disaggregation Selector")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Table disaggregation selector observer executed successfully."),
            origin = iphra_txt("Analysis FSL: Table Disaggregation Selector")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis FSL: Table Disaggregation Selector"),
      hint = iphra_txt("Ensure dropdown is correctly initialized and reactive.")
      )
    })


    # =====================================================
    # --- Observer: Table Strata Dropdown ---
    # =====================================================
    observeEvent(input$select_strata_a, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt(paste("Validation passed. User selected table strata:", input$select_strata_a)),
            origin = iphra_txt("Analysis FSL: Table Strata Selector")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future: record table strata selection in session state ---
          # session$userData$analysis_fsl$table_strata <- input$select_strata_a

          iphra_message(
            iphra_txt("Core Logic executed: table strata selection recorded successfully."),
            origin = iphra_txt("Analysis FSL: Table Strata Selector")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Table strata selector observer executed successfully."),
            origin = iphra_txt("Analysis FSL: Table Strata Selector")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis FSL: Table Strata Selector"),
      hint = iphra_txt("Ensure dropdown is correctly initialized and reactive.")
      )
    })


    # =====================================================
    # --- Observer: Visualization Disaggregation Level Dropdown ---
    # =====================================================
    observeEvent(input$disaggregation_level, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt(paste("Validation passed. User selected visualization disaggregation level:", input$disaggregation_level)),
            origin = iphra_txt("Analysis FSL: Visualization Disaggregation Selector")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future: record selected visualization disaggregation in session state ---
          # session$userData$analysis_fsl$viz_disagg <- input$disaggregation_level

          iphra_message(
            iphra_txt("Core Logic executed: visualization disaggregation level recorded successfully."),
            origin = iphra_txt("Analysis FSL: Visualization Disaggregation Selector")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Visualization disaggregation selector observer executed successfully."),
            origin = iphra_txt("Analysis FSL: Visualization Disaggregation Selector")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis FSL: Visualization Disaggregation Selector"),
      hint = iphra_txt("Ensure dropdown binding is reactive and initialized.")
      )
    })


    # =====================================================
    # --- Observer: Visualization Strata Dropdown ---
    # =====================================================
    observeEvent(input$select_strata_b, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt(paste("Validation passed. User selected visualization strata:", input$select_strata_b)),
            origin = iphra_txt("Analysis FSL: Visualization Strata Selector")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future: record visualization strata in session state ---
          # session$userData$analysis_fsl$viz_strata <- input$select_strata_b

          iphra_message(
            iphra_txt("Core Logic executed: visualization strata recorded successfully."),
            origin = iphra_txt("Analysis FSL: Visualization Strata Selector")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Visualization strata selector observer executed successfully."),
            origin = iphra_txt("Analysis FSL: Visualization Strata Selector")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis FSL: Visualization Strata Selector"),
      hint = iphra_txt("Ensure dropdown options are populated and reactive.")
      )
    })


    # =====================================================
    # --- Observer: Visualization Type Dropdown ---
    # =====================================================
    observeEvent(input$viz_type, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt(paste("Validation passed. User selected visualization type:", input$viz_type)),
            origin = iphra_txt("Analysis FSL: Visualization Type Selector")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future: record visualization type in session state ---
          # session$userData$analysis_fsl$viz_type <- input$viz_type

          iphra_message(
            iphra_txt("Core Logic executed: visualization type recorded successfully."),
            origin = iphra_txt("Analysis FSL: Visualization Type Selector")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Visualization type selector observer executed successfully."),
            origin = iphra_txt("Analysis FSL: Visualization Type Selector")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis FSL: Visualization Type Selector"),
      hint = iphra_txt("Ensure dropdown binding is correct and initialized.")
      )
    })

  })
}

## To be copied in the UI
# mod_analysis_fsl_ui("analysis_fsl_1")

## To be copied in the server
# mod_analysis_fsl_server("analysis_fsl_1")
