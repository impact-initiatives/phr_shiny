#' analysis_health UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_analysis_health_ui <- function(id) {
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
          actionButton(ns("generate_report"), "Generate Health Analysis", class = "btn-primary"),
          actionButton(ns("export_report"), "Export Health Analysis", class = "btn-warning"),
          checkboxInput(
            ns('analysis_complete_a'),
            label = strong('Health Analysis Complete'),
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
              choices = c("Consultation Type", "Health Facility Type", "Disease Category"),
              selected = "Consultation Type"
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

#' analysis_health Server Functions
#'
#' @noRd
mod_analysis_health_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # =====================================================
    # --- Dummy Data for Testing ---
    # =====================================================
    full_data_a <- reactive({
      data.frame(
        ID = 1:50,
        Strata = sample(c("Urban", "Rural", "Camp"), 50, replace = TRUE),
        FacilityType = sample(c("Hospital", "Clinic", "Health Post"), 50, replace = TRUE),
        ConsultationType = sample(c("Outpatient", "Inpatient", "Emergency"), 50, replace = TRUE),
        DiseaseCategory = sample(c("Communicable", "Non-Communicable", "Maternal/Child"), 50, replace = TRUE),
        Patients = sample(20:500, 50, replace = TRUE),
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
          iphra_txt("Preparing to update Health table strata selector options."),
          origin = iphra_txt("Analysis Health: Table Strata Selector Update")
        )

        strata_a <- unique(full_data_a()$Strata)
        if (length(strata_a) == 0) return(NULL)
        }, step = "mod_analysis_health_server/observe/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          updateSelectInput(session, "select_strata_a",
                          choices = c("All", strata_a),
                          selected = "All")

        # --- Future: link strata options to session state ---
        # session$userData$analysis_health$strata_a <- strata_a

        iphra_message(
          iphra_txt("Core Logic executed: Health table strata selector updated successfully."),
          origin = iphra_txt("Analysis Health: Table Strata Selector Update")
        )
        }, step = "mod_analysis_health_server/observe/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Health table strata selector observer executed successfully."),
          origin = iphra_txt("Analysis Health: Table Strata Selector Update")
        )
        }, step = "mod_analysis_health_server/observe/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Health: Table Strata Selector Update"),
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
          iphra_txt("Preparing to update Health visualization strata selector options."),
          origin = iphra_txt("Analysis Health: Visualization Strata Selector Update")
        )

        # Dummy values for strata (for visualization selector)
        strata_b <- c("National", "Region 1", "Region 2", "Region 3")
        }, step = "mod_analysis_health_server/observe_2/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          updateSelectInput(session, "select_strata_b",
                          choices = c("All", strata_b),
                          selected = "All")

        # --- Future: link visualization strata options to session state ---
        # session$userData$analysis_health$strata_b <- strata_b

        iphra_message(
          iphra_txt("Core Logic executed: Health visualization strata selector updated successfully."),
          origin = iphra_txt("Analysis Health: Visualization Strata Selector Update")
        )
        }, step = "mod_analysis_health_server/observe_2/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Health visualization strata selector observer executed successfully."),
          origin = iphra_txt("Analysis Health: Visualization Strata Selector Update")
        )
        }, step = "mod_analysis_health_server/observe_2/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Health: Visualization Strata Selector Update"),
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
      df <- data.frame(Category = c("Communicable", "Non-Communicable", "Maternal/Child"),
                       Value = c(60, 30, 10))

      if (viz_type == "Bar Plot") {
        ggplot(df, aes(x = Category, y = Value, fill = Category)) +
          geom_bar(stat = "identity") +
          labs(title = paste("Disease Category Distribution -", disagg))
      } else if (viz_type == "Line Plot") {
        ggplot(df, aes(x = Category, y = Value, group = 1)) +
          geom_line() + geom_point() +
          labs(title = paste("Disease Category Trend -", disagg))
      } else {
        ggplot(df, aes(x = Category, y = Value, fill = Value)) +
          geom_tile() +
          labs(title = paste("Health Category Heatmap -", disagg))
      }
    })

    observeEvent(input$analysis_complete_a, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Validation checks passed (dummy mode)."),
          origin = iphra_txt("Analysis Health: Analysis Complete Toggle")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_health_server/observeEvent_analysis_complete_a/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        if (isTRUE(input$analysis_complete_a)) {
          # session$userData$analysis_health$complete <- TRUE
          iphra_message(
            iphra_txt("Health analysis marked as COMPLETE ✅"),
            origin = iphra_txt("Analysis Health: Analysis Complete Toggle")
          )
        } else {
          # session$userData$analysis_health$complete <- FALSE
          iphra_message(
            iphra_txt("Health analysis marked as INCOMPLETE ❌"),
            origin = iphra_txt("Analysis Health: Analysis Complete Toggle")
          )
        }

        iphra_message(
          iphra_txt("Core Logic executed: Health analysis completion state recorded successfully."),
          origin = iphra_txt("Analysis Health: Analysis Complete Toggle")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_health_server/observeEvent_analysis_complete_a/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Health analysis completion toggle observer executed successfully."),
          origin = iphra_txt("Analysis Health: Analysis Complete Toggle")
        )
        }, step = "mod_analysis_health_server/observeEvent_analysis_complete_a/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Health: Analysis Complete Toggle"),
      hint = iphra_txt("Check event binding or session state if this toggle fails.")
      )
    })


    # =====================================================
    # --- Observer: Generate Health Analysis ---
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
          origin = iphra_txt("Analysis Health: Generate Analysis")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_health_server/observeEvent_generate_report/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.3)

        # --- Future: trigger computation and caching ---
        # session$userData$analysis_health$report <- generate_health_report_data()

        iphra_message(
          iphra_txt("Core Logic executed: Health analysis generation simulated successfully."),
          origin = iphra_txt("Analysis Health: Generate Analysis")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_health_server/observeEvent_generate_report/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Health analysis generation observer executed successfully (placeholder)."),
          origin = iphra_txt("Analysis Health: Generate Analysis")
        )
        }, step = "mod_analysis_health_server/observeEvent_generate_report/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Health: Generate Analysis"),
      hint = iphra_txt("Check event binding or reactive computation logic if this fails.")
      )
    })


    # =====================================================
    # --- Observer: Export Health Analysis ---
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
          iphra_txt("User initiated export of Health analysis results."),
          origin = iphra_txt("Analysis Health: Export Analysis")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_health_server/observeEvent_export_report/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.3)

        # --- Future: export health analysis data to file ---
        # export_health_analysis(session$userData$analysis_health$report)

        iphra_message(
          iphra_txt("Core Logic executed: Health analysis export simulated successfully."),
          origin = iphra_txt("Analysis Health: Export Analysis")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_health_server/observeEvent_export_report/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Health analysis export observer executed successfully (placeholder)."),
          origin = iphra_txt("Analysis Health: Export Analysis")
        )
        }, step = "mod_analysis_health_server/observeEvent_export_report/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Health: Export Analysis"),
      hint = iphra_txt("Verify export logic and file paths are correctly configured.")
      )
    })


    # =====================================================
    # --- Observer: Generate Health Graphic ---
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
          origin = iphra_txt("Analysis Health: Generate Graphic")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_health_server/observeEvent_generate_graphic/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.3)

        # --- Future: trigger figure generation ---
        # session$userData$analysis_health$graphic <- generate_health_graphic()

        iphra_message(
          iphra_txt("Core Logic executed: Health graphic generation simulated successfully."),
          origin = iphra_txt("Analysis Health: Generate Graphic")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_health_server/observeEvent_generate_graphic/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Health graphic generation observer executed successfully (placeholder)."),
          origin = iphra_txt("Analysis Health: Generate Graphic")
        )
        }, step = "mod_analysis_health_server/observeEvent_generate_graphic/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Health: Generate Graphic"),
      hint = iphra_txt("Check event binding or reactive computation logic if this fails.")
      )
    })


    # =====================================================
    # --- Observer: Export Health Graphic ---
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
          iphra_txt("User initiated export of Health analysis graphic."),
          origin = iphra_txt("Analysis Health: Export Graphic")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_health_server/observeEvent_export_graphic/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.3)

        # --- Future: save figure to export path ---
        # export_health_graphic(session$userData$analysis_health$graphic)

        iphra_message(
          iphra_txt("Core Logic executed: Health graphic export simulated successfully."),
          origin = iphra_txt("Analysis Health: Export Graphic")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_health_server/observeEvent_export_graphic/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Health graphic export observer executed successfully (placeholder)."),
          origin = iphra_txt("Analysis Health: Export Graphic")
        )
        }, step = "mod_analysis_health_server/observeEvent_export_graphic/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Health: Export Graphic"),
      hint = iphra_txt("Verify that export logic and file paths are correctly configured.")
      )
    })

    # =====================================================
    # --- Observer: Table Disaggregation Dropdown ---
    # =====================================================
    observeEvent(input$table_a_selector, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt(paste("Validation passed. User selected disaggregation:", input$table_a_selector)),
          origin = iphra_txt("Analysis Health: Table Disaggregation Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_health_server/observeEvent_table_a_selector/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: record selected disaggregation to session state ---
        # session$userData$analysis_health$table_disagg <- input$table_a_selector

        iphra_message(
          iphra_txt("Core Logic executed: table disaggregation selection recorded successfully."),
          origin = iphra_txt("Analysis Health: Table Disaggregation Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_health_server/observeEvent_table_a_selector/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Table disaggregation selector observer executed successfully."),
          origin = iphra_txt("Analysis Health: Table Disaggregation Selector")
        )
        }, step = "mod_analysis_health_server/observeEvent_table_a_selector/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Health: Table Disaggregation Selector"),
      hint = iphra_txt("Ensure dropdown is correctly initialized and reactive.")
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
          origin = iphra_txt("Analysis Health: Table Strata Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_health_server/observeEvent_select_strata_a/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: record selected table strata to session state ---
        # session$userData$analysis_health$table_strata <- input$select_strata_a

        iphra_message(
          iphra_txt("Core Logic executed: table strata selection recorded successfully."),
          origin = iphra_txt("Analysis Health: Table Strata Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_health_server/observeEvent_select_strata_a/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Table strata selection observer executed successfully."),
          origin = iphra_txt("Analysis Health: Table Strata Selector")
        )
        }, step = "mod_analysis_health_server/observeEvent_select_strata_a/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Health: Table Strata Selector"),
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
          iphra_txt(paste("Validation passed. User selected visualization disaggregation level:", input$disaggregation_level)),
          origin = iphra_txt("Analysis Health: Visualization Disaggregation Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_health_server/observeEvent_disaggregation_level/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: record disaggregation level to session state ---
        # session$userData$analysis_health$viz_disagg <- input$disaggregation_level

        iphra_message(
          iphra_txt("Core Logic executed: visualization disaggregation level recorded successfully."),
          origin = iphra_txt("Analysis Health: Visualization Disaggregation Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_health_server/observeEvent_disaggregation_level/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Visualization disaggregation selector observer executed successfully."),
          origin = iphra_txt("Analysis Health: Visualization Disaggregation Selector")
        )
        }, step = "mod_analysis_health_server/observeEvent_disaggregation_level/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Health: Visualization Disaggregation Selector"),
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
          origin = iphra_txt("Analysis Health: Visualization Strata Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_health_server/observeEvent_select_strata_b/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: record visualization strata to session state ---
        # session$userData$analysis_health$viz_strata <- input$select_strata_b

        iphra_message(
          iphra_txt("Core Logic executed: visualization strata recorded successfully."),
          origin = iphra_txt("Analysis Health: Visualization Strata Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_health_server/observeEvent_select_strata_b/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Visualization strata selector observer executed successfully."),
          origin = iphra_txt("Analysis Health: Visualization Strata Selector")
        )
        }, step = "mod_analysis_health_server/observeEvent_select_strata_b/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Health: Visualization Strata Selector"),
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
          origin = iphra_txt("Analysis Health: Visualization Type Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_health_server/observeEvent_viz_type/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: record visualization type to session state ---
        # session$userData$analysis_health$viz_type <- input$viz_type

        iphra_message(
          iphra_txt("Core Logic executed: visualization type recorded successfully."),
          origin = iphra_txt("Analysis Health: Visualization Type Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_health_server/observeEvent_viz_type/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Visualization type selector observer executed successfully."),
          origin = iphra_txt("Analysis Health: Visualization Type Selector")
        )
        }, step = "mod_analysis_health_server/observeEvent_viz_type/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Health: Visualization Type Selector"),
      hint = iphra_txt("Ensure dropdown binding is correct and initialized.")
      )
    })

  })
}

## To be copied in the UI
# mod_analysis_health_ui("analysis_health_1")

## To be copied in the server
# mod_analysis_health_server("analysis_health_1")
