#' analysis_other UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_analysis_other_ui <- function(id) {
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
          actionButton(ns("generate_report"), "Generate Other Analysis", class = "btn-primary"),
          actionButton(ns("export_report"), "Export Other Analysis", class = "btn-warning"),
          checkboxInput(
            ns('analysis_complete_a'),
            label = strong('Other Analysis Complete'),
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
              choices = c("By Sector", "By Region", "By Vulnerability Group"),
              selected = "By Sector"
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

#' analysis_other Server Functions
#'
#' @noRd
mod_analysis_other_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # =====================================================
    # --- Dummy Data for Other Analysis ---
    # =====================================================
    full_data_a <- reactive({
      data.frame(
        ID = 1:75,
        Strata = sample(c("Urban", "Rural", "Camp"), 75, replace = TRUE),
        Sector = sample(c("Protection", "Shelter", "Education", "Livelihoods"), 75, replace = TRUE),
        Indicator1 = runif(75, 0, 100),
        Indicator2 = sample(1:5, 75, replace = TRUE),
        Indicator3 = round(rnorm(75, 50, 10), 1),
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
          iphra_txt("Preparing to update 'Other' table strata selector options."),
          origin = iphra_txt("Analysis Other: Table Strata Selector Update")
        )

        strata_a <- unique(full_data_a()$Strata)
        if (length(strata_a) == 0) return(NULL)
        }, step = "mod_analysis_other_server/observe/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          updateSelectInput(session, "select_strata_a",
                          choices = c("All", strata_a),
                          selected = "All")

        # --- Future: link strata options to session state ---
        # session$userData$analysis_other$strata_a <- strata_a

        iphra_message(
          iphra_txt("Core Logic executed: 'Other' table strata selector updated successfully."),
          origin = iphra_txt("Analysis Other: Table Strata Selector Update")
        )
        }, step = "mod_analysis_other_server/observe/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("'Other' table strata selector observer executed successfully."),
          origin = iphra_txt("Analysis Other: Table Strata Selector Update")
        )
        }, step = "mod_analysis_other_server/observe/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Other: Table Strata Selector Update"),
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
          iphra_txt("Preparing to update 'Other' visualization strata selector options."),
          origin = iphra_txt("Analysis Other: Visualization Strata Selector Update")
        )

        strata_b <- c("National", "Region 1", "Region 2", "Region 3", "District 1", "District 2")
        }, step = "mod_analysis_other_server/observe_2/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          updateSelectInput(session, "select_strata_b",
                          choices = c("All", strata_b),
                          selected = "All")

        # --- Future: link visualization strata options to session state ---
        # session$userData$analysis_other$strata_b <- strata_b

        iphra_message(
          iphra_txt("Core Logic executed: 'Other' visualization strata selector updated successfully."),
          origin = iphra_txt("Analysis Other: Visualization Strata Selector Update")
        )
        }, step = "mod_analysis_other_server/observe_2/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("'Other' visualization strata selector observer executed successfully."),
          origin = iphra_txt("Analysis Other: Visualization Strata Selector Update")
        )
        }, step = "mod_analysis_other_server/observe_2/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Other: Visualization Strata Selector Update"),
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
      df <- data.frame(
        Category = c("Protection", "Shelter", "Education", "Livelihoods"),
        Value = c(20, 35, 25, 40)
      )

      if (viz_type == "Bar Plot") {
        ggplot(df, aes(x = Category, y = Value, fill = Category)) +
          geom_bar(stat = "identity") +
          labs(title = paste("'Other' Sector Bar Plot -", disagg))
      } else if (viz_type == "Line Plot") {
        ggplot(df, aes(x = Category, y = Value, group = 1)) +
          geom_line() + geom_point() +
          labs(title = paste("'Other' Sector Line Plot -", disagg))
      } else {
        ggplot(df, aes(x = Category, y = Value, fill = Value)) +
          geom_tile() +
          labs(title = paste("'Other' Sector Heatmap -", disagg))
      }
    })

    # =====================================================
    # --- Observer: Analysis Complete Checkbox ---
    # =====================================================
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
          origin = iphra_txt("Analysis Other: Analysis Complete Toggle")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_other_server/observeEvent_analysis_complete_a/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        if (isTRUE(input$analysis_complete_a)) {
          # session$userData$analysis_other$complete <- TRUE
          iphra_message(
            iphra_txt("Analysis Other marked as COMPLETE ✅"),
            origin = iphra_txt("Analysis Other: Analysis Complete Toggle")
          )
        } else {
          # session$userData$analysis_other$complete <- FALSE
          iphra_message(
            iphra_txt("Analysis Other marked as INCOMPLETE ❌"),
            origin = iphra_txt("Analysis Other: Analysis Complete Toggle")
          )
        }

        iphra_message(
          iphra_txt("Core Logic executed: Analysis Other completion state recorded successfully."),
          origin = iphra_txt("Analysis Other: Analysis Complete Toggle")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_other_server/observeEvent_analysis_complete_a/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Analysis Other completion toggle observer executed successfully."),
          origin = iphra_txt("Analysis Other: Analysis Complete Toggle")
        )
        }, step = "mod_analysis_other_server/observeEvent_analysis_complete_a/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Other: Analysis Complete Toggle"),
      hint = iphra_txt("Check event binding or session state if this toggle fails.")
      )
    })


    # =====================================================
    # --- Observer: Generate Other Analysis ---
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
          origin = iphra_txt("Analysis Other: Generate Analysis")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_other_server/observeEvent_generate_report/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.3)

        # --- Future: trigger computation and caching for 'Other' analysis ---
        # session$userData$analysis_other$report <- compute_other_report()

        iphra_message(
          iphra_txt("Core Logic executed: 'Other' analysis generation simulated successfully."),
          origin = iphra_txt("Analysis Other: Generate Analysis")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_other_server/observeEvent_generate_report/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("'Other' analysis generation observer executed successfully (placeholder)."),
          origin = iphra_txt("Analysis Other: Generate Analysis")
        )
        }, step = "mod_analysis_other_server/observeEvent_generate_report/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Other: Generate Analysis"),
      hint = iphra_txt("Check event binding or reactive computation logic if this fails.")
      )
    })


    # =====================================================
    # --- Observer: Export Other Analysis ---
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
          iphra_txt("User initiated export of 'Other' analysis results."),
          origin = iphra_txt("Analysis Other: Export Analysis")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_other_server/observeEvent_export_report/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.3)

        # --- Future: export analysis data to file ---
        # export_other_analysis(session$userData$analysis_other$report)

        iphra_message(
          iphra_txt("Core Logic executed: 'Other' analysis export simulated successfully."),
          origin = iphra_txt("Analysis Other: Export Analysis")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_other_server/observeEvent_export_report/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("'Other' analysis export observer executed successfully (placeholder)."),
          origin = iphra_txt("Analysis Other: Export Analysis")
        )
        }, step = "mod_analysis_other_server/observeEvent_export_report/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Other: Export Analysis"),
      hint = iphra_txt("Verify that export logic and file paths are correctly configured.")
      )
    })


    # =====================================================
    # --- Observer: Generate Other Graphic ---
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
          origin = iphra_txt("Analysis Other: Generate Graphic")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_other_server/observeEvent_generate_graphic/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.3)

        # --- Future: trigger figure generation and cache result ---
        # session$userData$analysis_other$graphic <- generate_other_figure()

        iphra_message(
          iphra_txt("Core Logic executed: 'Other' graphic generation simulated successfully."),
          origin = iphra_txt("Analysis Other: Generate Graphic")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_other_server/observeEvent_generate_graphic/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("'Other' graphic generation observer executed successfully (placeholder)."),
          origin = iphra_txt("Analysis Other: Generate Graphic")
        )
        }, step = "mod_analysis_other_server/observeEvent_generate_graphic/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Other: Generate Graphic"),
      hint = iphra_txt("Check event binding or reactive computation logic if this fails.")
      )
    })


    # =====================================================
    # --- Observer: Export Other Graphic ---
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
          iphra_txt("User initiated export of 'Other' analysis graphic."),
          origin = iphra_txt("Analysis Other: Export Graphic")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_other_server/observeEvent_export_graphic/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.3)

        # --- Future: save figure to export path ---
        # export_other_graphic(session$userData$analysis_other$graphic)

        iphra_message(
          iphra_txt("Core Logic executed: 'Other' graphic export simulated successfully."),
          origin = iphra_txt("Analysis Other: Export Graphic")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_other_server/observeEvent_export_graphic/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("'Other' graphic export observer executed successfully (placeholder)."),
          origin = iphra_txt("Analysis Other: Export Graphic")
        )
        }, step = "mod_analysis_other_server/observeEvent_export_graphic/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Other: Export Graphic"),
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
          iphra_txt(paste("Validation passed. User selected 'Other' table disaggregation:", input$table_a_selector)),
          origin = iphra_txt("Analysis Other: Table Disaggregation Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_other_server/observeEvent_table_a_selector/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: record selected table disaggregation to session state ---
        # session$userData$analysis_other$table_disagg <- input$table_a_selector

        iphra_message(
          iphra_txt("Core Logic executed: 'Other' table disaggregation recorded successfully."),
          origin = iphra_txt("Analysis Other: Table Disaggregation Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_other_server/observeEvent_table_a_selector/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("'Other' table disaggregation selector observer executed successfully."),
          origin = iphra_txt("Analysis Other: Table Disaggregation Selector")
        )
        }, step = "mod_analysis_other_server/observeEvent_table_a_selector/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Other: Table Disaggregation Selector"),
      hint = iphra_txt("Ensure dropdown binding is correct and initialized.")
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
          iphra_txt(paste("Validation passed. User selected 'Other' table strata:", input$select_strata_a)),
          origin = iphra_txt("Analysis Other: Table Strata Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_other_server/observeEvent_select_strata_a/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: record table strata selection to session state ---
        # session$userData$analysis_other$table_strata <- input$select_strata_a

        iphra_message(
          iphra_txt("Core Logic executed: 'Other' table strata recorded successfully."),
          origin = iphra_txt("Analysis Other: Table Strata Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_other_server/observeEvent_select_strata_a/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("'Other' table strata observer executed successfully."),
          origin = iphra_txt("Analysis Other: Table Strata Selector")
        )
        }, step = "mod_analysis_other_server/observeEvent_select_strata_a/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Other: Table Strata Selector"),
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
          iphra_txt(paste("Validation passed. User selected 'Other' visualization disaggregation level:", input$disaggregation_level)),
          origin = iphra_txt("Analysis Other: Visualization Disaggregation Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_other_server/observeEvent_disaggregation_level/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: record selected disaggregation level to session state ---
        # session$userData$analysis_other$viz_disagg <- input$disaggregation_level

        iphra_message(
          iphra_txt("Core Logic executed: 'Other' visualization disaggregation level recorded successfully."),
          origin = iphra_txt("Analysis Other: Visualization Disaggregation Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_other_server/observeEvent_disaggregation_level/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("'Other' visualization disaggregation selector observer executed successfully."),
          origin = iphra_txt("Analysis Other: Visualization Disaggregation Selector")
        )
        }, step = "mod_analysis_other_server/observeEvent_disaggregation_level/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Other: Visualization Disaggregation Selector"),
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
          iphra_txt(paste("Validation passed. User selected 'Other' visualization strata:", input$select_strata_b)),
          origin = iphra_txt("Analysis Other: Visualization Strata Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_other_server/observeEvent_select_strata_b/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: record visualization strata to session state ---
        # session$userData$analysis_other$viz_strata <- input$select_strata_b

        iphra_message(
          iphra_txt("Core Logic executed: 'Other' visualization strata recorded successfully."),
          origin = iphra_txt("Analysis Other: Visualization Strata Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_other_server/observeEvent_select_strata_b/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("'Other' visualization strata observer executed successfully."),
          origin = iphra_txt("Analysis Other: Visualization Strata Selector")
        )
        }, step = "mod_analysis_other_server/observeEvent_select_strata_b/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Other: Visualization Strata Selector"),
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
          iphra_txt(paste("Validation passed. User selected 'Other' visualization type:", input$viz_type)),
          origin = iphra_txt("Analysis Other: Visualization Type Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_other_server/observeEvent_viz_type/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: record visualization type to session state ---
        # session$userData$analysis_other$viz_type <- input$viz_type

        iphra_message(
          iphra_txt("Core Logic executed: 'Other' visualization type recorded successfully."),
          origin = iphra_txt("Analysis Other: Visualization Type Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_other_server/observeEvent_viz_type/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("'Other' visualization type observer executed successfully."),
          origin = iphra_txt("Analysis Other: Visualization Type Selector")
        )
        }, step = "mod_analysis_other_server/observeEvent_viz_type/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Other: Visualization Type Selector"),
      hint = iphra_txt("Ensure dropdown binding is correct and initialized.")
      )
    })
  })
}



## To be copied in the UI
# mod_analysis_other_ui("analysis_other_1")

## To be copied in the server
# mod_analysis_other_server("analysis_other_1")
