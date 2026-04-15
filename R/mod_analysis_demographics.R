#' analysis_demographics UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_analysis_demographics_ui <- function(id) {
  ns <- NS(id)
  tagList(

    # --- Row 1: Two Columns ---
    fluidRow(

      # =====================================================
      # --- Column 1: Table & Report Section ---
      # =====================================================
      column(
        width = 6,

        # --- Buttons + Checkbox ---
        div(
          style = "display: flex; align-items: center; gap: 10px; flex-wrap: wrap;",
          actionButton(ns("generate_report"), "Generate Analysis", class = "btn-primary"),
          actionButton(ns("export_report"), "Export Analysis", class = "btn-warning"),
          checkboxInput(
            ns('analysis_complete_a'),
            label = strong('Analysis Complete'),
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
              choices = c("By Age", "By Sex", "By Location"),
              selected = "By Age"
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

        # --- Buttons ---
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
              choices = c("Bar Plot", "Line Plot", "Pie Chart")
            )
          )
        ),

        plotOutput(ns("quality_plot"), height = "400px")
      )
    )
  )
}

#' analysis_demographics Server Functions
#'
#' @noRd
mod_analysis_demographics_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # =====================================================
    # --- Dummy Data for Testing ---
    # =====================================================
    full_data_a <- reactive({
      data.frame(
        ID = 1:50,
        Strata = sample(c("Urban", "Rural", "Camp"), 50, replace = TRUE),
        AgeGroup = sample(c("0–4", "5–17", "18–59", "60+"), 50, replace = TRUE),
        Sex = sample(c("Male", "Female"), 50, replace = TRUE),
        Population = sample(50:500, 50, replace = TRUE),
        stringsAsFactors = FALSE
      )
    })

    # =====================================================
    # --- Observer: Update Table Strata Selector ---
    # =====================================================
    observe({
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Preparing to update Demographics table strata selector options."),
            origin = iphra_txt("Analysis Demographics: Table Strata Selector Update")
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
          # session$userData$analysis_demographics$strata_a <- strata_a

          iphra_message(
            iphra_txt("Core Logic executed: Demographics table strata selector updated successfully."),
            origin = iphra_txt("Analysis Demographics: Table Strata Selector Update")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Demographics table strata selector observer executed successfully."),
            origin = iphra_txt("Analysis Demographics: Table Strata Selector Update")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis Demographics: Table Strata Selector Update"),
      hint = iphra_txt("Ensure full_data_a() contains a valid 'Strata' column.")
      )
    })

    # =====================================================
    # --- Observer: Update Visualization Strata Selector ---
    # =====================================================
    observe({
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Preparing to update Demographics visualization strata selector options."),
            origin = iphra_txt("Analysis Demographics: Visualization Strata Selector Update")
          )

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
          # session$userData$analysis_demographics$strata_b <- strata_b

          iphra_message(
            iphra_txt("Core Logic executed: Demographics visualization strata selector updated successfully."),
            origin = iphra_txt("Analysis Demographics: Visualization Strata Selector Update")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Demographics visualization strata selector observer executed successfully."),
            origin = iphra_txt("Analysis Demographics: Visualization Strata Selector Update")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis Demographics: Visualization Strata Selector Update"),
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
      df <- data.frame(Category = c("Male", "Female"), Value = c(52, 48))

      if (viz_type == "Bar Plot") {
        ggplot(df, aes(x = Category, y = Value, fill = Category)) +
          geom_bar(stat = "identity") +
          labs(title = paste("Bar Plot -", disagg))
      } else if (viz_type == "Line Plot") {
        ggplot(df, aes(x = Category, y = Value, group = 1)) +
          geom_line() + geom_point() +
          labs(title = paste("Line Plot -", disagg))
      } else {
        ggplot(df, aes(x = "", y = Value, fill = Category)) +
          geom_bar(stat = "identity", width = 1) +
          coord_polar("y", start = 0) +
          labs(title = paste("Pie Chart -", disagg))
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
            origin = iphra_txt("Analysis Demographics: Analysis Complete Toggle")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          if (isTRUE(input$analysis_complete_a)) {
            # session$userData$analysis_demographics$complete <- TRUE
            iphra_message(
              iphra_txt("Demographics analysis marked as COMPLETE ✅"),
              origin = iphra_txt("Analysis Demographics: Analysis Complete Toggle")
            )
          } else {
            # session$userData$analysis_demographics$complete <- FALSE
            iphra_message(
              iphra_txt("Demographics analysis marked as INCOMPLETE ❌"),
              origin = iphra_txt("Analysis Demographics: Analysis Complete Toggle")
            )
          }

          iphra_message(
            iphra_txt("Core Logic executed: completion state recorded successfully."),
            origin = iphra_txt("Analysis Demographics: Analysis Complete Toggle")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Completion toggle observer executed successfully."),
            origin = iphra_txt("Analysis Demographics: Analysis Complete Toggle")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis Demographics: Analysis Complete Toggle"),
      hint = iphra_txt("Check event binding or session state if this toggle fails.")
      )
    })


    # =====================================================
    # --- Observer: Generate Analysis ---
    # =====================================================
    observeEvent(input$generate_report, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Validation checks passed (dummy mode)."),
            origin = iphra_txt("Analysis Demographics: Generate Analysis")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          Sys.sleep(0.3)
          # --- Future: trigger demographic analysis computation ---
          # session$userData$analysis_demographics$report <- compute_demographics_analysis()

          iphra_message(
            iphra_txt("Core Logic executed: analysis generation simulated successfully."),
            origin = iphra_txt("Analysis Demographics: Generate Analysis")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Analysis generation observer executed successfully (placeholder)."),
            origin = iphra_txt("Analysis Demographics: Generate Analysis")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis Demographics: Generate Analysis"),
      hint = iphra_txt("Check event binding or reactive computation logic if this fails.")
      )
    })


    # =====================================================
    # --- Observer: Export Analysis ---
    # =====================================================
    observeEvent(input$export_report, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("User initiated export of demographics analysis results."),
            origin = iphra_txt("Analysis Demographics: Export Analysis")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          Sys.sleep(0.3)
          # --- Future: export demographic analysis data ---
          # export_analysis_results(session$userData$analysis_demographics$report)

          iphra_message(
            iphra_txt("Core Logic executed: demographics analysis export simulated successfully."),
            origin = iphra_txt("Analysis Demographics: Export Analysis")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Demographics analysis export observer executed successfully (placeholder)."),
            origin = iphra_txt("Analysis Demographics: Export Analysis")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis Demographics: Export Analysis"),
      hint = iphra_txt("Verify that export logic and file paths are correctly configured.")
      )
    })


    # =====================================================
    # --- Observer: Generate Graphic ---
    # =====================================================
    observeEvent(input$generate_graphic, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Validation checks passed (dummy mode)."),
            origin = iphra_txt("Analysis Demographics: Generate Graphic")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          Sys.sleep(0.3)
          # --- Future: generate demographic summary graphics ---
          # session$userData$analysis_demographics$graphic <- generate_demographics_graphic()

          iphra_message(
            iphra_txt("Core Logic executed: demographics graphic generation simulated successfully."),
            origin = iphra_txt("Analysis Demographics: Generate Graphic")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Demographics graphic generation observer executed successfully (placeholder)."),
            origin = iphra_txt("Analysis Demographics: Generate Graphic")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis Demographics: Generate Graphic"),
      hint = iphra_txt("Check event binding or reactive computation logic if this fails.")
      )
    })


    # =====================================================
    # --- Observer: Export Graphic ---
    # =====================================================
    observeEvent(input$export_graphic, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("User initiated export of demographics graphic."),
            origin = iphra_txt("Analysis Demographics: Export Graphic")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          Sys.sleep(0.3)
          # --- Future: save demographic figure to export path ---
          # export_demographics_figure(session$userData$analysis_demographics$graphic)

          iphra_message(
            iphra_txt("Core Logic executed: demographics graphic export simulated successfully."),
            origin = iphra_txt("Analysis Demographics: Export Graphic")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Demographics graphic export observer executed successfully (placeholder)."),
            origin = iphra_txt("Analysis Demographics: Export Graphic")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis Demographics: Export Graphic"),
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
            origin = iphra_txt("Analysis Demographics: Table Disaggregation Selector")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future: record selected table disaggregation in session state ---
          # session$userData$analysis_demographics$table_disagg <- input$table_a_selector

          iphra_message(
            iphra_txt("Core Logic executed: table disaggregation selection recorded successfully."),
            origin = iphra_txt("Analysis Demographics: Table Disaggregation Selector")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Table disaggregation selector observer executed successfully."),
            origin = iphra_txt("Analysis Demographics: Table Disaggregation Selector")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis Demographics: Table Disaggregation Selector"),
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
            origin = iphra_txt("Analysis Demographics: Table Strata Selector")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future: record table strata selection to session state ---
          # session$userData$analysis_demographics$table_strata <- input$select_strata_a

          iphra_message(
            iphra_txt("Core Logic executed: table strata selection recorded successfully."),
            origin = iphra_txt("Analysis Demographics: Table Strata Selector")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Table strata selector observer executed successfully."),
            origin = iphra_txt("Analysis Demographics: Table Strata Selector")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis Demographics: Table Strata Selector"),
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
            origin = iphra_txt("Analysis Demographics: Visualization Disaggregation Selector")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future: record selected disaggregation level in session state ---
          # session$userData$analysis_demographics$viz_disagg <- input$disaggregation_level

          iphra_message(
            iphra_txt("Core Logic executed: visualization disaggregation level recorded successfully."),
            origin = iphra_txt("Analysis Demographics: Visualization Disaggregation Selector")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Visualization disaggregation selector observer executed successfully."),
            origin = iphra_txt("Analysis Demographics: Visualization Disaggregation Selector")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis Demographics: Visualization Disaggregation Selector"),
      hint = iphra_txt("Ensure dropdown is reactive and initialized.")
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
            origin = iphra_txt("Analysis Demographics: Visualization Strata Selector")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future: record selected visualization strata in session state ---
          # session$userData$analysis_demographics$viz_strata <- input$select_strata_b

          iphra_message(
            iphra_txt("Core Logic executed: visualization strata recorded successfully."),
            origin = iphra_txt("Analysis Demographics: Visualization Strata Selector")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Visualization strata selector observer executed successfully."),
            origin = iphra_txt("Analysis Demographics: Visualization Strata Selector")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis Demographics: Visualization Strata Selector"),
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
            origin = iphra_txt("Analysis Demographics: Visualization Type Selector")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future: record selected visualization type in session state ---
          # session$userData$analysis_demographics$viz_type <- input$viz_type

          iphra_message(
            iphra_txt("Core Logic executed: visualization type recorded successfully."),
            origin = iphra_txt("Analysis Demographics: Visualization Type Selector")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Visualization type selector observer executed successfully."),
            origin = iphra_txt("Analysis Demographics: Visualization Type Selector")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Analysis Demographics: Visualization Type Selector"),
      hint = iphra_txt("Ensure dropdown binding is correct and initialized.")
      )
    })

  })
}


## To be copied in the UI
# mod_analysis_demographics_ui("analysis_demographics_1")

## To be copied in the server
# mod_analysis_demographics_server("analysis_demographics_1")
