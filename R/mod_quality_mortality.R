#' quality_mortality UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_quality_mortality_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(),

    # --- Row 1: Main Action Buttons + Checkbox ---
    fluidRow(
      column(
        width = 12,
        div(
          style = "display: flex; align-items: center; gap: 12px;",

          # Generate Mortality Quality Report
          actionButton(
            ns("generate_mortality_quality"),
            "Generate Mortality Quality Report",
            class = "btn-primary"
          ),

          # Export Mortality Quality Report
          actionButton(
            ns("export_mortality_quality"),
            "Export Mortality Quality Report",
            class = "btn-warning"
          ),

          # ✅ Inline checkbox aligned with buttons
          tags$div(
            style = "display: flex; align-items: center; margin-top: 3px;",
            tags$input(
              id = ns("quality_validated_mortality"),
              type = "checkbox",
              style = "margin-right: 6px;"
            ),
            tags$label(
              `for` = ns("quality_validated_mortality"),
              "Quality Validated",
              style = "margin-bottom: 0; font-weight: normal;"
            )
          )
        )
      )
    ),

    br(),

    # --- Row 2: Two Columns (Table + Visualization) ---
    fluidRow(

      # Column 1: Table Viewer
      column(
        width = 6,
        h4("Mortality Quality Table Viewer"),
        fluidRow(
          column(
            width = 6,
            selectInput(
              ns("table_m_selector"),
              label = "Choose Disaggregation:",
              choices = c("Mortality Table 1", "Mortality Table 2", "Mortality Table 3"),
              selected = "Mortality Table 1"
            )
          ),
          column(
            width = 6,
            selectInput(
              ns("select_strata_m"),
              label = "Select Strata:",
              choices = NULL
            )
          )
        ),
        br(),
        reactable::reactableOutput(ns("table_m_view"))
      ),

      # Column 2: Visualization
      column(
        width = 6,
        h4("Mortality Quality Visualization"),
        fluidRow(
          column(
            width = 6,
            selectInput(
              ns("disaggregation_level_m"),
              label = "Select Disaggregation Level:",
              choices = c("National", "Regional", "District")
            )
          ),
          column(
            width = 6,
            selectInput(
              ns("viz_type_m"),
              label = "Visualization Type:",
              choices = c("Bar Plot", "Line Plot", "Heatmap")
            )
          )
        ),
        plotOutput(ns("quality_plot_m"), height = "400px")
      )
    )
  )
}

#' quality_mortality Server Functions
#'
#' @noRd
mod_quality_mortality_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    # =====================================================
    # --- Expanded Dummy Data (50 rows × 10 columns) ---
    # =====================================================
    full_data_m <- reactive({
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
    # --- Observer: Update Strata Select Inputs ---
    # =====================================================
    observe({
      iphra_try({

        # --- Validation ---
        iphra_message(
          iphra_txt("Updating mortality strata selector options."),
          origin = iphra_txt("Quality Mortality: Strata Selector Update")
        )

        strata_m <- unique(full_data_m()$Strata)
        if (length(strata_m) == 0) return(NULL)

        # --- Core Logic ---
        updateSelectInput(session, "select_strata_m",
                          choices = c("All", strata_m),
                          selected = "All")

        # --- Result Handling ---
        iphra_message(
          iphra_txt("Mortality strata selector updated successfully."),
          origin = iphra_txt("Quality Mortality: Strata Selector Update")
        )

      },
      on_error = "warn",
      origin = iphra_txt("Quality Mortality: Strata Selector Update"),
      hint = iphra_txt("Ensure full_data_m() contains a valid 'Strata' column.")
      )
    })

    # =====================================================
    # --- Observer: Quality Validated Checkbox ---
    # =====================================================
    observeEvent(input$quality_validated_mortality, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Validation checks passed (dummy mode)."),
          origin = iphra_txt("Quality Mortality: Validation Checkbox")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_mortality_server/observeEvent_quality_validated_mortality/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        if (isTRUE(input$quality_validated_mortality)) {
          # --- Future: link validated state to session or dataset ---
          # session$userData$quality_mortality_validated <- TRUE

          iphra_message(
            iphra_txt("Mortality quality report marked as VALIDATED ✅"),
            origin = iphra_txt("Quality Mortality: Validation Checkbox")
          )
        } else {
          # --- Future: handle unvalidated state ---
          # session$userData$quality_mortality_validated <- FALSE

          iphra_message(
            iphra_txt("Mortality quality report marked as NOT VALIDATED ❌"),
            origin = iphra_txt("Quality Mortality: Validation Checkbox")
          )
        }

        # ────────────────────────────────────────────────
        }, step = "mod_quality_mortality_server/observeEvent_quality_validated_mortality/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Mortality quality validation toggle processed successfully."),
          origin = iphra_txt("Quality Mortality: Validation Checkbox")
        )
        }, step = "mod_quality_mortality_server/observeEvent_quality_validated_mortality/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality Mortality: Validation Checkbox"),
      hint = iphra_txt("Check event binding or session state if this toggle fails.")
      )
    })

    # =====================================================
    # --- Filtered Table Outputs ---
    # =====================================================
    filtered_data_m <- reactive({
      if (is.null(input$select_strata_m) || input$select_strata_m == "All") {
        full_data_m()
      } else {
        subset(full_data_m(), Strata == input$select_strata_m)
      }
    })

    output$table_m_view <- reactable::renderReactable({
      reactable::reactable(
        filtered_data_m(),
        bordered = TRUE,
        striped = TRUE,
        highlight = TRUE,
        resizable = TRUE,
        pagination = FALSE,
        style = list(height = "450px", overflowY = "auto", width = "100%", fontSize = "11px")
      )
    })

    # =====================================================
    # --- Visualization Logic (same as other modules) ---
    # =====================================================
    output$quality_plot_m <- renderPlot({
      disagg <- input$disaggregation_level_m
      viz_type <- input$viz_type_m

      df <- data.frame(Category = c("A", "B", "C"), Value = c(10, 20, 15))

      if (viz_type == "Bar Plot") {
        ggplot(df, aes(x = Category, y = Value, fill = Category)) +
          geom_bar(stat = "identity") +
          labs(title = paste("Bar Plot -", disagg))
      } else if (viz_type == "Line Plot") {
        ggplot(df, aes(x = Category, y = Value, group = 1)) +
          geom_line() +
          geom_point() +
          labs(title = paste("Line Plot -", disagg))
      } else if (viz_type == "Heatmap") {
        df_heat <- expand.grid(X = 1:3, Y = 1:3)
        df_heat$Z <- sample(1:100, 9)
        ggplot(df_heat, aes(x = X, y = Y, fill = Z)) +
          geom_tile() +
          labs(title = paste("Heatmap -", disagg))
      }
    })

    # =====================================================
    # --- Observer: Export Mortality Quality Report (placeholder) ---
    # =====================================================
    observeEvent(input$export_mortality_quality, {
      iphra_try({
        # --- Validation ---
        iphra_message(
          iphra_txt("User initiated mortality quality report export."),
          origin = iphra_txt("Quality Mortality: Export")
        )

        # --- Core Logic ---
        # Placeholder for actual export logic
        # if (input$quality_validated_mortality) { ... export with flag ... }

        # --- Result Handling ---
        iphra_message(
          iphra_txt("Mortality quality report export process initiated successfully."),
          origin = iphra_txt("Quality Mortality: Export")
        )

      },
      on_error = "warn",
      origin = iphra_txt("Quality Mortality: Export"),
      hint = iphra_txt("Verify that export logic and file paths are correctly configured.")
      )
    })

    # =====================================================
    # --- Observer: Generate Mortality Quality Report (placeholder) ---
    # =====================================================
    observeEvent(input$generate_mortality_quality, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Validation checks passed (dummy mode)."),
          origin = iphra_txt("Quality Mortality: Generate Report")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_mortality_server/observeEvent_generate_mortality_quality/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: link to computation or summary generation ---
        # e.g., session$userData$mortality_quality_report <- generate_mortality_report_data()

        iphra_message(
          iphra_txt("Mortality quality report generation initiated 🧮"),
          origin = iphra_txt("Quality Mortality: Generate Report")
        )

        Sys.sleep(0.3)

        iphra_message(
          iphra_txt("Mortality quality report generation completed successfully ✅"),
          origin = iphra_txt("Quality Mortality: Generate Report")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_mortality_server/observeEvent_generate_mortality_quality/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Mortality quality report generation simulated successfully (placeholder)."),
          origin = iphra_txt("Quality Mortality: Generate Report")
        )
        }, step = "mod_quality_mortality_server/observeEvent_generate_mortality_quality/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality Mortality: Generate Report"),
      hint = iphra_txt("Check event binding or reactive computation logic if this fails.")
      )
    })

    # =====================================================
    # --- Observer: Table Disaggregation Selection ---
    # =====================================================
    observeEvent(input$table_m_selector, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        selected_table <- input$table_m_selector
        iphra_message(
          iphra_txt(paste("User selected mortality disaggregation table:", selected_table)),
          origin = iphra_txt("Quality Mortality: Table Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_mortality_server/observeEvent_table_m_selector/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: dynamically update displayed table based on selection ---
        # e.g., session$userData$mortality_table_selection <- selected_table

        # --- Dummy placeholder ---
        Sys.sleep(0.2)
        iphra_message(
          iphra_txt("Mortality table disaggregation selection processed successfully."),
          origin = iphra_txt("Quality Mortality: Table Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_mortality_server/observeEvent_table_m_selector/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Table selector observer executed successfully (placeholder)."),
          origin = iphra_txt("Quality Mortality: Table Selector")
        )
        }, step = "mod_quality_mortality_server/observeEvent_table_m_selector/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality Mortality: Table Selector"),
      hint = iphra_txt("Ensure table selection input is bound correctly in the UI.")
      )
    })

    # =====================================================
    # --- Observer: Strata Selection ---
    # =====================================================
    observeEvent(input$select_strata_m, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        selected_strata <- input$select_strata_m
        iphra_message(
          iphra_txt(paste("User selected mortality strata:", selected_strata)),
          origin = iphra_txt("Quality Mortality: Strata Selection")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_mortality_server/observeEvent_select_strata_m/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: trigger data filtering or table updates ---
        # e.g., session$userData$mortality_selected_strata <- selected_strata

        iphra_message(
          iphra_txt("Mortality strata selection processed successfully."),
          origin = iphra_txt("Quality Mortality: Strata Selection")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_mortality_server/observeEvent_select_strata_m/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Strata selection observer executed successfully (placeholder)."),
          origin = iphra_txt("Quality Mortality: Strata Selection")
        )
        }, step = "mod_quality_mortality_server/observeEvent_select_strata_m/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality Mortality: Strata Selection"),
      hint = iphra_txt("Ensure strata dropdown binding is correctly configured.")
      )
    })

    # =====================================================
    # --- Observer: Disaggregation Level Selection ---
    # =====================================================
    observeEvent(input$disaggregation_level_m, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        level <- input$disaggregation_level_m
        iphra_message(
          iphra_txt(paste("User selected mortality disaggregation level:", level)),
          origin = iphra_txt("Quality Mortality: Disaggregation Level")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_mortality_server/observeEvent_disaggregation_level_m/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: trigger reactive filtering of visuals or summaries ---
        # e.g., session$userData$mortality_disagg_level <- level

        iphra_message(
          iphra_txt("Mortality disaggregation level updated successfully."),
          origin = iphra_txt("Quality Mortality: Disaggregation Level")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_mortality_server/observeEvent_disaggregation_level_m/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Disaggregation level observer executed successfully (placeholder)."),
          origin = iphra_txt("Quality Mortality: Disaggregation Level")
        )
        }, step = "mod_quality_mortality_server/observeEvent_disaggregation_level_m/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality Mortality: Disaggregation Level"),
      hint = iphra_txt("Ensure the dropdown binding is active and reactive updates are defined.")
      )
    })

    # =====================================================
    # --- Observer: Visualization Type Selection ---
    # =====================================================
    observeEvent(input$viz_type_m, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        viz_type <- input$viz_type_m
        iphra_message(
          iphra_txt(paste("User selected mortality visualization type:", viz_type)),
          origin = iphra_txt("Quality Mortality: Visualization Type")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_mortality_server/observeEvent_viz_type_m/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: trigger re-render of plots ---
        # e.g., update reactive plot objects or notify user

        iphra_message(
          iphra_txt("Mortality visualization type processed successfully."),
          origin = iphra_txt("Quality Mortality: Visualization Type")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_mortality_server/observeEvent_viz_type_m/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Visualization type observer executed successfully (placeholder)."),
          origin = iphra_txt("Quality Mortality: Visualization Type")
        )
        }, step = "mod_quality_mortality_server/observeEvent_viz_type_m/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality Mortality: Visualization Type"),
      hint = iphra_txt("Ensure visualization dropdown is bound and responsive.")
      )
    })

  })
}

## To be copied in the UI
# mod_quality_mortality_ui("quality_mortality_1")

## To be copied in the server
# mod_quality_mortality_server("quality_mortality_1")
