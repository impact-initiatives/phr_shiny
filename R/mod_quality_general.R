#' quality_general UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_quality_general_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(),

    # --- Row 1: Main Action Buttons + Checkbox ---
    fluidRow(
      column(
        width = 12,
        div(
          style = "display: flex; align-items: center; gap: 12px;",

          # Generate Quality Report
          actionButton(
            ns("generate_quality"),
            "Generate Quality Report",
            class = "btn-primary"
          ),

          # Export Quality Report
          actionButton(
            ns("export_quality"),
            "Export Quality Report",
            class = "btn-warning"
          ),

          # ✅ Inline checkbox aligned with buttons
          tags$div(
            style = "display: flex; align-items: center; margin-top: 3px;",
            tags$input(
              id = ns("quality_validated"),
              type = "checkbox",
              style = "margin-right: 6px;"
            ),
            tags$label(
              `for` = ns("quality_validated"),
              "Quality Validated",
              style = "margin-bottom: 0; font-weight: normal;"
            )
          )
        )
      )
    ),

    br(),

    # --- Row 2: Two Columns ---
    fluidRow(
      # Column 1: Table Viewer
      column(
        width = 6,
        h4("Table Viewer"),
        fluidRow(
          column(
            width = 6,
            selectInput(
              ns("table_a_selector"),
              label = "Choose Disaggregation:",
              choices = c("Table A1", "Table A2", "Table A3"),
              selected = "Table A1"
            )
          ),
          column(
            width = 6,
            selectInput(
              ns("select_strata_a"),
              label = "Select Strata:",
              choices = NULL
            )
          )
        ),
        br(),
        reactable::reactableOutput(ns("table_a_view"))
      ),

      # Column 2: Visualization
      column(
        width = 6,
        h4("Visualization Controls"),
        fluidRow(
          column(
            width = 6,
            selectInput(
              ns("disaggregation_level"),
              label = "Select Disaggregation Level:",
              choices = c("National", "Regional", "District")
            )
          ),
          column(
            width = 6,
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

#' quality_general Server Functions
#'
#' @noRd
mod_quality_general_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    # --- Expanded Dummy Data (50 rows × 10 columns) ---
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
    # --- Observer: Update Strata Select Inputs ---
    # =====================================================
    observe({
      iphra_try({

        # --- Validation ---
        iphra_message(
          iphra_txt("Updating strata selector options."),
          origin = iphra_txt("Quality: Strata Selector Update")
        )

        strata_a <- unique(full_data_a()$Strata)
        if (length(strata_a) == 0) return(NULL)

        # --- Core Logic ---
        updateSelectInput(session, "select_strata_a",
                          choices = c("All", strata_a),
                          selected = "All")

        # --- Result Handling ---
        iphra_message(
          iphra_txt("Strata selector updated successfully."),
          origin = iphra_txt("Quality: Strata Selector Update")
        )

      },
      on_error = "warn",
      origin = iphra_txt("Quality: Strata Selector Update"),
      hint = iphra_txt("Ensure full_data_a() contains a valid 'Strata' column.")
      )
    })

    # =====================================================
    # --- Observer: Quality Validated Checkbox ---
    # =====================================================
    observeEvent(input$quality_validated, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Validation checks passed (dummy mode)."),
          origin = iphra_txt("Quality: Validation Checkbox")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_general_server/observeEvent_quality_validated/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        if (isTRUE(input$quality_validated)) {
          # --- Future: link validated state to session or dataset ---
          # session$userData$quality_validated <- TRUE

          iphra_message(
            iphra_txt("Quality report marked as VALIDATED ✅"),
            origin = iphra_txt("Quality: Validation Checkbox")
          )
        } else {
          # --- Future: handle unvalidated state ---
          # session$userData$quality_validated <- FALSE

          iphra_message(
            iphra_txt("Quality report marked as NOT VALIDATED ❌"),
            origin = iphra_txt("Quality: Validation Checkbox")
          )
        }

        # ────────────────────────────────────────────────
        }, step = "mod_quality_general_server/observeEvent_quality_validated/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Quality validation toggle processed successfully."),
          origin = iphra_txt("Quality: Validation Checkbox")
        )
        }, step = "mod_quality_general_server/observeEvent_quality_validated/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality: Validation Checkbox"),
      hint = iphra_txt("Check event binding or session state if this toggle fails.")
      )
    })

    # =====================================================
    # --- Filtered Table Outputs ---
    # =====================================================
    filtered_data_a <- reactive({
      if (is.null(input$select_strata_a) || input$select_strata_a == "All") {
        full_data_a()
      } else {
        subset(full_data_a(), Strata == input$select_strata_a)
      }
    })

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
    # --- Visualization Logic (unchanged) ---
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
    # --- Observer: Export Quality Report (placeholder) ---
    # =====================================================
    observeEvent(input$export_quality, {
      iphra_try({
        # --- Validation ---
        iphra_message(
          iphra_txt("User initiated quality report export."),
          origin = iphra_txt("Quality: Export")
        )

        # --- Core Logic ---
        # Placeholder for actual export logic
        # if (input$quality_validated) { ... export with flag ... }

        # --- Result Handling ---
        iphra_message(
          iphra_txt("Quality report export process initiated successfully."),
          origin = iphra_txt("Quality: Export")
        )

      },
      on_error = "warn",
      origin = iphra_txt("Quality: Export"),
      hint = iphra_txt("Verify that export logic and file paths are correctly configured.")
      )
    })

    # =====================================================
    # --- Observer: Generate Quality Report (placeholder) ---
    # =====================================================
    observeEvent(input$generate_quality, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Validation checks passed (dummy mode)."),
          origin = iphra_txt("Quality: Generate Report")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_general_server/observeEvent_generate_quality/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: trigger computation or data prep here ---
        # e.g., session$userData$quality_report_data <- generate_quality_data()

        iphra_message(
          iphra_txt("Quality report generation initiated 🧮"),
          origin = iphra_txt("Quality: Generate Report")
        )

        # Simulated delay or feedback (optional)
        Sys.sleep(0.3)

        iphra_message(
          iphra_txt("Quality report generation completed successfully ✅"),
          origin = iphra_txt("Quality: Generate Report")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_general_server/observeEvent_generate_quality/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: trigger UI updates, notifications, etc. ---
        iphra_message(
          iphra_txt("Report generation simulated successfully (placeholder)."),
          origin = iphra_txt("Quality: Generate Report")
        )
        }, step = "mod_quality_general_server/observeEvent_generate_quality/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality: Generate Report"),
      hint = iphra_txt("Check reactive bindings or report logic if this fails.")
      )
    })

    # =====================================================
    # --- Observer: Table Disaggregation Selection ---
    # =====================================================
    observeEvent(input$table_a_selector, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        selected_table <- input$table_a_selector
        iphra_message(
          iphra_txt(paste("User selected quality table:", selected_table)),
          origin = iphra_txt("Quality General: Table Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_general_server/observeEvent_table_a_selector/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: link table selector to dynamic data view ---
        # e.g., session$userData$quality_table_selection <- selected_table

        iphra_message(
          iphra_txt("Quality table disaggregation selection processed successfully."),
          origin = iphra_txt("Quality General: Table Selector")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_general_server/observeEvent_table_a_selector/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Table selector observer executed successfully (placeholder)."),
          origin = iphra_txt("Quality General: Table Selector")
        )
        }, step = "mod_quality_general_server/observeEvent_table_a_selector/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality General: Table Selector"),
      hint = iphra_txt("Ensure table selection input is bound correctly in the UI.")
      )
    })

    # =====================================================
    # --- Observer: Strata Selection ---
    # =====================================================
    observeEvent(input$select_strata_a, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        selected_strata <- input$select_strata_a
        iphra_message(
          iphra_txt(paste("User selected strata:", selected_strata)),
          origin = iphra_txt("Quality General: Strata Selection")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_general_server/observeEvent_select_strata_a/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: apply filtering to table or visual ---
        # e.g., session$userData$quality_selected_strata <- selected_strata

        iphra_message(
          iphra_txt("Strata selection processed successfully."),
          origin = iphra_txt("Quality General: Strata Selection")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_general_server/observeEvent_select_strata_a/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Strata selection observer executed successfully (placeholder)."),
          origin = iphra_txt("Quality General: Strata Selection")
        )
        }, step = "mod_quality_general_server/observeEvent_select_strata_a/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality General: Strata Selection"),
      hint = iphra_txt("Ensure strata dropdown is bound and updated dynamically.")
      )
    })

    # =====================================================
    # --- Observer: Disaggregation Level Selection ---
    # =====================================================
    observeEvent(input$disaggregation_level, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        level <- input$disaggregation_level
        iphra_message(
          iphra_txt(paste("User selected disaggregation level:", level)),
          origin = iphra_txt("Quality General: Disaggregation Level")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_general_server/observeEvent_disaggregation_level/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: update visualizations or summaries ---
        # e.g., session$userData$quality_disagg_level <- level

        iphra_message(
          iphra_txt("Disaggregation level processed successfully."),
          origin = iphra_txt("Quality General: Disaggregation Level")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_general_server/observeEvent_disaggregation_level/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Disaggregation level observer executed successfully (placeholder)."),
          origin = iphra_txt("Quality General: Disaggregation Level")
        )
        }, step = "mod_quality_general_server/observeEvent_disaggregation_level/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality General: Disaggregation Level"),
      hint = iphra_txt("Ensure the dropdown is bound to correct reactive updates.")
      )
    })

    # =====================================================
    # --- Observer: Visualization Type Selection ---
    # =====================================================
    observeEvent(input$viz_type, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        viz_type <- input$viz_type
        iphra_message(
          iphra_txt(paste("User selected visualization type:", viz_type)),
          origin = iphra_txt("Quality General: Visualization Type")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_general_server/observeEvent_viz_type/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: trigger re-render of plot ---
        # e.g., refresh_plot_based_on_viz_type(viz_type)

        iphra_message(
          iphra_txt("Visualization type processed successfully."),
          origin = iphra_txt("Quality General: Visualization Type")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_general_server/observeEvent_viz_type/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Visualization type observer executed successfully (placeholder)."),
          origin = iphra_txt("Quality General: Visualization Type")
        )
        }, step = "mod_quality_general_server/observeEvent_viz_type/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality General: Visualization Type"),
      hint = iphra_txt("Ensure visualization type dropdown is active and linked to plot logic.")
      )
    })

  })
}

## To be copied in the UI
# mod_quality_general_ui("quality_general_1")

## To be copied in the server
# mod_quality_general_server("quality_general_1")
