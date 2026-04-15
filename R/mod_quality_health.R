#' quality_health UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_quality_health_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(),

    # --- Row 1: Main Action Buttons + Checkbox ---
    fluidRow(
      column(
        width = 12,
        div(
          style = "display: flex; align-items: center; gap: 12px;",

          # Generate Health Quality Report
          actionButton(
            ns("generate_health_quality"),
            "Generate Health Quality Report",
            class = "btn-primary"
          ),

          # Export Health Quality Report
          actionButton(
            ns("export_health_quality"),
            "Export Health Quality Report",
            class = "btn-warning"
          ),

          # ✅ Inline checkbox aligned with buttons
          tags$div(
            style = "display: flex; align-items: center; margin-top: 3px;",
            tags$input(
              id = ns("quality_validated_health"),
              type = "checkbox",
              style = "margin-right: 6px;"
            ),
            tags$label(
              `for` = ns("quality_validated_health"),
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
        h4("Health Quality Table Viewer"),
        fluidRow(
          column(
            width = 6,
            selectInput(
              ns("table_h_selector"),
              label = "Choose Disaggregation:",
              choices = c("Health Table 1", "Health Table 2", "Health Table 3"),
              selected = "Health Table 1"
            )
          ),
          column(
            width = 6,
            selectInput(
              ns("select_strata_h"),
              label = "Select Strata:",
              choices = NULL
            )
          )
        ),
        br(),
        reactable::reactableOutput(ns("table_h_view"))
      ),

      # Column 2: Visualization
      column(
        width = 6,
        h4("Health Quality Visualization"),
        fluidRow(
          column(
            width = 6,
            selectInput(
              ns("disaggregation_level_h"),
              label = "Select Disaggregation Level:",
              choices = c("National", "Regional", "District")
            )
          ),
          column(
            width = 6,
            selectInput(
              ns("viz_type_h"),
              label = "Visualization Type:",
              choices = c("Bar Plot", "Line Plot", "Heatmap")
            )
          )
        ),
        plotOutput(ns("quality_plot_h"), height = "400px")
      )
    )
  )
}

#' quality_health Server Functions
#'
#' @noRd
mod_quality_health_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    # =====================================================
    # --- Expanded Dummy Data (50 rows × 10 columns) ---
    # =====================================================
    full_data_h <- reactive({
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
          iphra_txt("Updating health strata selector options."),
          origin = iphra_txt("Quality Health: Strata Selector Update")
        )

        strata_h <- unique(full_data_h()$Strata)
        if (length(strata_h) == 0) return(NULL)

        # --- Core Logic ---
        updateSelectInput(session, "select_strata_h",
                          choices = c("All", strata_h),
                          selected = "All")

        # --- Result Handling ---
        iphra_message(
          iphra_txt("Health strata selector updated successfully."),
          origin = iphra_txt("Quality Health: Strata Selector Update")
        )

      },
      on_error = "warn",
      origin = iphra_txt("Quality Health: Strata Selector Update"),
      hint = iphra_txt("Ensure full_data_h() contains a valid 'Strata' column.")
      )
    })

    # =====================================================
    # --- Observer: Quality Validated Checkbox ---
    # =====================================================
    observeEvent(input$quality_validated_health, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Validation checks passed (dummy mode)."),
          origin = iphra_txt("Quality Health: Validation Checkbox")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_health_server/observeEvent_quality_validated_health/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        if (isTRUE(input$quality_validated_health)) {
          # --- Future: link validated state to session or dataset ---
          # session$userData$quality_health_validated <- TRUE

          iphra_message(
            iphra_txt("Health quality report marked as VALIDATED ✅"),
            origin = iphra_txt("Quality Health: Validation Checkbox")
          )
        } else {
          # --- Future: handle unvalidated state ---
          # session$userData$quality_health_validated <- FALSE

          iphra_message(
            iphra_txt("Health quality report marked as NOT VALIDATED ❌"),
            origin = iphra_txt("Quality Health: Validation Checkbox")
          )
        }

        # ────────────────────────────────────────────────
        }, step = "mod_quality_health_server/observeEvent_quality_validated_health/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Health quality validation toggle processed successfully."),
          origin = iphra_txt("Quality Health: Validation Checkbox")
        )
        }, step = "mod_quality_health_server/observeEvent_quality_validated_health/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality Health: Validation Checkbox"),
      hint = iphra_txt("Check event binding or session state if this toggle fails.")
      )
    })

    # =====================================================
    # --- Filtered Table Outputs ---
    # =====================================================
    filtered_data_h <- reactive({
      if (is.null(input$select_strata_h) || input$select_strata_h == "All") {
        full_data_h()
      } else {
        subset(full_data_h(), Strata == input$select_strata_h)
      }
    })

    output$table_h_view <- reactable::renderReactable({
      reactable::reactable(
        filtered_data_h(),
        bordered = TRUE,
        striped = TRUE,
        highlight = TRUE,
        resizable = TRUE,
        pagination = FALSE,
        style = list(height = "450px", overflowY = "auto", width = "100%", fontSize = "11px")
      )
    })

    # =====================================================
    # --- Visualization Logic (same as quality_general) ---
    # =====================================================
    output$quality_plot_h <- renderPlot({
      disagg <- input$disaggregation_level_h
      viz_type <- input$viz_type_h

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
    # --- Observer: Export Health Quality Report (placeholder) ---
    # =====================================================
    observeEvent(input$export_health_quality, {
      iphra_try({
        # --- Validation ---
        iphra_message(
          iphra_txt("User initiated health quality report export."),
          origin = iphra_txt("Quality Health: Export")
        )

        # --- Core Logic ---
        # Placeholder for actual export logic
        # if (input$quality_validated_health) { ... export with flag ... }

        # --- Result Handling ---
        iphra_message(
          iphra_txt("Health quality report export process initiated successfully."),
          origin = iphra_txt("Quality Health: Export")
        )

      },
      on_error = "warn",
      origin = iphra_txt("Quality Health: Export"),
      hint = iphra_txt("Verify that export logic and file paths are correctly configured.")
      )
    })

    # =====================================================
    # --- Observer: Generate Health Quality Report (placeholder) ---
    # =====================================================
    observeEvent(input$generate_health_quality, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Validation checks passed (dummy mode)."),
          origin = iphra_txt("Quality Health: Generate Report")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_health_server/observeEvent_generate_health_quality/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: link to computation or summary generation ---
        # e.g., session$userData$health_quality_report <- generate_health_report_data()

        iphra_message(
          iphra_txt("Health quality report generation initiated 🧮"),
          origin = iphra_txt("Quality Health: Generate Report")
        )

        Sys.sleep(0.3)

        iphra_message(
          iphra_txt("Health quality report generation completed successfully ✅"),
          origin = iphra_txt("Quality Health: Generate Report")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_health_server/observeEvent_generate_health_quality/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Health quality report generation simulated successfully (placeholder)."),
          origin = iphra_txt("Quality Health: Generate Report")
        )
        }, step = "mod_quality_health_server/observeEvent_generate_health_quality/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality Health: Generate Report"),
      hint = iphra_txt("Check event binding or reactive computation logic if this fails.")
      )
    })

    observeEvent(input$table_h_selector, {
      iphra_try({
        iphra_message(
          iphra_txt(paste("User selected health disaggregation table:", input$table_h_selector)),
          origin = iphra_txt("Quality Health: Table Selector")
        )
        # --- Future logic placeholder ---
        # session$userData$health_table_selection <- input$table_h_selector

        iphra_message(
          iphra_txt("Health table selector processed successfully (placeholder)."),
          origin = iphra_txt("Quality Health: Table Selector")
        )
      },
      on_error = "warn",
      origin = iphra_txt("Quality Health: Table Selector"),
      hint = iphra_txt("Ensure table selector is properly bound.")
      )
    })

    observeEvent(input$select_strata_h, {
      iphra_try({
        iphra_message(
          iphra_txt(paste("User selected health strata:", input$select_strata_h)),
          origin = iphra_txt("Quality Health: Strata Selection")
        )
        # --- Future logic placeholder ---
        # session$userData$health_selected_strata <- input$select_strata_h

        iphra_message(
          iphra_txt("Health strata selection processed successfully (placeholder)."),
          origin = iphra_txt("Quality Health: Strata Selection")
        )
      },
      on_error = "warn",
      origin = iphra_txt("Quality Health: Strata Selection"),
      hint = iphra_txt("Ensure strata selector is bound correctly in UI.")
      )
    })

    observeEvent(input$disaggregation_level_h, {
      iphra_try({
        iphra_message(
          iphra_txt(paste("User selected health disaggregation level:", input$disaggregation_level_h)),
          origin = iphra_txt("Quality Health: Disaggregation Level")
        )
        # --- Future logic placeholder ---
        # session$userData$health_disagg_level <- input$disaggregation_level_h

        iphra_message(
          iphra_txt("Health disaggregation level processed successfully (placeholder)."),
          origin = iphra_txt("Quality Health: Disaggregation Level")
        )
      },
      on_error = "warn",
      origin = iphra_txt("Quality Health: Disaggregation Level"),
      hint = iphra_txt("Ensure dropdown is active and reactive outputs depend on it.")
      )
    })

    observeEvent(input$viz_type_h, {
      iphra_try({
        iphra_message(
          iphra_txt(paste("User selected health visualization type:", input$viz_type_h)),
          origin = iphra_txt("Quality Health: Visualization Type")
        )
        # --- Future logic placeholder ---
        # trigger re-render or adjust plotting function

        iphra_message(
          iphra_txt("Health visualization type processed successfully (placeholder)."),
          origin = iphra_txt("Quality Health: Visualization Type")
        )
      },
      on_error = "warn",
      origin = iphra_txt("Quality Health: Visualization Type"),
      hint = iphra_txt("Ensure visualization dropdown is connected to rendering logic.")
      )
    })

  })
}

## To be copied in the UI
# mod_quality_health_ui("quality_health_1")

## To be copied in the server
# mod_quality_health_server("quality_health_1")
