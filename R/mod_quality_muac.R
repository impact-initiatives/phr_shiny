#' quality_muac UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_quality_muac_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(),

    # --- Row 1: Main Action Buttons + Checkbox ---
    fluidRow(
      column(
        width = 12,
        div(
          style = "display: flex; align-items: center; gap: 12px;",

          # Generate MUAC Quality Report
          actionButton(
            ns("generate_muac_quality"),
            "Generate MUAC Quality Report",
            class = "btn-primary"
          ),

          # Export MUAC Quality Report
          actionButton(
            ns("export_muac_quality"),
            "Export MUAC Quality Report",
            class = "btn-warning"
          ),

          # ✅ Inline checkbox aligned with buttons
          tags$div(
            style = "display: flex; align-items: center; margin-top: 3px;",
            tags$input(
              id = ns("quality_validated_muac"),
              type = "checkbox",
              style = "margin-right: 6px;"
            ),
            tags$label(
              `for` = ns("quality_validated_muac"),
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
        h4("MUAC Quality Table Viewer"),
        fluidRow(
          column(
            width = 6,
            selectInput(
              ns("table_muac_selector"),
              label = "Choose Disaggregation:",
              choices = c("MUAC Table 1", "MUAC Table 2", "MUAC Table 3"),
              selected = "MUAC Table 1"
            )
          ),
          column(
            width = 6,
            selectInput(
              ns("select_strata_muac"),
              label = "Select Strata:",
              choices = NULL
            )
          )
        ),
        br(),
        reactable::reactableOutput(ns("table_muac_view"))
      ),

      # Column 2: Visualization
      column(
        width = 6,
        h4("MUAC Quality Visualization"),
        fluidRow(
          column(
            width = 6,
            selectInput(
              ns("disaggregation_level_muac"),
              label = "Select Disaggregation Level:",
              choices = c("National", "Regional", "District")
            )
          ),
          column(
            width = 6,
            selectInput(
              ns("viz_type_muac"),
              label = "Visualization Type:",
              choices = c("Bar Plot", "Line Plot", "Heatmap")
            )
          )
        ),
        plotOutput(ns("quality_plot_muac"), height = "400px")
      )
    )
  )
}

#' quality_muac Server Functions
#'
#' @noRd
mod_quality_muac_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    # =====================================================
    # --- Expanded Dummy Data (50 rows × 10 columns) ---
    # =====================================================
    full_data_muac <- reactive({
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

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Updating MUAC strata selector options."),
          origin = iphra_txt("Quality MUAC: Strata Selector Update")
        )

        strata_muac <- unique(full_data_muac()$Strata)
        if (length(strata_muac) == 0) return(NULL)

        # ────────────────────────────────────────────────
        }, step = "mod_quality_muac_server/observe/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        updateSelectInput(session, "select_strata_muac",
                          choices = c("All", strata_muac),
                          selected = "All")

        iphra_message(
          iphra_txt("Core Logic executed: strata input updated successfully."),
          origin = iphra_txt("Quality MUAC: Strata Selector Update")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_quality_muac_server/observe/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("MUAC strata selector observer completed successfully."),
          origin = iphra_txt("Quality MUAC: Strata Selector Update")
        )
        }, step = "mod_quality_muac_server/observe/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality MUAC: Strata Selector Update"),
      hint = iphra_txt("Ensure full_data_muac() contains a valid 'Strata' column.")
      )
    })

    # =====================================================
    # --- Observer: Quality Validated Checkbox ---
    # =====================================================
    observeEvent(input$quality_validated_muac, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Validation checks passed (dummy mode)."),
          origin = iphra_txt("Quality MUAC: Validation Checkbox")
        )
        }, step = "mod_quality_muac_server/observeEvent_quality_validated_muac/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          if (isTRUE(input$quality_validated_muac)) {
          # session$userData$quality_muac_validated <- TRUE
          iphra_message(
            iphra_txt("MUAC quality report marked as VALIDATED ✅"),
            origin = iphra_txt("Quality MUAC: Validation Checkbox")
          )
        } else {
          # session$userData$quality_muac_validated <- FALSE
          iphra_message(
            iphra_txt("MUAC quality report marked as NOT VALIDATED ❌"),
            origin = iphra_txt("Quality MUAC: Validation Checkbox")
          )
        }

        iphra_message(
          iphra_txt("Core Logic executed: validation state recorded successfully."),
          origin = iphra_txt("Quality MUAC: Validation Checkbox")
        )
        }, step = "mod_quality_muac_server/observeEvent_quality_validated_muac/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("MUAC quality validation toggle processed successfully."),
          origin = iphra_txt("Quality MUAC: Validation Checkbox")
        )
        }, step = "mod_quality_muac_server/observeEvent_quality_validated_muac/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality MUAC: Validation Checkbox"),
      hint = iphra_txt("Check event binding or session state if this toggle fails.")
      )
    })

    # =====================================================
    # --- Filtered Table Outputs ---
    # =====================================================
    filtered_data_muac <- reactive({
      if (is.null(input$select_strata_muac) || input$select_strata_muac == "All") {
        full_data_muac()
      } else {
        subset(full_data_muac(), Strata == input$select_strata_muac)
      }
    })

    output$table_muac_view <- reactable::renderReactable({
      reactable::reactable(
        filtered_data_muac(),
        bordered = TRUE,
        striped = TRUE,
        highlight = TRUE,
        resizable = TRUE,
        pagination = FALSE,
        style = list(height = "450px", overflowY = "auto", width = "100%", fontSize = "11px")
      )
    })

    # =====================================================
    # --- Visualization Logic ---
    # =====================================================
    output$quality_plot_muac <- renderPlot({
      disagg <- input$disaggregation_level_muac
      viz_type <- input$viz_type_muac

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
    # --- Observer: Export MUAC Quality Report ---
    # =====================================================
    observeEvent(input$export_muac_quality, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("User initiated MUAC quality report export."),
          origin = iphra_txt("Quality MUAC: Export")
        )
        }, step = "mod_quality_muac_server/observeEvent_export_muac_quality/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # if (input$quality_validated_muac) { ... export with flag ... }
        iphra_message(
          iphra_txt("Core Logic executed: MUAC report export simulated successfully."),
          origin = iphra_txt("Quality MUAC: Export")
        )
        }, step = "mod_quality_muac_server/observeEvent_export_muac_quality/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("MUAC quality report export observer executed successfully (placeholder)."),
          origin = iphra_txt("Quality MUAC: Export")
        )
        }, step = "mod_quality_muac_server/observeEvent_export_muac_quality/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality MUAC: Export"),
      hint = iphra_txt("Verify that export logic and file paths are correctly configured.")
      )
    })

    # =====================================================
    # --- Observer: Generate MUAC Quality Report ---
    # =====================================================
    observeEvent(input$generate_muac_quality, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Validation checks passed (dummy mode)."),
          origin = iphra_txt("Quality MUAC: Generate Report")
        )
        }, step = "mod_quality_muac_server/observeEvent_generate_muac_quality/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # session$userData$muac_quality_report <- generate_muac_report_data()
        Sys.sleep(0.3)
        iphra_message(
          iphra_txt("Core Logic executed: MUAC quality report generation simulated successfully."),
          origin = iphra_txt("Quality MUAC: Generate Report")
        )
        }, step = "mod_quality_muac_server/observeEvent_generate_muac_quality/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("MUAC quality report generation observer executed successfully (placeholder)."),
          origin = iphra_txt("Quality MUAC: Generate Report")
        )
        }, step = "mod_quality_muac_server/observeEvent_generate_muac_quality/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality MUAC: Generate Report"),
      hint = iphra_txt("Check event binding or reactive computation logic if this fails.")
      )
    })

    # =====================================================
    # --- Observer: Table Disaggregation Selection ---
    # =====================================================
    observeEvent(input$table_muac_selector, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt(paste("User selected MUAC disaggregation table:", input$table_muac_selector)),
          origin = iphra_txt("Quality MUAC: Table Selector")
        )
        }, step = "mod_quality_muac_server/observeEvent_table_muac_selector/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # session$userData$muac_table_selected <- input$table_muac_selector
        iphra_message(
          iphra_txt("Core Logic executed: table selection processed successfully."),
          origin = iphra_txt("Quality MUAC: Table Selector")
        )
        }, step = "mod_quality_muac_server/observeEvent_table_muac_selector/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("MUAC table selector observer executed successfully (placeholder)."),
          origin = iphra_txt("Quality MUAC: Table Selector")
        )
        }, step = "mod_quality_muac_server/observeEvent_table_muac_selector/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality MUAC: Table Selector"),
      hint = iphra_txt("Ensure table selection input is bound correctly in the UI.")
      )
    })

    # =====================================================
    # --- Observer: Strata Selection ---
    # =====================================================
    observeEvent(input$select_strata_muac, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt(paste("User selected MUAC strata:", input$select_strata_muac)),
          origin = iphra_txt("Quality MUAC: Strata Selection")
        )
        }, step = "mod_quality_muac_server/observeEvent_select_strata_muac/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # session$userData$muac_selected_strata <- input$select_strata_muac
        iphra_message(
          iphra_txt("Core Logic executed: strata selection processed successfully."),
          origin = iphra_txt("Quality MUAC: Strata Selection")
        )
        }, step = "mod_quality_muac_server/observeEvent_select_strata_muac/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("MUAC strata selection observer executed successfully (placeholder)."),
          origin = iphra_txt("Quality MUAC: Strata Selection")
        )
        }, step = "mod_quality_muac_server/observeEvent_select_strata_muac/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality MUAC: Strata Selection"),
      hint = iphra_txt("Ensure strata dropdown binding is correctly configured.")
      )
    })

    # =====================================================
    # --- Observer: Disaggregation Level Selection ---
    # =====================================================
    observeEvent(input$disaggregation_level_muac, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt(paste("User selected MUAC disaggregation level:", input$disaggregation_level_muac)),
          origin = iphra_txt("Quality MUAC: Disaggregation Level")
        )
        }, step = "mod_quality_muac_server/observeEvent_disaggregation_level_muac/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # session$userData$muac_disagg_level <- input$disaggregation_level_muac
        iphra_message(
          iphra_txt("Core Logic executed: disaggregation level updated successfully."),
          origin = iphra_txt("Quality MUAC: Disaggregation Level")
        )
        }, step = "mod_quality_muac_server/observeEvent_disaggregation_level_muac/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("MUAC disaggregation level observer executed successfully (placeholder)."),
          origin = iphra_txt("Quality MUAC: Disaggregation Level")
        )
        }, step = "mod_quality_muac_server/observeEvent_disaggregation_level_muac/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality MUAC: Disaggregation Level"),
      hint = iphra_txt("Ensure dropdown binding is active and reactive updates are defined.")
      )
    })

    # =====================================================
    # --- Observer: Visualization Type Selection ---
    # =====================================================
    observeEvent(input$viz_type_muac, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt(paste("User selected MUAC visualization type:", input$viz_type_muac)),
          origin = iphra_txt("Quality MUAC: Visualization Type")
        )
        }, step = "mod_quality_muac_server/observeEvent_viz_type_muac/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # session$userData$muac_viz_type <- input$viz_type_muac
        iphra_message(
          iphra_txt("Core Logic executed: visualization type processed successfully."),
          origin = iphra_txt("Quality MUAC: Visualization Type")
        )
        }, step = "mod_quality_muac_server/observeEvent_viz_type_muac/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("MUAC visualization type observer executed successfully (placeholder)."),
          origin = iphra_txt("Quality MUAC: Visualization Type")
        )
        }, step = "mod_quality_muac_server/observeEvent_viz_type_muac/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality MUAC: Visualization Type"),
      hint = iphra_txt("Ensure visualization dropdown is bound and responsive.")
      )
    })

  })
}

## To be copied in the UI
# mod_quality_muac_ui("quality_muac_1")

## To be copied in the server
# mod_quality_muac_server("quality_muac_1")
