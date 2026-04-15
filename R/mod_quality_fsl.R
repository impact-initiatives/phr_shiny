#' quality_fsl UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_quality_fsl_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(),

    # --- Row 1: Main Action Buttons + Checkbox ---
    fluidRow(
      column(
        width = 12,
        div(
          style = "display: flex; align-items: center; gap: 12px;",

          # Generate FSL Quality Report
          actionButton(
            ns("generate_fsl_quality"),
            "Generate FSL Quality Report",
            class = "btn-primary"
          ),

          # Export FSL Quality Report
          actionButton(
            ns("export_fsl_quality"),
            "Export FSL Quality Report",
            class = "btn-warning"
          ),

          # ✅ Inline checkbox aligned with buttons
          tags$div(
            style = "display: flex; align-items: center; margin-top: 3px;",
            tags$input(
              id = ns("quality_validated_fsl"),
              type = "checkbox",
              style = "margin-right: 6px;"
            ),
            tags$label(
              `for` = ns("quality_validated_fsl"),
              "Quality Validated",
              style = "margin-bottom: 0; font-weight: normal;"
            )
          )
        )
      )
    ),

    br(),

    # --- Row 2: Table + Visualization ---
    fluidRow(

      # Column 1: Table Viewer
      column(
        width = 6,
        h4("FSL Quality Table Viewer"),
        fluidRow(
          column(
            width = 6,
            selectInput(
              ns("table_fsl_selector"),
              label = "Choose Disaggregation:",
              choices = c("FSL Table 1", "FSL Table 2", "FSL Table 3"),
              selected = "FSL Table 1"
            )
          ),
          column(
            width = 6,
            selectInput(
              ns("select_strata_fsl"),
              label = "Select Strata:",
              choices = NULL
            )
          )
        ),
        br(),
        reactable::reactableOutput(ns("table_fsl_view"))
      ),

      # Column 2: Visualization
      column(
        width = 6,
        h4("FSL Quality Visualization"),
        fluidRow(
          column(
            width = 6,
            selectInput(
              ns("disaggregation_level_fsl"),
              label = "Select Disaggregation Level:",
              choices = c("National", "Regional", "District")
            )
          ),
          column(
            width = 6,
            selectInput(
              ns("viz_type_fsl"),
              label = "Visualization Type:",
              choices = c("Bar Plot", "Line Plot", "Heatmap")
            )
          )
        ),
        plotOutput(ns("quality_plot_fsl"), height = "400px")
      )
    )
  )
}

#' quality_fsl Server Functions
#'
#' @noRd
mod_quality_fsl_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    # =====================================================
    # --- Expanded Dummy Data (50 rows × 10 columns) ---
    # =====================================================
    full_data_fsl <- reactive({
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
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Updating FSL strata selector options."),
          origin = iphra_txt("Quality FSL: Strata Selector Update")
        )

        strata_fsl <- unique(full_data_fsl()$Strata)
        if (length(strata_fsl) == 0) return(NULL)
        }, step = "mod_quality_fsl_server/observe/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          updateSelectInput(session, "select_strata_fsl",
                          choices = c("All", strata_fsl),
                          selected = "All")

        iphra_message(
          iphra_txt("Core Logic executed: strata input updated successfully."),
          origin = iphra_txt("Quality FSL: Strata Selector Update")
        )
        }, step = "mod_quality_fsl_server/observe/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("FSL strata selector observer completed successfully."),
          origin = iphra_txt("Quality FSL: Strata Selector Update")
        )
        }, step = "mod_quality_fsl_server/observe/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality FSL: Strata Selector Update"),
      hint = iphra_txt("Ensure full_data_fsl() contains a valid 'Strata' column.")
      )
    })

    # =====================================================
    # --- Observer: Quality Validated Checkbox ---
    # =====================================================
    observeEvent(input$quality_validated_fsl, {
      iphra_try({
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Validation checks passed (dummy mode)."),
          origin = iphra_txt("Quality FSL: Validation Checkbox")
        )
        }, step = "mod_quality_fsl_server/observeEvent_quality_validated_fsl/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          if (isTRUE(input$quality_validated_fsl)) {
          iphra_message(
            iphra_txt("FSL quality report marked as VALIDATED ✅"),
            origin = iphra_txt("Quality FSL: Validation Checkbox")
          )
        } else {
          iphra_message(
            iphra_txt("FSL quality report marked as NOT VALIDATED ❌"),
            origin = iphra_txt("Quality FSL: Validation Checkbox")
          )
        }

        iphra_message(
          iphra_txt("Core Logic executed: validation state recorded successfully."),
          origin = iphra_txt("Quality FSL: Validation Checkbox")
        )
        }, step = "mod_quality_fsl_server/observeEvent_quality_validated_fsl/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("FSL quality validation toggle processed successfully."),
          origin = iphra_txt("Quality FSL: Validation Checkbox")
        )
        }, step = "mod_quality_fsl_server/observeEvent_quality_validated_fsl/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality FSL: Validation Checkbox"),
      hint = iphra_txt("Check event binding or session state if this toggle fails.")
      )
    })

    # =====================================================
    # --- Filtered Table Outputs ---
    # =====================================================
    filtered_data_fsl <- reactive({
      if (is.null(input$select_strata_fsl) || input$select_strata_fsl == "All") {
        full_data_fsl()
      } else {
        subset(full_data_fsl(), Strata == input$select_strata_fsl)
      }
    })

    output$table_fsl_view <- reactable::renderReactable({
      reactable::reactable(
        filtered_data_fsl(),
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
    output$quality_plot_fsl <- renderPlot({
      disagg <- input$disaggregation_level_fsl
      viz_type <- input$viz_type_fsl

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
    # --- Observer: Export FSL Quality Report ---
    # =====================================================
    observeEvent(input$export_fsl_quality, {
      iphra_try({
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("User initiated FSL quality report export."),
          origin = iphra_txt("Quality FSL: Export")
        )
        }, step = "mod_quality_fsl_server/observeEvent_export_fsl_quality/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Core Logic executed: FSL report export simulated successfully."),
          origin = iphra_txt("Quality FSL: Export")
        )
        }, step = "mod_quality_fsl_server/observeEvent_export_fsl_quality/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("FSL quality report export observer executed successfully (placeholder)."),
          origin = iphra_txt("Quality FSL: Export")
        )
        }, step = "mod_quality_fsl_server/observeEvent_export_fsl_quality/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality FSL: Export"),
      hint = iphra_txt("Verify that export logic and file paths are correctly configured.")
      )
    })

    # =====================================================
    # --- Observer: Generate FSL Quality Report ---
    # =====================================================
    observeEvent(input$generate_fsl_quality, {
      iphra_try({
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Validation checks passed (dummy mode)."),
          origin = iphra_txt("Quality FSL: Generate Report")
        )
        }, step = "mod_quality_fsl_server/observeEvent_generate_fsl_quality/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          Sys.sleep(0.3)
        iphra_message(
          iphra_txt("Core Logic executed: FSL quality report generation simulated successfully."),
          origin = iphra_txt("Quality FSL: Generate Report")
        )
        }, step = "mod_quality_fsl_server/observeEvent_generate_fsl_quality/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("FSL report generation observer executed successfully (placeholder)."),
          origin = iphra_txt("Quality FSL: Generate Report")
        )
        }, step = "mod_quality_fsl_server/observeEvent_generate_fsl_quality/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality FSL: Generate Report"),
      hint = iphra_txt("Check event binding or reactive computation logic if this fails.")
      )
    })

    # =====================================================
    # --- Observer: Table Disaggregation Selection ---
    # =====================================================
    observeEvent(input$table_fsl_selector, {
      iphra_try({
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt(paste("User selected FSL table:", input$table_fsl_selector)),
          origin = iphra_txt("Quality FSL: Table Selector")
        )
        }, step = "mod_quality_fsl_server/observeEvent_table_fsl_selector/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Core Logic executed: table selection processed successfully."),
          origin = iphra_txt("Quality FSL: Table Selector")
        )
        }, step = "mod_quality_fsl_server/observeEvent_table_fsl_selector/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("FSL table selector observer executed successfully (placeholder)."),
          origin = iphra_txt("Quality FSL: Table Selector")
        )
        }, step = "mod_quality_fsl_server/observeEvent_table_fsl_selector/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality FSL: Table Selector"),
      hint = iphra_txt("Ensure table selection input is bound correctly in the UI.")
      )
    })

    # =====================================================
    # --- Observer: Strata Selection ---
    # =====================================================
    observeEvent(input$select_strata_fsl, {
      iphra_try({
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt(paste("User selected FSL strata:", input$select_strata_fsl)),
          origin = iphra_txt("Quality FSL: Strata Selection")
        )
        }, step = "mod_quality_fsl_server/observeEvent_select_strata_fsl/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Core Logic executed: strata selection processed successfully."),
          origin = iphra_txt("Quality FSL: Strata Selection")
        )
        }, step = "mod_quality_fsl_server/observeEvent_select_strata_fsl/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("FSL strata selection observer executed successfully (placeholder)."),
          origin = iphra_txt("Quality FSL: Strata Selection")
        )
        }, step = "mod_quality_fsl_server/observeEvent_select_strata_fsl/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality FSL: Strata Selection"),
      hint = iphra_txt("Ensure strata dropdown binding is correctly configured.")
      )
    })

    # =====================================================
    # --- Observer: Disaggregation Level Selection ---
    # =====================================================
    observeEvent(input$disaggregation_level_fsl, {
      iphra_try({
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt(paste("User selected FSL disaggregation level:", input$disaggregation_level_fsl)),
          origin = iphra_txt("Quality FSL: Disaggregation Level")
        )
        }, step = "mod_quality_fsl_server/observeEvent_disaggregation_level_fsl/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Core Logic executed: disaggregation level updated successfully."),
          origin = iphra_txt("Quality FSL: Disaggregation Level")
        )
        }, step = "mod_quality_fsl_server/observeEvent_disaggregation_level_fsl/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("FSL disaggregation level observer executed successfully (placeholder)."),
          origin = iphra_txt("Quality FSL: Disaggregation Level")
        )
        }, step = "mod_quality_fsl_server/observeEvent_disaggregation_level_fsl/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality FSL: Disaggregation Level"),
      hint = iphra_txt("Ensure dropdown binding is active and reactive updates are defined.")
      )
    })

    # =====================================================
    # --- Observer: Visualization Type Selection ---
    # =====================================================
    observeEvent(input$viz_type_fsl, {
      iphra_try({
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt(paste("User selected FSL visualization type:", input$viz_type_fsl)),
          origin = iphra_txt("Quality FSL: Visualization Type")
        )
        }, step = "mod_quality_fsl_server/observeEvent_viz_type_fsl/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Core Logic executed: visualization type processed successfully."),
          origin = iphra_txt("Quality FSL: Visualization Type")
        )
        }, step = "mod_quality_fsl_server/observeEvent_viz_type_fsl/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("FSL visualization type observer executed successfully (placeholder)."),
          origin = iphra_txt("Quality FSL: Visualization Type")
        )
        }, step = "mod_quality_fsl_server/observeEvent_viz_type_fsl/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Quality FSL: Visualization Type"),
      hint = iphra_txt("Ensure visualization dropdown is bound and responsive.")
      )
    })

  })
}

## To be copied in the UI
# mod_quality_fsl_ui("quality_fsl_1")

## To be copied in the server
# mod_quality_fsl_server("quality_fsl_1")
