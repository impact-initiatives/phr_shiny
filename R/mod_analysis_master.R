# ────────────────────────────────────────────────────────────────────────────────
# Module: Analysis Master Status
# ────────────────────────────────────────────────────────────────────────────────
#
# This module displays a summary status table of analysis steps.
# It reads from the checkbox_status in the session state to show
# checkmarks or X marks for each analysis step.
#
# ────────────────────────────────────────────────────────────────────────────────

#' analysis_master UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_analysis_master_ui <- function(id) {
  ns <- NS(id)
  tagList(

    fluidRow(
      column(
        12,
        # --- Flex container for radio buttons + buttons ---
        div(
          style = "display: flex; align-items: center; gap: 10px; flex-wrap: wrap;",

          # --- Radio buttons for Weighted vs Unweighted ---
          radioButtons(
            ns("weight_option"),
            label = NULL,
            choices = c("Weighted", "Unweighted"),
            selected = "Weighted",
            inline = TRUE,
            width = "auto"
          ),

          # --- Action buttons ---
          actionButton(ns("generate_weights"), "Generate Survey Weights", class = "btn-success"),
          actionButton(ns("generate_analysis"), "Generate All Analyses", class = "btn-primary"),
          actionButton(ns("export_analysis"), "Export All Analyses", class = "btn-warning")
        ),
        br(),
        # --- Status table with collapse toggle ---
        div(
          style = "display: flex; align-items: center; gap: 10px;",
          h4("Analysis Status"),
          actionButton(ns("toggle_status"), "", icon = icon("chevron-down"), 
                      class = "btn-sm btn-default",
                      style = "margin-bottom: 10px;")
        ),
        div(
          id = ns("status_table_container"),
          shiny::uiOutput(ns("status_table"))
        ),
      )
    ),
    br()

  )
}

#' analysis_master Server Functions
#'
#' @noRd
mod_analysis_master_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    # ---- Disable / enable weights button based on radio selection ----
    observe({
      if (input$weight_option == "Unweighted") {
        shinyjs::disable("generate_weights")
      } else {
        shinyjs::enable("generate_weights")
      }
    })

    # ---- Toggle status table visibility ----
    status_table_visible <- reactiveVal(TRUE)
    
    observeEvent(input$toggle_status, {
      current_state <- status_table_visible()
      status_table_visible(!current_state)
      
      if (!current_state) {
        shinyjs::show("status_table_container")
        shinyjs::html("toggle_status", html = '<i class="fa fa-chevron-down"></i>')
      } else {
        shinyjs::hide("status_table_container")
        shinyjs::html("toggle_status", html = '<i class="fa fa-chevron-right"></i>')
      }
    })

     # Reactive expression to get current status
    analysis_status <- shiny::reactive({
      # Access checkbox status to create reactive dependency
      checkbox_status <- iphra_get_checkbox_status(session)
      analysis <- checkbox_status$analysis

      # Create status list from reactive values
      list(
        demographics_analysis_complete = isTRUE(analysis$demographics_analysis_complete),
        nutrition_analysis_complete = isTRUE(analysis$nutrition_analysis_complete),
        muac_analysis_complete = isTRUE(analysis$muac_analysis_complete),
        mortality_analysis_complete = isTRUE(analysis$mortality_analysis_complete),
        health_analysis_complete = isTRUE(analysis$health_analysis_complete),
        fsl_analysis_complete = isTRUE(analysis$fsl_analysis_complete),
        wash_analysis_complete = isTRUE(analysis$wash_analysis_complete),
        other_analysis_complete = isTRUE(analysis$other_analysis_complete),
        summary_analysis_complete = isTRUE(analysis$summary_analysis_complete)
      )
    })

    # Render the status table
    output$status_table <- shiny::renderUI({
      status_list <- analysis_status()
      labels <- analysis_status_labels()
      
      # Create matrix format: columns are analysis types, rows are steps
      # Steps: Clean Data Available, Quant DAP Available, Quant DAP Validated, 
      #        Weights Generated, Results Table Produced, Graphics Produced
      steps <- c(iphra_txt("Clean Data Available"), iphra_txt("Quant DAP Available"), iphra_txt("Quant DAP Validated"), 
                 iphra_txt("Weights Generated"), iphra_txt("Results Table Produced"), iphra_txt("Graphics Produced"))
      # Track step 6 (Graphics Produced) with complete status
      status_matrix <- build_status_matrix(status_list, labels, steps, step_index = 6)
      
      render_matrix_master_status_table(status_matrix, title = iphra_txt("Analysis Checklist"))
    })

    # =====================================================
    # --- Observer: Weight Option Radio Buttons ---
    # =====================================================
    observeEvent(input$weight_option, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt(paste("User selected weight option:", input$weight_option)),
          origin = iphra_txt("Analysis Master: Weight Option Radio")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_master_server/observeEvent_weight_option/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        # --- Future: record selection in session state ---
        # session$userData$analysis_master$weight_option <- input$weight_option

        iphra_message(
          iphra_txt("Core Logic executed: Weight option recorded successfully."),
          origin = iphra_txt("Analysis Master: Weight Option Radio")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_master_server/observeEvent_weight_option/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Weight option radio observer executed successfully."),
          origin = iphra_txt("Analysis Master: Weight Option Radio")
        )
        }, step = "mod_analysis_master_server/observeEvent_weight_option/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Master: Weight Option Radio"),
      hint = iphra_txt("Ensure radio buttons are correctly bound to input ID.")
      )
    })


    # =====================================================
    # --- Observer: Generate Survey Weights Button ---
    # =====================================================
    observeEvent(input$generate_weights, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("User initiated WASH weight generation."),
          origin = iphra_txt("Analysis Master: Generate Weights")
        )

        # --- Check that Weighted option is selected ---
        if (input$weight_option != "Weighted") {
          iphra_warning(
            iphra_txt("Weights can only be generated when 'Weighted' is selected."),
            origin = iphra_txt("Analysis Master: Generate Weights")
          )
          return(NULL)
        }

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_master_server/observeEvent_generate_weights/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.3)

        # --- Future: generate survey weights and cache results ---
        # session$userData$analysis_master$weights <- generate_survey_weights()

        iphra_message(
          iphra_txt("Core Logic executed: Survey weight generation simulated successfully."),
          origin = iphra_txt("Analysis Master: Generate Weights")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_master_server/observeEvent_generate_weights/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("Generate weights observer executed successfully (placeholder)."),
          origin = iphra_txt("Analysis Master: Generate Weights")
        )
        }, step = "mod_analysis_master_server/observeEvent_generate_weights/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Master: Generate Weights"),
      hint = iphra_txt("Check event binding or reactive computation logic if this fails.")
      )
    })


    # =====================================================
    # --- Observer: Generate All Analyses Button ---
    # =====================================================
    observeEvent(input$generate_analysis, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("User initiated generation of all analyses."),
          origin = iphra_txt("Analysis Master: Generate All Analyses")
        )

        # --- Future validation example ---
        # if (is.null(session$userData$analysis_master$weights)) stop("Weights not yet generated.")

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_master_server/observeEvent_generate_analysis/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.5)

        # --- Future: run all analysis modules sequentially ---
        # session$userData$analysis_master$all_analysis <- run_all_analysis()

        iphra_message(
          iphra_txt("Core Logic executed: All analyses generation simulated successfully."),
          origin = iphra_txt("Analysis Master: Generate All Analyses")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_master_server/observeEvent_generate_analysis/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("All analyses generation observer executed successfully (placeholder)."),
          origin = iphra_txt("Analysis Master: Generate All Analyses")
        )
        }, step = "mod_analysis_master_server/observeEvent_generate_analysis/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Master: Generate All Analyses"),
      hint = iphra_txt("Check event binding or module integration if this fails.")
      )
    })


    # =====================================================
    # --- Observer: Export All Analyses Button ---
    # =====================================================
    observeEvent(input$export_analysis, {
      iphra_try({

        # ────────────────────────────────────────────────
        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("User initiated export of all analyses."),
          origin = iphra_txt("Analysis Master: Export All Analyses")
        )

        # --- Future validation example ---
        # if (is.null(session$userData$analysis_master$all_analysis)) stop("No analyses found for export.")

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_master_server/observeEvent_export_analysis/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        Sys.sleep(0.5)

        # --- Future: export all analysis results to files ---
        # export_all_analyses(session$userData$analysis_master$all_analysis)

        iphra_message(
          iphra_txt("Core Logic executed: All analyses export simulated successfully."),
          origin = iphra_txt("Analysis Master: Export All Analyses")
        )

        # ────────────────────────────────────────────────
        }, step = "mod_analysis_master_server/observeEvent_export_analysis/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # ────────────────────────────────────────────────
        iphra_message(
          iphra_txt("All analyses export observer executed successfully (placeholder)."),
          origin = iphra_txt("Analysis Master: Export All Analyses")
        )
        }, step = "mod_analysis_master_server/observeEvent_export_analysis/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Analysis Master: Export All Analyses"),
      hint = iphra_txt("Verify export logic and output paths are correctly configured.")
      )
    })

  })
}
## To be copied in the UI
# mod_analysis_master_ui("analysis_master_1")

## To be copied in the server
# mod_analysis_master_server("analysis_master_1")

