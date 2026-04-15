# ────────────────────────────────────────────────────────────────────────────────
# Module: Cleaning Log Master Status
# ────────────────────────────────────────────────────────────────────────────────
#
# This module displays a summary status table of data cleaning steps.
# It reads from the checkbox_status in the session state to show
# checkmarks or X marks for each cleaning step.
#
# ────────────────────────────────────────────────────────────────────────────────

#' cleaning_log_master UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_cleaning_log_master_ui <- function(id) {
  ns <- NS(id)
  tagList(

    fluidRow(
      column(
        12,
        actionButton(ns("generate_all"), "Generate All Logs", class = "btn-primary"),
        actionButton(ns("validate_all"), "Validate All Logs", class = "btn-success"),
        actionButton(ns("export_all"), "Export All Logs", class = "btn-warning"),
        br(), br(),
        # --- Status table with collapse toggle ---
        div(
          style = "display: flex; align-items: center; gap: 10px;",
          h4("Cleaning & Deletion Log Status"),
          actionButton(ns("toggle_status"), "", icon = icon("chevron-down"), 
                      class = "btn-sm btn-default",
                      style = "margin-bottom: 10px;")
        ),
        div(
          id = ns("status_table_container"),
          shiny::uiOutput(ns("status_table"))
        ),

        br(),br(),br()

      )
    )

  )
}

#' cleaning_log_master Server Functions
#'
#' @noRd
mod_cleaning_log_master_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    # Reactive expression to get current status
    cleaning_status <- shiny::reactive({
      # Access checkbox status to create reactive dependency
      checkbox_status <- iphra_get_checkbox_status(session)
      cleaning <- checkbox_status$cleaning

      # Create status list from reactive values
      list(
        main_cleaning_complete = isTRUE(cleaning$main_cleaning_complete),
        roster_cleaning_complete = isTRUE(cleaning$roster_cleaning_complete),
        mortality_cleaning_complete = isTRUE(cleaning$mortality_cleaning_complete),
        nutrition_cleaning_complete = isTRUE(cleaning$nutrition_cleaning_complete),
        woman_cleaning_complete = isTRUE(cleaning$woman_cleaning_complete),
        health_cleaning_complete = isTRUE(cleaning$health_cleaning_complete),
        water_cleaning_complete = isTRUE(cleaning$water_cleaning_complete),
        fsl_kii_cleaning_complete = isTRUE(cleaning$fsl_kii_cleaning_complete),
        health_kii_cleaning_complete = isTRUE(cleaning$health_kii_cleaning_complete),
        nut_kii_cleaning_complete = isTRUE(cleaning$nut_kii_cleaning_complete),
        wash_kii_cleaning_complete = isTRUE(cleaning$wash_kii_cleaning_complete),
        community_kii_cleaning_complete = isTRUE(cleaning$community_kii_cleaning_complete),
        community_obs_cleaning_complete = isTRUE(cleaning$community_obs_cleaning_complete),
        healthfacility_obs_cleaning_complete = isTRUE(cleaning$healthfacility_obs_cleaning_complete),
        nutfacility_obs_cleaning_complete = isTRUE(cleaning$nutfacility_obs_cleaning_complete),
        water_obs_cleaning_complete = isTRUE(cleaning$water_obs_cleaning_complete),
        latrine_obs_cleaning_complete = isTRUE(cleaning$latrine_obs_cleaning_complete),
        livelihoods_obs_cleaning_complete = isTRUE(cleaning$livelihoods_obs_cleaning_complete),
        graves_obs_cleaning_complete = isTRUE(cleaning$graves_obs_cleaning_complete)
      )
    })

    # Render the status table
    output$status_table <- shiny::renderUI({
      status_list <- cleaning_status()
      labels <- cleaning_status_labels()
      
      # Create matrix format: columns are data objects, rows are steps
      # Steps: Raw Data Available, Standardized Data Available, Cleaning Log Generated, 
      #        Deletion Log Generated, Cleaning Log Validated, Deletion Log Validated, Clean Data Available
      steps <- c(iphra_txt("Raw Data Available"), iphra_txt("Standardized Data Available"), iphra_txt("Cleaning Log Generated"), 
                 iphra_txt("Deletion Log Generated"), iphra_txt("Cleaning Log Validated"), iphra_txt("Deletion Log Validated"), iphra_txt("Clean Data Available"))
      # Track step 7 (Clean Data Available) with complete status
      status_matrix <- build_status_matrix(status_list, labels, steps, step_index = 7)
      
      render_matrix_master_status_table(status_matrix, title = iphra_txt("Data Cleaning Checklist"))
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

  })
}

## To be copied in the UI
# mod_cleaning_log_master_ui("cleaning_log_master_1")

## To be copied in the server
# mod_cleaning_log_master_server("cleaning_log_master_1")
