# ────────────────────────────────────────────────────────────────────────────────
# Module: Data Master Status
# ────────────────────────────────────────────────────────────────────────────────
#
# This module displays a summary status table of data import steps.
# It reads from the checkbox_status in the session state to show
# checkmarks or X marks for each data import step.
#
# ────────────────────────────────────────────────────────────────────────────────


#' data_master UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_data_master_ui <- function(id) {
  ns <- NS(id)
  tagList(

    fluidRow(
      column(
        12,
        # --- Status table with collapse toggle ---
        div(
          style = "display: flex; align-items: center; gap: 10px;",
          h4("Data Import Status"),
          actionButton(ns("toggle_status"), "", icon = icon("chevron-down"), 
                      class = "btn-sm btn-default",
                      style = "margin-bottom: 10px;")
        ),
        div(
          id = ns("status_table_container"),
          shiny::uiOutput(ns("status_table"))
        ),
        br(), br(), br()
      )
    )

  )
}

#' data_master Server Functions
#'
#' @noRd
mod_data_master_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    # Reactive expression to get current status
    data_status <- shiny::reactive({
      # Access checkbox status to create reactive dependency
      checkbox_status <- iphra_get_checkbox_status(session)
      data <- checkbox_status$data

      # Create status list from reactive values
      list(
        household_data_imported = isTRUE(data$household_data_imported),
        roster_data_imported = isTRUE(data$roster_data_imported),
        mortality_data_imported = isTRUE(data$mortality_data_imported),
        nutrition_data_imported = isTRUE(data$nutrition_data_imported),
        woman_data_imported = isTRUE(data$woman_data_imported),
        health_data_imported = isTRUE(data$health_data_imported),
        water_data_imported = isTRUE(data$water_data_imported),
        fsl_kii_data_imported = isTRUE(data$fsl_kii_data_imported),
        health_kii_data_imported = isTRUE(data$health_kii_data_imported),
        nut_kii_data_imported = isTRUE(data$nut_kii_data_imported),
        wash_kii_data_imported = isTRUE(data$wash_kii_data_imported),
        community_kii_data_imported = isTRUE(data$community_kii_data_imported),
        community_obs_data_imported = isTRUE(data$community_obs_data_imported),
        healthfacility_obs_data_imported = isTRUE(data$healthfacility_obs_data_imported),
        nutfacility_obs_data_imported = isTRUE(data$nutfacility_obs_data_imported),
        water_obs_data_imported = isTRUE(data$water_obs_data_imported),
        latrine_obs_data_imported = isTRUE(data$latrine_obs_data_imported),
        livelihoods_obs_data_imported = isTRUE(data$livelihoods_obs_data_imported)
      )
    })

    # Render the status table
    output$status_table <- shiny::renderUI({
      status_list <- data_status()
      labels <- data_status_labels()
      
      # Create matrix format: columns are data types, rows are steps
      # Steps: Raw Data Available, Data Validated, Data Standardized
      steps <- c(iphra_txt("Raw Data Available"), iphra_txt("Data Validated"), iphra_txt("Data Standardized"))
      # Track step 1 (Raw Data Available) with imported status
      status_matrix <- build_status_matrix(status_list, labels, steps, step_index = 1)
      
      render_matrix_master_status_table(status_matrix, title = iphra_txt("Data Import Checklist"))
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
# mod_data_master_ui("data_master_1")

## To be copied in the server
# mod_data_master_server("data_master_1")
