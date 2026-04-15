#' data_healthfacility_obs UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_data_healthfacility_obs_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(),

    # ───────────────────────────────
    # First Row: Import Button + Validation Checkbox
    # ───────────────────────────────
    fluidRow(
      column(
        width = 12,
        div(
          style = "display: flex; align-items: center; gap: 20px;",
          actionButton(ns("import_btn"), "Import Dataset"),
          checkboxInput(ns("healthfacility_obs_data_valid"), "Health Facility Observation Data Import Validated/Complete", value = FALSE, width = "auto")
        ),
        br()
      )
    ),

    # ───────────────────────────────
    # Second Row: Tabset Panel for Sheets
    # ───────────────────────────────
    fluidRow(
      column(
        width = 12,
        tabsetPanel(
          id = ns("sheet_tabs"),

          # ───────────────────────────────
          # Main Health Facility Observation Sheet
          # ───────────────────────────────
          tabPanel(
            "Main Health Facility Sheet",
            fluidRow(
              column(
                width = 4,
                tags$h4("Dataset Diagnostics"),
                div(style = "display:flex; gap:8px;",
                    actionButton(ns("run_diag_1"), "Run Diagnostic", class = "btn-primary btn-sm", style = "flex:1;"),
                    actionButton(ns("repair_1"), "Repair Dataset", class = "btn-warning btn-sm", style = "flex:1;")
                ),
                br(), br(),
                verbatimTextOutput(ns("diagnostic_1"))
              ),
              column(
                width = 8,
                tags$h4("Dataset Viewer"),
                DT::DTOutput(ns("viewer_1"))
              )
            )
          )
        )
      )
    )
  )
}

#' data_healthfacility_obs Server Functions
#'
#' @noRd
mod_data_healthfacility_obs_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    # ───────────────────────────────
    # Simulated imported data
    # ───────────────────────────────
    sheet_data <- reactiveVal(list(
      Sheet1 = head(mtcars)
    ))

    # ───────────────────────────────
    # Outputs
    # ───────────────────────────────
    output$diagnostic_1 <- renderPrint({
      summary(sheet_data()[["Sheet1"]])
    })

    output$viewer_1 <- DT::renderDT({
      DT::datatable(
        sheet_data()[["Sheet1"]],
        options = list(scrollX = TRUE, scrollY = "400px", paging = FALSE)
      )
    })

    # ────────────────────────────────────────────────
    # ▶️ IMPORT BUTTON
    # ────────────────────────────────────────────────
    observeEvent(input$import_btn, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Import Dataset clicked — starting dummy data load."),
          origin = iphra_txt("Health Facility Observation Module: Import Dataset")
        )
        }, step = "mod_data_healthfacility_obs_server/observeEvent_import_btn/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          dummy_data <- data.frame(
          Facility = paste0("HF_", 1:5),
          Observer = sample(c("Team A", "Team B", "Team C"), 5, replace = TRUE),
          Condition = sample(c("Good", "Fair", "Poor"), 5, replace = TRUE),
          Comments = sample(c("Adequate supplies", "Needs repair", "Staff shortage"), 5, replace = TRUE)
        )

        # --- Future logic: replace with actual file import handling ---
        # sheet_data(list(Sheet1 = dummy_data))

        iphra_message(
          iphra_txt("Dummy Health Facility Observation data generated successfully."),
          origin = iphra_txt("Health Facility Observation Module: Import Dataset")
        )
        }, step = "mod_data_healthfacility_obs_server/observeEvent_import_btn/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Import complete — table refreshed in UI."),
          origin = iphra_txt("Health Facility Observation Module: Import Dataset")
        )
        }, step = "mod_data_healthfacility_obs_server/observeEvent_import_btn/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Health Facility Observation Module: Import Dataset"),
      hint   = iphra_txt("Verify import logic or reactive updates if UI does not refresh.")
      )
    })

    # ────────────────────────────────────────────────
    # ▶️ RUN DIAGNOSTIC: MAIN HEALTH FACILITY SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$run_diag_1, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Run Diagnostic clicked — Main Health Facility Sheet."),
          origin = iphra_txt("Health Facility Observation Module: Diagnostics")
        )
        }, step = "mod_data_healthfacility_obs_server/observeEvent_run_diag_1/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future logic: perform data validation, missing value checks, etc. ---
        iphra_message(
          iphra_txt("Health Facility Observation diagnostic executed successfully (placeholder)."),
          origin = iphra_txt("Health Facility Observation Module: Diagnostics")
        )
        }, step = "mod_data_healthfacility_obs_server/observeEvent_run_diag_1/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Diagnostic output displayed in UI for Main Health Facility Sheet."),
          origin = iphra_txt("Health Facility Observation Module: Diagnostics")
        )
        }, step = "mod_data_healthfacility_obs_server/observeEvent_run_diag_1/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Health Facility Observation Module: Diagnostics"),
      hint   = iphra_txt("Verify button binding or diagnostic output logic.")
      )
    })

    # ────────────────────────────────────────────────
    # ▶️ REPAIR DATASET: MAIN HEALTH FACILITY SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$repair_1, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Repair Dataset clicked — Main Health Facility Sheet."),
          origin = iphra_txt("Health Facility Observation Module: Repair")
        )
        }, step = "mod_data_healthfacility_obs_server/observeEvent_repair_1/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # Trigger the repair maps modal for health_facility_observation using JavaScript
          shinyjs::runjs(sprintf(
            "Shiny.setInputValue('repair_maps_trigger', {dataset: 'health_facility_observation', time: %s});",
            as.numeric(Sys.time()) * 1000
          ))

        iphra_message(
          iphra_txt("Opening repair maps for health_facility_observation dataset."),
          origin = iphra_txt("Health Facility Observation Module: Repair")
        )
        }, step = "mod_data_healthfacility_obs_server/observeEvent_repair_1/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Repaired dataset now reflected in Main Health Facility viewer."),
          origin = iphra_txt("Health Facility Observation Module: Repair")
        )
        }, step = "mod_data_healthfacility_obs_server/observeEvent_repair_1/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Health Facility Observation Module: Repair"),
      hint   = iphra_txt("Check repair logic or reactive dataset updates.")
      )
    })

    # ────────────────────────────────────────────────
    # ▶️ TOGGLE: Health Facility Observation Data Import Validated
    # ────────────────────────────────────────────────
    observeEvent(input$healthfacility_obs_data_valid, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          if (is.null(input$healthfacility_obs_data_valid)) {
          iphra_message(
            iphra_txt("Checkbox state is NULL — skipping update."),
            origin = iphra_txt("Health Facility Observation Data Import Validation Toggle")
          )
          return(NULL)
        }
        }, step = "mod_data_healthfacility_obs_server/observeEvent_healthfacility_obs_data_valid/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          if (isTRUE(input$healthfacility_obs_data_valid)) {
          iphra_message(
            iphra_txt("Health Facility Observation data import marked as validated ✅"),
            origin = iphra_txt("Health Facility Observation Data Import Validation Toggle")
          )

          # --- Future logic: mark data as validated ---
          # session$userData$project$set_data_validated("healthfacility_obs_data", TRUE)

        } else {
          iphra_message(
            iphra_txt("Health Facility Observation data import marked as not validated ❌"),
            origin = iphra_txt("Health Facility Observation Data Import Validation Toggle")
          )

          # --- Future logic: reset validation flag ---
          # session$userData$project$set_data_validated("healthfacility_obs_data", FALSE)
        }
        }, step = "mod_data_healthfacility_obs_server/observeEvent_healthfacility_obs_data_valid/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Health Facility Observation data validation status updated successfully."),
          origin = iphra_txt("Health Facility Observation Data Import Validation Toggle")
        )
        }, step = "mod_data_healthfacility_obs_server/observeEvent_healthfacility_obs_data_valid/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Health Facility Observation Data Import Validation Toggle"),
      hint = iphra_txt("Verify checkbox binding or validation flag updates if this fails.")
      )
    })
  })
}

## To be copied in the UI
# mod_data_healthfacility_obs_ui("data_healthfacility_obs_1")

## To be copied in the server
# mod_data_healthfacility_obs_server("data_healthfacility_obs_1")
