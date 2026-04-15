#' data_community_obs UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_data_community_obs_ui <- function(id) {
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
          checkboxInput(ns("community_obs_data_valid"), "Community Observation Data Import Validated/Complete", value = FALSE, width = "auto")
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
          # Main Community Observation Sheet
          # ───────────────────────────────
          tabPanel(
            "Main Community Observation Sheet",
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

#' data_community_obs Server Functions
#'
#' @noRd
mod_data_community_obs_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    # ───────────────────────────────
    # Simulated imported data
    # ───────────────────────────────
    sheet_data <- reactiveVal(list(
      Sheet1 = head(iris)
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
          origin = iphra_txt("Community Observation Module: Import Dataset")
        )
        }, step = "mod_data_community_obs_server/observeEvent_import_btn/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          dummy_data <- data.frame(
          Site = paste0("OBS_", 1:5),
          Observer = sample(c("Team A", "Team B", "Team C"), 5, replace = TRUE),
          Observation = sample(c("Water Point", "Market", "School"), 5, replace = TRUE)
        )

        # --- Future logic: replace with file parsing or import handling ---
        # sheet_data(list(Sheet1 = dummy_data))

        iphra_message(
          iphra_txt("Dummy community observation data generated successfully."),
          origin = iphra_txt("Community Observation Module: Import Dataset")
        )
        }, step = "mod_data_community_obs_server/observeEvent_import_btn/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Import complete — table refreshed in UI."),
          origin = iphra_txt("Community Observation Module: Import Dataset")
        )
        }, step = "mod_data_community_obs_server/observeEvent_import_btn/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Community Observation Module: Import Dataset"),
      hint   = iphra_txt("Verify import logic or reactive updates if UI does not refresh.")
      )
    })

    # ────────────────────────────────────────────────
    # ▶️ RUN DIAGNOSTIC: MAIN COMMUNITY OBS SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$run_diag_1, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Run Diagnostic clicked — Main Community Observation Sheet."),
          origin = iphra_txt("Community Observation Module: Diagnostics")
        )
        }, step = "mod_data_community_obs_server/observeEvent_run_diag_1/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future logic (e.g., run observation-level data quality checks) ---
        iphra_message(
          iphra_txt("Community Observation diagnostic executed successfully (placeholder)."),
          origin = iphra_txt("Community Observation Module: Diagnostics")
        )
        }, step = "mod_data_community_obs_server/observeEvent_run_diag_1/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Diagnostic output displayed in UI for Main Community Observation Sheet."),
          origin = iphra_txt("Community Observation Module: Diagnostics")
        )
        }, step = "mod_data_community_obs_server/observeEvent_run_diag_1/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Community Observation Module: Diagnostics"),
      hint   = iphra_txt("Verify button binding or diagnostic output logic.")
      )
    })

    # ────────────────────────────────────────────────
    # ▶️ REPAIR DATASET: MAIN COMMUNITY OBS SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$repair_1, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Repair Dataset clicked — Main Community Observation Sheet."),
          origin = iphra_txt("Community Observation Module: Repair")
        )
        }, step = "mod_data_community_obs_server/observeEvent_repair_1/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # Trigger the repair maps modal for community_observation using JavaScript
          shinyjs::runjs(sprintf(
            "Shiny.setInputValue('repair_maps_trigger', {dataset: 'community_observation', time: %s});",
            as.numeric(Sys.time()) * 1000
          ))

        iphra_message(
          iphra_txt("Opening repair maps for community_observation dataset."),
          origin = iphra_txt("Community Observation Module: Repair")
        )
        }, step = "mod_data_community_obs_server/observeEvent_repair_1/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Repaired dataset now reflected in Main Community Observation viewer."),
          origin = iphra_txt("Community Observation Module: Repair")
        )
        }, step = "mod_data_community_obs_server/observeEvent_repair_1/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Community Observation Module: Repair"),
      hint   = iphra_txt("Check repair logic or reactive dataset updates.")
      )
    })

    # ────────────────────────────────────────────────
    # ▶️ TOGGLE: Community Observation Data Import Validated
    # ────────────────────────────────────────────────
    observeEvent(input$community_obs_data_valid, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          if (is.null(input$community_obs_data_valid)) {
          iphra_message(
            iphra_txt("Checkbox state is NULL — skipping update."),
            origin = iphra_txt("Community Observation Data Import Validation Toggle")
          )
          return(NULL)
        }
        }, step = "mod_data_community_obs_server/observeEvent_community_obs_data_valid/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          if (isTRUE(input$community_obs_data_valid)) {
          iphra_message(
            iphra_txt("Community Observation data import marked as validated ✅"),
            origin = iphra_txt("Community Observation Data Import Validation Toggle")
          )

          # --- Future logic: mark data as validated ---
          # session$userData$project$set_data_validated("community_obs_data", TRUE)

        } else {
          iphra_message(
            iphra_txt("Community Observation data import marked as not validated ❌"),
            origin = iphra_txt("Community Observation Data Import Validation Toggle")
          )

          # --- Future logic: reset validation flag ---
          # session$userData$project$set_data_validated("community_obs_data", FALSE)
        }
        }, step = "mod_data_community_obs_server/observeEvent_community_obs_data_valid/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Community Observation data validation status updated successfully."),
          origin = iphra_txt("Community Observation Data Import Validation Toggle")
        )
        }, step = "mod_data_community_obs_server/observeEvent_community_obs_data_valid/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Community Observation Data Import Validation Toggle"),
      hint = iphra_txt("Verify checkbox binding or validation flag updates if this fails.")
      )
    })
  })
}

## To be copied in the UI
# mod_data_community_obs_ui("data_community_obs_1")

## To be copied in the server
# mod_data_community_obs_server("data_community_obs_1")
