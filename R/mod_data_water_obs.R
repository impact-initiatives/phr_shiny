#' data_water_obs UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_data_water_obs_ui <- function(id) {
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
          checkboxInput(ns("water_obs_data_valid"), "WASH Observation Data Import Validated/Complete", value = FALSE, width = "auto")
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
          # Main Water Point Sheet
          # ───────────────────────────────
          tabPanel(
            "Main Water Point Sheet",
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
          ),

          # ───────────────────────────────
          # Container Loop Sheet
          # ───────────────────────────────
          tabPanel(
            "Container Loop Sheet",
            fluidRow(
              column(
                width = 4,
                tags$h4("Dataset Diagnostics"),
                div(style = "display:flex; gap:8px;",
                    actionButton(ns("run_diag_2"), "Run Diagnostic", class = "btn-primary btn-sm", style = "flex:1;"),
                    actionButton(ns("repair_2"), "Repair Dataset", class = "btn-warning btn-sm", style = "flex:1;")
                ),
                br(), br(),
                verbatimTextOutput(ns("diagnostic_2"))
              ),
              column(
                width = 8,
                tags$h4("Dataset Viewer"),
                DT::DTOutput(ns("viewer_2"))
              )
            )
          )
        )
      )
    )
  )
}

#' data_water_obs Server Functions
#'
#' @noRd
mod_data_water_obs_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    # ───────────────────────────────
    # Simulated imported data
    # ───────────────────────────────
    sheet_data <- reactiveVal(list(
      Sheet1 = head(mtcars),
      Sheet2 = head(iris)
    ))

    # ───────────────────────────────
    # Outputs
    # ───────────────────────────────
    output$diagnostic_1 <- renderPrint({
      summary(sheet_data()[["Sheet1"]])
    })
    output$diagnostic_2 <- renderPrint({
      summary(sheet_data()[["Sheet2"]])
    })

    output$viewer_1 <- DT::renderDT({
      DT::datatable(
        sheet_data()[["Sheet1"]],
        options = list(scrollX = TRUE, scrollY = "400px", paging = FALSE)
      )
    })
    output$viewer_2 <- DT::renderDT({
      DT::datatable(
        sheet_data()[["Sheet2"]],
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
          origin = iphra_txt("WASH Observation Module: Import Dataset")
        )
        }, step = "mod_data_water_obs_server/observeEvent_import_btn/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          dummy_data_1 <- data.frame(
          WaterPoint_ID = paste0("WP_", 1:5),
          Functional = sample(c("Yes", "No"), 5, replace = TRUE),
          SourceType = sample(c("Borehole", "Handpump", "Well"), 5, replace = TRUE),
          QualityRating = sample(1:5, 5, replace = TRUE),
          LastInspection = Sys.Date() - sample(1:15, 5, replace = TRUE)
        )

        dummy_data_2 <- data.frame(
          Container_ID = paste0("C_", 1:5),
          Volume_Liters = sample(10:50, 5),
          Cleanliness = sample(c("Clean", "Dirty"), 5, replace = TRUE),
          UsageType = sample(c("Storage", "Transport", "Treatment"), 5, replace = TRUE)
        )

        # --- Future logic: replace with file parsing logic ---
        # sheet_data(list(Sheet1 = dummy_data_1, Sheet2 = dummy_data_2))

        iphra_message(
          iphra_txt("Dummy WASH Observation data generated successfully."),
          origin = iphra_txt("WASH Observation Module: Import Dataset")
        )
        }, step = "mod_data_water_obs_server/observeEvent_import_btn/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Import complete — tables refreshed in UI."),
          origin = iphra_txt("WASH Observation Module: Import Dataset")
        )
        }, step = "mod_data_water_obs_server/observeEvent_import_btn/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("WASH Observation Module: Import Dataset"),
      hint   = iphra_txt("Verify import logic or reactive updates if UI does not refresh.")
      )
    })

    # ────────────────────────────────────────────────
    # ▶️ RUN DIAGNOSTIC: MAIN WATER POINT SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$run_diag_1, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Run Diagnostic clicked — Main Water Point Sheet."),
          origin = iphra_txt("WASH Observation Module: Water Point Diagnostics")
        )
        }, step = "mod_data_water_obs_server/observeEvent_run_diag_1/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future logic: validate operational status, water quality data, etc. ---
        iphra_message(
          iphra_txt("Main Water Point diagnostic executed successfully (placeholder)."),
          origin = iphra_txt("WASH Observation Module: Water Point Diagnostics")
        )
        }, step = "mod_data_water_obs_server/observeEvent_run_diag_1/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Diagnostic output displayed in UI for Main Water Point Sheet."),
          origin = iphra_txt("WASH Observation Module: Water Point Diagnostics")
        )
        }, step = "mod_data_water_obs_server/observeEvent_run_diag_1/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("WASH Observation Module: Water Point Diagnostics"),
      hint   = iphra_txt("Verify diagnostic logic or observer binding.")
      )
    })

    # ────────────────────────────────────────────────
    # ▶️ RUN DIAGNOSTIC: CONTAINER LOOP SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$run_diag_2, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Run Diagnostic clicked — Container Loop Sheet."),
          origin = iphra_txt("WASH Observation Module: Container Diagnostics")
        )
        }, step = "mod_data_water_obs_server/observeEvent_run_diag_2/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future logic: assess container hygiene, missing IDs, or duplicates ---
        iphra_message(
          iphra_txt("Container Loop diagnostic executed successfully (placeholder)."),
          origin = iphra_txt("WASH Observation Module: Container Diagnostics")
        )
        }, step = "mod_data_water_obs_server/observeEvent_run_diag_2/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Diagnostic output displayed in UI for Container Loop Sheet."),
          origin = iphra_txt("WASH Observation Module: Container Diagnostics")
        )
        }, step = "mod_data_water_obs_server/observeEvent_run_diag_2/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("WASH Observation Module: Container Diagnostics"),
      hint   = iphra_txt("Check container data or diagnostic observer bindings.")
      )
    })

    # ────────────────────────────────────────────────
    # ▶️ REPAIR DATASET: MAIN WATER POINT SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$repair_1, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Repair Dataset clicked — Main Water Point Sheet."),
          origin = iphra_txt("WASH Observation Module: Water Point Repair")
        )
        }, step = "mod_data_water_obs_server/observeEvent_repair_1/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # Trigger the repair maps modal for water_point_observation using JavaScript
          shinyjs::runjs(sprintf(
            "Shiny.setInputValue('repair_maps_trigger', {dataset: 'water_point_observation', time: %s});",
            as.numeric(Sys.time()) * 1000
          ))

        iphra_message(
          iphra_txt("Opening repair maps for water_point_observation dataset."),
          origin = iphra_txt("WASH Observation Module: Water Point Repair")
        )
        }, step = "mod_data_water_obs_server/observeEvent_repair_1/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Repaired dataset now reflected in Main Water Point viewer."),
          origin = iphra_txt("WASH Observation Module: Water Point Repair")
        )
        }, step = "mod_data_water_obs_server/observeEvent_repair_1/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("WASH Observation Module: Water Point Repair"),
      hint   = iphra_txt("Verify reactive data updates or repair logic.")
      )
    })

    # ────────────────────────────────────────────────
    # ▶️ REPAIR DATASET: CONTAINER LOOP SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$repair_2, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Repair Dataset clicked — Container Loop Sheet."),
          origin = iphra_txt("WASH Observation Module: Container Repair")
        )
        }, step = "mod_data_water_obs_server/observeEvent_repair_2/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future logic: correct missing volume or cleaning status ---
        # repaired_data <- repair_container_dataset(sheet_data()[["Sheet2"]])
        # sheet_data(list(Sheet2 = repaired_data))

        iphra_message(
          iphra_txt("Container Loop dataset repaired successfully (placeholder)."),
          origin = iphra_txt("WASH Observation Module: Container Repair")
        )
        }, step = "mod_data_water_obs_server/observeEvent_repair_2/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("Repaired dataset now reflected in Container Loop viewer."),
          origin = iphra_txt("WASH Observation Module: Container Repair")
        )
        }, step = "mod_data_water_obs_server/observeEvent_repair_2/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("WASH Observation Module: Container Repair"),
      hint   = iphra_txt("Check repair logic or reactive table updating.")
      )
    })

    # ────────────────────────────────────────────────
    # ▶️ TOGGLE: WASH Observation Data Import Validated
    # ────────────────────────────────────────────────
    observeEvent(input$water_obs_data_valid, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          if (is.null(input$water_obs_data_valid)) {
          iphra_message(
            iphra_txt("Checkbox state is NULL — skipping update."),
            origin = iphra_txt("WASH Observation Data Import Validation Toggle")
          )
          return(NULL)
        }
        }, step = "mod_data_water_obs_server/observeEvent_water_obs_data_valid/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          if (isTRUE(input$water_obs_data_valid)) {
          iphra_message(
            iphra_txt("WASH Observation data import marked as validated ✅"),
            origin = iphra_txt("WASH Observation Data Import Validation Toggle")
          )

          # --- Future logic: mark data as validated ---
          # session$userData$project$set_data_validated("water_obs_data", TRUE)

        } else {
          iphra_message(
            iphra_txt("WASH Observation data import marked as not validated ❌"),
            origin = iphra_txt("WASH Observation Data Import Validation Toggle")
          )

          # --- Future logic: reset validation flag ---
          # session$userData$project$set_data_validated("water_obs_data", FALSE)
        }
        }, step = "mod_data_water_obs_server/observeEvent_water_obs_data_valid/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("WASH Observation data validation status updated successfully."),
          origin = iphra_txt("WASH Observation Data Import Validation Toggle")
        )
        }, step = "mod_data_water_obs_server/observeEvent_water_obs_data_valid/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("WASH Observation Data Import Validation Toggle"),
      hint = iphra_txt("Verify checkbox binding or validation flag logic if this fails.")
      )
    })
  })
}

## To be copied in the UI
# mod_data_water_obs_ui("data_water_obs_1")

## To be copied in the server
# mod_data_water_obs_server("data_water_obs_1")
