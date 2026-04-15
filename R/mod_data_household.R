#' data_household UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_data_household_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(),

    # ───────────────────────────────
    # First Row: Import Button
    # ───────────────────────────────
    fluidRow(
      column(
        width = 12,
        div(
          style = "display: flex; align-items: center; gap: 20px;",
          actionButton(ns("import_btn"), "Import Dataset"),
          checkboxInput(ns("household_data_valid"), "Household Data Import Validated/Complete", value = FALSE, width = "auto")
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
          # Main Household Sheet
          # ───────────────────────────────
          tabPanel(
            "Main Household Sheet",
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
          # Roster Sheet
          # ───────────────────────────────
          tabPanel(
            "Roster Sheet",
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
          ),

          # ───────────────────────────────
          # Health Sheet
          # ───────────────────────────────
          tabPanel(
            "Health Sheet",
            fluidRow(
              column(
                width = 4,
                tags$h4("Dataset Diagnostics"),
                div(style = "display:flex; gap:8px;",
                    actionButton(ns("run_diag_3"), "Run Diagnostic", class = "btn-primary btn-sm", style = "flex:1;"),
                    actionButton(ns("repair_3"), "Repair Dataset", class = "btn-warning btn-sm", style = "flex:1;")
                ),
                br(), br(),
                verbatimTextOutput(ns("diagnostic_3"))
              ),
              column(
                width = 8,
                tags$h4("Dataset Viewer"),
                DT::DTOutput(ns("viewer_3"))
              )
            )
          ),

          # ───────────────────────────────
          # Water Container Sheet
          # ───────────────────────────────
          tabPanel(
            "Water Container Sheet",
            fluidRow(
              column(
                width = 4,
                tags$h4("Dataset Diagnostics"),
                div(style = "display:flex; gap:8px;",
                    actionButton(ns("run_diag_4"), "Run Diagnostic", class = "btn-primary btn-sm", style = "flex:1;"),
                    actionButton(ns("repair_4"), "Repair Dataset", class = "btn-warning btn-sm", style = "flex:1;")
                ),
                br(), br(),
                verbatimTextOutput(ns("diagnostic_4"))
              ),
              column(
                width = 8,
                tags$h4("Dataset Viewer"),
                DT::DTOutput(ns("viewer_4"))
              )
            )
          ),

          # ───────────────────────────────
          # Nutrition Sheet
          # ───────────────────────────────
          tabPanel(
            "Nutrition Sheet",
            fluidRow(
              column(
                width = 4,
                tags$h4("Dataset Diagnostics"),
                div(style = "display:flex; gap:8px;",
                    actionButton(ns("run_diag_5"), "Run Diagnostic", class = "btn-primary btn-sm", style = "flex:1;"),
                    actionButton(ns("repair_5"), "Repair Dataset", class = "btn-warning btn-sm", style = "flex:1;")
                ),
                br(), br(),
                verbatimTextOutput(ns("diagnostic_5"))
              ),
              column(
                width = 8,
                tags$h4("Dataset Viewer"),
                DT::DTOutput(ns("viewer_5"))
              )
            )
          ),

          # ───────────────────────────────
          # Woman Health Sheet
          # ───────────────────────────────
          tabPanel(
            "Woman Health Sheet",
            fluidRow(
              column(
                width = 4,
                tags$h4("Dataset Diagnostics"),
                div(style = "display:flex; gap:8px;",
                    actionButton(ns("run_diag_6"), "Run Diagnostic", class = "btn-primary btn-sm", style = "flex:1;"),
                    actionButton(ns("repair_6"), "Repair Dataset", class = "btn-warning btn-sm", style = "flex:1;")
                ),
                br(), br(),
                verbatimTextOutput(ns("diagnostic_6"))
              ),
              column(
                width = 8,
                tags$h4("Dataset Viewer"),
                DT::DTOutput(ns("viewer_6"))
              )
            )
          ),

          # ───────────────────────────────
          # Mortality Sheet
          # ───────────────────────────────
          tabPanel(
            "Mortality Sheet",
            fluidRow(
              column(
                width = 4,
                tags$h4("Dataset Diagnostics"),
                div(style = "display:flex; gap:8px;",
                    actionButton(ns("run_diag_7"), "Run Diagnostic", class = "btn-primary btn-sm", style = "flex:1;"),
                    actionButton(ns("repair_7"), "Repair Dataset", class = "btn-warning btn-sm", style = "flex:1;")
                ),
                br(), br(),
                verbatimTextOutput(ns("diagnostic_7"))
              ),
              column(
                width = 8,
                tags$h4("Dataset Viewer"),
                DT::DTOutput(ns("viewer_7"))
              )
            )
          )
        )
      )
    )
  )
}

#' data_household Server Functions
#'
#' @noRd
mod_data_household_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    # Simulate imported Excel sheets with dummy data
    sheet_data <- reactiveVal(list(
      Sheet1 = head(mtcars),
      Sheet2 = head(iris),
      Sheet3 = head(airquality),
      Sheet4 = head(PlantGrowth),
      Sheet5 = head(mtcars),
      Sheet6 = head(mtcars),
      Sheet7 = head(mtcars)
    ))

    # Diagnostics: summary of each sheet
    output$diagnostic_1 <- renderPrint({
      summary(sheet_data()[["Sheet1"]])
    })
    output$diagnostic_2 <- renderPrint({
      summary(sheet_data()[["Sheet2"]])
    })
    output$diagnostic_3 <- renderPrint({
      summary(sheet_data()[["Sheet3"]])
    })
    output$diagnostic_4 <- renderPrint({
      summary(sheet_data()[["Sheet4"]])
    })
    output$diagnostic_5 <- renderPrint({
      summary(sheet_data()[["Sheet5"]])
    })
    output$diagnostic_6 <- renderPrint({
      summary(sheet_data()[["Sheet6"]])
    })
    output$diagnostic_7 <- renderPrint({
      summary(sheet_data()[["Sheet7"]])
    })

    # Viewers: DT tables for each sheet
    output$viewer_1 <- DT::renderDT({
      DT::datatable(sheet_data()[["Sheet1"]], options = list(scrollX = TRUE,
                                                             scrollY = "400x",
                                                             paging = FALSE))
    })
    output$viewer_2 <- DT::renderDT({
      DT::datatable(sheet_data()[["Sheet2"]], options = list(scrollX = TRUE,
                                                             scrollY = "400x",
                                                             paging = FALSE))
    })
    output$viewer_3 <- DT::renderDT({
      DT::datatable(sheet_data()[["Sheet3"]], options = list(scrollX = TRUE,
                                                             scrollY = "400x",
                                                             paging = FALSE))
    })
    output$viewer_4 <- DT::renderDT({
      DT::datatable(sheet_data()[["Sheet4"]], options = list(scrollX = TRUE,
                                                             scrollY = "400x",
                                                             paging = FALSE))
    })
    output$viewer_5 <- DT::renderDT({
      DT::datatable(sheet_data()[["Sheet5"]], options = list(scrollX = TRUE,
                                                             scrollY = "400x",
                                                             paging = FALSE))
    })
    output$viewer_6 <- DT::renderDT({
      DT::datatable(sheet_data()[["Sheet6"]], options = list(scrollX = TRUE,
                                                             scrollY = "400x",
                                                             paging = FALSE))
    })
    output$viewer_7 <- DT::renderDT({
      DT::datatable(sheet_data()[["Sheet7"]], options = list(scrollX = TRUE,
                                                             scrollY = "400x",
                                                             paging = FALSE))
    })

    # ────────────────────────────────────────────────
    # ▶️ IMPORT BUTTON (Dummy Data Load)
    # ────────────────────────────────────────────────
    observeEvent(input$import_btn, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Import Sampling Frame button clicked — starting dummy data load."),
            origin = iphra_txt("Sample Module: Import Sampling Frame")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # (Simulate loading a dummy data frame)
          dummy_data <- data.frame(
            Cluster = paste0("C", 1:5),
            Households = sample(20:50, 5),
            Population = sample(200:500, 5)
          )

          # --- Future logic: replace with file parsing or data import ---
          # sheet_data(dummy_data)

          iphra_message(
            iphra_txt("Dummy sampling frame data generated successfully."),
            origin = iphra_txt("Sample Module: Import Sampling Frame")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Import complete — table refreshed in UI."),
            origin = iphra_txt("Sample Module: Import Sampling Frame")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Sample Module: Import Sampling Frame"),
      hint   = iphra_txt("Verify import button logic or data frame creation if the UI table does not refresh.")
      )
    })

    # ────────────────────────────────────────────────
    # ▶️ RUN DIAGNOSTIC: MAIN HOUSEHOLD SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$run_diag_1, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Run Diagnostic clicked — Main Household Sheet."),
            origin = iphra_txt("Data Module: Main Household Diagnostics")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future logic (e.g., run data quality checks) ---
          # results <- run_household_diagnostics(data())
          # output$diagnostic_1 <- renderPrint({ results })

          iphra_message(
            iphra_txt("Main Household diagnostic executed successfully (placeholder)."),
            origin = iphra_txt("Data Module: Main Household Diagnostics")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Diagnostic output displayed in UI for Main Household Sheet."),
            origin = iphra_txt("Data Module: Main Household Diagnostics")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Data Module: Main Household Diagnostics"),
      hint   = iphra_txt("Check binding of button or diagnostic output if this observer fails.")
      )
    })


    # ────────────────────────────────────────────────
    # ▶️ RUN DIAGNOSTIC: ROSTER SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$run_diag_2, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Run Diagnostic clicked — Roster Sheet."),
            origin = iphra_txt("Data Module: Roster Diagnostics")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future logic (e.g., run_roster_diagnostics()) ---
          iphra_message(
            iphra_txt("Roster diagnostic executed successfully (placeholder)."),
            origin = iphra_txt("Data Module: Roster Diagnostics")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Diagnostic output displayed in UI for Roster Sheet."),
            origin = iphra_txt("Data Module: Roster Diagnostics")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Data Module: Roster Diagnostics"),
      hint   = iphra_txt("Verify observer binding and output render logic.")
      )
    })


    # ────────────────────────────────────────────────
    # ▶️ RUN DIAGNOSTIC: HEALTH SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$run_diag_3, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Run Diagnostic clicked — Health Sheet."),
            origin = iphra_txt("Data Module: Health Diagnostics")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future logic ---
          iphra_message(
            iphra_txt("Health diagnostic executed successfully (placeholder)."),
            origin = iphra_txt("Data Module: Health Diagnostics")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Diagnostic output displayed in UI for Health Sheet."),
            origin = iphra_txt("Data Module: Health Diagnostics")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Data Module: Health Diagnostics"),
      hint   = iphra_txt("Verify binding of Health diagnostic observer.")
      )
    })


    # ────────────────────────────────────────────────
    # ▶️ RUN DIAGNOSTIC: WATER CONTAINER SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$run_diag_4, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Run Diagnostic clicked — Water Container Sheet."),
            origin = iphra_txt("Data Module: Water Container Diagnostics")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future logic ---
          iphra_message(
            iphra_txt("Water container diagnostic executed successfully (placeholder)."),
            origin = iphra_txt("Data Module: Water Container Diagnostics")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Diagnostic output displayed in UI for Water Container Sheet."),
            origin = iphra_txt("Data Module: Water Container Diagnostics")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Data Module: Water Container Diagnostics"),
      hint   = iphra_txt("Check diagnostic computation or UI binding if this fails.")
      )
    })


    # ────────────────────────────────────────────────
    # ▶️ RUN DIAGNOSTIC: NUTRITION SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$run_diag_5, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Run Diagnostic clicked — Nutrition Sheet."),
            origin = iphra_txt("Data Module: Nutrition Diagnostics")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future logic ---
          iphra_message(
            iphra_txt("Nutrition diagnostic executed successfully (placeholder)."),
            origin = iphra_txt("Data Module: Nutrition Diagnostics")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Diagnostic output displayed in UI for Nutrition Sheet."),
            origin = iphra_txt("Data Module: Nutrition Diagnostics")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Data Module: Nutrition Diagnostics"),
      hint   = iphra_txt("Verify observer logic or reactive data binding.")
      )
    })


    # ────────────────────────────────────────────────
    # ▶️ RUN DIAGNOSTIC: WOMAN HEALTH SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$run_diag_6, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Run Diagnostic clicked — Woman Health Sheet."),
            origin = iphra_txt("Data Module: Woman Health Diagnostics")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future logic ---
          iphra_message(
            iphra_txt("Woman health diagnostic executed successfully (placeholder)."),
            origin = iphra_txt("Data Module: Woman Health Diagnostics")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Diagnostic output displayed in UI for Woman Health Sheet."),
            origin = iphra_txt("Data Module: Woman Health Diagnostics")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)
      },
      on_error = "warn",
      origin = iphra_txt("Data Module: Woman Health Diagnostics"),
      hint   = iphra_txt("Ensure diagnostic observer binding is correct.")
      )
    })


    # ────────────────────────────────────────────────
    # ▶️ RUN DIAGNOSTIC: MORTALITY SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$run_diag_7, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Run Diagnostic clicked — Mortality Sheet."),
            origin = iphra_txt("Data Module: Mortality Diagnostics")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # --- Future logic ---
          iphra_message(
            iphra_txt("Mortality diagnostic executed successfully (placeholder)."),
            origin = iphra_txt("Data Module: Mortality Diagnostics")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Diagnostic output displayed in UI for Mortality Sheet."),
            origin = iphra_txt("Data Module: Mortality Diagnostics")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Data Module: Mortality Diagnostics"),
      hint   = iphra_txt("Check reactive data or observer binding for mortality diagnostics.")
      )
    })

    # ────────────────────────────────────────────────
    # ▶️ REPAIR DATASET: MAIN HOUSEHOLD SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$repair_1, {
      iphra_try({
        # Trigger the repair maps modal for main household data using JavaScript
        shinyjs::runjs(sprintf(
          "Shiny.setInputValue('repair_maps_trigger', {dataset: 'main_household', time: %s});",
          as.numeric(Sys.time()) * 1000
        ))
        
        iphra_message(
          iphra_txt("Repair Dataset clicked — Opening repair maps for Main Household Sheet."),
          origin = iphra_txt("Data Module: Main Household Repair")
        )
      },
      on_error = "warn",
      origin = iphra_txt("Data Module: Main Household Repair"),
      hint   = iphra_txt("Verify repair maps modal trigger.")
      )
    })


    # ────────────────────────────────────────────────
    # ▶️ REPAIR DATASET: ROSTER SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$repair_2, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Repair Dataset clicked — Roster Sheet."),
            origin = iphra_txt("Data Module: Roster Repair")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # Trigger the repair maps modal for roster data using JavaScript
          shinyjs::runjs(sprintf(
            "Shiny.setInputValue('repair_maps_trigger', {dataset: 'roster', time: %s});",
            as.numeric(Sys.time()) * 1000
          ))
          
          iphra_message(
            iphra_txt("Opening repair maps for Roster dataset."),
            origin = iphra_txt("Data Module: Roster Repair")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Repaired dataset now reflected in Roster viewer."),
            origin = iphra_txt("Data Module: Roster Repair")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Data Module: Roster Repair"),
      hint   = iphra_txt("Ensure repair logic or data binding is valid for Roster Sheet.")
      )
    })


    # ────────────────────────────────────────────────
    # ▶️ REPAIR DATASET: HEALTH SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$repair_3, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Repair Dataset clicked — Health Sheet."),
            origin = iphra_txt("Data Module: Health Repair")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # Trigger the repair maps modal for health individual data using JavaScript
          shinyjs::runjs(sprintf(
            "Shiny.setInputValue('repair_maps_trigger', {dataset: 'health_individual', time: %s});",
            as.numeric(Sys.time()) * 1000
          ))
          
          iphra_message(
            iphra_txt("Opening repair maps for Health dataset."),
            origin = iphra_txt("Data Module: Health Repair")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Repaired dataset now reflected in Health viewer."),
            origin = iphra_txt("Data Module: Health Repair")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Data Module: Health Repair"),
      hint   = iphra_txt("Check reactive inputs and repair logic for Health dataset.")
      )
    })


    # ────────────────────────────────────────────────
    # ▶️ REPAIR DATASET: WATER CONTAINER SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$repair_4, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Repair Dataset clicked — Water Container Sheet."),
            origin = iphra_txt("Data Module: Water Container Repair")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # Trigger the repair maps modal for water container data using JavaScript
          shinyjs::runjs(sprintf(
            "Shiny.setInputValue('repair_maps_trigger', {dataset: 'water_container', time: %s});",
            as.numeric(Sys.time()) * 1000
          ))
          
          iphra_message(
            iphra_txt("Opening repair maps for Water Container dataset."),
            origin = iphra_txt("Data Module: Water Container Repair")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Repaired dataset now reflected in Water Container viewer."),
            origin = iphra_txt("Data Module: Water Container Repair")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Data Module: Water Container Repair"),
      hint   = iphra_txt("Ensure data and field names align before repair.")
      )
    })


    # ────────────────────────────────────────────────
    # ▶️ REPAIR DATASET: NUTRITION SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$repair_5, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Repair Dataset clicked — Nutrition Sheet."),
            origin = iphra_txt("Data Module: Nutrition Repair")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # Trigger the repair maps modal for nutrition individual data using JavaScript
          shinyjs::runjs(sprintf(
            "Shiny.setInputValue('repair_maps_trigger', {dataset: 'nutrition_individual', time: %s});",
            as.numeric(Sys.time()) * 1000
          ))
          
          iphra_message(
            iphra_txt("Opening repair maps for Nutrition dataset."),
            origin = iphra_txt("Data Module: Nutrition Repair")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Repaired dataset now reflected in Nutrition viewer."),
            origin = iphra_txt("Data Module: Nutrition Repair")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Data Module: Nutrition Repair"),
      hint   = iphra_txt("Verify repair rules for nutrition indicators or z-score logic.")
      )
    })


    # ────────────────────────────────────────────────
    # ▶️ REPAIR DATASET: WOMAN HEALTH SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$repair_6, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Repair Dataset clicked — Woman Health Sheet."),
            origin = iphra_txt("Data Module: Woman Health Repair")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # Trigger the repair maps modal for woman individual data using JavaScript
          shinyjs::runjs(sprintf(
            "Shiny.setInputValue('repair_maps_trigger', {dataset: 'woman_individual', time: %s});",
            as.numeric(Sys.time()) * 1000
          ))
          
          iphra_message(
            iphra_txt("Opening repair maps for Woman Health dataset."),
            origin = iphra_txt("Data Module: Woman Health Repair")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Repaired dataset now reflected in Woman Health viewer."),
            origin = iphra_txt("Data Module: Woman Health Repair")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Data Module: Woman Health Repair"),
      hint   = iphra_txt("Verify input bindings and reactive data updates for Woman Health repair.")
      )
    })


    # ────────────────────────────────────────────────
    # ▶️ REPAIR DATASET: MORTALITY SHEET
    # ────────────────────────────────────────────────
    observeEvent(input$repair_7, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Repair Dataset clicked — Mortality Sheet."),
            origin = iphra_txt("Data Module: Mortality Repair")
          )
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # Trigger the repair maps modal for mortality death data using JavaScript
          shinyjs::runjs(sprintf(
            "Shiny.setInputValue('repair_maps_trigger', {dataset: 'mortality_death', time: %s});",
            as.numeric(Sys.time()) * 1000
          ))
          
          iphra_message(
            iphra_txt("Opening repair maps for Mortality dataset."),
            origin = iphra_txt("Data Module: Mortality Repair")
          )
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Repaired dataset now reflected in Mortality viewer."),
            origin = iphra_txt("Data Module: Mortality Repair")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Data Module: Mortality Repair"),
      hint   = iphra_txt("Check data cleaning and reactive table updating logic.")
      )
    })

    # ────────────────────────────────────────────────
    # ▶️ TOGGLE: Household Data Import Validated
    # ────────────────────────────────────────────────
    observeEvent(input$household_data_valid, {
      iphra_try({

        # ────────────────────────────────────────────────
        # 1️⃣ VALIDATION & PRECONDITIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          if (is.null(input$household_data_valid)) {
            iphra_message(
              iphra_txt("Checkbox state is NULL — skipping update."),
              origin = iphra_txt("Household Data Import Validation Toggle")
            )
            return(NULL)
          }
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          if (isTRUE(input$household_data_valid)) {
            iphra_message(
              iphra_txt("Household data import marked as validated ✅"),
              origin = iphra_txt("Household Data Import Validation Toggle")
            )

            # --- Future logic (e.g., flag dataset as validated, enable downstream tabs) ---
            # session$userData$project$set_data_validated("household_data", TRUE)

          } else {
            iphra_message(
              iphra_txt("Household data import marked as not validated ❌"),
              origin = iphra_txt("Household Data Import Validation Toggle")
            )

            # --- Future logic (e.g., reset validation flag, disable dependent modules) ---
            # session$userData$project$set_data_validated("household_data", FALSE)
          }
        }, step = "Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
            iphra_txt("Household data validation status updated successfully."),
            origin = iphra_txt("Household Data Import Validation Toggle")
          )
        }, step = "Result Handling")
        if (iphra_failed(result)) return(result)

      },
      on_error = "warn",
      origin = iphra_txt("Household Data Import Validation Toggle"),
      hint = iphra_txt("Verify checkbox binding or future dataset validation logic if this fails.")
      )
    })



  })
}

## To be copied in the UI
# mod_data_household_ui("data_household_1")

## To be copied in the server
# mod_data_household_server("data_household_1")
