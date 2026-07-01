# ────────────────────────────────────────────────────────────────────────────────
# Module: Household Data Import
# ────────────────────────────────────────────────────────────────────────────────
#
# Handles upload of household and all linked datasets (roster, health, water,
# nutrition, women, deaths). On import, creates phr R6 objects and stores them
# in session$userData$modules via iphra_set_module().
#
# Stored session keys:
#   modules$household_data  → HouseholdData R6 object (with linked datasets)
#
# Checkbox status updated:
#   data$household_data_imported  → TRUE after successful import
#
# ────────────────────────────────────────────────────────────────────────────────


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

    # ───────────────────────────────────────────────────────
    # Sector Selection
    # ───────────────────────────────────────────────────────
    fluidRow(
      column(
        width = 12,
        wellPanel(
          style = "background-color: #f0f4f8; padding: 12px 20px;",
          h4("Select Sectors for Analysis", style = "margin-top: 0;"),
          tags$p(
            style = "color: #666; font-size: 0.9em; margin-bottom: 10px;",
            "Choose the sectors relevant to this assessment. This determines which linked datasets are expected and which quality checks and analyses will be run."
          ),
          checkboxGroupInput(
            ns("sectors"),
            label = NULL,
            choices = c(
              "Food Security & Livelihoods (FSL)" = "fsl",
              "Health"                             = "health",
              "WASH"                               = "wash",
              "Nutrition (Anthropometry)"          = "nutrition",
              "MUAC Screening"                     = "muac",
              "Mortality"                          = "mortality"
            ),
            selected = NULL,
            inline = TRUE
          )
        )
      )
    ),

    # ───────────────────────────────────────────────────────
    # Import Button + Validation Checkbox
    # ───────────────────────────────────────────────────────
    fluidRow(
      column(
        width = 12,
        div(
          style = "display: flex; align-items: center; gap: 20px;",
          actionButton(
            ns("import_btn"),
            label = tagList(icon("upload"), " Import All Uploaded Data"),
            class = "btn-primary"
          ),
          checkboxInput(
            ns("household_data_valid"),
            "Household Data Import Validated/Complete",
            value = FALSE,
            width = "auto"
          )
        ),
        br()
      )
    ),

    # ───────────────────────────────────────────────────────
    # Import Status Bar
    # ───────────────────────────────────────────────────────
    fluidRow(
      column(width = 12, uiOutput(ns("import_status")))
    ),

    br(),

    # ───────────────────────────────────────────────────────
    # Sheet Tabs — built dynamically from sector selection
    # ───────────────────────────────────────────────────────
    fluidRow(
      column(width = 12, uiOutput(ns("dataset_tabs")))
    )
  )
}


#' data_household Server Functions
#'
#' @noRd
mod_data_household_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ────────────────────────────────────────────────────────────────────────────
    # Tab builder helpers
    # ────────────────────────────────────────────────────────────────────────────
    sheet_tab <- function(title, file_id, label, repair_id, diag_out, viewer_id, extra_inputs = NULL) {
      tabPanel(
        title, br(),
        fluidRow(
          column(
            width = 4,
            fileInput(ns(file_id), label, accept = c(".csv", ".xlsx", ".xls"), placeholder = "CSV or Excel file"),
            extra_inputs,
            actionButton(ns(repair_id), tagList(icon("wrench"), " Repair Variable Maps"),
                         class = "btn-warning btn-sm"),
            br(), br(),
            tags$p(style = "color: #666; font-size: 0.85em; margin-bottom: 4px;",
                   "File preview:"),
            verbatimTextOutput(ns(diag_out))
          ),
          column(width = 8, tags$h4("Data Preview"), DT::DTOutput(ns(viewer_id)))
        )
      )
    }

    # ── Sector → required datasets mapping ───────────────────────────────────
    # roster is needed for any sector with individual-level linked data
    needs_roster    <- function(s) any(c("health", "nutrition", "muac", "mortality") %in% s)
    needs_health    <- function(s) "health"    %in% s
    needs_woman     <- function(s) "health"    %in% s
    needs_water     <- function(s) "wash"      %in% s
    needs_nutrition <- function(s) any(c("nutrition", "muac") %in% s)
    needs_deaths    <- function(s) "mortality" %in% s

    # ── Dynamic tabsetPanel ───────────────────────────────────────────────────
    output$dataset_tabs <- renderUI({
      s <- input$sectors

      if (is.null(s) || length(s) == 0) {
        return(tags$div(
          style = "padding: 20px; color: #888; font-style: italic;",
          "Select at least one sector above to see the required datasets."
        ))
      }

      tabs <- list(
        sheet_tab("Main Household", "file_household", "Upload Household Data",
                  "repair_1", "diagnostic_1", "viewer_1")
      )

      if (needs_roster(s))
        tabs <- c(tabs, list(sheet_tab("Roster", "file_roster", "Upload Roster / Individual Data",
                                       "repair_2", "diagnostic_2", "viewer_2")))

      if (needs_health(s))
        tabs <- c(tabs, list(sheet_tab("Health", "file_health", "Upload Health Individual Data",
                                       "repair_3", "diagnostic_3", "viewer_3")))

      if (needs_water(s))
        tabs <- c(tabs, list(sheet_tab("Water Container", "file_water", "Upload Water Container Data",
                                       "repair_4", "diagnostic_4", "viewer_4")))

      if (needs_nutrition(s))
        tabs <- c(tabs, list(sheet_tab("Nutrition / MUAC", "file_nutrition", "Upload Child Nutrition Data",
                                       "repair_5", "diagnostic_5", "viewer_5")))

      if (needs_woman(s))
        tabs <- c(tabs, list(sheet_tab("Women Health", "file_woman", "Upload Women Individual Data",
                                       "repair_6", "diagnostic_6", "viewer_6")))

      if (needs_deaths(s))
        tabs <- c(tabs, list(sheet_tab("Mortality", "file_deaths", "Upload Mortality / Deaths Data",
                                       "repair_7", "diagnostic_7", "viewer_7",
                                       extra_inputs = dateInput(
                                         ns("recall_date"), "Recall Period Start Date",
                                         value = Sys.Date() - 90, format = "yyyy-mm-dd"
                                       ))))

      do.call(tabsetPanel, c(list(id = ns("sheet_tabs")), tabs))
    })

    # ────────────────────────────────────────────────────────────────────────────
    # Reactive storage for uploaded raw data frames
    # ────────────────────────────────────────────────────────────────────────────
    uploaded <- reactiveValues(
      household = NULL,
      roster    = NULL,
      health    = NULL,
      water     = NULL,
      nutrition = NULL,
      woman     = NULL,
      deaths    = NULL
    )

    # ────────────────────────────────────────────────────────────────────────────
    # Helper: read uploaded file (CSV or Excel)
    # ────────────────────────────────────────────────────────────────────────────
    read_file <- function(file_info) {
      req(file_info)
      ext <- tolower(tools::file_ext(file_info$name))
      tryCatch({
        if (ext == "csv") {
          as.data.frame(readr::read_csv(file_info$datapath, show_col_types = FALSE))
        } else {
          as.data.frame(readxl::read_excel(file_info$datapath))
        }
      }, error = function(e) {
        showNotification(paste("Error reading file:", conditionMessage(e)), type = "error")
        NULL
      })
    }

    # ────────────────────────────────────────────────────────────────────────────
    # File upload observers
    # ────────────────────────────────────────────────────────────────────────────
    observeEvent(input$file_household, {
      df <- read_file(input$file_household)
      if (!is.null(df)) {
        uploaded$household <- df
        iphra_message(paste("Household data uploaded:", nrow(df), "rows,", ncol(df), "columns"), origin = "Data Import")
      }
    })

    observeEvent(input$file_roster, {
      df <- read_file(input$file_roster)
      if (!is.null(df)) {
        uploaded$roster <- df
        iphra_message(paste("Roster data uploaded:", nrow(df), "rows"), origin = "Data Import")
      }
    })

    observeEvent(input$file_health, {
      df <- read_file(input$file_health)
      if (!is.null(df)) {
        uploaded$health <- df
        iphra_message(paste("Health data uploaded:", nrow(df), "rows"), origin = "Data Import")
      }
    })

    observeEvent(input$file_water, {
      df <- read_file(input$file_water)
      if (!is.null(df)) {
        uploaded$water <- df
        iphra_message(paste("Water container data uploaded:", nrow(df), "rows"), origin = "Data Import")
      }
    })

    observeEvent(input$file_nutrition, {
      df <- read_file(input$file_nutrition)
      if (!is.null(df)) {
        uploaded$nutrition <- df
        iphra_message(paste("Nutrition data uploaded:", nrow(df), "rows"), origin = "Data Import")
      }
    })

    observeEvent(input$file_woman, {
      df <- read_file(input$file_woman)
      if (!is.null(df)) {
        uploaded$woman <- df
        iphra_message(paste("Women data uploaded:", nrow(df), "rows"), origin = "Data Import")
      }
    })

    observeEvent(input$file_deaths, {
      df <- read_file(input$file_deaths)
      if (!is.null(df)) {
        uploaded$deaths <- df
        iphra_message(paste("Deaths data uploaded:", nrow(df), "rows"), origin = "Data Import")
      }
    })

    # ────────────────────────────────────────────────────────────────────────────
    # Dataset Viewers
    # ────────────────────────────────────────────────────────────────────────────
    dt_options <- list(scrollX = TRUE, scrollY = "400px", paging = TRUE, pageLength = 10)

    output$viewer_1 <- DT::renderDT({
      req(uploaded$household)
      DT::datatable(uploaded$household, options = dt_options)
    })
    output$viewer_2 <- DT::renderDT({
      req(uploaded$roster)
      DT::datatable(uploaded$roster, options = dt_options)
    })
    output$viewer_3 <- DT::renderDT({
      req(uploaded$health)
      DT::datatable(uploaded$health, options = dt_options)
    })
    output$viewer_4 <- DT::renderDT({
      req(uploaded$water)
      DT::datatable(uploaded$water, options = dt_options)
    })
    output$viewer_5 <- DT::renderDT({
      req(uploaded$nutrition)
      DT::datatable(uploaded$nutrition, options = dt_options)
    })
    output$viewer_6 <- DT::renderDT({
      req(uploaded$woman)
      DT::datatable(uploaded$woman, options = dt_options)
    })
    output$viewer_7 <- DT::renderDT({
      req(uploaded$deaths)
      DT::datatable(uploaded$deaths, options = dt_options)
    })

    # ────────────────────────────────────────────────────────────────────────────
    # Diagnostic outputs
    # ────────────────────────────────────────────────────────────────────────────
    diag_text <- function(df) {
      if (is.null(df)) return("No data uploaded yet.")
      paste0(
        "Rows    : ", nrow(df), "\n",
        "Columns : ", ncol(df), "\n\n",
        "Column names:\n",
        paste(paste0("  - ", names(df)), collapse = "\n")
      )
    }

    output$diagnostic_1 <- renderPrint({ cat(diag_text(uploaded$household)) })
    output$diagnostic_2 <- renderPrint({ cat(diag_text(uploaded$roster)) })
    output$diagnostic_3 <- renderPrint({ cat(diag_text(uploaded$health)) })
    output$diagnostic_4 <- renderPrint({ cat(diag_text(uploaded$water)) })
    output$diagnostic_5 <- renderPrint({ cat(diag_text(uploaded$nutrition)) })
    output$diagnostic_6 <- renderPrint({ cat(diag_text(uploaded$woman)) })
    output$diagnostic_7 <- renderPrint({ cat(diag_text(uploaded$deaths)) })

    # ────────────────────────────────────────────────────────────────────────────
    # Repair buttons → trigger repair_maps modal
    # ────────────────────────────────────────────────────────────────────────────
    observeEvent(input$repair_1, {
      shinyjs::runjs(sprintf(
        "Shiny.setInputValue('repair_maps_trigger', {dataset: 'main_household', time: %s});",
        as.numeric(Sys.time()) * 1000
      ))
    })
    observeEvent(input$repair_2, {
      shinyjs::runjs(sprintf(
        "Shiny.setInputValue('repair_maps_trigger', {dataset: 'roster', time: %s});",
        as.numeric(Sys.time()) * 1000
      ))
    })
    observeEvent(input$repair_3, {
      shinyjs::runjs(sprintf(
        "Shiny.setInputValue('repair_maps_trigger', {dataset: 'health_individual', time: %s});",
        as.numeric(Sys.time()) * 1000
      ))
    })
    observeEvent(input$repair_4, {
      shinyjs::runjs(sprintf(
        "Shiny.setInputValue('repair_maps_trigger', {dataset: 'water_container', time: %s});",
        as.numeric(Sys.time()) * 1000
      ))
    })
    observeEvent(input$repair_5, {
      shinyjs::runjs(sprintf(
        "Shiny.setInputValue('repair_maps_trigger', {dataset: 'nutrition_individual', time: %s});",
        as.numeric(Sys.time()) * 1000
      ))
    })
    observeEvent(input$repair_6, {
      shinyjs::runjs(sprintf(
        "Shiny.setInputValue('repair_maps_trigger', {dataset: 'woman_individual', time: %s});",
        as.numeric(Sys.time()) * 1000
      ))
    })
    observeEvent(input$repair_7, {
      shinyjs::runjs(sprintf(
        "Shiny.setInputValue('repair_maps_trigger', {dataset: 'mortality_death', time: %s});",
        as.numeric(Sys.time()) * 1000
      ))
    })

    # ────────────────────────────────────────────────────────────────────────────
    # Import status display
    # ────────────────────────────────────────────────────────────────────────────
    output$import_status <- renderUI({
      datasets <- list(
        "Household"      = uploaded$household,
        "Roster"         = uploaded$roster,
        "Health"         = uploaded$health,
        "Water Container"= uploaded$water,
        "Nutrition"      = uploaded$nutrition,
        "Women"          = uploaded$woman,
        "Deaths"         = uploaded$deaths
      )

      items <- lapply(names(datasets), function(nm) {
        df <- datasets[[nm]]
        if (!is.null(df)) {
          tags$span(
            style = "margin-right: 16px; color: #2a7a2a;",
            icon("check-circle"), nm, paste0("(", nrow(df), " rows)")
          )
        } else {
          tags$span(
            style = "margin-right: 16px; color: #aaa;",
            icon("circle-o"), nm
          )
        }
      })

      # Show phr object status if already imported
      hh_obj <- iphra_get_modules(session)$household_data
      phr_status <- if (!is.null(hh_obj)) {
        tags$div(
          style = "margin-top: 8px; padding: 6px 12px; background: #d4edda; border-radius: 4px; display: inline-block;",
          icon("check"), " phr HouseholdData object ready"
        )
      } else NULL

      tagList(
        tags$div(style = "padding: 6px 0;", items),
        phr_status
      )
    })

    # ────────────────────────────────────────────────────────────────────────────
    # IMPORT BUTTON — creates phr R6 objects and stores in session
    # ────────────────────────────────────────────────────────────────────────────
    observeEvent(input$import_btn, {
      iphra_try({

        # ── 1. Validate: household data is required ──────────────────────────
        result <- iphra_try_step({
          if (is.null(uploaded$household)) {
            showNotification("Household data is required. Please upload it first.", type = "error")
            return(NULL)
          }
          iphra_message("Starting phr object creation...", origin = "Data Import")
        }, step = "Validation")
        if (iphra_failed(result)) return(result)

        # ── 2. Create HouseholdData R6 object ───────────────────────────────
        result <- iphra_try_step({
          hh_obj <- phr::HouseholdData$new(
            data         = uploaded$household,
            dataset_name = "HouseholdData"
          )
          iphra_message("HouseholdData object created.", origin = "Data Import")
          hh_obj
        }, step = "Create HouseholdData")
        if (iphra_failed(result)) return(result)
        hh_obj <- result

        # ── 3. Create and link child datasets ───────────────────────────────
        result <- iphra_try_step({

          if (!is.null(uploaded$roster)) {
            roster_obj <- phr::IndividualData$new(
              data         = uploaded$roster,
              dataset_name = "RosterData"
            )
            hh_obj$add_linked_dataset("roster", roster_obj)
            iphra_message("Roster linked.", origin = "Data Import")
          }

          if (!is.null(uploaded$health)) {
            health_obj <- phr::HealthIndividualData$new(
              data         = uploaded$health,
              dataset_name = "HealthData"
            )
            hh_obj$add_linked_dataset("health", health_obj)
            iphra_message("Health data linked.", origin = "Data Import")
          }

          if (!is.null(uploaded$water)) {
            water_obj <- phr::WaterContainerData$new(
              data         = uploaded$water,
              dataset_name = "WaterContainerData"
            )
            hh_obj$add_linked_dataset("water_containers", water_obj)
            iphra_message("Water container data linked.", origin = "Data Import")
          }

          if (!is.null(uploaded$nutrition)) {
            nut_obj <- phr::NutritionIndividualData$new(
              data         = uploaded$nutrition,
              dataset_name = "NutritionData"
            )
            hh_obj$add_linked_dataset("nutrition", nut_obj)
            iphra_message("Nutrition data linked.", origin = "Data Import")
          }

          if (!is.null(uploaded$woman)) {
            women_obj <- phr::WomenIndividualData$new(
              data         = uploaded$woman,
              dataset_name = "WomenData"
            )
            hh_obj$add_linked_dataset("women", women_obj)
            iphra_message("Women data linked.", origin = "Data Import")
          }

          if (!is.null(uploaded$deaths)) {
            deaths_obj <- phr::DeathIndividualData$new(
              data        = uploaded$deaths,
              recall_date = as.character(input$recall_date),
              dataset_name = "DeathsData"
            )
            hh_obj$add_linked_dataset("deaths", deaths_obj)
            iphra_message("Deaths data linked.", origin = "Data Import")
          }

        }, step = "Link Datasets")
        if (iphra_failed(result)) return(result)

        # ── 4. Store in session ──────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_set_module("household_data", hh_obj, session)

          # Also store selected sectors
          iphra_set_module("selected_sectors", input$sectors, session)

          iphra_message(
            paste("HouseholdData stored in session. Sectors:", paste(input$sectors, collapse = ", ")),
            origin = "Data Import"
          )
        }, step = "Store in Session")
        if (iphra_failed(result)) return(result)

        # ── 5. Update checkbox status ────────────────────────────────────────
        result <- iphra_try_step({
          iphra_set_checkbox_status("data", "household_data_imported", TRUE, session)

          if (!is.null(uploaded$roster))
            iphra_set_checkbox_status("data", "roster_data_imported", TRUE, session)
          if (!is.null(uploaded$health))
            iphra_set_checkbox_status("data", "health_data_imported", TRUE, session)
          if (!is.null(uploaded$water))
            iphra_set_checkbox_status("data", "water_data_imported", TRUE, session)
          if (!is.null(uploaded$nutrition))
            iphra_set_checkbox_status("data", "nutrition_data_imported", TRUE, session)
          if (!is.null(uploaded$woman))
            iphra_set_checkbox_status("data", "woman_data_imported", TRUE, session)
          if (!is.null(uploaded$deaths))
            iphra_set_checkbox_status("data", "mortality_data_imported", TRUE, session)

          iphra_set_unsaved_changes(TRUE, session)

        }, step = "Update Status")
        if (iphra_failed(result)) return(result)

        # ── 6. Success notification ──────────────────────────────────────────
        showNotification(
          tagList(
            icon("check-circle"), " Data imported successfully!",
            tags$br(),
            tags$small(paste(
              nrow(uploaded$household), "household records.",
              if (!is.null(uploaded$roster)) paste(nrow(uploaded$roster), "roster records.") else ""
            ))
          ),
          type = "message",
          duration = 5
        )

      },
      on_error = "warn",
      origin   = "Data Module: Import",
      hint     = "Check that uploaded files are valid and column names match the expected schema."
      )
    })

    # ────────────────────────────────────────────────────────────────────────────
    # Validation checkbox → update session
    # ────────────────────────────────────────────────────────────────────────────
    observeEvent(input$household_data_valid, {
      iphra_try({
        if (isTRUE(input$household_data_valid)) {
          iphra_message("Household data import marked as validated.", origin = "Data Module")
        } else {
          iphra_message("Household data import marked as not validated.", origin = "Data Module")
        }
      }, on_error = "warn", origin = "Data Module: Validation Toggle")
    })

  })
}

## To be copied in the UI
# mod_data_household_ui("data_household_1")

## To be copied in the server
# mod_data_household_server("data_household_1")
