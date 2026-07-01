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
    # Sector Selection + Import Button (same panel)
    # ───────────────────────────────────────────────────────
    fluidRow(
      column(
        width = 12,
        wellPanel(
          style = "background-color: #f0f4f8; padding: 12px 20px;",
          fluidRow(
            # Left: sector checkboxes
            column(
              width = 8,
              h4("Select Sectors for Analysis", style = "margin-top: 0;"),
              tags$p(
                style = "color: #666; font-size: 0.9em; margin-bottom: 10px;",
                "Choose the sectors relevant to this assessment. This determines which datasets are required and which quality checks will run."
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
            ),
            # Right: import action
            column(
              width = 4,
              div(
                style = "display: flex; flex-direction: column; align-items: flex-end; height: 100%; padding-top: 28px;",
                actionButton(
                  ns("import_btn"),
                  label = tagList(icon("upload"), " Import All Uploaded Data"),
                  class = "btn-primary btn-lg"
                ),
                br(),
                checkboxInput(
                  ns("household_data_valid"),
                  "Import validated / complete",
                  value = FALSE,
                  width = "auto"
                ),
                uiOutput(ns("import_status"))
              )
            )
          )
        )
      )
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
    sheet_tab <- function(title, file_id, label, diag_out, viewer_id, extra_inputs = NULL) {
      tabPanel(
        title, br(),
        fluidRow(
          column(
            width = 4,
            fileInput(ns(file_id), label, accept = c(".csv", ".xlsx", ".xls"), placeholder = "CSV or Excel file"),
            uiOutput(ns(paste0("sheetpick_", file_id))),
            extra_inputs,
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
                  "diagnostic_1", "viewer_1")
      )

      if (needs_roster(s))
        tabs <- c(tabs, list(sheet_tab("Roster", "file_roster", "Upload Roster / Individual Data",
                                       "diagnostic_2", "viewer_2")))

      if (needs_health(s))
        tabs <- c(tabs, list(sheet_tab("Health", "file_health", "Upload Health Individual Data",
                                       "diagnostic_3", "viewer_3")))

      if (needs_water(s))
        tabs <- c(tabs, list(sheet_tab("Water Container", "file_water", "Upload Water Container Data",
                                       "diagnostic_4", "viewer_4")))

      if (needs_nutrition(s))
        tabs <- c(tabs, list(sheet_tab("Nutrition / MUAC", "file_nutrition", "Upload Child Nutrition Data",
                                       "diagnostic_5", "viewer_5")))

      if (needs_woman(s))
        tabs <- c(tabs, list(sheet_tab("Women Health", "file_woman", "Upload Women Individual Data",
                                       "diagnostic_6", "viewer_6")))

      if (needs_deaths(s))
        tabs <- c(tabs, list(sheet_tab("Mortality", "file_deaths", "Upload Mortality / Deaths Data",
                                       "diagnostic_7", "viewer_7",
                                       extra_inputs = dateInput(
                                         ns("recall_date"), "Recall Period Start Date",
                                         value = Sys.Date() - 90, format = "yyyy-mm-dd"
                                       ))))

      do.call(tabsetPanel, c(list(id = ns("sheet_tabs")), tabs))
    })

    # ────────────────────────────────────────────────────────────────────────────
    # Reactive storage for uploaded raw data frames
    # ────────────────────────────────────────────────────────────────────────────
    phr_imported <- reactiveVal(FALSE)   # flips TRUE after successful Import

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
    # Helpers: read uploaded file (CSV or Excel, with optional sheet selection)
    # ────────────────────────────────────────────────────────────────────────────
    get_excel_sheets <- function(file_info) {
      if (is.null(file_info)) return(NULL)
      if (!tolower(tools::file_ext(file_info$name)) %in% c("xlsx", "xls")) return(NULL)
      tryCatch(readxl::excel_sheets(file_info$datapath), error = function(e) NULL)
    }

    read_file <- function(file_info, sheet = NULL) {
      req(file_info)
      ext <- tolower(tools::file_ext(file_info$name))
      tryCatch({
        if (ext == "csv") {
          read.csv(file_info$datapath, stringsAsFactors = FALSE, check.names = FALSE)
        } else {
          as.data.frame(readxl::read_excel(file_info$datapath, sheet = sheet))
        }
      }, error = function(e) {
        showNotification(paste("Error reading file:", conditionMessage(e)), type = "error")
        NULL
      })
    }

    # ────────────────────────────────────────────────────────────────────────────
    # Sheet info storage (available sheet names per slot, NULL for CSV)
    # ────────────────────────────────────────────────────────────────────────────
    sheet_info <- reactiveValues(
      household = NULL,
      roster    = NULL,
      health    = NULL,
      water     = NULL,
      nutrition = NULL,
      woman     = NULL,
      deaths    = NULL
    )

    # ────────────────────────────────────────────────────────────────────────────
    # File upload observers + sheet pickers (one loop covers all 7 slots)
    # ────────────────────────────────────────────────────────────────────────────
    .slot_defs <- list(
      list(key = "household", file_id = "file_household", msg = "Household data"),
      list(key = "roster",    file_id = "file_roster",    msg = "Roster data"),
      list(key = "health",    file_id = "file_health",    msg = "Health data"),
      list(key = "water",     file_id = "file_water",     msg = "Water container data"),
      list(key = "nutrition", file_id = "file_nutrition", msg = "Nutrition data"),
      list(key = "woman",     file_id = "file_woman",     msg = "Women data"),
      list(key = "deaths",    file_id = "file_deaths",    msg = "Deaths data")
    )

    for (.def in .slot_defs) {
      local({
        key          <- .def$key
        file_id      <- .def$file_id
        msg          <- .def$msg
        picker_id    <- paste0("sheetpick_", file_id)
        sheet_sel_id <- paste0("sheetsel_", key)

        # On file upload: detect sheets, read first sheet, show picker if multi-sheet
        observeEvent(input[[file_id]], {
          fi     <- input[[file_id]]
          sheets <- get_excel_sheets(fi)
          sheet_info[[key]] <- sheets
          df <- read_file(fi, sheet = NULL)
          if (!is.null(df)) {
            uploaded[[key]] <- df
            iphra_message(paste(msg, "uploaded:", nrow(df), "rows,", ncol(df), "cols"),
                          origin = "Data Import")
          }
        })

        # Sheet picker UI: appears only for Excel files with more than one sheet
        output[[picker_id]] <- renderUI({
          sheets <- sheet_info[[key]]
          if (is.null(sheets) || length(sheets) <= 1) return(NULL)
          div(
            style = "margin: 2px 0 8px;",
            selectInput(
              ns(sheet_sel_id),
              label    = tagList(icon("table"), " Select sheet:"),
              choices  = sheets,
              selected = sheets[[1]],
              width    = "100%"
            )
          )
        })

        # Re-read when user picks a different sheet
        observeEvent(input[[sheet_sel_id]], {
          fi <- input[[file_id]]
          req(fi)
          df <- read_file(fi, sheet = input[[sheet_sel_id]])
          if (!is.null(df)) {
            uploaded[[key]] <- df
            iphra_message(paste(msg, "re-read from sheet:", input[[sheet_sel_id]]),
                          origin = "Data Import")
          }
        }, ignoreInit = TRUE)
      })
    }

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
            icon("circle", class = "far"), nm
          )
        }
      })

      # Show phr object status + proceed message after import
      phr_status <- if (isTRUE(phr_imported())) {
        tagList(
          tags$div(
            style = "margin-top: 6px; padding: 6px 12px; background: #d4edda; border-radius: 4px; font-size: 0.9em;",
            icon("check-circle"), tags$strong(" Import successful.")
          ),
          tags$div(
            style = "margin-top: 6px; padding: 6px 12px; background: #cce5ff; border-radius: 4px; font-size: 0.9em;",
            icon("arrow-right"), " Proceed to the ", tags$strong("Data Validation"), " tab."
          )
        )
      } else NULL

      tagList(
        tags$div(style = "padding: 6px 0; font-size: 0.85em;", items),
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
        phr_imported(TRUE)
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
