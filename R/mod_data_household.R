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


#' Household Data Import UI
#'
#' @description Upload UI for household and all linked datasets (roster,
#'   health, water, nutrition, women, deaths).
#'
#' @param id Module namespace id.
#'
#' @return A `shiny.tag.list` UI definition.
#' @export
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


#' Household Data Import Server
#'
#' @description Handles upload/import of household and linked datasets,
#'   builds the `phr` R6 objects, and stores them via `iphra_set_module()`.
#'
#' @param id Module namespace id.
#'
#' @return No return value; sets up reactive server logic as a side effect.
#' @export
mod_data_household_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    iphra_register_progress("data", c(
      "household_data_imported", "roster_data_imported", "health_data_imported",
      "water_data_imported", "nutrition_data_imported", "woman_data_imported",
      "mortality_data_imported"
    ), session)

    # ── Sector → required datasets mapping ───────────────────────────────────
    # roster is needed for any sector with individual-level linked data
    needs_roster    <- function(s) any(c("health", "nutrition", "muac", "mortality") %in% s)
    needs_health    <- function(s) "health"    %in% s
    needs_woman     <- function(s) "health"    %in% s
    needs_water     <- function(s) "wash"      %in% s
    needs_nutrition <- function(s) any(c("nutrition", "muac") %in% s)
    needs_deaths    <- function(s) "mortality" %in% s

    # ── Upload slot definitions (fed to the shared upload manager) ──────────
    # No sector selected yet -> no slots at all (matches the original "select
    # at least one sector first" gate; the household slot is not exempt).
    .household_slot_defs <- function(s) {
      if (is.null(s) || length(s) == 0) return(list())

      slots <- list(
        list(key = "household", file_id = "file_household", title = "Main Household",
             checklist_label = "Household", label = "Upload Household Data")
      )

      if (needs_roster(s))
        slots <- c(slots, list(list(key = "roster", file_id = "file_roster", title = "Roster",
                                     label = "Upload Roster / Individual Data")))

      if (needs_health(s))
        slots <- c(slots, list(list(key = "health", file_id = "file_health", title = "Health",
                                     label = "Upload Health Individual Data")))

      if (needs_water(s))
        slots <- c(slots, list(list(key = "water", file_id = "file_water", title = "Water Container",
                                     label = "Upload Water Container Data")))

      if (needs_nutrition(s))
        slots <- c(slots, list(list(key = "nutrition", file_id = "file_nutrition", title = "Nutrition / MUAC",
                                     checklist_label = "Nutrition", label = "Upload Child Nutrition Data")))

      if (needs_woman(s))
        slots <- c(slots, list(list(key = "woman", file_id = "file_woman", title = "Women Health",
                                     checklist_label = "Women", label = "Upload Women Individual Data")))

      if (needs_deaths(s))
        slots <- c(slots, list(list(key = "deaths", file_id = "file_deaths", title = "Mortality",
                                     checklist_label = "Deaths", label = "Upload Mortality / Deaths Data",
                                     extra_inputs = dateInput(
                                       ns("recall_date"), "Recall Period Start Date",
                                       value = Sys.Date() - 90, format = "yyyy-mm-dd"
                                     ))))

      slots
    }

    # ── Dynamic tabsetPanel + upload wiring, both driven by the same slot defs ──
    output$dataset_tabs <- renderUI({
      iphra_upload_tabs_ui(ns, .household_slot_defs(input$sectors))
    })

    uploaded <- iphra_upload_manager_server(
      input, output, session,
      active_slots = reactive({ .household_slot_defs(input$sectors) })
    )

    # ────────────────────────────────────────────────────────────────────────────
    # Reactive storage for uploaded raw data frames
    # ────────────────────────────────────────────────────────────────────────────
    phr_imported <- reactiveVal(FALSE)   # flips TRUE after successful Import

    # ────────────────────────────────────────────────────────────────────────────
    # Import status display
    # ────────────────────────────────────────────────────────────────────────────
    output$import_status <- renderUI({
      checklist <- iphra_upload_status_ui(uploaded, .household_slot_defs(input$sectors))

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
        checklist,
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
