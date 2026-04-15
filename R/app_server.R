

#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_server <- function(input, output, session) {

  # ────────────────────────────────────────────────────────────────────────────
  # CHECKBOX STATUS OBSERVERS
  # ────────────────────────────────────────────────────────────────────────────
  # These observers update the checkbox_status in session state when
  # checkboxes are toggled in the UI. The _master modules will reactively

  # update their status tables based on these values.

  # ---- Data Import Checkbox Observers ----
  # Example: When a data import checkbox is checked, update session state
  # These will be triggered by checkboxInput elements with matching IDs

  shiny::observeEvent(input$household_data_imported_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("data", "household_data_imported",
                                 isTRUE(input$household_data_imported_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$roster_data_imported_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("data", "roster_data_imported",
                                 isTRUE(input$roster_data_imported_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$mortality_data_imported_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("data", "mortality_data_imported",
                                 isTRUE(input$mortality_data_imported_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$nutrition_data_imported_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("data", "nutrition_data_imported",
                                 isTRUE(input$nutrition_data_imported_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$woman_data_imported_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("data", "woman_data_imported",
                                 isTRUE(input$woman_data_imported_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$health_data_imported_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("data", "health_data_imported",
                                 isTRUE(input$health_data_imported_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$water_data_imported_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("data", "water_data_imported",
                                 isTRUE(input$water_data_imported_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  # ---- Cleaning Checkbox Observers ----
  shiny::observeEvent(input$main_cleaning_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("cleaning", "main_cleaning_complete",
                                 isTRUE(input$main_cleaning_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$roster_cleaning_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("cleaning", "roster_cleaning_complete",
                                 isTRUE(input$roster_cleaning_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$mortality_cleaning_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("cleaning", "mortality_cleaning_complete",
                                 isTRUE(input$mortality_cleaning_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$nutrition_cleaning_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("cleaning", "nutrition_cleaning_complete",
                                 isTRUE(input$nutrition_cleaning_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  # ---- Quality Check Checkbox Observers ----
  shiny::observeEvent(input$general_quality_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("quality", "general_quality_complete",
                                 isTRUE(input$general_quality_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$nutrition_quality_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("quality", "nutrition_quality_complete",
                                 isTRUE(input$nutrition_quality_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$muac_quality_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("quality", "muac_quality_complete",
                                 isTRUE(input$muac_quality_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$mortality_quality_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("quality", "mortality_quality_complete",
                                 isTRUE(input$mortality_quality_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$health_quality_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("quality", "health_quality_complete",
                                 isTRUE(input$health_quality_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$fsl_quality_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("quality", "fsl_quality_complete",
                                 isTRUE(input$fsl_quality_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$wash_quality_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("quality", "wash_quality_complete",
                                 isTRUE(input$wash_quality_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$other_quality_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("quality", "other_quality_complete",
                                 isTRUE(input$other_quality_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  # ---- Analysis Checkbox Observers ----
  shiny::observeEvent(input$demographics_analysis_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("analysis", "demographics_analysis_complete",
                                 isTRUE(input$demographics_analysis_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$nutrition_analysis_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("analysis", "nutrition_analysis_complete",
                                 isTRUE(input$nutrition_analysis_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$muac_analysis_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("analysis", "muac_analysis_complete",
                                 isTRUE(input$muac_analysis_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$mortality_analysis_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("analysis", "mortality_analysis_complete",
                                 isTRUE(input$mortality_analysis_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$health_analysis_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("analysis", "health_analysis_complete",
                                 isTRUE(input$health_analysis_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$fsl_analysis_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("analysis", "fsl_analysis_complete",
                                 isTRUE(input$fsl_analysis_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$wash_analysis_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("analysis", "wash_analysis_complete",
                                 isTRUE(input$wash_analysis_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$other_analysis_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("analysis", "other_analysis_complete",
                                 isTRUE(input$other_analysis_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$summary_analysis_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("analysis", "summary_analysis_complete",
                                 isTRUE(input$summary_analysis_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  # ---- Tools Checkbox Observers ----
  shiny::observeEvent(input$household_tools_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("tools", "household_tools_complete",
                                 isTRUE(input$household_tools_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$community_tools_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("tools", "community_tools_complete",
                                 isTRUE(input$community_tools_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$fsl_tools_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("tools", "fsl_tools_complete",
                                 isTRUE(input$fsl_tools_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$health_tools_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("tools", "health_tools_complete",
                                 isTRUE(input$health_tools_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observeEvent(input$wash_tools_complete_checkbox, {
    iphra_try({
      iphra_set_checkbox_status("tools", "wash_tools_complete",
                                 isTRUE(input$wash_tools_complete_checkbox), session)
    }, on_error = "warn", origin = "app_server", hint = "checkbox_status_update")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  # ────────────────────────────────────────────────────────────────────────────
  # SCHEMA MANAGER MODULE
  # ────────────────────────────────────────────────────────────────────────────

  # Initialize schema storage
  iphra_init_schemas(session)

  # Create reactive trigger for schema manager
  schema_trigger <- reactiveVal(NULL)

  # Observer for schema trigger from navbar menu
  observeEvent(input$schema_trigger, {
    iphra_try({
      req(input$schema_trigger)
      trigger_data <- input$schema_trigger
      schema_trigger(list(
        type = trigger_data$type,
        sector = trigger_data$sector
      ))
      iphra_message(
        paste("Schema trigger received:", trigger_data$type,
              if (!is.null(trigger_data$sector)) paste("-", trigger_data$sector) else ""),
        origin = "Schema Manager Trigger"
      )
    },
    on_error = "warn",
    origin = "Schema Manager Trigger"
    )
  })

  # Schema Manager Module Server
  mod_schema_manager_server("schema_manager", schema_trigger)

  # ────────────────────────────────────────────────────────────────────────────
  # CUSTOMIZE LIVELIHOODS MODULE
  # ────────────────────────────────────────────────────────────────────────────

  # Create reactive trigger for customize livelihoods
  customize_livelihoods_trigger <- reactiveVal(NULL)

  # Observer for customize livelihoods trigger from navbar menu
  observeEvent(input$customize_livelihoods_btn, {
    iphra_try({
      customize_livelihoods_trigger(Sys.time())
      iphra_message(
        "Customize Livelihoods menu item clicked",
        origin = "Customize Livelihoods Trigger"
      )
    },
    on_error = "warn",
    origin = "Customize Livelihoods Trigger"
    )
  })

  # Customize Livelihoods Module Server
  mod_customize_livelihoods_server("customize_livelihoods", customize_livelihoods_trigger)

  # ────────────────────────────────────────────────────────────────────────────
  # REPAIR VARIABLE AND VALUE MAPS MODULE
  # ────────────────────────────────────────────────────────────────────────────

  # Create reactive trigger for repair maps
  repair_maps_trigger <- reactiveVal(NULL)

  # Observer for repair maps trigger from navbar menu
  observeEvent(input$repair_maps_trigger, {
    iphra_try({
      req(input$repair_maps_trigger)
      trigger_data <- input$repair_maps_trigger
      repair_maps_trigger(list(
        dataset = trigger_data$dataset
      ))
      iphra_message(
        paste("Repair maps trigger received for dataset:", trigger_data$dataset),
        origin = "Repair Maps Trigger"
      )
    },
    on_error = "warn",
    origin = "Repair Maps Trigger"
    )
  })

  # Repair Maps Module Server
  mod_repair_maps_server("repair_maps", repair_maps_trigger)

  # ────────────────────────────────────────────────────────────────────────────
  # PLACEHOLDER OBSERVERS FOR NEW NAVBAR ITEMS
  # ────────────────────────────────────────────────────────────────────────────
  # These observers handle the new navbar menu items.
  # Most are placeholders for future functionality.

  # File Menu Observers
  observeEvent(input$new_project_btn, {
    iphra_try({
      # TODO: Implement new project creation
      showNotification(iphra_txt("New Project functionality coming soon"), type = "message")
      iphra_message("New Project button clicked (placeholder)", origin = "File Menu")
    }, on_error = "warn", origin = "File Menu: New Project")
  })

  observeEvent(input$save_project_as_btn, {
    iphra_try({
      # TODO: Implement save as dialog
      showNotification(iphra_txt("Save As functionality coming soon"), type = "message")
      iphra_message("Save Project As button clicked (placeholder)", origin = "File Menu")
    }, on_error = "warn", origin = "File Menu: Save As")
  })

  observeEvent(input$import_data_type, {
    iphra_try({
      # TODO: Implement data import dialogs
      showNotification(paste(iphra_txt("Import"), input$import_data_type, iphra_txt("functionality coming soon")), type = "message")
      iphra_message(paste("Import data type:", input$import_data_type, "(placeholder)"), origin = "File Menu")
    }, on_error = "warn", origin = "File Menu: Import Data")
  })

  observeEvent(input$project_properties_btn, {
    iphra_try({
      # TODO: Implement project properties dialog
      showNotification(iphra_txt("Project Properties functionality coming soon"), type = "message")
      iphra_message("Project Properties button clicked (placeholder)", origin = "File Menu")
    }, on_error = "warn", origin = "File Menu: Project Properties")
  })

  observeEvent(input$exit_app_btn, {
    iphra_try({
      # TODO: Implement exit confirmation
      showNotification(iphra_txt("Exit functionality coming soon - close browser tab to exit"), type = "message")
      iphra_message("Exit button clicked (placeholder)", origin = "File Menu")
    }, on_error = "warn", origin = "File Menu: Exit")
  })

  # Edit Menu Observers
  observeEvent(input$undo_btn, {
    iphra_try({
      # TODO: Implement undo functionality
      showNotification(iphra_txt("Undo functionality coming soon"), type = "message")
      iphra_message("Undo button clicked (placeholder)", origin = "Edit Menu")
    }, on_error = "warn", origin = "Edit Menu: Undo")
  })

  observeEvent(input$redo_btn, {
    iphra_try({
      # TODO: Implement redo functionality
      showNotification(iphra_txt("Redo functionality coming soon"), type = "message")
      iphra_message("Redo button clicked (placeholder)", origin = "Edit Menu")
    }, on_error = "warn", origin = "Edit Menu: Redo")
  })

  observeEvent(input$find_replace_btn, {
    iphra_try({
      # TODO: Implement find and replace dialog
      showNotification(iphra_txt("Find and Replace functionality coming soon"), type = "message")
      iphra_message("Find and Replace button clicked (placeholder)", origin = "Edit Menu")
    }, on_error = "warn", origin = "Edit Menu: Find Replace")
  })

  observeEvent(input$clear_all_data_btn, {
    iphra_try({
      # TODO: Implement clear all data with confirmation
      showNotification(iphra_txt("Clear All Data functionality coming soon"), type = "warning")
      iphra_message("Clear All Data button clicked (placeholder)", origin = "Edit Menu")
    }, on_error = "warn", origin = "Edit Menu: Clear All Data")
  })

  observeEvent(input$preferences_btn, {
    iphra_try({
      # TODO: Implement preferences dialog
      showNotification(iphra_txt("Preferences functionality coming soon"), type = "message")
      iphra_message("Preferences button clicked (placeholder)", origin = "Edit Menu")
    }, on_error = "warn", origin = "Edit Menu: Preferences")
  })

  observeEvent(input$debug_toggle, {
    iphra_try({
      # Show Debug Console modal
      showModal(mod_debug_console_ui("debug_console"))
      mod_debug_console_server("debug_console", parent_session = session)
      iphra_message("Debug Console opened", origin = "Edit Menu")
    }, on_error = "warn", origin = "Edit Menu: Debug Console")
  })

  # View Menu Observers
  observeEvent(input$zoom_level, {
    iphra_try({
      # TODO: Implement zoom functionality
      zoom <- input$zoom_level
      showNotification(paste(iphra_txt("Zoom:"), zoom, "%", iphra_txt("(coming soon)")), type = "message")
      iphra_message(paste("Zoom level set to:", zoom, "(placeholder)"), origin = "View Menu")
    }, on_error = "warn", origin = "View Menu: Zoom")
  })

  observeEvent(input$toggle_sidebar_btn, {
    iphra_try({
      # TODO: Implement sidebar toggle
      showNotification(iphra_txt("Toggle Sidebar functionality coming soon"), type = "message")
      iphra_message("Toggle Sidebar button clicked (placeholder)", origin = "View Menu")
    }, on_error = "warn", origin = "View Menu: Toggle Sidebar")
  })

  observeEvent(input$toggle_status_bar_btn, {
    iphra_try({
      # TODO: Implement status bar toggle
      showNotification(iphra_txt("Toggle Status Bar functionality coming soon"), type = "message")
      iphra_message("Toggle Status Bar button clicked (placeholder)", origin = "View Menu")
    }, on_error = "warn", origin = "View Menu: Toggle Status Bar")
  })

  observeEvent(input$theme_select, {
    iphra_try({
      # TODO: Implement theme switching
      theme <- input$theme_select
      showNotification(paste(iphra_txt("Theme:"), theme, iphra_txt("(coming soon)")), type = "message")
      iphra_message(paste("Theme selected:", theme, "(placeholder)"), origin = "View Menu")
    }, on_error = "warn", origin = "View Menu: Theme")
  })

  # Export Menu Observers
  observeEvent(input$export_doc, {
    iphra_try({
      # TODO: Implement document export
      doc_type <- input$export_doc
      showNotification(paste(iphra_txt("Export"), doc_type, iphra_txt("coming soon")), type = "message")
      iphra_message(paste("Export document:", doc_type, "(placeholder)"), origin = "Export Menu")
    }, on_error = "warn", origin = "Export Menu: Document")
  })

  observeEvent(input$export_data, {
    iphra_try({
      # TODO: Implement data export
      data_type <- input$export_data
      showNotification(paste(iphra_txt("Export"), data_type, iphra_txt("data coming soon")), type = "message")
      iphra_message(paste("Export data:", data_type, "(placeholder)"), origin = "Export Menu")
    }, on_error = "warn", origin = "Export Menu: Data")
  })

  observeEvent(input$export_analysis, {
    iphra_try({
      # TODO: Implement analysis export
      analysis_type <- input$export_analysis
      showNotification(paste(iphra_txt("Export"), analysis_type, iphra_txt("analysis coming soon")), type = "message")
      iphra_message(paste("Export analysis:", analysis_type, "(placeholder)"), origin = "Export Menu")
    }, on_error = "warn", origin = "Export Menu: Analysis")
  })

  observeEvent(input$export_ppt, {
    iphra_try({
      # TODO: Implement PPT export
      showNotification(iphra_txt("PowerPoint export coming soon"), type = "message")
      iphra_message("Export PPT button clicked (placeholder)", origin = "Export Menu")
    }, on_error = "warn", origin = "Export Menu: PPT")
  })

  observeEvent(input$export_all_btn, {
    iphra_try({
      # TODO: Implement export all
      showNotification(iphra_txt("Export All functionality coming soon"), type = "message")
      iphra_message("Export All button clicked (placeholder)", origin = "Export Menu")
    }, on_error = "warn", origin = "Export Menu: Export All")
  })

  observeEvent(input$export_format, {
    iphra_try({
      # TODO: Implement export format selection
      format <- input$export_format
      showNotification(paste(iphra_txt("Export format set to:"), format), type = "message")
      iphra_message(paste("Export format set:", format, "(placeholder)"), origin = "Export Menu")
    }, on_error = "warn", origin = "Export Menu: Format")
  })

  # Help Menu Observers
  observeEvent(input$documentation_btn, {
    iphra_try({
      # TODO: Open documentation
      showNotification(iphra_txt("Documentation coming soon"), type = "message")
      iphra_message("Documentation button clicked (placeholder)", origin = "Help Menu")
    }, on_error = "warn", origin = "Help Menu: Documentation")
  })

  observeEvent(input$tutorials_btn, {
    iphra_try({
      # TODO: Open tutorials
      showNotification(iphra_txt("Tutorials coming soon"), type = "message")
      iphra_message("Tutorials button clicked (placeholder)", origin = "Help Menu")
    }, on_error = "warn", origin = "Help Menu: Tutorials")
  })

  observeEvent(input$keyboard_shortcuts_btn, {
    iphra_try({
      # TODO: Show keyboard shortcuts modal
      showNotification(iphra_txt("Keyboard Shortcuts coming soon"), type = "message")
      iphra_message("Keyboard Shortcuts button clicked (placeholder)", origin = "Help Menu")
    }, on_error = "warn", origin = "Help Menu: Keyboard Shortcuts")
  })

  observeEvent(input$report_issue_btn, {
    iphra_try({
      # TODO: Open issue reporting dialog or link
      showNotification(iphra_txt("Report Issue functionality coming soon"), type = "message")
      iphra_message("Report Issue button clicked (placeholder)", origin = "Help Menu")
    }, on_error = "warn", origin = "Help Menu: Report Issue")
  })

  observeEvent(input$check_updates_btn, {
    iphra_try({
      # TODO: Check for updates
      showNotification(iphra_txt("Check for Updates functionality coming soon"), type = "message")
      iphra_message("Check Updates button clicked (placeholder)", origin = "Help Menu")
    }, on_error = "warn", origin = "Help Menu: Check Updates")
  })

  observeEvent(input$about_btn, {
    iphra_try({
      # Show about dialog
      showModal(modalDialog(
        title = iphra_txt("About IPHRA"),
        tagList(
          h3("IPHRA - Integrated Public Health Risk Assessment"),
          p(iphra_txt("Version: 0.0.0.9000")),
          p(iphra_txt("A Shiny application for conducting Integrated Public Health Risk Assessments.")),
          hr(),
          p(tags$strong(iphra_txt("Author:")), " Saeed Rahman"),
          p(tags$strong(iphra_txt("License:")), " CC BY 4.0"),
          hr(),
          p(iphra_txt("Provides tools for survey design, data collection monitoring, quality assurance, data cleaning, analysis, and reporting for multi-sectoral humanitarian health assessments."))
        ),
        footer = modalButton(iphra_txt("Close")),
        easyClose = TRUE
      ))
      iphra_message("About dialog opened", origin = "Help Menu")
    }, on_error = "warn", origin = "Help Menu: About")
  })

  # ────────────────────────────────────────────────────────────────────────────
  # MODULE SERVERS
  # ────────────────────────────────────────────────────────────────────────────

  # Your application server logic

  # GLOBAL ####

  # ---- Initialize Session State ----
  iphra_session <- iphra_init_session(session)

  # iphra_get_log_store(session)

  # ---- Global Language Selection ---
  observeEvent(input$global_language, {
    iphra_try({

      # 1️⃣ VALIDATION
      if (is.null(input$global_language)) {
        iphra_warning(
          iphra_txt("Language input is NULL — skipping update."),
          origin = iphra_txt("Global Language Selector")
        )
        return(NULL)
      }

      # 2️⃣ CORE LOGIC
      # ---- Future: this will set the session-wide language ---
      # session$userData$lang(input$global_language)
      # iphra_current_lang <<- input$global_language  # (temporary fallback until session connected)

      iphra_message(
        paste(
          iphra_txt("Language selection changed to:"),
          input$global_language
        ),
        origin = iphra_txt("Global Language Selector")
      )

      # ---- Dummy placeholder behavior for now ---
      # (In future: trigger UI text refresh or reactive translation re-render)
      iphra_message(
        iphra_txt("Dummy mode: UI text translations not yet reactive."),
        origin = iphra_txt("Global Language Selector")
      )

      # 3️⃣ RESULT HANDLING
      iphra_message(
        iphra_txt("Language selection update processed successfully."),
        origin = iphra_txt("Global Language Selector")
      )

    },
    on_error = "warn",
    origin = iphra_txt("Global Language Selector"),
    hint = iphra_txt("Verify input ID or future session$userData$lang connection if this fails.")
    )
  })

  # GUIDANCE ####

  mod_guidance_server("guidance")

  # RESEARCH CYCLE TRACKING

  mod_research_tracking_server("research_tracking")

  # GOALS AND OBJECTIVES ####

  mod_goals_server("goals", reference_objectives)

  # TOOLS ####

  mod_tools_master_server("tools_master")

  mod_tools_household_server("tools_household")

  mod_tools_community_server("tools_community")

  mod_tools_health_server("tools_health")

  mod_tools_fsl_server("tools_fsl")

  mod_tools_wash_server("tools_wash")

  # PLANNING ####

  mod_planning_sample_size_server("planning_sample_size")

  # mod_sampling_household_server("sampling_household")

  # DATA ####

  mod_data_master_server("data_master")

  mod_data_household_server("data_household")

  mod_data_community_kii_server("data_community_kii")

  mod_data_community_obs_server("data_community_obs")

  mod_data_fsl_kii_server("data_fsl_kii")

  mod_data_wash_kii_server("data_wash_kii")

  mod_data_nut_kii_server("data_nut_kii")

  mod_data_health_kii_server("data_health_kii")

  mod_data_water_obs_server("data_water_obs")

  mod_data_latrine_obs_server("data_latrine_obs")

  mod_data_healthfacility_obs_server("data_healthfacility_obs")

  mod_data_livelihoods_obs_server("data_livelihoods_obs")

  mod_data_nutfacility_obs_server("data_nutfacility_obs")

  # CLEANING LOGS ####

  mod_cleaning_log_master_server("cleaning_log_master")

  mod_cleaning_log_main_server("cleaning_log_main")

  mod_cleaning_log_roster_server("cleaning_log_roster")

  mod_cleaning_log_health_server("cleaning_log_health")

  mod_cleaning_log_nut_server("cleaning_log_nut")

  mod_cleaning_log_water_server("cleaning_log_water")

  mod_cleaning_log_woman_server("cleaning_log_woman")

  mod_cleaning_log_mortality_server("cleaning_log_mortality")

  mod_cleaning_log_community_kii_server("cleaning_log_community_kii")

  mod_cleaning_log_fsl_kii_server("cleaning_log_fsl_kii")

  mod_cleaning_log_wash_kii_server("cleaning_log_wash_kii")

  mod_cleaning_log_wash_kii_server("cleaning_log_wash_kii")

  mod_cleaning_log_health_kii_server("cleaning_log_health_kii")

  mod_cleaning_log_nut_kii_server("cleaning_log_nut_kii")

  mod_cleaning_log_community_obs_server("cleaning_log_community_obs")

  mod_cleaning_log_health_obs_server("cleaning_log_health_obs")

  mod_cleaning_log_nut_obs_server("cleaning_log_nut_obs")

  mod_cleaning_log_water_obs_server("cleaning_log_water_obs")

  mod_cleaning_log_latrine_obs_server("cleaning_log_latrine_obs")

  mod_cleaning_log_livelihoods_obs_server("cleaning_log_livelihoods_obs")

  mod_cleaning_log_graves_obs_server("cleaning_log_graves_obs")

  # DELETION LOGS ####

  mod_deletion_log_main_server("deletion_log_main")

  mod_deletion_log_roster_server("deletion_log_roster")

  mod_deletion_log_health_server("deletion_log_health")

  mod_deletion_log_nut_server("deletion_log_nut")

  mod_deletion_log_water_server("deletion_log_water")

  mod_deletion_log_woman_server("deletion_log_woman")

  mod_deletion_log_mortality_server("deletion_log_mortality")

  mod_deletion_log_community_kii_server("deletion_log_community_kii")

  mod_deletion_log_fsl_kii_server("deletion_log_fsl_kii")

  mod_deletion_log_wash_kii_server("deletion_log_wash_kii")

  mod_deletion_log_wash_kii_server("deletion_log_wash_kii")

  mod_deletion_log_health_kii_server("deletion_log_health_kii")

  mod_deletion_log_nut_kii_server("deletion_log_nut_kii")

  mod_deletion_log_community_obs_server("deletion_log_community_obs")

  mod_deletion_log_health_obs_server("deletion_log_health_obs")

  mod_deletion_log_nut_obs_server("deletion_log_nut_obs")

  mod_deletion_log_water_obs_server("deletion_log_water_obs")

  mod_deletion_log_latrine_obs_server("deletion_log_latrine_obs")

  mod_deletion_log_livelihoods_obs_server("deletion_log_livelihoods_obs")

  mod_deletion_log_graves_obs_server("deletion_log_graves_obs")

  # DATA ANALYSIS PLAN ####

  mod_dap_quant_server("dap_quant")

  mod_dap_qual_server("dap_qual")

  # MONITORING ####

  mod_monitoring_tracking_server("monitoring_tracking")

  mod_monitoring_spatial_check_server("monitoring_spatial_check")

  # QUALITY ####

  mod_quality_master_server("quality_master")

  mod_quality_general_server("quality_general")

  mod_quality_health_server("quality_health")

  mod_quality_mortality_server("quality_mortality")

  mod_quality_muac_server("quality_muac")

  mod_quality_nut_server("quality_nut")

  mod_quality_wash_server("quality_wash")

  mod_quality_fsl_server("quality_fsl")

  mod_quality_other_server("quality_other")

  # ANALYSIS ####

  mod_analysis_master_server("analysis_master")

  mod_analysis_summary_server("analysis_summary")

  mod_analysis_demographics_server("analysis_demographics")

  mod_analysis_fsl_server("analysis_fsl")

  mod_analysis_health_server("analysis_health")

  mod_analysis_wash_server("analysis_wash")

  mod_analysis_nut_server("analysis_nut")

  mod_analysis_muac_server("analysis_muac")

  mod_analysis_mortality_server("analysis_mortality")

  mod_analysis_other_server("analysis_other")

  mod_analysis_qual_fsl_server("analysis_qual_fsl")

  mod_analysis_qual_health_server("analysis_qual_health")

  mod_analysis_qual_nutrition_server("analysis_qual_nutrition")

  mod_analysis_qual_wash_server("analysis_qual_wash")

  mod_analysis_qual_shelter_other_server("analysis_qual_shelter_other")

  # INTEGRATED ANALYSIS SUMMARY ####

  mod_integrated_analysis_summary_server("integrated_analysis_summary")

  # PROJECT FILE MANAGEMENT ####

  # ---- Save Project Handler ----
  observeEvent(input$save_project_btn, {
    iphra_try({
      # ────────────────────────────────────────────────
      # 1️⃣ VALIDATION & PRECONDITIONS
      # ────────────────────────────────────────────────
      iphra_message(
        iphra_txt("Save project initiated."),
        origin = iphra_txt("Project File Manager")
      )

      # ────────────────────────────────────────────────
      # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
      # ────────────────────────────────────────────────
      # In production, this would trigger a download dialog
      # For now, save to a temp file for demonstration
      temp_path <- tempfile(
        pattern = paste0(iphra_session$get_project_name(), "_"),
        fileext = ".rds"
      )
      iphra_session$save_project(temp_path)

      iphra_message(
        paste(iphra_txt("Project saved to:"), temp_path),
        origin = iphra_txt("Project File Manager")
      )

      # ────────────────────────────────────────────────
      # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
      # ────────────────────────────────────────────────
      iphra_message(
        iphra_txt("Project save completed successfully."),
        origin = iphra_txt("Project File Manager")
      )
    },
    on_error = "warn",
    origin = iphra_txt("Project File Manager: Save"),
    hint = iphra_txt("Check file permissions and session state if save fails.")
    )
  })

  # ---- Load Project Handler ----
  observeEvent(input$load_project_file, {
    iphra_try({
      # ────────────────────────────────────────────────
      # 1️⃣ VALIDATION & PRECONDITIONS
      # ────────────────────────────────────────────────
      req(input$load_project_file)

      iphra_message(
        iphra_txt("Load project initiated."),
        origin = iphra_txt("Project File Manager")
      )

      file_path <- input$load_project_file$datapath

      if (!file.exists(file_path)) {
        iphra_error(
          iphra_txt("Selected file does not exist."),
          origin = iphra_txt("Project File Manager")
        )
        return(NULL)
      }

      # ────────────────────────────────────────────────
      # 2️⃣ CORE LOGIC / MAIN FUNCTIONALITY
      # ────────────────────────────────────────────────
      iphra_session$load_project(file_path)

      iphra_message(
        paste(iphra_txt("Project loaded:"), iphra_session$get_project_name()),
        origin = iphra_txt("Project File Manager")
      )

      # ────────────────────────────────────────────────
      # 3️⃣ RESULT HANDLING / OUTPUT ACTIONS
      # ────────────────────────────────────────────────
      iphra_message(
        iphra_txt("Project load completed successfully."),
        origin = iphra_txt("Project File Manager")
      )
    },
    on_error = "warn",
    origin = iphra_txt("Project File Manager: Load"),
    hint = iphra_txt("Ensure file is a valid IPHRA project file (.rds or .json).")
    )
  })

  # LOGGING ####

  # output$log_table <- renderTable({
  #   iphra_get_logs()()
  # })

  }
