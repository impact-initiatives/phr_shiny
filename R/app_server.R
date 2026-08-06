

#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_server <- function(input, output, session) {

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
  iphra_wire_placeholder(input, "new_project_btn", "New Project", "File Menu")

  observeEvent(input$save_project_as_btn, {
    iphra_try({
      showModal(modalDialog(
        title = iphra_txt("Save Project As"),
        textInput("save_as_project_name", iphra_txt("Project name"),
                  value = iphra_session$get_project_name()),
        footer = tagList(
          modalButton(iphra_txt("Cancel")),
          tags$a(
            id = "save_as_confirm_btn", href = "#", class = "btn btn-primary",
            onclick = "Shiny.setInputValue('save_as_confirm_btn', Date.now());",
            iphra_txt("Save")
          )
        )
      ))
    }, on_error = "warn", origin = "File Menu: Save As")
  })

  observeEvent(input$save_as_confirm_btn, {
    iphra_try({
      req(nzchar(trimws(input$save_as_project_name)))
      iphra_session$set_project_name(trimws(input$save_as_project_name))
      removeModal()
      shinyjs::runjs("document.getElementById('save_project_as_download').click();")
    }, on_error = "warn", origin = "File Menu: Save As")
  })

  observeEvent(input$import_data_type, {
    iphra_try({
      # TODO: Implement data import dialogs
      showNotification(paste(iphra_txt("Import"), input$import_data_type, iphra_txt("functionality coming soon")), type = "message")
      iphra_message(paste("Import data type:", input$import_data_type, "(placeholder)"), origin = "File Menu")
    }, on_error = "warn", origin = "File Menu: Import Data")
  })

  iphra_wire_placeholder(input, "project_properties_btn", "Project Properties", "File Menu")

  iphra_wire_placeholder(input, "exit_app_btn", "Exit", "File Menu",
                          notify_text = "Exit functionality coming soon - close browser tab to exit")

  # Edit Menu Observers
  iphra_wire_placeholder(input, "undo_btn", "Undo", "Edit Menu")

  iphra_wire_placeholder(input, "redo_btn", "Redo", "Edit Menu")

  iphra_wire_placeholder(input, "find_replace_btn", "Find and Replace", "Edit Menu")

  iphra_wire_placeholder(input, "clear_all_data_btn", "Clear All Data", "Edit Menu",
                          notify_type = "warning")

  iphra_wire_placeholder(input, "preferences_btn", "Preferences", "Edit Menu")

  observeEvent(input$debug_toggle, {
    iphra_try({
      # Show Debug Console modal
      showModal(mod_debug_console_ui("debug_console"))
      mod_debug_console_server("debug_console", parent_session = session)
      iphra_message("Debug Console opened", origin = "Edit Menu")
    }, on_error = "warn", origin = "Edit Menu: Debug Console")
  })

  # View Menu Observers
  iphra_wire_placeholder(input, "toggle_sidebar_btn", "Toggle Sidebar", "View Menu")

  iphra_wire_placeholder(input, "toggle_status_bar_btn", "Toggle Status Bar", "View Menu")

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

  iphra_wire_placeholder(input, "export_ppt", "Export PPT", "Export Menu",
                          notify_text = "PowerPoint export coming soon")

  iphra_wire_placeholder(input, "export_all_btn", "Export All", "Export Menu")

  observeEvent(input$export_format, {
    iphra_try({
      # TODO: Implement export format selection
      format <- input$export_format
      showNotification(paste(iphra_txt("Export format set to:"), format), type = "message")
      iphra_message(paste("Export format set:", format, "(placeholder)"), origin = "Export Menu")
    }, on_error = "warn", origin = "Export Menu: Format")
  })

  # Help Menu Observers
  iphra_wire_placeholder(input, "documentation_btn", "Documentation", "Help Menu",
                          notify_text = "Documentation coming soon")

  iphra_wire_placeholder(input, "tutorials_btn", "Tutorials", "Help Menu",
                          notify_text = "Tutorials coming soon")

  iphra_wire_placeholder(input, "keyboard_shortcuts_btn", "Keyboard Shortcuts", "Help Menu",
                          notify_text = "Keyboard Shortcuts coming soon")

  iphra_wire_placeholder(input, "report_issue_btn", "Report Issue", "Help Menu")

  iphra_wire_placeholder(input, "check_updates_btn", "Check Updates", "Help Menu",
                          notify_text = "Check for Updates functionality coming soon")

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
      # Store the selection in this session's own settings (iphra_txt() reads
      # it from here). Full reactive UI re-render on language change is a
      # separate, not-yet-built feature - see "Dummy placeholder" below.
      settings <- iphra_get_settings(session)
      settings$language <- input$global_language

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

  # DATA ####

  mod_data_household_server("data_household")

  mod_data_validation_server("data_validation")

  mod_cleaning_log_main_server("cleaning_log_main")

  mod_quality_checks_server("quality_checks")

  mod_analysis_dap_server("analysis_dap")

  # PROGRESS DASHBOARD ####

  mod_data_master_server("data_master")

  mod_cleaning_log_master_server("cleaning_log_master")

  mod_quality_master_server("quality_master")

  mod_analysis_master_server("analysis_master")

  mod_tools_master_server("tools_master")

  # PROJECT FILE MANAGEMENT ####

  # ---- Save Project Handler(s) ----
  # Both "Save Project" and "Save Project As" use Shiny's downloadHandler so
  # the file goes through the browser's normal download flow (lands in the
  # user's Downloads folder, or wherever they configure downloads to go)
  # instead of a server-side temp path.
  .save_project_content <- function(file) {
    iphra_try({
      iphra_message(
        iphra_txt("Save project initiated."),
        origin = iphra_txt("Project File Manager")
      )

      iphra_snapshot_checkbox_status(session)
      saveRDS(iphra_session$serialize(), file)

      iphra_message(
        iphra_txt("Project save completed successfully."),
        origin = iphra_txt("Project File Manager")
      )
    },
    on_error = "warn",
    origin = iphra_txt("Project File Manager: Save"),
    hint = iphra_txt("Check file permissions and session state if save fails.")
    )
  }

  output$save_project_btn <- downloadHandler(
    filename = function() {
      paste0(iphra_session$get_project_name(), "_",
             format(Sys.time(), "%Y%m%d_%H%M%S"), ".rds")
    },
    content = .save_project_content
  )

  # "Save Project As": prompt for a project name, then trigger the same
  # download flow via a hidden downloadLink (app_ui.R: save_project_as_download).
  # Since the link sits in a display:none wrapper, Shiny would otherwise treat
  # it as hidden and suspend it, leaving the href empty when JS clicks it.
  output$save_project_as_download <- downloadHandler(
    filename = function() {
      paste0(iphra_session$get_project_name(), "_",
             format(Sys.time(), "%Y%m%d_%H%M%S"), ".rds")
    },
    content = .save_project_content
  )
  outputOptions(output, "save_project_as_download", suspendWhenHidden = FALSE)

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
      iphra_restore_checkbox_status(session)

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
