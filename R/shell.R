#' Server logic of the application shell (menu bar)
#'
#' Registers the menu observers shared by all PHR apps: quick save ("Save
#' Project" saves silently to the known path, else opens the hidden shinyFiles
#' save dialog), the debug console, the About dialog, and "coming soon"
#' notices for menu items that are not implemented yet.
#'
#' @param input,session Shiny objects of the app server.
#' @param save_project Function `(path, session)` writing the project file and
#'   returning the written path.
#' @param log_prefix File name prefix of downloaded logs.
#' @param about `NULL` or a function returning the About modal body (tags).
#' @param about_title Title of the About modal.
#' @param placeholders Named list `input id -> c(message, origin)` of menu
#'   items that only show a notice. Defaults to [phr_shell_placeholders()].
#' @param lang_r Reactive returning the active UI language (used by the
#'   livelihoods editor).
#' @details The menu item with input id `context_settings_btn` ("Settings >
#'   Context Settings") opens the [mod_phr_context_settings_server()] modal
#'   (Demographics, Livelihoods and WASH tabs). The legacy
#'   `customize_livelihoods_btn` id opens it on the Livelihoods tab.
#' @return Invisibly `NULL`.
#' @export
phr_shell_server <- function(input, session, save_project, log_prefix = "phr_logs_",
                             about = NULL, about_title = "About",
                             placeholders = phr_shell_placeholders(),
                             lang_r = function() "en") {
  notice <- function(msg, origin, type = "message") {
    phrutils::phr_try({
      shiny::showNotification(phrutils::phr_txt(msg), type = type)
      phrutils::phr_message(paste(msg, "(placeholder)"), origin = origin)
    }, on_error = "warn", origin = origin)
  }

  for (id in names(placeholders)) {
    local({
      ip <- id
      ph <- placeholders[[ip]]
      shiny::observeEvent(input[[ip]], notice(ph[[1]], ph[[2]]), ignoreInit = TRUE)
    })
  }

  # Selection-style items: the clicked value is part of the notice.
  value_notice <- function(id, fmt, origin) {
    shiny::observeEvent(input[[id]], {
      notice(sprintf(fmt, input[[id]]), origin)
    }, ignoreInit = TRUE)
  }
  value_notice("import_data_type", "Import %s functionality coming soon", "File Menu: Import Data")
  value_notice("theme_select", "Theme: %s (coming soon)", "View Menu: Theme")
  value_notice("export_doc", "Export %s coming soon", "Export Menu: Document")
  value_notice("export_data", "Export %s data coming soon", "Export Menu: Data")
  value_notice("export_analysis", "Export %s analysis coming soon", "Export Menu: Analysis")
  value_notice("export_format", "Export format set to: %s", "Export Menu: Format")

  shiny::observeEvent(input$save_project_as_btn, {
    # The menu item opens the hidden shinyFiles dialog via onclick; this
    # observer only swallows the click.
  })

  shiny::observeEvent(input$save_project_btn, {
    phrutils::phr_try({
      current_path <- shiny::isolate(session$userData$project$path)
      is_writable_dir <- function(p) {
        d <- dirname(p)
        dir.exists(d) && file.access(d, mode = 2) == 0
      }
      if (is.character(current_path) && length(current_path) == 1 &&
          nzchar(current_path) && is_writable_dir(current_path)) {
        written_path <- save_project(current_path, session = session)
        msg <- paste(phrutils::phr_txt("Project saved to:"), written_path)
        phrutils::phr_message(msg, origin = phrutils::phr_txt("Project File Manager"))
        shiny::showNotification(msg, type = "message", duration = 6)
      } else {
        session$sendCustomMessage("phr_click_element", "save_project")
      }
    },
    on_error = "warn",
    origin = phrutils::phr_txt("Project File Manager: Save"),
    hint = phrutils::phr_txt("Check file permissions and session state if save fails."))
  })

  shiny::observeEvent(input$debug_toggle, {
    phrutils::phr_try({
      shiny::showModal(mod_phr_log_viewer_ui("log_viewer"))
      phrutils::phr_message("Debug Console opened", origin = "File Menu")
    }, on_error = "warn", origin = "File Menu: Debug Console")
  })
  mod_phr_log_viewer_server(
    "log_viewer", get_session = phr_get_session, file_prefix = log_prefix,
    open = function() input$debug_toggle
  )

  # The legacy `customize_livelihoods_btn` id also opens the modal.
  mod_phr_context_settings_server(
    "context", lang_r = lang_r,
    open = function() {
      a <- input$context_settings_btn
      b <- input$customize_livelihoods_btn
      if (is.null(a) && is.null(b)) NULL else paste(a %||% 0, b %||% 0)
    },
    open_tab = function() {
      a <- input$context_settings_btn %||% 0
      b <- input$customize_livelihoods_btn %||% 0
      if (b > a) "livelihoods" else "demographics"
    }
  )

  if (is.function(about)) {
    shiny::observeEvent(input$about_btn, {
      phrutils::phr_try({
        shiny::showModal(shiny::modalDialog(
          title = phrutils::phr_txt(about_title), about(),
          footer = shiny::modalButton(phrutils::phr_txt("Close")), easyClose = TRUE
        ))
        phrutils::phr_message("About dialog opened", origin = "Help Menu")
      }, on_error = "warn", origin = "Help Menu: About")
    })
  }
  invisible(NULL)
}

#' Menu items that only show a "coming soon" notice
#'
#' @return Named list `input id -> c(message, origin)`.
#' @export
phr_shell_placeholders <- function() {
  list(
    new_project_btn = c("New Project functionality coming soon", "File Menu: New Project"),
    project_properties_btn = c("Project Properties functionality coming soon", "File Menu: Project Properties"),
    exit_app_btn = c("Exit functionality coming soon - close browser tab to exit", "File Menu: Exit"),
    undo_btn = c("Undo functionality coming soon", "Edit Menu: Undo"),
    redo_btn = c("Redo functionality coming soon", "Edit Menu: Redo"),
    find_replace_btn = c("Find and Replace functionality coming soon", "Edit Menu: Find Replace"),
    clear_all_data_btn = c("Clear All Data functionality coming soon", "Edit Menu: Clear All Data"),
    preferences_btn = c("Preferences functionality coming soon", "Edit Menu: Preferences"),
    toggle_sidebar_btn = c("Toggle Sidebar functionality coming soon", "View Menu: Toggle Sidebar"),
    toggle_status_bar_btn = c("Toggle Status Bar functionality coming soon", "View Menu: Toggle Status Bar"),
    export_ppt = c("PowerPoint export coming soon", "Export Menu: PPT"),
    export_all_btn = c("Export All functionality coming soon", "Export Menu: Export All"),
    documentation_btn = c("Documentation coming soon", "Help Menu: Documentation"),
    tutorials_btn = c("Tutorials coming soon", "Help Menu: Tutorials"),
    keyboard_shortcuts_btn = c("Keyboard Shortcuts coming soon", "Help Menu: Keyboard Shortcuts"),
    report_issue_btn = c("Report Issue functionality coming soon", "Help Menu: Report Issue"),
    check_updates_btn = c("Check for Updates functionality coming soon", "Help Menu: Check Updates")
  )
}
