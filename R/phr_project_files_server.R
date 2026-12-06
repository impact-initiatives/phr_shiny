#' Server logic for saving and opening project files
#'
#' Registers the hidden shinyFiles save dialog (`input$save_project`) and the
#' observers behind the "Save Project (As)" and "Open Project" menu items.
#' Apps only supply the file extension and format version (normally from their
#' `app_context()`); the UI needs a hidden `shinyFiles::shinySaveButton`
#' with id `save_project` and a `shiny::fileInput` with id `load_project_file`.
#'
#' @param input,session Shiny objects of the app server.
#' @param file_ext Project file extension without dot.
#' @param file_version Version tag written to saved files.
#' @param volumes Named character vector of roots offered by the save dialog.
#'   Defaults to the user's home directory.
#' @return A function `(path, session)` that saves the project; pass it to
#'   [phr_shell_server()] as `save_project`.
#' @export
phr_project_files_server <- function(input, session,
                                     file_ext = "phr",
                                     file_version = "2.0.0",
                                     volumes = c(Home = fs::path_home())) {
  origin <- function() phrutils::phr_txt("Project File Manager")

  shinyFiles::shinyFileSave(input, "save_project", roots = volumes, session = session)

  save_fun <- function(path, session = shiny::getDefaultReactiveDomain()) {
    phr_save_project_file(path, session = session,
                          file_ext = file_ext, file_version = file_version)
  }

  shiny::observeEvent(input$save_project, {
    phrutils::phr_try({
      save_path <- shinyFiles::parseSavePath(volumes, input$save_project)
      # shinySaveButton also emits an initial "select" state; ignore it.
      shiny::req(nrow(save_path) > 0)

      phrutils::phr_message(phrutils::phr_txt("Save project initiated."), origin = origin())
      written_path <- save_fun(save_path$datapath[1], session = session)

      msg <- paste(phrutils::phr_txt("Project saved to:"), written_path)
      phrutils::phr_message(msg, origin = origin())
      shiny::showNotification(msg, type = "message", duration = 6)
    },
    on_error = "warn",
    origin = phrutils::phr_txt("Project File Manager: Save"),
    hint = phrutils::phr_txt("Check file permissions and session state if save fails."))
  })

  shiny::observeEvent(input$load_project_file, {
    phrutils::phr_try({
      shiny::req(input$load_project_file)
      phrutils::phr_message(phrutils::phr_txt("Load project initiated."), origin = origin())

      file_path <- input$load_project_file$datapath
      if (!file.exists(file_path)) {
        phrutils::phr_error(phrutils::phr_txt("Selected file does not exist."),
                            origin = origin())
        return(NULL)
      }

      phr_load_project_file(file_path, session = session)

      msg <- paste(phrutils::phr_txt("Project loaded:"),
                   phr_get_session(session)$get_project_name())
      phrutils::phr_message(msg, origin = origin())
      shiny::showNotification(msg, type = "message", duration = 6)
    },
    on_error = "warn",
    origin = phrutils::phr_txt("Project File Manager: Load"),
    hint = paste0(phrutils::phr_txt("Ensure file is a valid project file"),
                  " (.", file_ext, ")."))
  })

  invisible(save_fun)
}
