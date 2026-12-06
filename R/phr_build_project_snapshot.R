# Project File I/O ####
#
# A project is persisted as a single RDS file (custom extension) holding a
# snapshot of the serializable parts of `session$userData` set up by
# `phr_init_session()`: the PHRSession's serialized state (project metadata,
# change log and registered module objects), user settings, project
# reactiveValues and the last active tab. Transient parts (flags, temp caches,
# ids) are excluded. R6 objects round-trip provided their class generators are
# loaded at read time. Files written by version 1.x kept modules in a separate
# top-level `modules` list; the loader still accepts that layout, and the
# legacy `iphra_file_version` snapshot key.

#' @title Build a Serializable Snapshot of the Current Session
#' @description
#' Collects the serializable parts of `session$userData` (see file header)
#' into a single named list suitable for `saveRDS()`. R6 objects registered
#' as modules (e.g. `Protocol`) are included directly.
#'
#' @param session Shiny session object.
#' @param file_version Version tag written to the snapshot.
#' @return A named list describing the current project.
#' @keywords internal
phr_build_project_snapshot <- function(session = shiny::getDefaultReactiveDomain(),
                                       file_version = "2.0.0") {
  if (is.null(session)) {
    stop("[PHR::Error] No active Shiny session found; cannot build snapshot.")
  }

  phr_session <- phr_get_session(session)

  # Ensure the PHRSession's project name reflects the reactive `project$name`
  # if the user has renamed the project in the UI.
  project_rv <- session$userData$project
  project_name_rv <- if (!is.null(project_rv)) shiny::isolate(project_rv$name) else NULL
  if (!is.null(project_name_rv) &&
      is.character(project_name_rv) &&
      nzchar(project_name_rv)) {
    tryCatch(phr_session$set_project_name(project_name_rv), error = function(e) NULL)
  }

  settings_snap <- if (!is.null(session$userData$settings)) {
    shiny::isolate(shiny::reactiveValuesToList(session$userData$settings))
  } else {
    list()
  }

  project_snap <- if (!is.null(project_rv)) {
    shiny::isolate(shiny::reactiveValuesToList(project_rv))
  } else {
    list()
  }

  ui_snap <- if (!is.null(session$userData$ui)) {
    ui_rv <- shiny::isolate(shiny::reactiveValuesToList(session$userData$ui))
    # Only preserve stable pieces; drop transient notification queues.
    list(active_tab = ui_rv$active_tab)
  } else {
    list()
  }

  # `modules` (e.g. the Protocol R6 object) now live inside the
  # PHRSession and are written by `phr_session$serialize()`.
  list(
    file_version       = file_version,
    saved_at           = Sys.time(),
    phr_session        = phr_session$serialize(),
    settings           = settings_snap,
    project            = project_snap,
    ui                 = ui_snap
  )
}
