#' @title Restore Session State from a Project File
#' @description
#' Reads a project file previously written by
#' [phr_save_project_file()] and reinitializes the current session's
#' serializable state:
#'
#' * The `PHRSession` R6 object is repopulated via `deserialize()`.
#' * `session$userData$settings` and `session$userData$project`
#'   reactiveValues are updated key-by-key so existing reactive dependencies
#'   fire correctly.
#' * Each entry in the saved `modules` list is re-registered with
#'   [phr_set_module()], which stores the object and bumps its reactive
#'   version counter so downstream `phr_get_module_reactive()` consumers
#'   pick up the loaded object.
#'
#' Purely transient parts of the session (flags, temp caches, session ids)
#' are left untouched and continue to be managed by `phr_init_session()`.
#'
#' @param path Character. Path to a project file.
#' @param session Shiny session object.
#' @return Invisibly returns the loaded snapshot list.
#' @export
phr_load_project_file <- function(path,
                                  session = shiny::getDefaultReactiveDomain()) {
  if (!is.character(path) || length(path) != 1 || !nzchar(path)) {
    stop("[PHR::Error] path must be a single non-empty character string.")
  }
  if (!file.exists(path)) {
    stop(paste0("[PHR::Error] File not found: ", path))
  }

  snapshot <- tryCatch(
    readRDS(path),
    error = function(e) {
      stop(paste0(
        "[PHR::Error] Could not read '", path,
        "' as a project file: ", conditionMessage(e),
        ". If the error mentions an unknown class (e.g. Protocol), ",
        "make sure the 'phr' package that defined it is installed and loaded."
      ))
    }
  )

  if (!is.list(snapshot)) {
    stop("[PHR::Error] Loaded file did not contain a project snapshot.")
  }

  # Signal to observers that a load is in progress; they may want to skip
  # marking the session dirty while restoring state.
  if (!is.null(session) && !is.null(session$userData$flags)) {
    session$userData$flags$load_in_progress <- TRUE
    on.exit({
      if (!is.null(session$userData$flags)) {
        session$userData$flags$load_in_progress <- FALSE
      }
    }, add = TRUE)
  }

  phr_session <- phr_get_session(session)

  # 1. PHRSession serialized state (project metadata + modules). Legacy
  #    (1.x) payloads carry no modules here; they are restored by step 5.
  if (!is.null(snapshot$phr_session) && is.list(snapshot$phr_session)) {
    phr_session$deserialize(snapshot$phr_session, merge = FALSE)
  }

  # 2. Settings (transient reactiveValues, but user preferences persist)
  if (is.list(snapshot$settings) && !is.null(session$userData$settings)) {
    for (key in names(snapshot$settings)) {
      session$userData$settings[[key]] <- snapshot$settings[[key]]
    }
  }

  # 3. Project reactiveValues (name, description, data pointers, params, ...)
  if (is.list(snapshot$project) && !is.null(session$userData$project)) {
    for (key in names(snapshot$project)) {
      session$userData$project[[key]] <- snapshot$project[[key]]
    }
    session$userData$project$path <- path
  }

  # 4. UI state (last active tab)
  if (is.list(snapshot$ui) && !is.null(session$userData$ui) &&
      !is.null(snapshot$ui$active_tab)) {
    session$userData$ui$active_tab <- snapshot$ui$active_tab
  }

  # 5. Legacy (file version 1.x) snapshots stored modules in a top-level
  #    `modules` list; register them in the PHRSession (this bumps their
  #    reactive signals). Newer files carry modules inside `phr_session`,
  #    restored by `deserialize()` above.
  if (is.list(snapshot$modules)) {
    for (module_name in names(snapshot$modules)) {
      module_obj <- snapshot$modules[[module_name]]
      if (!is.null(module_obj)) {
        phr_set_module(module_name, module_obj, session = session)
      }
    }
  }

  phr_set_unsaved_changes(FALSE, session)

  # Signal modules that a project has been fully loaded so they can restore
  # their local reactive state (e.g. selected objectives, metadata inputs).
  if (!is.null(session) && !is.null(session$userData$flags)) {
    session$userData$flags$project_loaded <-
      (session$userData$flags$project_loaded %||% 0L) + 1L
  }

  invisible(snapshot)
}
