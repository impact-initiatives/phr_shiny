#' Session state access
#'
#' Helpers managing the standard session structure stored in
#' `session$userData`: a [PHRSession] (module registry + project state) plus
#' transient `settings`, `project`, `ui`, `flags` and `temp` reactiveValues.
#'
#' Call [phr_configure_session()] once at app start-up to tell the package
#' which app is hosting it and to supply extra default settings; sessions
#' that are accessed before being initialised are then initialised lazily.
#'
#' @name phr_session_state
#' @param session Shiny session object.
#' @param project_name Optional project name for new sessions.
#' @param module_name Character string identifying a registered module.
#' @param module_object The module object to store.
#' @param has_changes Logical; whether there are unsaved changes.
#' @param app_package Name of the host app package (for version and
#'   translations lookup), or `NULL`.
#' @param settings Named list of extra default entries for
#'   `session$userData$settings`.
#' @param livelihoods Optional list configuring the livelihoods mapping (see
#'   [phr_get_livelihoods_mapping()]): `default_mapping`, a data frame with
#'   columns `variable` and `category` (optionally `dataset` and `value`), and
#'   `categories`, a character vector of valid category names. Apps that do
#'   not use the mapping leave it `NULL`; the Livelihoods tab of the Context
#'   Settings modal then has no categories to choose from.
#' @param alias_module Module name whose reactive signal is exposed as
#'   `session$userData$indicator_bank_version` (backward-compatible alias), or
#'   `NULL` for none.
#' @return See individual functions.
NULL

.phr_state <- new.env(parent = emptyenv())
.phr_state$app_package <- NULL
.phr_state$settings <- list()
.phr_state$alias_module <- NULL
.phr_state$livelihoods <- NULL

#' @rdname phr_session_state
#' @export
phr_configure_session <- function(app_package = NULL, settings = list(),
                                  alias_module = NULL, livelihoods = NULL) {
  .phr_state$app_package <- app_package
  .phr_state$settings <- settings
  .phr_state$alias_module <- alias_module
  if (!is.null(livelihoods)) {
    stopifnot(is.list(livelihoods),
              is.data.frame(livelihoods$default_mapping),
              any(c("variable", "strategy") %in% names(livelihoods$default_mapping)),
              "category" %in% names(livelihoods$default_mapping),
              is.character(livelihoods$categories))
    livelihoods$default_mapping <- phr_livelihoods_normalize(livelihoods$default_mapping)
  }
  .phr_state$livelihoods <- livelihoods
  invisible(NULL)
}

#' @rdname phr_session_state
#' @export
phr_init_session <- function(session = shiny::getDefaultReactiveDomain(),
                             project_name = NULL) {
  if (is.null(session)) {
    stop("[PHR::Error] No active Shiny session found; cannot initialize session state.")
  }

  if (is.null(session$userData$session_id)) {
    phrutils::phr_message("Initializing session...")

    session$userData$session_id <- paste0(project_name, "_", as.integer(Sys.time()))
    session$userData$session_start <- Sys.time()

    session$userData$phr_session <- PHRSession$new(
      project_name = project_name,
      app_package = .phr_state$app_package
    )
    phr_register_log_sink()

    defaults <- list(
      language = "en",
      theme = "light",
      auto_save = TRUE,
      auto_validate = TRUE,
      developer_mode = FALSE
    )
    defaults[names(.phr_state$settings)] <- .phr_state$settings
    session$userData$settings <- do.call(shiny::reactiveValues, defaults)

    session$userData$project <- shiny::reactiveValues(
      name = NULL,
      description = NULL,
      path = NULL,
      data = NULL,
      cleaned = NULL,
      metadata = NULL,
      indicators = NULL,
      summary = NULL,
      params = list(),
      last_saved = NULL
    )

    if (!is.null(.phr_state$alias_module)) {
      session$userData$indicator_bank_version <-
        session$userData$phr_session$get_module_signal(.phr_state$alias_module)
    }

    session$userData$ui <- shiny::reactiveValues(
      active_tab = "home",
      last_action = NULL,
      notifications = list()
    )

    session$userData$flags <- shiny::reactiveValues(
      is_busy = FALSE,
      has_unsaved_changes = FALSE,
      validation_required = FALSE,
      load_in_progress = FALSE,
      project_loaded = 0L
    )

    session$userData$temp <- shiny::reactiveValues(
      cache = list(),
      upload_progress = NULL,
      preview_data = NULL
    )

    phrutils::phr_message("Session initialized successfully.")
  }

  session$userData$phr_session
}

# Routes phrutils events into the active session's PHRSession log. The sink
# resolves the target session from the reactive domain on every call, so
# concurrent users never share a log.
phr_register_log_sink <- function() {
  phrutils::phr_set_log_sink(function(level, origin, message, hint, source) {
    domain <- shiny::getDefaultReactiveDomain()
    target <- if (is.null(domain)) NULL else domain$userData$phr_session
    if (is.null(target)) return(invisible(NULL))
    if (identical(source, "try_return") && startsWith(origin %||% "", "PHRSession$")) {
      return(invisible(NULL))
    }
    target$log_event(level = level, origin = origin, message = message, hint = hint)
  })
  invisible(NULL)
}

#' @rdname phr_session_state
#' @export
phr_get_session <- function(session = shiny::getDefaultReactiveDomain()) {
  if (is.null(session)) {
    stop("[PHR::Error] No active Shiny session found; cannot access session state.")
  }
  if (is.null(session$userData$phr_session)) {
    phr_init_session(session)
  }
  session$userData$phr_session
}

phr_userdata <- function(name, session) {
  if (is.null(session$userData[[name]])) phr_init_session(session)
  session$userData[[name]]
}

#' @rdname phr_session_state
#' @export
phr_get_settings <- function(session = shiny::getDefaultReactiveDomain()) {
  phr_userdata("settings", session)
}

#' @rdname phr_session_state
#' @export
phr_get_project <- function(session = shiny::getDefaultReactiveDomain()) {
  phr_userdata("project", session)
}

#' @rdname phr_session_state
#' @export
phr_get_ui <- function(session = shiny::getDefaultReactiveDomain()) {
  phr_userdata("ui", session)
}

#' @rdname phr_session_state
#' @export
phr_get_flags <- function(session = shiny::getDefaultReactiveDomain()) {
  phr_userdata("flags", session)
}

#' @rdname phr_session_state
#' @export
phr_get_temp <- function(session = shiny::getDefaultReactiveDomain()) {
  phr_userdata("temp", session)
}

#' @rdname phr_session_state
#' @export
phr_set_unsaved_changes <- function(has_changes = TRUE,
                                    session = shiny::getDefaultReactiveDomain()) {
  flags <- phr_get_flags(session)
  flags$has_unsaved_changes <- has_changes
  invisible(has_changes)
}

#' @rdname phr_session_state
#' @export
phr_has_unsaved_changes <- function(session = shiny::getDefaultReactiveDomain()) {
  isTRUE(phr_get_flags(session)$has_unsaved_changes)
}

#' @rdname phr_session_state
#' @export
phr_get_modules <- function(session = shiny::getDefaultReactiveDomain()) {
  phr_get_session(session)$get(field = "..modules")
}

#' @rdname phr_session_state
#' @export
phr_set_module <- function(module_name, module_object,
                           session = shiny::getDefaultReactiveDomain()) {
  phr_get_session(session)$set_module(module_name, module_object)
}

#' @rdname phr_session_state
#' @export
phr_touch_module <- function(module_name, session = shiny::getDefaultReactiveDomain()) {
  phr_get_session(session)$touch_module(module_name)
}

#' @rdname phr_session_state
#' @export
phr_get_module_reactive <- function(module_name,
                                    session = shiny::getDefaultReactiveDomain()) {
  phr_get_session(session)$get_module_reactive(module_name)
}
