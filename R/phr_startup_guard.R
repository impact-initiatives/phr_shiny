#' Run an expression, logging full details on failure
#'
#' Logs the condition class, message, call and a traceback to the console,
#' shows a notification in the session (if any), then re-throws an error
#' with a non-empty message.
#'
#' @param expr Expression to evaluate.
#' @param stage Short label describing the start-up stage.
#' @param session Shiny session (optional).
#' @param app_label Label prefixed to console messages, e.g. the app name.
#' @return The value of `expr`.
#' @export
phr_startup_guard <- function(expr, stage,
                              session = shiny::getDefaultReactiveDomain(),
                              app_label = "phrshiny") {
  withCallingHandlers(
    tryCatch(
      expr,
      error = function(e) {
        details <- phr_describe_condition(e)
        full <- paste0("[", app_label, "] Start-up failed at stage '", stage, "'\n", details)
        message(full)
        if (!is.null(session)) {
          try(
            shiny::showNotification(
              paste0("Start-up failed at '", stage, "': ", conditionMessage(e)),
              type = "error",
              duration = NULL
            ),
            silent = TRUE
          )
        }
        stop(full, call. = FALSE)
      }
    ),
    error = function(e) {
      tr <- tryCatch(
        paste(utils::capture.output(print(rlang::trace_back())), collapse = "\n"),
        error = function(...) ""
      )
      if (nzchar(tr)) message("[", app_label, "] Backtrace at '", stage, "':\n", tr)
    }
  )
}
