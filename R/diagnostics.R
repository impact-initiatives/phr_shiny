#' Describe a condition in full (never blank)
#'
#' Some phr/phrutils/rlang conditions have an empty `conditionMessage()`,
#' which is what produces the bare `Error: ` in the console.
#'
#' @param e A condition object.
#' @return A single character string.
#' @export
phr_describe_condition <- function(e) {
  msg <- tryCatch(conditionMessage(e), error = function(...) "")
  if (!nzchar(trimws(msg))) {
    msg <- tryCatch(rlang::cnd_message(e), error = function(...) "")
  }
  if (!nzchar(trimws(msg))) {
    msg <- if (inherits(e, "shiny.silent.error")) {
      paste0(
        "<empty> - silent shiny error (req()/validate()), typically raised by ",
        "phrutils::phr_error(); see the preceding '[phrutils notification' line"
      )
    } else {
      "<empty condition message>"
    }
  }
  call_txt <- tryCatch(
    paste(deparse(conditionCall(e), width.cutoff = 120L), collapse = " "),
    error = function(...) "<unknown>"
  )
  paste0(
    "class: ", paste(class(e), collapse = " / "), "\n",
    "message: ", msg, "\n",
    "call: ", call_txt
  )
}

#' Echo phrutils notifications to the R console (development only)
#'
#' Inside a running Shiny app, `phrutils::phr_error()` shows its message only
#' as a browser notification and then calls `shiny::req(FALSE)`, which raises a
#' *silent* error with an empty message. When the session then closes, the
#' real message is lost. This wraps `phrutils::phr_showNotification()` so the
#' text is also written to the console.
#'
#' @param prod Logical; when `TRUE` (production) this is a no-op. Apps using
#'   golem can pass `golem::app_prod()`.
#' @return Invisibly `TRUE` if the wrapper is installed, otherwise `FALSE`.
#' @export
phr_echo_notifications <- function(prod = FALSE) {
  if (isTRUE(prod)) return(invisible(FALSE))
  ns <- asNamespace("phrutils")
  if (!exists("phr_showNotification", envir = ns, inherits = FALSE)) {
    return(invisible(FALSE))
  }
  original <- get("phr_showNotification", envir = ns, inherits = FALSE)
  if (isTRUE(attr(original, "phr_echo"))) return(invisible(TRUE))

  wrapper <- function(message, type = "default") {
    base::message("[phrutils notification (", type, ")] ", message)
    original(message, type = type)
  }
  attr(wrapper, "phr_echo") <- TRUE
  utils::assignInNamespace("phr_showNotification", wrapper, ns = "phrutils")
  invisible(TRUE)
}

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
