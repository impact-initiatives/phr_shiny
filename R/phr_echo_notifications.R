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
