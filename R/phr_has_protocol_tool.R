#' @title Check if the Protocol Has a Given Tool
#' @description
#' Reactively checks whether a tool is currently present on the protocol
#' object registered as a session module. Depends on that module's version
#' signal, so it re-evaluates inside a `reactive()` / `render*()` block
#' whenever tools are added or removed (followed by [phr_touch_module()]).
#'
#' Must be called from an active reactive context (e.g. `shiny::reactive()`,
#' `shiny::observe()`, `render*()` or `shiny::isolate()`) for the dependency
#' to be established.
#'
#' @param tool_name Character string with the tool's identifier
#'   (e.g. `"tool_household_iphra_v2"`).
#' @param session Shiny session object.
#' @param protocol_module Session module key holding the protocol.
#' @return Logical indicating whether the tool is present on the protocol.
#' @seealso [phr_get_indicator_bank()]
#' @export
phr_has_protocol_tool <- function(tool_name,
                                  session = shiny::getDefaultReactiveDomain(),
                                  protocol_module = "protocol") {
  version <- phr_get_session(session)$get_module_signal(protocol_module)
  version()

  protocol <- phr_get_modules(session)[[protocol_module]]
  if (is.null(protocol) || is.null(protocol$tools)) {
    return(FALSE)
  }
  tool_name %in% names(protocol$tools)
}
