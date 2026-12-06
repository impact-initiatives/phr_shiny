#' @title Get the Current Indicator Bank
#' @description
#' Reactively retrieves the modified indicator bank from the protocol's
#' `framework`. Depends on the protocol module's version signal, so it stays
#' current when the protocol or framework changes. Must be called from an
#' active reactive context (see [phr_has_protocol_tool()]).
#'
#' @param session Shiny session object.
#' @param protocol_module Session module key holding the protocol.
#' @return A data frame with the current modified indicator bank, or an
#'   empty data frame with `indicator_code`, `indicator_name` and `tool`
#'   columns if the protocol or framework is not yet available.
#' @seealso [phr_has_protocol_tool()]
#' @export
phr_get_indicator_bank <- function(session = shiny::getDefaultReactiveDomain(),
                                   protocol_module = "protocol") {
  empty_bank <- data.frame(
    indicator_code = character(0),
    indicator_name = character(0),
    tool = character(0),
    stringsAsFactors = FALSE
  )

  version <- phr_get_session(session)$get_module_signal(protocol_module)
  version()

  protocol <- phr_get_modules(session)[[protocol_module]]
  if (is.null(protocol) || is.null(protocol$framework)) {
    return(empty_bank)
  }

  bank <- protocol$framework$modified_indicator_bank
  if (is.null(bank) || !is.data.frame(bank)) {
    return(empty_bank)
  }
  bank
}
