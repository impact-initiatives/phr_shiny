#' @title Reset Livelihoods Mapping to Default
#' @description
#' Clears the project's customized livelihoods mapping so the app default
#' ([phr_default_livelihoods_mapping()]) applies again.
#'
#' @param session Shiny session object.
#' @return The default mapping data frame.
#' @export
phr_reset_livelihoods_mapping <- function(session = shiny::getDefaultReactiveDomain()) {
  phr_get_session(session)$set_livelihoods_mapping(NULL)
  phr_set_unsaved_changes(TRUE, session)
  phr_default_livelihoods_mapping()
}
