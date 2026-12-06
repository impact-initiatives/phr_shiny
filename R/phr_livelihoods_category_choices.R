#' @title Get Livelihoods Category Choices
#' @description
#' Returns the valid category names for the livelihoods mapping, as configured
#' through the `livelihoods` argument of [phr_configure_session()].
#'
#' @return A character vector (empty when the app has not configured any).
#' @export
phr_livelihoods_category_choices <- function() {
  cfg <- .phr_state$livelihoods
  if (is.null(cfg)) character(0) else cfg$categories
}
