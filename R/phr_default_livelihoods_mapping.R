#' @title Get Default Livelihoods Mapping
#' @description
#' Returns the app's default livelihoods mapping, as configured through the
#' `livelihoods` argument of [phr_configure_session()]. Used for
#' initialization and reset. Returns an empty mapping when the app has not
#' configured one.
#'
#' @return A data frame with columns `dataset`, `variable`, `value` and
#'   `category` (see [phr_get_livelihoods_mapping()]).
#' @seealso [phr_get_livelihoods_mapping()], [phr_livelihoods_category_choices()]
#' @export
phr_default_livelihoods_mapping <- function() {
  cfg <- .phr_state$livelihoods
  if (is.null(cfg)) {
    return(phr_livelihoods_normalize(NULL))
  }
  phr_livelihoods_normalize(cfg$default_mapping)
}
