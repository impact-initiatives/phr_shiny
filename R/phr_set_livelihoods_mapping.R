#' @title Set Livelihoods Mapping
#' @description
#' Stores the livelihoods mapping in the [PHRSession] (so it is saved with the
#' project) and flags the project as having unsaved changes. Rows with a
#' missing variable or a category outside [phr_livelihoods_category_choices()]
#' are an error.
#'
#' @param mapping A data frame with at least `variable` and `category`
#'   (optionally `dataset` and `value`); see [phr_get_livelihoods_mapping()].
#' @param session Shiny session object.
#' @return Invisibly returns the normalized mapping.
#' @export
phr_set_livelihoods_mapping <- function(mapping,
                                        session = shiny::getDefaultReactiveDomain()) {
  stopifnot(is.data.frame(mapping),
            any(c("variable", "strategy") %in% names(mapping)),
            "category" %in% names(mapping))
  mapping <- phr_livelihoods_normalize(mapping)
  if (anyNA(mapping$variable)) {
    stop("Every livelihoods mapping row needs a variable.", call. = FALSE)
  }
  choices <- phr_livelihoods_category_choices()
  bad <- setdiff(unique(mapping$category), choices)
  if (length(choices) && length(bad)) {
    stop("Invalid livelihoods categor", if (length(bad) > 1) "ies: " else "y: ",
         paste(bad, collapse = ", "), call. = FALSE)
  }
  phr_get_session(session)$set_livelihoods_mapping(mapping)
  phr_set_unsaved_changes(TRUE, session)
  invisible(mapping)
}
