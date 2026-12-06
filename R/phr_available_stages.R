# Helpers shared by the data modules (import, standardization, cleaning, quality)
# and by any app module that browses Data objects, nested results or logs.

#' Stages ("raw", "standardized", "clean") for which the Data object holds a
#' non-empty data frame.
#' @noRd
#' @noRd
#' @export
phr_available_stages <- function(obj) {
  if (is.null(obj)) return(character(0))
  fields <- c(raw = "..raw_data", standardized = "..standardized_data", clean = "..clean_data")
  keep <- vapply(fields, function(f) {
    x <- tryCatch(obj$get(field = f), error = function(e) NULL)
    is.data.frame(x) && nrow(x) > 0
  }, logical(1))
  names(fields)[keep]
}
