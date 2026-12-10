#' Resolve an exported phr data class generator, with a clear error if the
#' installed phr build lacks it.
#' @noRd
#' @noRd
#' @export
phr_get_class <- function(name) {
  if (inherits(name, "R6ClassGenerator")) return(name)
  if (!name %in% getNamespaceExports("phr")) {
    stop("phr does not provide the data class '", name, "'. Update the phr package.", call. = FALSE)
  }
  getExportedValue("phr", name)
}
