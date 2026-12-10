#' Document registry of a Report object
#'
#' Reads the `..document_registry` of whichever `phr::Report` (or
#' `phr::Document`) object an app registered in the session. The registry is a
#' private method in `phr`, so it is read from the object's private
#' environment; a public `get_document_registry()` method is preferred when an
#' object provides one.
#'
#' @param report A `phr::Report` / `phr::Document` R6 object, or `NULL`.
#' @return A named list of registry entries (each with `template` and
#'   `format`); empty when the registry cannot be read.
#' @export
phr_report_registry <- function(report) {
  if (is.null(report) || !inherits(report, "R6")) return(list())
  reg <- tryCatch({
    if (is.function(report$get_document_registry)) {
      report$get_document_registry()
    } else {
      priv <- report$.__enclos_env__$private
      f <- priv[["..document_registry"]]
      if (is.function(f)) f() else f
    }
  }, error = function(e) NULL)
  if (!is.list(reg) || !length(reg) || is.null(names(reg)) || !all(nzchar(names(reg)))) {
    return(list())
  }
  reg
}

#' Dropdown choices for a Report's documents
#'
#' @param report A Report object, see [phr_report_registry()].
#' @param labels Optional named character vector mapping registry names to
#'   display labels.
#' @return A named character vector (names = labels, values = registry names).
#' @export
phr_report_choices <- function(report, labels = character(0)) {
  nms <- names(phr_report_registry(report))
  if (!length(nms)) return(character(0))
  lab <- ifelse(nms %in% names(labels), labels[nms], tools::toTitleCase(gsub("_", " ", nms)))
  stats::setNames(nms, lab)
}

#' Generate a document from a Report object
#'
#' Calls `report$generate_quarto_doc()` for one registry entry.
#'
#' @param report A Report object.
#' @param type Registry name of the document to generate.
#' @param output_file Output path.
#' @param ... Further arguments passed to `generate_quarto_doc()` (e.g.
#'   `params`, `content`).
#' @return Invisibly, `output_file`.
#' @export
phr_report_generate <- function(report, type, output_file, ...) {
  report$generate_quarto_doc(type = type, output_file = output_file, ...)
  invisible(output_file)
}

#' File extension of a registry document
#' @param report A Report object.
#' @param type Registry name.
#' @return Extension without dot (`"docx"` when unknown).
#' @keywords internal
phr_report_ext <- function(report, type) {
  fmt <- phr_report_registry(report)[[type]]$format
  if (is.character(fmt) && length(fmt) == 1L && nzchar(fmt)) fmt else "docx"
}
