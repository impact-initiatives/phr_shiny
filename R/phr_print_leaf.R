#' @noRd
#' @export
phr_print_leaf <- function(x, max_lines = 300L) {
  out <- tryCatch(utils::capture.output(print(x)), error = function(e) conditionMessage(e))
  shiny::tags$pre(style = "max-height:520px; overflow:auto;",
                  paste(utils::head(out, max_lines), collapse = "\n"))
}
