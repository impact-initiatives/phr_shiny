# Render a data frame or flextable as scrollable, column-sortable read-only HTML
#' @noRd
#' @export
phr_table_html <- function(x) {
  if (is.data.frame(x)) x <- flextable::flextable(utils::head(phr_display_frame(as.data.frame(x)), 2000L))
  if (inherits(x, "flextable")) {
    shiny::div(class = "phr-sortable", style = "overflow:auto; max-height:520px;", flextable::htmltools_value(x))
  } else {
    shiny::div(class = "text-muted", "This item cannot be displayed as a table.")
  }
}
