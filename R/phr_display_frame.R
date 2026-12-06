# Make every column safe for display in rhandsontable.
#' @noRd
#' @export
phr_display_frame <- function(df) {
  df[] <- lapply(df, function(x) {
    if (inherits(x, c("POSIXct", "POSIXlt", "Date"))) format(x)
    else if (is.numeric(x) || is.logical(x) || is.character(x)) x
    else as.character(x)
  })
  df
}
