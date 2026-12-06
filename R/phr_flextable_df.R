# Underlying data frame of a flextable (or the data frame itself)
#' @noRd
#' @export
phr_flextable_df <- function(x) {
  if (inherits(x, "flextable")) as.data.frame(x$body$dataset, check.names = FALSE) else x
}
