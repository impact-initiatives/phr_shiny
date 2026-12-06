# Table of a Data object at the given stage (raw = as imported).
#' @noRd
#' @export
phr_dataset_frame <- function(obj, stage = "raw") {
  df <- obj$get_data(stage)
  if (is.null(df)) NULL else as.data.frame(df)
}
