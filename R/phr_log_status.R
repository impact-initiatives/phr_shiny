#' Status of one log of a Data object: "red" not generated, "yellow" generated
#' but not marked complete, "green" marked complete.
#' @noRd
#' @noRd
#' @export
phr_log_status <- function(obj, kind = c("cleaning", "deletion")) {
  kind <- match.arg(kind)
  lg <- tryCatch(obj$get(field = paste0("..", kind, "_log")), error = function(e) NULL)
  if (is.null(lg)) return("red")
  md <- phr_log_get(lg, "metadata")
  if (is.list(md) && isTRUE(md$complete)) return("green")
  df <- phr_log_get(lg, "log_df")
  if (is.data.frame(df) && nrow(df) > 0L) "yellow" else "red"
}
