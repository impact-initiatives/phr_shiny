#' @noRd
#' @noRd
#' @export
phr_log_get <- function(lg, field) {
  for (f in c(paste0("..", field), field)) {
    v <- tryCatch(lg$get(f), error = function(e) NULL)
    if (!is.null(v)) return(v)
  }
  NULL
}
