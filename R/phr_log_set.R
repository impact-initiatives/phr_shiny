#' @noRd
#' @export
phr_log_set <- function(lg, field, value) {
  err <- NULL
  for (f in c(paste0("..", field), field)) {
    r <- tryCatch({ lg$set(f, value); TRUE }, error = function(e) { err <<- e; FALSE })
    if (isTRUE(r)) return(NULL)
  }
  err
}
