# Recursively list the leaf items (non-plain-list objects) of a nested list
#' @noRd
#' @export
phr_flatten_items <- function(x, path = character()) {
  if (is.null(x)) return(list())
  is_container <- is.list(x) && !is.data.frame(x) && is.null(attr(x, "class"))
  if (!is_container) return(stats::setNames(list(x), paste(path, collapse = "/")))
  out <- list()
  nms <- names(x) %||% as.character(seq_along(x))
  for (i in seq_along(x)) out <- c(out, phr_flatten_items(x[[i]], c(path, nms[i])))
  out
}
