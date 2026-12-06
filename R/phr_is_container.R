# A node of a nested result structure that can be navigated into: a plain,
# non-empty list (data frames and classed objects such as ggplot or flextable
# are leaves).
#' @noRd
#' @export
phr_is_container <- function(x) {
  is.list(x) && !is.data.frame(x) && is.null(attr(x, "class")) && length(x) > 0L
}
