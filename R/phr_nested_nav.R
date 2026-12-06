# Chain of dropdowns, one per nesting level, that walks down a nested list.
# Returns the dropdown UI and the leaf the current selections point at.
#' @noRd
#' @export
phr_nested_nav <- function(ns, prefix, x, input) {
  ui <- list()
  node <- x
  level <- 0L
  while (phr_is_container(node)) {
    level <- level + 1L
    nms <- names(node)
    if (is.null(nms)) nms <- rep("", length(node))
    nms[!nzchar(nms)] <- as.character(seq_along(node))[!nzchar(nms)]
    id <- paste0(prefix, "_", level)
    cur <- input[[id]]
    if (is.null(cur) || !cur %in% nms) cur <- nms[1]
    labels <- gsub("_", " ", nms, fixed = TRUE)
    ui[[level]] <- shiny::div(
      style = "min-width:170px; flex:1;",
      shiny::selectInput(ns(id), NULL, choices = stats::setNames(nms, labels),
                         selected = cur, width = "100%")
    )
    node <- node[[match(cur, nms)]]
  }
  list(
    ui = shiny::div(style = "display:flex; gap:8px; flex-wrap:wrap;", ui),
    leaf = node
  )
}
