#' Section of a goals form panel
#'
#' @param heading Optional heading row.
#' @param fields List of `phr_goals_field()`.
#' @param layout "grid" (label left of the input), "stacked" (labels in a row
#'   above the inputs) or "full" (full-width inputs without label).
#' @param columns Fields (or label/input pairs) per row.
#' @param goals List of goal groups, each `list(title, items)` where an item is
#'   `list(id, label, value, locked, member)`. Ticking an item with a `member`
#'   stores the logical in `protocol$framework$<member>`; locked items are
#'   disabled.
#' @return A section specification.
#' @export
phr_goals_section <- function(heading = NULL, fields = list(),
                              layout = c("grid", "stacked", "full"),
                              columns = NULL, goals = NULL) {
  layout <- match.arg(layout)
  list(heading = heading, fields = fields, layout = layout,
       columns = columns %||% if (layout == "full") 1L else 2L, goals = goals)
}
