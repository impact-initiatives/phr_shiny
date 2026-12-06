#' Panels of the "Assessment Info" tab
#'
#' @param title Panel title.
#' @param sections List of `phr_goals_section()`.
#' @param phases For a timeline: list of `list(phase, milestones)` where each
#'   milestone is `list(id, label)` (a date input).
#' @param id Id of the table (also its metadata role).
#' @param columns For a table: list of `list(name, type, source)` where type is
#'   "text", "numeric" or "dropdown" (with `source` the allowed values).
#' @param add_label,remove_label Button labels of the table.
#' @return A panel specification.
#' @export
phr_goals_form_panel <- function(title, sections) {
  list(kind = "form", title = title, sections = sections)
}
