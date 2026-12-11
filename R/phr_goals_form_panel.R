#' Panels of the "Assessment Info" tab
#'
#' @param title Panel title.
#' @param sections List of `phr_goals_section()`.
#' @param group Optional group name. Panels without a group are shown above
#'   the "Assessment Info" tabset; panels sharing a group are collected in one
#'   tab (named after the group) of a tabset below.
#' @param phases For a timeline: list of `list(phase, milestones)` where each
#'   milestone is `list(id, label)` (a date input).
#' @param id Id of the table (also its metadata role).
#' @param columns For a table: list of `list(name, type, source)` where type is
#'   "text", "numeric" or "dropdown" (with `source` the allowed values).
#' @param add_label,remove_label Button labels of the table.
#' @return A panel specification.
#' @export
phr_goals_form_panel <- function(title, sections, group = NULL) {
  list(kind = "form", title = title, sections = sections, group = group)
}
