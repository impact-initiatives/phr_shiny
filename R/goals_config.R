#' Configuration of the generic goals module
#'
#' `mod_phr_goals_*()` lets the user describe an assessment (metadata, goals,
#' timeline, audience), pick primary and secondary objectives from a schema and
#' see the framework diagram. Everything application specific is described by
#' this configuration instead of being hard-coded.
#'
#' The module works with any `phr::Protocol` subclass: metadata inputs are
#' stored with `protocol$set(field = "..metadata", role = <id>, value = )`, the
#' objectives through the protocol's `framework` (`set_primary_objectives`,
#' `set_secondary_objectives`, ...). `validate_objective_schema()` and
#' `diagnose_coherence()` are optional: their buttons are only shown when the
#' protocol provides them.
#'
#' @param info_panels List of collapsible panels of the "Assessment Info" tab,
#'   built with `phr_goals_form_panel()`, `phr_goals_timeline_panel()` and
#'   `phr_goals_table_panel()`.
#' @param goal_statements Character vector of fixed goal statements listed in
#'   the "Full Objectives" tab.
#' @param objective_presets Named list of objective code vectors; each becomes
#'   a preset button of the Primary tab.
#' @param filter_columns Named character vector (`column = label`) of the
#'   objective schema columns used as cascading filters, outermost first.
#'   Columns missing from the schema are ignored.
#' @param columns Names of the code, short text and full text columns of the
#'   objectives schema.
#' @param objectives_accessor Function of the protocol returning the objectives
#'   schema data frame.
#' @param secondary_sources Show the secondary data sources table in the
#'   Secondary tab.
#' @param framework_svg Show the framework diagram next to the tabs.
#' @param complete_key Name of the session completion flag toggled by the
#'   "Mark Complete" button.
#' @return A list of class `phr_goals_config`.
#' @export
phr_goals_config <- function(info_panels = list(),
                             goal_statements = character(0),
                             objective_presets = list(),
                             filter_columns = c(sector = "Sector", pillar = "Pillar",
                                                sub_pillar = "Subpillar"),
                             columns = c(code = "objective_code", short = "short_objective",
                                         text = "text_objective"),
                             objectives_accessor = function(protocol) {
                               protocol$get(field = "framework", member = "master_objectives_schema")
                             },
                             secondary_sources = TRUE,
                             framework_svg = TRUE,
                             complete_key = "goals_complete") {
  structure(
    list(
      info_panels = info_panels, goal_statements = goal_statements,
      objective_presets = objective_presets, filter_columns = filter_columns,
      columns = columns, objectives_accessor = objectives_accessor,
      secondary_sources = secondary_sources, framework_svg = framework_svg,
      complete_key = complete_key
    ),
    class = "phr_goals_config"
  )
}

#' Input field of a goals panel
#'
#' @param id Input id, also the metadata role the value is stored under.
#' @param label Label shown for the field (translated with `phr_txt()`).
#' @param type One of "text", "textarea", "numeric", "date", "select".
#' @param choices,multiple For "select".
#' @param value Initial value.
#' @param rows,maxlength For "textarea".
#' @return A field specification.
#' @export
phr_goals_field <- function(id, label = NULL, type = c("text", "textarea", "numeric", "date", "select"),
                            choices = NULL, multiple = FALSE, value = NULL,
                            rows = 3, maxlength = NULL) {
  list(id = id, label = label, type = match.arg(type), choices = choices,
       multiple = multiple, value = value, rows = rows, maxlength = maxlength)
}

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

#' @rdname phr_goals_form_panel
#' @export
phr_goals_timeline_panel <- function(title, phases) {
  list(kind = "timeline", title = title, phases = phases)
}

#' @rdname phr_goals_form_panel
#' @export
phr_goals_table_panel <- function(title, id, columns, add_label = "Add", remove_label = "Remove") {
  list(kind = "table", title = title, id = id, columns = columns,
       add_label = add_label, remove_label = remove_label)
}

# ---- flatteners used by the module ------------------------------------------

phr_goals_fields <- function(config) {
  out <- list()
  for (p in config$info_panels) {
    if (identical(p$kind, "form")) {
      for (s in p$sections) for (f in s$fields) out[[length(out) + 1L]] <- f
    } else if (identical(p$kind, "timeline")) {
      for (ph in p$phases) for (m in ph$milestones) {
        out[[length(out) + 1L]] <- phr_goals_field(m$id, m$label, type = "date")
      }
    }
  }
  out
}

phr_goals_items <- function(config) {
  out <- list()
  for (p in config$info_panels) {
    if (!identical(p$kind, "form")) next
    for (s in p$sections) for (g in s$goals) for (it in g$items) out[[length(out) + 1L]] <- it
  }
  out
}

phr_goals_tables <- function(config) {
  Filter(function(p) identical(p$kind, "table"), config$info_panels)
}

phr_goals_blank_row <- function(columns) {
  cols <- lapply(columns, function(cl) if (identical(cl$type, "numeric")) NA_real_ else NA_character_)
  names(cols) <- vapply(columns, function(cl) cl$name, character(1))
  as.data.frame(cols, stringsAsFactors = FALSE, check.names = FALSE)
}
