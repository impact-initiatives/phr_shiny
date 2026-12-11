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
#' @param objectives Show the objectives tabs (Primary, Secondary, Full
#'   Objectives, Issues) next to "Assessment Info"; `FALSE` shows only the
#'   Assessment Info content.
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
                             objectives = TRUE,
                             complete_key = "goals_complete") {
  structure(
    list(
      info_panels = info_panels, goal_statements = goal_statements,
      objective_presets = objective_presets, filter_columns = filter_columns,
      columns = columns, objectives_accessor = objectives_accessor,
      secondary_sources = secondary_sources, framework_svg = framework_svg,
      objectives = objectives, complete_key = complete_key
    ),
    class = "phr_goals_config"
  )
}
