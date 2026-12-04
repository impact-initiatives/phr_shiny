#' Configuration of the data modules
#'
#' Describes which datasets an app can import and how they relate, so the
#' import, standardization, cleaning and quality modules do not hard-code
#' any assessment-specific dataset types.
#'
#' Datasets are declared in `groups`. Each group has an `id`, a `title`, a `tab`
#' (the import tab it appears under) and a list of `slots`; a slot has a `key`,
#' a `label`, a `class` (name of a `phr` Data class generator), a `link` flag
#' (does the slot accept a link column to the parent dataset) and a `pattern`
#' used to pre-select a matching sheet. When `shared_file = TRUE` all slots of
#' the group are sheets of one file, uploaded through the group's first slot,
#' whose dataset is the *parent* the other slots are linked to.
#'
#' @param groups List of groups, see Details.
#' @param tools List of data collection tool types (list(name, label)) offered by
#'   the tool import dialog.
#' @param link_names Named character vector mapping slot keys to the name used
#'   by the parent's `add_linked_dataset()`.
#' @param link_by_self,link_by_other Link column roles on the parent and on the
#'   linked dataset.
#' @param parent_class Class name of the parent dataset (or `NULL`).
#' @param weighted_class Class name of datasets that can have survey weights
#'   generated (or `NULL` to hide the weights button).
#' @param monitor_class Class name of datasets used by the monitoring tab and
#'   the monitoring report (or `NULL`).
#' @param uuid_patterns,link_patterns Column names tried (in order) when
#'   guessing the unique-id and the parent-link columns of a sheet.
#' @param labels Named list overriding the user-facing text, see
#'   `phr_data_labels()`.
#' @return A list of class `phr_data_config`.
#' @export
phr_data_config <- function(groups,
                            tools = list(),
                            link_names = character(0),
                            link_by_self = "uuid",
                            link_by_other = "hh_uuid",
                            parent_class = NULL,
                            weighted_class = parent_class,
                            monitor_class = parent_class,
                            uuid_patterns = c("uuid", "_uuid", "id", "instanceID", "_id"),
                            link_patterns = c("parent_uuid", "_parent_index", "_submission__uuid"),
                            labels = list()) {
  for (g in groups) {
    if (is.null(g$id) || !length(g$slots)) stop("Each group needs an `id` and at least one slot.", call. = FALSE)
  }
  structure(
    list(
      groups = groups, tools = tools, link_names = link_names,
      link_by_self = link_by_self, link_by_other = link_by_other,
      parent_class = parent_class, weighted_class = weighted_class,
      monitor_class = monitor_class,
      uuid_patterns = uuid_patterns, link_patterns = link_patterns,
      labels = utils::modifyList(phr_data_labels(), labels)
    ),
    class = "phr_data_config"
  )
}

#' @rdname phr_data_config
#' @return `phr_data_labels()` the default (generic) user-facing texts.
#' @export
phr_data_labels <- function() {
  list(
    parent_data = "Parent data",
    link_id = "Parent identifier",
    shared_file_note = "Sheet of the parent file",
    load_parent_first = "Load the parent data file first.",
    import_help = "Linked datasets are sheets of one Excel file: load it, then assign a sheet to each dataset type. Rows without a file or sheet are ignored.",
    other_tab = "Other data",
    weights_column = "Matching column",
    weights_values = "Unique values and counts",
    weights_no_column = "Select the matching data column.",
    monitor_empty_title = "No monitoring data available",
    monitor_empty_text = "Import a dataset in the Data Import step to see monitoring summaries.",
    monitor_points = "Data points",
    monitor_no_gps = "No GPS variables (gps_lat, gps_lon) are mapped in the variable map."
  )
}

# All slots of a config as a flat list, each tagged with its group id.
phr_data_slots <- function(config) {
  out <- list()
  for (g in config$groups) {
    for (s in g$slots) {
      s$group <- g$id
      s$link <- isTRUE(s$link)
      s$pattern <- s$pattern %||% ""
      out[[length(out) + 1L]] <- s
    }
  }
  out
}
