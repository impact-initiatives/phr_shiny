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
