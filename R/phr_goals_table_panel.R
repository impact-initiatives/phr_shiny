#' @rdname phr_goals_form_panel
#' @export
phr_goals_table_panel <- function(title, id, columns, add_label = "Add", remove_label = "Remove") {
  list(kind = "table", title = title, id = id, columns = columns,
       add_label = add_label, remove_label = remove_label)
}
