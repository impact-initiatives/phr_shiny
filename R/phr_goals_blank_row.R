phr_goals_blank_row <- function(columns) {
  cols <- lapply(columns, function(cl) if (identical(cl$type, "numeric")) NA_real_ else NA_character_)
  names(cols) <- vapply(columns, function(cl) cl$name, character(1))
  as.data.frame(cols, stringsAsFactors = FALSE, check.names = FALSE)
}
