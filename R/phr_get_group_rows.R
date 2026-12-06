#' Get row indices for each group in a data frame
#'
#' @description
#' Identifies the row indices belonging to each group based on consecutive
#' runs of the same value in the group column. Returns a named list where
#' names are group values and values are integer vectors of row indices.
#'
#' @param df A data frame with a group column.
#' @param group_col Name of the column containing group values (default: "Dimension").
#'
#' @return A named list mapping group values to their row indices.
#' @export
phr_get_group_rows <- function(df, group_col = "Dimension") {
  if (!is.data.frame(df) || nrow(df) == 0) return(list())

  if (!group_col %in% names(df)) {
    stop(sprintf("Group column '%s' not found in data frame.", group_col))
  }

  runs <- rle(df[[group_col]])
  ends <- cumsum(runs$lengths)
  starts <- c(1L, head(ends, -1L) + 1L)
  stats::setNames(Map(function(a, b) a:b, starts, ends), runs$values)
}
