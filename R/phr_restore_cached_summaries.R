#' Restore cached summary values to a data frame
#'
#' @description
#' Restores cached summary values to the first row of each group in a data frame.
#' This is used to preserve user-entered summary text when rows are added or
#' removed from groups in a rhandsontable.
#'
#' @param rv A reactiveValues object containing a `df` element (data frame).
#' @param summary_cache A reactiveValues or list object containing cached summary
#'   values keyed by group dimension name.
#' @param group_col Name of the column containing group values (default: "Dimension").
#' @param summary_col Name of the column containing summary text (default: "Summary").
#'
#' @return The rv object (modified in place for reactiveValues).
#' @export
phr_restore_cached_summaries <- function(rv, summary_cache, group_col = "Dimension",
                                     summary_col = "Summary") {
  df <- rv$df

  if (!is.data.frame(df) || nrow(df) == 0) return(rv)
  if (!group_col %in% names(df)) return(rv)
  if (!summary_col %in% names(df)) return(rv)

  changed <- FALSE

  for (dim in names(summary_cache)) {
    val <- summary_cache[[dim]]
    if (is.null(val) || val == "") next
    idx <- which(df[[group_col]] == dim)
    if (length(idx)) {
      top <- idx[1]
      current_val <- df[[summary_col]][top]
      if (is.na(current_val) || current_val == "") {
        df[[summary_col]][top] <- val
        changed <- TRUE
      }
    }
  }

  if (changed) rv$df <- df
  return(rv)
}
