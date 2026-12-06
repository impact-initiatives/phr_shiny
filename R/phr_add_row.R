#' Add a row to a specific group in a rhandsontable data frame
#'
#' @description
#' Adds a new blank row to a specific group in a data frame used with rhandsontable.
#' Handles merged cells by properly positioning the new row at the end of the group
#' and preserving summary/synthesis values through caching.
#'
#' @param rv A reactiveValues object containing a `df` element (data frame).
#' @param group_value The value identifying which group to add a row to.
#' @param summary_cache A reactiveValues object for caching summary text.
#' @param suspend_hot A reactiveVal function to suspend table updates during modification.
#' @param restore_cached_summaries A function to restore cached summaries after modification.
#'   (Alias: restore_cached_summaries_fn for backwards compatibility)
#' @param session The Shiny session object.
#' @param redraw_trigger A reactiveVal to trigger table redraw.
#' @param group_col Name of the column containing group values (default: "Dimension").
#' @param summary_cols Character vector of columns containing summary text that
#'   should be preserved (default: c("Summary", "Synthesis")).
#'
#' @return The rv object (modified in place for reactiveValues).
#' @export
phr_add_row <- function(rv,
                    group_value,
                    summary_cache,
                    suspend_hot,
                    restore_cached_summaries = NULL,
                    session,
                    redraw_trigger,
                    group_col = "Dimension",
                    summary_cols = c("Summary", "Synthesis"),
                    restore_cached_summaries_fn = NULL) {

  # Backwards compatibility: accept either parameter name
  restore_fn <- restore_cached_summaries %||% restore_cached_summaries_fn

  df <- rv$df
  all_cols <- names(df)

  # Validate inputs
  if (!is.data.frame(df)) {
    stop("rv$df must be a data frame.")
  }
  if (!group_col %in% all_cols) {
    stop(sprintf("Group column '%s' not found.", group_col))
  }

  # Find which summary columns exist in df
  valid_summary_cols <- summary_cols[summary_cols %in% all_cols]

  # Cache current summary value(s) before modification
  summary_col <- if (length(valid_summary_cols) > 0) valid_summary_cols[1] else NULL
  summary_val <- ""

  if (!is.null(summary_col)) {
    tryCatch({
      group_rows <- which(df[[group_col]] == group_value)
      if (length(group_rows) > 0) {
        val <- df[[summary_col]][group_rows[1]]
        summary_val <- if (length(val) == 0 || is.na(val)) "" else val
      }
    }, error = function(e) {
      # Silently continue with empty summary
    })
  }

  # Build a blank new row dynamically matching all columns
  new_row <- as.data.frame(
    lapply(all_cols, function(col_name) {
      col_data <- df[[col_name]]
      if (col_name == group_col) {
        return(group_value)
      } else if (is.numeric(col_data)) {
        return(NA_real_)
      } else if (is.logical(col_data)) {
        return(NA)
      } else if (inherits(col_data, "Date")) {
        return(as.Date(NA))
      } else {
        return("")
      }
    }),
    stringsAsFactors = FALSE
  )
  names(new_row) <- all_cols

  # Suspend table updates during modification
  suspend_hot(TRUE)

  # Insert the new row
  rv$df <- phr_safe_insert_after_group(df, group_value, new_row, group_col = group_col)

  # Restore cached summaries if applicable
  if (!is.null(summary_col)) {
    top_idx <- which(rv$df[[group_col]] == group_value)[1]
    if (length(top_idx) == 1) {
      # First try the cache, then the original value
      cache_val <- summary_cache[[group_value]]
      if (!is.null(cache_val) && is.character(cache_val) && nzchar(cache_val)) {
        rv$df[[summary_col]][top_idx] <- cache_val
      } else if (is.character(summary_val) && nzchar(summary_val)) {
        rv$df[[summary_col]][top_idx] <- summary_val
      }
    }
  }

  # Call restore function if provided
  if (is.function(restore_fn)) {
    rv <- restore_fn(rv, summary_cache)
  }

  # Schedule re-enabling table updates after Shiny flushes
  session$onFlushed(function() suspend_hot(FALSE), once = TRUE)

  # Trigger redraw
  redraw_trigger(shiny::isolate(redraw_trigger()) + 1)

  invisible(rv)
}
