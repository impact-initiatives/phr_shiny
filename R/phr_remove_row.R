#' Remove a row from a specific group in a rhandsontable data frame
#'
#' @description
#' Removes the last row from a specific group in a data frame used with rhandsontable.
#' Will not remove the last remaining row in a group (minimum one row per group).
#' Handles merged cells by preserving summary/synthesis values through caching.
#'
#' @param rv A reactiveValues object containing a `df` element (data frame).
#' @param group_value The value identifying which group to remove a row from.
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
phr_remove_row <- function(rv,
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

  # Validate inputs
  if (!is.data.frame(df)) {
    stop("rv$df must be a data frame.")
  }
  if (!group_col %in% names(df)) {
    stop(sprintf("Group column '%s' not found.", group_col))
  }

  idx <- which(df[[group_col]] == group_value)

  # Don't remove if only one row remains for this group
  if (length(idx) <= 1) {
    # Log skip only if verbose/debug logging is enabled
    if (isTRUE(getOption("phrshiny.verbose", FALSE))) {
      message(sprintf("[remove_row] Skipped - only one row remains for '%s'", group_value))
    }
    return(invisible(rv))
  }

  # Remove the last row in the group
  last_idx <- idx[length(idx)]
  df <- df[-last_idx, , drop = FALSE]
  rownames(df) <- NULL

  # Suspend table updates during modification
  suspend_hot(TRUE)

  rv$df <- df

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
