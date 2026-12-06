# --- Safe insertion helper ---
#' Insert a row after the last row of a group in a data frame
#'
#' @description
#' Safely inserts a new row into a data frame after the last occurrence of a
#' specified group value. Handles edge cases including empty data frames,
#' non-existent groups, and column mismatches.
#'
#' @param df A data frame.
#' @param group_value The value in the group column to insert after.
#' @param new_row A single-row data frame to insert.
#' @param group_col Name of the column containing group values (default: "Dimension").
#'
#' @return A data frame with the new row inserted.
#' @export
phr_safe_insert_after_group <- function(df, group_value, new_row, group_col = "Dimension") {
  # Input validation
 if (!is.data.frame(df)) {
    stop("Input 'df' must be a data frame.")
  }
  if (!is.data.frame(new_row)) {
    stop("Input 'new_row' must be a data frame.")
  }
  if (!group_col %in% names(df)) {
    stop(sprintf("Group column '%s' not found in data frame.", group_col))
  }
  if (nrow(new_row) != 1) {
    stop("new_row must contain exactly one row.")
  }

  # Handle column alignment - ensure new_row has same columns as df
  missing_cols <- setdiff(names(df), names(new_row))
  extra_cols <- setdiff(names(new_row), names(df))

  if (length(missing_cols) > 0) {
    for (col in missing_cols) {
      new_row[[col]] <- if (is.numeric(df[[col]])) NA_real_ else ""
    }
  }

  # Align column order and drop extra columns
  new_row <- new_row[, names(df), drop = FALSE]

  # Find insertion point
  idx <- which(df[[group_col]] == group_value)

  # If group not found, append at end
  if (length(idx) == 0) {
    result <- rbind(df, new_row)
    rownames(result) <- NULL
    return(as.data.frame(result, stringsAsFactors = FALSE))
  }

  last_index <- max(idx)
  n <- nrow(df)

  # If last row of group is also last row of df, simply append
  if (last_index >= n) {
    result <- rbind(df, new_row)
    rownames(result) <- NULL
    return(as.data.frame(result, stringsAsFactors = FALSE))
  }

  # Insert between rows
  top <- df[seq_len(last_index), , drop = FALSE]
  bottom <- df[seq(last_index + 1L, n), , drop = FALSE]

  result <- rbind(top, new_row, bottom)
  rownames(result) <- NULL
  as.data.frame(result, stringsAsFactors = FALSE)
}
