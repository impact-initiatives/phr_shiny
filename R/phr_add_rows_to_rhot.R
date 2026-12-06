#' Add rows to a rhandsontable-compatible data frame
#'
#' @description
#' Safely adds a specified number of rows to a data frame backing a rhandsontable.
#' Rows can be added at a specific index or appended to the end (default).
#' New rows are initialized with appropriate default values based on column types.
#'
#' @param data A data frame compatible with rhandsontable.
#' @param n Integer. Number of new rows to add (default = 1).
#' @param at Integer. Optional row index position at which to insert the new rows.
#'   If NULL or greater than nrow(data), rows are appended at the end.
#'   If <= 0, rows are prepended at the beginning.
#'
#' @return A data frame with the new rows added.
#'
#' @examples
#' \dontrun{
#' df <- data.frame(ID = 1:3, Name = c("A", "B", "C"))
#' add_rows_to_rhot(df, n = 2)
#' }
#'
#' @export
phr_add_rows_to_rhot <- function(data, n = 1, at = NULL) {
  # Input validation
  if (is.null(data)) {
    stop("Input data must not be NULL.")
  }
  if (!is.data.frame(data)) {
    stop("Input must be a data frame.")
  }
  if (!is.numeric(n) || length(n) != 1 || n < 1 || !is.finite(n)) {
    stop("Number of rows to add must be a positive integer.")
  }
  n <- as.integer(n)

  # Create blank rows matching existing structure
  blank_row <- as.data.frame(
    lapply(data, function(col) {
      if (is.numeric(col)) {
        return(NA_real_)
      } else if (is.logical(col)) {
        return(NA)
      } else if (is.integer(col)) {
        return(NA_integer_)
      } else if (inherits(col, "Date")) {
        return(as.Date(NA))
      } else if (inherits(col, "POSIXt")) {
        return(as.POSIXct(NA))
      } else if (is.factor(col)) {
        return(factor(NA, levels = levels(col)))
      } else {
        return("")
      }
    }),
    stringsAsFactors = FALSE
  )

  new_rows <- blank_row[rep(1, n), , drop = FALSE]
  rownames(new_rows) <- NULL

  # Determine insertion point and combine
  total_rows <- nrow(data)

  if (is.null(at) || at > total_rows) {
    # Append at end
    combined <- rbind(data, new_rows)
  } else if (at <= 0) {
    # Prepend at beginning
    combined <- rbind(new_rows, data)
  } else {
    # Insert at specified position
    at <- as.integer(at)
    top_part <- data[seq_len(at), , drop = FALSE]
    bottom_part <- if (at < total_rows) data[seq(at + 1L, total_rows), , drop = FALSE] else data[0, , drop = FALSE]
    combined <- rbind(top_part, new_rows, bottom_part)
  }

  rownames(combined) <- NULL

  # Reindex IDs if applicable
  if ("ID" %in% names(combined)) {
    combined$ID <- seq_len(nrow(combined))
  }

  return(combined)
}
