#' Remove rows from a rhandsontable-compatible data frame
#'
#' @description
#' Safely removes a specified number of rows from a data frame backing a rhandsontable.
#' Can remove from a specific row index or from the end (default).
#' Will not remove more rows than available (silently limits to available rows).
#'
#' @param data A data frame compatible with rhandsontable.
#' @param at Integer. Row index to start removing from (default = last row).
#'   If NULL, removes from the last row. If out of bounds, it's adjusted to valid range.
#' @param n Integer. Number of rows to remove (default = 1).
#'   Will not remove more rows than available.
#'
#' @return A data frame with the specified rows removed. Returns empty data frame
#'   with preserved column structure if all rows are removed.
#'
#' @examples
#' \dontrun{
#' df <- data.frame(ID = 1:5, Name = letters[1:5])
#' remove_rows_to_rhot(df, n = 2)
#' }
#'
#' @export
phr_remove_rows_to_rhot <- function(data, at = NULL, n = 1) {
  # Input validation
  if (is.null(data)) {
    stop("Input data must not be NULL.")
  }
  if (!is.data.frame(data)) {
    stop("Input must be a data frame.")
  }
  if (!is.numeric(n) || length(n) != 1 || n < 1 || !is.finite(n)) {
    stop("Number of rows to remove must be a positive integer.")
  }
  n <- as.integer(n)

  total_rows <- nrow(data)

  # Handle empty data frame
  if (total_rows == 0) {
    return(data)
  }

  # Default to removing from last row if not specified
  if (is.null(at)) {
    at <- total_rows
  }

  # Clamp 'at' to valid range
  at <- as.integer(at)
  if (at > total_rows) at <- total_rows
  if (at <= 0) at <- 1L

  # Calculate indices to remove (don't go beyond data frame bounds)
  remove_indices <- seq(from = at, length.out = min(n, total_rows - at + 1L))
  remove_indices <- remove_indices[remove_indices >= 1L & remove_indices <= total_rows]

  if (length(remove_indices) == 0) {
    return(data)
  }

  remaining <- data[-remove_indices, , drop = FALSE]
  rownames(remaining) <- NULL

  # Reindex IDs if applicable
  if ("ID" %in% names(remaining) && nrow(remaining) > 0) {
    remaining$ID <- seq_len(nrow(remaining))
  }

  return(remaining)
}
