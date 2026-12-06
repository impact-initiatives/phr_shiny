#' Compute cell merge specifications for Handsontable
#'
#' @description
#' Computes merge cell specifications for rhandsontable based on consecutive
#' groups in a data frame. Uses run-length encoding (RLE) to identify
#' consecutive rows with the same group value and generates merge specs
#' for both the group column and any additional specified columns.
#'
#' @param df A data frame with grouped data.
#' @param group_col Name of the column containing group values (default: "Dimension").
#' @param merge_cols Character vector of additional column names to merge within groups
#'   (default: "Summary"). Columns not found in df are silently ignored.
#'
#' @return JSON string containing merge specifications compatible with
#'   Handsontable's mergeCells option.
#' @export
phr_compute_merges <- function(df, group_col = "Dimension", merge_cols = "Summary") {
  # Handle empty data frame
  if (!is.data.frame(df) || nrow(df) == 0) {
    return(jsonlite::toJSON(list(), auto_unbox = TRUE))
  }

  # Validate group column exists
  if (!group_col %in% names(df)) {
    stop(sprintf("Group column '%s' not found in data frame.", group_col))
  }

  # Filter merge_cols to only those present in df
  merge_cols <- merge_cols[merge_cols %in% names(df)]

  # Handle case where no mergeable columns exist
  if (length(merge_cols) == 0) {
    # Still merge the group column itself
    merge_cols <- character(0)
  }

  # Precompute column indexes (0-based for JavaScript)
  group_col0 <- as.integer(which(names(df) == group_col) - 1L)
  merge_col0 <- if (length(merge_cols) > 0) {
    as.integer(which(names(df) %in% merge_cols) - 1L)
  } else {
    integer(0)
  }

  # Handle NA/empty values in group column - treat them as unique
  group_values <- df[[group_col]]
  na_count <- sum(is.na(group_values))
  empty_count <- sum(group_values == "", na.rm = TRUE)
  if (na_count > 0) {
    group_values[is.na(group_values)] <- paste0(.MERGE_NA_PREFIX, seq_len(na_count))
  }
  if (empty_count > 0) {
    group_values[group_values == ""] <- paste0(.MERGE_EMPTY_PREFIX, seq_len(empty_count))
  }

  # RLE grouping to find consecutive runs
  runs <- rle(group_values)
  ends <- cumsum(runs$lengths)
  starts <- c(1L, head(ends, -1L) + 1L)

  # Pre-allocate merge list
  num_merges <- length(starts) * (1L + length(merge_col0))
  merges <- vector("list", num_merges)
  k <- 1L

  for (i in seq_along(starts)) {
    s <- starts[i]
    e <- ends[i]
    rowspan <- e - s + 1L
    row0 <- as.integer(s - 1L)

    # Merge group column itself
    merges[[k]] <- list(row = row0, col = group_col0, rowspan = rowspan, colspan = 1L)
    k <- k + 1L

    # Merge additional columns
    for (mc in merge_col0) {
      merges[[k]] <- list(row = row0, col = mc, rowspan = rowspan, colspan = 1L)
      k <- k + 1L
    }
  }

  jsonlite::toJSON(merges, auto_unbox = TRUE)
}
