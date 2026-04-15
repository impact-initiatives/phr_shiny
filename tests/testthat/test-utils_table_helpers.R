# Tests for utils_table_helpers.R
#
# These tests cover the rhandsontable helper functions for:
# - Row insertion/removal within groups while preserving merged cells
# - Computing merge specifications for Handsontable
# - Summary value caching and restoration

# ============================================================================
# safe_insert_after_group tests
# ============================================================================

test_that("safe_insert_after_group inserts row after group correctly", {
  df <- data.frame(
    Dimension = c("A", "A", "B", "B"),
    Value = c(1, 2, 3, 4),
    stringsAsFactors = FALSE
  )
  new_row <- data.frame(Dimension = "A", Value = 5, stringsAsFactors = FALSE)

  result <- safe_insert_after_group(df, "A", new_row, group_col = "Dimension")

  expect_equal(nrow(result), 5)
  expect_equal(result$Dimension, c("A", "A", "A", "B", "B"))
  expect_equal(result$Value, c(1, 2, 5, 3, 4))
})

test_that("safe_insert_after_group inserts row at end when group is last", {
  df <- data.frame(
    Dimension = c("A", "A", "B", "B"),
    Value = c(1, 2, 3, 4),
    stringsAsFactors = FALSE
  )
  new_row <- data.frame(Dimension = "B", Value = 5, stringsAsFactors = FALSE)

  result <- safe_insert_after_group(df, "B", new_row, group_col = "Dimension")

  expect_equal(nrow(result), 5)
  expect_equal(result$Dimension, c("A", "A", "B", "B", "B"))
  expect_equal(result$Value, c(1, 2, 3, 4, 5))
})

test_that("safe_insert_after_group appends when group not found", {
  df <- data.frame(
    Dimension = c("A", "A"),
    Value = c(1, 2),
    stringsAsFactors = FALSE
  )
  new_row <- data.frame(Dimension = "C", Value = 5, stringsAsFactors = FALSE)

  result <- safe_insert_after_group(df, "C", new_row, group_col = "Dimension")

  expect_equal(nrow(result), 3)
  expect_equal(result$Dimension, c("A", "A", "C"))
  expect_equal(result$Value, c(1, 2, 5))
})

test_that("safe_insert_after_group handles missing columns in new_row", {
  df <- data.frame(
    Dimension = c("A", "A"),
    Value = c(1, 2),
    Extra = c("x", "y"),
    stringsAsFactors = FALSE
  )
  new_row <- data.frame(Dimension = "A", Value = 3, stringsAsFactors = FALSE)

  result <- safe_insert_after_group(df, "A", new_row, group_col = "Dimension")

  expect_equal(nrow(result), 3)
  expect_equal(ncol(result), 3)
  expect_equal(result$Extra[3], "")  # Missing column filled with empty string
})

test_that("safe_insert_after_group validates inputs", {
  df <- data.frame(Dimension = c("A"), Value = c(1), stringsAsFactors = FALSE)
  new_row <- data.frame(Dimension = "A", Value = 2, stringsAsFactors = FALSE)

  # Missing group column
  expect_error(
    safe_insert_after_group(df, "A", new_row, group_col = "Missing"),
    "Group column 'Missing' not found"
  )

  # Non-data frame input
  expect_error(
    safe_insert_after_group("not a df", "A", new_row),
    "must be a data frame"
  )

  # Multi-row new_row
  multi_row <- data.frame(Dimension = c("A", "A"), Value = c(1, 2))
  expect_error(
    safe_insert_after_group(df, "A", multi_row),
    "must contain exactly one row"
  )
})

test_that("safe_insert_after_group handles single row data frame", {
  df <- data.frame(
    Dimension = "A",
    Value = 1,
    stringsAsFactors = FALSE
  )
  new_row <- data.frame(Dimension = "A", Value = 2, stringsAsFactors = FALSE)

  result <- safe_insert_after_group(df, "A", new_row, group_col = "Dimension")

  expect_equal(nrow(result), 2)
  expect_equal(result$Value, c(1, 2))
})

test_that("safe_insert_after_group handles numeric columns correctly", {
  df <- data.frame(
    Dimension = c("A", "B"),
    NumCol = c(1.5, 2.5),
    stringsAsFactors = FALSE
  )
  new_row <- data.frame(Dimension = "A", stringsAsFactors = FALSE)

  result <- safe_insert_after_group(df, "A", new_row, group_col = "Dimension")

  expect_true(is.na(result$NumCol[2]))  # NA for missing numeric
})

# ============================================================================
# compute_merges tests
# ============================================================================

test_that("compute_merges generates correct JSON for simple groups", {
  df <- data.frame(
    Dimension = c("A", "A", "B", "B"),
    Summary = c("", "", "", ""),
    stringsAsFactors = FALSE
  )

  result <- compute_merges(df, group_col = "Dimension", merge_cols = "Summary")
  merges <- jsonlite::fromJSON(result)

  # Should have 4 merge entries: 2 groups x (1 group_col + 1 merge_col)
  expect_equal(nrow(merges), 4)

  # First group (A) should start at row 0, span 2 rows
  first_group_merges <- merges[merges$row == 0, ]
  expect_equal(nrow(first_group_merges), 2)
  expect_true(all(first_group_merges$rowspan == 2))
})

test_that("compute_merges handles empty data frame", {
  df <- data.frame(Dimension = character(), Summary = character())

  result <- compute_merges(df)

  expect_equal(result, "[]")
})

test_that("compute_merges handles missing merge columns gracefully", {
  df <- data.frame(
    Dimension = c("A", "A"),
    Value = c(1, 2),
    stringsAsFactors = FALSE
  )

  result <- compute_merges(df, group_col = "Dimension", merge_cols = "NonExistent")
  merges <- jsonlite::fromJSON(result)

  # Should only merge the Dimension column itself
  expect_equal(nrow(merges), 1)
  expect_equal(merges$col[1], 0)  # Dimension column
})

test_that("compute_merges validates group column exists", {
  df <- data.frame(Value = c(1, 2))

  expect_error(
    compute_merges(df, group_col = "NonExistent"),
    "Group column 'NonExistent' not found"
  )
})

test_that("compute_merges handles single row groups", {
  df <- data.frame(
    Dimension = c("A", "B", "C"),
    Summary = c("s1", "s2", "s3"),
    stringsAsFactors = FALSE
  )

  result <- compute_merges(df, group_col = "Dimension", merge_cols = "Summary")
  merges <- jsonlite::fromJSON(result)

  # All rowspans should be 1 for single-row groups
  expect_true(all(merges$rowspan == 1))
})

test_that("compute_merges handles multiple merge columns", {
  df <- data.frame(
    Dimension = c("A", "A", "B"),
    Col1 = c("", "", ""),
    Col2 = c("", "", ""),
    stringsAsFactors = FALSE
  )

  result <- compute_merges(df, group_col = "Dimension", merge_cols = c("Col1", "Col2"))
  merges <- jsonlite::fromJSON(result)

  # 2 groups, each merging Dimension + Col1 + Col2 = 6 total merges
  expect_equal(nrow(merges), 6)
})

# ============================================================================
# get_group_rows tests
# ============================================================================

test_that("get_group_rows identifies correct row indices", {
  df <- data.frame(
    Dimension = c("A", "A", "B", "B", "B"),
    stringsAsFactors = FALSE
  )

  result <- get_group_rows(df, group_col = "Dimension")

  expect_equal(result[["A"]], 1:2)
  expect_equal(result[["B"]], 3:5)
})

test_that("get_group_rows handles empty data frame", {
  df <- data.frame(Dimension = character())

  result <- get_group_rows(df, group_col = "Dimension")

  expect_equal(result, list())
})

test_that("get_group_rows handles single row per group", {
  df <- data.frame(
    Dimension = c("A", "B", "C"),
    stringsAsFactors = FALSE
  )

  result <- get_group_rows(df, group_col = "Dimension")

  expect_equal(result[["A"]], 1)
  expect_equal(result[["B"]], 2)
  expect_equal(result[["C"]], 3)
})

test_that("get_group_rows validates group column", {
  df <- data.frame(Value = c(1, 2))

  expect_error(
    get_group_rows(df, group_col = "Dimension"),
    "Group column 'Dimension' not found"
  )
})

# ============================================================================
# add_rows_to_rhot tests
# ============================================================================

test_that("add_rows_to_rhot adds rows at end by default", {
  df <- data.frame(ID = 1:3, Name = c("A", "B", "C"), stringsAsFactors = FALSE)

  result <- add_rows_to_rhot(df, n = 2)

  expect_equal(nrow(result), 5)
  expect_equal(result$ID, 1:5)
  expect_equal(result$Name[4:5], c("", ""))
})

test_that("add_rows_to_rhot adds rows at specific position", {
  df <- data.frame(ID = 1:3, Name = c("A", "B", "C"), stringsAsFactors = FALSE)

  result <- add_rows_to_rhot(df, n = 1, at = 1)

  expect_equal(nrow(result), 4)
  expect_equal(result$ID, 1:4)
  expect_equal(result$Name[1], "A")
  expect_equal(result$Name[2], "")
  expect_equal(result$Name[3:4], c("B", "C"))
})

test_that("add_rows_to_rhot prepends rows when at <= 0", {
  df <- data.frame(ID = 1:2, Name = c("A", "B"), stringsAsFactors = FALSE)

  result <- add_rows_to_rhot(df, n = 1, at = 0)

  expect_equal(nrow(result), 3)
  expect_equal(result$Name[1], "")
  expect_equal(result$Name[2:3], c("A", "B"))
})

test_that("add_rows_to_rhot handles different column types", {
  # Use fixed dates for reproducibility in tests
  test_dates <- as.Date(c("2023-01-01", "2023-01-02"))
  df <- data.frame(
    NumCol = c(1.5, 2.5),
    IntCol = c(1L, 2L),
    CharCol = c("a", "b"),
    LogCol = c(TRUE, FALSE),
    DateCol = test_dates,
    stringsAsFactors = FALSE
  )

  result <- add_rows_to_rhot(df, n = 1)

  expect_equal(nrow(result), 3)
  expect_true(is.na(result$NumCol[3]))
  expect_true(is.na(result$IntCol[3]))
  expect_equal(result$CharCol[3], "")
  expect_true(is.na(result$LogCol[3]))
  expect_true(is.na(result$DateCol[3]))
})

test_that("add_rows_to_rhot validates inputs", {
  expect_error(add_rows_to_rhot(NULL), "must not be NULL")
  expect_error(add_rows_to_rhot("not a df"), "must be a data frame")
  expect_error(add_rows_to_rhot(data.frame(x = 1), n = 0), "positive integer")
  expect_error(add_rows_to_rhot(data.frame(x = 1), n = -1), "positive integer")
})

# ============================================================================
# remove_rows_to_rhot tests
# ============================================================================

test_that("remove_rows_to_rhot removes from end by default", {
  df <- data.frame(ID = 1:5, Name = letters[1:5], stringsAsFactors = FALSE)

  result <- remove_rows_to_rhot(df, n = 2)

  expect_equal(nrow(result), 3)
  expect_equal(result$ID, 1:3)
  expect_equal(result$Name, c("a", "b", "c"))
})

test_that("remove_rows_to_rhot removes from specific position", {
  df <- data.frame(ID = 1:5, Name = letters[1:5], stringsAsFactors = FALSE)

  result <- remove_rows_to_rhot(df, at = 2, n = 2)

  expect_equal(nrow(result), 3)
  expect_equal(result$ID, 1:3)
  expect_equal(result$Name, c("a", "d", "e"))
})

test_that("remove_rows_to_rhot handles removing more rows than available", {
  df <- data.frame(ID = 1:3, Name = letters[1:3], stringsAsFactors = FALSE)

  result <- remove_rows_to_rhot(df, n = 10)

  expect_equal(nrow(result), 0)
  expect_equal(ncol(result), 2)  # Preserves column structure
})

test_that("remove_rows_to_rhot handles empty data frame", {
  df <- data.frame(ID = integer(), Name = character(), stringsAsFactors = FALSE)

  result <- remove_rows_to_rhot(df, n = 1)

  expect_equal(nrow(result), 0)
})

test_that("remove_rows_to_rhot reindexes IDs", {
  df <- data.frame(ID = 1:5, Name = letters[1:5], stringsAsFactors = FALSE)

  result <- remove_rows_to_rhot(df, at = 2, n = 1)

  expect_equal(result$ID, 1:4)
})

test_that("remove_rows_to_rhot validates inputs", {
  expect_error(remove_rows_to_rhot(NULL), "must not be NULL")
  expect_error(remove_rows_to_rhot("not a df"), "must be a data frame")
  expect_error(remove_rows_to_rhot(data.frame(x = 1), n = 0), "positive integer")
})

test_that("remove_rows_to_rhot handles out-of-bounds at parameter", {
  df <- data.frame(ID = 1:3, Name = letters[1:3], stringsAsFactors = FALSE)

  # at > nrow should be clamped
  result <- remove_rows_to_rhot(df, at = 100, n = 1)
  expect_equal(nrow(result), 2)
  expect_equal(result$Name, c("a", "b"))

  # at <= 0 should be clamped to 1
  result2 <- remove_rows_to_rhot(df, at = -5, n = 1)
  expect_equal(nrow(result2), 2)
  expect_equal(result2$Name, c("b", "c"))
})

# ============================================================================
# restore_cached_summaries tests
# ============================================================================

test_that("restore_cached_summaries restores values to empty cells", {
  # Create a mock reactiveValues-like object
  rv <- list(
    df = data.frame(
      Dimension = c("A", "A", "B"),
      Summary = c("", "x", ""),
      stringsAsFactors = FALSE
    )
  )

  summary_cache <- list(A = "cached_A", B = "cached_B")

  result <- restore_cached_summaries(rv, summary_cache)

  expect_equal(result$df$Summary[1], "cached_A")
  expect_equal(result$df$Summary[3], "cached_B")
})

test_that("restore_cached_summaries does not overwrite existing values", {
  rv <- list(
    df = data.frame(
      Dimension = c("A", "B"),
      Summary = c("existing", ""),
      stringsAsFactors = FALSE
    )
  )

  summary_cache <- list(A = "cached_A", B = "cached_B")

  result <- restore_cached_summaries(rv, summary_cache)

  expect_equal(result$df$Summary[1], "existing")  # Not overwritten
  expect_equal(result$df$Summary[2], "cached_B")  # Restored
})

test_that("restore_cached_summaries handles empty cache", {
  rv <- list(
    df = data.frame(
      Dimension = c("A"),
      Summary = c(""),
      stringsAsFactors = FALSE
    )
  )

  result <- restore_cached_summaries(rv, list())

  expect_equal(result$df$Summary[1], "")
})

test_that("restore_cached_summaries handles missing columns gracefully", {
  rv <- list(
    df = data.frame(
      Dimension = c("A"),
      Value = c(1),
      stringsAsFactors = FALSE
    )
  )

  summary_cache <- list(A = "cached")

  result <- restore_cached_summaries(rv, summary_cache, summary_col = "Summary")

  # Should return unchanged when Summary column doesn't exist
  expect_equal(result$df, rv$df)
})

# ============================================================================
# Integration tests for add_row and remove_row
# ============================================================================

# Note: These functions require Shiny reactive context, so we test the
# underlying logic through the simpler helper functions above.
# Full integration tests would require running within a Shiny test server.

test_that("add_row helper components work together", {
  # Test the core insertion logic that add_row uses
  df <- data.frame(
    Dimension = c("Group1", "Group1", "Group2", "Group2"),
    Summary = c("s1", "", "s2", ""),
    Value = c(1, 2, 3, 4),
    stringsAsFactors = FALSE
  )

  # Simulate adding a row to Group1
  new_row <- data.frame(
    Dimension = "Group1",
    Summary = "",
    Value = NA_real_,
    stringsAsFactors = FALSE
  )

  result <- safe_insert_after_group(df, "Group1", new_row, group_col = "Dimension")

  # Verify insertion

  expect_equal(nrow(result), 5)
  expect_equal(result$Dimension, c("Group1", "Group1", "Group1", "Group2", "Group2"))

  # Verify merges still work correctly
  merges_json <- compute_merges(result, group_col = "Dimension", merge_cols = "Summary")
  merges <- jsonlite::fromJSON(merges_json)

  # Group1 should now span 3 rows
  group1_merge <- merges[merges$row == 0, ]
  expect_true(all(group1_merge$rowspan == 3))
})

test_that("remove_row preserves merge integrity", {
  df <- data.frame(
    Dimension = c("Group1", "Group1", "Group1", "Group2", "Group2"),
    Summary = c("s1", "", "", "s2", ""),
    Value = c(1, 2, 3, 4, 5),
    stringsAsFactors = FALSE
  )

  # Simulate removing a row from Group1 (last row of group)
  idx <- which(df$Dimension == "Group1")
  last_idx <- idx[length(idx)]
  result <- df[-last_idx, , drop = FALSE]

  # Verify removal
  expect_equal(nrow(result), 4)
  expect_equal(sum(result$Dimension == "Group1"), 2)

  # Verify merges still work correctly
  merges_json <- compute_merges(result, group_col = "Dimension", merge_cols = "Summary")
  merges <- jsonlite::fromJSON(merges_json)

  # Group1 should now span 2 rows
  group1_merge <- merges[merges$row == 0, ]
  expect_true(all(group1_merge$rowspan == 2))
})
