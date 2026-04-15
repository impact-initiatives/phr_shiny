# tests/testthat/test-utils_master_tables.R
# Tests for Master Table Helper Functions

# ────────────────────────────────────────────────────────────────────────────────
# Status Icon Tests
# ────────────────────────────────────────────────────────────────────────────────

test_that("status_icon returns correct symbols", {
  expect_equal(status_icon(1), "\u2714")   # Checkmark
  expect_equal(status_icon(0), "\u274C")   # X mark
  expect_equal(status_icon(NA), "\u26A0")  # Warning
})

test_that("status_icon handles logical values", {
  expect_equal(status_icon(TRUE), "\u2714")   # Checkmark
  expect_equal(status_icon(FALSE), "\u274C")  # X mark
})

# ────────────────────────────────────────────────────────────────────────────────
# Matrix Status Table Tests
# ────────────────────────────────────────────────────────────────────────────────

test_that("render_matrix_master_status_table creates valid HTML", {
  status_matrix <- data.frame(
    Step = c("Step 1", "Step 2"),
    Module_A = c(1, 0),
    Module_B = c(1, 1),
    stringsAsFactors = FALSE
  )
  
  result <- render_matrix_master_status_table(status_matrix)
  
  expect_true(inherits(result, "shiny.tag") || inherits(result, "shiny.tag.list"))
  
  # Convert to character for checking content
  html_output <- as.character(result)
  
  expect_true(grepl("table", html_output, ignore.case = TRUE))
  expect_true(grepl("Step 1", html_output))
  expect_true(grepl("Step 2", html_output))
  expect_true(grepl("Module_A", html_output))
  expect_true(grepl("Module_B", html_output))
})

test_that("render_matrix_master_status_table handles empty data", {
  result <- render_matrix_master_status_table(data.frame())
  
  html_output <- as.character(result)
  expect_true(grepl("No status information available", html_output))
})

test_that("render_matrix_master_status_table handles NULL input", {
  result <- render_matrix_master_status_table(NULL)
  
  html_output <- as.character(result)
  expect_true(grepl("No status information available", html_output))
})

test_that("render_matrix_master_status_table adds title when provided", {
  status_matrix <- data.frame(
    Step = c("Step 1"),
    Module_A = c(1),
    stringsAsFactors = FALSE
  )
  
  result <- render_matrix_master_status_table(status_matrix, title = "Test Title")
  
  html_output <- as.character(result)
  expect_true(grepl("Test Title", html_output))
  expect_true(grepl("h4", html_output, ignore.case = TRUE))
})

# ────────────────────────────────────────────────────────────────────────────────
# Status Label Tests
# ────────────────────────────────────────────────────────────────────────────────

test_that("all status label functions return named lists", {
  expect_true(is.list(data_status_labels()))
  expect_true(is.list(cleaning_status_labels()))
  expect_true(is.list(quality_status_labels()))
  expect_true(is.list(analysis_status_labels()))
  expect_true(is.list(tools_status_labels()))
})

# ────────────────────────────────────────────────────────────────────────────────
# Build Status Matrix Tests
# ────────────────────────────────────────────────────────────────────────────────

test_that("build_status_matrix creates correct structure", {
  status_list <- list(
    item_a = TRUE,
    item_b = FALSE
  )
  
  labels <- list(
    item_a = "Item A",
    item_b = "Item B"
  )
  
  steps <- c("Step 1", "Step 2", "Step 3")
  
  result <- build_status_matrix(status_list, labels, steps, step_index = 2)
  
  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 3)
  expect_equal(result$Step, steps)
  expect_true("Item A" %in% names(result))
  expect_true("Item B" %in% names(result))
  
  # Check that only step 2 has values, others are NA
  expect_true(is.na(result$`Item A`[1]))
  expect_equal(result$`Item A`[2], 1)  # TRUE converted to 1
  expect_true(is.na(result$`Item A`[3]))
  
  expect_true(is.na(result$`Item B`[1]))
  expect_equal(result$`Item B`[2], 0)  # FALSE converted to 0
  expect_true(is.na(result$`Item B`[3]))
})

test_that("build_status_matrix defaults to last step", {
  status_list <- list(item = TRUE)
  labels <- list(item = "Item")
  steps <- c("Step 1", "Step 2", "Step 3")
  
  result <- build_status_matrix(status_list, labels, steps)
  
  # Should track the last step by default
  expect_true(is.na(result$Item[1]))
  expect_true(is.na(result$Item[2]))
  expect_equal(result$Item[3], 1)
})

test_that("build_status_matrix handles single step", {
  status_list <- list(item_a = TRUE, item_b = FALSE)
  labels <- list(item_a = "Item A", item_b = "Item B")
  steps <- c("Single Step")
  
  result <- build_status_matrix(status_list, labels, steps, step_index = 1)
  
  expect_equal(nrow(result), 1)
  expect_equal(result$`Item A`[1], 1)
  expect_equal(result$`Item B`[1], 0)
})

test_that("status label functions have expected keys", {
  # Data labels
  data_labels <- data_status_labels()
  expect_true("household_data_imported" %in% names(data_labels))
  expect_true("roster_data_imported" %in% names(data_labels))
  
  # Cleaning labels
  cleaning_labels <- cleaning_status_labels()
  expect_true("main_cleaning_complete" %in% names(cleaning_labels))
  expect_equal(cleaning_labels$main_cleaning_complete, "Main Household")
  expect_equal(cleaning_labels$water_cleaning_complete, "Water Container")
  expect_equal(cleaning_labels$graves_obs_cleaning_complete, "Grave Counting")
  
  # Quality labels
  quality_labels <- quality_status_labels()
  expect_true("general_quality_complete" %in% names(quality_labels))
  expect_true("nutrition_quality_complete" %in% names(quality_labels))
  
  # Analysis labels
  analysis_labels <- analysis_status_labels()
  expect_true("demographics_analysis_complete" %in% names(analysis_labels))
  expect_true("summary_analysis_complete" %in% names(analysis_labels))
  
  # Tools labels
  tools_labels <- tools_status_labels()
  expect_true("household_tools_complete" %in% names(tools_labels))
  expect_true("wash_tools_complete" %in% names(tools_labels))
})
