# tests/testthat/test-utils_session.R
# Tests for IPHRA Session State Management including checkbox status

library(R6)

# ────────────────────────────────────────────────────────────────────────────────
# Basic IPHRASession Tests
# ────────────────────────────────────────────────────────────────────────────────

test_that("IPHRASession can be created with default values", {
  session <- IPHRASession$new()

  expect_s3_class(session, "IPHRASession")
  expect_true(grepl("IPHRA_Project_", session$get_project_name()))

  metadata <- session$get_metadata()
  expect_true(!is.null(metadata$created_at))
  expect_true(!is.null(metadata$modified_at))
  expect_equal(metadata$version, "1.0.0")
})

test_that("IPHRASession can be created with custom project name", {
  session <- IPHRASession$new(project_name = "Test Project")

  expect_equal(session$get_project_name(), "Test Project")
})

test_that("IPHRASession project name can be updated", {
  session <- IPHRASession$new()
  session$set_project_name("New Project Name")

  expect_equal(session$get_project_name(), "New Project Name")
})

test_that("set_project_name validates input", {
  session <- IPHRASession$new()

  expect_error(session$set_project_name(""), "non-empty character string")
  expect_error(session$set_project_name(123), "non-empty character string")
  expect_error(session$set_project_name(NULL), "non-empty character string")
})

# ────────────────────────────────────────────────────────────────────────────────
# Module Registration Tests
# ────────────────────────────────────────────────────────────────────────────────

test_that("register_module creates module with defaults", {
  session <- IPHRASession$new()

  session$register_module("goals", list(
    selected_objectives = character(0),
    goals_complete = FALSE
  ))

  expect_true(session$has_module("goals"))
  expect_equal(session$get("goals", "selected_objectives"), character(0))
  expect_false(session$get("goals", "goals_complete"))
})

test_that("register_module validates module_id", {
  session <- IPHRASession$new()

  expect_error(session$register_module(123), "single character string")
  expect_error(session$register_module(c("a", "b")), "single character string")
})

test_that("register_module merges with existing state", {
  session <- IPHRASession$new()

  session$register_module("test", list(a = 1, b = 2))
  session$set("test", "a", 10)  # Override default

  # Register again with new key

  session$register_module("test", list(a = 1, b = 2, c = 3))

  # Existing value should be preserved
  expect_equal(session$get("test", "a"), 10)
  # Existing key unchanged
  expect_equal(session$get("test", "b"), 2)
  # New key added
  expect_equal(session$get("test", "c"), 3)
})

test_that("list_modules returns registered module IDs", {
  session <- IPHRASession$new()

  session$register_module("mod1", list(x = 1))
  session$register_module("mod2", list(y = 2))
  session$register_module("mod3", list(z = 3))

  modules <- session$list_modules()
  expect_equal(sort(modules), c("mod1", "mod2", "mod3"))
})

# ────────────────────────────────────────────────────────────────────────────────
# State Get/Set Tests
# ────────────────────────────────────────────────────────────────────────────────

test_that("set and get work correctly", {
  session <- IPHRASession$new()

  session$set("module1", "key1", "value1")
  expect_equal(session$get("module1", "key1"), "value1")
})

test_that("get returns default for missing keys", {
  session <- IPHRASession$new()

  expect_null(session$get("nonexistent", "key"))
  expect_equal(session$get("nonexistent", "key", default = "fallback"), "fallback")
})

test_that("set auto-creates module if not registered", {
  session <- IPHRASession$new()

  session$set("new_module", "key", "value")
  expect_true(session$has_module("new_module"))
  expect_equal(session$get("new_module", "key"), "value")
})

test_that("has_module and has_key work correctly", {
  session <- IPHRASession$new()

  session$register_module("test", list(existing_key = TRUE))

  expect_true(session$has_module("test"))
  expect_false(session$has_module("nonexistent"))

  expect_true(session$has_key("test", "existing_key"))
  expect_false(session$has_key("test", "missing_key"))
  expect_false(session$has_key("nonexistent", "any_key"))
})

test_that("get_module_state returns entire module state", {
  session <- IPHRASession$new()

  session$register_module("test", list(a = 1, b = 2, c = 3))

  state <- session$get_module_state("test")
  expect_equal(state, list(a = 1, b = 2, c = 3))
})

test_that("get_module_state returns empty list for nonexistent module", {
  session <- IPHRASession$new()

  state <- session$get_module_state("nonexistent")
  expect_equal(state, list())
})

test_that("remove deletes a key from module", {
  session <- IPHRASession$new()

  session$register_module("test", list(a = 1, b = 2))
  session$remove("test", "a")

  expect_false(session$has_key("test", "a"))
  expect_true(session$has_key("test", "b"))
})

test_that("clear_module removes all state for module", {
  session <- IPHRASession$new()

  session$register_module("test", list(a = 1, b = 2))
  session$clear_module("test")

  expect_true(session$has_module("test"))
  expect_false(session$has_key("test", "a"))
  expect_false(session$has_key("test", "b"))
})

test_that("clear_all removes all state", {
  session <- IPHRASession$new()

  session$register_module("mod1", list(x = 1))
  session$register_module("mod2", list(y = 2))
  session$clear_all()

  expect_equal(length(session$list_modules()), 0)
})

# ────────────────────────────────────────────────────────────────────────────────
# Serialization Tests
# ────────────────────────────────────────────────────────────────────────────────

test_that("serialize creates valid structure", {
  session <- IPHRASession$new(project_name = "Test Project")

  session$register_module("goals", list(selected = c("A", "B")))
  session$register_module("data", list(imported = TRUE))

  serialized <- session$serialize()

  expect_true(is.list(serialized))
  expect_equal(serialized$iphra_session_version, "1.0.0")
  expect_equal(serialized$project_name, "Test Project")
  expect_true(!is.null(serialized$created_at))
  expect_true(is.list(serialized$state))
  expect_true("goals" %in% names(serialized$state))
  expect_true("data" %in% names(serialized$state))
})

test_that("deserialize restores state correctly", {
  original <- IPHRASession$new(project_name = "Original")

  original$register_module("mod1", list(a = 1, b = 2))
  original$set("mod1", "c", 3)

  serialized <- original$serialize()

  restored <- IPHRASession$new()
  restored$deserialize(serialized)

  expect_equal(restored$get_project_name(), "Original")
  expect_equal(restored$get("mod1", "a"), 1)
  expect_equal(restored$get("mod1", "b"), 2)
  expect_equal(restored$get("mod1", "c"), 3)
})

test_that("deserialize with merge=TRUE merges state", {
  session <- IPHRASession$new()

  session$register_module("existing", list(x = 100))

  new_data <- list(
    iphra_session_version = "1.0.0",
    project_name = "Merged Project",
    state = list(
      new_module = list(y = 200)
    )
  )

  session$deserialize(new_data, merge = TRUE)

  # Existing state preserved
  expect_equal(session$get("existing", "x"), 100)
  # New state added
  expect_equal(session$get("new_module", "y"), 200)
  # Project name updated
  expect_equal(session$get_project_name(), "Merged Project")
})

test_that("deserialize with merge=FALSE replaces state", {
  session <- IPHRASession$new()

  session$register_module("existing", list(x = 100))

  new_data <- list(
    iphra_session_version = "1.0.0",
    project_name = "Replaced Project",
    state = list(
      new_module = list(y = 200)
    )
  )

  session$deserialize(new_data, merge = FALSE)

  # Existing state removed
  expect_false(session$has_module("existing"))
  # New state added
  expect_equal(session$get("new_module", "y"), 200)
})

test_that("deserialize warns on missing version", {
  session <- IPHRASession$new()

  expect_warning(
    session$deserialize(list(state = list())),
    "Missing iphra_session_version"
  )
})

# ────────────────────────────────────────────────────────────────────────────────
# File Save/Load Tests
# ────────────────────────────────────────────────────────────────────────────────

test_that("save_project and load_project work with RDS format", {
  original <- IPHRASession$new(project_name = "RDS Test")

  original$register_module("mod1", list(value = 42))
  original$set("mod1", "extra", "data")

  temp_file <- tempfile(fileext = ".rds")
  on.exit(unlink(temp_file))

  path <- original$save_project(temp_file)

  expect_true(file.exists(path))

  loaded <- IPHRASession$new()
  loaded$load_project(path)

  expect_equal(loaded$get_project_name(), "RDS Test")
  expect_equal(loaded$get("mod1", "value"), 42)
  expect_equal(loaded$get("mod1", "extra"), "data")
})

test_that("save_project and load_project work with JSON format", {
  skip_if_not_installed("jsonlite")

  original <- IPHRASession$new(project_name = "JSON Test")

  original$register_module("mod1", list(value = 42))

  temp_file <- tempfile(fileext = ".json")
  on.exit(unlink(temp_file))

  path <- original$save_project(temp_file)

  expect_true(file.exists(path))

  loaded <- IPHRASession$new()
  loaded$load_project(path)

  expect_equal(loaded$get_project_name(), "JSON Test")
  expect_equal(loaded$get("mod1", "value"), 42)
})

test_that("load_project fails with nonexistent file", {
  session <- IPHRASession$new()

  expect_error(
    session$load_project("/nonexistent/path/file.rds"),
    "File not found"
  )
})

test_that("save_project adds .rds extension if missing", {
  session <- IPHRASession$new(project_name = "Extension Test")

  path_without_ext <- tempfile("test_") |> sub("\\.tmp$", "", x = _)
  on.exit(unlink(paste0(path_without_ext, ".rds")), add = TRUE)

  result_path <- session$save_project(path_without_ext)

  expect_true(grepl("\\.rds$", result_path))
  expect_true(file.exists(result_path))
})

# ────────────────────────────────────────────────────────────────────────────────
# Module & Checkbox Status Round-Trip Tests (through a Shiny session)
# ────────────────────────────────────────────────────────────────────────────────

test_that("iphra_get_modules/iphra_set_module round-trip through save_project/load_project", {
  session_a <- shiny::MockShinySession$new()
  iphra_init_session(session_a)

  iphra_set_module("household_data", list(rows = 42, sector = "fsl"), session_a)
  iphra_set_module("dap_schema_fsl", data.frame(indicator = "x", calc = "prop"), session_a)

  temp_file <- tempfile(fileext = ".rds")
  on.exit(unlink(temp_file))
  session_a$userData$iphra_session$save_project(temp_file)

  session_b <- shiny::MockShinySession$new()
  iphra_init_session(session_b)
  session_b$userData$iphra_session$load_project(temp_file)

  restored <- iphra_get_modules(session_b)
  expect_equal(restored$household_data, list(rows = 42, sector = "fsl"))
  expect_equal(restored$dap_schema_fsl, data.frame(indicator = "x", calc = "prop"))
})

test_that("iphra_snapshot_checkbox_status/iphra_restore_checkbox_status round-trip", {
  session_a <- shiny::MockShinySession$new()
  iphra_init_session(session_a)
  shiny::isolate({
    iphra_set_checkbox_status("data", "household_data_imported", TRUE, session_a)
    iphra_set_checkbox_status("quality", "fsl_quality_complete", TRUE, session_a)
  })

  temp_file <- tempfile(fileext = ".rds")
  on.exit(unlink(temp_file))
  shiny::isolate(iphra_snapshot_checkbox_status(session_a))
  session_a$userData$iphra_session$save_project(temp_file)

  session_b <- shiny::MockShinySession$new()
  iphra_init_session(session_b)
  # Sanity check: freshly initialized session starts FALSE
  expect_false(shiny::isolate(iphra_get_single_checkbox_status("data", "household_data_imported", session_b)))

  session_b$userData$iphra_session$load_project(temp_file)
  shiny::isolate(iphra_restore_checkbox_status(session_b))

  expect_true(shiny::isolate(iphra_get_single_checkbox_status("data", "household_data_imported", session_b)))
  expect_true(shiny::isolate(iphra_get_single_checkbox_status("quality", "fsl_quality_complete", session_b)))
  # Untouched keys should remain at their default
  expect_false(shiny::isolate(iphra_get_single_checkbox_status("cleaning", "main_cleaning_complete", session_b)))
})

test_that("iphra_restore_checkbox_status is a no-op when no snapshot was saved", {
  session <- shiny::MockShinySession$new()
  iphra_init_session(session)

  result <- shiny::isolate(iphra_restore_checkbox_status(session))
  expect_false(result)
})

# ────────────────────────────────────────────────────────────────────────────────
# Session-State Genericization Tests (checkbox_status is no longer hardcoded)
# ────────────────────────────────────────────────────────────────────────────────

test_that("iphra_register_progress auto-vivifies a brand-new category, defaulting to FALSE", {
  session <- shiny::MockShinySession$new()
  iphra_init_session(session)

  # A category no built-in module has ever used - proves genuine dynamism,
  # not just the 3 categories that happened to exist before genericization.
  shiny::isolate(iphra_register_progress("kii_processing", c("fsl_kii_imported", "fsl_kii_cleaned"), session))

  expect_false(shiny::isolate(iphra_get_single_checkbox_status("kii_processing", "fsl_kii_imported", session)))
  expect_false(shiny::isolate(iphra_get_single_checkbox_status("kii_processing", "fsl_kii_cleaned", session)))
})

test_that("iphra_register_progress never clobbers an already-set flag on re-registration", {
  session <- shiny::MockShinySession$new()
  iphra_init_session(session)

  shiny::isolate({
    iphra_register_progress("data", "household_data_imported", session)
    iphra_set_checkbox_status("data", "household_data_imported", TRUE, session)
    # Simulate the module's server running again (e.g. tab revisit)
    iphra_register_progress("data", "household_data_imported", session)
  })

  expect_true(shiny::isolate(iphra_get_single_checkbox_status("data", "household_data_imported", session)))
})

test_that("iphra_set_checkbox_status works for a category that was never pre-registered", {
  session <- shiny::MockShinySession$new()
  iphra_init_session(session)

  # Before the auto-vivify fix, this silently did nothing because the
  # category didn't exist in the hardcoded init tree.
  shiny::isolate(iphra_set_checkbox_status("brand_new_category", "some_flag", TRUE, session))

  expect_true(shiny::isolate(iphra_get_single_checkbox_status("brand_new_category", "some_flag", session)))
})

test_that("iphra_get_checkbox_category returns a plain list of whatever is registered", {
  session <- shiny::MockShinySession$new()
  iphra_init_session(session)

  shiny::isolate({
    iphra_register_progress("quality", c("fsl_quality_complete", "wash_quality_complete"), session)
    iphra_set_checkbox_status("quality", "fsl_quality_complete", TRUE, session)
  })

  result <- shiny::isolate(iphra_get_checkbox_category("quality", session))
  expect_type(result, "list")
  expect_equal(result$fsl_quality_complete, TRUE)
  expect_equal(result$wash_quality_complete, FALSE)
})

test_that("iphra_get_checkbox_category returns an empty list for a category with nothing registered", {
  session <- shiny::MockShinySession$new()
  iphra_init_session(session)

  result <- shiny::isolate(iphra_get_checkbox_category("never_touched", session))
  expect_equal(result, list())
})

test_that("checkbox_status save/load round-trip carries a synthetic new category through", {
  session_a <- shiny::MockShinySession$new()
  iphra_init_session(session_a)
  shiny::isolate({
    iphra_register_progress("kii_processing", "fsl_kii_imported", session_a)
    iphra_set_checkbox_status("kii_processing", "fsl_kii_imported", TRUE, session_a)
  })

  temp_file <- tempfile(fileext = ".rds")
  on.exit(unlink(temp_file))
  shiny::isolate(iphra_snapshot_checkbox_status(session_a))
  session_a$userData$iphra_session$save_project(temp_file)

  session_b <- shiny::MockShinySession$new()
  iphra_init_session(session_b)
  session_b$userData$iphra_session$load_project(temp_file)
  shiny::isolate(iphra_restore_checkbox_status(session_b))

  expect_true(shiny::isolate(iphra_get_single_checkbox_status("kii_processing", "fsl_kii_imported", session_b)))
})

# ────────────────────────────────────────────────────────────────────────────────
# Checkbox Status Helper Tests
# ────────────────────────────────────────────────────────────────────────────────

test_that("iphra_status_icon returns correct icons", {
  checkmark <- iphra_status_icon(TRUE)
  expect_true(grepl("color: green", checkmark))
  expect_true(grepl("10004", checkmark))  # Checkmark Unicode

  x_mark <- iphra_status_icon(FALSE)
  expect_true(grepl("color: red", x_mark))
  expect_true(grepl("10008", x_mark))  # X mark Unicode
})

test_that("iphra_build_status_table creates valid data frame", {
  status_list <- list(
    step_a = TRUE,
    step_b = FALSE,
    step_c = TRUE
  )

  labels <- list(
    step_a = "Step A",
    step_b = "Step B",
    step_c = "Step C"
  )

  df <- iphra_build_status_table(status_list, labels)

  expect_s3_class(df, "data.frame")
  expect_equal(nrow(df), 3)
  expect_true("Step" %in% names(df))
  expect_true("Status" %in% names(df))
  expect_true("Icon" %in% names(df))

  expect_equal(df$Step[1], "Step A")
  expect_equal(df$Status[1], "Complete")
  expect_equal(df$Status[2], "Pending")
})

test_that("iphra_build_status_table handles empty list", {
  df <- iphra_build_status_table(list())

  expect_s3_class(df, "data.frame")
  expect_equal(nrow(df), 0)
})

test_that("iphra_build_status_table generates labels from keys", {
  status_list <- list(
    step_one_complete = TRUE,
    step_two_imported = FALSE
  )

  df <- iphra_build_status_table(status_list)

  # Should convert underscores to spaces and remove suffix
  expect_true(all(grepl("step", tolower(df$Step))))
})

# ────────────────────────────────────────────────────────────────────────────────
# Status Label Functions Tests
# ────────────────────────────────────────────────────────────────────────────────

test_that("data_status_labels returns named list", {
  labels <- data_status_labels()

  expect_true(is.list(labels))
  expect_true("household_data_imported" %in% names(labels))
  expect_equal(labels$household_data_imported, "Household Data")
})

test_that("cleaning_status_labels returns named list", {
  labels <- cleaning_status_labels()

  expect_true(is.list(labels))
  expect_true("main_cleaning_complete" %in% names(labels))
  expect_equal(labels$main_cleaning_complete, "Main Household")
})

test_that("quality_status_labels returns named list", {
  labels <- quality_status_labels()

  expect_true(is.list(labels))
  expect_true("general_quality_complete" %in% names(labels))
  expect_equal(labels$general_quality_complete, "General Quality Checks")
})

test_that("analysis_status_labels returns named list", {
  labels <- analysis_status_labels()

  expect_true(is.list(labels))
  expect_true("demographics_analysis_complete" %in% names(labels))
  expect_equal(labels$demographics_analysis_complete, "Demographics Analysis")
})

test_that("tools_status_labels returns named list", {
  labels <- tools_status_labels()

  expect_true(is.list(labels))
  expect_true("household_tools_complete" %in% names(labels))
  expect_equal(labels$household_tools_complete, "Household Tools")

})

# ────────────────────────────────────────────────────────────────────────────────
# Serialization Selectivity Tests
# ────────────────────────────────────────────────────────────────────────────────

test_that("register_module with serializable=FALSE excludes keys", {
  session <- IPHRASession$new()

  session$register_module(
    "test",
    defaults = list(
      user_data = "important",
      temp_cache = "temporary"
    ),
    serializable = list(
      user_data = TRUE,
      temp_cache = FALSE
    )
  )

  serialized <- session$serialize()

  # user_data should be included
  expect_true("user_data" %in% names(serialized$state$test))
  # temp_cache should be excluded
  expect_false("temp_cache" %in% names(serialized$state$test))
})

# ────────────────────────────────────────────────────────────────────────────────
# Print Method Test
# ────────────────────────────────────────────────────────────────────────────────

test_that("print method works", {
  session <- IPHRASession$new(project_name = "Print Test")

  session$register_module("mod1", list(a = 1))
  session$register_module("mod2", list(b = 2, c = 3))

  output <- capture.output(print(session))

  expect_true(any(grepl("IPHRA Session State", output)))
  expect_true(any(grepl("Print Test", output)))
  expect_true(any(grepl("Modules: 2", output)))
  expect_true(any(grepl("mod1", output)))
  expect_true(any(grepl("mod2", output)))
})

# ────────────────────────────────────────────────────────────────────────────────
# Edge Cases and Data Types
# ────────────────────────────────────────────────────────────────────────────────

test_that("session handles various data types", {
  session <- IPHRASession$new()

  # Numeric
  session$set("test", "numeric", 42.5)
  expect_equal(session$get("test", "numeric"), 42.5)

  # Character vector
  session$set("test", "char_vec", c("a", "b", "c"))
  expect_equal(session$get("test", "char_vec"), c("a", "b", "c"))

  # Named list
  session$set("test", "nested", list(x = 1, y = list(z = 2)))
  expect_equal(session$get("test", "nested"), list(x = 1, y = list(z = 2)))

  # Data frame
  df <- data.frame(a = 1:3, b = c("x", "y", "z"))
  session$set("test", "dataframe", df)
  expect_equal(session$get("test", "dataframe"), df)

  # NULL value
  session$set("test", "null_val", NULL)
  # Note: NULL values may not be stored depending on implementation
  # This tests the current behavior

  # Logical
  session$set("test", "logical", TRUE)
  expect_true(session$get("test", "logical"))
})

test_that("modification updates modified_at timestamp", {
  session <- IPHRASession$new()

  initial_time <- session$get_metadata()$modified_at

  Sys.sleep(0.1)  # Small delay
  session$set("test", "key", "value")

  new_time <- session$get_metadata()$modified_at

  expect_true(new_time > initial_time)
})

# ────────────────────────────────────────────────────────────────────────────────
# Method Chaining Tests
# ────────────────────────────────────────────────────────────────────────────────

test_that("methods support chaining", {
  session <- IPHRASession$new()

  result <- session$
    register_module("mod1", list(a = 1))$
    set("mod1", "b", 2)$
    set("mod1", "c", 3)$
    set_project_name("Chained Project")

  # Should return self

  expect_s3_class(result, "IPHRASession")
  expect_equal(result$get("mod1", "a"), 1)
  expect_equal(result$get("mod1", "b"), 2)
  expect_equal(result$get("mod1", "c"), 3)
  expect_equal(result$get_project_name(), "Chained Project")
})
