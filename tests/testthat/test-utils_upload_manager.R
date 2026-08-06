# tests/testthat/test-utils_upload_manager.R
# Tests for the shared upload-manager utilities (sheet detection/reading,
# and the reusable upload UI/server wiring).

# ── Pure helpers: no Shiny/testServer needed ────────────────────────────────

test_that("iphra_detect_sheets returns NULL for CSV and non-existent files", {
  csv_path <- tempfile(fileext = ".csv")
  write.csv(data.frame(a = 1:2), csv_path, row.names = FALSE)

  expect_null(iphra_detect_sheets(csv_path, "data.csv"))
  expect_null(iphra_detect_sheets(NULL, NULL))
  expect_null(iphra_detect_sheets("does/not/exist.xlsx", "does/not/exist.xlsx"))
})

test_that("iphra_detect_sheets lists sheet names for a multi-sheet workbook", {
  sheets <- iphra_detect_sheets(
    testthat::test_path("..", "..", "tests", "hh_small.xlsx"),
    "hh_small.xlsx"
  )
  expect_true(length(sheets) > 1)
  expect_true("cleaned_data" %in% sheets)
  expect_true("cleaned_roster" %in% sheets)
})

test_that("iphra_read_tabular reads CSV files", {
  csv_path <- tempfile(fileext = ".csv")
  write.csv(data.frame(a = 1:3, b = c("x", "y", "z")), csv_path, row.names = FALSE)

  df <- iphra_read_tabular(csv_path, "data.csv")
  expect_equal(nrow(df), 3)
  expect_equal(df$a, 1:3)
})

test_that("iphra_read_tabular reads a named sheet from an Excel workbook", {
  path <- testthat::test_path("..", "..", "tests", "hh_small.xlsx")

  df_default <- iphra_read_tabular(path, "hh_small.xlsx")
  df_roster  <- iphra_read_tabular(path, "hh_small.xlsx", sheet = "cleaned_roster")

  expect_true(is.data.frame(df_default))
  expect_true(is.data.frame(df_roster))
  expect_false(identical(names(df_default), names(df_roster)))
})

test_that("iphra_read_tabular errors on an unreadable file", {
  bad_path <- tempfile(fileext = ".xlsx")
  writeLines("not an excel file", bad_path)
  expect_error(iphra_read_tabular(bad_path, "bad.xlsx"))
})

# ── UI helpers ───────────────────────────────────────────────────────────────

test_that("iphra_upload_tabs_ui shows a placeholder when there are no active slots", {
  ns <- NS("test")
  result <- iphra_upload_tabs_ui(ns, list())
  expect_true(grepl("Select at least one sector", as.character(result)))
})

test_that("iphra_upload_tabs_ui builds one tab per active slot with namespaced ids", {
  ns <- NS("test")
  slots <- list(
    list(key = "household", file_id = "file_household", title = "Main Household",
         label = "Upload Household Data"),
    list(key = "roster", file_id = "file_roster", title = "Roster",
         label = "Upload Roster Data")
  )
  html <- as.character(iphra_upload_tabs_ui(ns, slots))
  expect_true(grepl("test-file_household", html))
  expect_true(grepl("test-file_roster", html))
  expect_true(grepl("test-viewer_household", html))
  expect_true(grepl("test-diagnostic_roster", html))
})

test_that("iphra_upload_status_ui reflects uploaded vs. missing slots and label fallback", {
  slots <- list(
    list(key = "household", title = "Main Household", checklist_label = "Household"),
    list(key = "roster", title = "Roster")
  )
  uploaded <- shiny::reactiveValues(household = data.frame(a = 1:5), roster = NULL)

  shiny::isolate({
    html <- as.character(iphra_upload_status_ui(uploaded, slots))
    expect_true(grepl("Household", html))
    expect_true(grepl("\\(5 rows\\)", html))
    expect_true(grepl("Roster", html))
  })
})

# ── Server wiring (testServer) ───────────────────────────────────────────────

test_that("iphra_upload_manager_server populates uploaded data and wires each slot once", {
  slots <- list(
    list(key = "household", file_id = "file_household", title = "Main Household",
         label = "Upload Household Data")
  )

  harness_server <- function(id) {
    moduleServer(id, function(input, output, session) {
      active_slots <- reactive({ slots })
      iphra_upload_manager_server(input, output, session, active_slots)
    })
  }

  csv_path <- tempfile(fileext = ".csv")
  write.csv(data.frame(x = 1:4, y = 4:1), csv_path, row.names = FALSE)

  testServer(harness_server, {
    session$setInputs(file_household = data.frame(
      name = "upload.csv", size = file.size(csv_path),
      type = "text/csv", datapath = csv_path,
      stringsAsFactors = FALSE
    ))

    uploaded <- session$returned
    expect_equal(nrow(uploaded$household), 4)
    expect_equal(uploaded$household$x, 1:4)

    session$flushReact()
    expect_true(grepl("Rows    : 4", output$diagnostic_household))
  })
})

# ── Regression: mod_data_household_server end-to-end through the shared manager ──

test_that("mod_data_household_server imports household+roster data via the upload manager", {
  hh_path     <- tempfile(fileext = ".csv")
  roster_path <- tempfile(fileext = ".csv")
  write.csv(data.frame(uuid = c("u1", "u2", "u3"), admin1 = "A"), hh_path, row.names = FALSE)
  write.csv(data.frame(uuid = c("u1", "u1", "u2"), person_id = c("p1", "p2", "p3")),
            roster_path, row.names = FALSE)

  testServer(mod_data_household_server, {
    iphra_init_session(session)

    session$setInputs(sectors = c("health"))  # needs_roster(TRUE) via "health"
    session$setInputs(file_household = data.frame(
      name = "hh.csv", size = file.size(hh_path), type = "text/csv",
      datapath = hh_path, stringsAsFactors = FALSE
    ))
    session$setInputs(file_roster = data.frame(
      name = "roster.csv", size = file.size(roster_path), type = "text/csv",
      datapath = roster_path, stringsAsFactors = FALSE
    ))
    session$setInputs(import_btn = 1)

    hh_obj <- shiny::isolate(iphra_get_modules(session)$household_data)
    expect_true(inherits(hh_obj, "HouseholdData"))
    expect_true("roster" %in% names(hh_obj$linked_objects))

    status <- shiny::isolate(iphra_get_checkbox_category("data", session))
    expect_true(isTRUE(status$household_data_imported))
    expect_true(isTRUE(status$roster_data_imported))
  })
})
