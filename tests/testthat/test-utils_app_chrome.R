# tests/testthat/test-utils_app_chrome.R
# Tests for the shared "placeholder navbar observer" wiring utility.

test_that("iphra_wire_placeholder logs a placeholder message with the expected origin", {
  harness_server <- function(id) {
    moduleServer(id, function(input, output, session) {
      iphra_wire_placeholder(input, "undo_btn", "Undo", "Edit Menu")
    })
  }

  testServer(harness_server, {
    expect_message(
      session$setInputs(undo_btn = 1),
      "In `Edit Menu`: Undo button clicked \\(placeholder\\)"
    )
  })
})

test_that("iphra_wire_placeholder shows the default notification text and type", {
  captured <- NULL
  testthat::local_mocked_bindings(
    showNotification = function(ui, type = "default", ...) {
      captured <<- list(ui = ui, type = type)
    },
    .package = "shiny"
  )

  harness_server <- function(id) {
    moduleServer(id, function(input, output, session) {
      iphra_wire_placeholder(input, "undo_btn", "Undo", "Edit Menu")
    })
  }

  testServer(harness_server, {
    session$setInputs(undo_btn = 1)
  })

  expect_equal(captured$type, "message")
  expect_true(grepl("Undo functionality coming soon", captured$ui))
})

test_that("iphra_wire_placeholder honors a notify_text override and a non-default notify_type", {
  captured <- list()
  testthat::local_mocked_bindings(
    showNotification = function(ui, type = "default", ...) {
      captured[[length(captured) + 1]] <<- list(ui = ui, type = type)
    },
    .package = "shiny"
  )

  harness_server <- function(id) {
    moduleServer(id, function(input, output, session) {
      iphra_wire_placeholder(
        input, "exit_app_btn", "Exit", "File Menu",
        notify_text = "Exit functionality coming soon - close browser tab to exit"
      )
      iphra_wire_placeholder(
        input, "clear_all_data_btn", "Clear All Data", "Edit Menu",
        notify_type = "warning"
      )
    })
  }

  testServer(harness_server, {
    session$setInputs(exit_app_btn = 1)
    session$setInputs(clear_all_data_btn = 1)
  })

  expect_true(any(vapply(captured, function(x) grepl("close browser tab to exit", x$ui), logical(1))))
  expect_true(any(vapply(captured, function(x) identical(x$type, "warning"), logical(1))))
})
