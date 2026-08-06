# tests/testthat/test-utils_sector_dispatch.R
# Tests for the shared sector-dispatch gating utilities

test_that("iphra_sector_dispatch_server starts only active sectors, exactly once each", {
  call_log <- character(0)
  tracker <- function(key) function(id) { call_log <<- c(call_log, paste0(key, ":", id)) }

  sector_defs <- list(
    fsl  = list(id = "quality_fsl",  server = tracker("fsl")),
    wash = list(id = "quality_wash", server = tracker("wash")),
    nut  = list(id = "quality_nut",  server = tracker("nut"))
  )

  harness_server <- function(id) {
    moduleServer(id, function(input, output, session) {
      active_sectors <- reactive({ input$sectors })
      iphra_sector_dispatch_server(active_sectors, sector_defs)
    })
  }

  testServer(harness_server, {
    session$setInputs(sectors = c("fsl", "wash"))
    expect_setequal(call_log, c("fsl:quality_fsl", "wash:quality_wash"))

    # Adding a third sector re-runs the dispatcher observer; fsl/wash must
    # NOT be re-instantiated (call_log length must stay at 3, not 5).
    session$setInputs(sectors = c("fsl", "wash", "nut"))
    expect_equal(length(call_log), 3)
    expect_setequal(call_log, c("fsl:quality_fsl", "wash:quality_wash", "nut:quality_nut"))
  })
})

test_that("iphra_sector_tabs_ui shows only active sectors' tabs and a placeholder when empty", {
  sector_defs <- list(
    fsl  = list(id = "quality_fsl", ui = function(id) tagList("FSL UI marker", id),
                icon = "cutlery", label = "FSL"),
    wash = list(id = "quality_wash", ui = function(id) tagList("WASH UI marker", id),
                icon = "tint", label = "WASH")
  )
  ns <- NS("test")

  empty_result <- iphra_sector_tabs_ui(ns, character(0), sector_defs)
  expect_true(grepl("Select at least one sector", as.character(empty_result)))

  one_result <- iphra_sector_tabs_ui(ns, "fsl", sector_defs)
  html <- as.character(one_result)
  expect_true(grepl("FSL UI marker", html))
  expect_false(grepl("WASH UI marker", html))
})
