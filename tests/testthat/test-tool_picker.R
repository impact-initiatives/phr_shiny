picker_protocol <- function() {
  objs <- data.frame(
    objective_code = c("1", "2"), sector = c("Health", "WASH"),
    pillar = c("P1", "P2"), sub_pillar = c("S1", "S2"),
    stringsAsFactors = FALSE
  )
  bank <- data.frame(
    tool = "household", objective_code = c("1", "2"),
    indicator_code = c("101", "201"), indicator_name = c("Ind A", "Ind B"),
    stringsAsFactors = FALSE
  )
  proto <- suppressMessages(phr::Protocol$new())
  suppressMessages({
    proto$framework$set(field = "master_objectives_schema", value = objs)
    proto$framework$set(field = "modified_objectives_schema", value = objs)
    proto$framework$set(field = "modified_indicator_bank", value = bank)
  })
  proto
}

picker_app <- function(proto) {
  function(input, output, session) {
    suppressMessages(phr_set_module("protocol", proto, session))
    mod_phr_tool_picker_server(
      "picker", role = "tool_x", present_field = ".tool_x", bank_tool = "household"
    )
  }
}

test_that("tool picker filters do not error or create a tool before one is added", {
  proto <- picker_protocol()
  shiny::testServer(picker_app(proto), {
    # testServer reports an observer error as a warning
    expect_no_warning(suppressMessages(
      session$setInputs(`picker-sector_filter` = "Health")
    ))
    expect_length(proto$tools, 0)
  })
})

test_that("tool picker saves the filter selection on an added tool", {
  proto <- picker_protocol()
  tool <- suppressMessages(phr::HouseholdTool$new(name = "tool_x"))
  suppressMessages(proto$set(field = "tools", role = "tool_x", value = tool))
  shiny::testServer(picker_app(proto), {
    suppressMessages(session$setInputs(`picker-sector_filter` = "Health"))
    saved <- proto$tools[["tool_x"]]
    expect_true(inherits(saved, "HouseholdTool"))
    expect_equal(phr_tool_field(saved, "selected_sectors"), "Health")
    expect_equal(phr_tool_field(saved, "available_sectors"), c("Health", "WASH"))
    expect_equal(phr_tool_field(saved, "available_indicator_codes"), "101")
  })
})

test_that("phr_save_tool_field ignores a placeholder that is not a tool", {
  expect_no_error(phr_save_tool_field(list(..selected_sectors = "a"), "selected_sectors", "b"))
})
