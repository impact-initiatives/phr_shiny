test_that("phr_tool_presets reads a named list of codes", {
  tool <- list(get = function(field) list(core = c(1, 2), full = 3:4))
  p <- phr_tool_presets(tool)
  expect_equal(names(p), c("core", "full"))
  expect_equal(p$core, c("1", "2"))
  expect_equal(phr_tool_presets(list(get = function(field) NULL)), list())
})

test_that("phr_match_objective_codes combines primary and secondary codes", {
  proto <- list(framework = list(
    modified_primary_indicator_codes = data.frame(indicator_code = c("1", "2")),
    modified_secondary_indicator_codes = data.frame(indicator_code = c("2", "3"))
  ))
  expect_equal(phr_match_objective_codes(proto), c("1", "2", "3"))
  expect_equal(phr_match_objective_codes(proto, available = c("3", "9", "1")), c("3", "1"))
  expect_equal(phr_match_objective_codes(list(framework = NULL)), character(0))
})
