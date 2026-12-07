test_that("demographics resize keeps values and adds strata columns", {
  d <- phr_demographics_default()
  expect_named(d$tables$age, "Overall")
  expect_equal(nrow(d$tables$age), 21)
  expect_equal(nrow(d$tables$u5), 10)
  expect_equal(nrow(d$tables$sex), 2)
  d$tables$sex$Overall[1] <- 51
  d$strata <- c("A", "B")
  d <- phr_demographics_resize(d)
  expect_named(d$tables$sex, c("Overall", "A", "B"))
  expect_equal(d$tables$sex$Overall[1], 51)
  expect_equal(phr_parse_strata("A, B;A,, Overall"), c("A", "B"))
})

test_that("demographics validation flags distributions not summing to 100", {
  d <- phr_demographics_default()
  expect_length(phr_demographics_problems(d), 0)
  d$tables$age$Overall[1:2] <- c(60, 30)
  expect_match(phr_demographics_problems(d), "sum to 100")
  d$tables$age$Overall[1:2] <- c(60, 40)
  expect_length(phr_demographics_problems(d), 0)
  d$tables$sex$Overall <- c(120, -20)
  expect_true(any(grepl("exceed", phr_demographics_problems(d))))
})

test_that("PHRSession stores and serializes context settings", {
  s <- PHRSession$new()
  expect_null(s$get_context_setting("wash_mapping"))
  m <- phr_livelihoods_normalize(data.frame(variable = "q", category = "Improved water source"))
  s$set_context_setting("wash_mapping", m)
  expect_equal(s$get_context_setting("wash_mapping")$variable, "q")
  expect_equal(s$serialize()$context_settings$wash_mapping$variable, "q")
  expect_true(all(c("Improved water source", "Unimproved sanitation facility") %in%
                    phr_wash_category_choices()))
})
