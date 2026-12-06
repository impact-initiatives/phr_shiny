test_that("livelihoods mapping is configured by the app", {
  on.exit(phr_configure_session(), add = TRUE)
  expect_equal(nrow(phr_default_livelihoods_mapping()), 0)
  expect_equal(phr_livelihoods_category_choices(), character(0))

  phr_configure_session(livelihoods = list(
    default_mapping = data.frame(variable = c("a", "b"), category = "none"),
    categories = c("x", "none")
  ))
  expect_equal(phr_default_livelihoods_mapping()$variable, c("a", "b"))
  expect_named(phr_default_livelihoods_mapping(), c("dataset", "variable", "value", "category"))
  expect_equal(phr_livelihoods_category_choices(), c("x", "none"))

  expect_error(phr_configure_session(livelihoods = list(
    default_mapping = data.frame(foo = 1), categories = "x"
  )))
})

test_that("legacy strategy column is normalized to variable", {
  m <- phr_livelihoods_normalize(data.frame(strategy = " a ", category = "x"))
  expect_equal(m$variable, "a")
  expect_true(is.na(m$value))
})

test_that("mapping rows are added without duplicates", {
  m <- phr_livelihoods_add_rows(NULL, variable = "v", values = c("1", "2"), category = "x")
  m <- phr_livelihoods_add_rows(m, variable = "v", values = c("2", "3"), category = "x")
  expect_equal(m$value, c("1", "2", "3"))
  w <- phr_livelihoods_add_rows(NULL, variable = "v", category = "x")
  expect_equal(nrow(w), 1)
  expect_true(is.na(w$value))
})

test_that("PHRSession stores and serializes the livelihoods mapping", {
  s <- PHRSession$new()
  expect_null(s$get_livelihoods_mapping())
  m <- phr_livelihoods_normalize(data.frame(variable = "v", value = "1", category = "x"))
  s$set_livelihoods_mapping(m)
  expect_equal(s$get_livelihoods_mapping()$variable, "v")
  s$set_livelihoods_mapping(NULL)
  expect_null(s$get_livelihoods_mapping())
})
