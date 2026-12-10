test_that("config accepts a subset of calculators and custom methods", {
  cals <- phr_default_sample_calculators()[c("household", "rate")]
  cfg <- phr_sample_size_config(
    calculators = cals,
    site_methods = c("Census" = "census", "Cluster" = "cluster"),
    site_method_designs = c(census = "simple_random", cluster = "cluster"),
    selected_calculators = "rate"
  )
  expect_named(cfg$calculators, c("household", "rate"))
  expect_equal(cfg$selected_calculators, "rate")
  expect_equal(phr_sample_design("census", cfg$site_method_designs), "simple_random")
  expect_null(phr_sample_design("simple_random_even", cfg$site_method_designs))
})

test_that("config rejects unknown selected calculators and bad designs", {
  expect_error(phr_sample_size_config(selected_calculators = "nope"), "Unknown")
  expect_error(phr_sample_size_config(site_method_designs = c(a = "bogus")))
})

test_that("default design mapping matches the previous behaviour", {
  expect_equal(phr_sample_design("cluster"), "cluster")
  expect_equal(phr_sample_design("systematic_even"), "simple_random")
  expect_null(phr_sample_design("unknown"))
  expect_null(phr_sample_design(NULL))
})
