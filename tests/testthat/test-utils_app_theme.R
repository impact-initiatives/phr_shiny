# tests/testthat/test-utils_app_theme.R
# Regression guard for the shared app theme extraction: confirm no CSS
# content was lost when moving it out of app_ui.R into iphra_app_theme().

test_that("iphra_app_theme returns a taglist with the expected CSS rules", {
  theme <- iphra_app_theme()
  golem::expect_shinytaglist(theme)

  html <- as.character(theme)
  expect_true(grepl("transform: scale(0.95)", html, fixed = TRUE))
  expect_true(grepl(".dropdown-submenu", html, fixed = TRUE))
  expect_true(grepl("z-index: 2060", html, fixed = TRUE))
})
