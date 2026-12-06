test_that("phr_use_assets layers tokens, overrides and app theme in order", {
  html <- as.character(phr_use_assets(
    theme = "www/css/app-theme.css",
    vars = list(primary = "#1B5E9A", "--phr-secondary" = "rgb(1, 2, 3)")
  ))
  pos <- function(x) regexpr(x, html, fixed = TRUE)[[1]]
  expect_true(pos("phrshiny/css/tokens.css") < pos("--phr-primary:#1B5E9A;"))
  expect_true(pos("--phr-primary:#1B5E9A;") < pos("www/css/app-theme.css"))
  expect_match(html, "--phr-secondary:rgb(1, 2, 3);", fixed = TRUE)
})

test_that("phr_use_assets rejects unsafe or unnamed vars", {
  expect_error(phr_use_assets(vars = list(primary = "red;}body{display:none")))
  expect_error(phr_use_assets(vars = list("red")))
})
