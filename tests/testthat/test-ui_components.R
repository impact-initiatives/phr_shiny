test_that("phr_badge conveys status with icon and class", {
  html <- as.character(phr_badge("Done", "success"))
  expect_match(html, "phr-badge--success")
  expect_match(html, "Done")
})

test_that("phr_progress clamps its value", {
  expect_match(as.character(phr_progress(150)), "width:100%")
})

test_that("phr_add_rows_to_rhot adds rows", {
  df <- data.frame(a = 1:2, b = c("x", "y"))
  expect_equal(nrow(phr_add_rows_to_rhot(df, n = 2)), 4)
})
