mock_report <- function() {
  R6::R6Class(
    "MockReport",
    public = list(
      calls = list(),
      generate_quarto_doc = function(type = NULL, output_file = NULL, ...) {
        self$calls[[length(self$calls) + 1L]] <- list(type = type, file = output_file)
        writeLines("doc", output_file)
        invisible(self)
      }
    ),
    private = list(
      ..document_registry = function() {
        list(word = list(template = "a.qmd", format = "docx"),
             powerpoint = list(template = "b.qmd", format = "pptx"))
      }
    )
  )$new()
}

test_that("registry is read from the private ..document_registry", {
  r <- mock_report()
  expect_named(phr_report_registry(r), c("word", "powerpoint"))
  expect_equal(unname(phr_report_choices(r)), c("word", "powerpoint"))
  expect_equal(names(phr_report_choices(r, c(word = "Word report")))[1], "Word report")
  expect_equal(phr_report_ext(r, "powerpoint"), "pptx")
  expect_equal(phr_report_registry(NULL), list())
  expect_equal(phr_report_registry(list()), list())
})

test_that("PHRSession stores the Report object", {
  s <- PHRSession$new()
  expect_null(s$get_report())
  r <- mock_report()
  s$set_report(r)
  expect_identical(s$get_report(), r)
  expect_error(s$set_report("nope"))
  s$set_report(NULL)
  expect_null(s$get_report())
})

test_that("phr_report_generate calls generate_quarto_doc with type and path", {
  r <- mock_report()
  f <- tempfile(fileext = ".docx")
  phr_report_generate(r, "word", f)
  expect_equal(r$calls[[1]], list(type = "word", file = f))
  expect_true(file.exists(f))
})
