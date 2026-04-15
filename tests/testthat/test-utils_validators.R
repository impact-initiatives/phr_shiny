
# options(IPHRA_TEST_MODE = TRUE)
# trace(
#   what = iphra_error,
#   tracer = quote({
#     cat("\n=====================\nENTERED iphra_error()\n=====================\n")
#   }),
#   print = FALSE
# )

library(shiny)

# ---- Helper for local Shiny notification mocking ----
.fake_showNotification_factory <- function(note_env) {
  force(note_env)
  function(message, type = "message") {
    cat("FAKE NOTIFY TRIGGERED: ", message, " [", type, "]\n")
    note_env$note <- list(msg = message, type = type)
    invisible(NULL)
  }
}

# Aliases to allow mocking namespaced shiny calls
isRunning <- shiny::isRunning
showNotification <- shiny::showNotification
req <- shiny::req

# Single Value Unit Tests ------------------

testthat::test_that("iphra_validate_not_null works correctly", {
  expect_invisible(iphra_validate_not_null(1))
  expect_error(iphra_validate_not_null(NULL))
  expect_error(iphra_validate_not_null(NA))
})

testthat::test_that("iphra_validate_numeric correctly validates numerics", {
  expect_invisible(iphra_validate_numeric(42))
  expect_error(iphra_validate_numeric("42"))
  expect_error(iphra_validate_numeric(TRUE))
  expect_error(iphra_validate_numeric(NA_real_)) # should fail on NA
})

testthat::test_that("iphra_validate_character works as expected", {
  expect_invisible(iphra_validate_character("hello"))
  expect_error(iphra_validate_character(42))
  expect_error(iphra_validate_character(TRUE))
  expect_error(iphra_validate_character(NA_character_))
})

testthat::test_that("iphra_validate_logical works as expected", {
  expect_invisible(iphra_validate_logical(TRUE))
  expect_invisible(iphra_validate_logical(FALSE))
  expect_error(iphra_validate_logical(1))
  expect_error(iphra_validate_logical("TRUE"))
})

testthat::test_that("iphra_validate_date correctly checks dates", {
  expect_invisible(iphra_validate_date(as.Date("2023-01-01")))
  expect_invisible(iphra_validate_date("2023-01-01"))  # valid convertible
  expect_invisible(iphra_validate_date("2023/01/01"))  # should pass safely convertible formats
  expect_error(iphra_validate_date("not_a_date"))
  expect_error(iphra_validate_date(12345))
  expect_error(iphra_validate_date(NA)) # allows NA, not error
})

testthat::test_that("iphra_validate_factor validates factor type", {
  expect_invisible(iphra_validate_factor(factor("a")))
  expect_error(iphra_validate_factor("a"))
  expect_error(iphra_validate_factor(1))
  expect_error(iphra_validate_factor(NA))
})

  # Column Type Validation Unit Tests ----------------

testthat::test_that(".is_safely_coercible behaves correctly", {
  expect_true(.is_safely_coercible(c("1", "2", "3"), "numeric"))
  expect_true(.is_safely_coercible(as.logical(c(1, 0, 1)), "logical"))
  expect_false(.is_safely_coercible(c("a", "b", "c"), "numeric"))
  expect_true(.is_safely_coercible(c("TRUE", "FALSE"), "logical"))
  expect_true(.is_safely_coercible(as.Date("2024-01-01"), "Date"))
  expect_false(.is_safely_coercible("not_a_date", "Date"))
  expect_true(.is_safely_coercible(NULL, "numeric"))
  expect_true(.is_safely_coercible(NA, "numeric"))
})

testthat::test_that("iphra_validate_all_numeric validates numeric columns correctly", {
  expect_invisible(iphra_validate_all_numeric(c(1, 2, 3)))
  expect_invisible(iphra_validate_all_numeric(c("1", "2", NA))) # coercible
  expect_error(iphra_validate_all_numeric(c("a", "b", "c")))
  expect_error(iphra_validate_all_numeric(NULL))
})

testthat::test_that("iphra_validate_all_character validates character columns correctly", {
  expect_invisible(iphra_validate_all_character(c("a", "b", "c")))
  expect_invisible(iphra_validate_all_character(c(1, 2, 3)))
  expect_error(iphra_validate_all_character(NA_character_))
  expect_invisible(iphra_validate_all_character(c("apple", "banana"), allowed_values = c("apple", "banana", "cherry")))
  expect_error(iphra_validate_all_character(c("apple", "pear"), allowed_values = c("apple", "banana")))
})


testthat::test_that("iphra_validate_all_logical validates logical columns correctly", {
  expect_invisible(iphra_validate_all_logical(c(TRUE, FALSE, NA)))
  expect_error(iphra_validate_all_logical(c(1, 0, 2)))
  expect_invisible(iphra_validate_all_logical(c("TRUE", "FALSE")))
})


testthat::test_that("iphra_validate_all_date validates date columns correctly", {
  expect_invisible(iphra_validate_all_date(as.Date(c("2023-01-01", "2024-02-02"))))
  expect_invisible(iphra_validate_all_date(c("2023/01/01", "2024-02-02"))) # safely coercible
  expect_error(iphra_validate_all_date(c("not_a_date", "2024-01-01")))
  expect_error(iphra_validate_all_date(NA))
})

testthat::test_that("iphra_validate_all_factor validates factors correctly", {
  # Valid factor should pass
  expect_invisible(iphra_validate_all_factor(factor(c("A", "B", "C"))))

  # Non-factor inputs should fail
  expect_error(iphra_validate_all_factor(c("A", "B", "C")))
  expect_error(iphra_validate_all_factor(1:3))
  expect_error(iphra_validate_all_factor(NA))

  # Factor with correct levels and order should pass
  f_good <- factor(c("low", "med", "high"), levels = c("low", "med", "high"), ordered = TRUE)
  expect_invisible(
    iphra_validate_all_factor(
      f_good,
      allowed_levels = c("low", "med", "high"),
      expected_order = c("low", "med", "high")
    )
  )

  # Factor with correct levels but wrong order should fail
  f_bad_order <- factor(c("low", "med", "high"), levels = c("low", "high", "med"), ordered = TRUE)
  expect_error(
    iphra_validate_all_factor(
      f_bad_order,
      allowed_levels = c("low", "med", "high"),
      expected_order = c("low", "med", "high")
    )
  )

  # Factor missing allowed levels should pass as long as they are in the list of allowed, not all need be present
  f_missing_level <- factor(c("low", "med"), levels = c("low", "med"))
  expect_invisible(
    iphra_validate_all_factor(
      f_missing_level,
      allowed_levels = c("low", "med", "high")
    )
  )
})

  # Dataframe Validation Unit Tests ----------------

testthat::test_that("iphra_validate_columns correctly checks presence of columns", {
  df <- data.frame(a = 1:3, b = 2:4)
  expect_invisible(iphra_validate_columns(df, c("a", "b")))
  expect_error(iphra_validate_columns(df, c("a", "c")))
})

testthat::test_that("iphra_validate_dataframe correctly validates data frame input", {
  df <- data.frame(x = 1:3)
  expect_invisible(iphra_validate_dataframe(df))
  expect_error(iphra_validate_dataframe(list(x = 1:3)))
  expect_error(iphra_validate_dataframe(NULL))
})

testthat::test_that("iphra_validate_list correctly validates list inputs", {
  expect_invisible(iphra_validate_list(list(a = 1, b = 2)))
  expect_error(iphra_validate_list("not_a_list"))
  expect_error(iphra_validate_list(data.frame(a = 1)))
})

testthat::test_that("iphra_validate_vector_length checks correct vector lengths", {
  v <- c(1, 2, 3)
  expect_invisible(iphra_validate_vector_length(v, 3))
  expect_error(iphra_validate_vector_length(v, exact_length = 2))
  expect_error(iphra_validate_vector_length(NULL, 0))
})

testthat::test_that("iphra_validate_choice checks value membership", {
  expect_invisible(iphra_validate_choice("apple", c("apple", "banana", "orange")))
  expect_error(iphra_validate_choice("pear", c("apple", "banana", "orange")))
  expect_error(iphra_validate_choice(NA, c("apple", "banana")))
})

testthat::test_that("iphra_validate_column_types behaves correctly", {
  df <- data.frame(a = 1:3, b = letters[1:3])
  expect_invisible(iphra_validate_column_types(df, list(a = "integer", b = "character")))
  expect_error(iphra_validate_column_types(df, list(a = "character")))
  expect_error(iphra_validate_column_types(df, list(c = "numeric")))
})

testthat::test_that("Structural validators handle edge cases properly", {
  # Empty data frame
  df_empty <- data.frame()
  expect_error(iphra_validate_columns(df_empty, "x"))
  expect_invisible(iphra_validate_dataframe(df_empty)) # technically valid

  # NULL or NA inputs
  expect_error(iphra_validate_list(NULL))
  expect_error(iphra_validate_vector_length(NA, 1))
  expect_error(iphra_validate_choice(NULL, c("a", "b")))

  # Non-vector objects
  expect_invisible(iphra_validate_vector_length(list(1, 2), exact_length = 2))
})

testthat::test_that("iphra_validate_no_missing detects missing values", {
  df <- data.frame(a = c(1, 2, NA), b = c("x", "y", "z"))
  expect_error(iphra_validate_no_missing(df, "a"))
  expect_invisible(iphra_validate_no_missing(df, "b"))
})


testthat::test_that("iphra_validate_unique checks uniqueness", {
  df <- data.frame(id = c(1, 2, 2), name = c("a", "b", "b"))
  expect_error(iphra_validate_unique(df, "id"))
  df2 <- data.frame(id = 1:3)
  expect_invisible(iphra_validate_unique(df2, "id"))
})


testthat::test_that("iphra_validate_non_negative flags negative values", {
  df <- data.frame(a = c(1, 2, -3))
  expect_error(iphra_validate_non_negative(df, "a"))
  df2 <- data.frame(a = c(0, 1, 2))
  expect_invisible(iphra_validate_non_negative(df2, "a"))
})


testthat::test_that("iphra_validate_range enforces numeric range", {
  df <- data.frame(a = c(1, 5, 10))
  expect_invisible(iphra_validate_range(df, "a", 0, 10))
  expect_error(iphra_validate_range(df, "a", 2, 8))
})


testthat::test_that("iphra_validate_pattern matches regex patterns", {
  df_valid <- data.frame(code = c("ABC123", "XYZ456", "DEF789"))
  df_invalid <- data.frame(code = c("ABC123", "XYZ456", "BADCODE"))
  expect_invisible(iphra_validate_pattern(df_valid, "code", "^[A-Z]{3}[0-9]{3}$"))
  expect_error(iphra_validate_pattern(df_invalid, "code", "^[A-Z]{3}[0-9]{3}$"))
  expect_error(iphra_validate_pattern(df_invalid, "code", "^[0-9]+$"))
})


testthat::test_that("iphra_validate_date_order checks chronological order", {
  df <- data.frame(start = as.Date(c("2020-01-01", "2020-02-01")),
                   end = as.Date(c("2020-01-05", "2020-01-01")))
  expect_error(iphra_validate_date_order(df, "start", "end"))
  df2 <- data.frame(start = as.Date("2020-01-01"), end = as.Date("2020-02-01"))
  expect_invisible(iphra_validate_date_order(df2, "start", "end"))
})


testthat::test_that("iphra_validate_dependency enforces conditional completeness", {
  df <- data.frame(a = c(1, NA, 3), b = c(NA, 2, 3))
  expect_error(iphra_validate_dependency(df, "a", "b"))
  df2 <- data.frame(a = c(1, NA, 3), b = c(2, 2, 3))
  expect_invisible(iphra_validate_dependency(df2, "a", "b"))
})


testthat::test_that("iphra_validate_mutually_exclusive checks exclusivity", {
  df <- data.frame(x = c(1, 0, 1), y = c(0, 1, 1))
  expect_error(iphra_validate_mutually_exclusive(df, c("x", "y")))
  df2 <- data.frame(x = c(1, 0, 0), y = c(0, 1, 0))
  expect_invisible(iphra_validate_mutually_exclusive(df2, c("x", "y")))
})


testthat::test_that("iphra_validate_no_duplicates flags duplicate rows", {
  df <- data.frame(a = c(1, 1), b = c("x", "x"))
  expect_error(iphra_validate_no_duplicates(df))
  df2 <- data.frame(a = c(1, 2), b = c("x", "y"))
  expect_invisible(iphra_validate_no_duplicates(df2))
})


testthat::test_that("iphra_validate_no_constant_columns detects uninformative cols", {
  df <- data.frame(a = c(1, 1, 1), b = c("x", "y", "z"))
  expect_error(iphra_validate_no_constant_columns(df))
  df2 <- data.frame(a = c(1, 2, 3), b = c("x", "y", "z"))
  expect_invisible(iphra_validate_no_constant_columns(df2))
})


testthat::test_that("iphra_validate_reference_values matches lookup values", {
  df <- data.frame(region = c("North", "South", "East"))
  ref <- c("North", "South", "West")
  expect_error(iphra_validate_reference_values(df, "region", ref))
  df2 <- data.frame(region = c("North", "South"))
  expect_invisible(iphra_validate_reference_values(df2, "region", ref))
})


testthat::test_that("iphra_validate_join_keys ensures referential integrity", {
  df <- data.frame(id = c(1, 2, 3))
  ref <- data.frame(id = c(1, 3, 4))
  expect_error(iphra_validate_join_keys(df, ref, "id"))
  df2 <- data.frame(id = c(1, 3))
  expect_invisible(iphra_validate_join_keys(df2, ref, "id"))
})


testthat::test_that("iphra_validate_schema enforces composite schema", {
  df <- data.frame(
    age = c(25, 30),
    gender = c("Male", "Female"),
    score = c(10, 15)
  )

  schema <- list(
    age = list(type = "numeric", range = c(0, 120)),
    gender = list(type = "character", allowed_values = c("Male", "Female", "Other")),
    score = list(type = "numeric", range = c(0, 20))
  )

  expect_invisible(iphra_validate_schema(df, schema))

  bad_schema <- list(age = list(type = "character"))
  expect_error(iphra_validate_schema(df, bad_schema))
})

# -------------------------------------------------------------------
# ---- Additional Edge Case Tests for Single Value Validators -------
# -------------------------------------------------------------------

testthat::test_that("iphra_validate_not_null handles various atomic NA types", {
  expect_error(iphra_validate_not_null(NA_integer_))
  expect_error(iphra_validate_not_null(NA_real_))
  expect_error(iphra_validate_not_null(NA_character_))
  expect_error(iphra_validate_not_null(NA_complex_))
})

testthat::test_that("iphra_validate_not_null passes with non-NULL objects", {
  expect_invisible(iphra_validate_not_null(0))
  expect_invisible(iphra_validate_not_null(""))
  expect_invisible(iphra_validate_not_null(FALSE))
  expect_invisible(iphra_validate_not_null(list()))
  expect_invisible(iphra_validate_not_null(data.frame()))
})

testthat::test_that("iphra_validate_not_null handles vectors with NA elements", {
  # Vector with multiple elements including NA - should pass since length > 1
  expect_invisible(iphra_validate_not_null(c(1, NA, 3)))
  expect_invisible(iphra_validate_not_null(c("a", NA, "c")))
})

testthat::test_that("iphra_validate_numeric handles edge cases", {
  # Vector of numerics
  expect_invisible(iphra_validate_numeric(c(1.5, 2.5, 3.5)))
  # Integer is also numeric
  expect_invisible(iphra_validate_numeric(1L))
  # Complex numbers are not numeric
  expect_error(iphra_validate_numeric(1+2i))
  # Empty numeric vector
  expect_invisible(iphra_validate_numeric(numeric(0)))
})

testthat::test_that("iphra_validate_character handles edge cases", {
  # Empty string is valid character
  expect_invisible(iphra_validate_character(""))
  # Vector of empty strings
  expect_invisible(iphra_validate_character(c("", "", "")))
  # Character vector
  expect_invisible(iphra_validate_character(c("a", "b", "c")))
  # Factor is NOT character
  expect_error(iphra_validate_character(factor("a")))
})

testthat::test_that("iphra_validate_logical handles edge cases", {
  # NA is logical (without specific NA type)
  expect_invisible(iphra_validate_logical(NA))
  # Vector of logicals
  expect_invisible(iphra_validate_logical(c(TRUE, FALSE, NA)))
  # Empty logical vector
  expect_invisible(iphra_validate_logical(logical(0)))
})

testthat::test_that("iphra_validate_date handles POSIXct and POSIXlt", {
  expect_invisible(iphra_validate_date(Sys.time()))  # POSIXct
  expect_invisible(iphra_validate_date(as.POSIXlt(Sys.time())))  # POSIXlt
})

testthat::test_that("iphra_validate_date handles various date string formats", {
  expect_invisible(iphra_validate_date("2023-01-15"))  # YYYY-MM-DD
  expect_invisible(iphra_validate_date("15/01/2023"))  # DD/MM/YYYY
  expect_invisible(iphra_validate_date("2023/01/15"))  # YYYY/MM/DD
  expect_invisible(iphra_validate_date("01-15-2023"))  # MM-DD-YYYY
  expect_invisible(iphra_validate_date("15-01-2023"))  # DD-MM-YYYY
})

testthat::test_that("iphra_validate_date handles datetime strings", {
  expect_invisible(iphra_validate_date("2023-01-15 10:30:00"))
  expect_invisible(iphra_validate_date("2023-01-15T10:30:00Z"))
})

testthat::test_that("iphra_validate_factor handles empty factor", {
  empty_factor <- factor(character(0))
  expect_invisible(iphra_validate_factor(empty_factor))
})

testthat::test_that("iphra_validate_factor handles factor with NA values", {
  f_with_na <- factor(c("a", NA, "b"))
  expect_invisible(iphra_validate_factor(f_with_na))
})

# -------------------------------------------------------------------
# ---- Additional Edge Case Tests for .is_safely_coercible ----------
# -------------------------------------------------------------------

testthat::test_that(".is_safely_coercible handles factor input", {
  f <- factor(c("a", "b", "c"))
  expect_true(.is_safely_coercible(f, "factor"))
  expect_true(.is_safely_coercible(f, "character"))
})

testthat::test_that(".is_safely_coercible handles mixed logical encodings", {
  expect_true(.is_safely_coercible(c("TRUE", "FALSE", "T", "F"), "logical"))
  expect_true(.is_safely_coercible(c("1", "0"), "logical"))
  expect_true(.is_safely_coercible(c("true", "false"), "logical"))  # case insensitive
})

testthat::test_that(".is_safely_coercible handles unsupported type", {
  expect_false(.is_safely_coercible("test", "unsupported_type"))
})

testthat::test_that(".is_safely_coercible handles date with various formats", {
  expect_true(.is_safely_coercible("2024-01-01", "Date"))
  expect_true(.is_safely_coercible("01/01/2024", "Date"))
  expect_true(.is_safely_coercible("2024-01-01 12:00:00", "Date"))
})

# -------------------------------------------------------------------
# ---- Additional Edge Case Tests for Column Validators --------------
# -------------------------------------------------------------------

testthat::test_that("iphra_validate_columns with NULL required_cols", {
  df <- data.frame(a = 1:3)
  expect_error(iphra_validate_columns(df, NULL))
})

testthat::test_that("iphra_validate_columns with empty required_cols", {
  df <- data.frame(a = 1:3)
  expect_invisible(iphra_validate_columns(df, character(0)))
})

testthat::test_that("iphra_validate_columns with non-data.frame input", {
  expect_error(iphra_validate_columns(list(a = 1), "a"))
  expect_error(iphra_validate_columns("not_df", "a"))
})

testthat::test_that("iphra_validate_dataframe handles tibbles", {
  # tibble is a data.frame subclass
  if (requireNamespace("tibble", quietly = TRUE)) {
    tbl <- tibble::tibble(x = 1:3)
    expect_invisible(iphra_validate_dataframe(tbl))
  }
})

testthat::test_that("iphra_validate_list with nested lists", {
  nested <- list(a = list(b = 1, c = 2), d = 3)
  expect_invisible(iphra_validate_list(nested))
})

testthat::test_that("iphra_validate_list with NULL elements", {
  lst <- list(a = NULL, b = 2)
  expect_invisible(iphra_validate_list(lst))
})

testthat::test_that("iphra_validate_vector_length with min_length edge cases", {
  expect_invisible(iphra_validate_vector_length(1, min_length = 1))
  expect_error(iphra_validate_vector_length(numeric(0), min_length = 1))
  expect_invisible(iphra_validate_vector_length(numeric(0), min_length = 0))
})

testthat::test_that("iphra_validate_vector_length handles character vectors", {
  expect_invisible(iphra_validate_vector_length(c("a", "b"), exact_length = 2))
  expect_error(iphra_validate_vector_length(c("a"), exact_length = 2))
})

testthat::test_that("iphra_validate_choice handles multiple choices", {
  expect_invisible(iphra_validate_choice(c("a", "b"), c("a", "b", "c")))
  expect_error(iphra_validate_choice(c("a", "d"), c("a", "b", "c")))
})

testthat::test_that("iphra_validate_choice handles empty choices vector", {
  expect_error(iphra_validate_choice("a", character(0)))
})

# -------------------------------------------------------------------
# ---- Additional Edge Case Tests for Data Frame Validators ----------
# -------------------------------------------------------------------

testthat::test_that("iphra_validate_column_types with factor column", {
  df <- data.frame(a = factor(c("x", "y")))
  expect_invisible(iphra_validate_column_types(df, list(a = "factor")))
})

testthat::test_that("iphra_validate_no_missing with multiple columns", {
  df <- data.frame(a = c(1, NA, 3), b = c(4, 5, NA))
  expect_error(iphra_validate_no_missing(df, c("a", "b")))
  
  df2 <- data.frame(a = 1:3, b = 4:6)
  expect_invisible(iphra_validate_no_missing(df2, c("a", "b")))
})

testthat::test_that("iphra_validate_no_missing with empty column list", {
  df <- data.frame(a = c(1, NA, 3))
  expect_invisible(iphra_validate_no_missing(df, character(0)))
})

testthat::test_that("iphra_validate_unique with multiple key columns", {
  df <- data.frame(id1 = c(1, 1, 2), id2 = c("a", "b", "a"))
  expect_invisible(iphra_validate_unique(df, c("id1", "id2")))
  
  df_dup <- data.frame(id1 = c(1, 1, 2), id2 = c("a", "a", "a"))
  expect_error(iphra_validate_unique(df_dup, c("id1", "id2")))
})

testthat::test_that("iphra_validate_non_negative with NA values", {
  df <- data.frame(a = c(1, NA, 3))
  expect_invisible(iphra_validate_non_negative(df, "a"))
})

testthat::test_that("iphra_validate_non_negative with zero values", {
  df <- data.frame(a = c(0, 0, 0))
  expect_invisible(iphra_validate_non_negative(df, "a"))
})

testthat::test_that("iphra_validate_range with NA values", {
  df <- data.frame(a = c(1, NA, 10))
  expect_invisible(iphra_validate_range(df, "a", 0, 10))
})

testthat::test_that("iphra_validate_range with exact boundary values", {
  df <- data.frame(a = c(0, 5, 10))
  expect_invisible(iphra_validate_range(df, "a", 0, 10))
})

testthat::test_that("iphra_validate_pattern with NA values in column", {
  df <- data.frame(code = c("ABC123", NA, "XYZ456"))
  expect_invisible(iphra_validate_pattern(df, "code", "^[A-Z]{3}[0-9]{3}$"))
})

testthat::test_that("iphra_validate_pattern with empty strings", {
  df <- data.frame(code = c("ABC123", "", "XYZ456"))
  expect_error(iphra_validate_pattern(df, "code", "^[A-Z]{3}[0-9]{3}$"))
})

testthat::test_that("iphra_validate_date_order with equal dates", {
  df <- data.frame(
    start = as.Date("2020-01-01"),
    end = as.Date("2020-01-01")
  )
  expect_invisible(iphra_validate_date_order(df, "start", "end"))
})

testthat::test_that("iphra_validate_date_order with NA values", {
  df <- data.frame(
    start = as.Date(c("2020-01-01", NA)),
    end = as.Date(c("2020-02-01", NA))
  )
  expect_invisible(iphra_validate_date_order(df, "start", "end"))
})

testthat::test_that("iphra_validate_dependency when both columns have NAs", {
  df <- data.frame(a = c(NA, NA, NA), b = c(NA, NA, NA))
  expect_invisible(iphra_validate_dependency(df, "a", "b"))
})

testthat::test_that("iphra_validate_mutually_exclusive with all zeros", {
  df <- data.frame(x = c(0, 0, 0), y = c(0, 0, 0))
  expect_invisible(iphra_validate_mutually_exclusive(df, c("x", "y")))
})

testthat::test_that("iphra_validate_mutually_exclusive with NA values", {
  df <- data.frame(x = c(1, NA, 0), y = c(0, NA, 1))
  expect_invisible(iphra_validate_mutually_exclusive(df, c("x", "y")))
})

testthat::test_that("iphra_validate_no_duplicates with single row", {
  df <- data.frame(a = 1, b = "x")
  expect_invisible(iphra_validate_no_duplicates(df))
})

testthat::test_that("iphra_validate_no_constant_columns with single row", {
  # Single row data frames have all constant columns by definition, so validation should fail
  df <- data.frame(a = 1, b = "x")
  expect_error(iphra_validate_no_constant_columns(df))
})

testthat::test_that("iphra_validate_no_constant_columns with all NA column", {
  # All-NA columns are treated as constant (0 unique non-NA values), so validation should fail
  df <- data.frame(a = c(NA, NA, NA), b = c(1, 2, 3))
  expect_error(iphra_validate_no_constant_columns(df))
})

testthat::test_that("iphra_validate_reference_values with NA in column", {
  df <- data.frame(region = c("North", NA, "South"))
  ref <- c("North", "South", NA)
  expect_invisible(iphra_validate_reference_values(df, "region", ref))
})

testthat::test_that("iphra_validate_join_keys with NA keys", {
  df <- data.frame(id = c(1, NA, 3))
  ref <- data.frame(id = c(1, 3, NA))
  expect_invisible(iphra_validate_join_keys(df, ref, "id"))
})

testthat::test_that("iphra_validate_schema with missing column", {
  df <- data.frame(age = c(25, 30))
  schema <- list(
    age = list(type = "numeric"),
    missing_col = list(type = "character")
  )
  expect_error(iphra_validate_schema(df, schema))
})

testthat::test_that("iphra_validate_schema with only type check", {
  df <- data.frame(name = c("Alice", "Bob"))
  schema <- list(name = list(type = "character"))
  expect_invisible(iphra_validate_schema(df, schema))
})

testthat::test_that("iphra_validate_schema with only allowed_values check", {
  df <- data.frame(status = c("active", "inactive"))
  schema <- list(status = list(allowed_values = c("active", "inactive", "pending")))
  expect_invisible(iphra_validate_schema(df, schema))
})

testthat::test_that("iphra_validate_schema with out of range values", {
  df <- data.frame(score = c(5, 150))  # 150 is out of range
  schema <- list(score = list(type = "numeric", range = c(0, 100)))
  expect_error(iphra_validate_schema(df, schema))
})

# -------------------------------------------------------------------
# ---- Tests for All Factor Validator Edge Cases ---------------------
# -------------------------------------------------------------------

testthat::test_that("iphra_validate_all_factor with invalid level", {
  f <- factor(c("a", "b", "c"), levels = c("a", "b", "c"))
  expect_error(
    iphra_validate_all_factor(f, allowed_levels = c("a", "b"))
  )
})

testthat::test_that("iphra_validate_all_factor with partial expected order", {
  f <- factor(c("a", "b", "c"), levels = c("a", "b", "c"))
  # Expected order does not match actual levels order
  expect_error(
    iphra_validate_all_factor(f, expected_order = c("c", "b", "a"))
  )
})

testthat::test_that("iphra_validate_all_factor with ordered factor", {
  f <- factor(c("low", "med", "high"), levels = c("low", "med", "high"), ordered = TRUE)
  expect_invisible(iphra_validate_all_factor(f))
  expect_invisible(iphra_validate_all_factor(f, expected_order = c("low", "med", "high")))
})

# -------------------------------------------------------------------
# ---- Tests with Origin and Hint Parameters -------------------------
# -------------------------------------------------------------------

testthat::test_that("Validators include origin in error message", {
  expect_error(
    iphra_validate_numeric("text", origin = "my_function"),
    regexp = "my_function"
  )
})

testthat::test_that("Validators include hint in error message", {
  expect_error(
    iphra_validate_character(123, hint = "Convert to string first"),
    regexp = "Convert to string first|Hint"
  )
})

testthat::test_that("iphra_validate_columns provides meaningful error for missing cols", {
  df <- data.frame(a = 1:3)
  expect_error(
    iphra_validate_columns(df, c("b", "c")),
    regexp = "b.*c|Missing"
  )
})

