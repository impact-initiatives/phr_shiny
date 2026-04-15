# tests/testthat/test_iphra_errors.R
# Comprehensive tests for IPHRA Shiny-aware error handling utilities
library(shiny)

# ---- Helper for local Shiny notification mocking ----
.fake_showNotification_factory <- function(note_env) {
  force(note_env)
  function(message, type = "message") {
    note_env$note <- list(
      msg = as.character(message),
      type = type
    )
    invisible(NULL)
  }
}

# -------------------------------------------------------------------
# ---- Base environment tests (non-Shiny) ----------------------------
# -------------------------------------------------------------------

testthat::test_that("iphra_error() throws structured error when not in Shiny", {
  testthat::expect_error(
    iphra_error("Invalid input", origin = "test_func"),
    regexp = "\\[IPHRA::Error\\].*test_func"
  )
})

testthat::test_that("iphra_error() supports custom type and hint", {
  testthat::expect_error(
    iphra_error("Bad input type", type = "ValidationError", hint = "Use numeric input"),
    regexp = "Hint"
  )
})

testthat::test_that("iphra_error() handles NULL or empty inputs gracefully", {
  testthat::expect_error(iphra_error(""), regexp = "IPHRA::Error")
  testthat::expect_error(iphra_error(NULL), regexp = "IPHRA::Error")
})

testthat::test_that("iphra_warning() emits structured warning", {
  testthat::expect_warning(
    iphra_warning("Boundary condition", origin = "check_bounds"),
    regexp = "\\[IPHRA::Warning\\]"
  )
})

testthat::test_that("iphra_message() prints correct message", {
  testthat::expect_message(
    iphra_message("Operation successful", origin = "data_loader"),
    regexp = "IPHRA::Message"
  )
})

testthat::test_that("iphra_assert() halts on FALSE and passes on TRUE", {
  testthat::expect_error(
    iphra_assert(FALSE, "Condition not met", origin = "assertion_test"),
    regexp = "AssertionError"
  )
  testthat::expect_invisible(iphra_assert(TRUE, "Should not trigger"))
})

testthat::test_that("iphra_assert() handles non-logical inputs safely", {
  testthat::expect_error(
    iphra_assert("not logical", "Bad input"),
    regexp = "AssertionError"
  )
})

testthat::test_that("iphra_try() behaves correctly for all modes", {
  res <- iphra_try(stop("Simulated failure"), on_error = "return")
  testthat::expect_false(res$success)
  testthat::expect_match(res$error, "Simulated failure")

  testthat::expect_warning(
    iphra_try(stop("Warn failure"), on_error = "warn"),
    regexp = "TryError"
  )

  testthat::expect_error(
    iphra_try(stop("Abort failure"), on_error = "abort"),
    regexp = "TryError"
  )
})

testthat::test_that("iphra functions handle missing or numeric args safely", {
  testthat::expect_error(iphra_error(123))
  testthat::expect_warning(iphra_warning(123))
  testthat::expect_message(iphra_message(123))
})

# -------------------------------------------------------------------
# ---- Mocked Shiny environment tests (local-scoped) ----------------
# -------------------------------------------------------------------

test_that("iphra_error() shows Shiny notification and stops safely", {
  note_env <- new.env(parent = emptyenv())
  fake_notify <- .fake_showNotification_factory(note_env)

  with_mocked_bindings(
    {
      expect_error(
        iphra_error("Fail in Shiny mode", origin = "mock_test"),
        regexp = "req\\(FALSE\\)",
        fixed = FALSE
      )
      expect_match(note_env$note$msg, "Fail in Shiny mode")
      expect_equal(note_env$note$type, "error")
    },
    isRunning = function() TRUE,
    showNotification = fake_notify,
    req = function(x) stop("req(FALSE) triggered"),
    .package = "shiny"
  )
})

test_that("iphra_warning() and iphra_message() trigger Shiny notifications", {
  note_env <- new.env(parent = emptyenv())
  fake_notify <- .fake_showNotification_factory(note_env)

  with_mocked_bindings(
    {
      iphra_warning("Shiny warning triggered", origin = "mock_warn")
      expect_match(note_env$note$msg, "Shiny warning triggered")
      expect_equal(note_env$note$type, "warning")

      iphra_message("Shiny message triggered", origin = "mock_msg")
      expect_match(note_env$note$msg, "Shiny message triggered")
      expect_equal(note_env$note$type, "message")
    },
    isRunning = function() TRUE,
    showNotification = fake_notify,
    .package = "shiny"
  )
})

test_that("iphra_try() handles errors in Shiny mode correctly", {
  note_env <- new.env(parent = emptyenv())
  fake_notify <- .fake_showNotification_factory(note_env)

  with_mocked_bindings(
    {
      # return mode
      res <- iphra_try(stop("Simulated shiny fail"), on_error = "return")
      expect_false(res$success)
      expect_match(res$error, "Simulated shiny fail")

      # warn mode
      iphra_try(stop("Warn shiny fail"), on_error = "warn")
      expect_equal(note_env$note$type, "warning")
      expect_match(note_env$note$msg, "TryError")

      # abort mode
      expect_error(
        iphra_try(stop("Abort shiny fail"), on_error = "abort"),
        regexp = "req\\(FALSE\\)"
      )
    },
    isRunning = function() TRUE,
    showNotification = fake_notify,
    req = function(x) stop("req(FALSE) triggered"),
    .package = "shiny"
  )
})

# -------------------------------------------------------------------
# ---- Nested iphra_try tests (step parameter) -----------------------
# -------------------------------------------------------------------

testthat::test_that("iphra_try() with step parameter includes step in error message", {
  res <- iphra_try(
    stop("Validation failed"),
    on_error = "return",
    origin = "Module: Test",
    step = "Validation"
  )
  testthat::expect_false(res$success)
  testthat::expect_match(res$error, "Module: Test")
  testthat::expect_match(res$error, "Validation")
  testthat::expect_equal(res$step, "Validation")
  testthat::expect_equal(res$origin, "Module: Test")
})

testthat::test_that("iphra_try() with only step parameter works correctly", {
  res <- iphra_try(
    stop("Step error"),
    on_error = "return",
    step = "Core Logic"
  )
  testthat::expect_false(res$success)
  testthat::expect_match(res$error, "Core Logic")
  testthat::expect_equal(res$step, "Core Logic")
})

testthat::test_that("iphra_try_step() returns failure with step context", {
  res <- iphra_try_step(
    stop("Inner error"),
    step = "Data Processing"
  )
  testthat::expect_false(res$success)
  testthat::expect_match(res$error, "Data Processing")
  testthat::expect_equal(res$step, "Data Processing")
})

testthat::test_that("iphra_try_step() returns expression result on success", {
  res <- iphra_try_step(
    { 42 },
    step = "Computation"
  )
  testthat::expect_equal(res, 42)
})

testthat::test_that("iphra_failed() correctly identifies failure results", {
  fail_result <- list(success = FALSE, error = "test error")
  success_result <- 42
  null_result <- NULL

  testthat::expect_true(iphra_failed(fail_result))
  testthat::expect_false(iphra_failed(success_result))
  testthat::expect_false(iphra_failed(null_result))
})

testthat::test_that("Nested iphra_try preserves inner step context", {
  # Simulate nested try pattern
  inner_result <- iphra_try_step(
    stop("Inner validation failed"),
    step = "Validation"
  )

  testthat::expect_false(inner_result$success)
  testthat::expect_match(inner_result$error, "Validation")
})

testthat::test_that("iphra_try warns with step context", {
  testthat::expect_warning(
    iphra_try(
      stop("Step warning test"),
      on_error = "warn",
      origin = "Test Module",
      step = "Setup"
    ),
    regexp = "Test Module.*Setup|Setup.*Test Module"
  )
})

# -------------------------------------------------------------------
# ---- Additional Edge Case Tests for Error Functions ---------------
# -------------------------------------------------------------------

testthat::test_that("iphra_error() handles special characters in message", {
  testthat::expect_error(
    iphra_error("Error with special chars: @#$%^&*()"),
    regexp = "IPHRA::Error"
  )
})

testthat::test_that("iphra_error() handles very long error messages", {
  long_message <- paste(rep("x", 1000), collapse = "")
  testthat::expect_error(
    iphra_error(long_message),
    regexp = "IPHRA::Error"
  )
})

testthat::test_that("iphra_error() handles unicode characters", {
  testthat::expect_error(
    iphra_error("Error with unicode: \u00e9\u00e8\u00ea"),
    regexp = "IPHRA::Error"
  )
})

testthat::test_that("iphra_warning() handles special characters in message", {
  testthat::expect_warning(
    iphra_warning("Warning with special: <>{}[]"),
    regexp = "IPHRA::Warning"
  )
})

testthat::test_that("iphra_message() handles very long messages", {
  long_message <- paste(rep("y", 500), collapse = "")
  testthat::expect_message(
    iphra_message(long_message),
    regexp = "IPHRA::Message"
  )
})

testthat::test_that("iphra_error() with all parameters set", {
  testthat::expect_error(
    iphra_error(
      "Complete error test",
      type = "TestError",
      origin = "test_origin",
      hint = "This is a hint"
    ),
    regexp = "TestError.*test_origin.*Complete error test.*Hint"
  )
})

testthat::test_that("iphra_warning() with all parameters set", {
  testthat::expect_warning(
    iphra_warning(
      "Complete warning test",
      type = "TestWarning",
      origin = "warn_origin",
      hint = "Warning hint"
    ),
    regexp = "TestWarning.*warn_origin"
  )
})

# -------------------------------------------------------------------
# ---- iphra_assert() Additional Tests -------------------------------
# -------------------------------------------------------------------

testthat::test_that("iphra_assert() handles NA condition", {
  testthat::expect_error(
    iphra_assert(NA, "NA condition should fail"),
    regexp = "AssertionError"
  )
})

testthat::test_that("iphra_assert() handles NULL condition", {
  testthat::expect_error(
    iphra_assert(NULL, "NULL condition should fail"),
    regexp = "AssertionError"
  )
})

testthat::test_that("iphra_assert() handles numeric 0 as FALSE-like", {
  testthat::expect_error(
    iphra_assert(0, "Numeric 0 should fail"),
    regexp = "AssertionError"
  )
})

testthat::test_that("iphra_assert() handles numeric 1 as TRUE-like (expect pass)", {
  # Note: isTRUE(1) returns FALSE, so numeric 1 should still fail
  testthat::expect_error(
    iphra_assert(1, "Numeric 1 also fails since isTRUE(1) is FALSE"),
    regexp = "AssertionError"
  )
})

testthat::test_that("iphra_assert() works with logical vector (length > 1)", {
  testthat::expect_error(
    iphra_assert(c(TRUE, FALSE), "Vector condition should fail"),
    regexp = "AssertionError"
  )
})

testthat::test_that("iphra_assert() with hint parameter", {
  testthat::expect_error(
    iphra_assert(FALSE, "Assertion with hint", hint = "Check your logic"),
    regexp = "Hint.*Check your logic"
  )
})

# -------------------------------------------------------------------
# ---- iphra_try() Additional Tests ----------------------------------
# -------------------------------------------------------------------

testthat::test_that("iphra_try() returns expression result on success", {
  result <- iphra_try({ 100 + 50 }, on_error = "return")
  testthat::expect_equal(result, 150)
})
  
testthat::test_that("iphra_try() with NULL expression", {
  result <- iphra_try({ NULL }, on_error = "return")
  testthat::expect_null(result)
})

testthat::test_that("iphra_try() with complex expression returning list", {
  result <- iphra_try({
    list(a = 1, b = "test", c = TRUE)
  }, on_error = "return")
  testthat::expect_equal(result$a, 1)
  testthat::expect_equal(result$b, "test")
  testthat::expect_true(result$c)
})

testthat::test_that("iphra_try() captures warning and continues", {
  # iphra_try should only catch errors, not warnings
  result <- iphra_try({
    warning("This is a warning")
    42
  }, on_error = "return")
  testthat::expect_equal(result, 42)
})

testthat::test_that("iphra_try() with hint in return mode preserves hint", {
  res <- iphra_try(
    stop("Error with hint"),
    on_error = "return",
    hint = "Fix this issue"
  )
  testthat::expect_equal(res$hint, "Fix this issue")
})

testthat::test_that("iphra_try() with origin only (no step)", {
  res <- iphra_try(
    stop("Origin only error"),
    on_error = "return",
    origin = "OriginFunction"
  )
  testthat::expect_match(res$error, "OriginFunction")
  testthat::expect_null(res$step)
})

testthat::test_that("iphra_try() handles nested errors with IPHRA markers", {
  res <- iphra_try({
    iphra_try(stop("Inner error"), on_error = "abort")
  }, on_error = "return")
  testthat::expect_false(res$success)
  testthat::expect_match(res$error, "Inner error")
})

# -------------------------------------------------------------------
# ---- iphra_try_step() Additional Tests -----------------------------
# -------------------------------------------------------------------

testthat::test_that("iphra_try_step() with hint parameter", {
  res <- iphra_try_step(
    stop("Step with hint"),
    step = "HintStep",
    hint = "Check step configuration"
  )
  testthat::expect_equal(res$hint, "Check step configuration")
})

testthat::test_that("iphra_try_step() handles complex successful result", {
  res <- iphra_try_step({
    data.frame(x = 1:3, y = c("a", "b", "c"))
  }, step = "DataStep")
  testthat::expect_true(is.data.frame(res))
  testthat::expect_equal(nrow(res), 3)
})

# -------------------------------------------------------------------
# ---- iphra_failed() Additional Tests -------------------------------
# -------------------------------------------------------------------

testthat::test_that("iphra_failed() handles various non-failure inputs", {
  testthat::expect_false(iphra_failed("string"))
  testthat::expect_false(iphra_failed(123))
  testthat::expect_false(iphra_failed(TRUE))
  testthat::expect_false(iphra_failed(FALSE))
  testthat::expect_false(iphra_failed(list()))
  testthat::expect_false(iphra_failed(list(success = TRUE)))
})

testthat::test_that("iphra_failed() handles edge case with success = NA", {
  result <- list(success = NA)
  # isTRUE(NA == FALSE) is FALSE, so iphra_failed should return FALSE
  testthat::expect_false(iphra_failed(result))
})

testthat::test_that("iphra_failed() handles list without success field", {
  result <- list(error = "some error")
  testthat::expect_false(iphra_failed(result))
})

testthat::test_that("iphra_failed() correctly identifies failure with extra fields", {
  result <- list(success = FALSE, error = "msg", extra = "data")
  testthat::expect_true(iphra_failed(result))
})

# -------------------------------------------------------------------
# ---- .iphra_notify() Internal Function Tests -----------------------
# -------------------------------------------------------------------

testthat::test_that(".iphra_notify() dispatches message type correctly", {
  testthat::expect_message(
    .iphra_notify("Test message", type = "message"),
    regexp = "Test message"
  )
})

testthat::test_that(".iphra_notify() dispatches warning type correctly", {
  testthat::expect_warning(
    .iphra_notify("Test warning", type = "warning"),
    regexp = "Test warning"
  )
})

testthat::test_that(".iphra_notify() dispatches error type with message format", {
  # In non-Shiny mode, error type goes through base::message with [IPHRA::Error] prefix
  testthat::expect_message(
    .iphra_notify("Test error notify", type = "error"),
    regexp = "IPHRA::Error"
  )
})

testthat::test_that(".iphra_notify() handles invalid type with match.arg", {
  testthat::expect_error(
    .iphra_notify("Bad type", type = "invalid"),
    regexp = "arg"
  )
})
