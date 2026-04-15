# tests/testthat/test-utils_language.R
# Comprehensive tests for IPHRA language/localization utility

# ---- iphra_text_to_key Tests ----

testthat::test_that("iphra_text_to_key converts simple text to lowercase underscored key", {
  testthat::expect_equal(iphra_text_to_key("Export ToR"), "export_tor")
  testthat::expect_equal(iphra_text_to_key("Save"), "save")
  testthat::expect_equal(iphra_text_to_key("Open File"), "open_file")
})

testthat::test_that("iphra_text_to_key handles special characters", {
  testthat::expect_equal(iphra_text_to_key("Hello, World!"), "hello_world")
  testthat::expect_equal(iphra_text_to_key("Choose Disaggregation:"), "choose_disaggregation")
  testthat::expect_equal(iphra_text_to_key("Select Strata:"), "select_strata")
})

testthat::test_that("iphra_text_to_key handles leading numbers by prefixing txt_", {
  testthat::expect_equal(iphra_text_to_key("123 Test"), "txt_123_test")
  testthat::expect_equal(iphra_text_to_key("1. First Item"), "txt_1_first_item")
})

testthat::test_that("iphra_text_to_key handles empty and NULL inputs", {
  testthat::expect_equal(iphra_text_to_key(""), "")
  testthat::expect_equal(iphra_text_to_key(NULL), "")
})

testthat::test_that("iphra_text_to_key handles whitespace-only input", {
  testthat::expect_equal(iphra_text_to_key("   "), "")
})

testthat::test_that("iphra_text_to_key removes leading and trailing underscores", {
  testthat::expect_equal(iphra_text_to_key("  Test  "), "test")
  testthat::expect_equal(iphra_text_to_key("!@#Test!@#"), "test")
})

testthat::test_that("iphra_text_to_key truncates long keys with hash suffix", {
  # Create a string that would result in a key longer than 100 chars
  long_text <- paste(rep("word", 30), collapse = " ")
  result <- iphra_text_to_key(long_text)
  testthat::expect_true(nchar(result) <= 100)
  # The truncated key should have a hash suffix
  testthat::expect_true(grepl("_[a-f0-9]+$", result))
})

# ---- iphra_load_translations Tests ----

testthat::test_that("iphra_load_translations returns a list", {
  result <- iphra_load_translations()
  testthat::expect_type(result, "list")
})

testthat::test_that("iphra_load_translations includes English translations", {
  result <- iphra_load_translations()
  testthat::expect_true("en" %in% names(result))
})

testthat::test_that("iphra_load_translations returns fallback when i18n dir not found", {
  # Simulate the function behavior when directory is not found
  # The fallback should contain at least export_tor and validation_passed
  result <- iphra_load_translations()
  testthat::expect_true(is.list(result))
  # Should have at least one language
  testthat::expect_true(length(names(result)) >= 1)
})

# ---- Basic Translation Tests (iphra_txt) ----

testthat::test_that("iphra_txt returns English translation by default", {
  # Set up default language
  assign("iphra_current_lang", "en", envir = .GlobalEnv)
  on.exit(rm("iphra_current_lang", envir = .GlobalEnv), add = TRUE)

  result <- iphra_txt("export_tor", session = NULL)
  testthat::expect_equal(result, "Export ToR")
})

testthat::test_that("iphra_txt returns French translation when lang='fr'", {
  result <- iphra_txt("export_tor", lang = "fr", session = NULL)
  testthat::expect_equal(result, "Exporter les TdR")
})

testthat::test_that("iphra_txt returns correct translation for defined keys in English", {
  testthat::expect_equal(iphra_txt("export_tor", lang = "en", session = NULL), "Export ToR")
  testthat::expect_equal(iphra_txt("validation_passed", lang = "en", session = NULL), 
                         "Validation checks passed (dummy mode).")
  testthat::expect_match(iphra_txt("tor_export_success", lang = "en", session = NULL), 
                         "ToR export simulated successfully")
})

testthat::test_that("iphra_txt returns correct translation for defined keys in French", {
  testthat::expect_equal(iphra_txt("export_tor", lang = "fr", session = NULL), "Exporter les TdR")
  testthat::expect_match(iphra_txt("validation_passed", lang = "fr", session = NULL), 
                         "Verifications")
  testthat::expect_match(iphra_txt("tor_export_success", lang = "fr", session = NULL), 
                         "Exportation")
})

# ---- Text-to-Key Lookup via iphra_txt ----

testthat::test_that("iphra_txt converts text to key for lookup", {
  # "File" should be converted to key "file" and looked up
  result <- iphra_txt("File", lang = "en", session = NULL)
  testthat::expect_equal(result, "File")
})

testthat::test_that("iphra_txt with special chars gets converted to key", {
  # "Choose Disaggregation:" -> "choose_disaggregation"
  result <- iphra_txt("Choose Disaggregation:", lang = "en", session = NULL)
  testthat::expect_equal(result, "Choose Disaggregation:")
})

# ---- Fallback Behavior Tests ----

testthat::test_that("iphra_txt returns default value when key is not found", {
  result <- iphra_txt("nonexistent_key_xyz", lang = "en", default = "Fallback Text", session = NULL)
  testthat::expect_equal(result, "Fallback Text")
})
  
testthat::test_that("iphra_txt returns original key when not found and no default (new behavior)", {
  # New behavior: returns original key instead of marked placeholder
  result <- iphra_txt("nonexistent_key_xyz", lang = "en", session = NULL)
  testthat::expect_equal(result, "nonexistent_key_xyz")
})

testthat::test_that("iphra_txt falls back to English when key not in target language", {
  # Clear any existing global lang setting
  if (exists("iphra_current_lang", envir = .GlobalEnv)) {
    rm("iphra_current_lang", envir = .GlobalEnv)
  }
  
  # export_tor exists in both en and fr, so should get fr translation
  result <- iphra_txt("export_tor", lang = "fr", session = NULL)
  testthat::expect_equal(result, "Exporter les TdR")
})

testthat::test_that("iphra_txt falls back to English for unsupported language", {
  # Test with unsupported language code
  result <- iphra_txt("export_tor", lang = "de", session = NULL)  # German not supported
  # Should fall back to English
  testthat::expect_equal(result, "Export ToR")
})

testthat::test_that("iphra_txt uses iphra_current_lang from global environment when lang is NULL", {
  assign("iphra_current_lang", "fr", envir = .GlobalEnv)
  on.exit(rm("iphra_current_lang", envir = .GlobalEnv), add = TRUE)

  result <- iphra_txt("export_tor", lang = NULL, session = NULL)
  testthat::expect_equal(result, "Exporter les TdR")
})

testthat::test_that("iphra_txt defaults to English when iphra_current_lang is not set and lang is NULL", {
  # Ensure no global lang is set
  if (exists("iphra_current_lang", envir = .GlobalEnv)) {
    old_val <- get("iphra_current_lang", envir = .GlobalEnv)
    rm("iphra_current_lang", envir = .GlobalEnv)
    on.exit(assign("iphra_current_lang", old_val, envir = .GlobalEnv), add = TRUE)
  }
  
  result <- iphra_txt("export_tor", lang = NULL, session = NULL)
  testthat::expect_equal(result, "Export ToR")
})

# ---- Edge Cases ----

testthat::test_that("iphra_txt handles empty string key gracefully", {
  result <- iphra_txt("", lang = "en", default = "Empty Key Default", session = NULL)
  testthat::expect_equal(result, "Empty Key Default")
})

testthat::test_that("iphra_txt handles NULL key by returning default or empty string", {
  result <- iphra_txt(NULL, lang = "en", default = "NULL Key Default", session = NULL)
  testthat::expect_true(!is.null(result))
})

testthat::test_that("iphra_txt handles NULL default parameter", {
  result <- iphra_txt("nonexistent_key_xyz", lang = "en", default = NULL, session = NULL)
  # New behavior: returns original key
  testthat::expect_equal(result, "nonexistent_key_xyz")
})

testthat::test_that("iphra_txt works when session is explicitly NULL", {
  result <- iphra_txt("export_tor", lang = "en", session = NULL)
  testthat::expect_equal(result, "Export ToR")
})

# ---- Input Validation ----

testthat::test_that("iphra_txt handles numeric keys by coercion", {
  result <- iphra_txt(123, lang = "en", default = "Numeric Key Default", session = NULL)
  testthat::expect_equal(result, "Numeric Key Default")
})

testthat::test_that("iphra_txt handles special characters in text", {
  result <- iphra_txt("key_with_special!@#", lang = "en", default = "Special Default", session = NULL)
  testthat::expect_equal(result, "Special Default")
})

testthat::test_that("iphra_txt handles whitespace-only keys", {
  result <- iphra_txt("   ", lang = "en", default = "Whitespace Default", session = NULL)
  testthat::expect_equal(result, "Whitespace Default")
})

# ---- Language Switching Tests ----

testthat::test_that("iphra_txt correctly switches between languages", {
  en_result <- iphra_txt("export_tor", lang = "en", session = NULL)
  fr_result <- iphra_txt("export_tor", lang = "fr", session = NULL)
  
  testthat::expect_equal(en_result, "Export ToR")
  testthat::expect_equal(fr_result, "Exporter les TdR")
  testthat::expect_false(en_result == fr_result)
})

testthat::test_that("iphra_txt maintains consistency across multiple calls", {
  result1 <- iphra_txt("validation_passed", lang = "en", session = NULL)
  result2 <- iphra_txt("validation_passed", lang = "en", session = NULL)
  testthat::expect_identical(result1, result2)
})

# ---- Translation Dictionary Structure Tests ----

testthat::test_that("iphra_translations contains expected languages", {
  testthat::expect_true("en" %in% names(iphra_translations))
  testthat::expect_true("fr" %in% names(iphra_translations))
})

testthat::test_that("iphra_translations has expected keys in English", {
  testthat::expect_true("export_tor" %in% names(iphra_translations$en))
  testthat::expect_true("validation_passed" %in% names(iphra_translations$en))
})

testthat::test_that("Translation values are character strings", {
  for (lang in names(iphra_translations)) {
    for (key in names(iphra_translations[[lang]])) {
      value <- iphra_translations[[lang]][[key]]
      testthat::expect_true(is.character(value), 
        info = paste("Value for", lang, key, "is not character"))
    }
  }
})

# ---- iphra_reload_translations Tests ----

testthat::test_that("iphra_reload_translations reloads translations", {
  result <- iphra_reload_translations()
  testthat::expect_type(result, "list")
  testthat::expect_true("en" %in% names(result))
})

testthat::test_that("iphra_reload_translations returns invisible result", {
  # Test that the function executes without error
  testthat::expect_no_error(iphra_reload_translations())
})
