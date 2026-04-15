# tests/testthat/test-mod_customize_livelihoods.R
# Tests for Livelihoods Customization functionality

# ────────────────────────────────────────────────────────────────────────────────
# Livelihoods Mapping Helper Functions Tests
# ────────────────────────────────────────────────────────────────────────────────

test_that("iphra_default_livelihoods_mapping returns valid structure", {
  mapping <- iphra_default_livelihoods_mapping()

  expect_s3_class(mapping, "data.frame")
  expect_equal(ncol(mapping), 2)
  expect_true("strategy" %in% names(mapping))
  expect_true("category" %in% names(mapping))
  expect_equal(nrow(mapping), 10)
})

test_that("iphra_default_livelihoods_mapping contains all LCSI strategies", {
  mapping <- iphra_default_livelihoods_mapping()

  expected_strategies <- c(
    "fsl_lcsi_stress1",
    "fsl_lcsi_stress2",
    "fsl_lcsi_stress3",
    "fsl_lcsi_stress4",
    "fsl_lcsi_crisis1",
    "fsl_lcsi_crisis2",
    "fsl_lcsi_crisis3",
    "fsl_lcsi_emergency1",
    "fsl_lcsi_emergency2",
    "fsl_lcsi_emergency3"
  )

  expect_equal(mapping$strategy, expected_strategies)
})

test_that("iphra_default_livelihoods_mapping has 'none' as default category", {
  mapping <- iphra_default_livelihoods_mapping()

  expect_true(all(mapping$category == "none"))
})

test_that("iphra_livelihoods_category_choices returns correct options", {
  choices <- iphra_livelihoods_category_choices()

  expect_true(is.character(choices))
  expect_true("livestock" %in% choices)
  expect_true("agriculture" %in% choices)
  expect_true("child-related" %in% choices)
  expect_true("asset-selling" %in% choices)
  expect_true("none" %in% choices)
  expect_equal(length(choices), 5)
})

# ────────────────────────────────────────────────────────────────────────────────
# Session Integration Tests (mock session)
# ────────────────────────────────────────────────────────────────────────────────

test_that("livelihoods mapping is serializable in IPHRASession", {
  session <- IPHRASession$new(project_name = "Test Project")

  # Register livelihoods settings module
  default_mapping <- iphra_default_livelihoods_mapping()
  session$register_module("livelihoods_settings", list(
    mapping = default_mapping
  ))

  # Modify the mapping
  modified_mapping <- default_mapping
  modified_mapping$category[1] <- "livestock"
  modified_mapping$category[5] <- "agriculture"
  session$set("livelihoods_settings", "mapping", modified_mapping)

  # Serialize
  serialized <- session$serialize()

  expect_true("livelihoods_settings" %in% names(serialized$state))
  expect_true("mapping" %in% names(serialized$state$livelihoods_settings))

  # Deserialize into new session
  restored <- IPHRASession$new()
  restored$deserialize(serialized)

  restored_mapping <- restored$get("livelihoods_settings", "mapping")
  expect_equal(restored_mapping$category[1], "livestock")
  expect_equal(restored_mapping$category[5], "agriculture")
})

test_that("livelihoods mapping preserves all columns after save/load", {
  session <- IPHRASession$new(project_name = "Test Project")

  mapping <- iphra_default_livelihoods_mapping()
  mapping$category <- c(
    "livestock", "agriculture", "child-related", "none", "asset-selling",
    "livestock", "none", "agriculture", "child-related", "asset-selling"
  )

  session$register_module("livelihoods_settings", list(mapping = mapping))

  # Save to temp file
  temp_file <- tempfile(fileext = ".rds")
  on.exit(unlink(temp_file))

  session$save_project(temp_file)

  # Load into new session
  loaded_session <- IPHRASession$new()
  loaded_session$load_project(temp_file)

  loaded_mapping <- loaded_session$get("livelihoods_settings", "mapping")

  expect_equal(nrow(loaded_mapping), 10)
  expect_equal(loaded_mapping$strategy, mapping$strategy)
  expect_equal(loaded_mapping$category, mapping$category)
})
