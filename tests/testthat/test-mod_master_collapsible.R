# Tests for collapsible status tables in master modules

# Helper function to test collapsible elements in master module UIs
test_collapsible_ui <- function(ui_function, module_name) {
  test_that(paste0(module_name, " includes toggle button"), {
    ui <- ui_function(id = "test")
    golem::expect_shinytaglist(ui)
    
    # Convert to HTML and check for toggle button
    html_str <- as.character(ui)
    expect_true(grepl("toggle_status", html_str))
    expect_true(grepl("status_table_container", html_str))
  })
  
  test_that(paste0(module_name, " has properly namespaced elements"), {
    ui <- ui_function(id = "test")
    html_str <- as.character(ui)
    
    # Check that elements are namespaced
    expect_true(grepl("test-toggle_status", html_str))
    expect_true(grepl("test-status_table_container", html_str))
  })
}

# Test each master module
test_collapsible_ui(mod_analysis_master_ui, "mod_analysis_master_ui")
test_collapsible_ui(mod_tools_master_ui, "mod_tools_master_ui")
test_collapsible_ui(mod_cleaning_log_master_ui, "mod_cleaning_log_master_ui")
test_collapsible_ui(mod_data_master_ui, "mod_data_master_ui")

# Regression check: after genericizing checkbox_status (no longer a
# hardcoded key list), mod_data_master_server's status table must still
# correctly reflect whatever flags are actually registered/set.
test_that("mod_data_master_server's status table reflects registered checkbox flags", {
  shiny::testServer(mod_data_master_server, {
    iphra_init_session(session)
    shiny::isolate({
      iphra_register_progress("data", c("household_data_imported", "roster_data_imported"), session)
      iphra_set_checkbox_status("data", "household_data_imported", TRUE, session)
    })
    session$flushReact()

    html <- paste(as.character(output$status_table), collapse = " ")
    expect_true(grepl("Household Data", html))
    expect_true(grepl("Roster Data", html))
  })
})
