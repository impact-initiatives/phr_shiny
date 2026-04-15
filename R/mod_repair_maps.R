#' Repair Maps UI Function
#'
#' @description A Shiny module for repairing variable and value maps of datasets
#'   with an interactive rhandsontable interface.
#'
#' @param id Internal parameter for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_repair_maps_ui <- function(id) {
  ns <- NS(id)
  # Empty tagList - this is a modal-based module with no visible UI elements
  # The modal is shown dynamically via showModal() in the server function
  tagList()
}

#' Get dataset display names
#'
#' @description Helper function to get consistent dataset display names
#'
#' @noRd
get_dataset_names <- function() {
  c(
    "main_household" = "Main Household Data",
    "roster" = "Roster Data",
    "health_individual" = "Health Individual Data",
    "water_container" = "Water Container Data",
    "nutrition_individual" = "Nutrition Individual Data",
    "woman_individual" = "Woman Individual Data",
    "mortality_death" = "Mortality Death Data",
    "community_kii" = "Community KII Data",
    "fsl_ngo_kii" = "FSL NGO KII Data",
    "wash_ngo_kii" = "WASH NGO KII Data",
    "health_facility_kii" = "Health Facility KII Data",
    "nutrition_facility_kii" = "Nutrition Facility KII Data",
    "community_observation" = "Community Observation Data",
    "water_point_observation" = "Water Point Observation Data",
    "latrine_observation" = "Latrine Observation Data",
    "health_facility_observation" = "Health Facility Observation Data",
    "nutrition_facility_observation" = "Nutrition Facility Observation Data",
    "livelihoods_observation" = "Livelihoods Observation Data"
  )
}

#' Repair Maps Modal UI
#'
#' @description Creates the modal dialog UI for the repair maps interface
#'
#' @param ns Namespace function
#' @param dataset Character: Dataset identifier
#'
#' @noRd
repair_maps_modal_ui <- function(ns, dataset = NULL) {

  # Get dataset display names from helper
  dataset_names <- get_dataset_names()

  title <- if (!is.null(dataset) && dataset %in% names(dataset_names)) {
    paste(iphra_txt("Repair Variable and Value Maps"), "-", dataset_names[dataset])
  } else {
    iphra_txt("Repair Variable and Value Maps")
  }

  modalDialog(
    title = title,
    size = "l",
    easyClose = FALSE,
    footer = NULL,

    fluidRow(
      # Sidebar with controls
      column(
        width = 3,
        wellPanel(
          style = "background-color: #f8f9fa; padding: 15px;",

          h4(iphra_txt("Repair Actions"), style = "margin-top: 0;"),

          hr(),

          # Dataset Selection
          selectInput(
            ns("dataset_select"),
            label = iphra_txt("Select Dataset"),
            choices = setNames(names(dataset_names), dataset_names),
            selected = dataset
          ),

          hr(),

          # Map Type Selection
          radioButtons(
            ns("map_type"),
            label = iphra_txt("Map Type"),
            choices = c(
              "Variable Map" = "variable",
              "Value Map" = "value"
            ),
            selected = "variable"
          ),

          hr(),

          # Edit Mode Toggle
          checkboxInput(
            ns("edit_mode"),
            label = iphra_txt("Enable Editing"),
            value = FALSE
          ),

          hr(),

          # Action Buttons
          actionButton(
            ns("reset_default"),
            label = iphra_txt("Reset to Default"),
            icon = icon("refresh"),
            class = "btn-warning btn-block",
            style = "margin-bottom: 8px;"
          ),

          actionButton(
            ns("apply_repair"),
            label = iphra_txt("Apply Repair to Dataset"),
            icon = icon("wrench"),
            class = "btn-success btn-block",
            style = "margin-bottom: 8px;"
          ),

          actionButton(
            ns("save_maps"),
            label = iphra_txt("Save Maps"),
            icon = icon("save"),
            class = "btn-primary btn-block",
            style = "margin-bottom: 8px;"
          ),

          actionButton(
            ns("validate_maps"),
            label = iphra_txt("Validate Maps"),
            icon = icon("check-circle"),
            class = "btn-info btn-block",
            style = "margin-bottom: 8px;"
          ),

          hr(),

          # Close Button
          actionButton(
            ns("close_modal"),
            label = iphra_txt("Close Window"),
            icon = icon("times"),
            class = "btn-secondary btn-block"
          )
        ),

        # Validation Messages
        wellPanel(
          style = "background-color: #fff3cd; padding: 10px; margin-top: 10px;",
          h5(iphra_txt("Validation Status")),
          uiOutput(ns("validation_status"))
        )
      ),

      # Main content area with rhandsontable
      column(
        width = 9,
        wellPanel(
          style = "padding: 15px;",

          # Map Info
          fluidRow(
            column(
              width = 12,
              uiOutput(ns("map_info"))
            )
          ),

          hr(),

          # Instructions
          fluidRow(
            column(
              width = 12,
              tags$div(
                class = "alert alert-info",
                style = "margin-bottom: 15px;",
                tags$strong(iphra_txt("Instructions:")),
                tags$ul(
                  tags$li(iphra_txt("Select a dataset and map type to view and edit mappings")),
                  tags$li(iphra_txt("Variable maps define column name translations")),
                  tags$li(iphra_txt("Value maps define cell value translations")),
                  tags$li(iphra_txt("Enable editing to modify maps, then save your changes")),
                  tags$li(iphra_txt("Click 'Apply Repair' to update the actual dataset with current maps"))
                )
              )
            )
          ),

          # The rhandsontable
          div(
            style = "overflow-x: auto;",
            rhandsontable::rHandsontableOutput(ns("maps_table"), height = "400px")
          )
        )
      )
    )
  )
}

#' Repair Maps Server Functions
#'
#' @description Server logic for the repair maps module
#'
#' @param id Internal parameter for {shiny}.
#' @param repair_trigger Reactive value that triggers repair maps opening
#'   Should contain list(dataset = dataset_id)
#'
#' @noRd
mod_repair_maps_server <- function(id, repair_trigger) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Reactive values
    current_maps <- reactiveVal(NULL)
    current_dataset <- reactiveVal(NULL)
    current_map_type <- reactiveVal("variable")
    validation_result <- reactiveVal(list(valid = TRUE, messages = character()))
    maps_modified <- reactiveVal(FALSE)

    # Observe repair trigger to open modal
    observeEvent(repair_trigger(), {
      iphra_try({
        trigger <- repair_trigger()
        req(trigger$dataset)

        current_dataset(trigger$dataset)
        current_map_type("variable")

        # Load the maps
        maps_data <- load_dataset_maps(trigger$dataset, "variable")
        current_maps(maps_data)
        maps_modified(FALSE)

        # Show modal
        showModal(repair_maps_modal_ui(ns, trigger$dataset))

        iphra_message(
          paste("Repair maps opened for dataset:", trigger$dataset),
          origin = "Repair Maps"
        )
      },
      on_error = "warn",
      origin = "Repair Maps: Open Modal"
      )
    })

    # Map info display
    output$map_info <- renderUI({
      maps <- current_maps()
      req(maps)

      # Get dataset display names from helper
      dataset_names <- get_dataset_names()

      dataset_name <- dataset_names[current_dataset()]
      map_type_label <- if (current_map_type() == "variable") "Variable Map" else "Value Map"

      tagList(
        tags$p(
          tags$strong(iphra_txt("Dataset:")), " ", dataset_name,
          " | ",
          tags$strong(iphra_txt("Map Type:")), " ", map_type_label
        ),
        tags$p(
          tags$strong(iphra_txt("Rows:")), " ", nrow(maps),
          " | ",
          tags$strong(iphra_txt("Columns:")), " ", ncol(maps)
        ),
        if (maps_modified()) {
          tags$span(
            class = "label label-warning",
            style = "font-size: 12px;",
            iphra_txt("Unsaved Changes")
          )
        }
      )
    })

    # Render the rhandsontable
    output$maps_table <- rhandsontable::renderRHandsontable({
      maps <- current_maps()
      req(maps)

      edit_enabled <- isTRUE(input$edit_mode)

      rhandsontable::rhandsontable(
        maps,
        readOnly = !edit_enabled,
        rowHeaders = TRUE,
        stretchH = "all",
        overflow = "visible",
        height = 380
      ) %>%
        rhandsontable::hot_cols(columnSorting = TRUE) %>%
        rhandsontable::hot_context_menu(
          allowRowEdit = edit_enabled,
          allowColEdit = FALSE
        )
    })

    # Observe table changes
    observeEvent(input$maps_table, {
      if (!is.null(input$maps_table)) {
        new_data <- rhandsontable::hot_to_r(input$maps_table)
        if (!identical(new_data, current_maps())) {
          current_maps(new_data)
          maps_modified(TRUE)
        }
      }
    })

    # Dataset selection change
    observeEvent(input$dataset_select, {
      iphra_try({
        req(input$dataset_select)

        current_dataset(input$dataset_select)

        # Load the maps for the new dataset
        maps_data <- load_dataset_maps(input$dataset_select, input$map_type)
        current_maps(maps_data)
        maps_modified(FALSE)

        # Reset validation
        validation_result(list(valid = TRUE, messages = character()))

        iphra_message(
          paste("Dataset selected:", input$dataset_select),
          origin = "Repair Maps"
        )
      },
      on_error = "warn",
      origin = "Repair Maps: Select Dataset"
      )
    }, ignoreInit = TRUE)

    # Map type selection change
    observeEvent(input$map_type, {
      iphra_try({
        req(input$map_type)
        req(current_dataset())

        current_map_type(input$map_type)

        # Load the maps for the new type
        maps_data <- load_dataset_maps(current_dataset(), input$map_type)
        current_maps(maps_data)
        maps_modified(FALSE)

        # Reset validation
        validation_result(list(valid = TRUE, messages = character()))

        iphra_message(
          paste("Map type changed to:", input$map_type),
          origin = "Repair Maps"
        )
      },
      on_error = "warn",
      origin = "Repair Maps: Change Map Type"
      )
    }, ignoreInit = TRUE)

    # Reset to default
    observeEvent(input$reset_default, {
      iphra_try({
        req(current_dataset())
        req(current_map_type())

        maps_data <- load_default_dataset_maps(current_dataset(), current_map_type())
        current_maps(maps_data)
        maps_modified(FALSE)

        showNotification(
          iphra_txt("Maps reset to default"),
          type = "message"
        )

        iphra_message(
          "Maps reset to default",
          origin = "Repair Maps"
        )
      },
      on_error = "warn",
      origin = "Repair Maps: Reset Default"
      )
    })

    # Validate maps
    observeEvent(input$validate_maps, {
      iphra_try({
        maps <- current_maps()
        req(maps)

        result <- validate_repair_maps(maps, current_map_type())
        validation_result(result)

        if (result$valid) {
          showNotification(
            iphra_txt("Map validation passed"),
            type = "message"
          )
        } else {
          showNotification(
            iphra_txt("Map validation failed - see details"),
            type = "error"
          )
        }

        iphra_message(
          paste("Map validation:", if (result$valid) "PASSED" else "FAILED"),
          origin = "Repair Maps"
        )
      },
      on_error = "warn",
      origin = "Repair Maps: Validate"
      )
    })

    # Validation status display
    output$validation_status <- renderUI({
      result <- validation_result()

      if (length(result$messages) == 0) {
        tags$span(
          style = "color: green;",
          icon("check-circle"),
          " ",
          iphra_txt("No issues detected")
        )
      } else {
        tagList(
          lapply(result$messages, function(msg) {
            tags$p(
              style = "color: #856404; margin: 5px 0;",
              icon("exclamation-triangle"),
              " ",
              msg
            )
          })
        )
      }
    })

    # Save maps
    observeEvent(input$save_maps, {
      iphra_try({
        maps <- current_maps()
        req(maps)
        req(current_dataset())
        req(current_map_type())

        # Validate before saving
        result <- validate_repair_maps(maps, current_map_type())
        if (!result$valid) {
          showNotification(
            iphra_txt("Please fix validation errors before saving"),
            type = "error"
          )
          return()
        }

        save_dataset_maps(
          current_dataset(),
          current_map_type(),
          maps,
          session
        )

        maps_modified(FALSE)

        showNotification(
          paste(iphra_txt("Maps saved for"), current_dataset()),
          type = "message"
        )

        iphra_message(
          paste("Maps saved for dataset:", current_dataset()),
          origin = "Repair Maps"
        )
      },
      on_error = "warn",
      origin = "Repair Maps: Save"
      )
    })

    # Apply repair to dataset
    observeEvent(input$apply_repair, {
      iphra_try({
        maps <- current_maps()
        req(maps)
        req(current_dataset())
        req(current_map_type())

        # Validate before applying
        result <- validate_repair_maps(maps, current_map_type())
        if (!result$valid) {
          showNotification(
            iphra_txt("Please fix validation errors before applying repair"),
            type = "error"
          )
          return()
        }

        # Apply the repair maps to the actual dataset
        apply_repair_to_dataset(
          current_dataset(),
          current_map_type(),
          maps,
          session
        )

        showNotification(
          paste(iphra_txt("Repair applied to"), current_dataset()),
          type = "message"
        )

        iphra_message(
          paste("Repair applied to dataset:", current_dataset()),
          origin = "Repair Maps"
        )
      },
      on_error = "warn",
      origin = "Repair Maps: Apply Repair"
      )
    })

    # Close modal
    observeEvent(input$close_modal, {
      if (maps_modified()) {
        showModal(
          modalDialog(
            title = iphra_txt("Unsaved Changes"),
            iphra_txt("You have unsaved changes. Are you sure you want to close?"),
            footer = tagList(
              actionButton(ns("confirm_close"), iphra_txt("Close Without Saving"), class = "btn-danger"),
              actionButton(ns("cancel_close"), iphra_txt("Cancel"), class = "btn-secondary")
            )
          )
        )
      } else {
        removeModal()
      }
    })

    # Confirm close with unsaved changes
    observeEvent(input$confirm_close, {
      removeModal()
    })

    # Cancel close
    observeEvent(input$cancel_close, {
      removeModal()
      # Re-show the repair maps modal
      showModal(repair_maps_modal_ui(ns, current_dataset()))
    })

  })
}

# Helper functions for loading/saving maps

#' Load dataset maps
#' @noRd
#' @note TODO: Backend Integration - Replace with actual data storage retrieval
#' This should connect to the session storage or database where maps are persisted
load_dataset_maps <- function(dataset, map_type) {
  # Placeholder: Load maps from session storage or create default
  # This would normally retrieve saved maps for the dataset
  if (map_type == "variable") {
    # Variable map: original_name -> new_name
    data.frame(
      original_variable = c("var1", "var2", "var3"),
      mapped_variable = c("variable_1", "variable_2", "variable_3"),
      stringsAsFactors = FALSE
    )
  } else {
    # Value map: variable, original_value -> new_value
    data.frame(
      variable = c("status", "status", "type"),
      original_value = c("1", "2", "A"),
      mapped_value = c("Active", "Inactive", "Type A"),
      stringsAsFactors = FALSE
    )
  }
}

#' Load default dataset maps
#' @noRd
#' @note TODO: Backend Integration - Implement loading of predefined default maps
#' This should load default/standard maps for each dataset type
load_default_dataset_maps <- function(dataset, map_type) {
  # Placeholder: Load default maps
  load_dataset_maps(dataset, map_type)
}

#' Validate repair maps
#' @noRd
validate_repair_maps <- function(maps, map_type) {
  messages <- character()

  # Check for empty maps
  if (nrow(maps) == 0) {
    messages <- c(messages, "Map table is empty")
  }

  # Check for required columns
  if (map_type == "variable") {
    required_cols <- c("original_variable", "mapped_variable")
  } else {
    required_cols <- c("variable", "original_value", "mapped_value")
  }

  missing_cols <- setdiff(required_cols, colnames(maps))
  if (length(missing_cols) > 0) {
    messages <- c(messages, paste("Missing required columns:", paste(missing_cols, collapse = ", ")))
  }

  # Check for NA values in key columns
  if (map_type == "variable" && "original_variable" %in% colnames(maps)) {
    if (any(is.na(maps$original_variable))) {
      messages <- c(messages, "Original variable column contains NA values")
    }
  }

  list(
    valid = length(messages) == 0,
    messages = messages
  )
}

#' Save dataset maps
#' @noRd
#' @note TODO: Backend Integration - Implement persistence to session storage or database
#' Maps should be saved per dataset and map_type for future retrieval
save_dataset_maps <- function(dataset, map_type, maps, session) {
  # Placeholder: Save maps to session storage
  # This would normally save the maps for future use
  iphra_message(
    paste("Maps saved:", dataset, map_type),
    origin = "Repair Maps: Save"
  )
}

#' Apply repair to dataset
#' @noRd
#' @note TODO: Backend Integration - Connect to Data class repair_maps method
#' Expected signature: data_object$repair_maps(variable_map = df, value_map = df)
#' This should apply the repair maps to the actual dataset using the Data class method
#' mentioned in the original requirements (develop-data branch, class_data.R)
apply_repair_to_dataset <- function(dataset, map_type, maps, session) {
  # Placeholder: Apply the repair maps to the actual dataset
  # This would call the repair_maps method from the Data class
  iphra_message(
    paste("Repair applied:", dataset, map_type),
    origin = "Repair Maps: Apply"
  )
}
