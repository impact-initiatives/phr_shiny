#' Schema Manager UI Function
#'
#' @description A Shiny module for managing schemas (Data, Quality, Analysis,
#'   Integrated Analysis) with an interactive rhandsontable interface.
#'
#' @param id Internal parameter for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_schema_manager_ui <- function(id) {
  ns <- NS(id)
  tagList()
}

#' Schema Manager Modal UI
#'
#' @description Creates the modal dialog UI for the schema manager
#'
#' @param ns Namespace function
#' @param schema_type Character: Type of schema (data, quality, analysis, integrated_analysis)
#' @param sector Character: Sector name (NULL for integrated_analysis)
#'
#' @noRd
schema_manager_modal_ui <- function(ns, schema_type, sector = NULL) {

  title <- if (schema_type == "integrated_analysis") {
    iphra_txt("Manage Integrated Analysis Schema")
  } else {
    paste(iphra_txt("Manage"), tools::toTitleCase(schema_type), iphra_txt("Schema"), "-", sector)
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

          h4(iphra_txt("Schema Actions"), style = "margin-top: 0;"),

          hr(),

          # Schema Selection
          selectInput(
            ns("schema_select"),
            label = iphra_txt("Select Schema"),
            choices = c("default"),
            selected = "default"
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
            ns("save_schema"),
            label = iphra_txt("Save Current Schema"),
            icon = icon("save"),
            class = "btn-success btn-block",
            style = "margin-bottom: 8px;"
          ),

          actionButton(
            ns("validate_schema"),
            label = iphra_txt("Validate Schema"),
            icon = icon("check-circle"),
            class = "btn-info btn-block",
            style = "margin-bottom: 8px;"
          ),

          hr(),

          # Save As New Schema
          conditionalPanel(
            condition = paste0("input['", ns("edit_mode"), "'] == true"),
            textInput(
              ns("new_schema_name"),
              label = iphra_txt("Save As New Schema Name"),
              placeholder = iphra_txt("Enter schema name...")
            ),
            actionButton(
              ns("save_as_new"),
              label = iphra_txt("Save As New"),
              icon = icon("plus"),
              class = "btn-primary btn-block",
              style = "margin-bottom: 8px;"
            )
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

          # Schema Info
          fluidRow(
            column(
              width = 12,
              uiOutput(ns("schema_info"))
            )
          ),

          hr(),

          # The rhandsontable
          div(
            style = "overflow-x: auto;",
            rhandsontable::rHandsontableOutput(ns("schema_table"), height = "500px")
          )
        )
      )
    )
  )
}

#' Schema Manager Server Functions
#'
#' @description Server logic for the schema manager module
#'
#' @param id Internal parameter for {shiny}.
#' @param schema_trigger Reactive value that triggers schema manager opening
#'   Should contain list(type = schema_type, sector = sector)
#'
#' @noRd
mod_schema_manager_server <- function(id, schema_trigger) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Initialize schema storage
    iphra_init_schemas(session)

    # Reactive values
    current_schema <- reactiveVal(NULL)
    current_type <- reactiveVal(NULL)
    current_sector <- reactiveVal(NULL)
    validation_result <- reactiveVal(list(valid = TRUE, messages = character()))
    schema_modified <- reactiveVal(FALSE)

    # Observe schema trigger to open modal
    observeEvent(schema_trigger(), {
      iphra_try({
        trigger <- schema_trigger()
        req(trigger$type)

        current_type(trigger$type)
        current_sector(trigger$sector)

        # Load the schema
        schema_data <- iphra_get_schema(trigger$type, trigger$sector, session)
        current_schema(schema_data)
        schema_modified(FALSE)

        # Update schema selection dropdown
        available_schemas <- iphra_list_schemas(trigger$type, trigger$sector, session)
        updateSelectInput(session, "schema_select", choices = available_schemas, selected = "default")

        # Show modal
        showModal(schema_manager_modal_ui(ns, trigger$type, trigger$sector))

        iphra_message(
          paste("Schema manager opened for:", trigger$type,
                if (!is.null(trigger$sector)) paste("-", trigger$sector) else ""),
          origin = "Schema Manager"
        )
      },
      on_error = "warn",
      origin = "Schema Manager: Open Modal"
      )
    })

    # Schema info display
    output$schema_info <- renderUI({
      schema <- current_schema()
      req(schema)

      tagList(
        tags$p(
          tags$strong(iphra_txt("Schema Type:")), " ",
          tools::toTitleCase(current_type()),
          if (!is.null(current_sector())) paste(" -", current_sector()) else ""
        ),
        tags$p(
          tags$strong(iphra_txt("Rows:")), " ", nrow(schema),
          " | ",
          tags$strong(iphra_txt("Columns:")), " ", ncol(schema)
        ),
        if (schema_modified()) {
          tags$span(
            class = "label label-warning",
            style = "font-size: 12px;",
            iphra_txt("Unsaved Changes")
          )
        }
      )
    })

    # Render the rhandsontable
    output$schema_table <- rhandsontable::renderRHandsontable({
      schema <- current_schema()
      req(schema)

      edit_enabled <- isTRUE(input$edit_mode)

      rhandsontable::rhandsontable(
        schema,
        readOnly = !edit_enabled,
        rowHeaders = TRUE,
        stretchH = "all",
        overflow = "visible",
        height = 450
      ) %>%
        rhandsontable::hot_cols(columnSorting = TRUE) %>%
        rhandsontable::hot_context_menu(
          allowRowEdit = edit_enabled,
          allowColEdit = FALSE
        )
    })

    # Observe table changes
    observeEvent(input$schema_table, {
      if (!is.null(input$schema_table)) {
        new_data <- rhandsontable::hot_to_r(input$schema_table)
        if (!identical(new_data, current_schema())) {
          current_schema(new_data)
          schema_modified(TRUE)
        }
      }
    })

    # Schema selection change
    observeEvent(input$schema_select, {
      iphra_try({
        req(input$schema_select)
        req(current_type())

        iphra_set_active_schema(current_type(), current_sector(), input$schema_select, session)

        # Load the selected schema
        schema_data <- iphra_get_schema(current_type(), current_sector(), session)
        current_schema(schema_data)
        schema_modified(FALSE)

        # Reset validation
        validation_result(list(valid = TRUE, messages = character()))

        iphra_message(
          paste("Schema selected:", input$schema_select),
          origin = "Schema Manager"
        )
      },
      on_error = "warn",
      origin = "Schema Manager: Select Schema"
      )
    }, ignoreInit = TRUE)

    # Reset to default
    observeEvent(input$reset_default, {
      iphra_try({
        schema_data <- iphra_reset_schema_to_default(current_type(), current_sector(), session)
        current_schema(schema_data)
        schema_modified(FALSE)

        updateSelectInput(session, "schema_select", selected = "default")

        showNotification(
          iphra_txt("Schema reset to default"),
          type = "message"
        )

        iphra_message(
          "Schema reset to default",
          origin = "Schema Manager"
        )
      },
      on_error = "warn",
      origin = "Schema Manager: Reset Default"
      )
    })

    # Validate schema
    observeEvent(input$validate_schema, {
      iphra_try({
        schema <- current_schema()
        req(schema)

        result <- iphra_validate_schema_structure(schema, current_type())
        validation_result(result)

        if (result$valid) {
          showNotification(
            iphra_txt("Schema validation passed"),
            type = "message"
          )
        } else {
          showNotification(
            iphra_txt("Schema validation failed - see details"),
            type = "error"
          )
        }

        iphra_message(
          paste("Schema validation:", if (result$valid) "PASSED" else "FAILED"),
          origin = "Schema Manager"
        )
      },
      on_error = "warn",
      origin = "Schema Manager: Validate"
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

    # Save current schema (overwrite active)
    observeEvent(input$save_schema, {
      iphra_try({
        schema <- current_schema()
        req(schema)

        current_name <- input$schema_select
        if (current_name == "default") {
          showNotification(
            iphra_txt("Cannot overwrite default schema. Use 'Save As New' instead."),
            type = "warning"
          )
          return()
        }

        # Validate before saving
        result <- iphra_validate_schema_structure(schema, current_type())
        if (!result$valid) {
          showNotification(
            iphra_txt("Please fix validation errors before saving"),
            type = "error"
          )
          return()
        }

        iphra_save_custom_schema(
          current_type(),
          current_sector(),
          current_name,
          schema,
          session
        )

        schema_modified(FALSE)

        showNotification(
          paste(iphra_txt("Schema saved:"), current_name),
          type = "message"
        )

        iphra_message(
          paste("Schema saved:", current_name),
          origin = "Schema Manager"
        )
      },
      on_error = "warn",
      origin = "Schema Manager: Save"
      )
    })

    # Save as new schema
    observeEvent(input$save_as_new, {
      iphra_try({
        schema <- current_schema()
        new_name <- input$new_schema_name
        req(schema)
        req(new_name)
        req(nchar(trimws(new_name)) > 0)

        new_name <- trimws(new_name)

        # Check name is not "default"
        if (tolower(new_name) == "default") {
          showNotification(
            iphra_txt("Cannot use 'default' as a schema name"),
            type = "error"
          )
          return()
        }

        # Validate before saving
        result <- iphra_validate_schema_structure(schema, current_type())
        if (!result$valid) {
          showNotification(
            iphra_txt("Please fix validation errors before saving"),
            type = "error"
          )
          return()
        }

        iphra_save_custom_schema(
          current_type(),
          current_sector(),
          new_name,
          schema,
          session
        )

        # Set as active and update dropdown
        iphra_set_active_schema(current_type(), current_sector(), new_name, session)

        available_schemas <- iphra_list_schemas(current_type(), current_sector(), session)
        updateSelectInput(session, "schema_select", choices = available_schemas, selected = new_name)

        # Clear the name input
        updateTextInput(session, "new_schema_name", value = "")

        schema_modified(FALSE)

        showNotification(
          paste(iphra_txt("New schema created:"), new_name),
          type = "message"
        )

        iphra_message(
          paste("New schema created:", new_name),
          origin = "Schema Manager"
        )
      },
      on_error = "warn",
      origin = "Schema Manager: Save As New"
      )
    })

    # Close modal
    observeEvent(input$close_modal, {
      if (schema_modified()) {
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
      # Re-show the schema manager modal
      showModal(schema_manager_modal_ui(ns, current_type(), current_sector()))
    })

  })
}
