#' Customize Livelihoods UI Function
#'
#' @description A Shiny module for customizing the mapping of LCSI
#'   (Livelihood Coping Strategies Index) indicators to categories.
#'
#' @param id Internal parameter for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_customize_livelihoods_ui <- function(id) {
  ns <- NS(id)
  tagList()
}

#' Customize Livelihoods Modal UI
#'
#' @description Creates the modal dialog UI for customizing livelihoods mapping
#'
#' @param ns Namespace function
#'
#' @noRd
customize_livelihoods_modal_ui <- function(ns) {
  modalDialog(
    title = iphra_txt("Customize Livelihoods Mapping"),
    size = "m",
    easyClose = FALSE,
    footer = NULL,

    fluidRow(
      column(
        width = 12,
        wellPanel(
          style = "padding: 15px;",

          # Description
          tags$p(
            iphra_txt("Map LCSI coping strategies to categories for analysis. Select a category for each strategy from the dropdown.")
          ),

          hr(),

          # The rhandsontable
          div(
            style = "overflow-x: auto;",
            rhandsontable::rHandsontableOutput(ns("livelihoods_table"), height = "400px")
          ),

          hr(),

          # Action Buttons
          fluidRow(
            column(
              width = 4,
              actionButton(
                ns("reset_default"),
                label = iphra_txt("Reset Default"),
                icon = icon("refresh"),
                class = "btn-warning btn-block"
              )
            ),
            column(
              width = 4,
              actionButton(
                ns("save_settings"),
                label = iphra_txt("Save Settings"),
                icon = icon("save"),
                class = "btn-success btn-block"
              )
            ),
            column(
              width = 4,
              actionButton(
                ns("close_modal"),
                label = iphra_txt("Close"),
                icon = icon("times"),
                class = "btn-secondary btn-block"
              )
            )
          )
        )
      )
    )
  )
}

#' Customize Livelihoods Server Functions
#'
#' @description Server logic for the customize livelihoods module
#'
#' @param id Internal parameter for {shiny}.
#' @param trigger Reactive value that triggers the modal to open
#'
#' @noRd
mod_customize_livelihoods_server <- function(id, trigger) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Reactive value to hold current mapping
    current_mapping <- reactiveVal(NULL)
    mapping_modified <- reactiveVal(FALSE)

    # Observe trigger to open modal
    observeEvent(trigger(), {
      iphra_try({
        # Load the current mapping from session settings
        mapping_data <- iphra_get_livelihoods_mapping(session)
        current_mapping(mapping_data)
        mapping_modified(FALSE)

        # Show modal
        showModal(customize_livelihoods_modal_ui(ns))

        iphra_message(
          "Customize Livelihoods modal opened",
          origin = "Customize Livelihoods"
        )
      },
      on_error = "warn",
      origin = "Customize Livelihoods: Open Modal"
      )
    })

    # Render the rhandsontable
    output$livelihoods_table <- rhandsontable::renderRHandsontable({
      mapping <- current_mapping()
      req(mapping)

      category_choices <- iphra_livelihoods_category_choices()

      rhandsontable::rhandsontable(
        mapping,
        rowHeaders = FALSE,
        stretchH = "all",
        overflow = "visible",
        height = 350
      ) %>%
        rhandsontable::hot_col(
          col = "strategy",
          readOnly = TRUE,
          renderer = "html"
        ) %>%
        rhandsontable::hot_col(
          col = "category",
          type = "dropdown",
          source = category_choices,
          strict = TRUE
        ) %>%
        rhandsontable::hot_cols(
          colWidths = c(200, 150)
        )
    })

    # Observe table changes
    observeEvent(input$livelihoods_table, {
      if (!is.null(input$livelihoods_table)) {
        new_data <- rhandsontable::hot_to_r(input$livelihoods_table)
        if (!identical(new_data, current_mapping())) {
          current_mapping(new_data)
          mapping_modified(TRUE)
        }
      }
    })

    # Reset to default
    observeEvent(input$reset_default, {
      iphra_try({
        default_mapping <- iphra_default_livelihoods_mapping()
        current_mapping(default_mapping)
        mapping_modified(TRUE)

        showNotification(
          iphra_txt("Mapping reset to default values"),
          type = "message"
        )

        iphra_message(
          "Livelihoods mapping reset to default",
          origin = "Customize Livelihoods"
        )
      },
      on_error = "warn",
      origin = "Customize Livelihoods: Reset Default"
      )
    })

    # Save settings
    observeEvent(input$save_settings, {
      iphra_try({
        mapping <- current_mapping()
        req(mapping)

        # Save to session settings
        iphra_set_livelihoods_mapping(mapping, session)

        # Also save to IPHRASession for serialization
        iphra_session <- iphra_get_session(session)
        iphra_session$register_module("livelihoods_settings", list(
          mapping = iphra_default_livelihoods_mapping()
        ))
        iphra_session$set("livelihoods_settings", "mapping", mapping)

        mapping_modified(FALSE)

        showNotification(
          iphra_txt("Livelihoods mapping saved successfully"),
          type = "message"
        )

        iphra_message(
          "Livelihoods mapping saved",
          origin = "Customize Livelihoods"
        )
      },
      on_error = "warn",
      origin = "Customize Livelihoods: Save Settings"
      )
    })

    # Close modal
    observeEvent(input$close_modal, {
      if (mapping_modified()) {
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
      # Re-show the main modal
      showModal(customize_livelihoods_modal_ui(ns))
    })

  })
}
