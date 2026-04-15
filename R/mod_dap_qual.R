#' dap_qual UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_dap_qual_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(),

    fluidRow(
      column(
        width = 12,

        # --- Top toolbar: left and right groups ---
        div(
          style = "display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 10px;",

          # --- Left group: main actions + checkbox ---
          div(
            style = "display: flex; align-items: center; gap: 8px;",
            actionButton(ns("generate_dap"), iphra_txt("Generate DAP"), class = "btn-primary"),
            actionButton(ns("validate_dap"), iphra_txt("Validate DAP"), class = "btn-success"),
            actionButton(ns("export_dap"), iphra_txt("Export DAP"), class = "btn-warning"),
            checkboxInput(ns("dap_complete"), iphra_txt("Qualitative DAP Complete"), value = FALSE)
          ),

          # --- Right group: add/remove rows ---
          div(
            style = "display: flex; align-items: center; gap: 8px;",
            actionButton(ns("add_rows"), iphra_txt("Add 5 Rows"), class = "btn-info"),
            actionButton(ns("remove_row"), iphra_txt("Remove Bottom Row"), class = "btn-danger")
          )
        ),

        br(),

        h4(iphra_txt("Qualitative Data Analysis Plan Table"), style = "margin-top: 15px;"),

        # Explicitly full width with scroll enabled if overflowing
        div(
          style = "overflow-x:auto; width:100%;",
          rhandsontable::rHandsontableOutput(ns("dap_qual_table"), height = 500, width = "100%")
        )
      )
    )
  )
}

#' dap_qual Server Functions
#'
#' @noRd
mod_dap_qual_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    origin <- "mod_dap_qual_server"

    # --- Reactive data store ---
    dap_data <- shiny::reactiveVal(NULL)

    # --- Valid lists ---
    valid_tools <- c("Tool A", "Tool B", "Tool C")
    valid_dimensions <- c("Access", "Quality", "Availability", "Acceptability", "Accountability")

    # --- Tool → Question mapping (linked validation) ---
    tool_questions <- list(
      "Tool A" = c("What are the main challenges?", "Describe your coping strategies."),
      "Tool B" = c("What support do you need?", "What barriers exist?"),
      "Tool C" = c("How do you perceive service quality?", "What changes would you recommend?")
    )

    # === RENDER TABLE ===
    output$dap_qual_table <- rhandsontable::renderRHandsontable({
      data <- dap_data()
      if (is.null(data)) {
        data <- data.frame(
          Source_Name = character(),
          Tool = character(),
          Question = character(),
          Response = character(),
          Dimension_1 = character(),
          Dimension_2 = character(),
          Dimension_3 = character(),
          stringsAsFactors = FALSE
        )
      }

      # Force wide columns to test scrolling and width expansion
      rhandsontable::rhandsontable(data, useTypes = TRUE, stretchH = "all", height = 500) |>
        rhandsontable::hot_table(highlightCol = TRUE, highlightRow = TRUE, columnSorting = TRUE) |>
        rhandsontable::hot_cols(
          manualColumnFreeze = TRUE,
          colWidths = c(200, 180, 350, 400, 180, 180, 180)  # explicit widths in px
        ) |>
        rhandsontable::hot_col("Tool", type = "dropdown", source = valid_tools) |>
        rhandsontable::hot_col("Question", type = "dropdown", source = unique(unlist(tool_questions))) |>
        rhandsontable::hot_col("Dimension_1", type = "dropdown", source = valid_dimensions) |>
        rhandsontable::hot_col("Dimension_2", type = "dropdown", source = valid_dimensions) |>
        rhandsontable::hot_col("Dimension_3", type = "dropdown", source = valid_dimensions)
    })

    # === OBSERVERS ===

    # --- Generate DAP ---
    observeEvent(input$generate_dap, {
      iphra_try(
        {
          
        # ────────────────────────────────────────────────
        # === Validation & Preconditions ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Generating qualitative DAP table..."))
        }, step = "mod_dap_qual_server/observeEvent_generate_dap/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Core Logic / Main Functionality ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          example_data <- data.frame(
            Source_Name = c("Dataset 1", "Dataset 1", "Dataset 2"),
            Tool = c("Tool A", "Tool A", "Tool B"),
            Question = c("What are the main challenges?", "Describe your coping strategies.", "What support do you need?"),
            Response = c("Lack of medicine", "We share resources", "Better access to clinics"),
            Dimension_1 = "",
            Dimension_2 = "",
            Dimension_3 = "",
            stringsAsFactors = FALSE
          )
          dap_data(example_data)
        }, step = "mod_dap_qual_server/observeEvent_generate_dap/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Result Handling / Output Actions ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Qualitative DAP table generated successfully."))
        }, step = "mod_dap_qual_server/observeEvent_generate_dap/Result Handling")
        if (iphra_failed(result)) return(result)

},
        on_error = "warn",
        origin = origin,
        hint = iphra_txt("Ensure qualitative responses have been imported before generating DAP.")
      )
    })


    # --- Validate DAP ---
    observeEvent(input$validate_dap, {
      iphra_try(
        {
          
        # ────────────────────────────────────────────────
        # === Validation & Preconditions ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Validating qualitative DAP entries..."))
          data <- dap_data()
          iphra_assert(!is.null(data), iphra_txt("No DAP data available to validate."))
        }, step = "mod_dap_qual_server/observeEvent_validate_dap/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Core Logic / Main Functionality ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          missing_dims <- which(
            (is.na(data$Dimension_1) | data$Dimension_1 == "") &
              (is.na(data$Dimension_2) | data$Dimension_2 == "") &
              (is.na(data$Dimension_3) | data$Dimension_3 == "")
          )
        }, step = "mod_dap_qual_server/observeEvent_validate_dap/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Result Handling / Output Actions ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          if (length(missing_dims) > 0) {
            iphra_message(iphra_txt(
              paste0("Validation failed: ", length(missing_dims), " entries missing both Dimension values.")
            ))
          } else {
            iphra_message(iphra_txt("All DAP entries valid."))
          }
        }, step = "mod_dap_qual_server/observeEvent_validate_dap/Result Handling")
        if (iphra_failed(result)) return(result)

},
        on_error = "warn",
        origin = origin,
        hint = iphra_txt("Check Dimension columns for missing values.")
      )
    })


    # --- Export DAP ---
    observeEvent(input$export_dap, {
      iphra_try(
        {
          
        # ────────────────────────────────────────────────
        # === Validation & Preconditions ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Exporting qualitative DAP..."))
          data <- dap_data()
          iphra_assert(!is.null(data), iphra_txt("No DAP data available for export."))
        }, step = "mod_dap_qual_server/observeEvent_export_dap/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Core Logic / Main Functionality ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          tmp_path <- tempfile(fileext = ".xlsx")
          openxlsx::write.xlsx(data, tmp_path)
        }, step = "mod_dap_qual_server/observeEvent_export_dap/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Result Handling / Output Actions ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt(paste("DAP exported to temporary file:", tmp_path)))
        }, step = "mod_dap_qual_server/observeEvent_export_dap/Result Handling")
        if (iphra_failed(result)) return(result)

},
        on_error = "warn",
        origin = origin,
        hint = iphra_txt("Verify that the DAP table exists before exporting.")
      )
    })


    # --- Add 5 Rows ---
    observeEvent(input$add_rows, {
      iphra_try(
        {
          iphra_message(iphra_txt("Adding 5 empty rows to qualitative DAP..."))
          data <- dap_data()
          iphra_assert(!is.null(data), iphra_txt("No table initialized. Generate DAP first."))

          # === Core Logic ===
          data <- add_rows_to_rhot(data, n = 5)
          dap_data(data)

          # === Result Handling ===
          iphra_message(iphra_txt("5 rows added."))
        },
        on_error = "warn",
        origin = origin,
        hint = iphra_txt("Ensure DAP table is initialized before adding rows.")
      )
    })


    # --- Remove Bottom Row ---
    observeEvent(input$remove_row, {
      iphra_try(
        {
          iphra_message(iphra_txt("Removing bottom row from qualitative DAP..."))
          data <- dap_data()
          iphra_assert(!is.null(data), iphra_txt("No DAP data available."))

          # === Core Logic ===
          data <- remove_rows_to_rhot(data, n = 1)
          dap_data(data)

          # === Result Handling ===
          iphra_message(iphra_txt("Bottom row removed."))
        },
        on_error = "warn",
        origin = origin,
        hint = iphra_txt("Ensure DAP table contains at least one row before removing.")
      )
    })


    # --- Observe checkbox ---
    observeEvent(input$dap_complete, {
      iphra_try(
        {
          
        # ────────────────────────────────────────────────
        # === Validation & Preconditions ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Processing 'Qualitative DAP Complete' status change..."))
        }, step = "mod_dap_qual_server/observeEvent_dap_complete/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Core Logic / Main Functionality ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          status <- if (isTRUE(input$dap_complete)) "complete" else "incomplete"

          # (Future logic: save to session$userData$project$status or log file)
          # session$userData$project$daps$qual$status <- status
        }, step = "mod_dap_qual_server/observeEvent_dap_complete/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Result Handling / Output Actions ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt(paste("Qualitative DAP marked as", status, ".")))
        }, step = "mod_dap_qual_server/observeEvent_dap_complete/Result Handling")
        if (iphra_failed(result)) return(result)

},
        on_error = "warn",
        origin = origin,
        hint = iphra_txt("Ensure the completion status is properly recorded.")
      )
    })


    # --- Linked data validation (Question depends on Tool) ---
    observe({
      iphra_try(
        {
          
        # ────────────────────────────────────────────────
        # === Validation & Preconditions ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          data <- dap_data()
          req(data)
          iphra_assert(is.data.frame(data), iphra_txt("DAP data must be a data frame."))

          iphra_message(iphra_txt("Checking linked data validation between Tool and Question..."))
        }, step = "mod_dap_qual_server/observe/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Core Logic / Main Functionality ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          if ("Tool" %in% names(data) && "Question" %in% names(data)) {
            for (i in seq_len(nrow(data))) {
              tool <- data$Tool[i]
              if (!is.null(tool) && tool %in% names(tool_questions)) {
                valid_q <- tool_questions[[tool]]
                if (!data$Question[i] %in% valid_q) {
                  data$Question[i] <- ""
                }
              }
            }
            dap_data(data)
          }
        }, step = "mod_dap_qual_server/observe/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Result Handling / Output Actions ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Tool–Question validation check completed. Invalid question entries cleared."))
        }, step = "mod_dap_qual_server/observe/Result Handling")
        if (iphra_failed(result)) return(result)

},
        on_error = "warn",
        origin = "mod_dap_qual_server",
        hint = iphra_txt("Ensure that each tool has a defined set of linked questions.")
      )
    })
  })
}

## To be copied in the UI
# mod_dap_qual_ui("dap_qual_1")

## To be copied in the server
# mod_dap_qual_server("dap_qual_1")
