#' dap_quant UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_dap_quant_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(),

    # --- Single unified layout row ---
    fluidRow(
      column(
        width = 12,

        # --- Top toolbar row: left and right aligned groups ---
        div(
          style = "display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 10px;",

          # --- Left group: main actions + checkbox ---
          div(
            style = "display: flex; align-items: center; gap: 8px;",
            actionButton(ns("generate_dap"), iphra_txt("Generate DAP"), class = "btn-primary"),
            actionButton(ns("validate_dap"), iphra_txt("Validate DAP"), class = "btn-success"),
            actionButton(ns("export_dap"), iphra_txt("Export DAP"), class = "btn-warning"),
            checkboxInput(ns("dap_complete"), iphra_txt("Quantitative DAP Complete"), value = FALSE)
          ),

          # --- Right group: add/remove rows ---
          div(
            style = "display: flex; align-items: center; gap: 8px;",
            actionButton(ns("add_rows"), iphra_txt("Add 5 Rows"), class = "btn-info"),
            actionButton(ns("remove_row"), iphra_txt("Remove Bottom Row"), class = "btn-danger")
          )
        ),

        br(),

        # --- Editable rhandsontable ---
        h4(iphra_txt("Quantitative Data Analysis Plan Table"), style = "margin-top: 15px;"),
        rhandsontable::rHandsontableOutput(ns("dap_table"), height = 400, width = "100%")
      )
    )
  )
}

#' dap_quant Server Functions
#'
#' @noRd
mod_dap_quant_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns
    origin <- "mod_dap_quant_server"

    # ---- INITIAL DATA ----
    dap_data <- reactiveVal(
      data.frame(
        Variable = c("Age", "Gender", "Outcome"),
        Analysis  = c("Descriptive", "Chi-square", "Logistic Regression"),
        Notes     = c("", "", ""),
        stringsAsFactors = FALSE
      )
    )

    # ---- RENDER TABLE ----
    output$dap_table <- rhandsontable::renderRHandsontable({
      rhandsontable::rhandsontable(
        dap_data(),
        useTypes = TRUE,
        stretchH = "all"
      )
    })

    # ---- CAPTURE EDITS ----
    observeEvent(input$dap_table, {
      dap_data(rhandsontable::hot_to_r(input$dap_table))
    })

    # === OBSERVERS USING IPHRA TEMPLATE ===

    # --- Generate DAP ---
    observeEvent(input$generate_dap, {
      iphra_try(
        {
          
        # ────────────────────────────────────────────────
        # === Validation & Preconditions ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Generating quantitative DAP..."))
        }, step = "mod_dap_quant_server/observeEvent_generate_dap/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Core Logic / Main Functionality ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          showModal(
            modalDialog(
              title = iphra_txt("DAP Generated"),
              iphra_txt("Your Quantitative Data Analysis Plan has been generated."),
              easyClose = TRUE
            )
          )
        }, step = "mod_dap_quant_server/observeEvent_generate_dap/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Result Handling / Output Actions ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Quantitative DAP generated successfully."))
        }, step = "mod_dap_quant_server/observeEvent_generate_dap/Result Handling")
        if (iphra_failed(result)) return(result)

},
        on_error = "warn",
        origin = origin,
        hint = iphra_txt("Ensure data are properly initialized before generating DAP.")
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
          iphra_message(iphra_txt("Validating quantitative DAP entries..."))
          data <- dap_data()
          iphra_assert(!is.null(data), iphra_txt("No DAP data available to validate."))
        }, step = "mod_dap_quant_server/observeEvent_validate_dap/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Core Logic / Main Functionality ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          missing_vars <- which(data$Variable == "" | is.na(data$Variable))
        }, step = "mod_dap_quant_server/observeEvent_validate_dap/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Result Handling / Output Actions ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          if (length(missing_vars) > 0) {
            iphra_message(iphra_txt(
              paste0("Validation failed: ", length(missing_vars), " entries missing Variable names.")
            ))
          } else {
            iphra_message(iphra_txt("All DAP entries are valid."))
          }
        }, step = "mod_dap_quant_server/observeEvent_validate_dap/Result Handling")
        if (iphra_failed(result)) return(result)

},
        on_error = "warn",
        origin = origin,
        hint = iphra_txt("Ensure each DAP entry has a valid Variable name.")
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
          iphra_message(iphra_txt("Exporting quantitative DAP..."))
          data <- dap_data()
          iphra_assert(!is.null(data), iphra_txt("No DAP data available for export."))
        }, step = "mod_dap_quant_server/observeEvent_export_dap/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Core Logic / Main Functionality ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          tmp_path <- tempfile(fileext = ".xlsx")
          openxlsx::write.xlsx(data, tmp_path)
        }, step = "mod_dap_quant_server/observeEvent_export_dap/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Result Handling / Output Actions ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt(paste("Quantitative DAP exported to:", tmp_path)))
        }, step = "mod_dap_quant_server/observeEvent_export_dap/Result Handling")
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
          
        # ────────────────────────────────────────────────
        # === Validation & Preconditions ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Adding 5 new rows to quantitative DAP..."))
          data <- dap_data()
          iphra_assert(!is.null(data), iphra_txt("No table initialized. Generate DAP first."))
        }, step = "mod_dap_quant_server/observeEvent_add_rows/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Core Logic / Main Functionality ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          data <- add_rows_to_rhot(data, n = 5)
          dap_data(data)
        }, step = "mod_dap_quant_server/observeEvent_add_rows/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Result Handling / Output Actions ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("5 new rows added successfully."))
        }, step = "mod_dap_quant_server/observeEvent_add_rows/Result Handling")
        if (iphra_failed(result)) return(result)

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
          
        # ────────────────────────────────────────────────
        # === Validation & Preconditions ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Removing bottom row from quantitative DAP..."))
          data <- dap_data()
          iphra_assert(!is.null(data), iphra_txt("No DAP data available."))
        }, step = "mod_dap_quant_server/observeEvent_remove_row/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Core Logic / Main Functionality ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          data <- remove_rows_to_rhot(data, n = 1)
          dap_data(data)
        }, step = "mod_dap_quant_server/observeEvent_remove_row/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Result Handling / Output Actions ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Bottom row removed successfully."))
        }, step = "mod_dap_quant_server/observeEvent_remove_row/Result Handling")
        if (iphra_failed(result)) return(result)

},
        on_error = "warn",
        origin = origin,
        hint = iphra_txt("Ensure the DAP table contains at least one row before removing.")
      )
    })


    # --- Checkbox (DAP Complete) ---
    observeEvent(input$dap_complete, {
      iphra_try(
        {
          
        # ────────────────────────────────────────────────
        # === Validation & Preconditions ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Processing 'Quantitative DAP Complete' status change..."))
        }, step = "mod_dap_quant_server/observeEvent_dap_complete/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Core Logic / Main Functionality ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          status <- if (isTRUE(input$dap_complete)) "complete" else "incomplete"

          # (Future logic: save completion state to session or project)
          # session$userData$project$daps$quant$status <- status
        }, step = "mod_dap_quant_server/observeEvent_dap_complete/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # === Result Handling / Output Actions ===
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt(paste("Quantitative DAP marked as", status, ".")))
        }, step = "mod_dap_quant_server/observeEvent_dap_complete/Result Handling")
        if (iphra_failed(result)) return(result)

},
        on_error = "warn",
        origin = origin,
        hint = iphra_txt("Ensure DAP completion status is properly recorded.")
      )
    })
  })
}

## To be copied in the UI
# mod_dap_quant_ui("dap_quant_1")

## To be copied in the server
# mod_dap_quant_server("dap_quant_1")
