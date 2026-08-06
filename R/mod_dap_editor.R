# Per-sector Data Analysis Plan (schema) editor module

.dap_schema_map <- c(
  fsl       = "analysis_schema_quant_data_analysis_fsl_template.xlsx",
  wash      = "analysis_schema_quant_data_analysis_wash_template.xlsx",
  health    = "analysis_schema_quant_data_analysis_health_template.xlsx",
  mortality = "analysis_schema_quant_data_analysis_mortality_template.xlsx",
  nutrition = "analysis_schema_quant_data_analysis_nutrition_template.xlsx",
  muac      = "analysis_schema_quant_data_analysis_muac_template.xlsx"
)

.dap_valid_calcs <- c("prop", "mean", "median", "ratio",
                      "cat", "categorical", "select_multiple_cat")


#' Data Analysis Plan Schema Editor UI
#'
#' @description Per-sector UI for editing a Data Analysis Plan schema
#'   (indicators, calculation types, disaggregation).
#'
#' @param id Module namespace id.
#'
#' @return A `shiny.tag.list` UI definition.
#' @export
mod_dap_editor_ui <- function(id) {
  ns <- NS(id)
  tagList(

    # ── Header bar ──────────────────────────────────────────────────────────────
    wellPanel(
      style = "background:#f8f9fa; padding:12px 20px; margin-bottom:8px;",
      fluidRow(
        column(
          width = 7,
          tags$p(
            style = "color:#555; font-size:0.85em; margin:0;",
            "Click a cell to edit it directly.",
            " The ", tags$strong("Calculation"), " column is a dropdown;",
            " ", tags$strong("var_name"), " and ", tags$strong("denom_var"),
            " are autocomplete — type to filter your data columns.",
            " Check ", tags$strong("Del"), " on a row then click ",
            tags$strong("Remove Checked"), " to delete it."
          ),
          uiOutput(ns("save_status"))
        ),
        column(
          width = 5,
          div(
            style = "display:flex; gap:6px; justify-content:flex-end; flex-wrap:wrap;",
            actionButton(ns("add_row_btn"),
                         tagList(icon("plus"), " Add Row"),
                         class = "btn-info btn-sm"),
            actionButton(ns("remove_checked_btn"),
                         tagList(icon("trash"), " Remove Checked"),
                         class = "btn-danger btn-sm"),
            actionButton(ns("reset_schema"),
                         tagList(icon("refresh"), " Reset"),
                         class = "btn-default btn-sm"),
            actionButton(ns("save_schema"),
                         tagList(icon("save"), " Save Schema"),
                         class = "btn-success btn-sm")
          )
        )
      )
    ),

    # ── Main body ───────────────────────────────────────────────────────────────
    fluidRow(

      # ── Table ─────────────────────────────────────────────────────────────────
      column(
        width = 9,
        rhandsontable::rHandsontableOutput(ns("schema_table"), height = "450px")
      ),

      # ── Disaggregation picker ─────────────────────────────────────────────────
      column(
        width = 3,
        wellPanel(
          style = "background:#fff; border:1px solid #dee2e6; padding:12px;",
          tags$h6(style = "margin-top:0;", icon("sliders"), " Disaggregation"),
          tags$p(
            style = "color:#666; font-size:0.82em; margin-bottom:8px;",
            "Columns from your data to disaggregate by.",
            " Applied uniformly to all indicators."
          ),
          uiOutput(ns("disagg_picker_ui")),
          br(),
          tags$details(
            tags$summary(style = "cursor:pointer; font-size:0.8em; color:#888;",
                         "Saved schema summary"),
            verbatimTextOutput(ns("schema_preview"), placeholder = TRUE)
          )
        )
      )
    ),

    br()
  )
}


#' Data Analysis Plan Schema Editor Server
#'
#' @description Loads/saves the Data Analysis Plan schema for one sector,
#'   storing edits via `iphra_set_module("dap_schema_<sector>", ...)`.
#'
#' @param id Module namespace id.
#' @param sector Sector key (e.g. `"fsl"`, `"wash"`) this editor instance
#'   is for.
#'
#' @return No return value; sets up reactive server logic as a side effect.
#' @export
mod_dap_editor_server <- function(id, sector) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    schema_file <- .dap_schema_map[[sector]]

    # ── Data columns (needed by both table renderer and disagg picker) ──────────
    data_cols <- reactive({
      hh_obj <- tryCatch(iphra_get_modules(session)$household_data, error = function(e) NULL)
      if (is.null(hh_obj)) return(character(0))
      std <- tryCatch(hh_obj$get_data("standardized"), error = function(e) NULL)
      if (!is.null(std)) return(sort(names(std)))
      cln <- tryCatch(hh_obj$get_data("clean"), error = function(e) NULL)
      if (!is.null(cln)) return(sort(names(cln)))
      character(0)
    })

    # ── Load baseline schema ────────────────────────────────────────────────────
    baseline_schema <- reactive({
      if (is.null(schema_file) || !nzchar(schema_file)) return(NULL)
      path <- system.file("resources", schema_file, package = "phr")
      if (!nzchar(path) || !file.exists(path)) return(NULL)
      tryCatch(as.data.frame(readxl::read_excel(path)), error = function(e) NULL)
    })

    # ── Working schema (no Del column, no disaggregation column) ───────────────
    working_schema <- reactiveVal(NULL)

    observe({
      bs <- baseline_schema()
      if (!is.null(bs) && is.null(working_schema())) working_schema(bs)
    })

    observeEvent(input$reset_schema, {
      working_schema(baseline_schema())
      showNotification("Schema reset to defaults.", type = "message", duration = 3)
    })

    # ── Build display df: drop disaggregation, coerce types, prepend Del ────────
    display_df <- reactive({
      df <- working_schema()
      if (is.null(df) || nrow(df) == 0) return(NULL)
      df <- df[, setdiff(names(df), "disaggregation"), drop = FALSE]
      # Ensure character columns stay character (not logical when all-NA)
      for (col in setdiff(names(df), "Del")) {
        if (!is.character(df[[col]])) df[[col]] <- as.character(df[[col]])
        df[[col]][is.na(df[[col]])] <- ""
      }
      cbind(
        data.frame(Del = rep(FALSE, nrow(df)), stringsAsFactors = FALSE),
        df
      )
    })

    # ── Render rhandsontable ────────────────────────────────────────────────────
    output$schema_table <- rhandsontable::renderRHandsontable({
      df   <- display_df()
      cols <- data_cols()

      if (is.null(df)) {
        return(rhandsontable::rhandsontable(
          data.frame(Info = "(no schema found for this sector)"),
          readOnly = TRUE, width = "100%"
        ))
      }

      hot <- rhandsontable::rhandsontable(df, rowHeaders = NULL,
                                          width = "100%", height = 430) |>
        rhandsontable::hot_table(stretchH = "all") |>
        rhandsontable::hot_col("Del", type = "checkbox",
                               colWidths = 38, halign = "htCenter")

      # calculation — fixed dropdown
      if ("calculation" %in% names(df))
        hot <- rhandsontable::hot_col(hot, "calculation",
                                      type   = "dropdown",
                                      source = .dap_valid_calcs,
                                      strict = FALSE)

      # var_name / denom_var — autocomplete from data columns, type to filter
      for (col in intersect(c("var_name", "denom_var"), names(df))) {
        hot <- rhandsontable::hot_col(hot, col,
                                      type   = "autocomplete",
                                      source = if (length(cols) > 0) cols else "",
                                      strict = FALSE)
      }

      hot
    })

    # ── Helper: sync hot table edits back into working_schema ──────────────────
    sync_hot <- function() {
      hot <- input$schema_table
      if (is.null(hot)) return(working_schema())
      from_hot <- tryCatch(rhandsontable::hot_to_r(hot), error = function(e) NULL)
      if (is.null(from_hot)) return(working_schema())
      from_hot <- from_hot[!from_hot$Del %in% TRUE,
                           setdiff(names(from_hot), "Del"), drop = FALSE]
      if (!"disaggregation" %in% names(from_hot))
        from_hot$disaggregation <- NA_character_
      from_hot
    }

    # ── Add blank row ───────────────────────────────────────────────────────────
    observeEvent(input$add_row_btn, {
      current <- sync_hot()
      if (is.null(current)) {
        # No schema loaded yet — create an empty template
        current <- data.frame(
          indicator_name = character(0), calculation  = character(0),
          var_name       = character(0), denom_var    = character(0),
          disaggregation = character(0), multiplier   = character(0),
          indicator_unit = character(0), stringsAsFactors = FALSE
        )
      }
      # Build blank row matching current columns
      blank <- as.data.frame(
        lapply(current, function(x) if (is.logical(x)) FALSE else ""),
        stringsAsFactors = FALSE
      )
      working_schema(rbind(current, blank))
    })

    # ── Remove checked rows ─────────────────────────────────────────────────────
    observeEvent(input$remove_checked_btn, {
      hot <- input$schema_table
      if (is.null(hot)) return()
      current <- tryCatch(rhandsontable::hot_to_r(hot), error = function(e) NULL)
      if (is.null(current)) return()

      to_keep  <- !current$Del %in% TRUE
      n_removed <- sum(!to_keep)
      if (n_removed == 0) {
        showNotification("No rows checked for removal.", type = "warning", duration = 3)
        return()
      }
      cleaned <- current[to_keep, setdiff(names(current), "Del"), drop = FALSE]
      if (!"disaggregation" %in% names(cleaned))
        cleaned$disaggregation <- NA_character_
      working_schema(cleaned)
      showNotification(paste(n_removed, "row(s) removed."), type = "message", duration = 3)
    })

    # ── Disaggregation picker ───────────────────────────────────────────────────
    output$disagg_picker_ui <- renderUI({
      cols <- data_cols()
      if (length(cols) == 0) {
        return(tags$p(style = "color:#999; font-size:0.82em;",
                      icon("info-circle"), " Validate data first."))
      }
      saved   <- iphra_get_modules(session)[[paste0("dap_schema_", sector)]]
      pre_sel <- character(0)
      if (!is.null(saved) && "disaggregation" %in% names(saved)) {
        raw <- unique(na.omit(saved$disaggregation))
        raw <- raw[nzchar(raw)]
        if (length(raw) > 0)
          pre_sel <- intersect(unlist(strsplit(raw[1], "[,|]")), cols)
      }
      selectizeInput(ns("disagg_cols"), NULL,
                     choices  = cols,
                     selected = pre_sel,
                     multiple = TRUE,
                     options  = list(placeholder = "Pick columns...",
                                     plugins     = list("remove_button")))
    })

    # ── Schema preview ──────────────────────────────────────────────────────────
    output$schema_preview <- renderPrint({
      saved <- iphra_get_modules(session)[[paste0("dap_schema_", sector)]]
      if (is.null(saved)) { cat("(not saved yet)\n"); return() }
      disagg_vals <- unique(na.omit(saved$disaggregation))
      disagg_vals <- disagg_vals[nzchar(disagg_vals)]
      cat(nrow(saved), "indicators\n")
      cat("Disagg:", if (length(disagg_vals) > 0) disagg_vals[1] else "(none)", "\n")
    })

    # ── Save status ─────────────────────────────────────────────────────────────
    save_status_rv <- reactiveVal(NULL)

    output$save_status <- renderUI({
      s <- save_status_rv()
      if (is.null(s)) return(NULL)
      col <- if (isTRUE(s$ok)) "#2a7a2a" else "#c00"
      tags$p(style = paste0("color:", col, "; font-size:0.83em; margin:6px 0 0 0;"),
             if (isTRUE(s$ok)) icon("check-circle") else icon("times-circle"),
             " ", s$msg)
    })

    # ── Save schema to session$userData ────────────────────────────────────────
    observeEvent(input$save_schema, {
      hot <- input$schema_table
      if (is.null(hot)) {
        save_status_rv(list(ok = FALSE, msg = "No table — schema may not have loaded."))
        return()
      }

      edited <- tryCatch(rhandsontable::hot_to_r(hot), error = function(e) {
        save_status_rv(list(ok = FALSE,
                            msg = paste("Could not read table:", conditionMessage(e))))
        NULL
      })
      if (is.null(edited)) return()

      # Drop rows marked for deletion
      if ("Del" %in% names(edited))
        edited <- edited[!edited$Del %in% TRUE, setdiff(names(edited), "Del"), drop = FALSE]

      # Remove completely empty rows (nothing filled in)
      non_empty <- apply(edited, 1, function(r) any(nzchar(na.omit(r))))
      edited <- edited[non_empty, , drop = FALSE]

      # Attach disaggregation from picker
      disagg_val           <- paste(input$disagg_cols %||% character(0), collapse = ",")
      edited$disaggregation <- disagg_val

      # Restore original column order
      orig_names <- names(working_schema() %||% edited)
      final_cols <- c(intersect(orig_names, names(edited)),
                      setdiff(names(edited), orig_names))
      edited     <- edited[, final_cols, drop = FALSE]

      working_schema(edited)

      iphra_set_module(paste0("dap_schema_", sector), edited, session)

      msg <- paste0(nrow(edited), " indicators saved.",
                    if (nzchar(disagg_val)) paste0(" Disagg: ", disagg_val)
                    else " No disaggregation.")
      save_status_rv(list(ok = TRUE, msg = msg))
      showNotification(paste("Schema saved for", toupper(sector)),
                       type = "message", duration = 3)
    })

  })
}
