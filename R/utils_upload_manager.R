# ────────────────────────────────────────────────────────────────────────────────
# Upload Manager Utilities
# ────────────────────────────────────────────────────────────────────────────────
#
# Shared mechanism for modules that let a user upload one or more CSV/Excel
# files, pick a sheet for multi-sheet workbooks, preview the data, and end up
# with a named `reactiveValues` store of data frames keyed by "slot" (e.g.
# "household", "roster"). Originally built for mod_data_household.R; kept
# generic so future import modules (KII, observations, ...) can reuse it by
# supplying their own slot definitions instead of duplicating this logic.
#
# ────────────────────────────────────────────────────────────────────────────────

#' @title Detect Sheet Names in an Uploaded File
#' @description
#' Pure helper (no Shiny dependency) that lists the sheet names of an Excel
#' workbook, or returns `NULL` for CSVs / unreadable files. Takes a plain
#' path + filename rather than a Shiny `fileInput` object so it can be unit
#' tested directly.
#'
#' @param path File path on disk (e.g. `fileInput`'s `datapath`).
#' @param filename Original file name, used only to check the extension.
#' @return Character vector of sheet names, or `NULL`.
#' @export
iphra_detect_sheets <- function(path, filename) {
  if (is.null(path) || is.null(filename)) return(NULL)
  if (!tolower(tools::file_ext(filename)) %in% c("xlsx", "xls")) return(NULL)
  tryCatch(readxl::excel_sheets(path), error = function(e) NULL)
}

#' @title Read an Uploaded CSV/Excel File
#' @description
#' Pure helper (no Shiny dependency) that reads a CSV or Excel file into a
#' data frame. Throws on failure rather than notifying the user directly -
#' callers in a reactive context should wrap this in `tryCatch()` and surface
#' the error (e.g. via `showNotification()`).
#'
#' @param path File path on disk.
#' @param filename Original file name, used to determine the file type.
#' @param sheet Sheet name/index to read for Excel files; ignored for CSV.
#' @return A data frame.
#' @export
iphra_read_tabular <- function(path, filename, sheet = NULL) {
  ext <- tolower(tools::file_ext(filename))
  if (ext == "csv") {
    read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  } else {
    as.data.frame(readxl::read_excel(path, sheet = sheet))
  }
}

#' @title Build One Upload Slot's UI Tab
#' @description
#' Builds a `tabPanel` with a file input, sheet picker placeholder, file
#' preview, and data table viewer for one upload "slot". Viewer/diagnostic
#' output ids are derived from `slot$key` so the UI and
#' `iphra_upload_manager_server()` can never drift out of sync.
#'
#' @param ns The module's namespace function.
#' @param slot A list with `key`, `file_id`, `title`, `label`, and optionally
#'   `extra_inputs` (extra UI tags shown above the file preview) and `accept`
#'   (file extensions, defaults to CSV/Excel).
#' @return A `tabPanel`.
#' @export
iphra_upload_slot_ui <- function(ns, slot) {
  accept <- slot$accept %||% c(".csv", ".xlsx", ".xls")
  tabPanel(
    slot$title, br(),
    fluidRow(
      column(
        width = 4,
        fileInput(ns(slot$file_id), slot$label, accept = accept, placeholder = "CSV or Excel file"),
        uiOutput(ns(paste0("sheetpick_", slot$key))),
        slot$extra_inputs,
        tags$p(style = "color: #666; font-size: 0.85em; margin-bottom: 4px;",
               "File preview:"),
        verbatimTextOutput(ns(paste0("diagnostic_", slot$key)))
      ),
      column(width = 8, tags$h4("Data Preview"), DT::DTOutput(ns(paste0("viewer_", slot$key))))
    )
  )
}

#' @title Build Upload Tabs UI
#' @description
#' Wraps `iphra_upload_slot_ui()` calls for each currently active slot in a
#' `tabsetPanel`, or shows an informational placeholder if there are none.
#' Must be called from a `renderUI()` re-evaluated as active slots change.
#'
#' @param ns The module's namespace function.
#' @param active_slots List of slot definitions currently active (see
#'   `iphra_upload_slot_ui()` for shape).
#' @param tabset_id The `id` given to the underlying `tabsetPanel`.
#' @return A `tabsetPanel`, or an informational message if `active_slots` is
#'   empty.
#' @export
iphra_upload_tabs_ui <- function(ns, active_slots, tabset_id = "sheet_tabs") {
  if (length(active_slots) == 0) {
    return(tags$div(
      style = "padding: 20px; color: #888; font-style: italic;",
      "Select at least one sector above to see the required datasets."
    ))
  }

  tabs <- lapply(active_slots, function(slot) iphra_upload_slot_ui(ns, slot))
  do.call(tabsetPanel, c(list(id = ns(tabset_id)), tabs))
}

#' @title Upload Manager Server
#' @description
#' Wires the file-upload -> sheet-detect -> read -> sheet-repick observers,
#' plus the diagnostic and data-table-viewer outputs, for each slot in
#' `active_slots()`. Called from inside an existing `moduleServer()` body
#' (same convention as `iphra_sector_dispatch_server()`) rather than as a
#' nested module, so it shares the caller's namespace. Each slot's observers
#' are wired exactly once, even as `active_slots()` changes over time.
#'
#' @param input,output,session The enclosing module's `input`/`output`/
#'   `session` (as passed to `moduleServer()`'s server function).
#' @param active_slots A reactive expression returning the current list of
#'   active slot definitions (see `iphra_upload_slot_ui()` for shape).
#' @param dt_options Options list passed to `DT::datatable()` for the preview
#'   viewers.
#' @return A `reactiveValues` object holding the uploaded data frames, keyed
#'   by each slot's `key` (e.g. `uploaded$household`).
#' @export
iphra_upload_manager_server <- function(input, output, session, active_slots,
                                         dt_options = list(scrollX = TRUE, scrollY = "400px",
                                                            paging = TRUE, pageLength = 10)) {
  ns <- session$ns
  uploaded   <- shiny::reactiveValues()
  sheet_info <- shiny::reactiveValues()
  wired      <- shiny::reactiveValues()

  diag_text <- function(df) {
    if (is.null(df)) return("No data uploaded yet.")
    paste0(
      "Rows    : ", nrow(df), "\n",
      "Columns : ", ncol(df), "\n\n",
      "Column names:\n",
      paste(paste0("  - ", names(df)), collapse = "\n")
    )
  }

  shiny::observe({
    slots <- active_slots()
    for (slot in slots) {
      key <- slot$key
      if (isTRUE(wired[[key]])) next
      wired[[key]] <- TRUE

      local({
        key          <- slot$key
        file_id      <- slot$file_id
        picker_id    <- paste0("sheetpick_", key)
        sheet_sel_id <- paste0("sheetsel_", key)
        viewer_id    <- paste0("viewer_", key)
        diag_id      <- paste0("diagnostic_", key)

        shiny::observeEvent(input[[file_id]], {
          fi <- input[[file_id]]
          sheet_info[[key]] <- iphra_detect_sheets(fi$datapath, fi$name)
          df <- tryCatch(
            iphra_read_tabular(fi$datapath, fi$name, sheet = NULL),
            error = function(e) {
              shiny::showNotification(paste("Error reading file:", conditionMessage(e)), type = "error")
              NULL
            }
          )
          if (!is.null(df)) uploaded[[key]] <- df
        })

        output[[picker_id]] <- shiny::renderUI({
          sheets <- sheet_info[[key]]
          if (is.null(sheets) || length(sheets) <= 1) return(NULL)
          div(
            style = "margin: 2px 0 8px;",
            selectInput(
              ns(sheet_sel_id),
              label    = tagList(icon("table"), " Select sheet:"),
              choices  = sheets,
              selected = sheets[[1]],
              width    = "100%"
            )
          )
        })

        shiny::observeEvent(input[[sheet_sel_id]], {
          fi <- input[[file_id]]
          shiny::req(fi)
          df <- tryCatch(
            iphra_read_tabular(fi$datapath, fi$name, sheet = input[[sheet_sel_id]]),
            error = function(e) {
              shiny::showNotification(paste("Error reading file:", conditionMessage(e)), type = "error")
              NULL
            }
          )
          if (!is.null(df)) uploaded[[key]] <- df
        }, ignoreInit = TRUE)

        output[[viewer_id]] <- DT::renderDT({
          shiny::req(uploaded[[key]])
          DT::datatable(uploaded[[key]], options = dt_options)
        })

        output[[diag_id]] <- shiny::renderPrint({
          cat(diag_text(uploaded[[key]]))
        })
      })
    }
  })

  uploaded
}

#' @title Upload Status Checklist UI
#' @description
#' Renders a "check-circle" row per slot showing whether it has uploaded
#' data yet (and its row count). Generalizes the per-slot part of an import
#' status display; callers append any domain-specific success banner
#' alongside this.
#'
#' @param uploaded A `reactiveValues` object as returned by
#'   `iphra_upload_manager_server()`.
#' @param slot_defs List of slot definitions (see `iphra_upload_slot_ui()`).
#'   The row text uses `checklist_label` if present, else `title`.
#' @return A `tagList`.
#' @export
iphra_upload_status_ui <- function(uploaded, slot_defs) {
  items <- lapply(slot_defs, function(slot) {
    df <- uploaded[[slot$key]]
    nm <- slot$checklist_label %||% slot$title
    if (!is.null(df)) {
      tags$span(
        style = "margin-right: 16px; color: #2a7a2a;",
        icon("check-circle"), nm, paste0("(", nrow(df), " rows)")
      )
    } else {
      tags$span(
        style = "margin-right: 16px; color: #aaa;",
        icon("circle", class = "far"), nm
      )
    }
  })

  tags$div(style = "padding: 6px 0; font-size: 0.85em;", items)
}
