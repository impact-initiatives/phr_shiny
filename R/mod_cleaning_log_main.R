#' cleaning_log_main UI Function
#' @noRd
mod_cleaning_log_main_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(),

    # ── Header ────────────────────────────────────────────────────────────────
    fluidRow(
      column(
        width = 12,
        wellPanel(
          style = "background:#f0f4f8; padding:12px 20px;",
          h4("Data Cleaning", style = "margin-top:0;"),
          tags$p(
            style = "color:#555; font-size:0.9em; margin-bottom:10px;",
            "Two sequential steps (standardization was already run in Data Validation):",
            tags$ol(
              tags$li(tags$strong("Generate Cleaning Log"), " — flags records with issues (outliers, inconsistencies, etc.)."),
              tags$li(tags$strong("Apply Cleaning"), " — writes the corrected values back and produces the clean dataset.")
            )
          ),
          div(
            style = "display:flex; align-items:center; gap:10px; flex-wrap:wrap;",
            actionButton(ns("btn_generate_log"),   tagList(icon("list-alt"),    " 1. Generate Log"),
                         class = "btn-primary"),
            actionButton(ns("btn_apply_cleaning"), tagList(icon("check"),       " 2. Apply Cleaning"),
                         class = "btn-success"),
            tags$span(style = "margin-left:16px;",
                      downloadButton(ns("export_log"), tagList(icon("download"), " Export Log"),
                                     class = "btn-warning btn-sm")),
            tags$span(
              fileInput(ns("import_log"), NULL, accept = ".xlsx",
                        buttonLabel = tagList(icon("upload"), " Import Edited Log"),
                        placeholder = "No file selected",
                        width = "260px"),
              style = "margin-left:4px;"
            ),
            checkboxInput(ns("log_complete"), "Cleaning complete — ready for Quality Checks",
                          value = FALSE, width = "auto")
          )
        )
      )
    ),

    br(),

    # ── Pipeline status ───────────────────────────────────────────────────────
    fluidRow(
      column(width = 12, uiOutput(ns("pipeline_status")))
    ),

    br(),

    # ── Cleaning log table ────────────────────────────────────────────────────
    fluidRow(
      column(
        width = 12,
        uiOutput(ns("log_summary")),
        tags$p(
          style = "color:#666; font-size:0.85em;",
          icon("info-circle"),
          " Use ", tags$strong("Export Log"), " to edit corrections in Excel.",
          " The table below is for review only."
        ),
        DT::DTOutput(ns("log_table"))
      )
    ),

    br(), tags$hr(),

    # ── Debug section ─────────────────────────────────────────────────────────
    fluidRow(
      column(
        width = 12,
        tags$details(
          tags$summary(
            style = "cursor:pointer; font-weight:bold; color:#666; font-size:0.9em; margin-bottom:8px;",
            icon("bug"), " Debug — Step-by-step log (click to expand)"
          ),
          br(),
          verbatimTextOutput(ns("debug_output"))
        )
      )
    ),

    br()
  )
}


#' cleaning_log_main Server Functions
#' @noRd
mod_cleaning_log_main_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Debug log ─────────────────────────────────────────────────────────────
    debug_log <- reactiveVal(character(0))
    dbg <- function(...) {
      msg <- paste0("[", format(Sys.time(), "%H:%M:%S"), "] ", paste(..., sep = " "))
      isolate(debug_log(c(debug_log(), msg)))
    }

    output$debug_output <- renderPrint({
      msgs <- debug_log()
      if (length(msgs) == 0) cat("(no steps run yet)\n")
      else cat(paste(msgs, collapse = "\n"), "\n")
    })

    # ── Helper: suppress all showNotification calls during bulk operations ───────
    # Directly replaces shiny::showNotification with a no-op for the duration,
    # then restores it. Catches notifications from phr internals too.
    with_silent_notify <- function(expr) {
      shiny_ns <- asNamespace("shiny")
      old_fn   <- get("showNotification", envir = shiny_ns)
      unlockBinding("showNotification", shiny_ns)
      assign("showNotification", function(...) invisible(NULL), envir = shiny_ns)
      on.exit({
        assign("showNotification", old_fn, envir = shiny_ns)
        lockBinding("showNotification", shiny_ns)
      }, add = TRUE)
      force(expr)
    }

    # ── Pipeline state ────────────────────────────────────────────────────────
    ps <- reactiveValues(
      log_generated = FALSE,
      cleaned       = FALSE,
      message       = "Click '1. Generate Log' to begin."
    )

    output$pipeline_status <- renderUI({
      steps <- list(
        list(done = ps$log_generated, label = "Log generated"),
        list(done = ps$cleaned,       label = "Cleaned")
      )
      bg <- if (ps$cleaned) "#d4edda" else if (ps$log_generated) "#fff3cd" else "#f8f9fa"
      tags$div(
        style = paste0("display:flex; align-items:center; gap:16px; padding:8px 14px;",
                       " background:", bg, "; border-radius:4px; font-size:0.9em;"),
        lapply(steps, function(s) {
          col    <- if (s$done) "#2a7a2a" else "#aaa"
          icon_s <- if (s$done) icon("check-circle") else icon("circle", class = "far")
          tags$span(style = paste0("color:", col, ";"), icon_s, " ", s$label)
        }),
        tags$span(style = "margin-left:auto; color:#555; font-style:italic;", ps$message)
      )
    })

    # ── Reactive store for the cleaning log ───────────────────────────────────
    log_data <- reactiveVal(NULL)

    # ── Log summary cards ─────────────────────────────────────────────────────
    output$log_summary <- renderUI({
      df <- log_data()
      if (is.null(df)) return(NULL)
      n_issue_types <- if ("issue"         %in% names(df)) length(unique(df$issue))         else NA
      n_vars        <- if ("question.name" %in% names(df)) length(unique(df$question.name)) else NA
      tags$div(
        style = "display:flex; gap:10px; margin-bottom:10px; flex-wrap:wrap;",
        tags$span(style = "padding:6px 14px; background:#e9ecef; border-radius:4px;",
                  tags$strong(nrow(df)), " flagged rows"),
        if (!is.na(n_issue_types))
          tags$span(style = "padding:6px 14px; background:#fff3cd; border-radius:4px;",
                    tags$strong(n_issue_types), " issue types"),
        if (!is.na(n_vars))
          tags$span(style = "padding:6px 14px; background:#d1ecf1; border-radius:4px;",
                    tags$strong(n_vars), " variables affected")
      )
    })

    # ── DT display ────────────────────────────────────────────────────────────
    output$log_table <- DT::renderDT({
      req(log_data())
      DT::datatable(
        log_data(),
        options  = list(pageLength = 25, scrollX = TRUE, dom = "ftipr"),
        rownames = FALSE, selection = "none",
        filter   = "top"
      )
    })

    # ── STEP 1: Generate cleaning log ────────────────────────────────────────
    observeEvent(input$btn_generate_log, {
      dbg("=== Step 1: Generate Cleaning Log ===")

      hh_obj <- iphra_get_modules(session)$household_data
      if (is.null(hh_obj)) {
        showNotification("No data in session.", type = "error"); return()
      }

      if (!isTRUE(hh_obj$standardized)) {
        showNotification("Data must be validated first — go to the Data Validation tab.",
                         type = "warning", duration = 6)
        dbg("SKIP: data not yet standardized — run validation first.")
        return()
      }

      ps$message <- "Generating cleaning log (may take a moment)..."
      dbg("Calling generate_cleaning_log() with notification suppression...")

      err <- tryCatch({
        with_silent_notify(
          hh_obj$generate_cleaning_log(stage = "standardized", overwrite = TRUE)
        )
        NULL
      }, error = function(e) conditionMessage(e))

      if (!is.null(err)) {
        dbg("ERROR:", err)
        ps$message <- paste("generate_cleaning_log() failed:", err)
        showNotification(paste("generate_cleaning_log() error:", err), type = "error", duration = 10)
        return()
      }
      dbg("generate_cleaning_log() OK.")

      cl_df <- tryCatch(hh_obj$cleaning_log$log_df, error = function(e) NULL)
      dbg("cleaning_log class:", paste(class(hh_obj$cleaning_log), collapse = ", "))
      dbg("log_df is NULL?", is.null(cl_df))
      if (!is.null(cl_df)) dbg("nrow(log_df):", nrow(cl_df))

      if (is.null(cl_df) || nrow(cl_df) == 0) {
        ps$log_generated <- TRUE
        ps$message <- "Cleaning log is empty — no issues detected."
        showNotification("Cleaning log empty — no issues found.", type = "message", duration = 6)
        return()
      }

      if (!"new.value" %in% names(cl_df)) cl_df$new.value <- NA_character_
      if (!"changed"   %in% names(cl_df)) cl_df$changed   <- ""
      if (!"feedback"  %in% names(cl_df)) cl_df$feedback  <- ""

      log_data(cl_df)
      ps$log_generated <- TRUE
      ps$message <- paste0("Log ready — ", nrow(cl_df), " rows. Export to edit, then click '2. Apply Cleaning'.")
      dbg("DONE:", nrow(cl_df), "rows.")
      showNotification(paste("Cleaning log:", nrow(cl_df), "flagged rows."), type = "message", duration = 4)
    })

    # ── STEP 2: Apply cleaning ────────────────────────────────────────────────
    observeEvent(input$btn_apply_cleaning, {
      dbg("=== Step 2: Apply Cleaning ===")

      if (!ps$log_generated) {
        showNotification("Generate the cleaning log first (Step 1).", type = "warning"); return()
      }

      hh_obj <- iphra_get_modules(session)$household_data
      edited <- log_data()
      if (is.null(hh_obj) || is.null(edited)) {
        showNotification("Missing data or log.", type = "error"); return()
      }

      ps$message <- "Syncing edits and applying clean()..."
      dbg("Syncing log_df back to phr object...")
      err_sync <- tryCatch({ hh_obj$cleaning_log$log_df <- edited; NULL },
                           error = function(e) conditionMessage(e))
      if (!is.null(err_sync)) {
        dbg("ERROR syncing:", err_sync)
        showNotification(paste("Sync error:", err_sync), type = "error", duration = 10); return()
      }
      dbg("Sync OK. Calling clean()...")

      err_clean <- tryCatch({ hh_obj$clean(); NULL }, error = function(e) conditionMessage(e))
      if (!is.null(err_clean)) {
        dbg("ERROR in clean():", err_clean)
        ps$message <- paste("clean() failed:", err_clean)
        showNotification(paste("clean() error:", err_clean), type = "error", duration = 10); return()
      }

      clean_df <- tryCatch(hh_obj$get_data("clean"), error = function(e) NULL)
      dbg("clean() OK — nrow(clean):", if (!is.null(clean_df)) nrow(clean_df) else "NULL")

      ps$cleaned <- TRUE
      ps$message <- "Data cleaned. Proceed to Quality Checks."
      iphra_set_checkbox_status("cleaning", "main_cleaning_complete", TRUE, session)
      iphra_set_unsaved_changes(TRUE, session)
      showNotification(tagList(icon("check-circle"), " Data cleaned successfully!"),
                       type = "message", duration = 4)
    })

    # ── Import edited log ─────────────────────────────────────────────────────
    observeEvent(input$import_log, {
      req(input$import_log)
      path <- input$import_log$datapath
      dbg("=== Import edited log ===")
      imported <- tryCatch(openxlsx::read.xlsx(path), error = function(e) {
        dbg("ERROR reading xlsx:", conditionMessage(e))
        showNotification(paste("Could not read file:", conditionMessage(e)), type = "error", duration = 8)
        NULL
      })
      if (is.null(imported)) return()

      required_cols <- c("uuid", "question.name", "issue", "old.value")
      missing <- setdiff(required_cols, names(imported))
      if (length(missing) > 0) {
        msg <- paste("Missing columns:", paste(missing, collapse = ", "))
        dbg("FAIL:", msg)
        showNotification(msg, type = "error", duration = 8)
        return()
      }

      if (!"new.value" %in% names(imported)) imported$new.value <- NA_character_
      if (!"changed"   %in% names(imported)) imported$changed   <- ""
      if (!"feedback"  %in% names(imported)) imported$feedback  <- ""

      log_data(imported)
      ps$log_generated <- TRUE
      dbg("Import OK —", nrow(imported), "rows.")
      showNotification(paste("Log imported:", nrow(imported), "rows. Review and click '2. Apply Cleaning'."),
                       type = "message", duration = 5)
    })

    # ── Export ────────────────────────────────────────────────────────────────
    output$export_log <- downloadHandler(
      filename = function() paste0("cleaning_log_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content  = function(file) {
        current <- log_data()
        if (is.null(current)) {
          showNotification("No log to export.", type = "warning"); return()
        }
        openxlsx::write.xlsx(current, file)
      }
    )

    # ── Checkbox ──────────────────────────────────────────────────────────────
    observeEvent(input$log_complete, {
      iphra_try({
        iphra_set_checkbox_status("cleaning", "main_cleaning_complete",
                                  isTRUE(input$log_complete), session)
      }, on_error = "warn", origin = "Cleaning: Checkbox")
    })

  })
}
