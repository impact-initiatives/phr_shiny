#' data_validation UI Function
#' @param id Internal parameter for {shiny}.
#' @noRd
mod_data_validation_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(),

    # ── Header ────────────────────────────────────────────────────────────────
    fluidRow(
      column(
        width = 12,
        wellPanel(
          style = "background-color: #f0f4f8; padding: 12px 20px;",
          h4("Data Validation", style = "margin-top: 0;"),
          tags$p(
            style = "color: #555; font-size: 0.9em; margin-bottom: 10px;",
            "Three steps run on validation:",
            tags$ol(
              tags$li(tags$strong("validate()"), " — integrity on raw data: UUID exists & unique, required columns present."),
              tags$li(tags$strong("standardize()"), " — applies variable & value maps and computes composite indicators."),
              tags$li(tags$strong("data_diagnose()"), " — schema coverage on the ", tags$em("standardized"), " data, so composite variables are already present and not falsely flagged as missing.")
            )
          ),
          div(
            style = "display:flex; align-items:center; gap:20px;",
            actionButton(ns("run_validation"), tagList(icon("search"), " Run Validation"),
                         class = "btn-primary"),
            checkboxInput(ns("validation_complete"),
                          "Validation reviewed — ready to proceed to cleaning",
                          value = FALSE, width = "auto")
          ),
          tags$hr(style = "margin:10px 0 8px;"),
          div(
            style = "display:flex; align-items:center; gap:10px; flex-wrap:wrap;",
            tags$span(style = "color:#555; font-size:0.85em; white-space:nowrap;",
                      icon("exchange"), " Mapping backup:"),
            downloadButton(ns("download_mappings"),
                           tagList(icon("download"), " Download Mappings (.xlsx)"),
                           class = "btn-info btn-sm"),
            tags$span(
              style = "margin-left:4px;",
              fileInput(ns("upload_mappings"), label = NULL,
                        accept = ".xlsx",
                        buttonLabel = tagList(icon("upload"), " Restore Mappings"),
                        placeholder = "mapping_backup.xlsx",
                        width = "290px")
            ),
            uiOutput(ns("mapping_upload_status"))
          ),
          div(
            style = "display:flex; align-items:center; gap:8px; margin-top:6px; flex-wrap:wrap;",
            actionButton(ns("apply_schema_defaults"),
                         tagList(icon("magic"), " Auto-fill Value Maps from Schema"),
                         class = "btn-warning btn-sm"),
            tags$span(style = "color:#888; font-size:0.8em;",
                      "Fills value maps from phr built-in schema defaults — skips already-mapped values."),
            uiOutput(ns("schema_defaults_status"))
          )
        )
      )
    ),

    br(),

    # ── No data guard ─────────────────────────────────────────────────────────
    uiOutput(ns("no_data_msg")),

    # ── Mandatory file requirements (per selected sectors) ────────────────────
    uiOutput(ns("requirements_status")),

    # ── Critical analysis variables (sector schema var_name check) ────────────
    uiOutput(ns("critical_vars_section")),

    # ── Integrity + Coverage ──────────────────────────────────────────────────
    fluidRow(
      column(
        width = 6,
        h5(icon("shield"), " Integrity Check  (validate)"),
        tags$p(style = "color:#666; font-size:0.85em;",
               "UUID, required columns, map consistency."),
        uiOutput(ns("integrity_banner"))
      ),
      column(
        width = 6,
        h5(icon("table"), " Schema Coverage  (data_diagnose)"),
        tags$p(style = "color:#666; font-size:0.85em;",
               "How many expected variables were matched."),
        uiOutput(ns("coverage_cards"))
      )
    ),

    br(),

    # ── Action guidance ───────────────────────────────────────────────────────
    fluidRow(
      column(width = 12, uiOutput(ns("action_guidance")))
    ),

    br(),

    # ── Diagnostic table ──────────────────────────────────────────────────────
    fluidRow(
      column(
        width = 12,
        h5(icon("list"), " Schema Diagnostic — Column Mapping"),
        tags$p(style = "color:#666; font-size:0.85em;",
               tags$strong(style = "color:#2a7a2a;", "Green"), " = matched OK.  ",
               tags$strong(style = "color:#856404;", "Yellow"), " = value not mapped.  ",
               tags$strong(style = "color:#c0392b;", "Red"), " = variable not mapped / type error."),
        div(style = "margin-bottom:8px;",
            checkboxInput(ns("show_issues_only"), "Show issues only", value = FALSE)),
        DT::DTOutput(ns("diag_table"))
      )
    ),

    br(),

    # ── Kobo upload (optional reference) ─────────────────────────────────────
    fluidRow(
      column(
        width = 12,
        tags$div(
          style = "display:flex; align-items:center; gap:12px; padding:6px 14px;
                   background:#f8f9fa; border-left:3px solid #17a2b8;
                   border-radius:3px; margin-bottom:4px;",
          tags$span(style = "color:#17a2b8; white-space:nowrap; font-size:0.88em;",
                    icon("file-excel-o"), tags$strong(" Kobo tool"),
                    tags$span(style = "color:#999; font-weight:normal;", " — optional")),
          tags$span(style = "color:#666; font-size:0.82em; white-space:nowrap;",
                    "Upload to see available variable names and coded values when fixing mappings."),
          tags$div(
            style = "flex:0 0 auto; margin-left:auto;",
            fileInput(ns("kobo_file"), label = NULL,
                      accept = c(".xlsx", ".xls"),
                      placeholder = "questionnaire.xlsx",
                      buttonLabel = "Upload", width = "200px")
          ),
          tags$div(style = "font-size:0.82em; min-width:160px;",
                   uiOutput(ns("kobo_status")))
        )
      )
    ),

    br(),

    # ── Inline fix section ────────────────────────────────────────────────────
    uiOutput(ns("fix_section")),

    br(), br(),
    tags$hr(),

    # ── Debug section (bottom) ────────────────────────────────────────────────
    fluidRow(
      column(
        width = 12,
        tags$details(
          tags$summary(
            style = "cursor:pointer; font-weight:bold; color:#666; font-size:0.9em; margin-bottom:8px;",
            icon("bug"), " Debug — phr Objects & Maps"
          ),

          br(),

          h6("Object Classes & Dimensions"),
          verbatimTextOutput(ns("object_classes")),

          br(),

          fluidRow(
            column(
              width = 6,
              h6("Variable Map  (role → your column)"),
              DT::DTOutput(ns("variable_map_table"))
            ),
            column(
              width = 6,
              h6("Value Map  (role → canonical → your codes)"),
              DT::DTOutput(ns("value_map_table"))
            )
          ),

          br(),

          h6("Linked Datasets"),
          verbatimTextOutput(ns("linked_info"))
        )
      )
    ),

    br()
  )
}


#' data_validation Server Function
#' @noRd
mod_data_validation_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Local state ───────────────────────────────────────────────────────────
    val <- reactiveValues(
      done       = FALSE,
      int_passed = NULL,   # TRUE/FALSE from validate()
      int_msg    = NULL,   # error/warning text
      diag_df    = NULL    # data.frame from data_diagnose()
    )

    # ── Helpers ───────────────────────────────────────────────────────────────
    hh <- reactive({ iphra_get_modules(session)$household_data })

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

    # ── No data guard ─────────────────────────────────────────────────────────
    output$no_data_msg <- renderUI({
      if (is.null(hh())) {
        tags$div(
          style = "padding:14px 18px; background:#fff3cd; border-radius:4px; margin-bottom:12px;",
          icon("exclamation-triangle"),
          " No data imported yet. Go to ", tags$strong("Data Import"), " first."
        )
      }
    })

    # ── Mandatory file requirements status ────────────────────────────────────
    # Defines which linked datasets are required (hard block) or optional
    # (informational warning) for each sector.
    .sector_requirements <- function(sectors, hh_obj) {
      mandatory <- list()   # name → TRUE/FALSE (present?)
      optional  <- list()

      if (any(c("nutrition", "muac") %in% sectors))
        mandatory[["Nutrition / MUAC loop"]] <- !is.null(hh_obj$linked_objects[["nutrition"]])

      if ("mortality" %in% sectors)
        mandatory[["Deaths roster (mortality loop)"]] <- !is.null(hh_obj$linked_objects[["deaths"]])

      if ("health" %in% sectors)
        optional[["Health individual loop"]] <- !is.null(hh_obj$linked_objects[["health"]])

      if ("wash" %in% sectors)
        optional[["Water containers loop"]] <- !is.null(hh_obj$linked_objects[["water_containers"]])

      list(mandatory = mandatory, optional = optional)
    }

    output$requirements_status <- renderUI({
      obj     <- hh()
      if (is.null(obj)) return(NULL)
      sectors <- iphra_get_modules(session)$selected_sectors %||% character(0)
      if (length(sectors) == 0) return(NULL)

      reqs    <- .sector_requirements(sectors, obj)
      missing <- if (length(reqs$mandatory) > 0) names(reqs$mandatory)[!unlist(reqs$mandatory)] else character(0)
      warned  <- if (length(reqs$optional)  > 0) names(reqs$optional)[!unlist(reqs$optional)]   else character(0)

      if (length(missing) == 0 && length(warned) == 0) return(NULL)

      tagList(
        if (length(missing) > 0)
          tags$div(
            style = "padding:10px 14px; background:#f8d7da; border-radius:4px; margin-bottom:8px;",
            icon("times-circle"),
            tags$strong(" Validation blocked — missing required data:"),
            tags$ul(style = "margin:6px 0 0 0;",
              lapply(missing, function(nm) tags$li(nm))),
            tags$small(style = "color:#555;",
              "Go to ", tags$strong("Data Import"), " and upload the missing file(s).")
          ),
        if (length(warned) > 0)
          tags$div(
            style = "padding:8px 14px; background:#fff3cd; border-radius:4px; margin-bottom:8px; font-size:0.9em;",
            icon("info-circle"),
            " Optional data not loaded:",
            tags$ul(style = "margin:4px 0 0 0;",
              lapply(warned, function(nm) tags$li(nm)))
          ),
        br()
      )
    })

    # ── Critical analysis variable helpers ────────────────────────────────────

    .sector_template_map <- c(
      fsl          = "analysis_schema_quant_data_analysis_fsl_template.xlsx",
      wash         = "analysis_schema_quant_data_analysis_wash_template.xlsx",
      health       = "analysis_schema_quant_data_analysis_health_template.xlsx",
      mortality    = "analysis_schema_quant_data_analysis_mortality_template.xlsx",
      nutrition    = "analysis_schema_quant_data_analysis_nutrition_template.xlsx",
      muac         = "analysis_schema_quant_data_analysis_nutrition_template.xlsx",
      demographics = "analysis_schema_quant_data_analysis_demographics_template.xlsx"
    )

    # critical_vars_df: gated on val$done so standardize() has already run.
    # Checks whether each analysis schema var_name is present and non-NA in the
    # standardized data. These are derived/composite variables (e.g. improved_water_yn,
    # fsl_fcs_score) that only exist after standardize() — they are NOT in diag_df,
    # which checks a different (input column) schema.
    critical_vars_df <- reactive({
      fix_saved()
      req(val$done)
      obj     <- hh()
      if (is.null(obj)) return(NULL)
      sectors <- iphra_get_modules(session)$selected_sectors %||% character(0)
      if (length(sectors) == 0) return(NULL)

      std_data <- tryCatch(obj$get_data("standardized"), error = function(e) NULL)

      # Collect critical var_names from the analysis schemas
      schema_rows    <- list()
      seen_templates <- character(0)

      for (sector in sectors) {
        tmpl <- .sector_template_map[sector]
        if (is.na(tmpl) || tmpl %in% seen_templates) next
        seen_templates <- c(seen_templates, tmpl)

        path <- system.file("resources", tmpl, package = "phr")
        if (!nzchar(path) || !file.exists(path)) next

        schema_df <- tryCatch(
          as.data.frame(readxl::read_excel(path)),
          error = function(e) NULL
        )
        if (is.null(schema_df) || !"var_name" %in% names(schema_df)) next

        var_names <- unique(na.omit(schema_df$var_name))
        for (vn in var_names) {
          ind_name <- if ("indicator_name" %in% names(schema_df)) {
            idx <- which(!is.na(schema_df$var_name) & schema_df$var_name == vn)
            as.character(schema_df$indicator_name[idx[1]])
          } else vn
          schema_rows[[length(schema_rows) + 1]] <- data.frame(
            sector = sector, indicator_name = ind_name, var_name = vn,
            stringsAsFactors = FALSE
          )
        }
      }

      if (length(schema_rows) == 0) return(NULL)
      schema_tbl <- unique(do.call(rbind, schema_rows))

      # Check each var against the standardized data
      if (is.null(std_data)) {
        schema_tbl$issue <- "standardize() did not produce output"
        return(schema_tbl)
      }

      schema_tbl$issue <- sapply(schema_tbl$var_name, function(vn) {
        if (!vn %in% names(std_data))        return("absent from standardized data")
        if (all(is.na(std_data[[vn]])))      return("column present but all NA")
        ""
      })

      out <- schema_tbl[nzchar(schema_tbl$issue), , drop = FALSE]
      if (nrow(out) == 0) return(NULL)
      out
    })

    output$critical_vars_section <- renderUI({
      if (!val$done) return(NULL)
      sectors <- iphra_get_modules(session)$selected_sectors %||% character(0)
      if (length(sectors) == 0) return(NULL)

      df <- critical_vars_df()

      if (is.null(df) || nrow(df) == 0) {
        return(tagList(
          tags$div(
            style = "padding:8px 14px; background:#d4edda; border-radius:4px; margin-bottom:12px; font-size:0.9em;",
            icon("check-circle"),
            tags$strong(" All critical analysis variables are covered.")
          ),
          br()
        ))
      }

      n <- nrow(df)
      tagList(
        tags$div(
          style = "border:2px solid #dc3545; border-radius:6px; padding:16px; background:#fff8f8; margin-bottom:16px;",
          h5(
            icon("exclamation-triangle"),
            " Critical Analysis Variables — Not Computed",
            tags$small(
              style = "color:#666; font-weight:normal; font-size:0.85em;",
              paste0(" (", n, " indicator", if (n > 1) "s" else "", " missing from standardized output)")
            ),
            style = "margin-top:0; color:#dc3545;"
          ),
          tags$p(
            style = "color:#555; font-size:0.87em; margin-bottom:6px;",
            "These indicators are required by the analysis schema for your selected sectors ",
            "but are absent or all-NA in the standardized data. ",
            "This can mean the variable itself is not mapped, or that the source variables ",
            "used to compute it are missing."
          ),
          tags$p(
            style = "color:#555; font-size:0.87em; margin-bottom:10px;",
            "Fix the upstream mappings in the ",
            tags$strong("Fix Mappings Inline"), " section below (Unmapped Variables table), ",
            "then click ", tags$strong("Run Validation"), " again."
          ),
          DT::DTOutput(ns("critical_var_fix_table")),
          br()
        ),
        br()
      )
    })

    output$critical_var_fix_table <- DT::renderDT({
      df <- critical_vars_df()
      req(!is.null(df))

      display_df <- df[, c("sector", "indicator_name", "var_name", "issue"), drop = FALSE]

      DT::datatable(
        display_df,
        options  = list(pageLength = 20, dom = "ftp", scrollX = TRUE),
        rownames = FALSE, selection = "none"
      ) |>
        DT::formatStyle(
          "issue",
          backgroundColor = "#f8d7da",
          color           = "#721c24"
        )
    })

    # ── Run Validation ────────────────────────────────────────────────────────
    observeEvent(input$run_validation, {
      iphra_try({

        obj <- hh()
        iphra_assert(!is.null(obj),
                     "No data in session. Import data first.")

        # ── Mandatory data check ───────────────────────────────────────────────
        sectors <- iphra_get_modules(session)$selected_sectors %||% character(0)
        reqs    <- .sector_requirements(sectors, obj)
        missing <- if (length(reqs$mandatory) > 0) names(reqs$mandatory)[!unlist(reqs$mandatory)] else character(0)
        if (length(missing) > 0) {
          msg <- paste0("Cannot run validation — missing required data file(s):\n",
                        paste0("  • ", missing, collapse = "\n"),
                        "\n\nGo to Data Import and upload the missing file(s).")
          showNotification(msg, type = "error", duration = 12)
          iphra_message(msg, origin = "Data Validation: Requirements check")
          return()
        }

        val$done       <- FALSE
        val$int_passed <- NULL
        val$int_msg    <- NULL
        val$diag_df    <- NULL

        # ── Pre-step: auto-fill value_map gaps from data ───────────────────────
        # Runs before every validation regardless of how mappings arrived
        # (manual save, upload, project load). Only fills gaps — never
        # overwrites values the user set explicitly.
        {
          datasets <- c(list(household = obj), obj$linked_objects %||% list())
          phr_base <- system.file("resources", package = "phr")
          n_auto   <- 0L
          for (ds_name in names(datasets)) {
            sf <- .schema_file_map[[ds_name]]
            if (is.null(sf)) next
            sp <- file.path(phr_base, sf)
            if (!file.exists(sp)) next
            sdf <- tryCatch(as.data.frame(readxl::read_excel(sp)), error = function(e) NULL)
            if (is.null(sdf)) next
            if (!all(c("variable", "value", "allowed") %in% names(sdf))) next
            target   <- datasets[[ds_name]]
            raw_data <- tryCatch(target$get_data("raw"), error = function(e) NULL)
            if (is.null(raw_data)) next
            vmap <- tryCatch(target$variable_map, error = function(e) list())
            for (role in names(vmap)) {
              col <- as.character(vmap[[role]] %||% "")
              if (!nzchar(col) || !col %in% names(raw_data)) next
              data_vals <- unique(na.omit(as.character(raw_data[[col]])))
              if (length(data_vals) == 0) next
              role_rows <- sdf[
                !is.na(sdf$variable) &
                trimws(as.character(sdf$variable)) == role &
                !is.na(sdf$value) &
                nzchar(trimws(as.character(sdf$value))) &
                !is.na(sdf$allowed) &
                nzchar(trimws(as.character(sdf$allowed))), ,
                drop = FALSE
              ]
              if (nrow(role_rows) == 0) next
              for (j in seq_len(nrow(role_rows))) {
                cv <- trimws(as.character(role_rows$value[j]))
                existing <- tryCatch(target$value_map[[role]][[cv]], error = function(e) NULL)
                if (!is.null(existing) && length(existing) > 0) next
                codes <- trimws(strsplit(trimws(as.character(role_rows$allowed[j])), ",")[[1]])
                codes <- codes[nzchar(codes)]
                if (any(data_vals %in% codes)) {
                  if (is.null(target$value_map[[role]])) target$value_map[[role]] <- list()
                  target$value_map[[role]][[cv]] <- codes
                  n_auto <- n_auto + 1L
                }
              }
            }
          }
          if (n_auto > 0)
            iphra_message(
              paste0("Auto-filled ", n_auto, " value mapping(s) from data before validation."),
              origin = "Data Validation: Run"
            )
        }

        # 1. validate() — integrity check on raw data (UUID, required columns)
        passed <- tryCatch({
          obj$validate()
          TRUE
        }, error = function(e) {
          val$int_msg <- conditionMessage(e)
          FALSE
        }, warning = function(w) {
          val$int_msg <- conditionMessage(w)
          TRUE
        })
        val$int_passed <- passed

        # 2. standardize() — build composite indicators so data_diagnose()
        #    does not flag derived variables as missing.
        #    Run without notification suppression so any indicator failure
        #    (e.g. add_fcs error) appears as a visible warning notification.
        std_err <- tryCatch({
          obj$standardize()
          NULL
        }, error = function(e) conditionMessage(e))

        if (!is.null(std_err)) {
          iphra_message(paste("standardize() error:", std_err), origin = "Data Validation")
          val$diag_df <- NULL
          val$done    <- TRUE
          return()
        }

        iphra_message("standardize() OK — running data_diagnose() on standardized data.",
                      origin = "Data Validation")

        # 3. data_diagnose() — schema coverage on standardized stage
        diag <- tryCatch({
          obj$data_diagnose(stage = "standardized")
        }, error = function(e) {
          iphra_message(paste("data_diagnose() failed:", conditionMessage(e)),
                        origin = "Validation")
          NULL
        })
        val$diag_df <- diag
        val$done    <- TRUE

        iphra_message(
          paste("Validation done. Integrity:", if (passed) "PASSED" else "FAILED"),
          origin = "Data Validation"
        )

      }, on_error = "warn", origin = "Data Validation: Run")
    })

    # ── Integrity banner ──────────────────────────────────────────────────────
    output$integrity_banner <- renderUI({
      if (!val$done) return(.not_run_yet())

      if (isTRUE(val$int_passed)) {
        bg <- "#d4edda"; ico <- icon("check-circle"); lbl <- "Passed"
      } else {
        bg <- "#f8d7da"; ico <- icon("times-circle"); lbl <- "Failed"
      }

      tags$div(
        style = paste0("padding:10px 14px; background:", bg, "; border-radius:4px;"),
        ico, tags$strong(paste0(" ", lbl)),
        if (!is.null(val$int_msg))
          tags$div(style = "margin-top:6px; font-size:0.85em; color:#555;", val$int_msg)
      )
    })

    # ── Coverage cards ────────────────────────────────────────────────────────
    output$coverage_cards <- renderUI({
      if (!val$done || is.null(val$diag_df)) return(.not_run_yet())

      df           <- val$diag_df
      n_total      <- length(unique(df$required_variable))
      n_ok         <- length(unique(df$required_variable[df$issues == "ok"]))
      n_var_unmap  <- length(unique(df$required_variable[
        grepl("variable not mapped|mapped variable not in dataset", df$issues)]))
      n_val_unmap  <- length(unique(df$required_variable[
        grepl("value not mapped|mapped values not in dataset", df$issues)]))
      n_type_err   <- length(unique(df$required_variable[
        grepl("coercible", df$issues)]))

      card <- function(value, label, color) {
        tags$span(
          style = paste0("display:inline-block; text-align:center; padding:8px 16px;",
                         " margin-right:8px; border-radius:5px; background:", color, ";"),
          tags$div(style = "font-size:1.5em; font-weight:bold;", value),
          tags$div(style = "font-size:0.78em; color:#555;", label)
        )
      }

      tags$div(
        card(n_total,     "Expected",       "#e9ecef"),
        card(n_ok,        "Matched OK",     "#d4edda"),
        card(n_var_unmap, "Var unmapped",   if (n_var_unmap > 0) "#f8d7da" else "#d4edda"),
        card(n_val_unmap, "Val unmapped",   if (n_val_unmap > 0) "#fff3cd" else "#d4edda"),
        card(n_type_err,  "Type errors",    if (n_type_err  > 0) "#fff3cd" else "#d4edda")
      )
    })

    # ── Action guidance ───────────────────────────────────────────────────────
    output$action_guidance <- renderUI({
      if (!val$done) return(NULL)

      df   <- val$diag_df
      msgs <- list()

      if (!isTRUE(val$int_passed)) {
        msgs <- c(msgs, list(.guidance_box("#f8d7da", "times-circle",
          "Fix the file:",
          list("Check UUID column — no duplicates or empty values.",
               "Ensure required columns are present.",
               "Re-upload in Data Import and import again."))))
      }

      if (!is.null(df)) {
        if (any(grepl("variable not mapped|not in dataset", df$issues)))
          msgs <- c(msgs, list(.guidance_box("#fff3cd", "wrench",
            "Fix column mapping:",
            list("Some expected variables could not be matched to your columns.",
                 "Go to Settings → Repair Variable and Value Maps and map each missing variable.",
                 "Then click Run Validation again."))))

        if (any(grepl("value not mapped|mapped values not in dataset", df$issues)))
          msgs <- c(msgs, list(.guidance_box("#fff3cd", "wrench",
            "Fix value mapping:",
            list("Some expected coded values were not found in your data.",
                 "Go to Settings → Repair Variable and Value Maps and map each missing value.",
                 "Then click Run Validation again."))))

        if (any(grepl("coercible", df$issues)))
          msgs <- c(msgs, list(.guidance_box("#fff3cd", "exclamation-triangle",
            "Fix column types:",
            list("One or more columns cannot be converted to the required type.",
                 "Check those columns in your file, correct values, and re-upload."))))

        if (!any(grepl("not mapped|not in dataset|coercible", df$issues)) &&
            isTRUE(val$int_passed))
          msgs <- c(msgs, list(.guidance_box("#d4edda", "check-circle",
            "All checks passed.",
            list("Tick the checkbox above and proceed to the Data Cleaning tab."))))
      }

      if (length(msgs) == 0) return(NULL)
      tagList(msgs)
    })

    # ── Diagnostic table ──────────────────────────────────────────────────────
    output$diag_table <- DT::renderDT({
      req(val$done, !is.null(val$diag_df))
      df <- val$diag_df

      if (isTRUE(input$show_issues_only))
        df <- df[df$issues != "ok", , drop = FALSE]

      df$.color <- ifelse(
        df$issues == "ok", "ok",
        ifelse(grepl("value not mapped|mapped values not in dataset", df$issues),
               "yellow", "red")
      )

      col_idx <- which(names(df) == ".color") - 1L  # 0-based, for columnDefs

      DT::datatable(
        df,
        options  = list(
          scrollX = TRUE, pageLength = 20, dom = "ftip",
          columnDefs = list(list(visible = FALSE, targets = col_idx))
        ),
        rownames = FALSE, selection = "none"
      ) |>
        DT::formatStyle("issues",
          valueColumns = ".color",
          backgroundColor = DT::styleEqual(
            c("ok", "yellow", "red"),
            c("#d4edda", "#fff3cd", "#f8d7da")
          )
        ) |>
        DT::formatStyle("safely_coercible",
          backgroundColor = DT::styleEqual(c(TRUE, FALSE),
                                           c("transparent", "#fff3cd")))
    })

    # ── Validation complete checkbox ───────────────────────────────────────────
    observeEvent(input$validation_complete, {
      iphra_try({
        iphra_set_checkbox_status("data", "validation_complete",
                                  isTRUE(input$validation_complete), session)
      }, on_error = "warn", origin = "Data Validation: Checkbox")
    })

    # ────────────────────────────────────────────────────────────────────────────
    # KOBO UPLOAD (in-tab, optional reference)
    # ────────────────────────────────────────────────────────────────────────────

    kobo_info <- reactiveVal(NULL)

    observeEvent(input$kobo_file, {
      iphra_try({
        path   <- input$kobo_file$datapath
        sheets <- readxl::excel_sheets(path)
        sl     <- tolower(trimws(sheets))

        survey_guesses  <- c("survey", "questionnaire", "questionaire",
                             "enquête", "enquete", "form")
        choices_guesses <- c("choices", "choice", "choix", "liste")

        si <- which(sl %in% survey_guesses)[1]
        ci <- which(sl %in% choices_guesses)[1]

        if (is.na(si)) {
          showNotification(
            paste("Could not find a survey sheet. Sheets:", paste(sheets, collapse = ", ")),
            type = "warning", duration = 8)
          return()
        }

        survey_df  <- as.data.frame(readxl::read_excel(path, sheet = sheets[si]))
        choices_df <- if (!is.na(ci))
          as.data.frame(readxl::read_excel(path, sheet = sheets[ci])) else NULL

        iphra_set_module("kobo_survey",  survey_df,  session)
        iphra_set_module("kobo_choices", choices_df, session)

        kobo_info(list(
          survey_sheet  = sheets[si],
          choices_sheet = if (!is.na(ci)) sheets[ci] else NA_character_,
          n_vars        = nrow(survey_df),
          n_choices     = if (!is.null(choices_df)) nrow(choices_df) else 0L
        ))
      }, on_error = "warn", origin = "Kobo Upload")
    })

    output$kobo_status <- renderUI({
      info <- kobo_info()
      if (is.null(info))
        return(tags$span(style = "color:#999;", "No file uploaded."))
      tagList(
        tags$span(style = "color:#2a7a2a;", icon("check-circle"),
                  paste0(" ", info$survey_sheet, " (", info$n_vars, " vars)")),
        if (!is.na(info$choices_sheet))
          tagList(tags$br(),
                  tags$span(style = "color:#2a7a2a;", icon("check-circle"),
                            paste0(" ", info$choices_sheet, " (", info$n_choices, " choices)")))
      )
    })

    # ────────────────────────────────────────────────────────────────────────────
    # INLINE FIX SECTION
    # ────────────────────────────────────────────────────────────────────────────

    # Incremented after saving to force reactive refresh of fix tables
    fix_saved <- reactiveVal(0L)
    mapping_upload_status  <- reactiveVal(NULL)
    schema_defaults_status <- reactiveVal(NULL)

    # ── Actual data columns (for variable mapping dropdown) ───────────────────
    data_cols <- reactive({
      fix_saved()
      obj <- iphra_get_modules(session)$household_data
      if (is.null(obj)) return(character(0))
      raw <- tryCatch(obj$get_data("raw"), error = function(e) NULL)
      if (is.null(raw)) return(character(0))
      sort(names(raw))
    })

    # ── Kobo data from session (reference only) ───────────────────────────────
    # kobo_info() is the reactive trigger — session$userData is not reactive by itself
    kobo_survey_df <- reactive({
      kobo_info()
      iphra_get_modules(session)$kobo_survey
    })

    kobo_choices_df <- reactive({
      kobo_info()
      iphra_get_modules(session)$kobo_choices
    })

    # Helper: get Kobo choice names for a given variable role
    choices_for_role <- function(role, kobo_survey, kobo_choices, hh_obj) {
      if (is.null(kobo_survey) || is.null(kobo_choices)) return(character(0))
      # find the column name mapped to this role
      col_name <- hh_obj$variable_map[[role]]
      if (is.null(col_name) || is.na(col_name)) col_name <- role
      # find the row in survey for this variable
      row <- kobo_survey[tolower(trimws(kobo_survey$name)) == tolower(trimws(col_name)), ]
      if (nrow(row) == 0) return(character(0))
      # extract list_name from type column  (e.g. "select_one water_list")
      type_val <- as.character(row$type[1])
      list_name <- trimws(gsub("select_one|select_multiple", "", type_val, ignore.case = TRUE))
      if (!nzchar(list_name)) return(character(0))
      # filter choices
      if (!"list_name" %in% names(kobo_choices)) return(character(0))
      ch <- kobo_choices[tolower(trimws(kobo_choices$list_name)) == tolower(list_name), ]
      if (nrow(ch) == 0) return(character(0))
      nm_col  <- if ("name"  %in% names(ch)) "name"  else names(ch)[1]
      lbl_col <- if ("label" %in% names(ch)) "label" else nm_col
      paste0(ch[[nm_col]], " (", ch[[lbl_col]], ")")
    }

    # ── Build fix tables ──────────────────────────────────────────────────────

    # Unmapped variable roles
    unmapped_var_df <- reactive({
      fix_saved()
      req(val$done, !is.null(val$diag_df))
      df <- val$diag_df
      roles <- unique(df$required_variable[
        grepl("variable not mapped|mapped variable not in dataset", df$issues)
      ])
      if (length(roles) == 0) return(NULL)
      obj <- iphra_get_modules(session)$household_data
      req(!is.null(obj))
      sch   <- obj$variable_schema
      types <- if (!is.null(sch)) sch$types %||% list() else list()
      data.frame(
        role          = roles,
        required_type = sapply(roles, function(r) types[[r]] %||% ""),
        map_to        = sapply(roles, function(r) obj$variable_map[[r]] %||% ""),
        stringsAsFactors = FALSE
      )
    })

    # Unmapped value roles/canonical pairs
    unmapped_val_df <- reactive({
      fix_saved()
      req(val$done, !is.null(val$diag_df))
      df <- val$diag_df
      sub <- df[grepl("value not mapped|mapped values not in dataset", df$issues), ]
      if (nrow(sub) == 0) return(NULL)
      obj <- iphra_get_modules(session)$household_data
      req(!is.null(obj))
      data.frame(
        role            = sub$required_variable,
        canonical_value = sub$required_value,
        mapped_values   = sapply(seq_len(nrow(sub)), function(i) {
          r  <- sub$required_variable[i]
          cv <- sub$required_value[i]
          v  <- obj$value_map[[r]][[cv]]
          if (is.null(v)) "" else paste(v, collapse = ", ")
        }),
        stringsAsFactors = FALSE
      )
    })

    # ── Render fix section UI ─────────────────────────────────────────────────
    output$fix_section <- renderUI({
      req(val$done)
      has_var_issues <- !is.null(unmapped_var_df())
      has_val_issues <- !is.null(unmapped_val_df())
      if (!has_var_issues && !has_val_issues) return(NULL)

      has_kobo_survey  <- !is.null(kobo_survey_df())
      has_kobo_choices <- !is.null(kobo_choices_df())

      tagList(
        tags$div(
          style = "border:1px solid #dee2e6; border-radius:6px; padding:16px; background:#fafafa;",
          h5(icon("wrench"), " Fix Mappings Inline",
             style = "margin-top:0; color:#495057;"),

          if (!has_kobo_survey)
            tags$div(
              style = "padding:8px 12px; background:#e8f4f8; border-radius:4px; margin-bottom:12px; font-size:0.85em;",
              icon("info-circle"),
              " Tip: upload the Kobo tool on the ", tags$strong("Data Import"),
              " tab to see a variable-name reference alongside the mapping table."
            ),

          # ── Variable mapping fix ──────────────────────────────────────────
          if (has_var_issues) tagList(
            h6(icon("columns"), " Unmapped Variables",
               tags$small(style = "color:#666; font-weight:normal;",
                          " — pick the matching column from your data file")),
            div(
              style = "margin-bottom:6px;",
              textInput(ns("var_fix_search"), label = NULL,
                        placeholder = "Search role or column...",
                        width = "260px"),
              tags$p(style = "color:#999; font-size:0.78em; margin:2px 0 0;",
                     icon("exclamation-triangle"),
                     " Save mappings before changing the search — unsaved edits will be lost.")
            ),
            fluidRow(
              column(
                width = if (has_kobo_survey) 7L else 12L,
                rhandsontable::rHandsontableOutput(ns("var_fix_table"))
              ),
              if (has_kobo_survey) column(
                width = 5,
                tags$strong("Kobo Survey Reference", style = "font-size:0.85em;"),
                tags$p(style = "color:#666; font-size:0.8em; margin:2px 0 6px;",
                       "Search variable names from your questionnaire."),
                DT::DTOutput(ns("kobo_survey_ref"))
              )
            ),
            br(),
            actionButton(ns("save_var_fix"), tagList(icon("save"), " Save Variable Mappings"),
                         class = "btn-success btn-sm"),
            br(), br()
          ),

          # ── Value mapping fix ─────────────────────────────────────────────
          if (has_val_issues) tagList(
            h6(icon("list-ul"), " Unmapped Values",
               tags$small(style = "color:#666; font-weight:normal;",
                          " — enter comma-separated codes from your data")),
            fluidRow(
              column(
                width = if (has_kobo_choices) 7L else 12L,
                rhandsontable::rHandsontableOutput(ns("val_fix_table"))
              ),
              if (has_kobo_choices) column(
                width = 5,
                tags$strong("Kobo Choices Reference", style = "font-size:0.85em;"),
                tags$p(style = "color:#666; font-size:0.8em; margin:2px 0 6px;",
                       "Search to find codes for a variable."),
                DT::DTOutput(ns("kobo_choices_ref"))
              )
            ),
            br(),
            actionButton(ns("save_val_fix"), tagList(icon("save"), " Save Value Mappings"),
                         class = "btn-success btn-sm")
          ),

          br(),
          tags$p(style = "color:#666; font-size:0.82em; margin-top:8px; margin-bottom:0;",
                 icon("info-circle"),
                 " After saving, click ", tags$strong("Run Validation"), " above to refresh results.")
        )
      )
    })

    # ── Variable fix rhandsontable ────────────────────────────────────────────
    unmapped_var_df_filtered <- reactive({
      df <- unmapped_var_df()
      if (is.null(df)) return(NULL)
      q <- trimws(input$var_fix_search %||% "")
      if (!nzchar(q)) return(df)
      mask <- grepl(q, df$role, ignore.case = TRUE) |
              grepl(q, df$required_type, ignore.case = TRUE) |
              grepl(q, df$map_to, ignore.case = TRUE)
      df[mask, , drop = FALSE]
    })

    output$var_fix_table <- rhandsontable::renderRHandsontable({
      df <- unmapped_var_df_filtered()
      req(!is.null(df))
      dc <- data_cols()

      tbl <- rhandsontable::rhandsontable(
        df, rowHeaders = FALSE, stretchH = "all",
        height = min(400, 80 + nrow(df) * 28)
      ) |>
        rhandsontable::hot_col("role",          readOnly = TRUE) |>
        rhandsontable::hot_col("required_type", readOnly = TRUE)

      if (length(dc) > 0) {
        tbl <- tbl |>
          rhandsontable::hot_col("map_to", type = "dropdown",
                                 source = c("", dc), strict = FALSE)
      }
      tbl
    })

    # ── Kobo survey reference DT ──────────────────────────────────────────────
    output$kobo_survey_ref <- DT::renderDT({
      ks <- kobo_survey_df()
      if (is.null(ks)) {
        df <- data.frame(info = "No Kobo survey loaded", stringsAsFactors = FALSE)
      } else {
        keep <- intersect(c("name", "label", "type"), names(ks))
        df   <- ks[, keep, drop = FALSE]
      }
      DT::datatable(df, options = list(pageLength = 10, scrollY = "320px",
                                       dom = "ftp", scrollX = TRUE),
                    rownames = FALSE, selection = "none")
    })

    # ── Value fix rhandsontable ───────────────────────────────────────────────
    output$val_fix_table <- rhandsontable::renderRHandsontable({
      df <- unmapped_val_df()
      req(!is.null(df))

      rhandsontable::rhandsontable(
        df, rowHeaders = FALSE, stretchH = "all",
        height = min(400, 80 + nrow(df) * 28)
      ) |>
        rhandsontable::hot_col("role",            readOnly = TRUE) |>
        rhandsontable::hot_col("canonical_value", readOnly = TRUE) |>
        rhandsontable::hot_col("mapped_values",   readOnly = FALSE)
    })

    # ── Kobo choices reference DT ─────────────────────────────────────────────
    output$kobo_choices_ref <- DT::renderDT({
      kc <- kobo_choices_df()
      if (is.null(kc)) {
        df <- data.frame(info = "No Kobo choices loaded", stringsAsFactors = FALSE)
      } else {
        keep <- intersect(c("list_name", "name", "label"), names(kc))
        df   <- kc[, keep, drop = FALSE]
      }
      DT::datatable(df, options = list(pageLength = 10, scrollY = "320px",
                                       dom = "ftp", scrollX = TRUE),
                    rownames = FALSE, selection = "none")
    })

    # ── Save variable mappings ────────────────────────────────────────────────
    observeEvent(input$save_var_fix, {
      iphra_try({
        req(!is.null(input$var_fix_table))
        obj <- iphra_get_modules(session)$household_data
        req(!is.null(obj))

        edited <- rhandsontable::hot_to_r(input$var_fix_table)

        # Load raw data + household schema once for auto value-map detection
        raw_data    <- tryCatch(obj$get_data("raw"), error = function(e) NULL)
        phr_base    <- system.file("resources", package = "phr")
        schema_path <- file.path(phr_base, "variable_schema_data_household_template.xlsx")
        schema_df   <- if (file.exists(schema_path))
          tryCatch(as.data.frame(readxl::read_excel(schema_path)), error = function(e) NULL)
        else NULL
        schema_ok <- !is.null(schema_df) &&
                     all(c("variable", "value", "allowed") %in% names(schema_df))

        n_saved    <- 0L
        n_val_auto <- 0L

        for (i in seq_len(nrow(edited))) {
          role    <- trimws(as.character(edited$role[i]))
          new_col <- trimws(edited$map_to[i])
          if (is.na(new_col) || !nzchar(new_col)) next

          old_col <- as.character(obj$variable_map[[role]] %||% "")
          obj$variable_map[[role]] <- new_col
          n_saved <- n_saved + 1L

          # Auto-detect value mappings from the data column:
          # - Column changed  → clear stale entries then fill all canonical values
          # - Same column     → fill only gaps (canonical values not yet mapped)
          # In both cases we cross-reference actual data values against schema
          # allowed codes, so only confirmed codes get set.
          if (!is.null(raw_data) && schema_ok) {
            col_changed <- !identical(old_col, new_col)
            if (col_changed) obj$value_map[[role]] <- list()

            data_vals <- if (new_col %in% names(raw_data))
              unique(na.omit(as.character(raw_data[[new_col]])))
            else character(0)

            if (length(data_vals) > 0) {
              role_rows <- schema_df[
                !is.na(schema_df$variable) &
                trimws(as.character(schema_df$variable)) == role &
                !is.na(schema_df$value) &
                nzchar(trimws(as.character(schema_df$value))) &
                !is.na(schema_df$allowed) &
                nzchar(trimws(as.character(schema_df$allowed))), ,
                drop = FALSE
              ]
              for (j in seq_len(nrow(role_rows))) {
                cv    <- trimws(as.character(role_rows$value[j]))
                # Skip if already explicitly mapped (only applies when column unchanged)
                if (!col_changed) {
                  existing <- obj$value_map[[role]][[cv]]
                  if (!is.null(existing) && length(existing) > 0) next
                }
                codes <- trimws(strsplit(trimws(as.character(role_rows$allowed[j])), ",")[[1]])
                codes <- codes[nzchar(codes)]
                if (any(data_vals %in% codes)) {
                  obj$value_map[[role]][[cv]] <- codes
                  n_val_auto <- n_val_auto + 1L
                }
              }
            }
          }
        }

        fix_saved(fix_saved() + 1L)

        msg <- paste(n_saved, "variable mapping(s) saved.")
        if (n_val_auto > 0)
          msg <- paste0(msg, " Auto-detected ", n_val_auto, " value mapping(s) from data.")
        showNotification(paste(msg, "Click Run Validation to refresh."),
                         type = "message", duration = 5)
        iphra_message(msg, origin = "Data Validation: Fix")

      }, on_error = "warn", origin = "Data Validation: Save Var Fix")
    })

    # ── Save value mappings ───────────────────────────────────────────────────
    observeEvent(input$save_val_fix, {
      iphra_try({
        req(!is.null(input$val_fix_table))
        obj <- iphra_get_modules(session)$household_data
        req(!is.null(obj))

        edited <- rhandsontable::hot_to_r(input$val_fix_table)
        n_saved <- 0L
        for (i in seq_len(nrow(edited))) {
          raw <- trimws(edited$mapped_values[i])
          if (!is.na(raw) && nzchar(raw)) {
            role <- edited$role[i]
            cv   <- edited$canonical_value[i]
            vals <- trimws(strsplit(raw, ",\\s*")[[1]])
            vals <- vals[nzchar(vals)]
            if (length(vals) > 0) {
              if (is.null(obj$value_map[[role]])) obj$value_map[[role]] <- list()
              obj$value_map[[role]][[cv]] <- vals
              n_saved <- n_saved + 1L
            }
          }
        }

        fix_saved(fix_saved() + 1L)

        showNotification(
          paste(n_saved, "value mapping(s) saved. Click Run Validation to refresh."),
          type = "message", duration = 5
        )
        iphra_message(paste(n_saved, "value mappings saved inline."),
                      origin = "Data Validation: Fix")

      }, on_error = "warn", origin = "Data Validation: Save Val Fix")
    })

    # ────────────────────────────────────────────────────────────────────────────
    # MAPPING BACKUP — DOWNLOAD & RESTORE
    # ────────────────────────────────────────────────────────────────────────────

    # Collect variable_map + value_map from hh_obj and every linked dataset
    .all_maps <- function(hh_obj) {
      datasets <- c(list(household = hh_obj), hh_obj$linked_objects)
      var_rows <- list()
      val_rows <- list()
      for (ds_name in names(datasets)) {
        obj <- datasets[[ds_name]]
        vm  <- tryCatch(obj$variable_map, error = function(e) list())
        for (role in names(vm)) {
          col <- vm[[role]]
          if (!is.null(col) && !is.na(col) && nzchar(as.character(col)))
            var_rows[[length(var_rows) + 1]] <- data.frame(
              dataset = ds_name, role = role,
              mapped_column = as.character(col), stringsAsFactors = FALSE)
        }
        vmap <- tryCatch(obj$value_map, error = function(e) list())
        for (role in names(vmap)) {
          for (cv in names(vmap[[role]])) {
            vals <- vmap[[role]][[cv]]
            if (!is.null(vals) && length(vals) > 0)
              val_rows[[length(val_rows) + 1]] <- data.frame(
                dataset = ds_name, role = role, canonical_value = cv,
                mapped_values = paste(vals, collapse = ", "),
                stringsAsFactors = FALSE)
          }
        }
      }
      list(
        variable_map = if (length(var_rows) > 0) do.call(rbind, var_rows)
          else data.frame(dataset = character(0), role = character(0),
                          mapped_column = character(0), stringsAsFactors = FALSE),
        value_map = if (length(val_rows) > 0) do.call(rbind, val_rows)
          else data.frame(dataset = character(0), role = character(0),
                          canonical_value = character(0), mapped_values = character(0),
                          stringsAsFactors = FALSE)
      )
    }

    output$download_mappings <- downloadHandler(
      filename = function() paste0("mapping_backup_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content  = function(file) {
        obj <- hh()
        if (is.null(obj)) {
          showNotification("No data imported yet.", type = "warning"); return()
        }
        maps <- .all_maps(obj)
        tryCatch(
          openxlsx::write.xlsx(maps, file),
          error = function(e)
            showNotification(paste("Export failed:", conditionMessage(e)), type = "error")
        )
        iphra_message("Mapping backup downloaded.", origin = "Data Validation: Mappings")
      }
    )

    output$mapping_upload_status <- renderUI({
      s <- mapping_upload_status()
      if (is.null(s)) return(NULL)
      col <- if (isTRUE(s$ok)) "#2a7a2a" else "#c00"
      tags$span(
        style = paste0("color:", col, "; font-size:0.85em;"),
        if (isTRUE(s$ok)) icon("check-circle") else icon("times-circle"),
        " ", s$msg
      )
    })

    observeEvent(input$upload_mappings, {
      req(input$upload_mappings)
      obj <- hh()
      if (is.null(obj)) {
        showNotification("Import data before restoring mappings.", type = "warning"); return()
      }

      path   <- input$upload_mappings$datapath
      sheets <- tryCatch(readxl::excel_sheets(path), error = function(e) NULL)
      if (is.null(sheets)) {
        mapping_upload_status(list(ok = FALSE, msg = "Could not read the file.")); return()
      }

      datasets <- c(list(household = obj), obj$linked_objects)
      n_var <- 0L
      n_val <- 0L

      if ("variable_map" %in% sheets) {
        var_df <- tryCatch(as.data.frame(readxl::read_excel(path, sheet = "variable_map")),
                           error = function(e) NULL)
        if (!is.null(var_df) &&
            all(c("dataset", "role", "mapped_column") %in% names(var_df))) {
          for (i in seq_len(nrow(var_df))) {
            ds  <- as.character(var_df$dataset[i])
            col <- trimws(as.character(var_df$mapped_column[i]))
            if (is.na(col) || !nzchar(col) || is.null(datasets[[ds]])) next
            datasets[[ds]]$variable_map[[as.character(var_df$role[i])]] <- col
            n_var <- n_var + 1L
          }
        }
      }

      if ("value_map" %in% sheets) {
        val_df <- tryCatch(as.data.frame(readxl::read_excel(path, sheet = "value_map")),
                           error = function(e) NULL)
        if (!is.null(val_df) &&
            all(c("dataset", "role", "canonical_value", "mapped_values") %in% names(val_df))) {
          for (i in seq_len(nrow(val_df))) {
            ds  <- as.character(val_df$dataset[i])
            raw <- trimws(as.character(val_df$mapped_values[i]))
            if (is.na(raw) || !nzchar(raw) || is.null(datasets[[ds]])) next
            role <- as.character(val_df$role[i])
            cv   <- as.character(val_df$canonical_value[i])
            vals <- trimws(strsplit(raw, ",\\s*")[[1]])
            vals <- vals[nzchar(vals)]
            if (length(vals) == 0) next
            if (is.null(datasets[[ds]]$value_map[[role]]))
              datasets[[ds]]$value_map[[role]] <- list()
            datasets[[ds]]$value_map[[role]][[cv]] <- vals
            n_val <- n_val + 1L
          }
        }
      }

      fix_saved(fix_saved() + 1L)
      msg <- paste0(n_var, " variable and ", n_val, " value mapping(s) restored.")
      mapping_upload_status(list(ok = TRUE,
                                 msg = paste0(msg, " Click 'Run Validation' to refresh.")))
      showNotification(paste(msg, "Click 'Run Validation' to refresh."),
                       type = "message", duration = 6)
      iphra_message(msg, origin = "Data Validation: Restore Mappings")
    })

    # ── Schema defaults: dataset name → phr resource file ─────────────────────
    .schema_file_map <- list(
      household        = "variable_schema_data_household_template.xlsx",
      roster           = "variable_schema_data_individual_roster_template.xlsx",
      health           = "variable_schema_data_individual_health_template.xlsx",
      water_containers = "variable_schema_data_water_container_template.xlsx",
      nutrition        = "variable_schema_data_individual_nutrition_template.xlsx",
      women            = "variable_schema_data_individual_maternalhealth_template.xlsx",
      deaths           = "variable_schema_data_individual_death_template.xlsx"
    )

    output$schema_defaults_status <- renderUI({
      s <- schema_defaults_status()
      if (is.null(s)) return(NULL)
      col <- if (isTRUE(s$ok)) "#2a7a2a" else "#c00"
      tags$span(
        style = paste0("color:", col, "; font-size:0.85em;"),
        if (isTRUE(s$ok)) icon("check-circle") else icon("times-circle"),
        " ", s$msg
      )
    })

    observeEvent(input$apply_schema_defaults, {
      obj <- hh()
      if (is.null(obj)) {
        showNotification("Import data first.", type = "warning"); return()
      }

      datasets <- c(list(household = obj), obj$linked_objects)
      phr_base  <- system.file("resources", package = "phr")
      n_filled  <- 0L
      n_skipped <- 0L

      for (ds_name in names(datasets)) {
        schema_file <- .schema_file_map[[ds_name]]
        if (is.null(schema_file)) next
        schema_path <- file.path(phr_base, schema_file)
        if (!file.exists(schema_path)) next

        schema_df <- tryCatch(
          as.data.frame(readxl::read_excel(schema_path)),
          error = function(e) NULL
        )
        if (is.null(schema_df)) next
        if (!all(c("variable", "value", "allowed") %in% names(schema_df))) next

        # Only value-level rows: must have both a canonical value and allowed codes
        rows <- schema_df[
          !is.na(schema_df$value)   & nzchar(trimws(as.character(schema_df$value))) &
          !is.na(schema_df$allowed) & nzchar(trimws(as.character(schema_df$allowed))),
        ]
        if (nrow(rows) == 0) next

        target <- datasets[[ds_name]]

        for (i in seq_len(nrow(rows))) {
          role <- trimws(as.character(rows$variable[i]))
          cv   <- trimws(as.character(rows$value[i]))
          raw  <- trimws(as.character(rows$allowed[i]))

          # Only fill if the variable role is actually mapped to a column
          if (is.null(target$variable_map[[role]]) ||
              !nzchar(as.character(target$variable_map[[role]] %||% ""))) {
            n_skipped <- n_skipped + 1L
            next
          }

          # Don't overwrite existing explicit mappings
          existing <- target$value_map[[role]][[cv]]
          if (!is.null(existing) && length(existing) > 0) {
            n_skipped <- n_skipped + 1L
            next
          }

          codes <- trimws(strsplit(raw, ",")[[1]])
          codes <- codes[nzchar(codes)]
          if (length(codes) == 0) next

          if (is.null(target$value_map[[role]])) target$value_map[[role]] <- list()
          target$value_map[[role]][[cv]] <- codes
          n_filled <- n_filled + 1L
        }
      }

      fix_saved(fix_saved() + 1L)
      msg <- paste0(n_filled, " value mapping(s) filled from schema defaults",
                    if (n_skipped > 0) paste0(" (", n_skipped, " skipped)") else "", ".")
      schema_defaults_status(list(ok = TRUE,
                                  msg = paste0(msg, " Click 'Run Validation'.")))
      showNotification(paste(msg, "Click 'Run Validation' to refresh."),
                       type = "message", duration = 6)
      iphra_message(msg, origin = "Data Validation: Apply Schema Defaults")
    })

    # ────────────────────────────────────────────────────────────────────────────
    # DEBUG SECTION
    # ────────────────────────────────────────────────────────────────────────────

    output$object_classes <- renderPrint({
      req(hh())
      obj     <- hh()
      sectors <- iphra_get_modules(session)$selected_sectors %||% character(0)

      cat("=== Session objects ===\n")
      cat("household_data  :", paste(class(obj), collapse = ", "), "\n")
      cat("selected_sectors:", paste(sectors, collapse = ", "), "\n\n")

      cat("=== HouseholdData ===\n")
      cat("dataset_name :", obj$dataset_name, "\n")
      raw <- obj$get_data("raw")
      cat("nrow (raw)   :", nrow(raw), "\n")
      cat("ncol (raw)   :", ncol(raw), "\n\n")

      cat("=== Linked objects ===\n")
      linked <- obj$linked_objects
      if (length(linked) == 0) {
        cat("(none)\n")
      } else {
        for (nm in names(linked)) {
          lo <- linked[[nm]]
          cat(sprintf("  %-20s: %s  [%d rows]\n",
                      nm, paste(class(lo), collapse = "/"),
                      nrow(lo$get_data("raw"))))
        }
      }
    })

    output$variable_map_table <- DT::renderDT({
      req(hh())
      vm <- hh()$variable_map
      df <- if (length(vm) == 0) {
        data.frame(role = "(none)", mapped_column = "(none)", stringsAsFactors = FALSE)
      } else {
        data.frame(role = names(vm),
                   mapped_column = unlist(vm, use.names = FALSE),
                   stringsAsFactors = FALSE)
      }
      DT::datatable(df, options = list(pageLength = 15, scrollY = "350px", dom = "ftp"),
                    rownames = FALSE, selection = "none")
    })

    output$value_map_table <- DT::renderDT({
      req(hh())
      vmap <- hh()$value_map
      if (length(vmap) == 0) {
        df <- data.frame(role = "(none)", canonical_value = "(none)",
                         mapped_values = "(empty)", stringsAsFactors = FALSE)
      } else {
        rows <- unlist(lapply(names(vmap), function(role) {
          lapply(names(vmap[[role]]), function(cv) {
            data.frame(role = role, canonical_value = cv,
                       mapped_values = paste(vmap[[role]][[cv]], collapse = ", "),
                       stringsAsFactors = FALSE)
          })
        }), recursive = FALSE)
        df <- do.call(rbind, rows)
      }
      DT::datatable(df, options = list(pageLength = 15, scrollY = "350px", dom = "ftp"),
                    rownames = FALSE, selection = "none")
    })

    output$linked_info <- renderPrint({
      req(hh())
      linked <- hh()$linked_objects
      if (length(linked) == 0) { cat("No linked datasets.\n"); return(invisible()) }
      for (nm in names(linked)) {
        lo  <- linked[[nm]]
        raw <- lo$get_data("raw")
        cat(sprintf("--- %s (%s) ---\n", nm, paste(class(lo), collapse = "/")))
        cat(sprintf("  Rows: %d  |  Cols: %d\n", nrow(raw), ncol(raw)))
        cat(sprintf("  variable_map entries: %d\n", length(lo$variable_map)))
        cat(sprintf("  value_map entries:    %d\n\n", length(lo$value_map)))
      }
    })

  })
}


# ── Small UI helpers ──────────────────────────────────────────────────────────

.not_run_yet <- function() {
  tags$div(style = "padding:10px 14px; background:#e9ecef; border-radius:4px; color:#666;",
           "Not yet run.")
}

.guidance_box <- function(bg, ico_name, title, bullets) {
  tags$div(
    style = paste0("padding:8px 14px; background:", bg,
                   "; border-radius:4px; margin-bottom:8px;"),
    icon(ico_name), tags$strong(paste0(" ", title)),
    tags$ul(style = "margin:6px 0 0 0;",
            lapply(bullets, tags$li))
  )
}
