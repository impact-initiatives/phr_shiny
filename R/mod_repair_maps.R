#' Repair Maps UI Function
#'
#' @param id Internal parameter for {shiny}.
#' @noRd
mod_repair_maps_ui <- function(id) {
  ns <- NS(id)
  tagList()
}


#' Repair Maps Modal UI
#' @noRd
repair_maps_modal_ui <- function(ns) {
  modalDialog(
    title = "Repair Variable and Value Maps — Household Data",
    size = "l",
    easyClose = FALSE,
    footer = NULL,

    fluidRow(
      # ── Sidebar ──────────────────────────────────────────────────────────────
      column(
        width = 3,
        wellPanel(
          style = "background-color: #f8f9fa; padding: 15px;",

          h5("Map Type", style = "margin-top: 0;"),
          radioButtons(
            ns("map_type"),
            label = NULL,
            choices = c("Variable Map" = "variable", "Value Map" = "value"),
            selected = "variable"
          ),

          hr(),

          checkboxInput(ns("show_issues_only"), "Show unmapped only", value = TRUE),

          hr(),

          checkboxInput(ns("edit_mode"), "Enable editing", value = FALSE),

          hr(),

          actionButton(
            ns("save_maps"),
            label = tagList(icon("save"), " Save Changes"),
            class = "btn-primary btn-block",
            style = "margin-bottom: 8px;"
          ),

          actionButton(
            ns("close_modal"),
            label = tagList(icon("times"), " Close"),
            class = "btn-secondary btn-block"
          )
        ),

        wellPanel(
          style = "background-color: #fff3cd; padding: 10px; margin-top: 10px;",
          h6("Save Status"),
          uiOutput(ns("save_status"))
        )
      ),

      # ── Main content ─────────────────────────────────────────────────────────
      column(
        width = 9,
        wellPanel(
          style = "padding: 15px;",

          uiOutput(ns("map_instructions")),

          hr(),

          uiOutput(ns("map_info")),

          div(
            style = "overflow-x: auto;",
            rhandsontable::rHandsontableOutput(ns("maps_table"), height = "450px")
          )
        )
      )
    )
  )
}


#' Repair Maps Server
#' @param id Module id
#' @param repair_trigger Reactive value; list with \code{dataset} element
#' @noRd
mod_repair_maps_server <- function(id, repair_trigger) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Local state ───────────────────────────────────────────────────────────
    current_maps  <- reactiveVal(NULL)
    maps_modified <- reactiveVal(FALSE)
    save_message  <- reactiveVal(NULL)
    avail_cols    <- reactiveVal(character())  # raw data column names

    # ── Open modal ────────────────────────────────────────────────────────────
    observeEvent(repair_trigger(), {
      iphra_try({
        trigger <- repair_trigger()
        req(!is.null(trigger))

        hh_obj <- iphra_get_modules(session)$household_data
        iphra_assert(
          !is.null(hh_obj),
          "No household data loaded. Import data first (Data Import tab)."
        )

        # Store available column names for dropdown
        raw_df <- hh_obj$get_data("raw")
        if (!is.null(raw_df)) avail_cols(c("", sort(names(raw_df))))
        else                   avail_cols(character())

        # Load maps
        maps <- .get_maps(hh_obj, "variable", show_issues_only = TRUE)
        current_maps(maps)
        maps_modified(FALSE)
        save_message(NULL)

        showModal(repair_maps_modal_ui(ns))

        iphra_message("Repair maps opened for household data.", origin = "Repair Maps")
      }, on_error = "warn", origin = "Repair Maps: Open")
    })

    # ── Reload when map_type or show_issues_only changes ─────────────────────
    observeEvent(list(input$map_type, input$show_issues_only), {
      req(!is.null(current_maps()))  # modal is open
      iphra_try({
        hh_obj <- iphra_get_modules(session)$household_data
        req(!is.null(hh_obj))

        maps <- .get_maps(
          hh_obj,
          input$map_type %||% "variable",
          show_issues_only = isTRUE(input$show_issues_only)
        )
        current_maps(maps)
        maps_modified(FALSE)
      }, on_error = "warn", origin = "Repair Maps: Reload")
    }, ignoreInit = TRUE)

    # ── Instructions ──────────────────────────────────────────────────────────
    output$map_instructions <- renderUI({
      if (identical(input$map_type, "variable")) {
        tags$div(
          class = "alert alert-info", style = "margin-bottom: 10px;",
          tags$strong("Variable Map: "), "Each row is a schema role phr expects. ",
          "Set ", tags$em("mapped_column"), " to the matching column name in your file. ",
          "Enable editing, update the table, then click Save Changes."
        )
      } else {
        tags$div(
          class = "alert alert-info", style = "margin-bottom: 10px;",
          tags$strong("Value Map: "), "Each row is a canonical value phr expects for a role. ",
          "Set ", tags$em("mapped_values"), " to the actual codes in your data (comma-separated). ",
          "Example: if your data uses '1' for 'yes', enter '1'."
        )
      }
    })

    # ── Map info header ───────────────────────────────────────────────────────
    output$map_info <- renderUI({
      maps <- current_maps()
      req(!is.null(maps))

      n_total    <- nrow(maps)
      n_empty    <- if (identical(input$map_type, "variable")) {
        sum(is.na(maps$mapped_column) | maps$mapped_column == "")
      } else {
        sum(is.na(maps$mapped_values) | maps$mapped_values == "")
      }

      tags$p(
        style = "font-size: 0.88em; color: #555; margin-bottom: 8px;",
        tags$strong("Showing: "), n_total, " row(s) | ",
        tags$strong("Unmapped: "),
        tags$span(
          style = if (n_empty > 0) "color:#c0392b; font-weight:bold;" else "color:#2a7a2a;",
          n_empty
        ),
        if (maps_modified()) tags$span(
          style = "margin-left: 12px; color: #856404;",
          icon("exclamation-triangle"), " Unsaved changes"
        )
      )
    })

    # ── Render rhandsontable ──────────────────────────────────────────────────
    output$maps_table <- rhandsontable::renderRHandsontable({
      maps <- current_maps()
      req(!is.null(maps), nrow(maps) > 0)

      edit_enabled <- isTRUE(input$edit_mode)
      cols <- avail_cols()

      tbl <- rhandsontable::rhandsontable(
        maps,
        readOnly      = !edit_enabled,
        rowHeaders    = TRUE,
        stretchH      = "all",
        overflow      = "visible",
        height        = 430
      ) |>
        rhandsontable::hot_cols(columnSorting = TRUE)

      # Make only the editable column writable; others always read-only
      if (identical(input$map_type, "variable")) {
        tbl <- tbl |>
          rhandsontable::hot_col("role",         readOnly = TRUE) |>
          rhandsontable::hot_col("required_type", readOnly = TRUE)

        if (edit_enabled && length(cols) > 1) {
          tbl <- tbl |>
            rhandsontable::hot_col(
              "mapped_column",
              type   = "dropdown",
              source = cols,
              strict = FALSE
            )
        }
      } else {
        tbl <- tbl |>
          rhandsontable::hot_col("role",            readOnly = TRUE) |>
          rhandsontable::hot_col("canonical_value", readOnly = TRUE)
      }

      tbl
    })

    # ── Track table edits ─────────────────────────────────────────────────────
    observeEvent(input$maps_table, {
      req(!is.null(input$maps_table))
      new_data <- rhandsontable::hot_to_r(input$maps_table)
      if (!identical(new_data, isolate(current_maps()))) {
        current_maps(new_data)
        maps_modified(TRUE)
      }
    })

    # ── Save changes to phr object ────────────────────────────────────────────
    observeEvent(input$save_maps, {
      iphra_try({
        maps <- current_maps()
        req(!is.null(maps))

        hh_obj <- iphra_get_modules(session)$household_data
        req(!is.null(hh_obj))

        map_type <- input$map_type %||% "variable"

        if (map_type == "variable") {
          n_saved <- 0L
          for (i in seq_len(nrow(maps))) {
            role <- maps$role[i]
            col  <- maps$mapped_column[i]
            if (!is.na(col) && nzchar(trimws(col))) {
              hh_obj$variable_map[[role]] <- trimws(col)
              n_saved <- n_saved + 1L
            }
          }
          save_message(list(ok = TRUE, text = paste(n_saved, "variable mapping(s) saved.")))

        } else {
          n_saved <- 0L
          for (i in seq_len(nrow(maps))) {
            role   <- maps$role[i]
            cv     <- maps$canonical_value[i]
            raw    <- maps$mapped_values[i]
            if (!is.na(raw) && nzchar(trimws(raw))) {
              vals <- trimws(strsplit(raw, ",\\s*")[[1]])
              vals <- vals[nzchar(vals)]
              if (length(vals) > 0) {
                if (is.null(hh_obj$value_map[[role]])) hh_obj$value_map[[role]] <- list()
                hh_obj$value_map[[role]][[cv]] <- vals
                n_saved <- n_saved + 1L
              }
            }
          }
          save_message(list(ok = TRUE, text = paste(n_saved, "value mapping(s) saved.")))
        }

        maps_modified(FALSE)
        iphra_set_unsaved_changes(TRUE, session)

        iphra_message(
          paste("Maps saved:", save_message()$text),
          origin = "Repair Maps"
        )
      }, on_error = "warn", origin = "Repair Maps: Save")
    })

    # ── Save status display ───────────────────────────────────────────────────
    output$save_status <- renderUI({
      msg <- save_message()
      if (is.null(msg)) {
        tags$span(style = "color: #999; font-size: 0.85em;", "No changes saved yet.")
      } else if (isTRUE(msg$ok)) {
        tags$span(style = "color: green; font-size: 0.85em;", icon("check"), " ", msg$text)
      } else {
        tags$span(style = "color: #c0392b; font-size: 0.85em;", icon("times"), " ", msg$text)
      }
    })

    # ── Close ─────────────────────────────────────────────────────────────────
    observeEvent(input$close_modal, {
      if (isTRUE(maps_modified())) {
        showModal(modalDialog(
          title = "Unsaved Changes",
          "You have unsaved changes. Close anyway?",
          footer = tagList(
            actionButton(ns("confirm_close"), "Close without saving", class = "btn-danger"),
            modalButton("Cancel")
          )
        ))
      } else {
        current_maps(NULL)
        removeModal()
      }
    })

    observeEvent(input$confirm_close, {
      current_maps(NULL)
      maps_modified(FALSE)
      removeModal()
    })

  })
}


# ── Helper: build map data frame from phr object ──────────────────────────────

#' @noRd
.get_maps <- function(hh_obj, map_type = c("variable", "value"), show_issues_only = TRUE) {
  map_type <- match.arg(map_type)

  sch <- hh_obj$variable_schema
  if (is.null(sch)) return(NULL)

  if (map_type == "variable") {
    roles <- names(sch$types %||% list())
    vm    <- hh_obj$variable_map %||% list()

    df <- data.frame(
      role          = roles,
      required_type = unlist(sch$types[roles], use.names = FALSE),
      mapped_column = sapply(roles, function(r) {
        v <- vm[[r]]
        if (is.null(v) || is.na(v)) "" else as.character(v)
      }),
      stringsAsFactors = FALSE
    )

    if (show_issues_only) {
      df <- df[df$mapped_column == "" | is.na(df$mapped_column), , drop = FALSE]
    }
    df

  } else {
    vm_schema <- sch$value_map %||% list()
    vmap      <- hh_obj$value_map %||% list()

    rows <- lapply(names(vm_schema), function(role) {
      canonical_vals <- names(vm_schema[[role]])
      lapply(canonical_vals, function(cv) {
        mapped <- ""
        if (role %in% names(vmap) && cv %in% names(vmap[[role]])) {
          mapped <- paste(vmap[[role]][[cv]], collapse = ", ")
        }
        data.frame(
          role            = role,
          canonical_value = cv,
          mapped_values   = mapped,
          stringsAsFactors = FALSE
        )
      })
    })
    rows <- unlist(rows, recursive = FALSE)

    if (length(rows) == 0) {
      return(data.frame(
        role = character(), canonical_value = character(),
        mapped_values = character(), stringsAsFactors = FALSE
      ))
    }

    df <- do.call(rbind, rows)

    if (show_issues_only) {
      df <- df[df$mapped_values == "" | is.na(df$mapped_values), , drop = FALSE]
    }
    df
  }
}
