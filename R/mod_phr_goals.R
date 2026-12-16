#' Goals module (assessment info, objectives, framework diagram)
#'
#' Generic over the application: all wording, fields, presets and the
#' objectives schema layout come from a [phr_goals_config()]. Requires a
#' `phr::Protocol` registered as the "protocol" module of the session.
#'
#' @param id Module id.
#' @param config A [phr_goals_config()].
#' @name mod_phr_goals
NULL

phr_goals_input <- function(f, ns) {
  id <- ns(f$id)
  switch(f$type,
    text = shiny::textInput(id, NULL, value = f$value %||% "", width = "100%"),
    textarea = {
      w <- shiny::textAreaInput(id, NULL, value = f$value %||% "", rows = f$rows, width = "100%")
      if (!is.null(f$maxlength)) shiny::tagAppendAttributes(w, maxlength = f$maxlength) else w
    },
    numeric = shiny::numericInput(id, NULL, value = f$value %||% NA, min = 0, step = 1, width = "100%"),
    date = shiny::dateInput(id, NULL, value = f$value %||% NA, width = "100%"),
    select = shiny::selectInput(id, NULL, choices = f$choices, multiple = isTRUE(f$multiple),
                                width = "100%")
  )
}

phr_goals_section_ui <- function(s, ns) {
  tx <- phrutils::phr_txt
  th_bg <- "background-color:#f5f5f5;"
  nc <- s$columns
  span <- if (identical(s$layout, "grid")) 2L * nc else nc
  rows <- list()
  if (!is.null(s$heading)) {
    rows[[length(rows) + 1L]] <- tags$tr(tags$th(colspan = span, style = th_bg, tx(s$heading)))
  }
  if (!is.null(s$goals)) {
    items_ui <- list()
    for (g in s$goals) {
      if (length(items_ui)) items_ui[[length(items_ui) + 1L]] <- tags$hr()
      items_ui[[length(items_ui) + 1L]] <- tags$h5(tx(g$title))
      for (it in g$items) {
        items_ui[[length(items_ui) + 1L]] <- shiny::checkboxInput(
          ns(it$id), tx(it$label), value = isTRUE(it$value))
        if (isTRUE(it$locked)) {
          items_ui[[length(items_ui) + 1L]] <- tags$script(shiny::HTML(
            sprintf("$('#%s').prop('disabled', true);", ns(it$id))))
        }
      }
    }
    rows[[length(rows) + 1L]] <- tags$tr(tags$td(colspan = span, items_ui))
  }
  flds <- s$fields
  chunks <- split(seq_along(flds), ceiling(seq_along(flds) / nc))
  for (idx in chunks) {
    row <- flds[idx]
    rows[[length(rows) + 1L]] <- switch(s$layout,
      grid = tags$tr(lapply(row, function(f) list(
        tags$th(style = sprintf("width:%d%%;", as.integer(20)), tx(f$label)),
        tags$td(style = sprintf("width:%d%%;", as.integer(30)), phr_goals_input(f, ns))))),
      stacked = list(
        tags$tr(lapply(row, function(f) tags$th(style = sprintf("width:%d%%;", as.integer(100 / nc)), tx(f$label)))),
        tags$tr(lapply(row, function(f) tags$td(phr_goals_input(f, ns))))),
      full = tags$tr(tags$td(colspan = span, phr_goals_input(row[[1]], ns)))
    )
  }
  rows
}

phr_goals_panel_ui <- function(p, ns, collapse = TRUE) {
  tx <- phrutils::phr_txt
  body <- switch(p$kind,
    form = shiny::div(
      style = "overflow-x:auto;",
      tags$table(class = "table table-bordered", style = "width:100%;",
                 lapply(p$sections, phr_goals_section_ui, ns = ns))
    ),
    timeline = shiny::div(
      style = "width:100%;",
      tags$table(
        class = "table table-bordered table-striped", style = "width:100%;",
        tags$thead(tags$tr(
          tags$th(style = "width:20%;", tx("Phase")),
          tags$th(style = "width:35%;", tx("Milestone")),
          tags$th(style = "width:45%;", tx("Date")))),
        tags$tbody(lapply(p$phases, function(ph) {
          lapply(seq_along(ph$milestones), function(i) {
            m <- ph$milestones[[i]]
            tags$tr(
              if (i == 1L) tags$td(rowspan = length(ph$milestones), shiny::strong(tx(ph$phase))),
              tags$td(tx(m$label)),
              tags$td(shiny::dateInput(ns(m$id), NULL, value = NA, width = "100%")))
          })
        }))
      )
    ),
    table = shiny::tagList(
      shiny::fluidRow(
        shiny::column(6, shiny::actionButton(ns(paste0("add_", p$id)), tx(p$add_label))),
        shiny::column(6, shiny::actionButton(ns(paste0("remove_", p$id)), tx(p$remove_label)))),
      shiny::br(),
      rhandsontable::rHandsontableOutput(ns(p$id)))
  )
  if (!isTRUE(collapse)) return(body)
  shinyBS::bsCollapsePanel(title = tx(p$title), style = "primary", body)
}

phr_goals_groups_ui <- function(config, ns, collapse = TRUE, extras = list(), headers = list()) {
  tx <- phrutils::phr_txt
  groups <- vapply(config$info_panels, function(p) p$group %||% NA_character_, character(1))
  group_names <- unique(groups[!is.na(groups)])
  if (!length(group_names)) return(NULL)
  panels_ui <- function(id, panels) {
    if (isTRUE(collapse)) {
      do.call(shinyBS::bsCollapse, c(
        list(id = ns(id), multiple = TRUE, open = NULL),
        lapply(panels, phr_goals_panel_ui, ns = ns)))
    } else {
      shiny::tagList(lapply(panels, phr_goals_panel_ui, ns = ns, collapse = FALSE))
    }
  }
  shiny::tagList(
    shiny::br(),
    do.call(shiny::tabsetPanel, c(
      list(id = ns("info_groups")),
      lapply(group_names, function(g) shiny::tabPanel(
        title = tx(g), value = g, shiny::br(),
        headers[[g]],
        panels_ui(paste0("assessment_info_collapse_", make.names(g)),
                  config$info_panels[!is.na(groups) & groups == g]),
        extras[[g]]))))
  )
}

#' @rdname mod_phr_goals
#' @param groups_inline Show the grouped info panels (tabset) under the
#'   Assessment Info panels. Set `FALSE` to place them elsewhere with
#'   `mod_phr_goals_groups_ui()`.
#' @param collapse Wrap each grouped panel in a collapse box (default) or show
#'   its inputs directly.
#' @param extras Named list (names are group names) of UI appended to the end
#'   of that group's tab.
#' @param headers Named list (names are group names) of UI placed at the top
#'   of that group's tab. Group tabs have the group name as their `value`, so
#'   they can be shown or hidden with [shiny::showTab()]/[shiny::hideTab()] on
#'   the `info_groups` tabset.
#' @export
mod_phr_goals_groups_ui <- function(id, config = phr_goals_config(), collapse = TRUE,
                                    extras = list(), headers = list()) {
  phr_goals_groups_ui(config, shiny::NS(id), collapse = collapse, extras = extras,
                      headers = headers)
}

#' @rdname mod_phr_goals
#' @export
mod_phr_goals_ui <- function(id, config = phr_goals_config(), groups_inline = TRUE) {
  ns <- shiny::NS(id)
  tx <- phrutils::phr_txt
  swatch <- function(bg, label, first = FALSE) {
    shiny::tagList(
      tags$span(style = sprintf(
        "display:inline-block; width:15px; height:15px; background:%s; border:1px solid #ccc; margin-left:%s; margin-right:5px;",
        bg, if (first) "0" else "15px")),
      tx(label))
  }
  panel_group <- function(p) p$group %||% NA_character_
  groups <- vapply(config$info_panels, panel_group, character(1))
  collapse <- function(id, panels) do.call(shinyBS::bsCollapse, c(
    list(id = ns(id), multiple = TRUE, open = NULL),
    lapply(panels, phr_goals_panel_ui, ns = ns)))
  info_tab <- shiny::tabPanel(
    title = tx("Assessment Info"), shiny::br(),
    collapse("assessment_info_collapse", config$info_panels[is.na(groups)]),
    if (isTRUE(groups_inline)) phr_goals_groups_ui(config, ns)
  )
  preset_btns <- lapply(seq_along(config$objective_presets), function(i) {
    shiny::actionButton(ns(paste0("preset_", i)), tx(names(config$objective_presets)[i]),
                        class = "phr-preset-btn phr-goals-preset-btn")
  })
  primary_tab <- shiny::tabPanel(
    title = tx("Primary"),
    shiny::fluidRow(
      shiny::column(3, shinydashboard::box(
        title = tx("Objectives Presets"), width = 12, preset_btns,
        shiny::actionButton(ns("clear_objectives"), tx("Clear Objectives"),
                            class = "phr-preset-btn phr-goals-preset-btn",
                            style = "background-color:#f88; color:white;"))),
      shiny::column(9,
        shiny::uiOutput(ns("dynamic_select_ui")), shiny::br(),
        shiny::fluidRow(class = "phr-goals-lists",
          shiny::column(6, shiny::uiOutput(ns("available_ui"))),
          shiny::column(6, shiny::uiOutput(ns("selected_ui"))))))
  )
  secondary_tab <- shiny::tabPanel(
    title = tx("Secondary"),
    if (isTRUE(config$secondary_sources)) shinyBS::bsCollapse(
      id = ns("secondary_data_sources_collapse"),
      shinyBS::bsCollapsePanel(
        title = tx("Secondary Data Sources"), style = "primary",
        shiny::actionButton(ns("refresh_secondary_sources"), tx("Refresh")),
        shiny::br(), shiny::br(),
        rhandsontable::rHandsontableOutput(ns("secondary_sources_table")))),
    shiny::uiOutput(ns("dynamic_select_sdr_ui")), shiny::br(),
    shiny::fluidRow(
      shiny::column(6, shiny::uiOutput(ns("available_sdr_ui"))),
      shiny::column(6, shiny::uiOutput(ns("selected_sdr_ui"))))
  )
  full_tab <- shiny::tabPanel(
    title = tx("Full Objectives"),
    shiny::h4(tx("Goal Statements")),
    lapply(config$goal_statements, function(x) shiny::p(tx(x))),
    shiny::hr(),
    shiny::h4(tx("Selected Objectives")),
    shiny::uiOutput(ns("full_objectives_ui"))
  )
  issues_tab <- shiny::tabPanel(title = tx("Issues"), shiny::br(), shiny::uiOutput(ns("issues_ui")))

  shiny::tagList(
    shiny::uiOutput(ns("toolbar")),
    shiny::div(
      style = "display:flex; gap:12px; align-items:flex-start;",
      shiny::div(
        style = if (isTRUE(config$framework_svg))
          "flex:0 0 40%; min-width:0; max-height:800px; overflow-y:auto; overflow-x:hidden;"
        else "flex:1 1 100%; min-width:0; max-height:800px; overflow-y:auto; overflow-x:hidden;",
        if (isTRUE(config$objectives)) {
          shiny::tabsetPanel(id = ns("tabs"), info_tab, primary_tab, secondary_tab, full_tab, issues_tab)
        } else {
          shiny::tagList(shiny::h4(tx("Assessment Info")), info_tab$children)
        }
      ),
      if (isTRUE(config$framework_svg)) shiny::div(
        style = "flex:1 1 60%; min-width:0;",
        tags$div(
          style = "margin-bottom:10px;",
          swatch("white", "Unselected", TRUE), swatch("lightgreen", "Primary Sources"),
          swatch("lightblue", "Secondary Sources"), swatch("#D8BFD8", "Both")),
        tags$div(
          id = ns("framework_container"),
          style = "border:1px solid #ccc; height:800px; overflow:auto; cursor:pointer;",
          title = tx("Click the diagram to export it as SVG, PNG or JPEG"),
          shiny::uiOutput(ns("framework_svg"), style = "zoom:0.8;"))
      )
    )
  )
}

#' @rdname mod_phr_goals
#' @export
mod_phr_goals_server <- function(id, config = phr_goals_config()) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    tx <- phrutils::phr_txt
    cols <- config$columns
    protocol_r <- phr_get_module_reactive("protocol", session)
    touch <- function() phr_touch_module("protocol", session)
    has_method <- function(obj, nm) isTRUE(tryCatch(is.function(obj[[nm]]), error = function(e) FALSE))

    # ---- Objective lookups ----
    reference_objectives_r <- shiny::reactive({
      p <- protocol_r()
      o <- if (is.null(p)) NULL else config$objectives_accessor(p)
      if (is.data.frame(o)) return(o)
      nms <- unique(c(unname(cols), names(config$filter_columns)))
      as.data.frame(stats::setNames(rep(list(character(0)), length(nms)), nms),
                    stringsAsFactors = FALSE)
    })
    unique_objectives_r <- shiny::reactive({
      o <- reference_objectives_r()
      o[!duplicated(o[[cols[["code"]]]]), ]
    })
    lookup <- function(from, to) shiny::reactive({
      uo <- unique_objectives_r()
      stats::setNames(as.character(uo[[cols[[to]]]]), as.character(uo[[cols[[from]]]]))
    })
    code_to_short_r <- lookup("code", "short")
    short_to_code_r <- lookup("short", "code")
    code_to_text_r <- lookup("code", "text")

    selected <- shiny::reactiveVal(character(0))
    selected_sdr <- shiny::reactiveVal(character(0))
    secondary_sources_data <- shiny::reactiveVal(
      data.frame(Objective = character(0), Source = character(0), Purpose = character(0),
                 stringsAsFactors = FALSE))

    tables <- phr_goals_tables(config)
    table_data <- lapply(tables, function(p) shiny::reactiveVal(phr_goals_blank_row(p$columns)))
    names(table_data) <- vapply(tables, function(p) p$id, character(1))

    # ---- Filters (cascade over config$filter_columns) ----
    filter_cols <- shiny::reactive({
      fc <- config$filter_columns
      fc[names(fc) %in% names(reference_objectives_r())]
    })
    picker_seen <- new.env()

    filter_codes <- function(suffix) {
      ref <- reference_objectives_r()
      keep <- rep(TRUE, nrow(ref))
      for (col in names(filter_cols())) {
        fid <- paste0("filter_", col, suffix)
        sel <- input[[fid]]
        if (is.null(sel)) {
          if (isTRUE(picker_seen[[fid]])) keep[] <- FALSE
          next
        }
        picker_seen[[fid]] <- TRUE
        keep <- keep & (as.character(ref[[col]]) %in% sel)
      }
      as.character(unique(ref[[cols[["code"]]]][keep]))
    }
    available_r <- shiny::reactive(filter_codes(""))
    available_sdr_r <- shiny::reactive(filter_codes("_sdr"))

    filters_ui <- function(suffix) {
      ref <- reference_objectives_r()
      fc <- filter_cols()
      if (!length(fc)) return(NULL)
      shiny::fluidRow(lapply(names(fc), function(col) {
        choices <- sort(unique(as.character(ref[[col]])))
        choices <- choices[!is.na(choices)]
        fid <- paste0("filter_", col, suffix)
        shiny::column(
          width = max(1L, 12L %/% length(fc)),
          shinyWidgets::pickerInput(
            ns(fid), label = tx(unname(fc[[col]])), choices = choices,
            selected = shiny::isolate(input[[fid]]) %||% choices, multiple = TRUE, width = "100%",
            options = shinyWidgets::pickerOptions(
              actionsBox = TRUE, selectedTextFormat = "count > 2",
              countSelectedText = "{0} selected", liveSearch = TRUE)))
      }))
    }

    setup_cascade <- function(suffix) {
      prev <- new.env()
      cn <- names(config$filter_columns)
      for (i in seq_along(cn)[-1]) local({
        child <- cn[i]; parents <- cn[seq_len(i - 1L)]
        fid <- paste0("filter_", child, suffix)
        shiny::observe({
          ref <- reference_objectives_r()
          shiny::req(all(c(child, parents) %in% names(ref)))
          keep <- rep(TRUE, nrow(ref))
          for (col in parents) {
            sel <- input[[paste0("filter_", col, suffix)]]
            if (is.null(sel)) {
              shiny::req(!is.null(prev[[fid]]))
              sel <- character(0)
            }
            keep <- keep & (as.character(ref[[col]]) %in% sel)
          }
          choices <- sort(unique(as.character(ref[[child]][keep])))
          choices <- choices[!is.na(choices)]
          cur <- shiny::isolate(input[[fid]])
          old <- prev[[fid]] %||% choices
          sel_new <- union(intersect(cur, choices), setdiff(choices, old))
          prev[[fid]] <- choices
          shinyWidgets::updatePickerInput(session, fid, choices = choices, selected = sel_new)
        })
      })
    }
    setup_cascade("")
    setup_cascade("_sdr")

    output$dynamic_select_ui <- shiny::renderUI(filters_ui(""))
    output$dynamic_select_sdr_ui <- shiny::renderUI(filters_ui("_sdr"))

    labels_for <- function(codes) {
      l <- unname(code_to_short_r()[as.character(codes)])
      l[!is.na(l)]
    }
    rank <- function(text, labels, input_id) {
      sortable::rank_list(text = tx(text), labels = labels, input_id = ns(input_id),
                          options = sortable::sortable_options(group = "all_objectives"))
    }
    output$available_ui <- shiny::renderUI(
      rank("Available Objectives", labels_for(setdiff(available_r(), selected())), "available"))
    output$selected_ui <- shiny::renderUI(
      rank("Selected Objectives", labels_for(selected()), "selected"))
    output$available_sdr_ui <- shiny::renderUI(
      rank("Available Objectives", labels_for(setdiff(available_sdr_r(), selected_sdr())), "available_sdr"))
    output$selected_sdr_ui <- shiny::renderUI(
      rank("Selected Objectives", labels_for(selected_sdr()), "selected_sdr"))

    output$secondary_sources_table <- rhandsontable::renderRHandsontable({
      rhandsontable::rhandsontable(secondary_sources_data(), rowHeaders = NULL, stretchH = "all") |>
        rhandsontable::hot_col("Objective", readOnly = TRUE) |>
        rhandsontable::hot_col("Source", readOnly = FALSE) |>
        rhandsontable::hot_col("Purpose", readOnly = FALSE)
    })

    output$full_objectives_ui <- shiny::renderUI({
      ref <- reference_objectives_r()
      codes <- as.character(ref[[cols[["code"]]]])
      pick <- function(sel) unique(as.character(ref[[cols[["text"]]]][codes %in% sel]))
      objs <- c(pick(as.character(selected())), pick(as.character(selected_sdr())))
      if (!length(objs)) shiny::em(tx("No objectives selected.")) else tags$ul(lapply(objs, tags$li))
    })

    # ---- Table panels (e.g. audience matrix) ----
    for (p in tables) local({
      p <- p; tid <- p$id; rv <- table_data[[tid]]
      output[[tid]] <- rhandsontable::renderRHandsontable({
        h <- rhandsontable::rhandsontable(rv(), stretchH = "all")
        for (cl in p$columns) {
          if (identical(cl$type, "dropdown")) {
            h <- rhandsontable::hot_col(h, cl$name, type = "dropdown", source = cl$source)
          } else if (identical(cl$type, "numeric")) {
            h <- rhandsontable::hot_col(h, cl$name, type = "numeric")
          }
        }
        h
      })
      shiny::observeEvent(input[[paste0("add_", tid)]], {
        rv(rbind(rv(), phr_goals_blank_row(p$columns)))
      })
      shiny::observeEvent(input[[paste0("remove_", tid)]], {
        df <- rv()
        if (nrow(df) > 1) rv(df[-nrow(df), , drop = FALSE])
      })
      shiny::observeEvent(input[[tid]], rv(rhandsontable::hot_to_r(input[[tid]])), ignoreInit = TRUE)
      shiny::observeEvent(rv(), {
        protocol_r()$set(field = "..metadata", role = tid, value = rv())
        touch()
      }, ignoreInit = TRUE)
    })

    output$framework_svg <- shiny::renderUI({
      shiny::HTML(protocol_r()$get(field = "framework", member = "adjusted_svg"))
    })

    # ---- Toolbar ----
    goals_complete <- phr_session_rv(session, config$complete_key, FALSE)
    issues_refresh <- shiny::reactiveVal(0L)

    output$toolbar <- shiny::renderUI({
      proto <- protocol_r()
      btn <- function(x, color) shiny::tagAppendAttributes(x, class = paste("phr-act", paste0("phr-act--", color)))
      done <- isTRUE(goals_complete())
      shiny::tagList(
        shiny::tags$style(shiny::HTML(
          ".phr-act{width:100%; min-height:34px; font-size:11px; padding:4px 5px;
             line-height:1.2; white-space:normal; color:#333; border:1px solid rgba(0,0,0,.15);}
           .phr-act--teal{background:#d3f0ec;} .phr-act--yellow{background:#fbf0c4;}
           .phr-act--blue{background:#d6e8fa;} .phr-act--green{background:#d4efd6;}
           .phr-act--red{background:#f8d0d0;}
           .phr-act:hover,.phr-act:focus{filter:brightness(.95); color:#222;}")),
        phr_actions_panel(
          shiny::div(
            style = "display:grid; grid-template-columns:repeat(4, minmax(100px, 1fr)); gap:6px; width:100%;",
            if (isTRUE(config$objectives) && has_method(proto, "validate_objective_schema"))
              btn(shiny::actionButton(ns("validate"), tx("Validate"), icon = shiny::icon("circle-check")), "yellow"),
            if (isTRUE(config$objectives) && has_method(proto, "diagnose_coherence"))
              btn(shiny::actionButton(ns("diagnose"), tx("Diagnose Coherence"), icon = shiny::icon("stethoscope")), "teal"),
            if (isTRUE(config$framework_svg))
              btn(shiny::downloadButton(ns("export_svg"), tx("Export SVG")), "blue"),
            btn(shiny::actionButton(
              ns("complete"), if (done) tx("Mark Incomplete") else tx("Mark Complete"),
              icon = shiny::icon(if (done) "rotate-left" else "flag-checkered")),
              if (done) "red" else "green")
          )
        )
      )
    })

    shiny::observeEvent(input$complete, goals_complete(!isTRUE(goals_complete())))

    shiny::observeEvent(input$validate, {
      res <- tryCatch({
        schema <- protocol_r()$get(field = "framework", member = "modified_objectives_schema")
        if (is.null(schema) || !is.data.frame(schema) || nrow(schema) == 0) {
          schema <- reference_objectives_r()
        }
        protocol_r()$validate_objective_schema(schema = schema)
      }, error = function(e) e)
      failed <- inherits(res, "error") || isFALSE(res) ||
        isTRUE(tryCatch(phrutils::phr_failed(res), error = function(e) FALSE))
      if (failed) {
        msg <- if (inherits(res, "error")) conditionMessage(res) else
          tx("the objective schema is not valid, see the log.")
        shiny::showNotification(paste0(tx("Validate"), ": ", msg), type = "error", duration = 15)
      } else {
        shiny::showNotification(paste0(tx("Validate"), ": ", tx("objective schema is valid")), type = "message")
      }
    })

    shiny::observeEvent(input$diagnose, {
      res <- tryCatch(protocol_r()$diagnose_coherence(), error = function(e) e)
      issues_refresh(issues_refresh() + 1L)
      touch()
      if (inherits(res, "error")) {
        shiny::showNotification(paste0(tx("Diagnose Coherence"), ": ", conditionMessage(res)),
                                type = "error", duration = 15)
      } else {
        shiny::showNotification(paste0(tx("Diagnose Coherence"), ": ", tx("done")), type = "message")
        shiny::updateTabsetPanel(session, "tabs", selected = tx("Issues"))
      }
    })

    output$export_svg <- shiny::downloadHandler(
      filename = function() paste0("framework_", format(Sys.Date(), "%Y%m%d"), ".svg"),
      content = function(file) {
        svg <- protocol_r()$get(field = "framework", member = "adjusted_svg")
        writeLines(as.character(svg), file, useBytes = TRUE)
      },
      contentType = "image/svg+xml"
    )

    output$issues_ui <- shiny::renderUI({
      issues_refresh()
      protocol_r()
      get_f <- function(f) tryCatch(protocol_r()[[f]], error = function(e) NULL)
      render_issue <- function(x) {
        if (is.list(x)) {
          tags$ul(lapply(names(x) %||% seq_along(x), function(n) {
            tags$li(if (!is.numeric(n)) shiny::strong(paste0(n, ": ")), render_issue(x[[n]]))
          }))
        } else shiny::span(paste(as.character(x), collapse = "; "))
      }
      section <- function(title, x) if (length(x)) shiny::tagList(shiny::h4(title), render_issue(x))
      shiny::tagList(section(tx("Issues"), get_f("issues")),
                     section(tx("Coherence Issues"), get_f("issues_coherence")))
    })

    # ---- Goal checkboxes stored on the framework ----
    for (it in Filter(function(i) !is.null(i$member), phr_goals_items(config))) local({
      it <- it
      shiny::observeEvent(input[[it$id]], {
        protocol_r()$set(field = "framework", member = it$member, value = isTRUE(input[[it$id]]))
        touch()
      }, ignoreInit = FALSE)
    })

    # ---- Metadata fields: one observer per declared field ----
    for (f in phr_goals_fields(config)) local({
      fid <- f$id
      shiny::observeEvent(input[[fid]], {
        protocol_r()$set(field = "..metadata", role = fid, value = input[[fid]])
        touch()
      }, ignoreNULL = FALSE, ignoreInit = TRUE)
    })

    # ---- Restore UI state after a project load ----
    shiny::observeEvent(session$userData$flags$project_loaded, {
      shiny::req(shiny::isolate(session$userData$flags$project_loaded) > 0)
      proto <- shiny::isolate(protocol_r())
      if (is.null(proto)) return()
      meta <- proto$get(field = "..metadata")

      if (!is.null(meta)) for (f in phr_goals_fields(config)) {
        val <- meta[[f$id]]
        if (is.null(val)) next
        switch(f$type,
          text = , textarea = if (is.character(val)) shiny::updateTextInput(session, f$id, value = val),
          numeric = if (is.numeric(val)) shiny::updateNumericInput(session, f$id, value = val),
          date = {
            if (!inherits(val, "Date")) val <- tryCatch(as.Date(val), error = function(e) NULL)
            if (inherits(val, "Date")) shiny::updateDateInput(session, f$id, value = val)
          },
          select = shiny::updateSelectInput(session, f$id, selected = val))
      }

      selected(as.character(proto$get(field = "framework", member = "primary_objectives") %||% integer(0)))
      selected_sdr(as.character(proto$get(field = "framework", member = "secondary_objectives") %||% integer(0)))

      for (it in Filter(function(i) !is.null(i$member), phr_goals_items(config))) {
        shiny::updateCheckboxInput(session, it$id,
          value = isTRUE(proto$get(field = "framework", member = it$member)))
      }

      for (p in tables) {
        v <- proto$get(field = "..metadata", role = p$id)
        if (!is.null(v)) table_data[[p$id]](v)
      }

      restored <- proto$get(field = "framework", member = "secondary_data_sources")
      if (!is.null(restored)) {
        secondary_sources_data(data.frame(
          Objective = restored$objective, Source = restored$source, Purpose = restored$purpose,
          stringsAsFactors = FALSE))
      }
    }, ignoreInit = TRUE)

    # ---- Rank list <-> selection (debounced, skipped when unchanged) ----
    selected_input_d <- shiny::debounce(shiny::reactive(input$selected), 300)
    selected_sdr_input_d <- shiny::debounce(shiny::reactive(input$selected_sdr), 300)
    sync_state <- new.env()

    sync_selection <- function(input_d, state_key, rv, member, label) {
      shiny::observeEvent(input_d(), {
        phrutils::phr_try({
          codes <- unname(short_to_code_r()[as.character(input_d())])
          codes <- as.character(codes[!is.na(codes)])
          if (identical(codes, sync_state[[state_key]])) return(NULL)
          sync_state[[state_key]] <- codes
          if (!setequal(codes, rv())) rv(codes)
          protocol_r()$call(field = "framework", member = member, objective_codes = codes)
          touch()
          phrutils::phr_message(paste0(tx(label), paste(input_d(), collapse = ", ")),
                                origin = tx("Selection Update"))
        }, on_error = "warn", origin = tx("Selection Update"),
        hint = tx("Check input binding or reactive assignment if this fails."))
      }, ignoreNULL = FALSE)
    }
    sync_selection(selected_input_d, "primary", selected, "set_primary_objectives",
                   "Selected item(s) updated to: ")
    sync_selection(selected_sdr_input_d, "secondary", selected_sdr, "set_secondary_objectives",
                   "SDR selection updated to: ")

    # ---- Presets ----
    for (i in seq_along(config$objective_presets)) local({
      nm <- names(config$objective_presets)[i]
      codes <- as.character(config$objective_presets[[i]])
      shiny::observeEvent(input[[paste0("preset_", i)]], {
        phrutils::phr_try({
          selected(codes)
          protocol_r()$call(field = "framework", member = "set_primary_objectives", objective_codes = codes)
          touch()
        }, on_error = "warn", origin = paste0(tx("Preset"), ": ", tx(nm)),
        hint = tx("Check objective data structure or input binding if this fails."))
      })
    })
    shiny::observeEvent(input$clear_objectives, selected(character(0)))

    # ---- Secondary data sources ----
    sync_secondary_sources <- function(new_df) {
      phrutils::phr_try({
        existing <- protocol_r()$get(field = "framework", member = "secondary_data_sources")
        if (!is.null(existing) && nrow(existing) > 0) for (i in seq_len(nrow(existing))) {
          protocol_r()$call(field = "framework", member = "remove_secondary_data_source",
                            objective = existing$objective[i], source = existing$source[i])
        }
        if (!is.null(new_df) && nrow(new_df) > 0) for (i in seq_len(nrow(new_df))) {
          if (trimws(new_df$Source[i] %||% "") == "") next
          protocol_r()$call(field = "framework", member = "add_secondary_data_source",
                            objective = new_df$Objective[i], source = new_df$Source[i],
                            purpose = new_df$Purpose[i] %||% NA_character_)
        }
        touch()
      }, on_error = "warn", origin = tx("Secondary Data Sources: Sync"),
      hint = tx("Check Framework$secondary_data_sources access_nested calls if this fails."))
    }

    if (isTRUE(config$secondary_sources)) {
      shiny::observeEvent(input$refresh_secondary_sources, {
        phrutils::phr_try({
          labels <- unname(code_to_text_r()[as.character(selected_sdr())])
          labels <- labels[!is.na(labels)]
          old <- secondary_sources_data()
          new <- data.frame(Objective = labels, Source = NA_character_, Purpose = NA_character_,
                            stringsAsFactors = FALSE)
          if (nrow(new) > 0 && nrow(old) > 0) {
            m <- match(new$Objective, old$Objective)
            k <- !is.na(m)
            new$Source[k] <- old$Source[m[k]]
            new$Purpose[k] <- old$Purpose[m[k]]
          }
          secondary_sources_data(new)
          sync_secondary_sources(new)
        }, on_error = "warn", origin = tx("Secondary Data Sources: Refresh"),
        hint = tx("Check selected secondary objectives if this fails."))
      })
      shiny::observeEvent(input$secondary_sources_table, {
        phrutils::phr_try({
          new <- rhandsontable::hot_to_r(input$secondary_sources_table)
          secondary_sources_data(new)
          sync_secondary_sources(new)
        }, on_error = "warn", origin = tx("Secondary Data Sources: Edit"),
        hint = tx("Ensure rhandsontable input is correctly bound if this fails."))
      }, ignoreInit = TRUE)
    }

    # ---- Single observer: schema, then lists, then SVG (avoids races) ----
    shiny::observeEvent(list(selected(), selected_sdr()), {
      phrutils::phr_try({
        result <- phrutils::phr_try_step({
          sel <- as.character(selected())
          sel_sdr <- as.character(selected_sdr())
          protocol_r()$call(field = "framework", member = "modify_adjusted_schema",
                            objective_codes = unique(c(sel, sel_sdr)))
          touch()
          protocol_r()$call(field = "framework", member = "set_primary_objectives", objective_codes = sel)
          protocol_r()$call(field = "framework", member = "set_secondary_objectives", objective_codes = sel_sdr)
          touch()
          protocol_r()$call(field = "framework", member = "modify_adjusted_svg",
                            primary_objective_codes = sel, secondary_objective_codes = sel_sdr)
          touch()
        }, step = "mod_phr_goals_server/observe/Core Logic")
        if (phrutils::phr_failed(result)) return(result)
        phrutils::phr_message(tx("Framework visualization updated successfully."),
                              origin = tx("Framework SVG Highlighter"))
      }, on_error = "warn", origin = tx("Framework SVG Highlighter"),
      hint = tx("Check reactive dependencies or JavaScript message binding if this fails."))
    }, ignoreNULL = FALSE)
  })
}
