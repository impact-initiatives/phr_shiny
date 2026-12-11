#' Data import module
#'
#' Lets the user pick an Excel or CSV file, map each sheet to a `phr` Data
#' class in an Import Manager modal, and browse the imported datasets in a
#' read-only table. Imported Data objects are stored in the `PHRSession`
#' under the `"datasets"` module (a named list of `phr::Data` objects).
#'
#' @param id Module id.
#' @param lang_r Reactive returning the active UI language.
#' @noRd
#' @noRd
#' @export
mod_phr_data_import_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("toolbar")),
    shiny::uiOutput(ns("empty")),
    shiny::uiOutput(ns("viewer"))
  )
}

#' Link newly imported datasets to the parent dataset.
#'
#' Uses the parent imported in this batch, or else one already loaded, and
#' calls dd_linked_dataset() for every other newly imported dataset whose
#' type has an entry in the config's link_names.
#' @param new_objs Named list of `list(type, obj)` created in this import.
#' @param existing Named list of all loaded datasets.
#' @param config A `phr_data_config`.
#' @return Character vector of problem messages (empty on success).
#' @noRd
phr_link_datasets <- function(new_objs, existing, config) {
  if (is.null(config$parent_class)) return(character(0))
  is_parent <- function(o) inherits(o, config$parent_class)
  parents_new <- Filter(function(e) is_parent(e$obj), new_objs)
  parent_existing <- Filter(is_parent, existing)
  if (!length(parents_new) && !length(parent_existing)) return(character(0))

  problems <- character(0)
  for (nm in names(new_objs)) {
    link_name <- config$link_names[new_objs[[nm]]$type]
    if (is.na(link_name)) next
    # Prefer the parent imported in the same group (e.g. the same survey file).
    same <- Filter(function(e) identical(e$group, new_objs[[nm]]$group), parents_new)
    parent <- if (length(same)) same[[1]]$obj
      else if (length(parents_new)) parents_new[[1]]$obj
      else parent_existing[[1]]
    if (identical(parent, new_objs[[nm]]$obj)) next
    res <- tryCatch(
      parent$add_linked_dataset(name = unname(link_name), other_object = new_objs[[nm]]$obj,
                                by_self_role = config$link_by_self, by_other_role = config$link_by_other),
      error = function(e) e
    )
    if (inherits(res, "error")) {
      problems <- c(problems, paste0(nm, " (", config$labels$parent_data, "): ", conditionMessage(res)))
    }
  }
  problems
}

#' @noRd
#' @export
mod_phr_data_import_server <- function(id, config, lang_r = function() "en") {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    phr_session <- phr_get_session(session)
    tx <- function(x) phrutils::phr_txt(x, lang = lang_r(), default = gsub("\\{", "{{", x))
    max_rows <- 5000L

    options(shiny.maxRequestSize = max(getOption("shiny.maxRequestSize", 5 * 1024^2),
                                       500 * 1024^2))

    datasets_r <- phr_session$get_module_reactive("datasets")
    datasets <- shiny::reactive(datasets_r() %||% list())
    tools_r <- phr_session$get_module_reactive("imported_tools")
    tools_imported <- shiny::reactive(tools_r() %||% list())

    go_to_import <- function() {
      shiny::updateNavbarPage(session$rootScope(), "workflow_nav", selected = "import")
    }

    # ---- toolbar and empty state ------------------------------------------
    output$toolbar <- shiny::renderUI({
      phr_actions_panel(
        shiny::actionButton(
          ns("open_import"), tx("Import Dataset(s)"),
          icon = shiny::icon("upload"), class = "btn-primary"
        ),
        shiny::actionButton(
          ns("open_tool_import"), tx("Import Data Collection Tool(s)"),
          icon = shiny::icon("file-import"), class = "btn-primary"
        ),
        if (length(tools_imported())) {
          shiny::span(class = "phr-toolbar__info",
                      paste0(length(tools_imported()), " ", tx("tool(s) imported:"), " ",
                             paste(names(tools_imported()), collapse = ", ")))
        }
      )
    })

    output$empty <- shiny::renderUI({
      if (length(datasets()) || length(tools_imported())) return(NULL)
      phr_info_panel(
        tx("Select an Excel or CSV file, then choose which type of dataset each sheet should be imported as."),
        title = tx("No datasets imported yet")
      )
    })

    # ---- viewer tabset (tabs shown only when their content exists) --------
    viewer_flags <- shiny::reactiveVal(c(data = FALSE, tools = FALSE))
    shiny::observe({
      flags <- c(data = length(datasets()) > 0, tools = length(tools_imported()) > 0)
      if (!identical(shiny::isolate(viewer_flags()), flags)) viewer_flags(flags)
    })

    output$viewer <- shiny::renderUI({
      flags <- viewer_flags()
      tabs <- list()
      if (flags[["data"]]) {
        tabs <- c(tabs, list(shiny::tabPanel(
          tx("Dataset Viewer"), value = "dataset_viewer",
          shiny::br(),
          shiny::div(
            style = "display:flex; gap:12px; flex-wrap:wrap; align-items:flex-start; margin-bottom:8px;",
            shiny::div(style = "min-width:320px;", shiny::uiOutput(ns("dataset_select_ui"))),
            shiny::actionButton(ns("remove_dataset"), tx("Remove dataset"),
                                icon = shiny::icon("trash"), class = "btn-default"),
            shiny::div(style = "flex:1; min-width:0;", shiny::uiOutput(ns("filters")))
          ),
          shiny::div(
            style = "margin-bottom:8px;",
            shiny::uiOutput(ns("stage_ui"), inline = TRUE),
            shiny::span(class = "phr-toolbar__info", shiny::textOutput(ns("dataset_info"), inline = TRUE))
          ),
          rhandsontable::rHandsontableOutput(ns("table"), height = "auto")
        )))
      }
      if (flags[["tools"]]) {
        tabs <- c(tabs, list(shiny::tabPanel(
          tx("Imported Tool Viewer"), value = "tool_viewer",
          shiny::br(),
          shiny::div(
            style = "display:flex; gap:12px; flex-wrap:wrap; align-items:flex-start; margin-bottom:8px;",
            shiny::div(style = "min-width:280px;", shiny::uiOutput(ns("tool_select_ui"))),
            shiny::div(style = "min-width:160px;", shiny::uiOutput(ns("tool_sheet_ui"))),
            shiny::div(style = "flex:1; min-width:0;", shiny::uiOutput(ns("tool_filters")))
          ),
          shiny::div(
            style = "margin-bottom:8px;",
            shiny::span(class = "phr-toolbar__info", shiny::textOutput(ns("tool_info"), inline = TRUE))
          ),
          rhandsontable::rHandsontableOutput(ns("tool_table"), height = "auto")
        )))
      }
      if (!length(tabs)) return(NULL)
      do.call(shiny::tabsetPanel, c(
        list(id = ns("viewer_tabs"), selected = shiny::isolate(input$viewer_tabs)),
        tabs
      ))
    })

    output$dataset_select_ui <- shiny::renderUI({
      ds <- datasets()
      if (!length(ds)) return(NULL)
      choices <- stats::setNames(names(ds), vapply(names(ds), function(n) {
        paste0(n, " (", class(ds[[n]])[1], ")")
      }, character(1)))
      shiny::selectInput(
        ns("dataset"), label = NULL, choices = choices,
        selected = shiny::isolate(input$dataset), width = "100%"
      )
    })

    current <- shiny::reactive({
      ds <- datasets()
      nm <- input$dataset
      if (is.null(nm) || !nm %in% names(ds)) return(NULL)
      ds[[nm]]
    })

    available_stages <- shiny::reactive({
      datasets()
      phr_available_stages(current())
    })

    output$stage_ui <- shiny::renderUI({
      st <- available_stages()
      if (!length(st)) return(NULL)
      sel <- shiny::isolate(input$stage)
      if (is.null(sel) || !sel %in% st) sel <- st[1]
      shiny::div(
        style = "display:inline-block; vertical-align:middle; margin:0 8px;",
        shiny::radioButtons(ns("stage"), label = NULL, inline = TRUE,
                            choices = stats::setNames(st, vapply(st, tx, character(1))),
                            selected = sel)
      )
    })

    stage <- shiny::reactive({
      if (!is.null(input$stage) && input$stage %in% available_stages()) input$stage else "raw"
    })

    # Stage table with the object's UUID column moved to the far left.
    stage_frame <- shiny::reactive({
      obj <- current()
      shiny::req(obj)
      df <- phr_dataset_frame(obj, stage())
      shiny::req(df)
      uuid <- tryCatch(obj$get(field = "..uuid"), error = function(e) NULL)
      if (is.character(uuid) && length(uuid) == 1L && uuid %in% names(df)) {
        df <- df[, c(uuid, setdiff(names(df), uuid)), drop = FALSE]
      } else uuid <- NULL
      attr(df, "uuid") <- uuid
      df
    })

    output$filters <- shiny::renderUI({
      if (!length(datasets())) return(NULL)
      cols <- names(stage_frame())
      shiny::div(
        style = "display:flex; gap:12px; flex-wrap:wrap; margin-bottom:8px;",
        shiny::div(
          style = "min-width:240px; flex:1;",
          shiny::textInput(ns("col_search"), label = NULL, width = "100%",
                           value = shiny::isolate(input$col_search) %||% "",
                           placeholder = tx("Search columns..."))
        ),
        shiny::div(
          style = "min-width:200px;",
          shiny::selectInput(
            ns("filter_col"), label = NULL, width = "100%",
            choices = c(stats::setNames("", tx("Filter rows by column...")), cols),
            selected = shiny::isolate(input$filter_col)
          )
        ),
        shiny::div(
          style = "min-width:240px; flex:1;",
          shiny::textInput(ns("filter_val"), label = NULL, width = "100%",
                           value = shiny::isolate(input$filter_val) %||% "",
                           placeholder = tx("Value contains..."))
        )
      )
    })

    # Columns narrowed by the column search (UUID always kept), rows by value filter.
    view_frame <- shiny::reactive({
      df <- stage_frame()
      uuid <- attr(df, "uuid")
      fc <- input$filter_col %||% ""
      fv <- trimws(input$filter_val %||% "")
      if (nzchar(fc) && nzchar(fv) && fc %in% names(df)) {
        hit <- grepl(tolower(fv), tolower(as.character(df[[fc]])), fixed = TRUE)
        df <- df[which(hit), , drop = FALSE]
      }
      q <- tolower(trimws(input$col_search %||% ""))
      if (nzchar(q)) {
        keep <- grepl(q, tolower(names(df)), fixed = TRUE) | names(df) %in% uuid
        df <- df[, keep, drop = FALSE]
      }
      attr(df, "uuid") <- uuid
      df
    })

    output$dataset_info <- shiny::renderText({
      obj <- current()
      shiny::req(obj)
      df <- view_frame()
      paste0(class(obj)[1], " \u2022 ", format(nrow(df), big.mark = ","), " ", tx("rows"),
             " \u00d7 ", ncol(df), " ", tx("columns"),
             if (nrow(df) > max_rows) paste0(" \u2022 ", tx("showing first"), " ",
                                              format(max_rows, big.mark = ",")))
    })

    output$table <- rhandsontable::renderRHandsontable({
      df <- view_frame()
      shiny::req(ncol(df) > 0)
      fixed <- if (!is.null(attr(df, "uuid"))) 1L else 0L
      df <- phr_display_frame(utils::head(df, max_rows))
      tbl <- rhandsontable::rhandsontable(
        df, readOnly = TRUE, height = 520, rowHeaders = NULL,
        highlightRow = TRUE, highlightCol = TRUE, stretchH = "none"
      ) |>
        rhandsontable::hot_cols(manualColumnResize = TRUE,
                                format = "0.[########]", fixedColumnsLeft = fixed)
      # Sort arrow in each header (new Handsontable: indicator; old: sortIndicator)
      tbl$x$columnSorting <- list(indicator = TRUE, headerAction = TRUE, sortEmptyCells = TRUE)
      tbl$x$sortIndicator <- TRUE
      tbl
    })

    # ---- Imported Tool Viewer ----------------------------------------------
    output$tool_select_ui <- shiny::renderUI({
      tl <- tools_imported()
      if (!length(tl)) return(NULL)
      shiny::selectInput(
        ns("tool_pick"), label = NULL, choices = names(tl),
        selected = shiny::isolate(input$tool_pick), width = "100%"
      )
    })

    output$tool_sheet_ui <- shiny::renderUI({
      shiny::selectInput(
        ns("tool_sheet"), label = NULL, width = "100%",
        choices = stats::setNames(c("survey", "choices", "settings"),
                                  c(tx("Survey"), tx("Choices"), tx("Settings"))),
        selected = shiny::isolate(input$tool_sheet) %||% "survey"
      )
    })

    tool_frame <- shiny::reactive({
      tl <- tools_imported()
      nm <- input$tool_pick
      shiny::req(nm, nm %in% names(tl), input$tool_sheet)
      df <- phr_tool_field(tl[[nm]]$tool, input$tool_sheet)
      shiny::req(is.data.frame(df), ncol(df) > 0)
      df <- as.data.frame(df)
      fixed <- 0L
      if ("name" %in% names(df)) {
        df <- df[, c("name", setdiff(names(df), "name")), drop = FALSE]
        fixed <- 1L
      }
      attr(df, "fixed") <- fixed
      df
    })

    output$tool_filters <- shiny::renderUI({
      cols <- names(tool_frame())
      shiny::div(
        style = "display:flex; gap:12px; flex-wrap:wrap;",
        shiny::div(
          style = "min-width:240px; flex:1;",
          shiny::textInput(ns("tool_col_search"), label = NULL, width = "100%",
                           value = shiny::isolate(input$tool_col_search) %||% "",
                           placeholder = tx("Search columns..."))
        ),
        shiny::div(
          style = "min-width:200px;",
          shiny::selectInput(
            ns("tool_filter_col"), label = NULL, width = "100%",
            choices = c(stats::setNames("", tx("Filter rows by column...")), cols),
            selected = shiny::isolate(input$tool_filter_col)
          )
        ),
        shiny::div(
          style = "min-width:240px; flex:1;",
          shiny::textInput(ns("tool_filter_val"), label = NULL, width = "100%",
                           value = shiny::isolate(input$tool_filter_val) %||% "",
                           placeholder = tx("Value contains..."))
        )
      )
    })

    tool_view_frame <- shiny::reactive({
      df <- tool_frame()
      fc <- input$tool_filter_col %||% ""
      fv <- trimws(input$tool_filter_val %||% "")
      if (nzchar(fc) && nzchar(fv) && fc %in% names(df)) {
        hit <- grepl(tolower(fv), tolower(as.character(df[[fc]])), fixed = TRUE)
        df <- df[which(hit), , drop = FALSE]
      }
      q <- tolower(trimws(input$tool_col_search %||% ""))
      if (nzchar(q)) df <- df[, grepl(q, tolower(names(df)), fixed = TRUE) | names(df) == "name", drop = FALSE]
      df
    })

    output$tool_info <- shiny::renderText({
      df <- tool_view_frame()
      paste0(format(nrow(df), big.mark = ","), " ", tx("rows"), " \u00d7 ", ncol(df), " ", tx("columns"))
    })

    output$tool_table <- rhandsontable::renderRHandsontable({
      df <- tool_view_frame()
      shiny::req(ncol(df) > 0)
      fixed <- if (identical(names(df)[1], "name")) 1L else 0L
      df <- phr_display_frame(utils::head(df, max_rows))
      tbl <- rhandsontable::rhandsontable(
        df, readOnly = TRUE, height = 520, rowHeaders = NULL,
        highlightRow = TRUE, highlightCol = TRUE, stretchH = "none"
      ) |>
        rhandsontable::hot_cols(manualColumnResize = TRUE, fixedColumnsLeft = fixed)
      tbl$x$columnSorting <- list(indicator = TRUE, headerAction = TRUE, sortEmptyCells = TRUE)
      tbl$x$sortIndicator <- TRUE
      tbl
    })

    # ---- Import Datasets modal: one group per tool, one slot per dataset ------
    slots <- phr_data_slots(config)
    ds_parsed <- shiny::reactiveValues()

    shiny::observeEvent(input$open_import, {
      for (s in slots) ds_parsed[[s$key]] <- NULL
      go_to_import()
      shiny::showModal(import_manager_modal())
    })

    shared <- Filter(function(g) isTRUE(g$shared_file), config$groups)
    shared_ids <- vapply(shared, function(g) g$id, character(1))
    shared_src <- stats::setNames(vapply(shared, function(g) g$slots[[1]]$key, character(1)), shared_ids)
    src_key <- function(sl) if (sl$group %in% shared_ids) shared_src[[sl$group]] else sl$key
    has_file <- function(sl) identical(src_key(sl), sl$key)

    for (s in slots) local({
      sl <- s
      key <- sl$key
      skey <- src_key(sl)
      none <- "__none__"

      if (has_file(sl)) shiny::observeEvent(input[[paste0("dfile_", key)]], {
        f <- input[[paste0("dfile_", key)]]
        parsed <- tryCatch(phr_read_import_file(f$datapath[1], f$name[1]), error = function(e) e)
        if (inherits(parsed, "error") || !length(parsed)) {
          ds_parsed[[key]] <- NULL
          shiny::showNotification(
            paste(tx("Could not read the file:"), f$name[1],
                  if (inherits(parsed, "error")) conditionMessage(parsed)
                  else tx("No data sheets found.")),
            type = "error", duration = 10
          )
          return()
        }
        ds_parsed[[key]] <- list(file = f$name[1], sheets = parsed)
      })

      output[[paste0("dsel_", key)]] <- shiny::renderUI({
        p <- ds_parsed[[skey]]
        if (is.null(p)) {
          return(shiny::span(class = "text-muted", style = "grid-column: span 2;",
                             if (identical(skey, key)) tx("Select a file to choose its sheet.")
                             else tx(config$labels$load_parent_first)))
        }
        sheet_names <- names(p$sheets)
        hit <- if (nzchar(sl$pattern)) sheet_names[grepl(sl$pattern, tolower(sheet_names))] else character(0)
        guess <- if (length(hit)) hit[1] else if (!identical(skey, key)) NULL else sheet_names[1]
        choices <- stats::setNames(sheet_names, sheet_names)
        if (!identical(skey, key)) {
          choices <- c(stats::setNames(none, tx("(skip)")), choices)
        }
        shiny::tagList(
          shiny::textInput(
            ns(paste0("dname_", key)), NULL, width = "100%", placeholder = tx("Dataset name"),
            value = if (is.null(guess)) "" else if (identical(skey, key) && length(sheet_names) == 1L)
              tools::file_path_sans_ext(p$file) else guess
          ),
          shiny::selectInput(
            ns(paste0("dsheet_", key)), NULL, choices,
            selected = guess %||% none, width = "100%"
          )
        )
      })

      output[[paste0("dcols_", key)]] <- shiny::renderUI({
        p <- ds_parsed[[skey]]
        sh <- input[[paste0("dsheet_", key)]]
        if (is.null(p) || is.null(sh) || !sh %in% names(p$sheets)) return(NULL)
        cols <- names(p$sheets[[sh]])
        uuid_guess <- phr_guess_column(cols, config$uuid_patterns)
        hh_guess <- phr_guess_column(cols, config$link_patterns)
        shiny::tagList(
          shiny::selectInput(
            ns(paste0("duuid_", key)), NULL, width = "100%",
            choices = c(stats::setNames("__generate__", tx("(generate row IDs)")), cols),
            selected = uuid_guess %||% "__generate__"
          ),
          if (isTRUE(sl$link)) shiny::selectInput(
            ns(paste0("dhh_", key)), NULL, width = "100%",
            choices = c(stats::setNames(none, tx("(none)")), cols),
            selected = hh_guess %||% none
          )
        )
      })
    })

    import_manager_modal <- function() {
      contents <- function(id) shiny::uiOutput(
        ns(id), container = function(...) shiny::div(style = "display:contents;", ...)
      )
      head <- shiny::div(
        class = "phr-ds-grid phr-ds-head",
        shiny::span(tx("Data type")), shiny::span(tx("File")),
        shiny::span(tx("Dataset name")), shiny::span(tx("Sheet")),
        shiny::span(tx("Unique ID column")), shiny::span(tx(config$labels$link_id))
      )
      make_row <- function(s) {
        shiny::div(
          class = "phr-ds-grid phr-ds-row",
          shiny::span(class = "phr-ds-label", tx(s$label)),
          if (has_file(s)) shiny::fileInput(
            ns(paste0("dfile_", s$key)), label = NULL, width = "100%",
            buttonLabel = tx("Browse..."), placeholder = tx("No file"),
            accept = c(".xlsx", ".xls", ".xlsm", ".csv", ".txt")
          ) else shiny::span(class = "text-muted", style = "font-size:11px;", tx(config$labels$shared_file_note)),
          contents(paste0("dsel_", s$key)),
          contents(paste0("dcols_", s$key))
        )
      }
      hh_rows <- lapply(Filter(function(s) s$group %in% shared_ids, slots), make_row)
      other_groups <- lapply(Filter(function(g) !isTRUE(g$shared_file), config$groups),
        function(g) {
          mine <- Filter(function(s) identical(s$group, g$id), slots)
          shiny::div(class = "phr-ds-group",
                     shiny::div(class = "phr-ds-title", tx(g$title %||% g$id)),
                     lapply(mine, make_row))
        })
      tabs <- if (any(vapply(config$groups, function(g) !is.null(g$tab), logical(1)))) {
        # Apps that name a `tab` on their groups get one import tab per tab name.
        tab_names <- unique(vapply(config$groups, function(g) g$tab %||% g$title %||% g$id, character(1)))
        panels <- lapply(tab_names, function(tn) {
          gs <- Filter(function(g) identical(g$tab %||% g$title %||% g$id, tn), config$groups)
          body <- lapply(gs, function(g) {
            mine <- Filter(function(s) identical(s$group, g$id), slots)
            shiny::div(class = "phr-ds-group", lapply(mine, make_row))
          })
          shiny::tabPanel(tx(tn), shiny::div(style = "padding-top:6px;", head, body))
        })
        do.call(shiny::tabsetPanel, c(list(id = ns("import_tabs")), panels))
      } else shiny::tabsetPanel(
        id = ns("import_tabs"),
        shiny::tabPanel(tx(config$labels$parent_data), shiny::div(style = "padding-top:6px;", head, hh_rows)),
        shiny::tabPanel(tx(config$labels$other_tab), shiny::div(style = "padding-top:6px;", head, other_groups))
      )
      css <- shiny::tags$style(shiny::HTML("
        .modal-dialog:has(.phr-ds-modal){width:1250px;max-width:96%;}
        .phr-ds-modal .phr-ds-grid{display:grid;align-items:center;column-gap:8px;
          grid-template-columns:150px 1.1fr 1fr 1fr 1fr 1fr;}
        .phr-ds-modal .form-group{margin:0 !important;}
        .phr-ds-modal .phr-ds-row{padding:2px 0;border-bottom:1px solid #f0f0f0;}
        .phr-ds-modal .phr-ds-label{font-weight:600;font-size:12px;}
        .phr-ds-modal .phr-ds-head{font-size:11px;color:#777;font-weight:600;}
        .phr-ds-modal .phr-ds-title{font-weight:700;margin:8px 0 2px;border-bottom:2px solid #ddd;}
        .phr-ds-modal .shiny-input-container .input-group{flex-wrap:nowrap;}
        .phr-ds-modal .progress{height:3px;margin:0;}
        .phr-ds-modal .form-control,.phr-ds-modal .btn{height:28px;padding:2px 8px;font-size:12px;}
        .phr-ds-modal .selectize-input{min-height:28px;padding:4px 8px;}
      "))

      shiny::modalDialog(
        title = tx("Import Dataset(s)"),
        size = "l", easyClose = FALSE,
        shiny::div(
          class = "phr-ds-modal", css,
          shiny::p(class = "text-muted", style = "margin:0 0 4px;",
                   tx(config$labels$import_help)),
          tabs
        ),
        footer = shiny::tagList(
          shiny::modalButton(tx("Cancel")),
          shiny::actionButton(ns("confirm_import"), tx("Import"), class = "btn-primary")
        )
      )
    }

    # ---- build Data objects and store them in the session -------------------
    run_import <- function() {
      existing <- shiny::isolate(datasets())
      added <- character(0)
      problems <- character(0)
      none <- function(x) is.null(x) || identical(x, "__none__")

      new_objs <- list()
      for (sl in slots) {
        fl <- ds_parsed[[src_key(sl)]]
        if (is.null(fl)) next
        sheet <- input[[paste0("dsheet_", sl$key)]]
        if (none(sheet) || !sheet %in% names(fl$sheets)) next
        df <- fl$sheets[[sheet]]
        nm <- trimws(input[[paste0("dname_", sl$key)]] %||% "")
        if (!nzchar(nm)) nm <- sheet
        base <- nm
        k <- 1L
        while (nm %in% c(names(existing), added)) {
          k <- k + 1L
          nm <- paste0(base, " (", k, ")")
        }

        uuid_col <- input[[paste0("duuid_", sl$key)]] %||% "__generate__"
        if (identical(uuid_col, "__generate__")) {
          uuid_col <- if ("uuid" %in% names(df)) "row_uuid" else "uuid"
          df[[uuid_col]] <- as.character(seq_len(nrow(df)))
        }
        gen <- phr_get_class(sl$class)
        args <- list(data = df, dataset_name = nm, uuid = uuid_col)
        # Optional constructor arguments declared on the slot (e.g. a type).
        if (is.list(sl$args)) args <- utils::modifyList(args, sl$args)
        hh_col <- input[[paste0("dhh_", sl$key)]]
        if (isTRUE(sl$link) && !is.null(hh_col) && !identical(hh_col, "__none__")) {
          args$hh_uuid <- hh_col
        }

        obj <- tryCatch(do.call(gen$new, args), error = function(e) e)
        if (inherits(obj, "error") || !inherits(obj, "Data")) {
          problems <- c(problems, paste0(
            nm, ": ", if (inherits(obj, "error")) conditionMessage(obj)
            else tx("the dataset could not be created. Check the unique ID column.")
          ))
          next
        }
        diag_res <- tryCatch({
          tryCatch(obj$.__enclos_env__$private$..map_schema_vars(stage = "raw"), error = function(e) NULL)
          obj$data_diagnose(stage = "raw")
        }, error = function(e) e)
        if (inherits(diag_res, "error")) {
          problems <- c(problems, paste0(nm, " (", tx("Diagnose"), "): ", conditionMessage(diag_res)))
        }
        existing[[nm]] <- obj
        new_objs[[nm]] <- list(type = sl$key, obj = obj, group = sl$group)
        added <- c(added, nm)
      }

      problems <- c(problems, phr_link_datasets(new_objs, existing, config))

      if (length(problems)) {
        shiny::showNotification(paste(problems, collapse = "\n"), type = "error", duration = 15)
      }
      if (length(added)) {
        if (length(existing) > length(shiny::isolate(datasets()))) {
          phr_session$set_module("datasets", existing)
        }
        shiny::showNotification(
          paste(tx("Imported:"), paste(added, collapse = ", ")), type = "message"
        )
        if (length(existing)) shiny::updateSelectInput(session, "dataset", selected = utils::tail(names(existing), 1))
        shiny::removeModal()
      } else if (!length(problems)) {
        shiny::showNotification(tx("No sheets were selected for import."), type = "warning")
      }
    }

    # Any unexpected failure stops the import; phr_try logs it to the session
    # change log (via the phrutils sink) and notifies the user, instead of
    # crashing the app.
    shiny::observeEvent(input$confirm_import, {
      phrutils::phr_try(
        run_import(),
        on_error = "warn",
        origin = "Data Import: confirm_import",
        hint = tx("Check the selected files, sheets and ID columns, then try again.")
      )
    })
    tool_defs <- config$tools

    guess_role <- function(sheets, role) {
      hit <- names(sheets)[tolower(trimws(names(sheets))) == role]
      if (length(hit)) hit[1] else "__none__"
    }

    tool_parsed <- shiny::reactiveValues()

    shiny::observeEvent(input$open_tool_import, {
      for (d in tool_defs) tool_parsed[[d$name]] <- NULL
      go_to_import()
      shiny::showModal(tool_import_modal())
    })

    # One file picker + sheet mapping per tool type.
    for (d in tool_defs) local({
      role <- d$name
      file_id <- paste0("tfile_", role)

      shiny::observeEvent(input[[file_id]], {
        f <- input[[file_id]]
        parsed <- tryCatch(phr_read_import_file(f$datapath[1], f$name[1]), error = function(e) e)
        if (inherits(parsed, "error") || !length(parsed)) {
          tool_parsed[[role]] <- NULL
          shiny::showNotification(
            paste(tx("Could not read the file:"), f$name[1],
                  if (inherits(parsed, "error")) conditionMessage(parsed)
                  else tx("No data sheets found.")),
            type = "error", duration = 10
          )
          return()
        }
        tool_parsed[[role]] <- list(file = f$name[1], sheets = parsed)
      })

      output[[paste0("tsheets_", role)]] <- shiny::renderUI({
        p <- tool_parsed[[role]]
        if (is.null(p)) {
          return(shiny::span(class = "text-muted", tx("Select a file to choose its sheets.")))
        }
        sheet_choices <- c(stats::setNames("__none__", tx("(none)")),
                           stats::setNames(names(p$sheets), names(p$sheets)))
        pick <- function(kind, label) {
          shiny::column(3, shiny::selectInput(
            ns(paste0("t", kind, "_", role)), label, sheet_choices,
            selected = guess_role(p$sheets, kind), width = "100%"
          ))
        }
        shiny::fluidRow(
          pick("survey", tx("Survey sheet")),
          shiny::column(3, shiny::textInput(
            ns(paste0("tname_", role)), tx("Tool name"), width = "100%",
            value = tools::file_path_sans_ext(p$file)
          )),
          pick("choices", tx("Choices sheet")),
          pick("settings", tx("Settings sheet (optional)"))
        )
      })
    })

    tool_import_modal <- function() {
      blocks <- lapply(tool_defs, function(d) {
        shiny::div(
          style = "border-bottom:1px solid #e5e5e5; padding-bottom:6px; margin-bottom:10px;",
          shiny::h5(shiny::strong(tx(d$label))),
          shiny::fluidRow(
            shiny::column(5, shiny::fileInput(
              ns(paste0("tfile_", d$name)), label = NULL, width = "100%",
              buttonLabel = tx("Browse..."), placeholder = tx("No file selected"),
              accept = c(".xlsx", ".xls", ".xlsm")
            )),
            shiny::column(7, shiny::uiOutput(ns(paste0("tsheets_", d$name))))
          )
        )
      })

      shiny::modalDialog(
        title = tx("Import Data Collection Tool(s)"),
        size = "l", easyClose = FALSE,
        shiny::p(class = "text-muted",
                 tx("For each tool type you want to import, select its Excel file, then choose the sheets holding the survey, choices and (optionally) settings. Tool types without a file are ignored.")),
        blocks,
        footer = shiny::tagList(
          shiny::modalButton(tx("Cancel")),
          shiny::actionButton(ns("confirm_tool_import"), tx("Import"), class = "btn-primary")
        )
      )
    }

    shiny::observeEvent(input$confirm_tool_import, {
      existing <- shiny::isolate(tools_imported())
      added <- character(0)
      problems <- character(0)
      last_tool <- NULL
      none <- function(x) is.null(x) || identical(x, "__none__")

      for (d in tool_defs) {
        type <- d$name
        fl <- tool_parsed[[type]]
        if (is.null(fl)) next
        s_sv <- input[[paste0("tsurvey_", type)]]
        s_ch <- input[[paste0("tchoices_", type)]]
        s_st <- input[[paste0("tsettings_", type)]]
        picked <- c(s_sv, s_ch, s_st)
        if (none(s_sv) || none(s_ch) || anyDuplicated(picked[!vapply(picked, none, logical(1))])) {
          problems <- c(problems, paste0(
            tx(d$label), ": ", tx("assign a different sheet to survey and choices (settings is optional).")
          ))
          next
        }
        settings <- if (none(s_st)) NULL else fl$sheets[[s_st]]
        tool_name <- trimws(input[[paste0("tname_", type)]] %||% "")
        if (!nzchar(tool_name)) tool_name <- tools::file_path_sans_ext(fl$file)
        tool <- tryCatch(
          phr::Tool$new(name = tool_name,
                        survey = fl$sheets[[s_sv]],
                        choices = fl$sheets[[s_ch]],
                        settings = settings),
          error = function(e) e
        )
        if (inherits(tool, "error")) {
          problems <- c(problems, paste0(tx(d$label), ": ", conditionMessage(tool)))
          next
        }
        # Re-importing a tool type replaces the previous version.
        old <- vapply(existing, function(e) identical(e$tool_type, type), logical(1))
        existing <- existing[!old]
        nm <- tool_name
        k <- 1L
        while (nm %in% c(names(existing), added)) {
          k <- k + 1L
          nm <- paste0(tool_name, " (", k, ")")
        }
        existing[[nm]] <- list(tool_type = type, file = fl$file, tool = tool)
        added <- c(added, nm)
        last_tool <- tool
      }

      if (length(problems)) {
        shiny::showNotification(paste(problems, collapse = "\n"), type = "error", duration = 15)
      }
      if (length(added)) {
        phr_session$set_module("imported_tools", existing)
        # Keep the latest tool available to modules that use a single tool.
        phr_session$set_module("imported_tool", last_tool)
        shiny::showNotification(
          paste(tx("Imported:"), paste(added, collapse = ", ")), type = "message"
        )
        shiny::removeModal()
      } else if (!length(problems)) {
        shiny::showNotification(tx("No tools were selected for import."), type = "warning")
      }
    })

    # ---- remove a dataset ----------------------------------------------------
    shiny::observeEvent(input$remove_dataset, {
      shiny::req(input$dataset)
      shiny::showModal(shiny::modalDialog(
        title = tx("Remove dataset"), size = "s",
        paste(tx("Remove this dataset from the project?"), input$dataset),
        footer = shiny::tagList(
          shiny::modalButton(tx("Cancel")),
          shiny::actionButton(ns("confirm_remove"), tx("Remove dataset"), class = "btn-danger")
        )
      ))
    })

    shiny::observeEvent(input$confirm_remove, {
      ds <- shiny::isolate(datasets())
      ds[[input$dataset]] <- NULL
      phr_session$set_module("datasets", ds)
      shiny::removeModal()
    })
  })
}