#' Livelihoods mapping editor
#'
#' A modal editor (opened from the "Settings > Customize Livelihoods" menu item)
#' where the user maps data variables (columns), or specific values of them,
#' from an imported dataset to the livelihood categories the app defines
#' (see [phr_livelihoods_category_choices()]). The mapping is stored in the
#' [PHRSession] and saved with the project; read it with
#' [phr_get_livelihoods_mapping()].
#'
#' The editor has a mapping table (editable, with a drop-down for the category)
#' and a helper panel to pick a variable and values of the selected dataset and
#' add them to the table. Changes are only stored when "Save" is pressed.
#'
#' [phr_shell_server()] registers this module automatically when the app
#' configured `livelihoods` in [phr_configure_session()]; call it directly
#' only for a custom menu.
#'
#' @param id Module id.
#' @param lang_r Reactive returning the active UI language.
#' @param open Function returning a value that changes whenever the modal
#'   should open (e.g. `function() input$customize_livelihoods_btn`). The
#'   initial `NULL` does not open it.
#' @param datasets_module Session module key holding the named list of
#'   `phr::Data` objects the user can pick variables from.
#' @return Side effects only (the modal and its observers).
#' @seealso [phr_get_livelihoods_mapping()], [phr_set_livelihoods_mapping()]
#' @export
mod_phr_livelihoods_server <- function(id, lang_r = function() "en",
                                       open = function() NULL,
                                       datasets_module = "datasets") {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    phr_session <- phr_get_session(session)
    tx <- function(x) phrutils::phr_txt(x, lang = lang_r(), default = gsub("\\{", "{{", x))
    categories <- phr_livelihoods_category_choices()

    datasets_r <- phr_session$get_module_reactive(datasets_module)
    datasets <- shiny::reactive({
      ds <- tryCatch(datasets_r(), error = function(e) NULL)
      if (is.list(ds)) ds[vapply(ds, function(o) is.function(o$get_data), logical(1))] else list()
    })

    work <- shiny::reactiveVal(phr_livelihoods_normalize(NULL))
    table_version <- shiny::reactiveVal(0L)
    selected_rows <- shiny::reactiveVal(integer(0))
    status <- shiny::reactiveVal(NULL)

    refresh_table <- function() table_version(table_version() + 1L)

    shiny::observeEvent(open(), {
      shiny::req(open())
      work(phr_get_livelihoods_mapping(session))
      selected_rows(integer(0))
      status(NULL)
      refresh_table()
      ds <- datasets()
      shiny::showModal(phr_livelihoods_modal(ns, tx, names(ds), categories))
    }, ignoreInit = TRUE)

    # ---- data reference helpers ------------------------------------------
    current_obj <- shiny::reactive({
      ds <- datasets()
      nm <- input$lm_dataset
      if (is.null(nm) || !nm %in% names(ds)) NULL else ds[[nm]]
    })

    stages <- shiny::reactive(phr_available_stages(current_obj()))

    output$lm_stage_ui <- shiny::renderUI({
      st <- stages()
      if (!length(st)) return(NULL)
      shiny::selectInput(ns("lm_stage"), label = NULL, width = "100%",
                         choices = stats::setNames(st, vapply(st, tx, character(1))),
                         selected = st[length(st)])
    })

    data_frame <- shiny::reactive({
      obj <- current_obj()
      st <- input$lm_stage
      if (is.null(obj) || is.null(st) || !st %in% stages()) return(NULL)
      df <- tryCatch(obj$get_data(st), error = function(e) NULL)
      if (is.data.frame(df)) df else NULL
    })

    output$lm_no_data <- shiny::renderUI({
      if (is.null(data_frame())) {
        shiny::p(class = "text-muted",
                 tx("Import a dataset to pick variables and values from it. You can still type mappings directly in the table."))
      }
    })

    output$lm_pick_ui <- shiny::renderUI({
      df <- data_frame()
      shiny::req(df)
      shiny::tagList(
        shiny::selectizeInput(ns("lm_variable"), tx("Variable (column)"),
                              choices = c("", names(df)), width = "100%"),
        shiny::selectizeInput(ns("lm_values"), tx("Values (leave empty for the whole variable)"),
                              choices = NULL, multiple = TRUE, width = "100%"),
        shiny::selectInput(ns("lm_category"), tx("Livelihood category"),
                           choices = categories, width = "100%"),
        shiny::checkboxInput(ns("lm_any_dataset"), tx("Apply to any dataset"), value = FALSE),
        shiny::actionButton(ns("lm_add"), tx("Add to mapping"),
                            icon = shiny::icon("plus"), class = "btn-primary")
      )
    })

    shiny::observeEvent(input$lm_variable, {
      df <- data_frame()
      v <- input$lm_variable
      if (is.null(df) || is.null(v) || !v %in% names(df)) {
        shiny::updateSelectizeInput(session, "lm_values", choices = character(0), server = TRUE)
        return()
      }
      u <- sort(unique(as.character(df[[v]])))
      u <- u[!is.na(u) & nzchar(u)]
      shiny::updateSelectizeInput(session, "lm_values", choices = utils::head(u, 1000L),
                                  selected = character(0), server = TRUE)
    }, ignoreInit = TRUE)

    output$lm_ref_table <- rhandsontable::renderRHandsontable({
      df <- data_frame()
      shiny::req(df)
      ref <- phr_data_reference(df, input$lm_search %||% "")
      shiny::req(!is.null(ref))
      rhandsontable::rhandsontable(ref, readOnly = TRUE, rowHeaders = NULL,
                                   height = 260, stretchH = "all", width = NULL) |>
        rhandsontable::hot_cols(manualColumnResize = TRUE, columnSorting = TRUE)
    })

    shiny::observeEvent(input$lm_add, {
      v <- input$lm_variable
      shiny::req(nzchar(v %||% ""), input$lm_category)
      ds <- if (isTRUE(input$lm_any_dataset)) NA_character_ else input$lm_dataset
      work(phr_livelihoods_add_rows(work(), dataset = ds, variable = v,
                                    values = input$lm_values, category = input$lm_category))
      status(NULL)
      refresh_table()
    })

    # ---- mapping table -------------------------------------------------------
    output$lm_table <- rhandsontable::renderRHandsontable({
      table_version()
      m <- shiny::isolate(work())
      ds_names <- c("", names(shiny::isolate(datasets())))
      m[is.na(m)] <- ""
      names(m) <- c("dataset", "variable", "value", "category")
      rhandsontable::rhandsontable(m, rowHeaders = NULL, stretchH = "all", height = 360,
                                   colHeaders = c(tx("Dataset"), tx("Variable"), tx("Value"), tx("Category"))) |>
        rhandsontable::hot_col(1, type = "dropdown", source = ds_names, strict = FALSE) |>
        rhandsontable::hot_col(2, type = "text") |>
        rhandsontable::hot_col(3, type = "text") |>
        rhandsontable::hot_col(4, type = "dropdown", source = c("", categories),
                               strict = TRUE, allowInvalid = FALSE)
    })

    shiny::observeEvent(input$lm_table, {
      x <- tryCatch(rhandsontable::hot_to_r(input$lm_table), error = function(e) NULL)
      if (is.data.frame(x) && ncol(x) == 4L) {
        names(x) <- c("dataset", "variable", "value", "category")
        work(phr_livelihoods_normalize(x))
      }
    })

    shiny::observeEvent(input$lm_table_select, {
      sel <- input$lm_table_select$select
      rows <- if (is.null(sel$r)) integer(0) else seq(min(sel$r, sel$r2), max(sel$r, sel$r2))
      selected_rows(rows)
    })

    shiny::observeEvent(input$lm_add_row, {
      work(rbind(work(), phr_livelihoods_normalize(
        data.frame(dataset = NA, variable = NA, value = NA, category = NA)
      )))
      refresh_table()
    })

    shiny::observeEvent(input$lm_del_row, {
      rows <- selected_rows()
      m <- work()
      rows <- rows[rows >= 1 & rows <= nrow(m)]
      shiny::req(length(rows) > 0)
      work(m[-rows, , drop = FALSE])
      selected_rows(integer(0))
      refresh_table()
    })

    shiny::observeEvent(input$lm_default, {
      work(phr_default_livelihoods_mapping())
      status(NULL)
      refresh_table()
    })

    output$lm_status <- shiny::renderUI({
      st <- status()
      if (is.null(st)) {
        return(shiny::p(class = "text-muted",
                        sprintf(tx("%d mapping row(s)."), nrow(work()))))
      }
      phr_alert(st$msg, status = st$type)
    })

    shiny::observeEvent(input$lm_save, {
      m <- phr_livelihoods_unique(work())
      problems <- character(0)
      if (anyNA(m$variable)) problems <- c(problems, tx("Every row needs a variable."))
      if (anyNA(m$category)) problems <- c(problems, tx("Every row needs a category."))
      if (length(problems)) {
        status(list(type = "error", msg = paste(problems, collapse = " ")))
        return()
      }
      res <- tryCatch(phr_set_livelihoods_mapping(m, session), error = function(e) e)
      if (inherits(res, "error")) {
        status(list(type = "error", msg = conditionMessage(res)))
        return()
      }
      shiny::removeModal()
      shiny::showNotification(tx("Livelihoods mapping saved."), type = "message")
    })
  })
}

phr_livelihoods_modal <- function(ns, tx, dataset_names, categories) {
  has_data <- length(dataset_names) > 0
  shiny::modalDialog(
    title = tx("Customize Livelihoods"), size = "l", easyClose = FALSE,
    shiny::tags$script(shiny::HTML("$(document).one('shown.bs.modal', function(){ setTimeout(function(){ window.dispatchEvent(new Event('resize')); }, 250); });")),
    shiny::p(class = "text-muted",
             tx("Map variables, or specific values of them, to a livelihood category. Leave the value empty to map the whole variable.")),
    shiny::uiOutput(ns("lm_status")),
    shiny::fluidRow(
      shiny::column(
        7,
        phr_toolbar(
          shiny::actionButton(ns("lm_add_row"), tx("Add row"), icon = shiny::icon("plus")),
          shiny::actionButton(ns("lm_del_row"), tx("Remove selected rows"), icon = shiny::icon("minus")),
          shiny::actionButton(ns("lm_default"), tx("Reset to default"), icon = shiny::icon("rotate-left"))
        ),
        rhandsontable::rHandsontableOutput(ns("lm_table"), width = "100%", height = "auto")
      ),
      shiny::column(
        5,
        shiny::strong(tx("Pick from imported data")),
        if (has_data) {
          shiny::fluidRow(
            shiny::column(7, shiny::selectInput(
              ns("lm_dataset"), label = NULL, choices = dataset_names, width = "100%")),
            shiny::column(5, shiny::uiOutput(ns("lm_stage_ui")))
          )
        },
        shiny::uiOutput(ns("lm_no_data")),
        shiny::uiOutput(ns("lm_pick_ui")),
        if (has_data) {
          shiny::tagList(
            shiny::hr(),
            shiny::textInput(ns("lm_search"), label = NULL, width = "100%",
                             placeholder = tx("Filter columns or values...")),
            rhandsontable::rHandsontableOutput(ns("lm_ref_table"), width = "100%", height = "auto")
          )
        }
      )
    ),
    footer = shiny::tagList(
      shiny::modalButton(tx("Cancel")),
      shiny::actionButton(ns("lm_save"), tx("Save"), icon = shiny::icon("save"), class = "btn-primary")
    )
  )
}
