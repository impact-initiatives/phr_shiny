#' Context settings editor
#'
#' A modal (opened from the "Settings > Context Settings" menu item) with
#' three tabs where the user sets what is specific to the context of the
#' assessment:
#' \enumerate{
#'   \item **Demographics**: default values for the expected demographics of
#'     the population, overall or per stratum (sex ratio, % of the population
#'     in 5-year age bins, % of the under-5 population in 6-month age bins,
#'     in/out-migration per 1000 per month, birth rate per 1000 per year and
#'     death rate per 10,000 per day, overall or by 5-year age group). See
#'     [phr_get_demographics()].
#'   \item **Livelihoods**: the livelihoods mapping
#'     (see [phr_get_livelihoods_mapping()]).
#'   \item **WASH**: assign questions, or response options, to improved or
#'     unimproved water sources and sanitation facilities (see
#'     [phr_get_wash_mapping()]).
#' }
#' Each tab has its own Save button.
#'
#' [phr_shell_server()] registers this module automatically for the menu item
#' with input id `context_settings_btn` (the legacy
#' `customize_livelihoods_btn` also opens it, on the Livelihoods tab).
#'
#' @inheritParams mod_phr_livelihoods_server
#' @param open Function returning a value that changes whenever the modal
#'   should open. The initial `NULL` does not open it.
#' @param open_tab Optional function returning the tab to select on opening
#'   (`"demographics"`, `"livelihoods"` or `"wash"`).
#' @return Side effects only.
#' @export
mod_phr_context_settings_server <- function(id, lang_r = function() "en",
                                            open = function() NULL,
                                            open_tab = function() "demographics",
                                            datasets_module = "datasets") {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    phr_session <- phr_get_session(session)
    tx <- function(x) phrutils::phr_txt(x, lang = lang_r(), default = gsub("\\{", "{{", x))
    rows <- phr_demographics_rows()

    datasets_r <- phr_session$get_module_reactive(datasets_module)
    dataset_names <- function() {
      ds <- tryCatch(datasets_r(), error = function(e) NULL)
      if (is.list(ds)) names(ds)[vapply(ds, function(o) is.function(o$get_data), logical(1))] else character(0)
    }

    reload <- shiny::reactiveVal(0L)
    demo <- shiny::reactiveVal(phr_demographics_default())
    demo_version <- shiny::reactiveVal(0L)
    demo_status <- shiny::reactiveVal(NULL)

    # ---- embedded mapping editors (nested namespaces) -------------------------
    shiny::moduleServer("livelihoods", function(input, output, session) {
      phr_mapping_editor_init(
        input, output, session, lang_r = lang_r, reload = reload,
        datasets_module = datasets_module, standalone = FALSE
      )
    })
    shiny::moduleServer("wash", function(input, output, session) {
      phr_mapping_editor_init(
        input, output, session, lang_r = lang_r, reload = reload,
        datasets_module = datasets_module, standalone = FALSE,
        categories = phr_wash_category_choices(),
        get_mapping = phr_get_wash_mapping,
        save_mapping = phr_set_wash_mapping,
        default_mapping = phr_default_wash_mapping,
        saved_msg = "WASH mapping saved."
      )
    })

    shiny::observeEvent(open(), {
      shiny::req(open())
      demo(phr_get_demographics(session))
      demo_status(NULL)
      demo_version(demo_version() + 1L)
      reload(reload() + 1L)
      tab <- tryCatch(open_tab(), error = function(e) "demographics")
      shiny::showModal(phr_context_settings_modal(
        ns, tx, dataset_names(), phr_livelihoods_category_choices(),
        selected = tab %||% "demographics", demographics = demo()
      ))
    }, ignoreInit = TRUE)

    # ---- demographics ---------------------------------------------------------
    shiny::observeEvent(input$ctx_scope, {
      d <- demo()
      d$scope <- input$ctx_scope
      if (identical(d$scope, "strata") && nzchar(input$ctx_strata %||% "")) {
        d$strata <- phr_parse_strata(input$ctx_strata)
        d <- phr_demographics_resize(d)
      }
      demo(d)
      demo_version(demo_version() + 1L)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$ctx_death_mode, {
      d <- demo()
      d$death_mode <- input$ctx_death_mode
      demo(d)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$ctx_apply_strata, {
      d <- demo()
      d$strata <- phr_parse_strata(input$ctx_strata)
      demo(phr_demographics_resize(d))
      demo_version(demo_version() + 1L)
    })

    output$ctx_death_tables <- shiny::renderUI({
      if (identical(input$ctx_death_mode, "age")) {
        rhandsontable::rHandsontableOutput(ns("ctx_tbl_death_age"), width = "100%", height = "auto")
      } else {
        rhandsontable::rHandsontableOutput(ns("ctx_tbl_death_overall"), width = "100%", height = "auto")
      }
    })

    output$ctx_strata_warning <- shiny::renderUI({
      d <- demo()
      if (identical(d$scope, "strata") && !length(d$strata)) {
        shiny::p(class = "text-warning",
                 tx("Enter at least one stratum name and press 'Apply strata'."))
      }
    })

    render_demo_table <- function(name) {
      rhandsontable::renderRHandsontable({
        demo_version()
        d <- shiny::isolate(demo())
        cols <- phr_demographics_columns(d)
        df <- d$tables[[name]][, cols, drop = FALSE]
        rownames(df) <- vapply(unname(rows[[name]]), tx, character(1))
        rhandsontable::rhandsontable(df, rowHeaders = rownames(df), stretchH = "all",
                                     rowHeaderWidth = 260, height = NULL) |>
          rhandsontable::hot_cols(type = "numeric", format = "0.[00]",
                                  allowInvalid = FALSE, strict = TRUE)
      })
    }
    for (nm in names(rows)) {
      local({
        name <- nm
        id <- paste0("ctx_tbl_", name)
        output[[id]] <- render_demo_table(name)
        shiny::observeEvent(input[[id]], {
          x <- tryCatch(rhandsontable::hot_to_r(input[[id]]), error = function(e) NULL)
          d <- shiny::isolate(demo())
          cols <- phr_demographics_columns(d)
          if (is.data.frame(x) && nrow(x) == nrow(d$tables[[name]]) && ncol(x) == length(cols)) {
            for (i in seq_along(cols)) {
              d$tables[[name]][[cols[i]]] <- suppressWarnings(as.numeric(x[[i]]))
            }
            demo(d)
          }
        })
      })
    }

    output$ctx_demo_status <- shiny::renderUI({
      st <- demo_status()
      if (!is.null(st)) phr_alert(st$msg, status = st$type)
    })

    shiny::observeEvent(input$ctx_demo_reset, {
      demo(phr_demographics_default())
      shiny::updateRadioButtons(session, "ctx_scope", selected = "overall")
      shiny::updateRadioButtons(session, "ctx_death_mode", selected = "overall")
      shiny::updateTextInput(session, "ctx_strata", value = "")
      demo_status(NULL)
      demo_version(demo_version() + 1L)
    })

    shiny::observeEvent(input$ctx_demo_save, {
      d <- demo()
      if (identical(d$scope, "strata") && !length(d$strata)) {
        demo_status(list(type = "error", msg = tx("Enter at least one stratum name and press 'Apply strata'.")))
        return()
      }
      res <- tryCatch(phr_set_demographics(d, session), error = function(e) e)
      if (inherits(res, "error")) {
        demo_status(list(type = "error", msg = conditionMessage(res)))
        return()
      }
      demo_status(list(type = "success", msg = tx("Demographics saved.")))
      shiny::showNotification(tx("Demographics saved."), type = "message")
    })
  })
}

phr_context_settings_modal <- function(ns, tx, dataset_names, categories,
                                       selected = "demographics", demographics) {
  lns <- function(id) ns(paste0("livelihoods-", id))
  wns <- function(id) ns(paste0("wash-", id))
  if (!selected %in% c("demographics", "livelihoods", "wash")) selected <- "demographics"
  shiny::modalDialog(
    title = tx("Context Settings"), size = "l", easyClose = FALSE,
    shiny::tags$script(shiny::HTML("$(document).one('shown.bs.modal', function(){ setTimeout(function(){ window.dispatchEvent(new Event('resize')); }, 250); });")),
    shiny::tabsetPanel(
      id = ns("ctx_tabs"), selected = selected,
      shiny::tabPanel(
        tx("Demographics"), value = "demographics",
        phr_demographics_panel(ns, tx, demographics)
      ),
      shiny::tabPanel(
        tx("Livelihoods"), value = "livelihoods",
        phr_mapping_panel(
          lns, tx, dataset_names, with_save = TRUE,
          description = tx("Map variables, or specific values of them, to a livelihood category. Leave the value empty to map the whole variable.")
        )
      ),
      shiny::tabPanel(
        tx("WASH"), value = "wash",
        phr_mapping_panel(
          wns, tx, dataset_names, with_save = TRUE,
          description = tx("Assign questions, or specific response options, to improved or unimproved water sources and sanitation facilities. Leave the value empty to assign the whole question.")
        )
      ),
      # Handsontable needs a resize when a hidden tab is shown.
      shiny::tags$script(shiny::HTML("$(document).on('shown.bs.tab', function(){ window.dispatchEvent(new Event('resize')); });"))
    ),
    footer = shiny::modalButton(tx("Close"))
  )
}

phr_demographics_panel <- function(ns, tx, demographics) {
  shiny::tagList(
    shiny::p(class = "text-muted",
             tx("Set default values for the expected demographics of the population. Leave a cell empty when unknown.")),
    shiny::uiOutput(ns("ctx_demo_status")),
    shiny::fluidRow(
      shiny::column(
        4,
        shiny::radioButtons(
          ns("ctx_scope"), tx("Apply settings"),
          choices = stats::setNames(c("overall", "strata"),
                                    c(tx("Overall"), tx("Per stratum"))),
          selected = demographics$scope)
      ),
      shiny::column(
        8,
        shiny::conditionalPanel(
          condition = sprintf("input['%s'] == 'strata'", ns("ctx_scope")),
          shiny::textInput(ns("ctx_strata"), tx("Strata (comma separated)"),
                           value = paste(demographics$strata, collapse = ", "),
                           width = "100%"),
          shiny::actionButton(ns("ctx_apply_strata"), tx("Apply strata"),
                              icon = shiny::icon("check")),
          shiny::uiOutput(ns("ctx_strata_warning"))
        )
      )
    ),
    shiny::h5(tx("Sex (% of population)")),
    rhandsontable::rHandsontableOutput(ns("ctx_tbl_sex"), width = "100%", height = "auto"),
    shiny::h5(tx("Migration and births")),
    rhandsontable::rHandsontableOutput(ns("ctx_tbl_scalars"), width = "100%", height = "auto"),
    shiny::h5(tx("Population by 5-year age group (% of population)")),
    rhandsontable::rHandsontableOutput(ns("ctx_tbl_age"), width = "100%", height = "auto"),
    shiny::h5(tx("Under-5 population by 6-month age group (% of under-5 population)")),
    rhandsontable::rHandsontableOutput(ns("ctx_tbl_u5"), width = "100%", height = "auto"),
    shiny::h5(tx("Death rate (per 10,000 per day)")),
    shiny::radioButtons(
      ns("ctx_death_mode"), label = NULL, inline = TRUE,
      choices = stats::setNames(c("overall", "age"),
                                c(tx("Overall"), tx("By 5-year age group"))),
      selected = demographics$death_mode),
    shiny::uiOutput(ns("ctx_death_tables")),
    shiny::hr(),
    phr_toolbar(
      shiny::actionButton(ns("ctx_demo_reset"), tx("Reset to default"), icon = shiny::icon("rotate-left")),
      shiny::actionButton(ns("ctx_demo_save"), tx("Save"), icon = shiny::icon("save"), class = "btn-primary")
    )
  )
}

# Body of a mapping editor: mapping table (left) and picker from imported data
# (right). `ns` is the namespace function of the editor.
#' @noRd
phr_mapping_panel <- function(ns, tx, dataset_names, description = NULL,
                              with_save = FALSE) {
  has_data <- length(dataset_names) > 0
  shiny::tagList(
    if (!is.null(description)) shiny::p(class = "text-muted", description),
    shiny::uiOutput(ns("lm_status")),
    shiny::fluidRow(
      shiny::column(
        7,
        phr_toolbar(
          shiny::actionButton(ns("lm_add_row"), tx("Add row"), icon = shiny::icon("plus")),
          shiny::actionButton(ns("lm_del_row"), tx("Remove selected rows"), icon = shiny::icon("minus")),
          shiny::actionButton(ns("lm_default"), tx("Reset to default"), icon = shiny::icon("rotate-left")),
          if (with_save) {
            shiny::actionButton(ns("lm_save"), tx("Save"), icon = shiny::icon("save"), class = "btn-primary")
          }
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
    )
  )
}

phr_livelihoods_modal <- function(ns, tx, dataset_names, categories,
                                  description = NULL, title = "Customize Livelihoods") {
  shiny::modalDialog(
    title = tx(title), size = "l", easyClose = FALSE,
    shiny::tags$script(shiny::HTML("$(document).one('shown.bs.modal', function(){ setTimeout(function(){ window.dispatchEvent(new Event('resize')); }, 250); });")),
    phr_mapping_panel(
      ns, tx, dataset_names,
      description = description %||% tx("Map variables, or specific values of them, to a livelihood category. Leave the value empty to map the whole variable.")
    ),
    footer = shiny::tagList(
      shiny::modalButton(tx("Cancel")),
      shiny::actionButton(ns("lm_save"), tx("Save"), icon = shiny::icon("save"), class = "btn-primary")
    )
  )
}
