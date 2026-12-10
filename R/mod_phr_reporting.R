#' Reporting module
#'
#' Generic module for the Reporting tab. It works with whichever `phr::Report`
#' object the host app registered in the [PHRSession] (see
#' `PHRSession$set_report()`): it offers the documents in the object's
#' `..document_registry` in a dropdown and renders the chosen one with the
#' object's `generate_quarto_doc()` method.
#'
#' @param id Module id.
#' @param lang_r Reactive/function returning the language code.
#' @param report_module Id under which the Report object is registered.
#' @param labels Optional named character vector of display labels for registry
#'   names.
#' @return `mod_phr_reporting_ui()` a [shiny::tagList];
#'   `mod_phr_reporting_server()` is called for its side effects.
#' @name mod_phr_reporting
NULL

#' @rdname mod_phr_reporting
#' @export
mod_phr_reporting_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("toolbar")),
    shiny::uiOutput(ns("empty"))
  )
}

#' @rdname mod_phr_reporting
#' @export
mod_phr_reporting_server <- function(id, lang_r = function() "en",
                                     report_module = PHR_REPORT_MODULE,
                                     labels = character(0)) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    phr_session <- phr_get_session(session)
    tx <- function(x) phrutils::phr_txt(x, lang = lang_r(), default = gsub("\\{", "{{", x))

    report_r <- phr_session$get_module_reactive(report_module)
    choices <- shiny::reactive(phr_report_choices(report_r(), labels))

    output$toolbar <- shiny::renderUI({
      ch <- choices()
      if (!length(ch)) return(NULL)
      phr_actions_panel(
        shiny::tags$style(shiny::HTML(
          ".phr-act{min-height:34px; font-size:11px; padding:4px 10px; color:#333;
             border:1px solid rgba(0,0,0,.15);}
           .phr-act--blue{background:#d6e8fa;}
           .phr-act:hover,.phr-act:focus{filter:brightness(.95); color:#222;}"
        )),
        shiny::div(
          style = "display:flex; gap:16px; align-items:flex-start; flex-wrap:wrap;",
          shiny::div(
            style = "min-width:240px; max-width:320px;",
            shiny::selectInput(ns("document"), label = NULL, choices = ch,
                               selected = shiny::isolate(input$document), width = "100%")
          ),
          shiny::downloadButton(ns("generate"), tx("Generate Document"),
                                class = "phr-act phr-act--blue")
        )
      )
    })

    output$empty <- shiny::renderUI({
      if (length(choices())) return(NULL)
      phr_info_panel(
        tx("Register a Report object in the session to generate documents."),
        title = tx("No report available")
      )
    })

    output$generate <- shiny::downloadHandler(
      filename = function() {
        type <- input$document %||% "document"
        paste0(gsub("[^A-Za-z0-9_-]+", "_", phr_session$get_project_name()), "_", type, "_",
               format(Sys.Date(), "%Y%m%d"), ".", phr_report_ext(report_r(), type))
      },
      content = function(file) {
        report <- report_r()
        type <- input$document
        shiny::req(report, type)
        ok <- tryCatch({
          phr_report_generate(report, type = type, output_file = file)
          TRUE
        }, error = function(e) {
          shiny::showNotification(
            paste(tx("Document generation failed:"), conditionMessage(e)),
            type = "error", duration = 10
          )
          FALSE
        })
        phr_session$touch_module(report_module)
        if (!ok) stop(tx("Document generation failed."), call. = FALSE)
      }
    )
  })
}
