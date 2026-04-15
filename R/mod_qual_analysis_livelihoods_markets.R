#' qual_analysis_livelihoods_markets UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_analysis_qual_livelihoods_markets_ui <- function(id) {
  ns <- NS(id)
  tagList(

    # --- CSS (same as template) ---
    shiny::tags$style("
      .htDimHeader { background-color: #e0e0e0 !important; font-weight: 600 !important; }
      .htSummaryEditable { background-color: white !important; }
      .htCore td { white-space: normal !important; word-wrap: break-word !important; }

      .fsl-row {
        display: flex;
        align-items: center;
        margin-bottom: 10px;
      }
      .fsl-label {
        flex: 1;
        font-weight: 600;
        padding-right: 8px;
      }
      .fsl-btn-col {
        width: 35px;
        text-align: center;
      }
      .fsl-icon-btn {
        width: 30px !important;
        height: 30px !important;
        padding: 3px !important;
      }

      .btn-row {
        display: flex;
        align-items: center;
        gap: 10px;
        margin-bottom: 15px;
        flex-wrap: wrap;
      }
      .btn-row .btn {
        flex: 1;
        white-space: normal;
      }
    "),

    shiny::fluidRow(
      shiny::column(
        width = 3,
        br(),

        # ---- Generate / Export + Analysis Complete ----
        shiny::div(
          class = "btn-row",
          shiny::actionButton(
            ns("generate_qual_analysis"),
            "Generate Qualitative Analysis",
            icon = shiny::icon("gear"),
            class = "btn-primary"
          ),
          shiny::actionButton(
            ns("export_qual_analysis"),
            "Export Qualitative Analysis",
            icon = shiny::icon("file-export"),
            class = "btn-warning"
          ),
          shiny::div(
            style = "display: flex; align-items: center; margin-left: 8px;",
            shiny::checkboxInput(
              ns("analysis_complete"),
              label = "Analysis Complete",
              value = FALSE,
              width = "auto"
            )
          )
        ),

        # ---- Add / Remove Rows per Dimension ----
        shiny::div(class = "fsl-row",
          shiny::span(class = "fsl-label", "NFIs and Critical Assets"),
          shiny::div(class = "fsl-btn-col",
            shiny::actionButton(ns("add_A"), NULL, icon = shiny::icon("plus"), class = "btn-success fsl-icon-btn")
          ),
          shiny::div(class = "fsl-btn-col",
            shiny::actionButton(ns("remove_A"), NULL, icon = shiny::icon("minus"), class = "btn-danger fsl-icon-btn")
          )
        ),
        shiny::div(class = "fsl-row",
          shiny::span(class = "fsl-label", "Protection from Elements"),
          shiny::div(class = "fsl-btn-col",
            shiny::actionButton(ns("add_B"), NULL, icon = shiny::icon("plus"), class = "btn-success fsl-icon-btn")
          ),
          shiny::div(class = "fsl-btn-col",
            shiny::actionButton(ns("remove_B"), NULL, icon = shiny::icon("minus"), class = "btn-danger fsl-icon-btn")
          )
        ),
        shiny::div(class = "fsl-row",
          shiny::span(class = "fsl-label", "Protection from Vectors"),
          shiny::div(class = "fsl-btn-col",
            shiny::actionButton(ns("add_C"), NULL, icon = shiny::icon("plus"), class = "btn-success fsl-icon-btn")
          ),
          shiny::div(class = "fsl-btn-col",
            shiny::actionButton(ns("remove_C"), NULL, icon = shiny::icon("minus"), class = "btn-danger fsl-icon-btn")
          )
        ),
        shiny::div(class = "fsl-row",
          shiny::span(class = "fsl-label", "Crowdedness"),
          shiny::div(class = "fsl-btn-col",
            shiny::actionButton(ns("add_D"), NULL, icon = shiny::icon("plus"), class = "btn-success fsl-icon-btn")
          ),
          shiny::div(class = "fsl-btn-col",
            shiny::actionButton(ns("remove_D"), NULL, icon = shiny::icon("minus"), class = "btn-danger fsl-icon-btn")
          )
        )
      ),

      # --- Table output ---
      shiny::column(
        width = 9,
        br(),
        shiny::div(
          rhandsontable::rHandsontableOutput(ns("table"), height = "1000px")
        )
      )
    )
  )
}

#' qual_analysis_livelihoods_markets Server Functions
#'
#' @noRd
mod_qual_analysis_livelihoods_markets_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

  })
}

## To be copied in the UI
# mod_qual_analysis_livelihoods_markets_ui("qual_analysis_livelihoods_markets_1")

## To be copied in the server
# mod_qual_analysis_livelihoods_markets_server("qual_analysis_livelihoods_markets_1")
