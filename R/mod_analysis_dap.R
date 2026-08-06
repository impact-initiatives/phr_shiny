#' @noRd
.dap_sector_defs <- function() list(
  fsl       = list(id = "dap_fsl",    ui = mod_dap_editor_ui,
                   server = function(id) mod_dap_editor_server(id, sector = "fsl"),
                   icon = "cutlery", label = "FSL"),
  nutrition = list(id = "dap_nut",    ui = mod_dap_editor_ui,
                   server = function(id) mod_dap_editor_server(id, sector = "nutrition"),
                   icon = "child", label = "Nutrition"),
  muac      = list(id = "dap_muac",   ui = mod_dap_editor_ui,
                   server = function(id) mod_dap_editor_server(id, sector = "muac"),
                   icon = "child", label = "MUAC"),
  health    = list(id = "dap_health", ui = mod_dap_editor_ui,
                   server = function(id) mod_dap_editor_server(id, sector = "health"),
                   icon = "heartbeat", label = "Health"),
  wash      = list(id = "dap_wash",   ui = mod_dap_editor_ui,
                   server = function(id) mod_dap_editor_server(id, sector = "wash"),
                   icon = "tint", label = "WASH"),
  mortality = list(id = "dap_mort",   ui = mod_dap_editor_ui,
                   server = function(id) mod_dap_editor_server(id, sector = "mortality"),
                   icon = "file-text", label = "Mortality")
)

#' Data Analysis Plan UI
#'
#' @description Master UI with a per-sector sub-tab, each mounting a
#'   `mod_dap_editor_ui()` instance for that sector's analysis plan. Only
#'   sectors selected at import get a tab - see `iphra_sector_tabs_ui()`.
#'
#' @param id Module namespace id.
#'
#' @return A `shiny.tag.list` UI definition.
#' @export

mod_analysis_dap_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(),

    fluidRow(
      column(
        width = 12,
        wellPanel(
          style = "background:#f0f4f8; padding:12px 20px;",
          h4("Data Analysis Plan", style = "margin-top:0;"),
          tags$p(
            style = "color:#555; font-size:0.9em; margin-bottom:0;",
            "Review and customise the analysis schema for each sector.",
            " Use the table to enable/disable or rename indicators.",
            " Select disaggregation columns from your data using the picker.",
            " Click ", tags$strong("Save Schema"), " in each sector tab to apply changes for this session."
          )
        )
      )
    ),

    br(),

    fluidRow(
      column(
        width = 12,
        uiOutput(ns("sector_tabs_ui"))
      )
    ),

    br()
  )
}


#' Data Analysis Plan Server
#'
#' @description Delegates to a `mod_dap_editor_server()` instance per sector,
#'   starting only the sub-servers for sectors selected at import - see
#'   `iphra_sector_dispatch_server()`.
#'
#' @param id Module namespace id.
#'
#' @return No return value; sets up reactive server logic as a side effect.
#' @export
mod_analysis_dap_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    active_sectors <- reactive({
      iphra_get_checkbox_status(session)$data$household_data_imported
      iphra_get_modules(session)$selected_sectors %||% character(0)
    })

    output$sector_tabs_ui <- renderUI({
      iphra_sector_tabs_ui(ns, active_sectors(), .dap_sector_defs())
    })

    iphra_sector_dispatch_server(active_sectors, .dap_sector_defs())
  })
}
