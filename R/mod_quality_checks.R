#' @noRd
.quality_sector_defs <- function() list(
  fsl       = list(id = "quality_fsl",    ui = mod_quality_fsl_ui,
                   server = function(id) mod_quality_fsl_server(id),
                   icon = "cutlery", label = "FSL"),
  nutrition = list(id = "quality_nut",    ui = mod_quality_nut_ui,
                   server = function(id) mod_quality_nut_server(id),
                   icon = "child", label = "Nutrition"),
  muac      = list(id = "quality_muac",   ui = mod_quality_muac_ui,
                   server = function(id) mod_quality_muac_server(id),
                   icon = "child", label = "MUAC"),
  health    = list(id = "quality_health", ui = mod_quality_health_ui,
                   server = function(id) mod_quality_health_server(id),
                   icon = "heartbeat", label = "Health"),
  wash      = list(id = "quality_wash",   ui = mod_quality_wash_ui,
                   server = function(id) mod_quality_wash_server(id),
                   icon = "tint", label = "WASH"),
  mortality = list(id = "quality_mort",   ui = mod_quality_mortality_ui,
                   server = function(id) mod_quality_mortality_server(id),
                   icon = "file-text", label = "Mortality")
)

#' Quality Checks UI
#'
#' @description Wrapper UI with a per-sector sub-tab for each sector's
#'   quality-check module (FSL, health, WASH, nutrition, MUAC, mortality).
#'   Only sectors selected at import get a tab - see
#'   `iphra_sector_tabs_ui()`.
#'
#' @param id Module namespace id.
#'
#' @return A `shiny.tag.list` UI definition.
#' @export
mod_quality_checks_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(),

    fluidRow(
      column(
        width = 12,
        wellPanel(
          style = "background:#f0f4f8; padding:12px 20px;",
          h4("Quality Checks", style = "margin-top:0;"),
          tags$p(
            style = "color:#555; font-size:0.9em; margin-bottom:0;",
            "Run sector-specific quality checks on the clean dataset.",
            " Each tab covers one sector. Complete at least FSL before proceeding to Analysis."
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


#' Quality Checks Server
#'
#' @description Delegates to each sector's quality-check server module
#'   (FSL, health, WASH, nutrition, MUAC, mortality), starting only the
#'   sub-servers for sectors selected at import - see
#'   `iphra_sector_dispatch_server()`.
#'
#' @param id Module namespace id.
#'
#' @return No return value; sets up reactive server logic as a side effect.
#' @export
mod_quality_checks_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    active_sectors <- reactive({
      iphra_get_checkbox_status(session)$data$household_data_imported
      iphra_get_modules(session)$selected_sectors %||% character(0)
    })

    output$sector_tabs_ui <- renderUI({
      iphra_sector_tabs_ui(ns, active_sectors(), .quality_sector_defs())
    })

    iphra_sector_dispatch_server(active_sectors, .quality_sector_defs())
  })
}
