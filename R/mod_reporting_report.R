#' reporting_report UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd 
#'
#' @importFrom shiny NS tagList 
mod_reporting_report_ui <- function(id) {
  ns <- NS(id)
  tagList(
 
  )
}
    
#' reporting_report Server Functions
#'
#' @noRd 
mod_reporting_report_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns
 
  })
}
    
## To be copied in the UI
# mod_reporting_report_ui("reporting_report_1")
    
## To be copied in the server
# mod_reporting_report_server("reporting_report_1")
