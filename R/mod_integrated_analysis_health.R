#' integrated_analysis_health UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd 
#'
#' @importFrom shiny NS tagList 
mod_integrated_analysis_health_ui <- function(id) {
  ns <- NS(id)
  tagList(
 
  )
}
    
#' integrated_analysis_health Server Functions
#'
#' @noRd 
mod_integrated_analysis_health_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns
 
  })
}
    
## To be copied in the UI
# mod_integrated_analysis_health_ui("integrated_analysis_health_1")
    
## To be copied in the server
# mod_integrated_analysis_health_server("integrated_analysis_health_1")
