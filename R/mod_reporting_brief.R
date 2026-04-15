#' reporting_brief UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd 
#'
#' @importFrom shiny NS tagList 
mod_reporting_brief_ui <- function(id) {
  ns <- NS(id)
  tagList(
 
  )
}
    
#' reporting_brief Server Functions
#'
#' @noRd 
mod_reporting_brief_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns
 
  })
}
    
## To be copied in the UI
# mod_reporting_brief_ui("reporting_brief_1")
    
## To be copied in the server
# mod_reporting_brief_server("reporting_brief_1")
