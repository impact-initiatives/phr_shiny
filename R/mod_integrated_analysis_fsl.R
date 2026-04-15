#' integrated_analysis_fsl UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd 
#'
#' @importFrom shiny NS tagList 
mod_integrated_analysis_fsl_ui <- function(id) {
  ns <- NS(id)
  tagList(
 
  )
}
    
#' integrated_analysis_fsl Server Functions
#'
#' @noRd 
mod_integrated_analysis_fsl_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns
 
  })
}
    
## To be copied in the UI
# mod_integrated_analysis_fsl_ui("integrated_analysis_fsl_1")
    
## To be copied in the server
# mod_integrated_analysis_fsl_server("integrated_analysis_fsl_1")
