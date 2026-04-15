#' dap UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd 
#'
#' @importFrom shiny NS tagList 
mod_dap_ui <- function(id) {
  ns <- NS(id)
  tagList(
 
  )
}
    
#' dap Server Functions
#'
#' @noRd 
mod_dap_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns
 
  })
}
    
## To be copied in the UI
# mod_dap_ui("dap_1")
    
## To be copied in the server
# mod_dap_server("dap_1")
