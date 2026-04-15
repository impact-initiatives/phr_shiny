#' reporting_ppt UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_reporting_ppt_ui <- function(id) {
  ns <- NS(id)
  tagList(

  )
}

#' reporting_ppt Server Functions
#'
#' @noRd
mod_reporting_ppt_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

  })
}

## To be copied in the UI
# mod_reporting_ppt_ui("reporting_ppt_1")

## To be copied in the server
# mod_reporting_ppt_server("reporting_ppt_1")
