#' guidance UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_guidance_ui <- function(id) {
  ns <- NS(id)
  tagList(
    shinydashboard::box(
      title = iphra_txt("PDF Viewer"),
      status = "primary",
      solidHeader = TRUE,
      width = 12,
      # The iframe makes the PDF scrollable
      tags$iframe(
        src = "www/Guidance_IPHRA_March2024.pdf",      # <-- put your PDF in inst/app/www/
        width = "100%",
        height = "600px",
        style = "border:none;"
      )
    )

  )
}

#' guidance Server Functions
#'
#' @noRd
mod_guidance_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

  })
}

## To be copied in the UI
# mod_guidance_ui("guidance_1")

## To be copied in the server
# mod_guidance_server("guidance_1")
