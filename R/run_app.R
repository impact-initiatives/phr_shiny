
library(readxl)
library(dplyr)
library(ggplot2)
library(phr)

reference_objectives <- readxl::read_xlsx("resources/reference.xlsx", sheet = "objectives")

#' Run the Shiny Application
#'
#' @param ... arguments to pass to golem_opts.
#' See `?golem::get_golem_options` for more details.
#' @inheritParams shiny::shinyApp
#'
#' @export
#' @importFrom shiny shinyApp
#' @importFrom golem with_golem_options
run_app <- function(
  onStart = NULL,
  options = list(),
  enableBookmarking = NULL,
  uiPattern = "/",
  ...
) {
  # Set at call time, not file top-level: top-level code in a package's R/
  # files only runs once, when the package is *built*, not every time a
  # user calls library(phrshiny) - see docs/EXPORT_READINESS_CHECKLIST.md.
  base::options(shiny.maxRequestSize = 200 * 1024^2)  # 200 MB

  with_golem_options(
    app = shinyApp(
      ui = app_ui,
      server = app_server,
      onStart = onStart,
      options = options,
      enableBookmarking = enableBookmarking,
      uiPattern = uiPattern
    ),
    golem_opts = list(...)
  )
}
