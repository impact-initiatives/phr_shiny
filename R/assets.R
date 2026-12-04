#' Register and attach phrshiny static assets
#'
#' `phr_use_assets()` registers the `phrshiny` resource path (`/phrshiny`) and
#' returns the `<head>` tags (design tokens, component CSS and JS helpers) to
#' include in an app UI, e.g. `tags$head(phrshiny::phr_use_assets())`.
#'
#' @return A [htmltools::tagList()].
#' @export
phr_use_assets <- function() {
  shiny::addResourcePath("phrshiny", system.file("www", package = "phrshiny"))
  htmltools::tagList(
    shiny::tags$link(rel = "stylesheet", href = "phrshiny/css/tokens.css"),
    shiny::tags$link(rel = "stylesheet", href = "phrshiny/css/phr-components.css"),
    lapply(
      c("phr-heavy-lock.js", "phr-import.js", "phr-shell.js", "phr-sidebar.js", "phr-svg-export.js"),
      function(f) shiny::tags$script(src = file.path("phrshiny/js", f))
    )
  )
}
