#' Register and attach phrshiny static assets
#'
#' `phr_use_assets()` registers the `phrshiny` resource path (`/phrshiny`) and
#' returns the `<head>` tags (design tokens, shared CSS and JS helpers) to
#' include in an app UI, e.g. `tags$head(phrshiny::phr_use_assets())`.
#'
#' Styling is layered, later layers win:
#' 1. phrshiny tokens (`tokens.css`) and shared component CSS;
#' 2. `vars`: token overrides injected as a `:root` block;
#' 3. `theme`: the app's own stylesheet(s) for app-specific elements.
#'
#' The tokens are a public contract: `--phr-primary`, `--phr-secondary`
#' (each with `-dark`, `-soft`/`-tint` variants), `--phr-body`, `--phr-heading`,
#' `--phr-surface`, `--phr-white`, borders, status colours, typography,
#' spacing and radii. See `inst/www/css/tokens.css` for the full list. Prefix
#' app-specific classes with the app name (e.g. `.myapp-panel`), not `phr-`.
#'
#' @param theme Optional character vector of stylesheet URLs (relative to the
#'   app, e.g. `"www/css/app-theme.css"`) loaded after phrshiny's CSS.
#' @param vars Optional named list of token overrides, e.g.
#'   `list(primary = "#1B5E9A", "primary-dark" = "#134670")`. Names may be
#'   given with or without the `--phr-` prefix.
#' @return A [htmltools::tagList()].
#' @export
phr_use_assets <- function(theme = NULL, vars = NULL) {
  shiny::addResourcePath("phrshiny", system.file("www", package = "phrshiny"))

  css <- c("tokens", "base", "layout", "components", "modules", "shell", "phr-components")

  override <- NULL
  if (length(vars)) {
    nm <- names(vars)
    if (is.null(nm) || any(!nzchar(nm))) stop("`vars` must be a fully named list.")
    nm <- ifelse(startsWith(nm, "--"), nm, paste0("--phr-", nm))
    vals <- vapply(vars, as.character, "")
    if (any(!grepl("^[A-Za-z0-9#%.,() _-]+$", vals))) {
      stop("`vars` values may only contain plain CSS values (no ; { } or quotes).")
    }
    override <- shiny::tags$style(shiny::HTML(
      paste0(":root{", paste0(nm, ":", vals, ";", collapse = ""), "}")
    ))
  }

  htmltools::tagList(
    lapply(css, function(f) {
      shiny::tags$link(rel = "stylesheet", href = sprintf("phrshiny/css/%s.css", f))
    }),
    override,
    lapply(theme, function(h) shiny::tags$link(rel = "stylesheet", href = h)),
    lapply(
      c("phr-heavy-lock.js", "phr-import.js", "phr-shell.js", "phr-sidebar.js", "phr-svg-export.js"),
      function(f) shiny::tags$script(src = file.path("phrshiny/js", f))
    )
  )
}
