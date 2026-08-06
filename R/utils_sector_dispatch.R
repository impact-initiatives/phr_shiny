# ────────────────────────────────────────────────────────────────────────────────
# Sector Dispatch Utilities
# ────────────────────────────────────────────────────────────────────────────────
#
# Shared mechanism for "dispatcher" modules that mount one sub-module per
# sector (e.g. mod_quality_checks, mod_analysis_dap) but should only build the
# UI tab and start the server for sectors the user actually selected at
# import, instead of unconditionally wiring all of them.
#
# ────────────────────────────────────────────────────────────────────────────────

#' @title Build Sector Tabs UI
#' @description
#' Builds a `tabsetPanel` containing one tab per sector in `active_sectors`,
#' using each sector's UI function/icon/label from `sector_defs`. Sectors not
#' in `active_sectors` are omitted entirely (no tab built at all), so this
#' must be called from a `renderUI()` re-evaluated as sectors change.
#'
#' @param ns The module's namespace function.
#' @param active_sectors Character vector of currently selected sector keys.
#' @param sector_defs Named list keyed by sector (e.g. "fsl", "wash"), each
#'   element a list with `id` (sub-module namespace id suffix), `ui`
#'   (function taking a single `id` argument), `icon` (name for `icon()`),
#'   and `label` (tab label).
#' @param tabset_id Character. The `id` given to the underlying `tabsetPanel`.
#' @return A `tabsetPanel`, or an informational message if `active_sectors`
#'   is empty.
#' @export
iphra_sector_tabs_ui <- function(ns, active_sectors, sector_defs, tabset_id = "sector_tabs") {
  keys <- names(sector_defs)
  keys <- keys[keys %in% active_sectors]

  if (length(keys) == 0) {
    return(
      tags$p(
        style = "color:#999; font-size:0.9em;",
        icon("info-circle"),
        " Select at least one sector on the Data Import tab first."
      )
    )
  }

  tabs <- lapply(keys, function(key) {
    def <- sector_defs[[key]]
    tabPanel(
      tagList(icon(def$icon), " ", def$label),
      br(),
      def$ui(ns(def$id))
    )
  })

  do.call(tabsetPanel, c(list(id = ns(tabset_id)), tabs))
}

#' @title Dispatch Sector Servers
#' @description
#' Starts each active sector's server function exactly once per session, the
#' first time that sector appears in `active_sectors()`. Safe to call from a
#' reactive context that re-evaluates as sectors change - already-started
#' sectors are never re-instantiated.
#'
#' @param active_sectors A reactive expression returning a character vector
#'   of currently selected sector keys.
#' @param sector_defs Named list keyed by sector, each element a list with at
#'   least `id` (sub-module namespace id suffix) and `server` (function
#'   taking a single `id` argument).
#' @return Invisibly `NULL`; called for the side effect of starting module
#'   servers.
#' @export
iphra_sector_dispatch_server <- function(active_sectors, sector_defs) {
  started <- shiny::reactiveValues()

  shiny::observe({
    keys <- active_sectors()
    for (key in keys) {
      if (isTRUE(started[[key]])) next
      def <- sector_defs[[key]]
      if (is.null(def)) next
      def$server(def$id)
      started[[key]] <- TRUE
    }
  })

  invisible(NULL)
}
