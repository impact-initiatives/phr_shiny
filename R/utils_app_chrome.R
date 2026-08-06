# ────────────────────────────────────────────────────────────────────────────────
# App Chrome Utilities
# ────────────────────────────────────────────────────────────────────────────────
#
# Shared helpers for the app's "chrome" (navbar menus, placeholder menu
# items). Originally built to de-duplicate the ~20 near-identical
# observeEvent blocks in app_server.R for File/Edit/View/Export/Help menu
# items that aren't implemented yet.
#
# ────────────────────────────────────────────────────────────────────────────────

#' @title Wire a Placeholder Navbar Menu Observer
#' @description
#' Wires an `observeEvent` for a not-yet-implemented navbar menu action:
#' shows a "coming soon" notification and logs a placeholder message.
#' Reduces the repeated observeEvent/iphra_try/notify/log boilerplate for
#' each unimplemented menu item down to a single call.
#'
#' @param input The enclosing server's `input`.
#' @param input_id Character. The input id to observe (e.g. `"undo_btn"`).
#' @param label Character. Human-readable label used in both the default
#'   notification text and the log message (e.g. `"Undo"`).
#' @param menu Character. Menu name used for the log/error origin (e.g.
#'   `"Edit Menu"`); the origin is built as `"<menu>: <label>"`.
#' @param notify_type Passed to `showNotification()`'s `type` (default
#'   `"message"`).
#' @param notify_text Optional override for the notification text. Defaults
#'   to `"<label> functionality coming soon"`.
#' @param session The Shiny session, used for `iphra_txt()` translation.
#' @return Invisibly `NULL`; called for the side effect of wiring an
#'   observer.
#' @export
iphra_wire_placeholder <- function(input, input_id, label, menu,
                                    notify_type = "message",
                                    notify_text = NULL,
                                    session = shiny::getDefaultReactiveDomain()) {
  shiny::observeEvent(input[[input_id]], {
    iphra_try({
      msg <- notify_text %||% paste(label, "functionality coming soon")
      shiny::showNotification(iphra_txt(msg, session = session), type = notify_type)
      iphra_message(paste(label, "button clicked (placeholder)"), origin = menu)
    }, on_error = "warn", origin = paste0(menu, ": ", label))
  })

  invisible(NULL)
}
