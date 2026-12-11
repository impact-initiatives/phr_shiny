#' Catalog of standard menu items
#'
#' Menu items shared by the PHR apps. Each entry is keyed by its Shiny input
#' id, which is also the id handled by [phr_shell_server()] (clicking an item
#' sets `input[[id]]`).
#'
#' @return Named list of `list(label, icon)`.
#' @export
phr_menu_catalog <- function() {
  list(
    new_project_btn = list(label = "New Project", icon = "glyphicon-file"),
    save_project_btn = list(label = "Save Project", icon = "glyphicon-floppy-disk"),
    debug_toggle = list(label = "Debug Console", icon = "glyphicon-console"),
    exit_app_btn = list(label = "Exit", icon = "glyphicon-log-out"),
    undo_btn = list(label = "Undo", icon = "glyphicon-arrow-left"),
    redo_btn = list(label = "Redo", icon = "glyphicon-arrow-right"),
    find_replace_btn = list(label = "Find and Replace", icon = "glyphicon-search"),
    clear_all_data_btn = list(label = "Clear All Data", icon = "glyphicon-trash"),
    toggle_sidebar_btn = list(label = "Toggle Sidebar", icon = "glyphicon-menu-hamburger"),
    toggle_status_bar_btn = list(label = "Toggle Status Bar", icon = "glyphicon-minus"),
    export_ppt = list(label = "PowerPoint", icon = "glyphicon-blackboard"),
    export_all_btn = list(label = "Export All", icon = "glyphicon-export"),
    context_settings_btn = list(label = "Context Settings", icon = "glyphicon-cog"),
    preferences_btn = list(label = "Preferences", icon = "glyphicon-wrench"),
    documentation_btn = list(label = "Documentation", icon = "glyphicon-book"),
    tutorials_btn = list(label = "Tutorials", icon = "glyphicon-education"),
    keyboard_shortcuts_btn = list(label = "Keyboard Shortcuts", icon = "glyphicon-flash"),
    report_issue_btn = list(label = "Report an Issue", icon = "glyphicon-exclamation-sign"),
    check_updates_btn = list(label = "Check for Updates", icon = "glyphicon-refresh"),
    about_btn = list(label = "About", icon = "glyphicon-info-sign")
  )
}

#' Standard menus
#'
#' Default item ids of each standard top-level menu. Pick a subset (or add
#' items) when building a menu bar with [phr_menu_bar()].
#'
#' @return Named list of character vectors; `"-"` is a divider.
#' @export
phr_menu_standard <- function() {
  list(
    Edit = c("undo_btn", "redo_btn", "-", "find_replace_btn", "-", "clear_all_data_btn"),
    View = c("toggle_sidebar_btn", "toggle_status_bar_btn"),
    Export = c("export_ppt", "-", "export_all_btn"),
    Settings = c("context_settings_btn", "preferences_btn"),
    Help = c("documentation_btn", "tutorials_btn", "keyboard_shortcuts_btn", "-",
             "report_issue_btn", "check_updates_btn", "-", "about_btn")
  )
}

#' A single menu item
#'
#' @param id Shiny input id set on click.
#' @param label,icon Label and glyphicon class. `NULL` takes them from
#'   [phr_menu_catalog()].
#' @param lang Language code.
#' @return A `<li>` tag.
#' @export
phr_menu_item <- function(id, label = NULL, icon = NULL, lang = "en") {
  std <- phr_menu_catalog()[[id]]
  label <- label %||% std$label %||% id
  icon <- icon %||% std$icon
  shiny::tags$li(
    shiny::tags$a(
      href = "#", id = id,
      onclick = sprintf("Shiny.setInputValue('%s', Date.now());", id),
      if (!is.null(icon)) shiny::tags$span(class = paste("glyphicon", sub("^glyphicon ", "", icon))),
      " ", phrutils::phr_txt(label, lang = lang)
    )
  )
}

#' A dropdown menu for the navbar
#'
#' @param label Menu title.
#' @param items List of entries: a catalog id (string), `"-"` for a divider,
#'   `list(id =, label =, icon =)` to override label or icon, or a ready-made
#'   tag (for example a file input).
#' @param lang Language code.
#' @return A `<li class="dropdown">` tag.
#' @export
phr_menu <- function(label, items, lang = "en") {
  entries <- lapply(as.list(items), function(it) {
    if (is.character(it) && identical(it, "-")) {
      shiny::tags$li(class = "divider")
    } else if (is.character(it)) {
      phr_menu_item(it, lang = lang)
    } else if (is.list(it) && !inherits(it, c("shiny.tag", "shiny.tag.list"))) {
      phr_menu_item(it$id, it$label, it$icon, lang = lang)
    } else {
      it
    }
  })
  shiny::tags$li(
    class = "dropdown",
    shiny::tags$a(href = "#", class = "dropdown-toggle",
                  phrutils::phr_txt(label, lang = lang), `data-toggle` = "dropdown"),
    do.call(shiny::tags$ul, c(list(class = "dropdown-menu"), entries))
  )
}

#' Menu bar items
#'
#' Builds the top-level menus for `uiOutput(..., container = tags$ul)`.
#'
#' @param menus Named list `menu title -> items` (see [phr_menu()]). Use
#'   [phr_menu_standard()] entries for the shared defaults, e.g.
#'   `phr_menu_standard()[c("Edit", "Help")]`.
#' @param lang Language code.
#' @return A [shiny::tagList()].
#' @export
phr_menu_bar <- function(menus, lang = "en") {
  shiny::tagList(Map(function(label, items) phr_menu(label, items, lang = lang),
                     names(menus), menus))
}
