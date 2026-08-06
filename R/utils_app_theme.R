# ────────────────────────────────────────────────────────────────────────────────
# App Theme
# ────────────────────────────────────────────────────────────────────────────────
#
# Shared CSS for the app-wide compact layout and navbar/dropdown-menu chrome
# styling. Originally inline HTML baked into app_ui() - moved here verbatim
# so a future app importing phrshiny's modules can drop in the same
# look-and-feel via a single tags$head() include instead of copy-pasting it.
#
# ────────────────────────────────────────────────────────────────────────────────

#' @title IPHRA App Theme
#' @description
#' Shared CSS for the app-wide compact layout and navbar/dropdown-menu
#' chrome styling, as a drop-in include for `app_ui()`'s `tags$head()`.
#' Deliberately scoped to the styling that was previously unreusable inline
#' HTML in `app_ui()` - it does not touch the ad hoc `style = "..."`
#' attributes scattered through individual modules, which is separate,
#' larger scope.
#'
#' @return A `shiny.tag.list` to place inside `tags$head()`.
#' @export
iphra_app_theme <- function() {
  shiny::tagList(
    shiny::tags$style(shiny::HTML("
    body {
      font-size: 0.85em; /* shrink base font size */
    }
    .well, .panel, .form-control, .btn {
      transform: scale(0.95);
      transform-origin: top left;
    }
  ")),
    shiny::tags$style(shiny::HTML("
          .language-switcher label {
            margin-right: 10px;
            font-weight: 500;
          }
          .language-switcher input[type='radio'] {
            margin-right: 4px;
          }
          /* Dropdown submenu styles for nested menus */
          .dropdown-submenu {
            position: relative;
          }
          .dropdown-submenu > .dropdown-menu {
            top: 0;
            left: 100%;
            margin-top: -6px;
            margin-left: -1px;
            border-radius: 0 6px 6px 6px;
          }
          .dropdown-submenu:hover > .dropdown-menu {
            display: block;
          }
          .dropdown-submenu > a:after {
            display: block;
            content: ' ';
            float: right;
            width: 0;
            height: 0;
            border-color: transparent;
            border-style: solid;
            border-width: 5px 0 5px 5px;
            border-left-color: #ccc;
            margin-top: 5px;
            margin-right: -10px;
          }
          .dropdown-submenu:hover > a:after {
            border-left-color: #fff;
          }
          .dropdown-submenu.pull-left {
            float: none;
          }
          .dropdown-submenu.pull-left > .dropdown-menu {
            left: -100%;
            margin-left: 10px;
            border-radius: 6px 0 6px 6px;
          }
          /* Caret styling for right-facing arrows */
          .caret-right {
            border-left: 4px solid;
            border-top: 4px solid transparent;
            border-bottom: 4px solid transparent;
          }
          /* --- REPLACE/UPDATE NAVBAR / DROPDOWN Z-INDEX RULES WITH THIS --- */
/* Keep the navbar positioned above other content */
.navbar, .navbar.navbar-default {
  position: relative !important;
  z-index: 2050 !important; /* navbar base layer */
}

/* Dropdown menus (including nested submenus) must be above navbar and content */
.navbar .dropdown-menu,
.navbar .dropdown-menu .dropdown-menu,
.dropdown-submenu > .dropdown-menu {
  position: absolute !important;
  min-width: 200px; /* keep your min-width */
  z-index: 2060 !important; /* dropdowns above the navbar */
}

/* Make sure tab panels / main content sit underneath the dropdowns */
.tab-content, .tab-pane, .container-fluid {
  position: relative;
  z-index: 1;
}



          .navbar .dropdown-menu .glyphicon {
            margin-right: 8px;
            color: #666;
          }
          .navbar .dropdown-menu a:hover .glyphicon {
            color: #333;
          }
        "))
  )
}
