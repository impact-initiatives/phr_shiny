# ============================================================
# phr_shiny — Local Setup Script
# Run this once after a fresh R install / Intune reset
# ============================================================

# 1. Install remotes if missing (needed to install phr from GitHub)
if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")

# 2. Install phr from GitHub (the core dependency)
remotes::install_github("martivit/public_health_resources")

# 3. Install all other dependencies
pkgs <- c(
  # golem / shiny framework
  "shiny", "golem", "pkgload", "config",
  # UI extras used in app_ui.R
  "htmltools", "DT", "reactable", "shinyjs", "rhandsontable", "sortable",
  # data wrangling
  "dplyr", "ggplot2", "readxl", "jsonlite", "R6", "zip",
  # phr Suggests — plotting packages used in Quality Checks tab
  "GGally",      # correlogram plots
  "ggridges",    # ridge distribution plots
  "ggnewscale",  # multi-scale legend plots
  "ggradar",     # radar plots
  "treemapify",  # treemap plots
  "ggalluvial",  # sankey / alluvial plots
  # additional packages used in modules (not in phr deps)
  "gt",             # quality check tables
  "leaflet",        # spatial monitoring maps
  "shinydashboard"  # goals, guidance, monitoring & tools layout
)

to_install <- pkgs[!sapply(pkgs, requireNamespace, quietly = TRUE)]
if (length(to_install) > 0) {
  install.packages(to_install)
} else {
  message("All packages already installed.")
}

# 4. Quick check — load the app
message("\nChecking all packages load correctly...")
invisible(lapply(c("shiny", "golem", "dplyr", "ggplot2", "readxl",
                   "rhandsontable", "DT", "reactable", "shinyjs", "phr",
                   "GGally", "ggridges", "ggnewscale", "ggradar", "treemapify", "ggalluvial",
                   "gt", "leaflet", "shinydashboard"),
                 function(p) {
                   if (!requireNamespace(p, quietly = TRUE)) {
                     warning("MISSING: ", p)
                   } else {
                     message("OK: ", p)
                   }
                 }))

message("\nDone! Run dev/run_dev.R to launch the app.")
