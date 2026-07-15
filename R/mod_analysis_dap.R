#' Data Analysis Plan — master module with per-sector sub-tabs
#' @noRd

mod_analysis_dap_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(),

    fluidRow(
      column(
        width = 12,
        wellPanel(
          style = "background:#f0f4f8; padding:12px 20px;",
          h4("Data Analysis Plan", style = "margin-top:0;"),
          tags$p(
            style = "color:#555; font-size:0.9em; margin-bottom:0;",
            "Review and customise the analysis schema for each sector.",
            " Use the table to enable/disable or rename indicators.",
            " Select disaggregation columns from your data using the picker.",
            " Click ", tags$strong("Save Schema"), " in each sector tab to apply changes for this session."
          )
        )
      )
    ),

    br(),

    fluidRow(
      column(
        width = 12,
        tabsetPanel(
          id = ns("sector_tabs"),

          # ── FSL ─────────────────────────────────────────────────────────────
          tabPanel(
            tagList(icon("cutlery"), " FSL"),
            br(),
            mod_dap_editor_ui(ns("dap_fsl"))
          ),

          # ── Nutrition ────────────────────────────────────────────────────────
          tabPanel(
            tagList(icon("child"), " Nutrition"),
            br(),
            mod_dap_editor_ui(ns("dap_nut"))
          ),

          # ── MUAC ─────────────────────────────────────────────────────────────
          tabPanel(
            tagList(icon("child"), " MUAC"),
            br(),
            mod_dap_editor_ui(ns("dap_muac"))
          ),

          # ── Health ───────────────────────────────────────────────────────────
          tabPanel(
            tagList(icon("heartbeat"), " Health"),
            br(),
            mod_dap_editor_ui(ns("dap_health"))
          ),

          # ── WASH ─────────────────────────────────────────────────────────────
          tabPanel(
            tagList(icon("tint"), " WASH"),
            br(),
            mod_dap_editor_ui(ns("dap_wash"))
          ),

          # ── Mortality ────────────────────────────────────────────────────────
          tabPanel(
            tagList(icon("file-text"), " Mortality"),
            br(),
            mod_dap_editor_ui(ns("dap_mort"))
          )
        )
      )
    ),

    br()
  )
}


#' @noRd
mod_analysis_dap_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    mod_dap_editor_server("dap_fsl",    sector = "fsl")
    mod_dap_editor_server("dap_nut",    sector = "nutrition")
    mod_dap_editor_server("dap_muac",   sector = "muac")
    mod_dap_editor_server("dap_health", sector = "health")
    mod_dap_editor_server("dap_wash",   sector = "wash")
    mod_dap_editor_server("dap_mort",   sector = "mortality")

  })
}
