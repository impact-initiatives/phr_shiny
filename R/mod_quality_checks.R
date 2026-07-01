#' quality_checks UI Function — wrapper with per-sector sub-tabs
#' @noRd
mod_quality_checks_ui <- function(id) {
  ns <- NS(id)
  tagList(

    br(),

    fluidRow(
      column(
        width = 12,
        wellPanel(
          style = "background:#f0f4f8; padding:12px 20px;",
          h4("Quality Checks", style = "margin-top:0;"),
          tags$p(
            style = "color:#555; font-size:0.9em; margin-bottom:0;",
            "Run sector-specific quality checks on the clean dataset.",
            " Each tab covers one sector. Complete at least FSL before proceeding to Analysis."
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

          # ── FSL ───────────────────────────────────────────────────────────
          tabPanel(
            tagList(icon("cutlery"), " FSL"),
            br(),
            mod_quality_fsl_ui(ns("quality_fsl"))
          ),

          # ── Nutrition ─────────────────────────────────────────────────────
          tabPanel(
            tagList(icon("child"), " Nutrition"),
            br(),
            mod_quality_nut_ui(ns("quality_nut"))
          ),

          # ── MUAC ──────────────────────────────────────────────────────────
          tabPanel(
            tagList(icon("child"), " MUAC"),
            br(),
            mod_quality_muac_ui(ns("quality_muac"))
          ),

          # ── Health ────────────────────────────────────────────────────────
          tabPanel(
            tagList(icon("heartbeat"), " Health"),
            br(),
            mod_quality_health_ui(ns("quality_health"))
          ),

          # ── WASH ──────────────────────────────────────────────────────────
          tabPanel(
            tagList(icon("tint"), " WASH"),
            br(),
            mod_quality_wash_ui(ns("quality_wash"))
          ),

          # ── Mortality ─────────────────────────────────────────────────────
          tabPanel(
            tagList(icon("file-text"), " Mortality"),
            br(),
            mod_quality_mortality_ui(ns("quality_mort"))
          )
        )
      )
    ),

    br()
  )
}


#' quality_checks Server Function — delegates to sector modules
#' @noRd
mod_quality_checks_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    mod_quality_fsl_server("quality_fsl")
    mod_quality_nut_server("quality_nut")
    mod_quality_muac_server("quality_muac")
    mod_quality_health_server("quality_health")
    mod_quality_wash_server("quality_wash")
    mod_quality_mortality_server("quality_mort")

  })
}
