#' integrated_analysis_summary UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_integrated_analysis_summary_ui <- function(id) {
  ns <- NS(id)
  tagList(

    # --- CSS for alignment and styling ---
    shiny::tags$style("
      .htDimHeader { background-color: #e0e0e0 !important; font-weight: 600 !important; }
      .htSummaryEditable { background-color: white !important; }
      .htCore td { white-space: normal !important; word-wrap: break-word !important; }

      .integrated-row {
        display: flex;
        align-items: center;
        margin-bottom: 10px;
      }
      .integrated-label {
        flex: 1;
        font-weight: 600;
        padding-right: 8px;
      }
      .integrated-btn-col {
        width: 35px;
        text-align: center;
      }
      .integrated-icon-btn {
        width: 30px !important;
        height: 30px !important;
        padding: 3px !important;
      }

      /* --- Added CSS for horizontal Generate + Export buttons --- */
      .btn-row {
        display: flex;
        align-items: center;
        gap: 10px;
        margin-bottom: 15px;
        flex-wrap: wrap;   /* makes it responsive on smaller screens */
      }
      .btn-row .btn {
        flex: 1;           /* makes the two buttons equal width */
        white-space: normal;
      }
    "),

    shiny::fluidRow(
      shiny::column(
        width = 3,
        br(),

        # ---- Generate and Export Integrated Analysis buttons ----
        shiny::div(
          class = "btn-row",
          shiny::actionButton(
            ns("generate_integrated_analysis"),
            "Generate Integrated Analysis",
            icon = shiny::icon("gear"),
            class = "btn-primary"
          ),
          shiny::actionButton(
            ns("export_integrated_analysis"),
            "Export Integrated Analysis",
            icon = shiny::icon("file-export"),
            class = "btn-warning"
          ),
          shiny::div(
            style = "display: flex; align-items: center; margin-left: 8px;",
            shiny::checkboxInput(
              ns("analysis_complete"),
              label = "Analysis Complete",
              value = FALSE,
              width = "auto"
            )
          )
        ),

        shiny::div(
          style = "
            max-height: 600px;
            overflow-y: auto;
            padding-right: 6px;   /* avoid scrollbar overlap */
            border: 1px solid #ddd;
            border-radius: 4px;
          ",

        # --- Label + vertically aligned add/remove buttons (mirrors FSL layout) ---
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Food Availability"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_A"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")
                   ),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_A"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn")
                   )
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Food Accessibility"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_B"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")
                   ),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_B"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn")
                   )
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Food Consumption"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_C"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")
                   ),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_C"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn")
                   )
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Household Coping Capacities"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_D"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")
                   ),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_D"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn")
                   )
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Livelihood Sources"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_E"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")
                   ),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_E"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn")
                   )
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Barriers to Income or Resources"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_F"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")
                   ),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_F"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn")
                   )
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "FSL Assistance (types)"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_G"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")
                   ),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_G"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn")
                   )
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "FSL Assistance Challenges"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_H"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")
                   ),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_H"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn")
                   )
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "FSL Assistance (perceived needs)"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_I"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")
                   ),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_I"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn")
                   )
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Perceived Needs"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_J"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")
                   ),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_J"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn")
                   )
        ),
        # --- Health ---
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Mortality"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_K"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_K"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Health Status"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_L"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_L"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Exposure to Disease"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_M"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_M"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Health Service Availability"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_N"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_N"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Health Service Accessibility"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_O"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_O"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Health Service Quality"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_P"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_P"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Health Service Utilization"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_Q"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_Q"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Coverage of Preventive Health Services"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_R"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_R"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),

        # --- Nutrition ---
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Nutrition Status"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_S"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_S"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Nutrition Service Availability"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_T"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_T"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Nutrition Service Accessibility"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_U"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_U"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Nutrition Service Quality"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_V"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_V"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Nutrition Service Utilization"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_W"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_W"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Coverage of Preventive Nutrition Services"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_X"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_X"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),

        # --- WASH ---
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Water Consumption Quality"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_Y"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_Y"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Water Consumption Quantity"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_Z"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_Z"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Household Water Availability"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_AA"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_AA"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Household Water Accessibility"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_AB"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_AB"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Household Water Utilization"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_AC"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_AC"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Household Water Stability"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_AD"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_AD"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Access to Critical WASH NFIs"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_AE"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_AE"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "WASH Service Availability"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_AF"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_AF"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "WASH Service Accessibility"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_AG"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_AG"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),

        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "WASH Service Quality"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_AH"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_AH"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),

        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "WASH Service Utilization"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_AI"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_AI"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),

        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Environmental Hygiene"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_AJ"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_AJ"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),

        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Sanitation"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_AK"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_AK"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),
        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "NFIs and Critical Assets"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_AL"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_AL"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),

        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Protection from Elements"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_AM"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_AM"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),

        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Protection from Vectors"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_AN"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_AN"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        ),

        shiny::div(class = "integrated-row",
                   shiny::span(class = "integrated-label", "Crowdedness"),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("add_AO"), NULL, icon = shiny::icon("plus"), class = "btn-success integrated-icon-btn")),
                   shiny::div(class = "integrated-btn-col",
                              shiny::actionButton(ns("remove_AO"), NULL, icon = shiny::icon("minus"), class = "btn-danger integrated-icon-btn"))
        )
        )
      ),

      # --- Table output ---
      shiny::column(
        width = 9,
        br(),
        shiny::div(
          rhandsontable::rHandsontableOutput(ns("integrated_table"), height = "1000px")
        )
      )
    )
  )
}

#' integrated_analysis_summary Server Functions
#'
#' @noRd
mod_integrated_analysis_summary_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ---- Reactives ----
    summary_cache <- shiny::reactiveValues()
    suspend_hot <- shiny::reactiveVal(FALSE)
    redraw_trigger <- shiny::reactiveVal(0)

    # ---- Initial dataset ----
    rv <- shiny::reactiveValues(
      df = data.frame(
        Dimension = rep(
          c(
            "Food Availability", "Food Accessibility", "Food Consumption",
            "Household Coping Capacities", "Livelihood Sources",
            "Barriers to Income or Resources", "FSL Assistance (types)",
            "FSL Assistance Challenges", "FSL Assistance (perceived needs)",
            "Perceived Needs",
            # Health
            "Mortality", "Health Status", "Exposure to Disease",
            "Health Service Availability", "Health Service Accessibility",
            "Health Service Quality", "Health Service Utilization",
            "Coverage of Preventive Health Services",
            # Nutrition
            "Nutrition Status",
            "Nutrition Service Availability",
            "Nutrition Service Accessibility",
            "Nutrition Service Quality",
            "Nutrition Service Utilization",
            "Coverage of Preventive Nutrition Services",
            # WASH
            "Water Consumption Quality",
            "Water Consumption Quantity",
            "Household Water Availability",
            "Household Water Accessibility",
            "Household Water Utilization",
            "Household Water Stability",
            "Access to Critical WASH NFIs",
            "WASH Service Availability",
            "WASH Service Accessibility",
            "WASH Service Quality",
            "WASH Service Utilization",
            "Environmental Hygiene",
            "Sanitation",
            # Shelter
            "NFIs and Critical Assets",
            "Protection from Elements",
            "Protection from Vectors",
            "Crowdedness"

          ),
          each = 2
        ),
        # --- NEW columns ---
        Indicator = "",            # Indicator Name
        Value = NA_real_,          # numeric or character as needed
        Quant_Severity = NA_character_,
        Qual_Summary = "",
        Qual_Severity = NA_character_,
        Summary = "",              # <- keep name "Summary" (this is Synthesis Summary)
        Overall_Severity = NA_character_,

        stringsAsFactors = FALSE
      )
    )

    # ---- Render table ----
    output$integrated_table <- rhandsontable::renderRHandsontable({

      valid_severity <- c("Low", "Medium", "High")
      df <- rv$df
      merges_json <- compute_merges(
        df,
        group_col = "Dimension",
        merge_cols = c("Summary", "Quant_Severity", "Qual_Summary", "Qual_Severity", "Overall_Severity")
      )
      rhandsontable::rhandsontable(df, rowHeaders = NULL, width = "100%", height = 600, useTypes = TRUE) %>%
        rhandsontable::hot_col("Dimension", width = 140, readOnly = TRUE) %>%
        rhandsontable::hot_col("Quant_Severity", type = "dropdown", source = valid_severity) %>%
        rhandsontable::hot_col("Qual_Severity",  type = "dropdown", source = valid_severity) %>%
        rhandsontable::hot_col("Overall_Severity", type = "dropdown", source = valid_severity) %>%
        rhandsontable::hot_cols(
          colWidths = c(160, 200, 100, 120, 260, 120, 260, 120),
          renderer = "
    function(instance, td, row, col, prop, value, cellProperties) {
      Handsontable.renderers.TextRenderer.apply(this, arguments);
      td.style.whiteSpace = 'normal';
      td.style.wordWrap = 'break-word';

      var colName = instance.colToProp(col);

      if (colName === 'Dimension') {
        td.style.backgroundColor = '#e0e0e0';
        td.style.fontWeight = 'bold';
        cellProperties.readOnly = true;
      } else if (colName === 'Summary') {
        // Synthesis Summary (kept as 'Summary' internally for merges/caching)
        td.style.backgroundColor = '#ffffff';
        td.style.color = '#000';
        cellProperties.readOnly = false;
      } else {
        // Everything else editable (you already removed row-specific locks)
        cellProperties.readOnly = false;
      }

      return td;
    }"
        ) %>%
        rhandsontable::hot_table(
          stretchH = "none",
          colHeaders = names(df),
          fixedColumnsLeft = 2,
          manualColumnResize = TRUE,
          manualRowResize = TRUE
        ) %>%
        htmlwidgets::onRender(sprintf("
          function(el, x) {
            var hot = this.hot;
            hot.updateSettings({
              mergeCells: %s,
              autoWrapRow: true,
              autoWrapCol: true
            });
          }", merges_json))
    })

    # ---- Observe add/remove buttons (Upgraded to IPHRA template) ----
    groups <- c(
      "Food Availability", "Food Accessibility", "Food Consumption",
      "Household Coping Capacities", "Livelihood Sources",
      "Barriers to Income or Resources", "FSL Assistance (types)",
      "FSL Assistance Challenges", "FSL Assistance (perceived needs)",
      "Perceived Needs",
      # Health
      "Mortality", "Health Status", "Exposure to Disease",
      "Health Service Availability", "Health Service Accessibility",
      "Health Service Quality", "Health Service Utilization",
      "Coverage of Preventive Health Services",
      # Nutrition
      "Nutrition Status",
      "Nutrition Service Availability",
      "Nutrition Service Accessibility",
      "Nutrition Service Quality",
      "Nutrition Service Utilization",
      "Coverage of Preventive Nutrition Services",
      # WASH
      "Water Consumption Quality",
      "Water Consumption Quantity",
      "Household Water Availability",
      "Household Water Accessibility",
      "Household Water Utilization",
      "Household Water Stability",
      "Access to Critical WASH NFIs",
      "WASH Service Availability",
      "WASH Service Accessibility",
      "WASH Service Quality",
      "WASH Service Utilization",
      "Environmental Hygiene",
      "Sanitation",
      # Shelter
      "NFIs and Critical Assets",
      "Protection from Elements",
      "Protection from Vectors",
      "Crowdedness"
    )

    LETTERS_mod <- c(LETTERS, c("AA", "AB", "AC", "AD", "AE", "AF", "AG", "AH", "AI", "AJ", "AK", "AL", "AM", "AN", "AO"))

    ids <- LETTERS_mod[1:length(groups)]

    purrr::walk2(ids, groups, ~shiny::observeEvent(input[[paste0("add_", .x)]], {
      iphra_try({
        
        # ────────────────────────────────────────────────
        # --- Validation & Preconditions ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Adding new row for { .y }..."), origin = "analysis_qual_fsl:add_row")
        }, step = "mod_integrated_analysis_summary_server/unknown/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # --- Core Logic / Main Functionality ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          rv <- add_row(
          rv = rv,
          group_value = .y,
          summary_cache = summary_cache,
          suspend_hot = suspend_hot,
          restore_cached_summaries = restore_cached_summaries,
          session = session,
          redraw_trigger = redraw_trigger,
          group_col = "Dimension",
          summary_cols = c("Summary", "Quant_Severity", "Qual_Summary",
                           "Qual_Severity", "Overall_Severity")
        )
        }, step = "mod_integrated_analysis_summary_server/unknown/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # --- Result Handling / Output Actions ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Row successfully added for { .y }."), origin = "analysis_qual_fsl:add_row")
        }, step = "mod_integrated_analysis_summary_server/unknown/Result Handling")
        if (iphra_failed(result)) return(result)

}, on_error = "warn", origin = "analysis_qual_fsl:add_row", hint = "Check add_row logic or inputs.")
    }))

    purrr::walk2(ids, groups, ~shiny::observeEvent(input[[paste0("remove_", .x)]], {
      iphra_try({
        
        # ────────────────────────────────────────────────
        # --- Validation & Preconditions ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Removing row from { .y }..."), origin = "analysis_qual_fsl:remove_row")
        }, step = "mod_integrated_analysis_summary_server/unknown_2/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # --- Core Logic / Main Functionality ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          rv <- remove_row(
          rv = rv,
          group_value = .y,
          summary_cache = summary_cache,
          suspend_hot = suspend_hot,
          restore_cached_summaries = restore_cached_summaries,
          session = session,
          redraw_trigger = redraw_trigger,
          group_col = "Dimension",
          summary_cols = c("Summary", "Quant_Severity", "Qual_Summary",
                           "Qual_Severity", "Overall_Severity")
        )
        }, step = "mod_integrated_analysis_summary_server/unknown_2/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # --- Result Handling / Output Actions ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Row successfully removed from { .y }."), origin = "analysis_qual_fsl:remove_row")
        }, step = "mod_integrated_analysis_summary_server/unknown_2/Result Handling")
        if (iphra_failed(result)) return(result)

}, on_error = "warn", origin = "analysis_qual_fsl:remove_row", hint = "Check remove_row logic or inputs.")
    }))

    # ---- Dummy observer: Generate Qualitative Analysis ----
    shiny::observeEvent(input$generate_qual_analysis, {
      iphra_try({
        
        # ────────────────────────────────────────────────
        # --- Validation & Preconditions ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message("Starting qualitative analysis generation...", origin = "analysis_qual_fsl:generate")
        }, step = "mod_integrated_analysis_summary_server/observeEvent_generate_qual_analysis/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # --- Core Logic / Main Functionality ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # (future logic placeholder)
        # session$userData$analysis$generate_qualitative()
        }, step = "mod_integrated_analysis_summary_server/observeEvent_generate_qual_analysis/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # --- Result Handling / Output Actions ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message("Qualitative analysis generated (dummy).", origin = "analysis_qual_fsl:generate")
        }, step = "mod_integrated_analysis_summary_server/observeEvent_generate_qual_analysis/Result Handling")
        if (iphra_failed(result)) return(result)

}, on_error = "warn", origin = "analysis_qual_fsl:generate", hint = "Error in analysis generation.")
    })

    # ---- Dummy observer: Export Qualitative Analysis ----
    shiny::observeEvent(input$export_qual_analysis, {
      iphra_try({
        
        # ────────────────────────────────────────────────
        # --- Validation & Preconditions ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message("Preparing qualitative analysis export...", origin = "analysis_qual_fsl:export")
        }, step = "mod_integrated_analysis_summary_server/observeEvent_export_qual_analysis/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # --- Core Logic / Main Functionality ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # (future logic placeholder)
        # session$userData$analysis$export_qualitative()
        }, step = "mod_integrated_analysis_summary_server/observeEvent_export_qual_analysis/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # --- Result Handling / Output Actions ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message("Qualitative analysis export complete (dummy).", origin = "analysis_qual_fsl:export")
        }, step = "mod_integrated_analysis_summary_server/observeEvent_export_qual_analysis/Result Handling")
        if (iphra_failed(result)) return(result)

}, on_error = "warn", origin = "analysis_qual_fsl:export", hint = "Error during export.")
    })

    # ---- Dummy observer: Analysis Complete checkbox ----
    shiny::observeEvent(input$analysis_complete, {
      iphra_try({
        
        # ────────────────────────────────────────────────
        # --- Validation & Preconditions ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          status <- if (isTRUE(input$analysis_complete)) "checked" else "unchecked"
        iphra_message(iphra_txt("Analysis Complete checkbox { status }."), origin = "analysis_qual_fsl:complete")
        }, step = "mod_integrated_analysis_summary_server/observeEvent_analysis_complete/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # --- Core Logic / Main Functionality ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # (future logic placeholder)
        # session$userData$analysis$set_complete(status = input$analysis_complete)
        }, step = "mod_integrated_analysis_summary_server/observeEvent_analysis_complete/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # --- Result Handling / Output Actions ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(iphra_txt("Analysis completion state recorded (dummy)."), origin = "analysis_qual_fsl:complete")
        }, step = "mod_integrated_analysis_summary_server/observeEvent_analysis_complete/Result Handling")
        if (iphra_failed(result)) return(result)

}, on_error = "warn", origin = "analysis_qual_fsl:complete", hint = "Checkbox state handling error.")
    })

    # ---- Cache and restore summaries ----
    table_debounced <- shiny::debounce(reactive(input$integrated_table), 100)
    shiny::observeEvent(table_debounced(), {
      if (is.null(table_debounced()) || isTRUE(suspend_hot())) return()
      df_new <- rhandsontable::hot_to_r(table_debounced())

      n_new <- nrow(df_new); n_old <- nrow(rv$df)
      if (n_old >= n_new) {
        df_new$Dimension <- rv$df$Dimension[seq_len(n_new)]
      } else {
        ext <- rep(tail(rv$df$Dimension, 1L), n_new - n_old)
        df_new$Dimension <- c(rv$df$Dimension, ext)
      }

      group_rows <- get_group_rows(df_new, group_col = "Dimension")
      changed <- FALSE
      for (dim in names(group_rows)) {
        rows <- group_rows[[dim]]
        if (length(rows) == 0) next
        top <- rows[1]
        rest <- if (length(rows) > 1) rows[-1] else integer(0)
        group_summaries <- trimws(df_new$Summary[rows])
        chosen <- if (!is.na(group_summaries[1]) && nzchar(group_summaries[1])) {
          group_summaries[1]
        } else {
          idx <- which(nzchar(group_summaries) & !is.na(group_summaries))
          if (length(idx)) group_summaries[idx[1]] else ""
        }

        if (!identical(df_new$Summary[top], chosen)) {
          df_new$Summary[top] <- chosen
          changed <- TRUE
        }
        if (length(rest)) {
          if (any(nzchar(df_new$Summary[rest]) | is.na(df_new$Summary[rest]))) {
            df_new$Summary[rest] <- ""
            changed <- TRUE
          }
        }

        if (nzchar(chosen)) {
          old_val <- summary_cache[[dim]]
          if (is.null(old_val) || !identical(old_val, chosen)) summary_cache[[dim]] <- chosen
        } else if (!is.null(summary_cache[[dim]]) && summary_cache[[dim]] != "") {
          df_new$Summary[top] <- summary_cache[[dim]]
          changed <- TRUE
        }
      }

      if (changed && !identical(df_new, rv$df)) {
        suspend_hot(TRUE)
        rv$df <- df_new
        session$onFlushed(function() suspend_hot(FALSE), once = TRUE)
      }

      rv <- restore_cached_summaries(rv, summary_cache, group_col = "Dimension", summary_col = "Summary")
    }, ignoreInit = TRUE)
  })
}

## To be copied in the UI
# mod_integrated_analysis_summary_ui("integrated_analysis_summary_1")

## To be copied in the server
# mod_integrated_analysis_summary_server("integrated_analysis_summary_1")
