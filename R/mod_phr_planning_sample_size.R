#' Planning: sample size and sampling module
#'
#' Sampling inputs, a set of pluggable sample size calculators (see
#' [phr_sample_calculator()]), the sample table and the sampling tab (frame
#' import, validation, sample draw and export). The calculators and the
#' protocol module are parameters, so an application can supply its own.
#'
#' @param id Module id.
#' @param config A [phr_sample_size_config()] object: the calculators and the
#'   site/household sampling method options. Pass the same object to the UI and
#'   the server.
#' @param lang_r Reactive language code (reserved for translations).
#' @param protocol_module Session module key holding the `phr::SurveyProtocol`.
#' @param complete_rv Function `(session, which)` returning the session-shared
#'   reactiveVal toggled by the "Mark Complete" buttons, `which` being `"size"`
#'   or `"sampling"`. Defaults to [phr_planning_complete_rv()].
#' @param seed Seed used when drawing the sample.
#' @return UI: a [shiny::tagList]. Server: invisible `NULL`.
#' @name mod_phr_planning_sample_size
#' @importFrom shiny NS tagList
NULL

#' @rdname mod_phr_planning_sample_size
#' @export
mod_phr_planning_sample_size_ui <- function(id, config = phr_sample_size_config()) {
  ns <- NS(id)
  calculators <- config$calculators
  act_btn <- function(x, color) {
    tagAppendAttributes(x, class = paste("phr-act", paste0("phr-act--", color)))
  }
  cal_choices <- stats::setNames(names(calculators), vapply(calculators, function(x) x$label, ""))
  cal_panels <- lapply(calculators, function(cal) {
    column(width = cal$width, class = "phr-calc-col", cal$ui(ns(cal$id)))
  })
  tagList(

    shinyjs::useShinyjs(),
    tags$style(HTML(".phr-greyed-out{opacity:.5; pointer-events:none;}")),
    br(),


    # MAIN SPLIT LAYOUT

    fluidRow(


      # LEFT SIDE (3/4 WIDTH): Tabset

      column(width = 9,

             tabsetPanel(
               id = ns("sample_tabs"),
               type = "tabs",

               # TAB 1: SAMPLE SIZE

               tabPanel(
                 title = "Sample Size",
                 br(),

                 # Top-level controls
                 phr_actions_panel(
                   label = "Sampling Inputs",
                 div(
                   style = "width:100%; display:grid; grid-template-columns:repeat(5, minmax(0, 1fr)); grid-template-rows:auto auto; grid-auto-flow:column; column-gap:16px;",
                   textInput(ns("population_name"), "Population Name:",
                             value = "Population A", width = "100%"),
                   if (is.null(config$sample_fields)) div() else selectInput(
                     ns("survey_design"), "Design:",
                     choices = names(config$sample_fields), width = "100%"
                   ),
                   numericInput(ns("total_households"), "Total Households:",
                                value = 1000, min = 1, width = "100%"),
                   numericInput(ns("total_population"), "Total Population:",
                                value = 5000, min = 1, width = "100%"),
                   selectInput(
                     ns("sampling_method_site"),
                     "1st Stage Sampling Method:",
                     choices = if (is.null(config$design_methods)) config$site_methods else config$design_methods[[1]]$site,
                     width = "100%"
                   ),
                   selectInput(
                     ns("sampling_method_hh"),
                     "2nd Stage Sampling Method (HH):",
                     choices = if (is.null(config$design_methods)) config$hh_methods else config$design_methods[[1]]$hh,
                     width = "100%"
                   ),
                   numericInput(ns("n_sites"), "Number Clusters/Sites:",
                                value = 6, min = 1, width = "100%"),
                   shinyWidgets::pickerInput(
                     ns("sample_to_add"),
                     "Select Calculation(s) to Add:",
                     choices = cal_choices,
                     selected = config$selected_calculators,
                     multiple = TRUE,
                     width = "100%",
                     options = shinyWidgets::pickerOptions(
                       actionsBox = TRUE,
                       noneSelectedText = "None selected"
                     )
                   ),
                   div(
                     style = "display:flex; align-items:flex-end; padding-bottom:15px;",
                     tagAppendAttributes(
                       actionButton(ns("add_sample"), "Add Sample", icon = icon("plus")),
                       class = "phr-act phr-act--blue", style = "height:34px;"
                     )
                   ),
                   div(
                     style = "display:flex; align-items:flex-end; padding-bottom:15px;",
                     tagAppendAttributes(
                       actionButton(ns("complete_size"), "Mark Complete", icon = icon("flag-checkered")),
                       class = "phr-act phr-act--green", style = "height:34px;"
                     )
                   )
                 )
                 ),
                 hr(),

                 # Pluggable calculators
                 div(id = ns("calculators_wrap"),
                     do.call(fluidRow, unname(cal_panels)))
               ),


               # TAB 3: SAMPLING

               tabPanel(
                 title = "Sampling",
                 br(),

                 phr_actions_panel(
                   label = "Sampling Controls",
                   tags$style(HTML(
                     ".phr-act{width:100%; min-height:34px; font-size:11px; padding:4px 5px;
                        line-height:1.2; white-space:normal; color:#333; border:1px solid rgba(0,0,0,.15);}
                      .phr-act--blue{background:#d6e8fa;} .phr-act--teal{background:#d3f0ec;}
                      .phr-act--purple{background:#e6dcf5;} .phr-act--yellow{background:#fbf0c4;}
                      .phr-act--orange{background:#fde0c8;} .phr-act--green{background:#d4efd6;}
                      .phr-act--red{background:#f8d0d0;} .phr-act--grey{background:#e4e7ea;}
                      .phr-act:hover,.phr-act:focus{filter:brightness(.95); color:#222;}"
                   )),
                   div(
                     style = "width:100%; display:grid; grid-template-columns:repeat(6, minmax(0, 1fr)); gap:6px; align-items:center; padding-bottom:6px;",
                     # Top row
                     if (!is.null(config$frame_fields)) div(
                       style = "margin-bottom:-15px;",
                       selectInput(ns("frame_design"), NULL,
                                   choices = names(config$frame_fields), width = "100%")
                     ) else div(),
                     if (!is.null(config$frame_fields)) act_btn(
                       actionButton(ns("add_blank_frame"), "Add Blank Frame", icon = icon("table")), "teal") else div(),
                     uiOutput(ns("reserve_btn_ui")),
                     act_btn(actionButton(ns("draw_sample"), "Draw Sample", icon = icon("dice")), "blue"),
                     act_btn(actionButton(ns("validate_frame"), "Validate Frame", icon = icon("circle-check")), "yellow"),
                     act_btn(downloadButton(ns("export_sampling"), "Export Sampling"), "orange"),
                     # Bottom row
                     div(),
                     act_btn(actionButton(ns("import_frame_btn"), "Import Frame", icon = icon("file-import")), "purple"),
                     div(
                       style = "margin-bottom:-15px;",
                       numericInput(ns("n_reserves"), NULL, value = 0, min = 0, width = "100%")
                     ),
                     act_btn(actionButton(ns("clear_sample"), "Clear Sample", icon = icon("eraser")), "red"),
                     act_btn(actionButton(ns("save_frame"), "Save Frame", icon = icon("floppy-disk")), "green"),
                     act_btn(actionButton(ns("complete_sampling"), "Mark Complete", icon = icon("flag-checkered")), "green")
                   )
                 ),

                 br(),

                 div(
                   class = "phr-sampling-layout",

                   # Left table
                   div(
                     class = "phr-sampling-col phr-sampling-col--table",
                     h4("Sampling Frame", class = "phr-section-title"),
                     div(
                       style = "display:flex; gap:6px; margin-bottom:6px;",
                       tagAppendAttributes(
                         actionButton(ns("frame_add_rows"), NULL, icon = icon("plus"),
                                      title = "Add 10 rows"),
                         class = "phr-act phr-act--blue", style = "width:40px;"),
                       tagAppendAttributes(
                         actionButton(ns("frame_remove_row"), NULL, icon = icon("minus"),
                                      title = "Remove last row"),
                         class = "phr-act phr-act--red", style = "width:40px;")
                     ),
                     div(
                       class = "phr-table-frame",
                       rhandsontable::rHandsontableOutput(ns('sampling_frame'))
                     )
                   ),

                   # Right table
                   div(
                     class = "phr-sampling-col phr-sampling-col--table",
                     h4("Sample Results", class = "phr-section-title"),
                     div(
                       class = "phr-table-frame",
                       rhandsontable::rHandsontableOutput(ns('sample_results'))
                     )
                   )
                 )
               )
             )
      ),


      # RIGHT SIDE (1/4 WIDTH): Always Visible Table

      column(width = 3, style = "min-width: 300px;",
             h4("Sample Table", style = "font-size:14px;"),

             if (!is.null(config$sample_fields)) selectInput(
               ns("view_design"), "Design:",
               choices = names(config$sample_fields), width = "100%"
             ),

             fluidRow(
               column(
                 6,
                 selectInput(
                   ns("remove_target"),
                   "Select Population:",
                   choices = NULL,
                   width = "100%"
                 )
               ),
               column(
                 6,
                 br(),
                 actionButton(
                   ns("remove_sample"),
                   "Remove Row",
                   class = "btn-danger btn-sm",
                   width = "100%"
                 )
               )
             ),

             div(
               style = "max-height: 800px; overflow-y: auto;",
               rhandsontable::rHandsontableOutput(ns("samples_table"))
             )
      )
    )
  )
}

#' @rdname mod_phr_planning_sample_size
#' @export
mod_phr_planning_sample_size_server <- function(id, lang_r = NULL,
                                                config = phr_sample_size_config(),
                                                protocol_module = "protocol",
                                                complete_rv = phr_planning_complete_rv,
                                                seed = 987) {
  calculators <- config$calculators
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    protocol_r <- phr_get_module_reactive(protocol_module, session)

    # INITIALIZATION

    updating_dropdown <- reactiveVal(FALSE)  # new flag to prevent re-entry loops

    # Initialize master data frame with all fields

    # Protocol field of the Sample object for a design ("sample_object" when
    # the config defines no designs)
    sample_field <- function(design = NULL) {
      sf <- config$sample_fields
      if (is.null(sf)) return("sample_object")
      design <- design %||% names(sf)[1]
      if (!design %in% names(sf)) design <- names(sf)[1]
      unname(sf[[design]])
    }
    view_field <- function() sample_field(input$view_design)

    # Protocol field of the SamplingFrame for a design
    frame_field <- function(design = NULL) {
      ff <- config$frame_fields
      if (is.null(ff)) return("sampling_frame")
      design <- design %||% names(ff)[1]
      if (!design %in% names(ff)) design <- names(ff)[1]
      unname(ff[[design]])
    }
    active_frame <- function() frame_field(input$frame_design)

    # Method choices follow the selected design; a design without a 2nd stage
    # has that select disabled.
    observeEvent(input$survey_design, {
      dm <- config$design_methods[[input$survey_design]]
      if (is.null(dm)) return()
      updateSelectInput(session, "sampling_method_site", choices = dm$site)
      if (is.null(dm$hh)) {
        shinyjs::disable("sampling_method_hh")
      } else {
        shinyjs::enable("sampling_method_hh")
        updateSelectInput(session, "sampling_method_hh", choices = dm$hh)
      }
    })

    # Exhaustive 1st stage in CBS involves no sampling: grey out the
    # calculators and the number of sites.
    observe({
      exhaustive <- identical(input$survey_design, "CBS") &&
        identical(input$sampling_method_site, "exhaustive")
      for (id in c("calculators_wrap", "n_sites", "sample_to_add")) {
        shinyjs::toggleState(id, condition = !exhaustive)
      }
      shinyjs::toggleClass("calculators_wrap", "phr-greyed-out", condition = exhaustive)
    })

    samples <- reactive({
      obj <- protocol_r()

      obj$get(
        field = view_field(),
        member = "sample_table"
      )
    })

    # samples <- reactive({
    #   protocol_r()$get(field = "sample_object", member = "sample_table")
    # })

    sampling_frame_data <- reactive({
      protocol_r()$get(field = active_frame(), member = "..log_df")
    })

    sample_results_data <- reactive({
      protocol_r()$get(field = active_frame(), member = "drawn_sample_full")
    })

    # RENDER filtered table for display

    output$samples_table <- rhandsontable::renderRHandsontable({

      tbl <- samples()

      req(tbl, nrow(tbl) > 0)

      # Use stratum_id as column names
      stratum_names <- tbl$stratum_id

      # Remove stratum_id from data
      tbl_t <- tbl[, setdiff(names(tbl), "stratum_id"), drop = FALSE]

      # Transpose
      tbl_t <- as.data.frame(t(tbl_t), stringsAsFactors = FALSE)

      # Set column names from stratum_id
      colnames(tbl_t) <- stratum_names

      rhandsontable::rhandsontable(
        tbl_t,
        readOnly = TRUE,
        rowHeaders = rownames(tbl_t), rowHeaderWidth = 120
      )

    })

    # ▶️ OUTPUT - SAMPLING FRAME ####
    output$sampling_frame <- rhandsontable::renderRHandsontable({

      df <- sampling_frame_data()
      if (is.null(df)) return(NULL)

      rhandsontable::rhandsontable(
        df,
        rowHeaders = NULL,
        width = "100%",
        height = 500
      ) |>
        rhandsontable::hot_cols(
          columnSorting = TRUE,
          stretchH = "all"
        )
    })

    # ▶️ OUTPUT - SAMPLE STRATUM TABLE ####
    output$sample_results <- rhandsontable::renderRHandsontable({

            df <- sample_results_data()
      if (is.null(df)) {
                return(NULL)
      }

            rhandsontable::rhandsontable(
        df,
        rowHeaders = NULL,
        width = "100%",
        height = 500,
        readOnly = TRUE   # ← prevents direct editing by user
      ) |>
        rhandsontable::hot_cols(
          columnSorting = TRUE,
          stretchH = "all"
        )
    })


    # Calculators: each is a module returning the stratum arguments it adds.
    ctx <- list(
      design = reactive(phr_sample_design(input$sampling_method_site, config$site_method_designs)),
      total_population = reactive(input$total_population),
      sampling_method = reactive(input$sampling_method_site)
    )
    cal_servers <- lapply(calculators, function(cal) cal$server(cal$id, ctx))
    names(cal_servers) <- names(calculators)

    stratum_calc_args <- function() {
      selected <- input$sample_to_add
      args <- lapply(names(calculators), function(nm) {
        if (nm %in% selected) cal_servers[[nm]]$args() else calculators[[nm]]$unselected_args
      })
      unlist(args, recursive = FALSE)
    }

    observeEvent(input$add_sample, {
      phrutils::phr_try({
        args <- c(
          list(
            stratum_id = input$population_name,
            stratum_name = input$population_name,
            population_size = input$total_population,
            total_households = input$total_households,
            sampling_method_site = input$sampling_method_site,
            sampling_method_hh = input$sampling_method_hh,
            n_psu = input$n_sites
          ),
          stratum_calc_args()
        )
        add_field <- sample_field(input$survey_design)
        hh_off <- !is.null(config$design_methods) &&
          is.null(config$design_methods[[input$survey_design]]$hh)
        if (hh_off) args$sampling_method_hh <- NA_character_
        do.call(protocol_r()$call, c(list(field = add_field, member = "add_stratum"), args))
        protocol_r()$call(field = add_field, member = "calculate_sample_sizes")
        if (!is.null(config$sample_fields) && !identical(add_field, view_field())) {
          updateSelectInput(session, "view_design", selected = input$survey_design)
        }
        phr_touch_module(module_name = "protocol", session = session)
        phrutils::phr_message("New sample added successfully.", origin = "Sample Module: Add Sample")
      }, on_error = "warn")
    })

    # ▶️ OBSERVE - UPDATE POPULATION DROPDOWN ####

    # ---- Sync remove_target dropdown with samples()
    observeEvent(samples(), {
      phrutils::phr_try({

        # 1️⃣ VALIDATION

        result <- phrutils::phr_try_step({
          if (isTRUE(updating_dropdown())) return()
        updating_dropdown(TRUE)
        on.exit(updating_dropdown(FALSE), add = TRUE)

        tbl <- samples()
        if (is.null(tbl) || nrow(tbl) == 0) {
          updateSelectInput(session, "remove_target", choices = character(0))
          return(NULL)
        }
        }, step = "mod_planning_sample_size_server/unknown/Validation")
        if (phrutils::phr_failed(result)) return(result)

        # 2️⃣ CORE LOGIC

        result <- phrutils::phr_try_step({
          choices <- unique(tbl$stratum_id)
        sel <- input$remove_target
        if (!sel %in% choices) sel <- tail(choices, 1)

        updateSelectInput(
          session,
          "remove_target",
          choices = choices,
          selected = sel
        )
        }, step = "mod_planning_sample_size_server/unknown/Core Logic")
        if (phrutils::phr_failed(result)) return(result)


},
      on_error = "warn",
      origin = phrutils::phr_txt("Remove Target Dropdown Sync"),
      hint = phrutils::phr_txt("Check reactive samples() or input bindings if this fails.")
      )
    },
    ignoreInit = FALSE)


    # ▶️ OBSERVE - REMOVE SAMPLE BUTTON ####

    observeEvent(input$remove_sample, {
      phrutils::phr_try({

        # 1️⃣ VALIDATION ----

        result <- phrutils::phr_try_step({
          current <- samples()
        if (is.null(current) || !nrow(current)) {
          phrutils::phr_warning("No rows to remove.",
                        origin = "Sample Module: Remove Sample",
                        hint = "Add a population first.")
          return(NULL)
        }

        target <- trimws(input$remove_target %||% "")
        if (target == "") {
          phrutils::phr_warning("No population selected to remove.",
                        origin = "Sample Module: Remove Sample",
                        hint = "Choose a population name from the dropdown.")
          return(NULL)
        }
        }, step = "mod_planning_sample_size_server/observeEvent_remove_sample/Validation")
        if (phrutils::phr_failed(result)) return(result)

        # 2️⃣ CORE LOGIC####

        result <- phrutils::phr_try_step({

          protocol_r()$call(
            field = view_field(),
            member = "remove_stratum",
            strata_name = input$remove_target
          )

          phr_touch_module(module_name = "protocol", session = session)

        }, step = "mod_planning_sample_size_server/observeEvent_remove_sample/Core Logic")
        if (phrutils::phr_failed(result)) return(result)

      },
      on_error = "warn",
      origin = phrutils::phr_txt("Sample Module: Remove Sample"),
      hint   = phrutils::phr_txt("Check reactive sample frame or dropdown value if this fails.")
      )
    })



    # ▶️ OBSERVE - ADD BLANK FRAME ####
    observeEvent(input$add_blank_frame, {
      phrutils::phr_try({
        n <- 10L
        blank <- data.frame(
          stratum = rep(NA_character_, n),
          psu = rep(NA_character_, n),
          population_size = rep(NA_real_, n),
          inclusion = rep(TRUE, n),
          sampled_psu = rep(NA_character_, n),
          allocated_sample = rep(NA_real_, n),
          stringsAsFactors = FALSE
        )
        protocol_r()$set(field = active_frame(), member = "..log_df", value = blank)
        phr_touch_module(module_name = "protocol", session = session)
      },
      on_error = "warn",
      origin = "Sample Module: Add Blank Frame",
      hint = "Check that the sampling frame object exists for this design."
      )
    })

    # ▶️ OBSERVE - ADD / REMOVE FRAME ROWS ####
    observeEvent(input$frame_add_rows, {
      phrutils::phr_try({
        df <- sampling_frame_data()
        req(is.data.frame(df))
        blank <- df[rep(NA_integer_, 10L), , drop = FALSE]
        if ("inclusion" %in% names(blank)) blank$inclusion <- TRUE
        rownames(blank) <- NULL
        protocol_r()$set(field = active_frame(), member = "..log_df",
                         value = rbind(df, blank))
        phr_touch_module(module_name = "protocol", session = session)
      }, on_error = "warn", origin = "Sample Module: Add Frame Rows",
      hint = "Add a blank frame first.")
    })

    observeEvent(input$frame_remove_row, {
      phrutils::phr_try({
        df <- sampling_frame_data()
        req(is.data.frame(df), nrow(df) > 0L)
        protocol_r()$set(field = active_frame(), member = "..log_df",
                         value = df[-nrow(df), , drop = FALSE])
        phr_touch_module(module_name = "protocol", session = session)
      }, on_error = "warn", origin = "Sample Module: Remove Frame Row",
      hint = "The sampling frame has no rows.")
    })

    # ▶️ OBSERVE - IMPORT SAMPLING FRAME ####

    observeEvent(input$import_frame_btn, {
      showModal(modalDialog(
        title = "Import Sampling Frame",
        easyClose = TRUE,
        p(class = "text-muted",
          "Choose a CSV or Excel file with columns stratum, psu, population_size and inclusion."),
        fileInput(ns("import_frame"), label = NULL, accept = c(".csv", ".xlsx", ".xls"), width = "100%"),
        footer = modalButton("Cancel")
      ))
    })

    observeEvent(input$import_frame, {

      phrutils::phr_try({

        req(input$import_frame)

        file_path <- input$import_frame$datapath
        file_ext  <- tolower(tools::file_ext(input$import_frame$name))

        imported_df <- switch(
          file_ext,
          csv = read.csv(
            file_path,
            stringsAsFactors = FALSE
          ),
          xlsx = as.data.frame(
            readxl::read_excel(file_path)
          ),
          xls = as.data.frame(
            readxl::read_excel(file_path)
          ),
          stop("Unsupported file type.")
        ) |>
          dplyr::mutate(
            inclusion = ifelse(inclusion == "False", FALSE, TRUE))

        # Check required columns
        required_cols <- c(
          "stratum",
          "psu",
          "population_size",
          "inclusion"
        )

        missing_cols <- setdiff(required_cols, names(imported_df))

        if (length(missing_cols) > 0) {
          phrutils::phr_warning(
            sprintf(
              "Missing required columns: %s",
              paste(missing_cols, collapse = ", ")
            )
          )
          return()
        }

        # Optional columns must be NA_real_ if present
        for (col in c("sampled_psu", "allocated_sample")) {
          if (col %in% names(imported_df)) {
            imported_df[[col]] <- NA_real_
          }
        }

        # ---- Coerce required column types

        imported_df$stratum <- as.character(imported_df$stratum)
        imported_df$psu <- as.character(imported_df$psu)

        imported_df$population_size <- suppressWarnings(
          as.numeric(imported_df$population_size)
        )

        imported_df$inclusion <- dplyr::case_when(
          imported_df$inclusion %in% c(TRUE, "TRUE", "true", 1, "1") ~ TRUE,
          imported_df$inclusion %in% c(FALSE, "FALSE", "false", 0, "0") ~ FALSE,
          TRUE ~ NA
        )

        # if (any(is.na(imported_df$inclusion))) {
        #   phrutils::phr_warning(
        #     "Some values in 'inclusion' could not be converted to logical (TRUE/FALSE)."
        #   )
        #   return()
        # }

        # ---- Validate coercion results

        bad_population_size <- !is.na(imported_df$population_size) &
          !is.finite(imported_df$population_size)

        if (any(bad_population_size)) {
          phrutils::phr_warning(
            "Invalid values detected in 'population_size'. Values could not be converted to numeric."
          )
          return()
        }

        bad_inclusion <- !is.na(imported_df$inclusion) &
          !imported_df$inclusion %in% c(TRUE, FALSE)

        if (any(bad_inclusion)) {
          phrutils::phr_warning(
            "Invalid values detected in 'inclusion'. Values must be coercible to TRUE/FALSE."
          )
          return()
        }

        protocol_r()$set(
          field = active_frame(),
          member = "..log_df",
          value = imported_df
        )

        phr_touch_module(
          module_name = "protocol",
          session = session
        )

      },
      on_error = "warn",
      origin = "Sample Module: Import Sampling Frame",
      hint = "Verify file format and sampling frame structure."
      )

      removeModal()

    })



    # ▶️ OBSERVE - RESERVE CLUSTER TOGGLE ####
    reserves_on <- reactiveVal(FALSE)

    observeEvent(input$toggle_reserves, {
      reserves_on(!isTRUE(reserves_on()))
    })

    output$reserve_btn_ui <- renderUI({
      on <- isTRUE(reserves_on())
      tagAppendAttributes(
        actionButton(
          ns("toggle_reserves"),
          if (on) "Reserve Clusters: On" else "Reserve Clusters: Off",
          icon = icon(if (on) "toggle-on" else "toggle-off")
        ),
        class = paste("phr-act", if (on) "phr-act--teal" else "phr-act--grey")
      )
    })

    observe({
      shinyjs::toggleState("n_reserves", condition = isTRUE(reserves_on()))
    })

    # ▶️ OBSERVE - EXPORT SAMPLING ####
    output$export_sampling <- downloadHandler(
      filename = function() paste0("sampling_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content = function(file) {
        get_member <- function(m) {
          x <- tryCatch(protocol_r()$get(field = active_frame(), member = m), error = function(e) NULL)
          if (is.data.frame(x)) x else data.frame()
        }
        writexl::write_xlsx(
          list(
            SamplingFrame = get_member("..log_df"),
            DrawnSample = get_member("drawn_sample"),
            DrawnSampleFull = get_member("drawn_sample_full")
          ),
          path = file
        )
      }
    )

    # ▶️ OBSERVE - SAVE SAMPLING FRAME ####
    observeEvent(input$save_frame, {
      phrutils::phr_try({
        df <- if (!is.null(input$sampling_frame)) {
          rhandsontable::hot_to_r(input$sampling_frame)
        } else {
          sampling_frame_data()
        }
        req(is.data.frame(df))
        protocol_r()$set(field = active_frame(), member = "..log_df", value = df)
        phr_touch_module(module_name = "protocol", session = session)
        showNotification(phrutils::phr_txt("Sampling frame saved to the protocol."),
                         type = "message")
      }, on_error = "warn", origin = "Sample Module: Save Frame",
      hint = "Add or import a sampling frame first.")
    })

    # ▶️ OBSERVE - VALIDATE SAMPLING FRAME ####
    observeEvent(input$validate_frame, {
      res <- tryCatch(
        protocol_r()$call(field = active_frame(), member = "validate"),
        error = function(e) e
      )
      failed <- inherits(res, "error") || isFALSE(res) ||
        isTRUE(tryCatch(phrutils::phr_failed(res), error = function(e) FALSE))
      if (failed) {
        msg <- if (inherits(res, "error")) conditionMessage(res) else
          phrutils::phr_txt("the sampling frame is not valid, see the log.")
        showNotification(paste0(phrutils::phr_txt("Validate"), ": ", msg),
                         type = "error", duration = 15)
      } else {
        showNotification(
          paste0(phrutils::phr_txt("Validate"), ": ", phrutils::phr_txt("sampling frame is valid")),
          type = "message")
      }
      phr_touch_module(module_name = "protocol", session = session)
    })

    # MARK COMPLETE
    size_complete <- complete_rv(session, "size")
    sampling_complete <- complete_rv(session, "sampling")

    observeEvent(input$complete_size, {
      size_complete(!isTRUE(size_complete()))
    })
    observeEvent(input$complete_sampling, {
      sampling_complete(!isTRUE(sampling_complete()))
    })

    observe({
      done <- isTRUE(size_complete())
      updateActionButton(
        session, "complete_size",
        label = if (done) "Mark Incomplete" else "Mark Complete",
        icon = icon(if (done) "rotate-left" else "flag-checkered")
      )
    })
    observe({
      done <- isTRUE(sampling_complete())
      updateActionButton(
        session, "complete_sampling",
        label = if (done) "Mark Incomplete" else "Mark Complete",
        icon = icon(if (done) "rotate-left" else "flag-checkered")
      )
    })

    # ▶️ OBSERVE - DRAW SAMPLE ####
    observeEvent(input$draw_sample, {

      phrutils::phr_try({

        protocol_r()$call(
          field = active_frame(),
          member = "draw_sample",
          strata_table = protocol_r()$get(field = sample_field(input$frame_design), member = "sample_table"),
          seed = seed,
          n_reserve = if (isTRUE(reserves_on())) input$n_reserves else 0
        )

        "SUCCESS"

      },
      on_error = "warn",
      origin = "Sample Module: Draw Sample",
      hint = "Check sampling paramaters."
      )

      phr_touch_module(module_name = "protocol", session = session)

    })

    observeEvent(input$clear_sample, {

      phrutils::phr_try({

        protocol_r()$call(
          field = active_frame(),
          member = "clear_sample",
          frame = NULL
        )

        phrutils::phr_message("Drawn sample cleared.", origin = "Sample Module: Clear Sample")

      },
      on_error = "warn",
      origin = "Sample Module: Clear Sample",
      hint = "Check the sampling frame."
      )

      phr_touch_module(module_name = "protocol", session = session)

    })


    # ▶️ OBSERVE - SAMPLING FRAME EDIT DETECTION ####

    observeEvent(input$sampling_frame, {
      phrutils::phr_try({

        updated_frame <- rhandsontable::hot_to_r(input$sampling_frame)

        protocol_r()$set(
          field = active_frame(),
          member = "..log_df",
          value = updated_frame)

        phr_touch_module(
          module_name = "protocol",
          session = session
          )
        },
      on_error = "warn",
      origin = phrutils::phr_txt("Sample Module: Sampling Frame Update"),
      hint   = phrutils::phr_txt("Ensure rhandsontable input is correctly bound or re-rendered if updates fail.")
      )
    })

  })
}

