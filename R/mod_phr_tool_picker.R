#' Tool indicator picker module
#'
#' A spec-driven module that replaces one hand-written module per data
#' collection tool. For one tool of a [phr::Protocol]-like object it shows
#' Sector / Pillar / Sub-Pillar filters and an "available" / "selected"
#' drag-and-drop indicator picker, and keeps the tool object in sync (filters,
#' available and selected indicator codes, filtered survey).
#'
#' The module has no knowledge of which tools exist: the caller passes the
#' tool's `role` (its name in `protocol$tools`), the protocol flag telling
#' whether the tool was added, and the value of the indicator bank's `tool`
#' column that belongs to the tool.
#'
#' @name mod_phr_tool_picker
#' @param id Module id.
#' @param role Name of the tool in `protocol$tools`.
#' @param present_field Name of the protocol field that is `TRUE` when the tool
#'   has been added to the protocol (e.g. `".tool_household"`).
#' @param bank_tool Value of the `tool` column of the protocol's
#'   `modified_indicator_bank` identifying this tool's indicators.
#' @param label Human-readable tool label used in log messages.
#' @param match_codes_fn Optional unction(protocol, bank_tool) returning the
#'   indicator codes the \Match Objectives\ button selects. Defaults to
#'   [phr_match_objective_codes()].
#' @return `mod_phr_tool_picker_ui()` a [shiny::tagList]; the server returns
#'   `NULL` invisibly.
NULL

#' @rdname mod_phr_tool_picker
#' @export
mod_phr_tool_picker_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::conditionalPanel(
      condition = "output.tool_present == 'true'",
      ns = ns,
      shiny::fluidRow(
        shiny::column(4, shiny::uiOutput(ns("sector_filter_ui"))),
        shiny::column(4, shiny::uiOutput(ns("pillar_filter_ui"))),
        shiny::column(4, shiny::uiOutput(ns("subpillar_filter_ui")))
      ),
      shiny::fluidRow(
        shiny::column(2, shiny::uiOutput(ns("presets_ui"))),
        shiny::column(5, shiny::uiOutput(ns("available_ui"))),
        shiny::column(5, shiny::uiOutput(ns("selected_ui")))
      )
    )
  )
}

#' @rdname mod_phr_tool_picker
#' @export
mod_phr_tool_picker_server <- function(id, role, present_field, bank_tool, label = role,
                                       match_codes_fn = NULL) {
  force(id); force(role); force(present_field); force(bank_tool); force(label)
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    protocol_r <- phr_get_module_reactive("protocol", session)
    origin <- paste0(label, ": ", phrutils::phr_txt("Selection Sync"))
    get_tool <- function() {
      tools <- protocol_r()$tools

      # tools is an empty list() on a fresh Protocol; nothing to look up yet
      if (is.null(tools) || length(tools) == 0) return(NULL)

      tool <- tools[[role, exact = TRUE]]

      # A missing role or a plain list placeholder is "no tool"
      if (phr_is_tool(tool)) tool else NULL
    }

    all_indicators <- shiny::reactive({
      fw <- protocol_r()$framework
      shiny::req(!is.null(fw$modified_objectives_schema), !is.null(fw$modified_indicator_bank))
      objs <- fw$modified_objectives_schema[, c("sector", "pillar", "sub_pillar", "objective_code")]
      bank <- fw$modified_indicator_bank
      bank <- bank[bank$tool == bank_tool, c("objective_code", "indicator_code", "indicator_name")]
      dplyr::left_join(bank, objs, by = "objective_code")
    })

    filters <- phr_tool_filters_server(
      input, output, session,
      protocol_r = protocol_r, role = role,
      all_indicators_fn = function() all_indicators()
    )
    filtered_available <- filters$available

    # suspendWhenHidden = FALSE so the conditionalPanel reacts while the tab is hidden.
    output$tool_present <- shiny::renderText({
      if (isTRUE(protocol_r()[[present_field]])) "true" else "false"
    })
    shiny::outputOptions(output, "tool_present", suspendWhenHidden = FALSE)

    selected <- shiny::reactiveVal(character(0))
    selected_indicators <- shiny::reactive({
      inds <- all_indicators()
      inds[inds$indicator_code %in% selected(), ]
    })

    output$available_ui <- shiny::renderUI({
      labels <- filtered_available()
      sortable::rank_list(
        text = "Available Indicators",
        labels = unique(labels$indicator_name[!labels$indicator_code %in% selected()]),
        input_id = ns("available"),
        options = sortable::sortable_options(group = ns("indicators"))
      )
    })

    output$selected_ui <- shiny::renderUI({
      inds <- all_indicators()
      sortable::rank_list(
        text = "Selected Indicators (drag to reorder)",
        labels = inds$indicator_name[match(unique(selected()), inds$indicator_code)],
        input_id = ns("selected"),
        options = sortable::sortable_options(group = ns("indicators"))
      )
    })

    # ---- Presets: "Match Objectives" plus one button per entry of the tool's ..presets
    presets_r <- shiny::reactive({
      protocol_r()
      phr_tool_presets(get_tool())
    })
    preset_btn <- function(id, label, icon) {
      shiny::actionButton(ns(id), label, icon = shiny::icon(icon), class = "phr-preset-btn")
    }
    output$presets_ui <- shiny::renderUI({
      p <- presets_r()
      shiny::div(
        class = "box box-solid", shiny::div(class = "box-header", shiny::h3(class = "box-title", phrutils::phr_txt("Presets"))),
        shiny::div(
          class = "box-body",
          preset_btn("preset_match", phrutils::phr_txt("Match Objectives"), "bullseye"),
          lapply(seq_along(p), function(i) preset_btn(paste0("preset_", i), names(p)[i], "list-check"))
        )
      )
    })
    apply_codes <- function(codes) {
      avail <- unique(as.character(all_indicators()$indicator_code))
      selected(avail[avail %in% as.character(codes)])
    }
    shiny::observeEvent(input$preset_match, {
      codes <- if (is.function(match_codes_fn)) match_codes_fn(protocol_r(), bank_tool) else phr_match_objective_codes(protocol_r())
      apply_codes(codes)
    })
    preset_seen <- 0L
    shiny::observe({
      n <- length(presets_r())
      while (preset_seen < n) {
        preset_seen <<- preset_seen + 1L
        local({
          i <- preset_seen
          shiny::observeEvent(input[[paste0("preset_", i)]], {
            codes <- presets_r()[[i]]
            if (!is.null(codes)) apply_codes(codes)
          })
        })
      }
    })
    # ---- Persist the filter selection (and the choices it was made from) on the tool
    filter_spec <- list(
      sector = list(input = "sector_filter", col = "sector", plural = "sectors"),
      pillar = list(input = "pillar_filter", col = "pillar", plural = "pillars"),
      subpillar = list(input = "subpillar_filter", col = "sub_pillar", plural = "subpillars")
    )
    objective_filters_r <- shiny::reactive({
      protocol_r()$framework$master_objectives_schema[, c("objective_code", "sector", "pillar", "sub_pillar")]
    })
    for (f in filter_spec) local({
      f <- f
      shiny::observeEvent(input[[f$input]], {
        # Writing through `protocol$set(field = "tools", role = , member = )`
        # would create a list placeholder for a tool that was never added.
        tool <- get_tool()
        if (is.null(tool)) return()
        phr_save_tool_field(tool, paste0("selected_", f$plural), input[[f$input]])
        phr_save_tool_field(tool, paste0("available_", f$plural),
                            sort(unique(objective_filters_r()[[f$col]])))
      }, ignoreNULL = FALSE)
    })

    shiny::observeEvent(filtered_available(), {
      phr_save_tool_field(get_tool(), "available_indicator_codes",
                          unique(filtered_available()$indicator_code))
    }, ignoreNULL = FALSE)

    # ---- Restore filters and selection when a project file is loaded
    shiny::observeEvent(session$userData$flags$project_loaded, {
      shiny::req(shiny::isolate(session$userData$flags$project_loaded) > 0)
      tool <- shiny::isolate(protocol_r())$tools[[role]]
      if (is.null(tool)) return()
      filters$restore()
      codes <- as.character(phr_tool_field(tool, "selected_indicator_codes") %||% character(0))
      if (length(codes) > 0) selected(unique(codes))
    }, ignoreInit = TRUE)

    # ---- Keep the tool in sync with the selected list
    selected_input_d <- shiny::debounce(shiny::reactive(input$selected), 300)
    sync_state <- new.env()
    shiny::observeEvent(selected_input_d(), {
      phrutils::phr_try({
        inds <- all_indicators()
        codes <- as.character(inds$indicator_code[
          match(as.character(selected_input_d()), inds$indicator_name)
        ])
        codes <- codes[!is.na(codes)]
        if (identical(codes, sync_state$codes)) return(NULL)
        sync_state$codes <- codes
        selected(codes)

        chosen <- selected_indicators()
        tool <- get_tool()
        if (!is.null(tool)) tool$set(field = "..selected_indicator_codes",
                                     value = unique(as.character(chosen$indicator_code)))
        if (is.null(chosen) || nrow(chosen) == 0) return(NULL)

        tool$filter_survey_by_indicator(indicator_codes = chosen$indicator_code)
        phr_touch_module("protocol")

        phrutils::phr_message(
          paste0(phrutils::phr_txt("Selection synchronized with: "),
                 paste(selected_input_d(), collapse = ", ")),
          origin = origin
        )
      },
      on_error = "warn",
      origin = origin,
      hint = phrutils::phr_txt("Ensure the drag-and-drop or selection input is properly bound.")
      )
    })

    invisible(NULL)
  })
}
