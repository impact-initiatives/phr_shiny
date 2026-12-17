#' Sample size calculators for the planning module
#'
#' `mod_phr_planning_sample_size_*()` does not hard-code its calculators: it
#' takes a list of calculator definitions and renders each as a panel. A
#' calculator is a small Shiny module described by `phr_sample_calculator()`.
#' The default set (`phr_default_sample_calculators()`) holds the household,
#' individual, rate and data collection plan calculators. An application can
#' pass its own list, a modified default list, or add calculators of its own.
#'
#' A calculator's `server(id, ctx)` receives a context `ctx` with the reactives
#' `design` (`"simple_random"`, `"cluster"` or `NULL`), `total_population` and
#' `sampling_method` set in the module's sampling inputs. It must return a list
#' with `args`, a function returning the named list of arguments the
#' calculator contributes to `Sample$add_stratum()` when the user adds a
#' sample. `unselected_args` holds the values passed instead when the
#' calculator is not selected in "Select Calculation(s) to Add".
#'
#' @param id Calculator id. Used as the module id and as the value in the
#'   calculation picker, so it must be unique within the list.
#' @param label Label shown in the calculation picker.
#' @param ui Function of the module `id` returning the calculator panel. Use
#'   `phr_calc_panel()` for a panel that matches the default ones.
#' @param server Function `(id, ctx)` running the calculator module and
#'   returning `list(args = function() <named list>)`.
#' @param unselected_args Named list passed to `add_stratum()` when the
#'   calculator is not selected.
#' @param width Bootstrap column width (1-12) of the panel.
#' @return `phr_sample_calculator()` a list of class `phr_sample_calculator`;
#'   `phr_default_sample_calculators()` a named list of them.
#' @name phr_sample_calculators
NULL

#' @rdname phr_sample_calculators
#' @export
phr_sample_calculator <- function(id, label, ui, server, unselected_args = list(), width = 3L) {
  stopifnot(is.character(id), length(id) == 1L, nzchar(id),
            is.character(label), length(label) == 1L,
            is.function(ui), is.function(server), is.list(unselected_args))
  structure(
    list(id = id, label = label, ui = ui, server = server,
         unselected_args = unselected_args, width = as.integer(width)),
    class = "phr_sample_calculator"
  )
}

#' @rdname phr_sample_calculators
#' @export
phr_default_sample_calculators <- function() {
  cals <- list(
    phr_calc_household(),
    phr_calc_individual(),
    phr_calc_rate(),
    phr_calc_plan()
  )
  stats::setNames(cals, vapply(cals, function(x) x$id, ""))
}

#' Panel and result helpers for calculator UIs
#'
#' @param title Panel title.
#' @param ... Panel content.
#' @param label Label of the result.
#' @param outputId Output id of the result (already namespaced).
#' @return A [shiny::tag].
#' @name phr_calc_ui
NULL

#' @rdname phr_calc_ui
#' @export
phr_calc_panel <- function(title, ...) {
  shiny::wellPanel(
    class = "phr-calc-panel",
    shiny::h4(title, class = "phr-section-title"),
    ...
  )
}

#' @rdname phr_calc_ui
#' @export
phr_calc_result <- function(label, outputId) {
  shiny::tagList(
    shiny::tags$b(label),
    shiny::verbatimTextOutput(outputId)
  )
}

#' Configuration of the sample size module
#'
#' Bundles everything an application may vary in
#' [mod_phr_planning_sample_size_ui()]: which calculators are offered, the
#' site/cluster and household sampling method options, and which sampling
#' design (`"simple_random"` or `"cluster"`) each site method implies. Pass the
#' same object to the module UI and server.
#'
#' @param calculators Named list of [phr_sample_calculator()] objects; the
#'   choices of "Select Calculation(s) to Add".
#' @param site_methods Named character vector of site/cluster sampling methods
#'   (names are labels, values are the method codes).
#' @param hh_methods Named character vector of household sampling methods.
#' @param site_method_designs Named character vector mapping each value of
#'   `site_methods` to `"simple_random"` or `"cluster"`. Methods that are not
#'   mapped have no design, so calculators reject them.
#' @param selected_calculators Ids of `calculators` pre-selected in "Select
#'   Calculation(s) to Add". Defaults to all.
#' @param sample_fields Optional named character vector mapping survey design
#'   codes to the protocol field holding that design's `Sample` object, for
#'   example `c(RHS = "..sample_rhs", CBS = "..sample_cbs")`. When set, the
#'   module shows a Design selector and a Sample Table design switch, and
#'   strata are added to (and read from) the selected design's object. The
#'   default `NULL` uses the single `"sample_object"` field.
#' @param frame_fields Optional named character vector, same names as
#'   `sample_fields`, mapping each design to the protocol field holding its
#'   `SamplingFrame`. When set, the Sampling tab gets a Design select for the
#'   "Add Blank Frame" button (the button itself is always shown). The default `NULL` uses `"sampling_frame"`.
#' @param design_methods Optional named list, one element per design, each a
#'   list with `site` (named vector of 1st stage methods) and `hh` (named vector
#'   of 2nd stage methods, or `NULL` when the design has no 2nd stage). The
#'   method selects follow the selected Design. Default `NULL` offers
#'   `site_methods` and `hh_methods` for all designs.
#' @return A list of class `phr_sample_size_config`.
#' @name phr_sample_size_config
#' @export
phr_sample_size_config <- function(calculators = phr_default_sample_calculators(),
                                   site_methods = phr_default_site_methods(),
                                   hh_methods = phr_default_hh_methods(),
                                   site_method_designs = phr_default_site_method_designs(),
                                   selected_calculators = names(calculators),
                                   sample_fields = NULL,
                                   frame_fields = NULL,
                                   design_methods = NULL) {
  stopifnot(is.list(calculators), length(calculators) > 0L,
            all(vapply(calculators, inherits, logical(1), "phr_sample_calculator")),
            is.character(site_methods), length(site_methods) > 0L,
            is.character(hh_methods), length(hh_methods) > 0L,
            is.character(site_method_designs), !is.null(names(site_method_designs)),
            all(site_method_designs %in% c("simple_random", "cluster")),
            is.null(sample_fields) || (is.character(sample_fields) && !is.null(names(sample_fields))),
            is.null(frame_fields) || (is.character(frame_fields) && !is.null(names(frame_fields))),
            is.null(design_methods) || (is.list(design_methods) && !is.null(names(design_methods))))
  ids <- vapply(calculators, function(x) x$id, "")
  if (is.null(names(calculators)) || !identical(names(calculators), ids)) {
    calculators <- stats::setNames(calculators, ids)
  }
  if (anyDuplicated(ids)) stop("Calculator ids must be unique.", call. = FALSE)
  bad <- setdiff(selected_calculators, ids)
  if (length(bad)) stop("Unknown selected calculators: ", paste(bad, collapse = ", "), call. = FALSE)
  structure(
    list(calculators = calculators, site_methods = site_methods, hh_methods = hh_methods,
         site_method_designs = site_method_designs,
         selected_calculators = as.character(selected_calculators),
         sample_fields = sample_fields, frame_fields = frame_fields,
         design_methods = design_methods),
    class = "phr_sample_size_config"
  )
}

#' @rdname phr_sample_size_config
#' @export
phr_default_site_methods <- function() {
  c("SRS - equal allocation" = "simple_random_even",
    "SRS - proportional allocation" = "simple_random_proportional",
    "Systematic - equal allocation" = "systematic_even",
    "Systematic - proportional allocation" = "systematic_proportional",
    "All sites - proportional" = "proportional",
    "Cluster (PPS)" = "cluster")
}

#' @rdname phr_sample_size_config
#' @export
phr_default_hh_methods <- function() {
  c("SRS" = "simple_random", "Systematic" = "systematic", "RLC" = "rlc")
}

#' @rdname phr_sample_size_config
#' @export
phr_default_site_method_designs <- function() {
  c(simple_random_even = "simple_random", simple_random_proportional = "simple_random",
    systematic_even = "simple_random", systematic_proportional = "simple_random",
    purposive = "simple_random", proportional = "simple_random", cluster = "cluster")
}

#' Sampling design implied by a site/cluster sampling method
#' @noRd
phr_sample_design <- function(method, designs = phr_default_site_method_designs()) {
  if (is.null(method) || length(method) != 1L || is.na(method) || !method %in% names(designs)) {
    return(NULL)
  }
  unname(designs[[method]])
}

# The design effect only applies to cluster designs.
#' @noRd
phr_toggle_design_effect <- function(session, id, is_cluster) {
  shinyjs::toggleState(id, condition = is_cluster)
  shinyjs::runjs(sprintf("$('#%s').prop('readonly', %s);", session$ns(id),
                         tolower(as.character(!is_cluster))))
}

#' @noRd
phr_calc_need_design <- function(ctx) {
  design <- ctx$design()
  if (is.null(design)) {
    shiny::showNotification("Inappropriate sampling design chosen. Stopping operation.",
                            type = "warning")
  }
  design
}

#' @noRd
phr_fmt <- function(x) format(x, big.mark = ",")

# ---- household ---------------------------------------------------------------

#' @noRd
phr_calc_household <- function() {
  phr_sample_calculator(
    id = "household", label = "Household", width = 3L,
    unselected_args = list(
      pop_indicator = "General", pop_expected_prevalence = NA_real_,
      pop_precision = NA_real_, pop_nonresponse = NA_real_,
      pop_design_effect = NA_real_, pop_fpc = FALSE
    ),
    ui = function(id) {
      ns <- shiny::NS(id)
      phr_calc_panel(
        "Household-level Sample Size",
        shiny::selectInput(ns("indicator"), "Select Indicator:", choices = c("General", "Other")),
        shiny::numericInput(ns("expected_prevalence"), "Expected Prevalence (%):",
                            value = 10, min = 0, max = 100),
        shiny::numericInput(ns("precision"), "Desired Precision (%):", value = 5, min = 0.1, max = 50),
        shiny::numericInput(ns("nonresponse"), "Non-response Rate (%):", value = 10, min = 0, max = 100),
        shiny::numericInput(ns("design_effect"), "Design Effect:", value = 1, min = 1),
        shiny::checkboxInput(ns("fpc"), "Apply FPC?", value = FALSE),
        shiny::actionButton(ns("calculate"), "Calculate"),
        shiny::h5("Result", style = "margin-top:10px;"),
        shiny::verbatimTextOutput(ns("result"))
      )
    },
    server = function(id, ctx) {
      shiny::moduleServer(id, function(input, output, session) {
        size <- shiny::reactiveVal(NULL)
        shiny::observe(phr_toggle_design_effect(session, "design_effect",
                                                identical(ctx$design(), "cluster")))
        shiny::observeEvent(input$calculate, {
          design <- phr_calc_need_design(ctx)
          if (is.null(design)) return()
          phrutils::phr_try({
            size(phr::calculate_sample_size_general(
              expected_proportion = input$expected_prevalence,
              desired_precision = input$precision,
              non_response_rate = input$nonresponse,
              design = design,
              design_effect = input$design_effect,
              fpc = input$fpc,
              total_population = ctx$total_population(),
              number_clusters = NULL,
              confidence_level = 0.95
            ))
          }, on_error = "warn",
          origin = phrutils::phr_txt("Planning: Household Sample"),
          hint = phrutils::phr_txt("Check numeric inputs or missing data fields if this fails."))
        })
        output$result <- shiny::renderText({
          shiny::req(size())
          phr_fmt(size())
        })
        list(args = function() list(
          pop_indicator = input$indicator,
          pop_expected_prevalence = input$expected_prevalence,
          pop_precision = input$precision,
          pop_nonresponse = input$nonresponse,
          pop_design_effect = input$design_effect,
          pop_fpc = input$fpc
        ))
      })
    }
  )
}

# ---- individual --------------------------------------------------------------

#' @noRd
phr_calc_individual <- function() {
  phr_sample_calculator(
    id = "individual", label = "Individual", width = 3L,
    unselected_args = list(
      ind_indicator = NA_character_, ind_expected_prevalence = NA_real_,
      ind_precision = NA_real_, ind_nonresponse = NA_real_,
      ind_design_effect = NA_real_, ind_avg_hh_size = NA_real_,
      ind_subpop_prop = NA_real_, ind_fpc = FALSE
    ),
    ui = function(id) {
      ns <- shiny::NS(id)
      phr_calc_panel(
        "Individual-level Sample Size",
        shiny::selectInput(ns("indicator"), "Select Indicator:",
                           choices = c("GAM by MUAC", "Other"), selected = "GAM by MUAC"),
        shiny::numericInput(ns("expected_prevalence"), "Expected Prevalence (%):",
                            value = 10, min = 0, max = 100),
        shiny::numericInput(ns("precision"), "Desired Precision (%):", value = 5, min = 0.1, max = 50),
        shiny::numericInput(ns("nonresponse"), "Non-response Rate (%):", value = 10, min = 0, max = 100),
        shiny::numericInput(ns("design_effect"), "Design Effect:", value = 1, min = 1),
        shiny::numericInput(ns("avg_hh_size"), "Average Household Size:", value = 5, min = 1),
        shiny::numericInput(ns("subpop_prop"), "Proportion of Sub-population (%):",
                            value = 100, min = 0, max = 100),
        shiny::checkboxInput(ns("fpc"), "Apply FPC?", value = FALSE),
        shiny::actionButton(ns("calculate"), "Calculate"),
        shiny::h5("Result", style = "margin-top:10px;"),
        phr_calc_result("Total People", ns("total_people")),
        phr_calc_result("Total Households", ns("total_households"))
      )
    },
    server = function(id, ctx) {
      shiny::moduleServer(id, function(input, output, session) {
        size <- shiny::reactiveVal(NULL)
        shiny::observe(phr_toggle_design_effect(session, "design_effect",
                                                identical(ctx$design(), "cluster")))
        shiny::observeEvent(input$calculate, {
          design <- phr_calc_need_design(ctx)
          if (is.null(design)) return()
          phrutils::phr_try({
            size(phr::calculate_sample_size_individual(
              expected_proportion = input$expected_prevalence,
              desired_precision = input$precision,
              non_response_rate = input$nonresponse,
              design = design,
              design_effect = input$design_effect,
              fpc = input$fpc,
              average_household_size = input$avg_hh_size,
              sub_population_percent = input$subpop_prop,
              total_population = ctx$total_population(),
              num_clusters = NULL,
              confidence_level = 0.95
            ))
          }, on_error = "warn",
          origin = phrutils::phr_txt("Planning: Individual Sample"),
          hint = phrutils::phr_txt("Check numeric inputs or missing data fields if this fails."))
        })
        output$total_people <- shiny::renderText({ shiny::req(size()); phr_fmt(size()[1]) })
        output$total_households <- shiny::renderText({ shiny::req(size()); phr_fmt(size()[2]) })
        list(args = function() list(
          ind_indicator = input$indicator,
          ind_expected_prevalence = input$expected_prevalence,
          ind_precision = input$precision,
          ind_nonresponse = input$nonresponse,
          ind_design_effect = input$design_effect,
          ind_avg_hh_size = input$avg_hh_size,
          ind_subpop_prop = input$subpop_prop,
          ind_fpc = input$fpc
        ))
      })
    }
  )
}

# ---- rate --------------------------------------------------------------------

#' @noRd
phr_calc_rate <- function() {
  phr_sample_calculator(
    id = "rate", label = "Rate", width = 3L,
    unselected_args = list(
      rate_indicator = NA_character_, rate_expected_rate = NA_real_,
      rate_precision = NA_real_, rate_nonresponse = NA_real_,
      rate_design_effect = NA_real_, rate_recall_days = NA_real_,
      rate_avg_hh_size = NA_real_, rate_fpc = FALSE
    ),
    ui = function(id) {
      ns <- shiny::NS(id)
      phr_calc_panel(
        "Rate Sample Size",
        shiny::selectInput(ns("indicator"), "Select Indicator:",
                           choices = c("Crude Death Rate", "Other"), selected = "Crude Death Rate"),
        shiny::numericInput(ns("expected_rate"), "Expected Death Rate:", value = 0.5, min = 0, max = 100),
        shiny::numericInput(ns("precision"), "Desired Precision:", value = 0.1, min = 0.01, max = 50),
        shiny::numericInput(ns("nonresponse"), "Non-response Rate (%):", value = 10, min = 0, max = 100),
        shiny::numericInput(ns("design_effect"), "Design Effect:", value = 1, min = 1),
        shiny::numericInput(ns("recall_days"), "Number of Recall Days:", value = 30, min = 1),
        shiny::numericInput(ns("avg_hh_size"), "Average Household Size:", value = 5, min = 1),
        shiny::checkboxInput(ns("fpc"), "Apply FPC?", value = FALSE),
        shiny::actionButton(ns("calculate"), "Calculate"),
        shiny::h5("Result", style = "margin-top:10px;"),
        phr_calc_result("Total Households", ns("total_households")),
        phr_calc_result("Total People", ns("total_people")),
        phr_calc_result("Total Person-Time", ns("total_person_time"))
      )
    },
    server = function(id, ctx) {
      shiny::moduleServer(id, function(input, output, session) {
        size <- shiny::reactiveVal(NULL)
        shiny::observe(phr_toggle_design_effect(session, "design_effect",
                                                identical(ctx$design(), "cluster")))
        shiny::observeEvent(input$calculate, {
          design <- phr_calc_need_design(ctx)
          if (is.null(design)) return()
          phrutils::phr_try({
            size(phr::calculate_sample_size_rate(
              expected_rate = input$expected_rate,
              desired_precision = input$precision,
              non_response_rate = input$nonresponse,
              design = design,
              design_effect = input$design_effect,
              number_clusters = NULL,
              recall_days = input$recall_days,
              average_household_size = input$avg_hh_size,
              fpc = input$fpc,
              total_population = ctx$total_population(),
              confidence_level = 0.95,
              multiplier = 10000
            ))
          }, on_error = "warn",
          origin = phrutils::phr_txt("Planning: Mortality Sample"),
          hint = phrutils::phr_txt("Check numeric inputs or missing data fields if this fails."))
        })
        output$total_households <- shiny::renderText({ shiny::req(size()); phr_fmt(size()[1]) })
        output$total_people <- shiny::renderText({ shiny::req(size()); phr_fmt(size()[2]) })
        output$total_person_time <- shiny::renderText({ shiny::req(size()); phr_fmt(size()[3]) })
        list(args = function() list(
          rate_indicator = input$indicator,
          rate_expected_rate = input$expected_rate,
          rate_precision = input$precision,
          rate_nonresponse = input$nonresponse,
          rate_design_effect = input$design_effect,
          rate_recall_days = input$recall_days,
          rate_avg_hh_size = input$avg_hh_size,
          rate_fpc = input$fpc
        ))
      })
    }
  )
}

# ---- data collection plan ----------------------------------------------------

#' @noRd
phr_calc_plan <- function() {
  phr_sample_calculator(
    id = "plan", label = "Plan", width = 3L,
    unselected_args = list(
      teams = NA_real_, avg_interview_time = NA_real_, clusters_per_day = NA_real_,
      enumerators_per_team = NA_real_, avg_rest_time = NA_real_, avg_travel_time = NA_real_,
      start_time = NA_character_, end_time = NA_character_
    ),
    ui = function(id) {
      ns <- shiny::NS(id)
      phr_calc_panel(
        "Data Collection Planning",
        shiny::numericInput(ns("sample_size_plan"), "Total Sample Size", value = 1, min = 1),
        shiny::numericInput(ns("n_teams"), "Number of Teams", value = 2, min = 1),
        shiny::numericInput(ns("n_enum"), "Enumerators per Team", value = 3, min = 1),
        shiny::numericInput(ns("clusters_per_day"), "Clusters per Day", value = 2, min = 1),
        shiny::numericInput(ns("interview_time"), "Interview Time (minutes)", value = 30, min = 1),
        shiny::numericInput(ns("travel_time"), "Travel Time (minutes)", value = 30, min = 0),
        shiny::numericInput(ns("rest_time"), "Rest Time (minutes)", value = 60, min = 0),
        shiny::textInput(ns("start_time"), "Start Time", value = "08:00"),
        shiny::textInput(ns("end_time"), "End Time", value = "17:00"),
        shiny::actionButton(ns("calculate"), "Calculate"),
        shiny::h5("Result", style = "margin-top:10px;"),
        phr_calc_result("Interviews / Enumerator / Day", ns("interviews_per_enumday")),
        phr_calc_result("Estimated Days", ns("days")),
        phr_calc_result("Recommended Cluster Size", ns("psu_size")),
        phr_calc_result("Recommended Clusters", ns("psus_needed"))
      )
    },
    server = function(id, ctx) {
      shiny::moduleServer(id, function(input, output, session) {
        interviews_per_enumday <- shiny::reactiveVal(NULL)
        days <- shiny::reactiveVal(NULL)
        psus_needed <- shiny::reactiveVal(NULL)
        psu_size <- shiny::reactiveVal(NULL)
        shiny::observeEvent(input$calculate, {
          design <- phr_calc_need_design(ctx)
          if (is.null(design)) return()
          phrutils::phr_try({
            plan <- phr::estimate_field_plan(
              sample_design = design,
              number_of_teams = input$n_teams,
              enumerators_per_team = input$n_enum,
              number_of_psu_per_team_per_day = input$clusters_per_day,
              start_time = input$start_time,
              end_time = input$end_time,
              average_interview_time = input$interview_time,
              average_travel_time = input$travel_time,
              average_rest_time = input$rest_time,
              total_sample_size = input$sample_size_plan
            )
            interviews_per_enumday(plan[["num_interview_per_enum_per_day"]])
            days(plan[["num_days"]])
            if (design == "cluster") {
              psus_needed(plan[["num_psu_needed"]])
              psu_size(plan[["psu_size"]])
            } else {
              psus_needed(NULL)
              psu_size(NULL)
            }
          }, on_error = "warn",
          origin = phrutils::phr_txt("Planning: Survey Days"),
          hint = phrutils::phr_txt("Check time fields or numeric entries if this fails."))
        })
        show <- function(rv) shiny::renderText({ shiny::req(rv()); phr_fmt(rv()) })
        output$interviews_per_enumday <- show(interviews_per_enumday)
        output$days <- show(days)
        output$psus_needed <- show(psus_needed)
        output$psu_size <- show(psu_size)
        list(args = function() list(
          teams = input$n_teams,
          avg_interview_time = input$interview_time,
          clusters_per_day = input$clusters_per_day,
          enumerators_per_team = input$n_enum,
          avg_rest_time = input$rest_time,
          avg_travel_time = input$travel_time,
          start_time = input$start_time,
          end_time = input$end_time
        ))
      })
    }
  )
}
