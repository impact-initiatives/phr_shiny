# ==============================================================================
# app_context_template.R -- START HERE when building an app on phrshiny
# ==============================================================================
#
# Copy this file to `R/app_context.R` of your golem app and change every
# "EDIT:" value. Do NOT rename the functions (`app_context()`, `app_workflow()`,
# `app_tool_definitions()`, ...): they are the standard interface that
# `app_ui.R` / `app_server.R` call, so only what they return is app-specific.
# It is the ONE place that
# contextualizes the generic phrshiny/phr modules to your application. The
# reference implementation is iphraApp's `R/app_context.R`.
#
#   file.copy(system.file("templates/app_context_template.R", package = "phrshiny"),
#             "R/app_context.R")
#
# HOW THE PIECES FIT
#   phr       R6 classes (protocols, tools, sampling, analysis)
#   phrutils  messages, translations, error handling
#   phrshiny  generic Shiny modules + workflow engine, configured by objects
#             built in this file
#   your app  `app_ui.R` / `app_server.R` call phrshiny modules and pass them
#             the configuration below
#
# SECTIONS
#   1 Identity and branding   2 Protocol            3 Tool inventory
#   4 Tool contextualization  5 Data modules        6 Goals and objectives
#   7 Workflow and status     8 Generic helpers
#
# ALSO APP-SPECIFIC, OUTSIDE THIS FILE
#   * your protocol class (section 2), if you subclass `phr::SurveyProtocol`
#   * `app_ui.R`: menu, header logo, browser tab title, tab layout (tab `value`
#     must equal workflow step ids), hidden save buttons (`filetype`)
#   * `inst/app/www/`: logo and CSS overrides
#   * `inst/resources/translations.json` + `.onLoad` calling
#     `phrshiny::phr_translations_register("<yourpkg>")` (phrshiny registers its
#     own keys; add only the ones specific to your app)
#   * DESCRIPTION / golem-config.yml: package name (= `app_package` below)
#   * project save/load: `phrshiny::phr_project_files_server()` handles it
#     from `ctx$file_ext` / `ctx$file_version`; pass its result to
#     `phr_shell_server(save_project = )`. The UI needs a hidden
#     `shinyFiles::shinySaveButton("save_project")` and a
#     `fileInput("load_project_file")` accepting `ctx$file_ext`.
#
# WIRING IN app_server.R (see iphraApp for the full example)
#   ctx <- app_context()
#   output$app_title <- renderText(phrutils::phr_txt(ctx$title, lang = lang_r()))
#   phrshiny::phr_shell_server(input, session, save_project = app_save_project_file,
#                              log_prefix = ctx$log_prefix,
#                              about_title = ctx$about_title, about = ctx$about)
#   phrshiny::phr_configure_session(app_package = ctx$app_package,
#                                   settings = ctx$settings(), alias_module = "protocol",
#                                   livelihoods = ctx$livelihoods)
#   phrshiny::phr_set_module("protocol", ctx$new_protocol(), session)
#   phrshiny::phr_workflow_server(input, output, session, app_workflow(), sess, lang_r)
#   phrshiny::mod_phr_goals_server("goals", config = app_goals_config())
#   phrshiny::mod_phr_data_import_server("data_import", app_data_config(), lang_r)
#   (and the standardization / quality / cleaning / tools modules likewise)
#
# CHECKLIST
#   1. Fill section 1, choose the protocol (2).
#   2. List your tools (3) and, if needed, their editors (4).
#   3. Describe datasets (5) and the goals form (6).
#   4. Define workflow steps and status rules (7); keep ids in sync with app_ui.R.
#   5. Add any new wording to your translations.json.
# ==============================================================================


# ==============================================================================
# SECTION 1 -- Identity and branding
# ==============================================================================
# EDIT: `file_ext` extension of saved project files (used for the save dialog
#       and Open Project input in app_ui.R via `app_context()$file_ext`);
#       `file_version` bump on breaking changes to the on-disk format.
# EDIT: app_package (= DESCRIPTION Package), title (translatable), about UI,
#       settings (named list of app-wide settings stored in project files;
#       `list()` if none).
app_context <- function() {
  list(
    file_ext = "myapp",
    file_version = "1.0.0",
    # Styling: your stylesheet (copy app-theme-template.css to inst/app/www/css/)
    # and optional design-token overrides such as list(primary = "#1B5E9A").
    theme = list(css = "www/css/app-theme.css", vars = list()),
    # Functions your app calls from other packages; checked at start-up.
    api_requirements = list(
      phr = c("SurveyProtocol"),
      phrutils = c("phr_txt", "phr_message", "phr_try")
    ),
    # Optional: constructor arguments your protocol class passes upward.
    api_init_checks = list(),
    app_package = "myapp",
    app_label = "myapp",
    project_name = "MyApp",
    title = "My Assessment Application",
    log_prefix = "app_logs_",
    about_title = "About MyApp",
    about = function() {
      shiny::tagList(
        shiny::h3("My Assessment Application"),
        shiny::p("Version: 0.0.0.9000"),
        shiny::p("Describe your application here.")
      )
    },
    settings = function() list(),
    # Optional livelihoods mapping; NULL to disable. Otherwise a list with
    #   default_mapping: data frame with columns `variable` and `category`
    #                    (optional `dataset`, `value`; NA = any dataset / whole variable)
    #   categories:      character vector of allowed category names
    # Users edit it in Settings > Context Settings > Livelihoods (needs a menu
    # item with input id `context_settings_btn`).
    livelihoods = NULL,
    new_protocol = function() app_new_protocol()
  )
}


# ==============================================================================
# SECTION 2 -- Protocol
# ==============================================================================
# The central phr object of a session, registered under the module key
# "protocol". EDIT: use `phr::SurveyProtocol` directly or your own subclass
# (R6, `inherit = phr::SurveyProtocol`) and set its starting metadata.
app_new_protocol <- function() {
  phr::SurveyProtocol$new(
    assessment_title = "MyApp",
    country_name = "TBD",
    month_year = format(Sys.Date(), "%Y-%m-01")
  )
}


# ==============================================================================
# SECTION 3 -- Tool inventory
# ==============================================================================
# `app_tool_definitions()`: one entry per data collection tool.
#   name  tool role/id stored in the protocol (must be a tool your protocol
#         allows, e.g. `protocol$get_allowable_tools()`)
#   label display name        code short prefix for sheet/file names
# `app_tool_picker_specs()`: one row per tool tab under "Tools".
#   id module id, role = tool name, present_field = protocol flag meaning
#   "tool selected", bank_tool = indicator-bank key, tab_label = tab title.
# EDIT: replace the example row(s); add one row to each function per tool.
app_tool_definitions <- function() {
  list(
    list(name = "tool_household_v1", label = "Household", code = "household")
  )
}

app_tool_picker_specs <- function() {
  s <- function(id, role, present, bank, tab) {
    list(id = id, role = role, present_field = present, bank_tool = bank, tab_label = tab)
  }
  list(
    s("tools_household", "tool_household_v1", ".tool_household", "household", "Household Survey")
  )
}


# ==============================================================================
# SECTION 4 -- Tool contextualization (optional editors)
# ==============================================================================
# Configures `phrshiny::phr_tools_editors_config()`:
#   core_lists        choice lists always editable (named list of lists of
#                     list names), titles in `core_titles`; `filter_lists`
#                     get a filter box
#   sectoral_specs    question groups by variable-name `pattern` with a
#                     choice list in `lists`; `code` = indicator code;
#                     optional `note` (UI) and `renderer` (JS cell renderer)
#   barrier_specs     barrier tables: title, indicator `code`, `domains`
#   vaccination_specs vaccine age eligibility: `code`, `min`, `max`, `unit`
#   is_household      predicate selecting which tool objects get the editors
# EDIT: keep only what applies; pass NULL/empty list for the rest.
app_tools_editors_config <- function() {
  phrshiny::phr_tools_editors_config(
    core_lists = list(admin = c("admin1", "admin2")),
    core_titles = c(admin = "Admin Areas"),
    filter_lists = c("admin1", "admin2"),
    sectoral_specs = list(),
    barrier_specs = list(),
    vaccination_specs = list(),
    is_household = function(tool) inherits(tool, "HouseholdTool")
  )
}


# ==============================================================================
# SECTION 5 -- Data modules (import, standardization, quality, cleaning)
# ==============================================================================
# Builds `phrshiny::phr_data_config()` shared by the four data modules.
#   groups       one per tool: id, title, `shared_file` (TRUE when several
#                datasets are sheets of one file) and `slots`. A slot has
#                key, label, class (a phr data class, e.g. "Data"), link
#                (TRUE = linked to the parent dataset) and a sheet-name
#                `pattern` regex.
#   link_names / link_by_self / link_by_other / parent_class
#                only needed when some datasets link to a parent dataset
#   uuid_patterns / link_patterns  regexes used to guess id/link columns
#   labels       wording for your unit of analysis (see iphraApp for keys)
# EDIT: simplest case is one flat "Data" dataset per tool, built from section 3.
app_data_config <- function() {
  defs <- app_tool_definitions()
  groups <- lapply(defs, function(d) list(
    id = d$name, title = d$label,
    slots = list(list(key = d$code, label = paste(d$label, "data"),
                      class = "Data", link = FALSE, pattern = ""))
  ))
  phrshiny::phr_data_config(
    groups = groups,
    tools = defs,
    uuid_patterns = c("uuid", "_uuid", "instanceID", "_id", "id")
  )
}


# ==============================================================================
# SECTION 6 -- Goals and objectives
# ==============================================================================
# Builds `phrshiny::phr_goals_config()`. Panels (any number):
#   phr_goals_form_panel()      sections of fields (names = protocol metadata
#                               fields); goals lists with `locked` / `member`
#   phr_goals_timeline_panel()  phases with dated milestones
#   phr_goals_table_panel()     editable table with typed/dropdown columns
# plus `goal_statements`, `objective_presets` (named sets of objective codes)
# and `complete_key` (session flag read in section 7).
# EDIT: replace the example panel; see iphraApp for a complete configuration.
app_goals_config <- function() {
  fld <- phrshiny::phr_goals_field
  sec <- phrshiny::phr_goals_section
  general <- phrshiny::phr_goals_form_panel(
    "General Information",
    list(sec("Assessment Metadata", list(
      fld("assessment_title", "Assessment Title"),
      fld("country_name", "Country Name"),
      fld("month_year", "Month/Year")
    )))
  )
  phrshiny::phr_goals_config(
    info_panels = list(general),
    goal_statements = character(0),
    objective_presets = list(),
    complete_key = "goals_complete"
  )
}


# ==============================================================================
# SECTION 7 -- Workflow and status
# ==============================================================================
# The ordered steps in the sidebar, each with a traffic-light status
# (grey n/a, red not started, yellow in progress, green done) and optional
# detail table. A status rule is `function(ctx)` returning a colour;
# ctx$module("protocol" | "datasets" | "analytics"), ctx$session and ctx$tx()
# (translate) are available. Step ids must equal the tab `value`s in app_ui.R.
# `placeholder = TRUE` shows a step that is not implemented yet.
#
# 7a. Completion flags: session-wide reactiveVals a module sets when the user
#     marks a step complete; the status rules read them. Use
#     `phrshiny::phr_session_rv(session, key, default)`.
app_goals_complete_rv <- function(session) phrshiny::phr_session_rv(session, "goals_complete", FALSE)

# 7b. State evaluators: pure functions from protocol/data objects to a state.
#     EDIT: the fields and criteria that define "started" and "complete" for
#     your protocol.
app_goals_state <- function(proto) {
  meta <- tryCatch(proto$get(field = "..metadata"), error = function(e) NULL)
  required <- c("assessment_title", "country_name", "month_year")  # EDIT
  any_content <- !is.null(meta) && any(vapply(required, function(f) {
    x <- meta[[f]]
    !is.null(x) && length(x) > 0 && any(!is.na(x) & nzchar(trimws(as.character(x))))
  }, logical(1)))
  list(any = any_content)
}

# 7c. The workflow. EDIT: add steps (see iphraApp for status/detail tables for
#     tools, planning, standardization, quality, cleaning and analysis) and
#     keep the sidebar in sync. Groups use `children`.
app_workflow <- function() {
  step <- phrshiny::phr_workflow_step
  goals_status <- function(ctx) {
    p <- ctx$module("protocol")
    if (is.null(p)) return("grey")
    if (!isTRUE(app_goals_state(p)$any)) "red"
    else if (isTRUE(app_goals_complete_rv(ctx$session)())) "green" else "yellow"
  }
  phrshiny::phr_workflow(
    steps = list(
      step("goals", "Goals and Objectives",
           "Define the assessment goals and objectives.",
           "glyphicon-flag", status = goals_status),
      step("import", "Data Import", "Import the collected data.",
           "glyphicon-import",
           status = function(ctx) if (length(ctx$module("datasets") %||% list())) "green" else "red")
    ),
    sidebar = list(list(value = "goals"), list(value = "import"))
  )
}


# ==============================================================================
# SECTION 8 -- Generic helpers (nothing to change)
# ==============================================================================
`%||%` <- function(x, y) if (is.null(x)) y else x
