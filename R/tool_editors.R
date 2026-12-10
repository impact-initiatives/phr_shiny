phr_tool_codes <- function(tool) {
  as.character(phr_tool_field(tool, "selected_indicator_codes") %||% character(0))
}

#' Configuration for the tool editors
#'
#' @param core_lists Named list of core choice-list groups, e.g.
#'   `list(admin = c("admin1", "cluster"), team = c("team"))`.
#' @param core_titles Named character vector of tab titles per group.
#' @param filter_lists Core lists that get a `filter` column.
#' @param sectoral_specs Named list of `list(title, pattern/names, lists, code,
#'   note, renderer)`; `code` limits the tab to tools selecting that indicator.
#' @param barrier_specs Named list of `list(title, code, domains)`.
#' @param vaccination_specs Named list of `list(title, code, min, max, unit)`.
#' @param is_household Function `(tool)` deciding whether to show the
#'   household/sectoral tabs.
#' @param household_note Survey name of the household definition note.
#' @return A list.
#' @export
phr_tools_editors_config <- function(core_lists = list(), core_titles = character(0),
                                     filter_lists = character(0), sectoral_specs = list(),
                                     barrier_specs = list(), vaccination_specs = list(),
                                     is_household = function(tool) FALSE,
                                     household_note = "note_household") {
  list(
    core_lists = core_lists, core_titles = as.list(core_titles), filter_lists = filter_lists,
    sectoral_specs = sectoral_specs, barrier_specs = barrier_specs,
    vaccination_specs = vaccination_specs, is_household = is_household,
    household_note = household_note
  )
}

# Contextualization settings that are not part of the XLSForm (barrier domains,
# vaccination age ranges) are kept on the tool object itself.
phr_ctx_meta <- function(tool) {
  m <- attr(tool, "phr_ctx_meta")
  if (is.null(m)) list() else m
}

phr_ctx_meta_set <- function(tool, key, value) {
  m <- phr_ctx_meta(tool)
  m[[key]] <- value
  attr(tool, "phr_ctx_meta") <- m
  invisible(tool)
}

# Choice list used by the select question(s) of an indicator (NA if none).
phr_indicator_list <- function(tool, code) {
  sv <- phr_tool_field(tool, "revised_survey")
  if (is.data.frame(sv) && all(c("indicator_code", "type") %in% names(sv))) {
    ty <- as.character(sv$type[as.character(sv$indicator_code) %in% code])
    ty <- ty[grepl("^select_(one|multiple)\\s+", ty)]
    if (length(ty)) return(strsplit(trimws(sub("^select_(one|multiple)\\s+", "", ty[1])), "\\s+")[[1]][1])
  }
  ch <- phr_tool_choices(tool)
  if (is.data.frame(ch) && all(c("list_name", "indicator_code") %in% names(ch))) {
    l <- ch$list_name[as.character(ch$indicator_code) %in% code & !is.na(ch$list_name)]
    if (length(l)) return(as.character(l[1]))
  }
  NA_character_
}

# Survey questions (select/text/note) attached to the given indicator codes.
phr_indicator_questions <- function(tool, codes) {
  sv <- phr_tool_field(tool, "revised_survey")
  if (!is.data.frame(sv) || !all(c("name", "type", "indicator_code") %in% names(sv))) return(character(0))
  ok <- as.character(sv$indicator_code) %in% codes & !is.na(sv$name) & !is.na(sv$type) &
    grepl("^(select_|text|integer|decimal|note)", sv$type)
  unique(as.character(sv$name[ok]))
}

#' Tool editors server ("Update Core Survey Questions" / "Contextualize Tool")
#'
#' Registers the modal UIs, handsontable renderers and save handlers on the
#' calling module's namespace. Everything application specific comes from
#' `config`, see [phr_tools_editors_config()].
#'
#' @param input,output,session Shiny module objects of the calling module.
#' @param get_tool Function `(role)` returning a Tool object.
#' @param active_role Function returning the currently selected role.
#' @param label_of Function `(role)` returning a display label.
#' @param touch Function called after changes were saved.
#' @param get_protocol Function returning the Protocol (or NULL).
#' @param get_all_roles Function returning all role names.
#' @param config A [phr_tools_editors_config()] list.
#' @export
phr_tools_editors_server <- function(input, output, session, get_tool, active_role, label_of, touch,
                                     get_protocol = function() NULL,
                                     get_all_roles = function() character(0),
                                     config = phr_tools_editors_config()) {
  ns <- session$ns
  notify <- function(msg, type = "message") shiny::showNotification(msg, type = type)

  edit_role <- shiny::reactiveVal(NULL)
  version <- shiny::reactiveVal(0L)
  tool_now <- function() {
    version()
    r <- edit_role()
    if (is.null(r)) NULL else get_tool(r)
  }

  core <- config$core_lists
  specs <- config$sectoral_specs

  # ---- Core survey questions ---------------------------------------------------
  filter_lists <- config$filter_lists
  core_df <- shiny::reactiveValues()

  list_extra <- function(l) if (l %in% filter_lists) "filter" else character(0)

  # Current table contents: the live widget if rendered, else the stored data.
  core_current <- function(l) {
    hot <- input[[paste0("core_", l)]]
    if (!is.null(hot)) {
      df <- tryCatch(rhandsontable::hot_to_r(hot), error = function(e) NULL)
      if (is.data.frame(df)) {
        df[] <- lapply(df, as.character)
        return(df)
      }
    }
    shiny::isolate(core_df[[l]])
  }

  list_tab <- function(l) {
    top <- if (identical(l, "cluster")) {
      shiny::div(
        style = "margin-bottom:8px;",
        shiny::actionButton(ns("core_cluster_full"), "Insert Full Sampling Frame", class = "btn-sm btn-default"),
        shiny::actionButton(ns("core_cluster_sample"), "Insert Sample from Frame", class = "btn-sm btn-default")
      )
    }
    shiny::tabPanel(
      l, shiny::br(), top,
      shiny::h5("Question"),
      shiny::uiOutput(ns(paste0("core_q_", l))),
      shiny::h5("Choices"),
      shiny::div(
        style = "margin-bottom:8px;",
        shiny::actionButton(ns(paste0("core_add_", l)), "+ 10 rows", class = "btn-xs btn-default"),
        shiny::actionButton(ns(paste0("core_rm_", l)), "- 10 rows", class = "btn-xs btn-default")
      ),
      rhandsontable::rHandsontableOutput(ns(paste0("core_", l)))
    )
  }

  list_tabs <- function(lists, selected) {
    lists <- intersect(lists, selected)
    if (!length(lists)) return(shiny::p(class = "text-muted", "No subtabs selected."))
    do.call(shiny::tabsetPanel, c(
      list(id = ns(paste0("core_sub_", lists[[1]]))),
      lapply(lists, list_tab)
    ))
  }

  picker <- function(id, choices) {
    shinyWidgets::pickerInput(
      ns(id), "Subtabs to include in the tool", choices = choices, selected = choices,
      multiple = TRUE, width = "100%",
      options = list(`actions-box` = TRUE, `selected-text-format` = "count > 3")
    )
  }

  for (grp in names(core)) {
    local({
      g <- grp
      output[[paste0("core_", g, "_tabs")]] <- shiny::renderUI(list_tabs(core[[g]], input[[paste0("core_pick_", g)]]))
    })
  }

  shiny::observeEvent(input$core_update, {
    r <- active_role()
    if (is.null(r)) return()
    edit_role(r)
    version(version() + 1L)
    tool <- get_tool(r)
    for (l in unlist(core)) {
      df <- if (is.null(tool)) NULL else phr_choice_list_df(tool, l, list_extra(l))
      core_df[[l]] <- phr_blank_rows(df, 10L)
    }
    shiny::showModal(shiny::modalDialog(
      title = paste("Update Core Survey Questions -", label_of(r)),
      size = "l", easyClose = FALSE,
      shiny::p(class = "text-muted", "Edit the cells directly; right-click a table to insert or remove rows. Empty rows are removed on save."),
      do.call(shiny::tabsetPanel, lapply(names(core), function(g) {
        shiny::tabPanel(
          config$core_titles[[g]] %||% g, shiny::br(),
          picker(paste0("core_pick_", g), core[[g]]), shiny::uiOutput(ns(paste0("core_", g, "_tabs")))
        )
      })),
      footer = shiny::tagList(
        shiny::modalButton("Cancel"),
        shiny::actionButton(ns("core_save"), "Save", class = "btn-primary", icon = shiny::icon("save")),
        shiny::actionButton(ns("core_save_all"), "Save in All Tools", class = "btn-success", icon = shiny::icon("layer-group"))
      )
    ))
  })

  for (l in unlist(core)) {
    local({
      lname <- l
      output[[paste0("core_q_", lname)]] <- shiny::renderUI({
        tool <- tool_now()
        shiny::req(tool)
        q <- phr_core_question_df(tool, lname)
        if (!nrow(q)) {
          return(shiny::p(class = "text-muted", "This question is not in the survey yet; it will be added on save."))
        }
        shiny::tags$table(
          class = "table table-condensed table-bordered", style = "font-size:12px;",
          shiny::tags$thead(shiny::tags$tr(lapply(names(q), shiny::tags$th))),
          shiny::tags$tbody(lapply(seq_len(nrow(q)), function(i) {
            shiny::tags$tr(lapply(q[i, ], function(v) shiny::tags$td(if (is.na(v)) "" else v)))
          }))
        )
      })
      output[[paste0("core_", lname)]] <- rhandsontable::renderRHandsontable({
        df <- core_df[[lname]]
        shiny::req(df)
        phr_hot(df)
      })
      shiny::observeEvent(input[[paste0("core_add_", lname)]], {
        core_df[[lname]] <- phr_blank_rows(core_current(lname), 10L)
      }, ignoreInit = TRUE)
      shiny::observeEvent(input[[paste0("core_rm_", lname)]], {
        df <- core_current(lname)
        core_df[[lname]] <- df[seq_len(max(nrow(df) - 10L, 1L)), , drop = FALSE]
      }, ignoreInit = TRUE)
    })
  }

  insert_psus <- function(member) {
    tool <- tool_now()
    if (is.null(tool)) return()
    sf <- tryCatch(get_protocol()$get(field = "sampling_frame", member = member), error = function(e) NULL)
    if (!is.data.frame(sf) || !nrow(sf) || !"psu" %in% names(sf)) {
      notify(
        paste0("No PSUs found in the sampling frame (", member, "). Draw or import a sample in the planning tab first."),
        "warning"
      )
      return()
    }
    psus <- unique(as.character(sf$psu[!is.na(sf$psu)]))
    df <- phr_drop_empty_rows(core_current("cluster"))
    new <- setdiff(psus, df$name)
    if (length(new)) {
      add <- phr_blank_rows(df, length(new))[nrow(df) + seq_along(new), , drop = FALSE]
      add$name <- new
      for (cl in grep("^label::", names(add), value = TRUE)) add[[cl]] <- new
      df <- rbind(df, add)
    }
    core_df$cluster <- phr_blank_rows(df, 10L)
    notify(paste0("Inserted ", length(new), " PSU(s) into the cluster list."))
  }
  shiny::observeEvent(input$core_cluster_full, insert_psus("drawn_sample_full"), ignoreInit = TRUE)
  shiny::observeEvent(input$core_cluster_sample, insert_psus("drawn_sample"), ignoreInit = TRUE)

  save_core <- function(all_tools) {
    r <- edit_role()
    tool <- if (is.null(r)) NULL else get_tool(r)
    if (is.null(tool)) return()
    phrutils::phr_try({
      problems <- character(0)
      saved <- character(0)
      questions <- character(0)
      selected <- unlist(lapply(names(core), function(g) input[[paste0("core_pick_", g)]]))
      roles <- if (all_tools) unique(c(r, get_all_roles())) else r
      tables <- list()
      for (l in intersect(unlist(core), selected)) {
        hot <- input[[paste0("core_", l)]]
        if (!is.null(hot)) tables[[l]] <- rhandsontable::hot_to_r(hot)
      }
      for (role in roles) {
        tl <- get_tool(role)
        if (is.null(tl)) next
        for (l in names(tables)) {
          msg <- phr_save_choice_list(tl, l, tables[[l]])
          if (is.null(msg)) {
            saved <- c(saved, l)
          } else if (identical(role, r) || !msg %in% problems) {
            problems <- c(problems, msg)
          }
        }
        if (!length(problems)) {
          prev <- NULL
          for (l in unlist(core)) {
            if (!l %in% names(tables) && l %in% selected) {
              if (length(phr_list_question_idx(phr_tool_field(tl, "revised_survey"), l))) prev <- l
              next
            }
            has_rows <- FALSE
            if (l %in% names(tables)) {
              kept <- phr_drop_empty_rows(tables[[l]])
              has_rows <- any(!is.na(kept$name))
            }
            ch <- phr_sync_core_question(tl, l, keep = has_rows, after = prev)
            if (!is.null(ch)) questions <- c(questions, ch)
            if (has_rows) prev <- l
          }
        }
      }
      saved <- unique(saved)

      touch()
      if (length(problems)) {
        notify(paste(unique(problems), collapse = " "), "warning")
      } else {
        shiny::removeModal()
        suffix <- if (all_tools) paste0(" in ", length(roles), " tool(s)") else ""
        notify(if (length(saved)) paste0("Updated: ", paste(saved, collapse = ", "), suffix, ".",
                                         if (length(questions)) paste0(" Questions: ", paste(unique(questions), collapse = ", "), ".") else "") else "Nothing to update.")
      }
    },
    on_error = "warn",
    origin = "Tools Master: Update Core Survey Questions",
    hint = "Check the edited choice lists.")
  }
  shiny::observeEvent(input$core_save, save_core(FALSE))
  shiny::observeEvent(input$core_save_all, save_core(TRUE))

  # ---- Contextualize sectoral questions -----------------------------------------
  shiny::observeEvent(input$ctx_update, {
    r <- active_role()
    if (is.null(r)) return()
    edit_role(r)
    reset_ctx_state()
    version(version() + 1L)
    roles <- unique(c(r, get_all_roles()))
    shiny::showModal(shiny::modalDialog(
      title = "Contextualize Tool",
      size = "l", easyClose = FALSE,
      shiny::selectInput(
        ns("ctx_tool"), "Tool",
        choices = stats::setNames(roles, vapply(roles, label_of, character(1))),
        selected = r, width = "100%"
      ),
      shiny::p(class = "text-muted", "Edit question text and choices directly; right-click a choices table or use Row No. with + / - to insert or remove rows. Unsaved edits are discarded when switching tool."),
      shiny::uiOutput(ns("ctx_tabs_ui")),
      footer = shiny::tagList(
        shiny::modalButton("Cancel"),
        shiny::actionButton(ns("ctx_save"), "Save", class = "btn-primary", icon = shiny::icon("save"))
      )
    ))
  })

  shiny::observeEvent(input$ctx_tool, {
    if (is.null(input$ctx_tool) || identical(input$ctx_tool, edit_role())) return()
    edit_role(input$ctx_tool)
    reset_ctx_state()
    version(version() + 1L)
  }, ignoreInit = TRUE)

  ctx_prefixes <- c("ctx_generic", "ctx_hhdef", "ctx_vacc")
  bar_specs <- config$barrier_specs
  vacc_specs <- config$vaccination_specs
  bar_rows <- shiny::reactiveValues()
  bar_domain <- "Barrier Domain"

  # Clears widget values left over from a previously selected tool so that
  # they are not saved into the new one.
  reset_ctx_state <- function() {
    for (k in names(bar_specs)) bar_rows[[k]] <- NULL
    for (k in names(shiny::reactiveValuesToList(ch_rows))) ch_rows[[k]] <- NULL
    ids <- c(
      unlist(lapply(ctx_prefixes, function(p) paste0(p, c("_question", "_q", "_c")))),
      unlist(lapply(names(specs), function(k) {
        c(paste0("ctx_", k, "_q"), paste0("ctx_", k, "_c_", specs[[k]]$lists))
      })),
      paste0("ctx_bar_", names(bar_specs))
    )
    js <- paste0("Shiny.setInputValue('", ns(ids), "', null);", collapse = "")
    shiny::insertUI("body", "beforeEnd", shiny::tags$script(shiny::HTML(js)), immediate = TRUE, session = session)
  }

  # Editable choice tables with +/- row controls. Edited rows are kept in
  # ch_rows together with a signature (tool + list) so stale rows are ignored.
  ch_rows <- shiny::reactiveValues()

  choice_controls <- function(oid) {
    shiny::div(
      style = "margin-bottom:8px; display:flex; align-items:center; gap:6px;",
      shiny::tags$span(style = "color:#999; font-size:12px;", "Row No."),
      shiny::div(
        style = "width:70px; margin-bottom:-15px;",
        shiny::numericInput(ns(paste0(oid, "_row")), NULL, value = NA, min = 1, step = 1)
      ),
      shiny::actionButton(ns(paste0(oid, "_add")), "+", class = "btn-xs btn-default"),
      shiny::actionButton(ns(paste0(oid, "_rm")), "-", class = "btn-xs btn-default")
    )
  }

  register_choice_table <- function(oid, list_fn) {
    base_df <- function() {
      tool <- tool_now()
      l <- list_fn()
      if (is.null(tool) || is.null(l) || is.na(l)) return(NULL)
      phr_choice_list_df(tool, l)
    }
    sig <- function() paste(edit_role(), list_fn())
    current <- function() {
      hot <- input[[oid]]
      if (!is.null(hot)) {
        df <- tryCatch(rhandsontable::hot_to_r(hot), error = function(e) NULL)
        if (is.data.frame(df)) {
          df[] <- lapply(df, as.character)
          return(df)
        }
      }
      st <- ch_rows[[oid]]
      if (!is.null(st) && identical(st$sig, sig())) st$df else base_df()
    }
    output[[oid]] <- rhandsontable::renderRHandsontable({
      tool <- tool_now()
      l <- list_fn()
      shiny::req(tool, !is.na(l))
      st <- ch_rows[[oid]]
      df <- if (!is.null(st) && identical(st$sig, sig())) st$df else base_df()
      shiny::req(df)
      phr_hot(df)
    })
    shiny::observeEvent(input[[paste0(oid, "_add")]], {
      df <- current()
      if (is.null(df)) return()
      n <- input[[paste0(oid, "_row")]]
      n <- if (is.null(n) || is.na(n)) nrow(df) else min(max(as.integer(n), 0L), nrow(df))
      blank <- phr_blank_rows(df, 1L)[nrow(df) + 1L, , drop = FALSE]
      after <- df[seq_len(nrow(df))[seq_len(nrow(df)) > n], , drop = FALSE]
      ch_rows[[oid]] <- list(sig = sig(), df = rbind(df[seq_len(n), , drop = FALSE], blank, after))
    }, ignoreInit = TRUE)
    shiny::observeEvent(input[[paste0(oid, "_rm")]], {
      df <- current()
      if (is.null(df) || !nrow(df)) return()
      n <- input[[paste0(oid, "_row")]]
      n <- if (is.null(n) || is.na(n)) nrow(df) else as.integer(n)
      if (n < 1L || n > nrow(df)) {
        notify(paste0("Row No. must be between 1 and ", nrow(df), "."), "warning")
        return()
      }
      ch_rows[[oid]] <- list(sig = sig(), df = df[-n, , drop = FALSE])
    }, ignoreInit = TRUE)
  }

  question_editor_ui <- function(prefix, qchoices, selected = NULL) {
    shiny::tagList(
      shiny::selectizeInput(ns(paste0(prefix, "_question")), "Question (survey name)",
                            choices = qchoices, selected = selected, width = "100%"),
      shiny::h5("Question text by language"),
      rhandsontable::rHandsontableOutput(ns(paste0(prefix, "_q"))),
      shiny::h5("Choices"),
      shiny::uiOutput(ns(paste0(prefix, "_list_ui"))),
      choice_controls(paste0(prefix, "_c")),
      rhandsontable::rHandsontableOutput(ns(paste0(prefix, "_c")))
    )
  }

  sector_tab <- function(key, note = NULL) {
    shiny::tabPanel(
      specs[[key]]$title, shiny::br(), note,
      shiny::h5("Questions"), rhandsontable::rHandsontableOutput(ns(paste0("ctx_", key, "_q"))),
      shiny::h5("Choices"),
      do.call(shiny::tabsetPanel, lapply(specs[[key]]$lists, function(l) {
        shiny::tabPanel(
          l, shiny::br(),
          choice_controls(paste0("ctx_", key, "_c_", l)),
          rhandsontable::rHandsontableOutput(ns(paste0("ctx_", key, "_c_", l)))
        )
      }))
    )
  }

  barrier_tab <- function(key) {
    sp <- bar_specs[[key]]
    shiny::tabPanel(
      sp$title, shiny::br(),
      shiny::div(
        class = "alert alert-info", style = "padding:8px;",
        "Try to select at least 2-3 choices per barrier domain."
      ),
      shiny::uiOutput(ns(paste0("ctx_bar_list_", key))),
      shiny::div(
        style = "margin-bottom:8px; display:flex; align-items:center; gap:6px;",
        shiny::tags$span(style = "color:#999; font-size:12px;", "Row No."),
        shiny::div(
          style = "width:70px; margin-bottom:-15px;",
          shiny::numericInput(ns(paste0("ctx_bar_row_", key)), NULL, value = NA, min = 1, step = 1)
        ),
        shiny::actionButton(ns(paste0("ctx_bar_add_", key)), "+", class = "btn-xs btn-default"),
        shiny::actionButton(ns(paste0("ctx_bar_rm_", key)), "-", class = "btn-xs btn-default")
      ),
      rhandsontable::rHandsontableOutput(ns(paste0("ctx_bar_", key)))
    )
  }

  vaccination_tab <- function(tool, codes, qnames) {
    meta <- phr_ctx_meta(tool)$vaccination_ages
    present <- Filter(function(sp) sp$code %in% codes, vacc_specs)
    ages <- lapply(names(present), function(k) {
      sp <- present[[k]]
      cur <- meta[[k]] %||% list(min = sp$min, max = sp$max, unit = sp$unit)
      shiny::fluidRow(
        shiny::column(3, shiny::strong(sp$title), shiny::tags$small(paste0(" (", sp$code, ")"))),
        shiny::column(3, shiny::numericInput(ns(paste0("ctx_vacc_", k, "_min")), "Minimum age", cur$min, min = 0)),
        shiny::column(3, shiny::numericInput(ns(paste0("ctx_vacc_", k, "_max")), "Maximum age", cur$max, min = 0)),
        shiny::column(3, shiny::selectInput(ns(paste0("ctx_vacc_", k, "_unit")), "Unit", c("months", "years"), cur$unit))
      )
    })
    shiny::tabPanel(
      "Vaccination", shiny::br(),
      shiny::h5("Target age range"),
      if (length(ages)) ages else shiny::p(class = "text-muted", "No vaccination indicator with an age range is selected."),
      shiny::hr(),
      if (length(qnames)) {
        question_editor_ui("ctx_vacc", qnames)
      } else {
        shiny::p(class = "text-muted", "No vaccination questions found.")
      }
    )
  }

  output$ctx_tabs_ui <- shiny::renderUI({
    tool <- tool_now()
    shiny::req(tool)
    sv <- phr_tool_field(tool, "revised_survey")
    qnames <- if (is.data.frame(sv) && "name" %in% names(sv)) {
      unique(sv$name[!is.na(sv$name) & !is.na(sv$type) & grepl("^(select_|text|integer|decimal|note)", sv$type)])
    } else character(0)
    codes <- phr_tool_codes(tool)
    is_hh <- isTRUE(config$is_household(tool))

    tabs <- list(shiny::tabPanel("Question", shiny::br(), question_editor_ui("ctx_generic", qnames)))
    if (is_hh) {
      tabs <- c(tabs, list(shiny::tabPanel(
        "Household Definition", shiny::br(),
        shiny::p(class = "text-muted", "Edit the household definition note shown to enumerators."),
        question_editor_ui("ctx_hhdef", config$household_note, config$household_note)
      )))
      for (k in names(specs)) {
        sp <- specs[[k]]
        if (is.null(sp$code) || sp$code %in% codes) tabs <- c(tabs, list(sector_tab(k, sp$note)))
      }
      for (k in names(bar_specs)) {
        if (bar_specs[[k]]$code %in% codes) tabs <- c(tabs, list(barrier_tab(k)))
      }
      vq <- phr_indicator_questions(tool, vapply(vacc_specs, function(s) s$code, character(1)))
      if (any(vapply(vacc_specs, function(s) s$code, character(1)) %in% codes)) {
        tabs <- c(tabs, list(vaccination_tab(tool, codes, vq)))
      }
    }
    do.call(shiny::tabsetPanel, c(list(id = ns("ctx_tabs")), tabs))
  })

  ctx_lists <- list()
  # Question editors: one question, rows = languages.
  for (p in ctx_prefixes) {
    local({
      prefix <- p
      qin <- function() input[[paste0(prefix, "_question")]]
      qdf <- shiny::reactive({
        tool <- tool_now()
        q <- qin()
        shiny::req(tool, q, nzchar(q))
        rows <- phr_survey_rows(tool, q)
        sv <- rows$survey
        langs <- phr_tool_languages(tool)
        i <- rows$idx[1]
        get <- function(col) if (col %in% names(sv) && !is.na(i)) as.character(sv[[col]][i]) else NA_character_
        data.frame(
          Language = langs,
          Label = vapply(langs, function(l) get(paste0("label::", l)), character(1)),
          Hint = vapply(langs, function(l) get(paste0("hint::", l)), character(1)),
          stringsAsFactors = FALSE, row.names = NULL
        )
      })
      qlist <- shiny::reactive({
        tool <- tool_now()
        q <- qin()
        shiny::req(tool, q, nzchar(q))
        rows <- phr_survey_rows(tool, q)
        ty <- if (length(rows$idx)) as.character(rows$survey$type[rows$idx[1]]) else NA_character_
        if (is.na(ty) || !grepl("^select_(one|multiple)\\s+", ty)) return(NA_character_)
        strsplit(trimws(sub("^select_(one|multiple)\\s+", "", ty)), "\\s+")[[1]][1]
      })
      ctx_lists[[prefix]] <<- qlist
      output[[paste0(prefix, "_q")]] <- rhandsontable::renderRHandsontable({
        phr_hot(qdf(), readonly = "Language", height = 150)
      })
      output[[paste0(prefix, "_list_ui")]] <- shiny::renderUI({
        l <- qlist()
        if (is.na(l)) shiny::p(class = "text-muted", "This question has no choice list.") else shiny::p(class = "text-muted", paste("Choice list:", l))
      })
      register_choice_table(paste0(prefix, "_c"), qlist)
    })
  }

  # Sector tabs: rows = questions, columns = label per language.
  sector_q_df <- function(tool, spec) {
    sv <- phr_tool_field(tool, "revised_survey")
    nm <- unique(sv$name[!is.na(sv$name)])
    keep <- if (!is.null(spec$pattern)) nm[grepl(spec$pattern, nm)] else intersect(spec$names, nm)
    cols <- paste0("label::", phr_tool_languages(tool))
    cols <- intersect(cols, names(sv))
    df <- sv[match(keep, sv$name), c("name", cols), drop = FALSE]
    df[] <- lapply(df, as.character)
    rownames(df) <- NULL
    df
  }

  for (k in names(specs)) {
    local({
      key <- k
      spec <- specs[[key]]
      output[[paste0("ctx_", key, "_q")]] <- rhandsontable::renderRHandsontable({
        tool <- tool_now()
        shiny::req(tool)
        phr_hot(sector_q_df(tool, spec), readonly = "name", height = 220,
                  renderer = spec$renderer)
      })
      for (l in spec$lists) {
        local({
          lname <- l
          register_choice_table(paste0("ctx_", key, "_c_", lname), function() lname)
        })
      }
    })
  }

  # Barrier tabs: choice list + a display-only index and a stored barrier domain.
  bar_base <- function(tool, key) {
    l <- phr_indicator_list(tool, bar_specs[[key]]$code)
    if (is.na(l)) return(NULL)
    df <- phr_choice_list_df(tool, l)
    dom <- phr_ctx_meta(tool)$barrier_domains[[key]]
    df[[bar_domain]] <- if (length(dom) && nrow(df)) unname(dom[df$name]) else rep(NA_character_, nrow(df))
    df
  }

  bar_with_index <- function(df) {
    df <- df[, setdiff(names(df), "Index"), drop = FALSE]
    df <- df[, c(bar_domain, setdiff(names(df), bar_domain)), drop = FALSE]
    cbind(Index = as.character(seq_len(nrow(df))), df, stringsAsFactors = FALSE)
  }

  bar_current <- function(key) {
    hot <- input[[paste0("ctx_bar_", key)]]
    if (!is.null(hot)) {
      df <- tryCatch(rhandsontable::hot_to_r(hot), error = function(e) NULL)
      if (is.data.frame(df)) {
        df[] <- lapply(df, as.character)
        return(df[, setdiff(names(df), "Index"), drop = FALSE])
      }
    }
    shiny::isolate(bar_rows[[key]])
  }

  for (k in names(bar_specs)) {
    local({
      key <- k
      sp <- bar_specs[[key]]
      output[[paste0("ctx_bar_list_", key)]] <- shiny::renderUI({
        tool <- tool_now()
        shiny::req(tool)
        l <- phr_indicator_list(tool, sp$code)
        if (is.na(l)) {
          shiny::p(class = "text-muted", paste0("No choice list found for indicator ", sp$code, "."))
        } else {
          shiny::p(class = "text-muted", paste0("Choice list: ", l, " (indicator ", sp$code, ")"))
        }
      })
      output[[paste0("ctx_bar_", key)]] <- rhandsontable::renderRHandsontable({
        tool <- tool_now()
        shiny::req(tool)
        df <- bar_rows[[key]] %||% bar_base(tool, key)
        shiny::req(df)
        phr_hot(
          bar_with_index(df), readonly = "Index",
          dropdowns = stats::setNames(list(sp$domains), bar_domain)
        )
      })
      shiny::observeEvent(input[[paste0("ctx_bar_add_", key)]], {
        tool <- tool_now()
        df <- bar_current(key) %||% (if (is.null(tool)) NULL else bar_base(tool, key))
        if (is.null(df)) return()
        n <- input[[paste0("ctx_bar_row_", key)]]
        # Insert a blank row after row n (at the end when no valid row is given)
        n <- if (is.null(n) || is.na(n)) nrow(df) else min(max(as.integer(n), 0L), nrow(df))
        blank <- phr_blank_rows(df, 1L)[nrow(df) + 1L, , drop = FALSE]
        bar_rows[[key]] <- rbind(df[seq_len(n), , drop = FALSE], blank, df[seq_len(nrow(df))[seq_len(nrow(df)) > n], , drop = FALSE])
      }, ignoreInit = TRUE)
      shiny::observeEvent(input[[paste0("ctx_bar_rm_", key)]], {
        tool <- tool_now()
        df <- bar_current(key) %||% (if (is.null(tool)) NULL else bar_base(tool, key))
        if (is.null(df) || !nrow(df)) return()
        n <- input[[paste0("ctx_bar_row_", key)]]
        n <- if (is.null(n) || is.na(n)) nrow(df) else as.integer(n)
        if (n < 1L || n > nrow(df)) {
          notify(paste0("Row No. must be between 1 and ", nrow(df), "."), "warning")
          return()
        }
        bar_rows[[key]] <- df[-n, , drop = FALSE]
      }, ignoreInit = TRUE)
    })
  }

  write_survey_text <- function(tool, qname, values) {
    rows <- phr_survey_rows(tool, qname)
    sv <- rows$survey
    if (!length(rows$idx)) return(invisible(NULL))
    for (col in intersect(names(values), names(sv))) {
      sv[[col]][rows$idx] <- values[[col]]
    }
    tool$set(field = "..revised_survey", value = sv)
  }

  shiny::observeEvent(input$ctx_save, {
    r <- edit_role()
    tool <- if (is.null(r)) NULL else get_tool(r)
    if (is.null(tool)) return()
    phrutils::phr_try({
      problems <- character(0)
      saved <- character(0)

      for (prefix in ctx_prefixes) {
        gq <- input[[paste0(prefix, "_q")]]
        q <- input[[paste0(prefix, "_question")]]
        if (!is.null(gq) && !is.null(q) && nzchar(q)) {
          df <- rhandsontable::hot_to_r(gq)
          vals <- list()
          for (i in seq_len(nrow(df))) {
            vals[[paste0("label::", df$Language[i])]] <- df$Label[i]
            vals[[paste0("hint::", df$Language[i])]] <- df$Hint[i]
          }
          write_survey_text(tool, q, vals)
          saved <- c(saved, q)
        }
        gc <- input[[paste0(prefix, "_c")]]
        gl <- tryCatch(ctx_lists[[prefix]](), error = function(e) NA_character_)
        if (!is.null(gc) && !is.na(gl)) {
          msg <- phr_save_choice_list(tool, gl, rhandsontable::hot_to_r(gc))
          if (is.null(msg)) saved <- c(saved, gl) else problems <- c(problems, msg)
        }
      }

      for (key in names(bar_specs)) {
        hot <- input[[paste0("ctx_bar_", key)]]
        l <- phr_indicator_list(tool, bar_specs[[key]]$code)
        if (is.null(hot) || is.na(l)) next
        df <- rhandsontable::hot_to_r(hot)
        df[] <- lapply(df, as.character)
        choices <- df[, setdiff(names(df), c("Index", bar_domain)), drop = FALSE]
        msg <- phr_save_choice_list(tool, l, choices)
        if (is.null(msg)) {
          dom <- stats::setNames(df[[bar_domain]], df$name)
          dom <- dom[!is.na(df$name) & nzchar(df$name)]
          phr_ctx_meta_set(tool, "barrier_domains", c(
            phr_ctx_meta(tool)$barrier_domains[setdiff(names(phr_ctx_meta(tool)$barrier_domains), key)],
            stats::setNames(list(dom), key)
          ))
          saved <- c(saved, bar_specs[[key]]$title)
        } else {
          problems <- c(problems, msg)
        }
      }

      ages <- list()
      for (key in names(vacc_specs)) {
        mn <- input[[paste0("ctx_vacc_", key, "_min")]]
        mx <- input[[paste0("ctx_vacc_", key, "_max")]]
        un <- input[[paste0("ctx_vacc_", key, "_unit")]]
        if (is.null(mn) || is.null(mx) || is.null(un)) next
        if (is.na(mn) || is.na(mx) || mn > mx) {
          problems <- c(problems, paste0(vacc_specs[[key]]$title, ": minimum age must be a number not above the maximum age."))
          next
        }
        ages[[key]] <- list(min = mn, max = mx, unit = un)
      }
      if (length(ages)) {
        phr_ctx_meta_set(tool, "vaccination_ages", utils::modifyList(phr_ctx_meta(tool)$vaccination_ages %||% list(), ages))
        saved <- c(saved, "Vaccination ages")
      }

      for (key in names(specs)) {
        sq <- input[[paste0("ctx_", key, "_q")]]
        if (!is.null(sq)) {
          df <- rhandsontable::hot_to_r(sq)
          for (i in seq_len(nrow(df))) {
            vals <- as.list(df[i, setdiff(names(df), "name"), drop = FALSE])
            write_survey_text(tool, df$name[i], lapply(vals, as.character))
          }
          saved <- c(saved, specs[[key]]$title)
        }
        for (l in specs[[key]]$lists) {
          sc <- input[[paste0("ctx_", key, "_c_", l)]]
          if (is.null(sc)) next
          msg <- phr_save_choice_list(tool, l, rhandsontable::hot_to_r(sc))
          if (is.null(msg)) saved <- c(saved, l) else problems <- c(problems, msg)
        }
      }

      touch()
      if (length(problems)) {
        notify(paste(problems, collapse = " "), "warning")
      } else {
        shiny::removeModal()
        notify(if (length(saved)) paste0("Updated: ", paste(unique(saved), collapse = ", "), ".") else "Nothing to update.")
      }
    },
    on_error = "warn",
    origin = "Tools Master: Contextualize Tool",
    hint = "Check the edited questions and choice lists.")
  })
}
