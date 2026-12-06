#' Workflow engine
#'
#' A spec-driven "assessment workflow": an ordered list of steps shown in a
#' sidebar, a guidance banner (title, hint, progress, "Next" button, per-step
#' status details), a header save indicator and a recent-activity log.
#'
#' The engine is app-agnostic. An app describes its steps with
#' [phr_workflow_step()] and [phr_workflow()], then
#'
#' * puts [phr_workflow_sidebar_ui()] and `uiOutput("phr_guidance")` in its UI
#'   (plus one [phr_workflow_placeholder_tab()] per placeholder step), and
#' * calls [phr_workflow_server()] from its server.
#'
#' Each step may provide two callbacks that receive a context list `ctx`
#' (see [phr_workflow_server()]):
#'
#' * `status(ctx)` returns `"red"`, `"yellow"`, `"green"` or `"grey"`; it is
#'   evaluated reactively and pushed to the sidebar dots.
#' * `detail(ctx)` returns UI shown in the guidance banner while the step is
#'   active (typically built with [phr_status_table()]).
#'
#' @name phr_workflow
#' @param id Step id; must equal the value of the matching tab.
#' @param title,hint Translatable step title and guidance sentence.
#' @param icon Glyphicon class for the sidebar link.
#' @param placeholder `TRUE` if the step's module is not built yet.
#' @param status,detail Optional callbacks, see Details.
#' @param steps A list of [phr_workflow_step()] objects (ordered).
#' @param sidebar Optional list describing the sidebar. Each item is
#'   `list(value = id)` or a group `list(value, title, icon, children)` whose
#'   `children` are step ids. Defaults to one top-level item per step.
#' @return `phr_workflow_step()` a step list; `phr_workflow()` a `phr_workflow`
#'   object.
NULL

#' @rdname phr_workflow
#' @export
phr_workflow_step <- function(id, title, hint = "", icon = "glyphicon-chevron-right",
                              placeholder = FALSE, status = NULL, detail = NULL) {
  list(id = id, title = title, hint = hint, icon = icon,
       placeholder = isTRUE(placeholder), status = status, detail = detail,
       nxt = NULL)
}

#' @rdname phr_workflow
#' @export
phr_workflow <- function(steps, sidebar = NULL) {
  ids <- vapply(steps, function(s) s$id, character(1))
  steps <- stats::setNames(steps, ids)
  for (i in seq_len(length(ids) - 1L)) steps[[i]]$nxt <- ids[i + 1L]
  if (is.null(sidebar)) sidebar <- lapply(ids, function(v) list(value = v))
  structure(list(steps = steps, sidebar = sidebar), class = "phr_workflow")
}

#' Sidebar navigation for a workflow
#'
#' Renders the step sidebar. Its links drive the (visually hidden) navbar
#' tabset identified by the tab `value`s, so tab ids must equal step ids.
#' @param workflow A [phr_workflow()].
#' @param label Accessible label of the navigation landmark.
#' @return A [shiny::tag].
#' @export
phr_workflow_sidebar_ui <- function(workflow, label = "Workflow steps") {
  steps <- workflow$steps
  link <- function(v, icon = steps[[v]]$icon) {
    htmltools::tags$a(
      href = "#", class = "phr-sidebar__link",
      `data-phr-tab` = v, `data-phr-label-from` = paste0("tab_title_", v),
      htmltools::tags$span(class = paste("glyphicon", icon), `aria-hidden` = "true"),
      htmltools::tags$span(class = "phr-sidebar__label")
    )
  }
  items <- lapply(workflow$sidebar, function(item) {
    if (is.null(item$children)) return(htmltools::tags$li(link(item$value)))
    htmltools::tags$li(
      class = "phr-sidebar__group open",
      htmltools::tags$button(
        type = "button", class = "phr-sidebar__link phr-sidebar__group-toggle",
        `data-phr-label-from` = paste0("tab_title_", item$value),
        `aria-expanded` = "true",
        htmltools::tags$span(class = paste("glyphicon", item$icon), `aria-hidden` = "true"),
        htmltools::tags$span(class = "phr-sidebar__label"),
        htmltools::tags$span(class = "glyphicon glyphicon-chevron-down phr-sidebar__chevron",
                             `aria-hidden` = "true")
      ),
      htmltools::tags$span(class = "sr-only",
                           shiny::textOutput(paste0("tab_title_", item$value), inline = TRUE)),
      htmltools::tags$ul(class = "phr-sidebar__sub",
                         lapply(item$children, function(v) htmltools::tags$li(link(v))))
    )
  })
  htmltools::tags$nav(
    id = "phr_sidebar", class = "phr-sidebar", `aria-label` = label,
    htmltools::tags$button(
      type = "button", id = "phr_sidebar_toggle", class = "phr-sidebar__toggle",
      `aria-label` = "Collapse or expand sidebar", `aria-expanded` = "true",
      htmltools::tags$span(class = "glyphicon glyphicon-menu-hamburger", `aria-hidden` = "true")
    ),
    htmltools::tags$ul(class = "phr-sidebar__list", items)
  )
}

#' @rdname phr_workflow
#' @export
phr_workflow_placeholder_tab <- function(id) {
  shiny::tabPanel(
    shiny::textOutput(paste0("tab_title_", id), inline = TRUE), value = id,
    shiny::uiOutput(paste0("phr_ph_", id))
  )
}

#' Status dots and tables
#'
#' @param status One of `"red"`, `"yellow"`, `"green"`, `"grey"`.
#' @param title Tooltip text.
#' @param columns Optional character vector of column headers.
#' @param rows List of rows, each `list(label = <string or NULL>, cells = list(...))`
#'   where `cells` are [phr_status_dot()]s (or any tag).
#' @param vertical Rotate the column headers (for long names).
#' @return A [shiny::tag].
#' @name phr_status
#' @export
phr_status_dot <- function(status, title = NULL) {
  col <- c(grey = "#9e9e9e", red = "#c62828", yellow = "#f9a825", green = "#2e7d32")
  shiny::span(
    title = title,
    style = paste0("display:inline-block; width:8px; height:8px; border-radius:50%; background:",
                   col[[status]], ";")
  )
}

#' @rdname phr_status
#' @export
phr_status_table <- function(columns = NULL, rows, vertical = FALSE) {
  cell <- "text-align:center; padding:1px 5px; vertical-align:middle;"
  has_label <- any(vapply(rows, function(r) !is.null(r$label), logical(1)))
  th_style <- paste0(cell, "font-weight:600; white-space:nowrap;",
                     if (vertical) paste0(
                       " vertical-align:bottom; writing-mode:vertical-rl; transform:rotate(180deg);",
                       " max-height:140px; overflow:hidden; text-overflow:ellipsis;"))
  htmltools::tags$table(
    style = "margin-top:4px; font-size:8.5px; border-collapse:collapse;",
    if (length(columns)) htmltools::tags$thead(htmltools::tags$tr(
      if (has_label) htmltools::tags$th(style = cell),
      lapply(columns, function(k) htmltools::tags$th(style = th_style, title = k, k))
    )),
    htmltools::tags$tbody(lapply(rows, function(r) {
      htmltools::tags$tr(
        if (has_label) htmltools::tags$td(style = paste0(cell, "text-align:right;"), r$label),
        lapply(r$cells, function(x) htmltools::tags$td(style = cell, x))
      )
    }))
  )
}

#' Create / fetch a session-wide reactiveVal
#'
#' Returns `session$userData[[name]]`, creating it with `init` on first use so
#' that a module and the workflow status share one value.
#' @param session Shiny session.
#' @param name Name under `session$userData`.
#' @param init Initial value.
#' @return A [shiny::reactiveVal].
#' @export
phr_session_rv <- function(session, name, init = NULL) {
  ud <- session$userData
  if (!is.function(ud[[name]])) ud[[name]] <- shiny::reactiveVal(init)
  ud[[name]]
}

#' Names of datasets marked as standardization-complete
#'
#' Session-shared reactive value used by the standardization module and the
#' workflow status.
#' @param session Shiny session.
#' @return A [shiny::reactiveVal] holding a character vector.
#' @export
phr_std_complete_rv <- function(session) {
  phr_session_rv(session, "std_complete", character(0))
}

#' Names of datasets marked as quality-checks-complete
#'
#' Session-shared reactive value used by the quality module and the workflow
#' status.
#' @param session Shiny session.
#' @return A [shiny::reactiveVal] holding a character vector.
#' @export
phr_quality_complete_rv <- function(session) {
  phr_session_rv(session, "quality_complete", character(0))
}

#' Planning completion flag
#'
#' Session-shared reactive value used by the planning sample size module (its
#' "Mark Complete" buttons) and the workflow status.
#' @param session Shiny session.
#' @param which Which planning tab: `"size"` or `"sampling"`.
#' @return A [shiny::reactiveVal] holding a logical.
#' @export
phr_planning_complete_rv <- function(session, which = c("size", "sampling")) {
  which <- match.arg(which)
  phr_session_rv(session, paste0("planning_", which, "_complete"), FALSE)
}

#' Run the workflow engine\n#'\n#' Registers the
#'   tab titles, placeholder panels, sidebar status message
#'   (`phr_step_status`), `phr_guidance` banner, `phr_project_status` header
#'   badge and the activity log (`input$phr_activity_btn`).
#'
#'   The context `ctx` passed to callbacks is a list with `input`, `session`,
#'   `tx` (translator), `lang_r`, `phr_session` and `module(name)`, which
#'   returns the current value of a registered module reactive (or `NULL`).
#' @param input,output,session Shiny objects.
#' @param phr_session A [PHRSession].
#' @param lang_r Reactive language code.
#' @param nav_id Id of the navbar tabset driven by the sidebar.
#' @param group_titles Named character vector of sidebar group titles
#'   (names are group values).
#' @export
phr_workflow_server <- function(input, output, session, workflow, phr_session, lang_r,
                                nav_id = "workflow_nav", group_titles = character(0)) {
  steps <- workflow$steps
  tx <- function(x) phrutils::phr_txt(x, lang = lang_r(), default = gsub("\\{", "{{", x))
  project <- session$userData$project
  nav <- function() input[[nav_id]] %||% names(steps)[1]

  ctx <- list(
    input = input, session = session, tx = tx, lang_r = lang_r, phr_session = phr_session,
    module = function(name) {
      r <- tryCatch(phr_session$get_module_reactive(name), error = function(e) NULL)
      if (is.function(r)) r() else NULL
    }
  )

  for (k in names(steps)) local({
    s <- steps[[k]]
    output[[paste0("tab_title_", s$id)]] <- shiny::renderText(tx(s$title))
    if (s$placeholder) {
      output[[paste0("phr_ph_", s$id)]] <- shiny::renderUI(
        phr_info_panel(tx("This step is not available yet."), title = tx(s$title))
      )
    }
  })
  for (g in names(group_titles)) local({
    gt <- group_titles[[g]]
    output[[paste0("tab_title_", g)]] <- shiny::renderText(tx(gt))
  })

  shiny::observe({
    st <- vapply(steps, function(s) {
      v <- if (is.function(s$status)) tryCatch(s$status(ctx), error = function(e) "grey") else "grey"
      if (is.character(v) && length(v) == 1L && v %in% c("red", "yellow", "green", "grey")) v else "grey"
    }, character(1))
    session$sendCustomMessage("phr_step_status", as.list(st))
  })

  output$phr_step_detail <- shiny::renderUI({
    s <- steps[[nav()]]
    if (is.null(s) || !is.function(s$detail)) return(NULL)
    s$detail(ctx)
  })

  dirty <- shiny::reactiveVal(FALSE)
  activity <- shiny::reactiveVal(
    data.frame(time = format(Sys.time(), "%H:%M:%S"), event = "Session started",
               arg = "", stringsAsFactors = FALSE)
  )
  log_event <- function(event, arg = "") {
    cur <- shiny::isolate(activity())
    activity(utils::head(rbind(
      data.frame(time = format(Sys.time(), "%H:%M:%S"), event = event, arg = arg,
                 stringsAsFactors = FALSE),
      cur
    ), 50L))
  }

  shiny::observeEvent(phr_session$version_signal()(), dirty(TRUE), ignoreInit = TRUE)
  shiny::observeEvent(project$last_saved, {
    dirty(FALSE)
    log_event("Project saved")
  }, ignoreInit = TRUE)
  shiny::observeEvent(project$path, {
    dirty(FALSE)
    log_event("Project saved or loaded")
  }, ignoreInit = TRUE)
  shiny::observeEvent(input[[nav_id]], {
    s <- steps[[input[[nav_id]]]]
    if (!is.null(s)) log_event("Opened:", s$title)
  }, ignoreInit = TRUE)

  output$phr_project_status <- shiny::renderUI({
    nm <- tryCatch(phr_session$get_project_name(), error = function(e) "")
    path <- project$path
    never_saved <- is.null(project$last_saved) && is.null(path)
    shiny::div(
      class = "phr-header__status",
      shiny::span(class = "phr-header__project", title = if (!is.null(path)) path,
                  tx("Project:"), " ", shiny::strong(nm)),
      if (never_saved) phr_badge(tx("Not saved yet"), "neutral")
      else if (isTRUE(dirty())) phr_badge(tx("Unsaved changes"), "warning")
      else phr_badge(tx("Saved"), "success")
    )
  })

  output$phr_guidance <- shiny::renderUI({
    key <- nav()
    s <- steps[[key]]
    if (is.null(s)) return(NULL)
    idx <- match(key, names(steps))
    shiny::div(
      class = "phr-guidance",
      shiny::tags$style(shiny::HTML(
        "body.phr-guidance-collapsed .phr-guidance__extra{display:none;}
         .phr-guidance__toggle{cursor:pointer; margin-right:6px; color:#555; background:none; border:0; padding:0 4px;}
         body.phr-guidance-collapsed .phr-guidance__toggle .glyphicon{transform:rotate(-90deg);}"
      )),
      shiny::tags$button(
        type = "button", class = "phr-guidance__toggle", title = tx("Collapse / expand"),
        onclick = "document.body.classList.toggle('phr-guidance-collapsed');",
        shiny::span(class = "glyphicon glyphicon-chevron-down")
      ),
      shiny::div(
        class = "phr-guidance__text",
        shiny::div(class = "phr-guidance__title",
                   sprintf("%s %d/%d: %s", tx("Step"), idx, length(steps), tx(s$title))),
        shiny::div(
          class = "phr-guidance__extra",
          shiny::div(class = "phr-guidance__hint", tx(s$hint)),
          if (is.function(s$detail)) shiny::uiOutput("phr_step_detail")
        )
      ),
      phr_progress(round(100 * idx / length(steps)), class = "phr-guidance__progress"),
      if (!is.null(s$nxt)) {
        shiny::actionButton(
          "phr_next_step",
          paste(tx("Next:"), tx(steps[[s$nxt]]$title)),
          class = "btn-primary btn-sm"
        )
      }
    )
  })

  shiny::observeEvent(input$phr_next_step, {
    nxt <- steps[[nav()]]$nxt
    if (!is.null(nxt)) shiny::updateNavbarPage(session, nav_id, selected = nxt)
  })

  shiny::observeEvent(input$phr_activity_btn, {
    a <- activity()
    shiny::showModal(shiny::modalDialog(
      title = tx("Recent activity"), easyClose = TRUE, footer = shiny::modalButton(tx("Close")),
      shiny::tags$ul(
        class = "phr-activity",
        lapply(seq_len(nrow(a)), function(i) {
          shiny::tags$li(shiny::span(class = "phr-activity__time", a$time[i]), " ", tx(a$event[i]),
                         if (nzchar(a$arg[i])) paste0(" ", tx(a$arg[i])))
        })
      )
    ))
  })

  invisible(NULL)
}
