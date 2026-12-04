#' Translation and language plumbing
#'
#' Helpers that wire an app into the `phrutils` translation system.
#'
#' * `phr_translations_register()` loads an app package's translation file;
#'   call it from the app's `.onLoad()`.
#' * `phr_language_selector()` is a navbar-style language dropdown.
#' * `phr_lang_server()` tracks the selected language: it returns a reactive
#'   with the active (validated) language code and, when the selection changes,
#'   updates the `phrutils` language, `session$userData$lang` and the project
#'   settings. Translated UI that depends on the returned reactive re-renders
#'   without reloading the page or touching session state.
#'
#' @name phr_translations
#' @param package Name of the app package containing the translation file.
#' @param file Translation file name inside `inst/resources/` of `package`.
#' @param app_label Label used in warning messages.
#' @param inputId Id of the language select input.
#' @param selected Initially selected language code.
#' @param choices Named character vector of language codes (names are the
#'   display labels).
#' @param width CSS width of the select input.
#' @param input,session Shiny `input` and `session` objects.
#' @param languages Allowed language codes.
#' @param default Fallback language code.
#' @return `phr_translations_register()` returns `TRUE`/`FALSE` invisibly;
#'   `phr_language_selector()` a [shiny::tag]; `phr_lang_server()` a reactive.
NULL

#' @rdname phr_translations
#' @export
phr_translations_register <- function(package, file = "translations.json",
                                      app_label = package) {
  # `system.file()` is called here so `devtools::load_all()` can map it to
  # `inst/resources/`.
  path <- system.file("resources", file, package = package)
  if (!nzchar(path)) return(invisible(FALSE))
  tryCatch(
    {
      phrutils::phr_load_translations(path = path)
      invisible(TRUE)
    },
    error = function(e) {
      warning(
        "[", app_label, "] Failed to load translations: ", conditionMessage(e),
        call. = FALSE
      )
      invisible(FALSE)
    }
  )
}

#' @rdname phr_translations
#' @export
phr_default_languages <- function() {
  c(
    "English" = "en",
    "Fran\u00e7ais" = "fr",
    "Espa\u00f1ol" = "es",
    "\u0627\u0644\u0639\u0631\u0628\u064a\u0629" = "ar"
  )
}

#' @rdname phr_translations
#' @export
phr_language_selector <- function(inputId = "global_language", selected = "en",
                                  choices = phr_default_languages(),
                                  width = "120px") {
  shiny::div(
    class = "phr-language-switcher",
    shiny::selectInput(
      inputId = inputId,
      label = NULL,
      choices = choices,
      selected = selected,
      selectize = FALSE,
      width = width
    )
  )
}

phr_set_current_lang <- function(lang) {
  phr_env <- get(".phr_env", envir = asNamespace("phrutils"))
  phr_env$current_lang <- lang
  invisible(lang)
}

#' @rdname phr_translations
#' @export
phr_lang_server <- function(input, session, inputId = "global_language",
                            languages = unname(phr_default_languages()),
                            default = "en") {
  if (is.null(session$userData$lang)) {
    session$userData$lang <- shiny::reactiveVal(default)
  }

  lang_r <- shiny::reactive({
    lang <- input[[inputId]]
    if (is.null(lang) || !lang %in% languages) lang <- default
    # Set here (not only in the observer) so any output that depends on the
    # reactive and calls `phr_txt()` without `lang` sees the new language.
    phr_set_current_lang(lang)
    lang
  })

  shiny::observeEvent(input[[inputId]], {
    lang <- lang_r()
    phrutils::set_phr_language(lang, session)
    session$userData$lang(lang)

    settings <- session$userData$settings
    if (!is.null(settings)) settings$language <- lang

    phr_set_current_lang(lang)
  }, ignoreInit = TRUE)

  lang_r
}
