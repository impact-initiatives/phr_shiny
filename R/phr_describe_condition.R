#' Describe a condition in full (never blank)
#'
#' Some phr/phrutils/rlang conditions have an empty `conditionMessage()`,
#' which is what produces the bare `Error: ` in the console.
#'
#' @param e A condition object.
#' @return A single character string.
#' @export
phr_describe_condition <- function(e) {
  msg <- tryCatch(conditionMessage(e), error = function(...) "")
  if (!nzchar(trimws(msg))) {
    msg <- tryCatch(rlang::cnd_message(e), error = function(...) "")
  }
  if (!nzchar(trimws(msg))) {
    msg <- if (inherits(e, "shiny.silent.error")) {
      paste0(
        "<empty> - silent shiny error (req()/validate()), typically raised by ",
        "phrutils::phr_error(); see the preceding '[phrutils notification' line"
      )
    } else {
      "<empty condition message>"
    }
  }
  call_txt <- tryCatch(
    paste(deparse(conditionCall(e), width.cutoff = 120L), collapse = " "),
    error = function(...) "<unknown>"
  )
  paste0(
    "class: ", paste(class(e), collapse = " / "), "\n",
    "message: ", msg, "\n",
    "call: ", call_txt
  )
}
