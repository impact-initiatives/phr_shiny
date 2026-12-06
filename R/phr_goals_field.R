#' Input field of a goals panel
#'
#' @param id Input id, also the metadata role the value is stored under.
#' @param label Label shown for the field (translated with `phr_txt()`).
#' @param type One of "text", "textarea", "numeric", "date", "select".
#' @param choices,multiple For "select".
#' @param value Initial value.
#' @param rows,maxlength For "textarea".
#' @return A field specification.
#' @export
phr_goals_field <- function(id, label = NULL, type = c("text", "textarea", "numeric", "date", "select"),
                            choices = NULL, multiple = FALSE, value = NULL,
                            rows = 3, maxlength = NULL) {
  list(id = id, label = label, type = match.arg(type), choices = choices,
       multiple = multiple, value = value, rows = rows, maxlength = maxlength)
}
