#' Tool indicator presets
#'
#' Helpers behind the "Presets" box of [mod_phr_tool_picker_server()].
#'
#' `phr_tool_presets()` reads the named list of indicator-code vectors stored in
#' a tool's `..presets` field. `phr_match_objective_codes()` returns the
#' indicator codes that the protocol's framework derived from the selected
#' objectives; it works with any protocol whose `framework` exposes
#' `modified_primary_indicator_codes` / `modified_secondary_indicator_codes`
#' (data frames with an `indicator_code` column).
#'
#' @name phr_tool_presets
#' @param tool A tool object exposing `get()`.
#' @param protocol A protocol object with a `framework` member.
#' @param fields Names of the framework members holding indicator-code data
#'   frames.
#' @param available Optional character vector; results are restricted to (and
#'   ordered by) these codes when supplied.
#' @return `phr_tool_presets()` a named list of character vectors (possibly
#'   empty); `phr_match_objective_codes()` a character vector.
NULL

#' @rdname phr_tool_presets
#' @export
phr_tool_presets <- function(tool) {
  p <- phr_tool_field(tool, "presets")
  if (!is.list(p) || !length(p) || is.null(names(p))) return(list())
  p <- p[!is.na(names(p)) & nzchar(names(p))]
  lapply(p, function(x) unique(as.character(unlist(x))))
}

#' @rdname phr_tool_presets
#' @export
phr_match_objective_codes <- function(protocol,
                                      fields = c("modified_primary_indicator_codes",
                                                 "modified_secondary_indicator_codes"),
                                      available = NULL) {
  fw <- tryCatch(protocol$framework, error = function(e) NULL)
  codes <- unlist(lapply(fields, function(f) {
    df <- tryCatch(fw[[f]], error = function(e) NULL)
    if (is.data.frame(df) && "indicator_code" %in% names(df)) as.character(df$indicator_code)
  }))
  codes <- unique(as.character(codes[!is.na(codes)]))
  if (!is.null(available)) codes <- available[available %in% codes]
  codes
}
