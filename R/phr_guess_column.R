# First column matching one of `patterns` (case-insensitive, in priority order).
#' @noRd
#' @export
phr_guess_column <- function(cols, patterns) {
  hit <- match(tolower(patterns), tolower(cols))
  hit <- hit[!is.na(hit)]
  if (length(hit)) cols[hit[1]] else NULL
}
