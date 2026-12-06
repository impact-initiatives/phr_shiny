#' @title Normalize a Livelihoods Mapping
#' @description
#' Coerces a mapping to the standard shape: character columns `dataset`,
#' `variable`, `value` and `category`, in that order. Missing columns are
#' added (as `NA`), the legacy `strategy` column is renamed to `variable`, and
#' blank strings become `NA`. Extra columns are dropped.
#'
#' @param mapping A data frame, or `NULL`.
#' @return A data frame with columns `dataset`, `variable`, `value`, `category`.
#' @seealso [phr_get_livelihoods_mapping()]
#' @export
phr_livelihoods_normalize <- function(mapping) {
  cols <- c("dataset", "variable", "value", "category")
  if (is.null(mapping) || !is.data.frame(mapping)) {
    mapping <- data.frame()
  }
  if ("strategy" %in% names(mapping) && !"variable" %in% names(mapping)) {
    names(mapping)[names(mapping) == "strategy"] <- "variable"
  }
  n <- nrow(mapping)
  out <- lapply(cols, function(cl) {
    x <- if (cl %in% names(mapping)) as.character(mapping[[cl]]) else rep(NA_character_, n)
    x <- trimws(x)
    x[!is.na(x) & !nzchar(x)] <- NA_character_
    x
  })
  names(out) <- cols
  as.data.frame(out, stringsAsFactors = FALSE)
}
