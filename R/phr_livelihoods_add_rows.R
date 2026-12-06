# Append mapping rows for one variable: one row per value, or a single
# whole-variable row (`value` = NA) when no values are given. Rows already in
# the mapping are not duplicated. Used by the livelihoods editor.
#' @noRd
phr_livelihoods_add_rows <- function(mapping, dataset = NA_character_, variable,
                                     values = NULL, category) {
  mapping <- phr_livelihoods_normalize(mapping)
  values <- as.character(values)
  values <- values[!is.na(values) & nzchar(values)]
  if (!length(values)) values <- NA_character_
  new <- phr_livelihoods_normalize(data.frame(
    dataset = rep(dataset %||% NA_character_, length(values)),
    variable = variable,
    value = values,
    category = category,
    stringsAsFactors = FALSE
  ))
  phr_livelihoods_unique(rbind(mapping, new))
}

# Drop exact duplicate rows (NA-safe) and fully blank rows.
#' @noRd
phr_livelihoods_unique <- function(mapping) {
  mapping <- phr_livelihoods_normalize(mapping)
  blank <- is.na(mapping$variable) & is.na(mapping$category) & is.na(mapping$value)
  mapping <- mapping[!blank, , drop = FALSE]
  key <- do.call(paste, c(lapply(mapping, function(x) ifelse(is.na(x), "\r", x)), sep = "\001"))
  mapping <- mapping[!duplicated(key), , drop = FALSE]
  rownames(mapping) <- NULL
  mapping
}
