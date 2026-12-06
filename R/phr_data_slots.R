# All slots of a config as a flat list, each tagged with its group id.
phr_data_slots <- function(config) {
  out <- list()
  for (g in config$groups) {
    for (s in g$slots) {
      s$group <- g$id
      s$link <- isTRUE(s$link)
      s$pattern <- s$pattern %||% ""
      out[[length(out) + 1L]] <- s
    }
  }
  out
}
