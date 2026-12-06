phr_goals_items <- function(config) {
  out <- list()
  for (p in config$info_panels) {
    if (!identical(p$kind, "form")) next
    for (s in p$sections) for (g in s$goals) for (it in g$items) out[[length(out) + 1L]] <- it
  }
  out
}
