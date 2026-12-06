# ---- flatteners used by the module ------------------------------------------

phr_goals_fields <- function(config) {
  out <- list()
  for (p in config$info_panels) {
    if (identical(p$kind, "form")) {
      for (s in p$sections) for (f in s$fields) out[[length(out) + 1L]] <- f
    } else if (identical(p$kind, "timeline")) {
      for (ph in p$phases) for (m in ph$milestones) {
        out[[length(out) + 1L]] <- phr_goals_field(m$id, m$label, type = "date")
      }
    }
  }
  out
}
