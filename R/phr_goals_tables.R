phr_goals_tables <- function(config) {
  Filter(function(p) identical(p$kind, "table"), config$info_panels)
}
