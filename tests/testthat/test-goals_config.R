test_that("goals config flattens fields, items and tables", {
  cfg <- phr_goals_config(info_panels = list(
    phr_goals_form_panel("A", list(phr_goals_section("h", list(phr_goals_field("a"), phr_goals_field("b", type = "date")),
      goals = list(list(title = "g", items = list(list(id = "g1", member = "m"))))))),
    phr_goals_timeline_panel("T", list(list(phase = "p", milestones = list(list(id = "d1", label = "D"))))),
    phr_goals_table_panel("Tbl", "tbl", list(list(name = "x", type = "text"), list(name = "n", type = "numeric")))
  ))
  expect_equal(vapply(phr_goals_fields(cfg), function(f) f$id, ""), c("a", "b", "d1"))
  expect_equal(phr_goals_items(cfg)[[1]]$member, "m")
  expect_equal(length(phr_goals_tables(cfg)), 1L)
  expect_equal(names(phr_goals_blank_row(cfg$info_panels[[3]]$columns)), c("x", "n"))
})

test_that("goals UI builds from a config", {
  skip_if_not("phr_txt" %in% getNamespaceExports("phrutils"))
  cfg <- phr_goals_config(
    info_panels = list(phr_goals_form_panel("A", list(phr_goals_section(NULL, list(phr_goals_field("a", "A")))))),
    objective_presets = list(Core = c("1", "2")))
  html <- as.character(mod_phr_goals_ui("g", cfg))
  expect_match(html, "g-preset_1")
  expect_match(html, "g-a")
})
