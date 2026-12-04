test_that("phr_workflow links steps in order and defaults the sidebar", {
  wf <- phr_workflow(list(
    phr_workflow_step("a", "A"), phr_workflow_step("b", "B"), phr_workflow_step("c", "C")
  ))
  expect_equal(names(wf$steps), c("a", "b", "c"))
  expect_equal(wf$steps$a$nxt, "b")
  expect_null(wf$steps$c$nxt)
  expect_length(wf$sidebar, 3)
})

test_that("sidebar renders links and groups", {
  wf <- phr_workflow(
    list(phr_workflow_step("a", "A"), phr_workflow_step("b", "B")),
    sidebar = list(list(value = "grp", icon = "glyphicon-signal", children = c("a", "b")))
  )
  html <- as.character(phr_workflow_sidebar_ui(wf))
  expect_match(html, 'data-phr-tab="a"', fixed = TRUE)
  expect_match(html, "tab_title_grp", fixed = TRUE)
})

test_that("phr_status_table builds header and dots", {
  html <- as.character(phr_status_table(
    c("x", "y"),
    list(list(label = "L", cells = list(phr_status_dot("green"), phr_status_dot("red"))))
  ))
  expect_match(html, "<th", fixed = TRUE)
  expect_match(html, "#2e7d32", fixed = TRUE)
})
