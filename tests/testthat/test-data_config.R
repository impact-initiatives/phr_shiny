test_that("phr_data_config validates groups and merges labels", {
  expect_error(phr_data_config(list(list(id = "a", slots = list()))), "slot")
  cfg <- phr_data_config(
    list(list(id = "g", slots = list(list(key = "k", label = "K", class = "Data")))),
    labels = list(parent_data = "Parent")
  )
  expect_s3_class(cfg, "phr_data_config")
  expect_equal(cfg$labels$parent_data, "Parent")
  expect_false(is.null(cfg$labels$link_id))
  slots <- phr_data_slots(cfg)
  expect_equal(slots[[1]]$group, "g")
  expect_false(slots[[1]]$link)
})

test_that("phr_guess_column picks the first matching pattern", {
  expect_equal(phr_guess_column(c("a", "_uuid", "b"), c("uuid", "_uuid")), "_uuid")
  expect_null(phr_guess_column(c("a", "b"), "uuid"))
})

test_that("phr_is_container and phr_nested_nav walk plain lists only", {
  expect_true(phr_is_container(list(a = 1)))
  expect_false(phr_is_container(data.frame(a = 1)))
  nav <- phr_nested_nav(shiny::NS("x"), "p", list(a = list(b = 1)), list())
  expect_equal(nav$leaf, 1)
})
