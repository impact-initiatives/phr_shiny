local_shiny_mocks <- function(note_env) {
  testthat::local_mocked_bindings(
    isRunning = function() TRUE,
    showNotification = note_env$fake_notify,
    req = function(x) stop("req(FALSE) triggered"),
    .env = asNamespace("shiny")
  )
}
