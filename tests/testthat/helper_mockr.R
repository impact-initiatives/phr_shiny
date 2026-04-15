with_shiny_mock_env <- function(code, note_env) {
  fake_notify <- .fake_showNotification_factory(note_env)
  mockr::with_mock(
    `shiny::isRunning` = function() TRUE,
    `shiny::showNotification` = fake_notify,
    `shiny::req` = function(x) stop("req(FALSE) triggered"),
    code
  )
}
