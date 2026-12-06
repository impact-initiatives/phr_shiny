#' @title Save the Current Project to a Project File
#' @description
#' Serializes the current session's project state (see
#' [phr_build_project_snapshot()]) and writes it to disk as an RDS payload
#' with the configured extension.
#'
#' @param path Character. Destination file path. If it does not end in
#'   `file_ext`, that extension is appended.
#' @param session Shiny session object.
#' @param file_ext File extension (without dot), appended when missing.
#' @param file_version Version tag written to the snapshot.
#' @return Invisibly returns the (possibly extension-adjusted) file path.
#' @export
phr_save_project_file <- function(path,
                                  session = shiny::getDefaultReactiveDomain(),
                                  file_ext = "phr",
                                  file_version = "2.0.0") {
  if (!is.character(path) || length(path) != 1 || !nzchar(path)) {
    stop("[PHR::Error] path must be a single non-empty character string.")
  }

  # Ensure canonical extension.
  if (!grepl(paste0("\\.", file_ext, "$"), tolower(path))) {
    path <- paste0(path, ".", file_ext)
  }

  snapshot <- phr_build_project_snapshot(session, file_version)
  saveRDS(snapshot, file = path)

  # Update last_saved marker so the UI can react to persistence events.
  if (!is.null(session) && !is.null(session$userData$project)) {
    session$userData$project$last_saved <- Sys.time()
    session$userData$project$path <- path
  }
  phr_set_unsaved_changes(FALSE, session)

  invisible(path)
}
