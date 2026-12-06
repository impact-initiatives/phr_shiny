#' Check that installed dependency packages expose what the app uses
#'
#' Reports every mismatch at once, so an incompatible package version is
#' explained clearly instead of crashing mid-start-up. Apps declare what they
#' need in `app_context()$api_requirements` and call this once in the server.
#'
#' @param requirements Named list `package -> character vector` of functions or
#'   objects the package must export.
#' @param init_checks Optional list of checks on R6 constructors. Each item is
#'   `list(package, class, args)`: `class` must be exported by `package` and its
#'   `initialize()` must accept every name in `args` (or have `...`).
#' @param app_label Label used in the message.
#' @return Invisibly, a character vector of problems (empty if none).
#' @export
phr_check_api <- function(requirements, init_checks = list(), app_label = "app") {
  problems <- character()

  for (pkg in names(requirements)) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      problems <- c(problems, paste0("Package '", pkg, "' is not installed."))
      next
    }
    missing <- setdiff(requirements[[pkg]], getNamespaceExports(pkg))
    if (length(missing)) {
      problems <- c(problems, paste0(
        pkg, " (", as.character(utils::packageVersion(pkg)),
        ") no longer exports: ", paste(missing, collapse = ", ")
      ))
    }
  }

  for (chk in init_checks) {
    if (!requireNamespace(chk$package, quietly = TRUE) ||
        !chk$class %in% getNamespaceExports(chk$package)) next
    gen <- tryCatch(getExportedValue(chk$package, chk$class), error = function(e) NULL)
    init <- tryCatch(gen$public_methods$initialize, error = function(e) NULL)
    if (!is.function(init)) next
    fmls <- names(formals(init))
    if ("..." %in% fmls) next
    bad <- setdiff(chk$args, fmls)
    if (length(bad)) {
      problems <- c(problems, paste0(
        chk$package, "::", chk$class, "$initialize() has no argument(s): ",
        paste(bad, collapse = ", "), " (formals: ", paste(fmls, collapse = ", "), ")"
      ))
    }
  }

  if (length(problems)) {
    message("[", app_label, "] dependency compatibility problems detected:\n  - ",
            paste(problems, collapse = "\n  - "))
  }
  invisible(problems)
}
