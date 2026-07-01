# Install phr — from bundled vendor copy if available, otherwise from GitHub.
# Also reinstall when the vendor version differs from what is currently installed,
# so that re-deployments with an updated phr always run the right version.
.vendor_phr_version <- tryCatch(
  read.dcf("vendor/phr/DESCRIPTION")[1L, "Version"],
  error = function(e) NA_character_
)
.installed_phr_version <- tryCatch(
  as.character(utils::packageVersion("phr")),
  error = function(e) NA_character_
)
.need_phr <- !requireNamespace("phr", quietly = TRUE) ||
             (!is.na(.vendor_phr_version) &&
              !identical(.installed_phr_version, .vendor_phr_version))

if (.need_phr) {
  if (file.exists("vendor/phr/DESCRIPTION")) {
    install.packages("vendor/phr", repos = NULL, type = "source")
  } else {
    if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
    remotes::install_github("martivit/public_health_resources")
  }
}

pkgload::load_all(export_all = FALSE, helpers = FALSE, attach_testthat = FALSE)
options(golem.app.prod = TRUE)
iphRa::run_app()
