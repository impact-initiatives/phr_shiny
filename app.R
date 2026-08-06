# Install phr — from bundled vendor copy if available (shinyapps.io deploy,
# always fresh off GitHub per deploy.R), otherwise compare the installed
# commit SHA against the fork's latest commit on GitHub and reinstall if
# it's out of date. SHA (not Version:) is the source of truth here, since
# commits can land on the fork without a version bump. This keeps local
# test runs (`Rscript app.R`) on the latest fork too, not whatever was
# installed the first time.
.phr_repo   <- "martivit/public_health_resources"
.phr_branch <- "develop-quant_data_pipeline"

.has_vendor <- file.exists("vendor/phr/DESCRIPTION")

if (.has_vendor) {
  .need_phr <- !requireNamespace("phr", quietly = TRUE) ||
    !identical(
      as.character(utils::packageVersion("phr")),
      read.dcf("vendor/phr/DESCRIPTION")[1L, "Version"]
    )
} else {
  .latest_phr_sha <- tryCatch({
    out <- system2("git", c("ls-remote", shQuote(sprintf("https://github.com/%s.git", .phr_repo)), .phr_branch),
                    stdout = TRUE, stderr = FALSE)
    sub("\\s.*$", "", out[1])
  }, error = function(e) NA_character_)
  .installed_phr_sha <- tryCatch(
    utils::packageDescription("phr")$RemoteSha,
    error = function(e) NULL
  )
  .installed_phr_sha <- if (is.null(.installed_phr_sha)) NA_character_ else .installed_phr_sha

  .need_phr <- !requireNamespace("phr", quietly = TRUE) ||
    (!is.na(.latest_phr_sha) && !identical(.installed_phr_sha, .latest_phr_sha))
}

if (.need_phr) {
  if (.has_vendor) {
    install.packages("vendor/phr", repos = NULL, type = "source")
  } else {
    if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
    remotes::install_github(paste0(.phr_repo, "@", .phr_branch))
  }
}

pkgload::load_all(export_all = FALSE, helpers = FALSE, attach_testthat = FALSE)
options(golem.app.prod = TRUE)
phrshiny::run_app()
