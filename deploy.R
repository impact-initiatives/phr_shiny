# ============================================================
# Deploy iphRa to shinyapps.io
# Run this script to push the app: source("deploy.R")
# ============================================================

# 1. Load credentials from .deploy_credentials (never commit that file)
creds_file <- ".deploy_credentials"
if (!file.exists(creds_file)) {
  stop(
    "Missing .deploy_credentials file. ",
    "Copy .deploy_credentials.example and fill in your token and secret."
  )
}
source(creds_file)

# 2. Bundle phr source into vendor/ so shinyapps.io doesn't need GitHub.
# Always fetched fresh from the fork's default branch on GitHub (not the
# local sibling checkout) so deploys can't accidentally ship a stale or
# uncommitted local copy.
phr_repo   <- "martivit/public_health_resources"
vendor_dst <- "vendor/phr"
if (dir.exists(vendor_dst)) unlink(vendor_dst, recursive = TRUE)
dir.create("vendor", showWarnings = FALSE)

message("Cloning latest ", phr_repo, " from GitHub into vendor/phr...")
clone_url <- if (nzchar(Sys.getenv("GITHUB_PAT", unset = ""))) {
  sprintf("https://%s@github.com/%s.git", Sys.getenv("GITHUB_PAT"), phr_repo)
} else if (exists("GITHUB_PAT")) {
  sprintf("https://%s@github.com/%s.git", GITHUB_PAT, phr_repo)
} else {
  sprintf("https://github.com/%s.git", phr_repo)
}
status <- system2("git", c("clone", "--depth", "1", shQuote(clone_url), shQuote(vendor_dst)))
if (status != 0 || !dir.exists(vendor_dst)) {
  stop("Failed to clone ", phr_repo, " from GitHub — check GITHUB_PAT / network access.")
}
unlink(file.path(vendor_dst, ".git"), recursive = TRUE)
message("Done.")

# 3. Register shinyapps.io account
rsconnect::setAccountInfo(
  name   = SHINYAPPS_NAME,
  token  = SHINYAPPS_TOKEN,
  secret = SHINYAPPS_SECRET
)

# 4. Deploy (vendor/ included so shinyapps.io installs phr from local source)
rsconnect::deployApp(
  appName     = "PH-R-tools",
  appTitle    = "Public Health tools",
  appFiles    = c("R/", "inst/", "resources/", "vendor/", "NAMESPACE", "DESCRIPTION", "app.R"),
  appId       = 17531125,
  lint        = FALSE,
  forceUpdate = TRUE
)

# 5. Clean up vendor/ after deploy (keep the repo tidy)
if (dir.exists("vendor")) {
  unlink("vendor", recursive = TRUE)
  message("vendor/ cleaned up.")
}
