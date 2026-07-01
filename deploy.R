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

# 2. Bundle local phr source into vendor/ so shinyapps.io doesn't need GitHub
phr_src <- "../public_health_resources"
vendor_dst <- "vendor/phr"
if (dir.exists(phr_src)) {
  message("Copying local phr source to vendor/phr...")
  if (dir.exists(vendor_dst)) unlink(vendor_dst, recursive = TRUE)
  dir.create(vendor_dst, recursive = TRUE, showWarnings = FALSE)
  files_to_copy <- list.files(phr_src, full.names = TRUE)
  file.copy(from = files_to_copy, to = vendor_dst, recursive = TRUE)
  message("Done.")
} else {
  warning("../public_health_resources not found — phr will be installed from GitHub during deployment.")
}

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
