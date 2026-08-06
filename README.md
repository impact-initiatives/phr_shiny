# phrshiny — Public Health R Toolkit

`phrshiny` is a Shiny application, built as an R package, for running
Integrated Public Health Risk Assessments (IPHRA): multi-sectoral
humanitarian health assessments covering food security, WASH, health,
nutrition, and mortality. It covers survey data import, validation,
cleaning, quality checks, and analysis.

The app is also being restructured into a reusable core: several pieces
(data import/upload handling, session/progress tracking, sector-based module
dispatch, shared app styling) are built as generic functions rather than
IPHRA-specific code, so a future public-health app can import and reuse them
instead of copy-pasting.

## Requirements

- R (developed and tested on R 4.4.x)
- The `phr` and `phrutils` packages (installed from GitHub — see `Remotes:`
  in `DESCRIPTION`)

## Running the app

```r
devtools::load_all()
run_app()
```

This starts the app locally in your browser using the current source code —
no installation needed.

## Installing as a package

If you want to use `phrshiny` from another project (rather than running it
directly):

```r
# From GitHub (once this branch is pushed)
remotes::install_github("martivit/phr_shiny", ref = "test_general_phr_shiny")

# Or from a local checkout, no GitHub needed
remotes::install_local("path/to/phr_shiny")
```

Then, in the other project:

```r
library(phrshiny)
run_app()  # or reuse individual pieces, e.g. mod_data_household_ui("demo")
```

## Project structure

- `R/mod_*.R` — Shiny modules, one per app feature (data import, validation,
  cleaning, quality checks, analysis, progress dashboards).
- `R/utils_session.R` — session/project state: settings, saved progress,
  save/load project files.
- `R/utils_upload_manager.R` — reusable file upload, sheet detection, and
  preview logic (used by the data import module, built to be reusable by
  future import modules too).
- `R/utils_sector_dispatch.R` — shows/starts only the sectors a user actually
  selected, instead of loading all of them unconditionally.
- `R/utils_app_theme.R` — the app's shared CSS/look-and-feel as a single
  drop-in function.
- `R/utils_app_chrome.R` — shared helpers for the navbar menu.
- `R/core_utils_errors.R`, `R/utils_validators.R` — error handling,
  messaging, and data validation helpers used throughout the app.
- `docs/EXPORT_READINESS_CHECKLIST.md` — checklist a module should pass
  before being marked reusable (`@export`ed) for other apps to import.

## Testing

Run the automated test suite:

```r
devtools::test()
```

Run a full package check (tests plus documentation/dependency checks):

```r
devtools::check()
```

## Status

This is an active work in progress. `develop` is the stable branch;
restructuring work happens on feature branches before merging back.
