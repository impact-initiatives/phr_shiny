# Export-Readiness Checklist

`iphRa` is meant to grow into a reusable core: a future sibling app should be able to
import its `mod_*` modules the same way this repo already imports `phr` (see
`Remotes:`/`Imports:` in `DESCRIPTION`). Before tagging any module `@export`, check it
against the criteria below. These were derived from auditing the household/individual
pipeline (2026-08-04) and the issues found there.

## 1. No mutation of another package's namespace

A module must never `unlockBinding()`/`assign()` into `asNamespace("someOtherPkg")`,
even temporarily with an `on.exit()` restore. A package namespace is shared by every
Shiny session running in the same R process — patching it "for the duration of a call"
in one session's reactive can silently suppress or alter behavior for every other
concurrent session. If you need to suppress a side effect (e.g. notifications during a
bulk operation), thread an explicit flag/parameter through your own functions instead.

## 2. No `.GlobalEnv` reads or writes

No `<<-` into the global environment, no `assign(..., envir = .GlobalEnv)`, no
`exists(..., envir = .GlobalEnv)` / `get(..., envir = .GlobalEnv)`. Global-env state is
shared across every user session on a deployed Shiny server — it does not belong to any
one user's session and will leak or race between users. All session-scoped state goes
through `session$userData`, ideally via the existing getter/setter API (see #4).

## 3. Every package actually called must be a declared `Imports`

If a module calls `pkg::fn()`, `pkg` must appear in `DESCRIPTION`'s `Imports:` field.
`Remotes:` only tells `remotes`/`pak` where to fetch a GitHub-hosted dependency from —
it is not a substitute for declaring the dependency itself.

## 4. Session state goes through the documented API

Use `iphra_get_modules()`/`iphra_set_module()`, `iphra_get_checkbox_status()`/
`iphra_set_checkbox_status()`, and friends (`R/utils_session.R`) rather than reading or
writing ad-hoc keys directly on `session$userData`. Ad-hoc keys are invisible to
`IPHRASession$serialize()`/`save_project()`/`load_project()`, so state stored that way
silently fails to round-trip when a user saves and reloads a project.

## 5. Public entry points are `@export`ed and documented

Once a module satisfies 1-4, flip its public `_ui`/`_server` functions from `@noRd` to
`@export` and add full roxygen docs (title, `@param`, `@return`) matching the existing
style in `R/utils_session.R`. Keep internal helper functions `@noRd`. Run
`devtools::document()` afterward to regenerate `NAMESPACE`/`man/`.

## Applying this checklist

Run through items 1-4 for every module in a vertical slice before touching `@export`
tags. Fixing 1-4 first means the `@export` pass in step 5 is mechanical — no export
should ship a namespace patch, a global mutation, an undeclared dependency, or state
that doesn't survive save/load.
