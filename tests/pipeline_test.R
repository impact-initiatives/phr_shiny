# ============================================================
# iphRa — Data Pipeline Test Script
# ============================================================
# Run this script in RStudio to step through the same pipeline
# the Shiny app runs, but with full console visibility.
#
# INPUTS — edit these two paths:
DATA_FILE    <- "tests/hh.xlsx"            # raw household data
MAPPING_FILE <- "tests/mapping_backup.xlsx" # downloaded from Data Validation tab
DATA_SHEET   <- 1                           # sheet index or name for household data
# ============================================================

library(phr)
library(dplyr)
library(readxl)

# ── Helpers ──────────────────────────────────────────────────────────────────

.sep <- function(label) {
  cat("\n", paste(rep("─", 60), collapse = ""), "\n", label, "\n",
      paste(rep("─", 60), collapse = ""), "\n", sep = "")
}

.col_summary <- function(df, cols) {
  cat("  Key columns:\n")
  for (col in intersect(cols, names(df))) {
    vals <- df[[col]]
    cat(sprintf("    %-30s  class=%-12s  NAs=%d/%d\n",
                col, class(vals)[1], sum(is.na(vals)), length(vals)))
    if (is.numeric(vals))
      cat(sprintf("    %-30s  range=[%g, %g]\n", "", min(vals, na.rm = TRUE), max(vals, na.rm = TRUE)))
    else
      cat(sprintf("    %-30s  unique=%s\n", "",
                  paste(head(unique(vals[!is.na(vals)]), 5), collapse = " / ")))
  }
}

KEY_FSL_COLS <- c(
  "fsl_fcs_cereal", "fsl_fcs_legumes", "fsl_fcs_dairy", "fsl_fcs_meat",
  "fsl_fcs_veg", "fsl_fcs_fruit", "fsl_fcs_oil", "fsl_fcs_sugar",
  "fsl_fcs_score", "fsl_fcs_cat",
  "fsl_rcsi_score", "fsl_rcsi_cat",
  "fsl_lcsi_stress1", "fsl_lcsi_stress2", "fsl_hhs_nofoodhh"
)

# ── STEP 0 — Load raw data ───────────────────────────────────────────────────
.sep("STEP 0 — Load raw data")

raw_df <- tryCatch(
  as.data.frame(readxl::read_excel(DATA_FILE, sheet = DATA_SHEET)),
  error = function(e) stop("Cannot read data file: ", conditionMessage(e))
)
cat("  Rows:", nrow(raw_df), "  Cols:", ncol(raw_df), "\n")
cat("  Column names (first 20):\n  ", paste(head(names(raw_df), 20), collapse = ", "), "\n")

# ── STEP 1 — Create phr HouseholdData object ─────────────────────────────────
.sep("STEP 1 — Create phr HouseholdData object")

obj <- tryCatch(
  phr::HouseholdData$new(data = raw_df, dataset_name = "HouseholdData"),
  error = function(e) stop("HouseholdData$new() failed: ", conditionMessage(e))
)
cat("  Object created. Class:", paste(class(obj), collapse = ", "), "\n")

# ── STEP 2 — Apply mappings from backup xlsx ─────────────────────────────────
.sep("STEP 2 — Apply mappings")

if (!file.exists(MAPPING_FILE)) {
  message("  WARNING: mapping file not found — skipping. Provide '", MAPPING_FILE, "'")
} else {
  var_map_df <- tryCatch(
    as.data.frame(readxl::read_excel(MAPPING_FILE, sheet = "variable_map")),
    error = function(e) { message("  Cannot read variable_map sheet: ", conditionMessage(e)); NULL }
  )
  val_map_df <- tryCatch(
    as.data.frame(readxl::read_excel(MAPPING_FILE, sheet = "value_map")),
    error = function(e) { message("  Cannot read value_map sheet: ", conditionMessage(e)); NULL }
  )

  if (!is.null(var_map_df)) {
    hh_vars <- var_map_df[var_map_df$dataset == "household", ]
    for (i in seq_len(nrow(hh_vars))) {
      obj$variable_map[[ hh_vars$role[i] ]] <- hh_vars$mapped_column[i]
    }
    cat("  variable_map: applied", nrow(hh_vars), "role(s)\n")
  }

  if (!is.null(val_map_df)) {
    hh_vals <- val_map_df[val_map_df$dataset == "household", ]
    for (i in seq_len(nrow(hh_vals))) {
      role <- hh_vals$role[i]
      cv   <- hh_vals$canonical_value[i]
      vals <- trimws(strsplit(hh_vals$mapped_values[i], ",")[[1]])
      vals <- vals[nzchar(vals)]
      if (is.null(obj$value_map[[role]])) obj$value_map[[role]] <- list()
      obj$value_map[[role]][[cv]] <- vals
    }
    cat("  value_map:    applied", nrow(hh_vals), "entry/entries\n")
  }
}

cat("\n  Current variable_map (FSL roles):\n")
fsl_roles <- grep("^fsl_", names(obj$variable_map), value = TRUE)
for (r in fsl_roles)
  cat(sprintf("    %-35s -> %s\n", r, obj$variable_map[[r]]))

# ── STEP 2b — Auto-fill value_map from schema ─────────────────────────────────
# Mirrors the app's "Run Validation" pre-step (mod_data_validation.R lines 467-521).
# The mapping backup restores explicitly-saved mappings; this fills any remaining
# gaps using variable_schema allowed-value lists. Canonical data → identity entries.
# Idempotent: existing entries are never overwritten.
.sep("STEP 2b — Auto-fill value_map from schema")

.schema_file_map <- list(
  household = "variable_schema_data_household_template.xlsx"
)

phr_base <- system.file("resources", package = "phr")
n_auto   <- 0L

# Use raw_df directly (obj$raw_data not yet set until validate() is called)
.autofill_datasets <- list(household = obj)

for (ds_name in names(.autofill_datasets)) {
  sf <- .schema_file_map[[ds_name]]
  if (is.null(sf)) next
  sp <- file.path(phr_base, sf)
  if (!file.exists(sp)) { cat("  Schema file not found:", sp, "\n"); next }

  sdf <- tryCatch(as.data.frame(readxl::read_excel(sp)), error = function(e) {
    cat("  Cannot read schema:", conditionMessage(e), "\n"); NULL
  })
  if (is.null(sdf)) next
  if (!all(c("variable", "value", "allowed") %in% names(sdf))) {
    cat("  Schema missing required columns (variable/value/allowed)\n"); next
  }

  target   <- .autofill_datasets[[ds_name]]
  raw_data <- if (!is.null(target$raw_data)) target$raw_data else raw_df

  vmap <- tryCatch(target$variable_map, error = function(e) list())
  for (role in names(vmap)) {
    col <- as.character(vmap[[role]] %||% "")
    if (!nzchar(col) || !col %in% names(raw_data)) next
    data_vals <- unique(na.omit(as.character(raw_data[[col]])))
    if (length(data_vals) == 0) next

    role_rows <- sdf[
      !is.na(sdf$variable) & trimws(as.character(sdf$variable)) == role &
      !is.na(sdf$value)    & nzchar(trimws(as.character(sdf$value))) &
      !is.na(sdf$allowed)  & nzchar(trimws(as.character(sdf$allowed))), ,
      drop = FALSE
    ]
    if (nrow(role_rows) == 0) next

    for (j in seq_len(nrow(role_rows))) {
      cv       <- trimws(as.character(role_rows$value[j]))
      existing <- tryCatch(target$value_map[[role]][[cv]], error = function(e) NULL)
      if (!is.null(existing) && length(existing) > 0) next  # never overwrite
      codes    <- trimws(strsplit(trimws(as.character(role_rows$allowed[j])), ",")[[1]])
      codes    <- codes[nzchar(codes)]
      if (any(data_vals %in% codes)) {
        if (is.null(target$value_map[[role]])) target$value_map[[role]] <- list()
        target$value_map[[role]][[cv]] <- codes
        n_auto <- n_auto + 1L
      }
    }
  }
}

cat(sprintf("  Auto-filled %d value_map entry/entries from schema\n", n_auto))
# Quick check: LCSI value_map after auto-fill
lcsi_vm_check <- obj$value_map[["fsl_lcsi_stress1"]]
if (is.null(lcsi_vm_check)) {
  cat("  WARNING: fsl_lcsi_stress1 still has no value_map entry after auto-fill\n")
} else {
  cat("  fsl_lcsi_stress1 value_map now has entries:",
      paste(names(lcsi_vm_check), collapse=", "), "\n")
}

# ── STEP 3 — Validate ────────────────────────────────────────────────────────
.sep("STEP 3 — validate()")

tryCatch(obj$validate(), error = function(e) message("  validate() error: ", conditionMessage(e)))

if (!is.null(obj$raw_data)) {
  cat("  raw_data: ", nrow(obj$raw_data), "rows,", ncol(obj$raw_data), "cols\n")
  .col_summary(obj$raw_data, KEY_FSL_COLS)
}

# ── STEP 4 — Standardize ─────────────────────────────────────────────────────
.sep("STEP 4 — standardize()")

cat("  Running standardize() — errors will print directly below:\n\n")
tryCatch(
  withCallingHandlers(
    obj$standardize(),
    warning = function(w) { cat("  [WARNING]", conditionMessage(w), "\n"); invokeRestart("muffleWarning") },
    message = function(m) { cat("  [MSG]", conditionMessage(m)); invokeRestart("muffleMessage") }
  ),
  error = function(e) cat("  [ERROR]", conditionMessage(e), "\n")
)

if (!is.null(obj$standardized_data)) {
  std <- obj$standardized_data
  cat("\n  standardized_data: ", nrow(std), "rows,", ncol(std), "cols\n")
  .col_summary(std, KEY_FSL_COLS)
} else {
  cat("  standardized_data is NULL — standardize() likely failed.\n")
}

# ── STEP 4b — Manually retry add_fcs if fsl_fcs_score is still character ─────
if (!is.null(obj$standardized_data) &&
    "fsl_fcs_score" %in% names(obj$standardized_data) &&
    is.character(obj$standardized_data[["fsl_fcs_score"]])) {

  cat("\n  fsl_fcs_score is still character — retrying add_fcs() directly:\n")

  fcs_cols <- c("fsl_fcs_cereal", "fsl_fcs_legumes", "fsl_fcs_veg",
                "fsl_fcs_fruit", "fsl_fcs_meat", "fsl_fcs_dairy",
                "fsl_fcs_sugar", "fsl_fcs_oil")
  vmap  <- obj$variable_map
  args  <- setNames(lapply(fcs_cols, function(r) if (!is.null(vmap[[r]])) vmap[[r]] else r), fcs_cols)
  args$.dataset <- obj$standardized_data

  result <- tryCatch(
    do.call(phr::add_fcs, args),
    error = function(e) { cat("  add_fcs() ERROR:", conditionMessage(e), "\n"); NULL }
  )
  if (!is.null(result)) {
    cat("  add_fcs() succeeded on retry.\n")
    cat("  fsl_fcs_score class after retry:", class(result$fsl_fcs_score), "\n")
    cat("  fsl_fcs_score head:", head(result$fsl_fcs_score), "\n")
  }
}

# ── STEP 4c — LCSI diagnostics ───────────────────────────────────────────────
.sep("STEP 4c — LCSI diagnostics")

LCSI_ROLES <- c(
  "fsl_lcsi_stress1", "fsl_lcsi_stress2", "fsl_lcsi_stress3", "fsl_lcsi_stress4",
  "fsl_lcsi_crisis1", "fsl_lcsi_crisis2", "fsl_lcsi_crisis3",
  "fsl_lcsi_emergency1", "fsl_lcsi_emergency2", "fsl_lcsi_emergency3"
)
LCSI_EXPECTED <- c("yes", "no_had_no_need", "no_exhausted", "not_applicable")

cat("  add_lcsi() expects these canonical values:\n")
cat("   ", paste(LCSI_EXPECTED, collapse = ", "), "\n\n")

# Which raw columns are the LCSI roles mapped to?
lcsi_mapped <- sapply(LCSI_ROLES, function(r) {
  col <- obj$variable_map[[r]]
  if (is.null(col)) r else col   # fall back to role name if unmapped
})
cat("  LCSI role → raw column mapping:\n")
for (r in LCSI_ROLES)
  cat(sprintf("    %-30s -> %s\n", r, lcsi_mapped[[r]]))

# Show unique raw values and value_map for each LCSI role
cat("\n  Raw values vs value_map per role:\n")
for (r in LCSI_ROLES) {
  raw_col <- lcsi_mapped[[r]]

  # Raw values (from raw_data)
  raw_vals <- if (!is.null(obj$raw_data) && raw_col %in% names(obj$raw_data)) {
    sort(unique(as.character(obj$raw_data[[raw_col]])))
  } else { "(column not found in raw_data)" }

  # Standardized values (what add_lcsi actually sees)
  std_col  <- r   # after standardize, role columns are named by role
  std_vals <- if (!is.null(obj$standardized_data) && std_col %in% names(obj$standardized_data)) {
    sort(unique(as.character(obj$standardized_data[[std_col]])))
  } else if (!is.null(obj$standardized_data) && raw_col %in% names(obj$standardized_data)) {
    sort(unique(as.character(obj$standardized_data[[raw_col]])))
  } else { "(not found in standardized_data)" }

  # value_map entries for this role
  vm <- obj$value_map[[r]]
  vm_str <- if (is.null(vm)) "  (no value_map entry)" else {
    paste(sapply(names(vm), function(cv) {
      sprintf("'%s' -> %s", paste(vm[[cv]], collapse = ","), cv)
    }), collapse = "; ")
  }

  cat(sprintf("\n  [%s]\n", r))
  cat(sprintf("    raw col:      %s\n", raw_col))
  cat(sprintf("    raw values:   %s\n", paste(head(raw_vals, 10), collapse = " | ")))
  cat(sprintf("    std values:   %s\n", paste(head(std_vals, 10), collapse = " | ")))
  cat(sprintf("    value_map:    %s\n", vm_str))

  # Flag mismatch
  if (is.character(std_vals) && length(std_vals) > 0 && std_vals[1] != "(not found") {
    unmatched <- setdiff(std_vals[!is.na(std_vals) & std_vals != "NA"], LCSI_EXPECTED)
    if (length(unmatched) > 0)
      cat(sprintf("    *** MISMATCH: values not in add_lcsi() expected list: %s\n",
                  paste(unmatched, collapse = " | ")))
    else
      cat("    OK: all non-NA values match add_lcsi() expectations\n")
  }
}

# ── STEP 4d — LCSI deep diagnostics ──────────────────────────────────────────
.sep("STEP 4d — LCSI deep diagnostics")

# 1. Is add_lcsi() in the indicator schema?
ind_sch <- tryCatch(obj$indicator_schema, error = function(e) NULL)
if (is.null(ind_sch) || length(ind_sch) == 0) {
  cat("  indicator_schema is NULL or empty\n")
} else {
  cat("  Indicator schema entries:", paste(names(ind_sch), collapse = ", "), "\n")
  lcsi_entry <- ind_sch[grepl("lcsi", names(ind_sch), ignore.case = TRUE)]
  if (length(lcsi_entry) == 0) {
    cat("  *** No LCSI entry found in indicator_schema — add_lcsi() will NOT be called!\n")
  } else {
    cat("  LCSI schema entry:\n")
    for (nm in names(lcsi_entry)) {
      e <- lcsi_entry[[nm]]
      cat(sprintf("    name: %s\n", nm))
      cat(sprintf("    function: %s\n", e$function_name %||% "(none)"))
      cat(sprintf("    variables: %s\n", paste(e$variables %||% "(none)", collapse=", ")))
      if (!is.null(e$arguments)) {
        cat("    arguments:\n")
        for (an in names(e$arguments)) cat(sprintf("      %s = %s\n", an, e$arguments[[an]]))
      }
    }
  }
}

# 2. NA audit of LCSI input columns in raw_data
cat("\n  NA audit of LCSI input columns in raw_data:\n")
lcsi_raw_cols <- unname(sapply(LCSI_ROLES, function(r) {
  col <- obj$variable_map[[r]]; if (is.null(col)) r else col
}))
if (!is.null(obj$raw_data)) {
  for (col in lcsi_raw_cols) {
    if (col %in% names(obj$raw_data)) {
      v <- obj$raw_data[[col]]
      cat(sprintf("    %-30s  NAs=%d/%d  unique(non-NA)=%s\n",
                  col, sum(is.na(v)), length(v),
                  paste(head(sort(unique(v[!is.na(v)])), 6), collapse=" | ")))
    } else {
      cat(sprintf("    %-30s  NOT IN raw_data\n", col))
    }
  }
}

# 3. Manually call add_lcsi() and capture what happens
cat("\n  Manually calling add_lcsi() on standardized_data — capturing all messages:\n")
std_for_test <- obj$standardized_data
if (!is.null(std_for_test)) {
  # Build call args using variable_map
  vmap <- obj$variable_map
  lcsi_call_args <- list(.dataset = std_for_test)
  for (r in LCSI_ROLES) {
    col <- vmap[[r]]
    if (!is.null(col)) lcsi_call_args[[r]] <- col
  }
  cat("  Calling add_lcsi() with column names:\n")
  for (r in LCSI_ROLES) cat(sprintf("    %-30s = %s\n", r, lcsi_call_args[[r]] %||% "(default)"))

  lcsi_result <- tryCatch(
    withCallingHandlers(
      do.call(phr::add_lcsi, lcsi_call_args),
      warning = function(w) { cat("  [WARN]", conditionMessage(w), "\n"); invokeRestart("muffleWarning") },
      message = function(m) { cat("  [MSG]",  conditionMessage(m));         invokeRestart("muffleMessage") }
    ),
    error = function(e) { cat("  [ERROR]", conditionMessage(e), "\n"); NULL }
  )

  if (!is.null(lcsi_result) && is.data.frame(lcsi_result)) {
    cat("\n  add_lcsi() returned a data.frame. Output column summaries:\n")
    out_cols <- c("fsl_lcsi_stress_yes", "fsl_lcsi_stress_exhaust", "fsl_lcsi_stress",
                  "fsl_lcsi_crisis_yes", "fsl_lcsi_crisis_exhaust", "fsl_lcsi_crisis",
                  "fsl_lcsi_emergency_yes", "fsl_lcsi_emergency_exhaust", "fsl_lcsi_emergency",
                  "fsl_lcsi_cat_yes", "fsl_lcsi_cat_exhaust", "fsl_lcsi_cat")
    for (oc in out_cols) {
      if (oc %in% names(lcsi_result)) {
        v <- lcsi_result[[oc]]
        cat(sprintf("    %-35s  NAs=%d/%d  unique=%s\n",
                    oc, sum(is.na(v)), length(v),
                    paste(head(table(v[!is.na(v)]), 5), collapse=" ")))
      }
    }
  } else {
    cat("  add_lcsi() returned NULL or non-dataframe — see [ERROR]/[WARN] above\n")
  }
} else {
  cat("  standardized_data is NULL — cannot test\n")
}

# ── STEP 4e — LCSI bug hypothesis test ───────────────────────────────────────
.sep("STEP 4e — LCSI bug hypothesis test")

# Hypothesis: standardize() resolves @value_map$fsl_lcsi_stress1$yes to NULL
# (no value_map entry), then falls back to the LITERAL string.
# ensure_value("@value_map$...$yes", "yes") returns the literal (not null → no default).
# add_lcsi() then gets wrong yes_val/no_val/etc → case_when always hits NA branch.
#
# We test by calling add_lcsi() twice:
#   A. With the LITERAL strings that standardize() would currently pass → expect all-NA
#   B. With no explicit yes_val/no_val/etc (function defaults) → expect correct values

std_for_test <- obj$standardized_data
if (is.null(std_for_test)) {
  cat("  standardized_data is NULL — run STEP 3 first\n")
} else {
  vmap <- obj$variable_map
  # Resolve column names for the 10 LCSI roles
  lcsi_col_args <- list(.dataset = std_for_test)
  for (r in LCSI_ROLES) {
    col <- vmap[[r]]
    if (!is.null(col)) lcsi_col_args[[r]] <- col
  }

  # Show value_map resolution for yes_val
  res_yes <- obj$value_map[["fsl_lcsi_stress1"]]
  cat("  obj$value_map[[\"fsl_lcsi_stress1\"]]: ")
  if (is.null(res_yes)) cat("NULL (no entry)\n") else cat(paste(names(res_yes), collapse=", "), "\n")

  # Simulate what standardize() passes: literal @... string (current bug behaviour)
  bad_yes_val <- "@value_map$fsl_lcsi_stress1$yes"

  cat("\n  --- TEST A: add_lcsi() with LITERAL string as yes_val (simulates current bug) ---\n")
  bad_args <- c(lcsi_col_args, list(
    yes_val            = bad_yes_val,
    no_val             = "@value_map$fsl_lcsi_stress1$no_had_no_need",
    exhausted_val      = "@value_map$fsl_lcsi_stress1$no_exhausted",
    not_applicable_val = "@value_map$fsl_lcsi_stress1$not_applicable"
  ))
  res_bad <- tryCatch(
    withCallingHandlers(
      do.call(phr::add_lcsi, bad_args),
      warning = function(w) { cat("  [WARN]", conditionMessage(w), "\n"); invokeRestart("muffleWarning") },
      message = function(m) { invokeRestart("muffleMessage") }
    ),
    error = function(e) { cat("  [ERROR]", conditionMessage(e), "\n"); NULL }
  )
  if (!is.null(res_bad) && is.data.frame(res_bad)) {
    v <- res_bad[["fsl_lcsi_cat"]]
    cat(sprintf("  fsl_lcsi_cat: NAs=%d/%d  non-NA values: %s\n",
                sum(is.na(v)), length(v),
                paste(head(unique(v[!is.na(v)]), 5), collapse=" | ")))
  }

  cat("\n  --- TEST B: add_lcsi() with NO explicit yes_val/no_val (function defaults) ---\n")
  res_good <- tryCatch(
    withCallingHandlers(
      do.call(phr::add_lcsi, lcsi_col_args),
      warning = function(w) { cat("  [WARN]", conditionMessage(w), "\n"); invokeRestart("muffleWarning") },
      message = function(m) { invokeRestart("muffleMessage") }
    ),
    error = function(e) { cat("  [ERROR]", conditionMessage(e), "\n"); NULL }
  )
  if (!is.null(res_good) && is.data.frame(res_good)) {
    v <- res_good[["fsl_lcsi_cat"]]
    cat(sprintf("  fsl_lcsi_cat: NAs=%d/%d  non-NA values: %s\n",
                sum(is.na(v)), length(v),
                paste(names(head(table(v[!is.na(v)]), 6)), collapse=" | ")))
    # Also show fsl_lcsi_stress for a quick sanity check
    vs <- res_good[["fsl_lcsi_stress"]]
    cat(sprintf("  fsl_lcsi_stress: NAs=%d/%d  non-NA values: %s\n",
                sum(is.na(vs)), length(vs),
                paste(names(head(table(vs[!is.na(vs)]), 6)), collapse=" | ")))
  } else {
    cat("  add_lcsi() returned NULL — see [ERROR] above\n")
  }
}

# ── STEP 4f — Why does value_map lookup fail? ────────────────────────────────
.sep("STEP 4f — value_map lookup failure root cause")

# The app has an auto-fill block (mod_data_validation.R lines 467-521) that
# reads variable_schema_data_household_template.xlsx and populates value_map
# before standardize(). Check if LCSI roles are in that schema.

phr_base  <- system.file("resources", package = "phr")
schema_f  <- file.path(phr_base, "variable_schema_data_household_template.xlsx")
cat("  variable_schema file:", schema_f, "\n")
cat("  exists:", file.exists(schema_f), "\n\n")

if (file.exists(schema_f)) {
  sdf <- tryCatch(as.data.frame(readxl::read_excel(schema_f)),
                  error = function(e) { cat("  ERROR reading schema:", conditionMessage(e), "\n"); NULL })

  if (!is.null(sdf)) {
    cat("  Schema columns:", paste(names(sdf), collapse=", "), "\n")
    cat("  Schema rows:", nrow(sdf), "\n\n")

    # Check required columns
    needs <- c("variable", "value", "allowed")
    if (!all(needs %in% names(sdf))) {
      cat("  *** Schema missing required columns:", paste(setdiff(needs, names(sdf)), collapse=", "), "\n")
      cat("  Auto-fill will be SKIPPED for household dataset\n")
    } else {
      # LCSI rows in schema
      lcsi_schema <- sdf[grepl("lcsi", sdf$variable, ignore.case=TRUE) &
                         !is.na(sdf$variable), ]
      cat("  LCSI rows in variable_schema:", nrow(lcsi_schema), "\n")
      if (nrow(lcsi_schema) > 0) {
        cols_show <- intersect(c("variable","value","allowed"), names(sdf))
        print(head(lcsi_schema[, cols_show], 50))

        # Now simulate auto-fill for each LCSI role
        cat("\n  Simulating auto-fill for LCSI roles:\n")
        for (r in LCSI_ROLES) {
          col <- obj$variable_map[[r]]
          if (is.null(col) || !col %in% names(obj$raw_data)) {
            cat(sprintf("    %-30s  col not found\n", r)); next
          }
          data_vals <- unique(na.omit(as.character(obj$raw_data[[col]])))
          role_rows <- sdf[
            !is.na(sdf$variable) & trimws(sdf$variable) == r &
            !is.na(sdf$value)    & nzchar(trimws(as.character(sdf$value))) &
            !is.na(sdf$allowed)  & nzchar(trimws(as.character(sdf$allowed))), ,
            drop = FALSE
          ]
          if (nrow(role_rows) == 0) {
            cat(sprintf("    %-30s  NO schema rows — auto-fill impossible\n", r))
          } else {
            for (j in seq_len(nrow(role_rows))) {
              cv    <- trimws(as.character(role_rows$value[j]))
              codes <- trimws(strsplit(trimws(as.character(role_rows$allowed[j])), ",")[[1]])
              codes <- codes[nzchar(codes)]
              hit   <- any(data_vals %in% codes)
              cat(sprintf("    %-30s  cv=%-20s  allowed=%s  data_match=%s\n",
                          r, cv, paste(codes, collapse="|"), hit))
            }
          }
        }
      } else {
        cat("  *** NO LCSI rows in variable_schema — auto-fill cannot populate LCSI value_map!\n")
        cat("  This means value_map[['fsl_lcsi_stress1']] stays NULL,\n")
        cat("  standardize() passes literal '@value_map$...' strings, and LCSI output is all-NA.\n")
      }
    }
  }
} else {
  cat("  *** variable_schema file not found — auto-fill will be skipped entirely\n")
}

# ── STEP 5 — Cleaning log ────────────────────────────────────────────────────
.sep("STEP 5 — generate_cleaning_log()")

cl_err <- tryCatch({
  obj$generate_cleaning_log(stage = "standardized", overwrite = TRUE)
  NULL
}, error = function(e) conditionMessage(e))

if (!is.null(cl_err)) {
  cat("  generate_cleaning_log() ERROR:", cl_err, "\n")
} else {
  cl <- tryCatch(obj$cleaning_log$log_df, error = function(e) NULL)
  if (!is.null(cl)) {
    cat("  Cleaning log:", nrow(cl), "rows\n")
    if (nrow(cl) > 0) print(head(cl[, intersect(c("question.name", "issue", "old.value"), names(cl))], 10))
  } else {
    cat("  cleaning_log$log_df is NULL\n")
  }
}

# ── STEP 6 — Clean ───────────────────────────────────────────────────────────
.sep("STEP 6 — clean()")

cl2_err <- tryCatch({ obj$clean(); NULL }, error = function(e) conditionMessage(e))
if (!is.null(cl2_err)) {
  cat("  clean() ERROR:", cl2_err, "\n")
} else if (!is.null(obj$clean_data)) {
  cat("  clean_data: ", nrow(obj$clean_data), "rows,", ncol(obj$clean_data), "cols\n")
  .col_summary(obj$clean_data, KEY_FSL_COLS)
}

# ── STEP 7 — Data analytics (quality checks) ─────────────────────────────────
.sep("STEP 7 — generate_data_analytics() — FSL")

stage <- "standardized"
cat("  Using stage:", stage, "\n")
cat("  NOTE: always use 'standardized' — clean_data loses numeric types (phr bug #1)\n")

fsl_da <- tryCatch(
  obj$generate_data_analytics(stage = stage, type = "fsl"),
  error = function(e) { cat("  generate_data_analytics() ERROR:", conditionMessage(e), "\n"); NULL }
)

if (!is.null(fsl_da)) {
  cat("  Analytics object class:", paste(class(fsl_da), collapse = ", "), "\n")
  qa_err <- tryCatch({ fsl_da$run_quality_checks(); NULL }, error = function(e) conditionMessage(e))
  if (!is.null(qa_err)) cat("  run_quality_checks() ERROR:", qa_err, "\n")
  an_err <- tryCatch({ fsl_da$run_analysis();       NULL }, error = function(e) conditionMessage(e))
  if (!is.null(an_err)) cat("  run_analysis() ERROR:", an_err, "\n")

  # Quality: plausibility_results is a named list (one entry per check)
  plaus <- fsl_da$plausibility_results
  cat("  plausibility_results checks:", length(plaus), "\n")
  if (length(plaus) > 0) {
    plaus_df <- do.call(rbind, lapply(names(plaus), function(n) {
      r <- plaus[[n]]
      data.frame(check = n,
                 statistic = r$test_statistic %||% NA,
                 penalty   = r$penalty        %||% NA,
                 stringsAsFactors = FALSE)
    }))
    print(plaus_df)
    cat("  Overall score:", fsl_da$overall_score, "\n")
  }

  # Analysis: analysis_results is list(survey_design = df, base = df)
  res <- tryCatch(fsl_da$get_results(), error = function(e) NULL)
  if (!is.null(res)) {
    cat("  analysis_results designs:", paste(names(res), collapse=", "), "\n")
    if (!is.null(res$survey_design) && is.data.frame(res$survey_design))
      cat("  survey_design rows:", nrow(res$survey_design), "\n")
    if (!is.null(res$base) && is.data.frame(res$base))
      cat("  base rows:", nrow(res$base), "\n")
  }
}

# ── STEP 7b — FSL Flag Summary (Overall Table + Per-Enumerator Breakdowns) ───
.sep("STEP 7b — FSL Flag Summary")

# Static metadata: rationale + action for each known FSL flag
FSL_FLAG_INFO <- list(
  flag_meat_cereal_ratio = list(
    rational = "Any time protein consumption is higher than cereal consumption. In most diets, cereal consumption remains the main food group, also usually cheaper than meat and would be higher than protein consumption. Exceptions could be observed in certain contexts including for pastoral HHs relying on different sources of food.",
    action   = "If cereal consumption is low, but meat consumption is high, data should be reviewed for coherence according to food source and livelihood system."
  ),
  flag_low_cereal = list(
    rational = "In many contexts, cereals are consumed as daily staples, so consumption of less than 4 days should be flagged as potential underreporting. However, in some contexts, pulses could replace cereal consumption on some/all days.",
    action   = "If reported consumption is low (less than 4 days), review according to food sources and livelihoods systems for coherence with field teams."
  ),
  flag_low_fcs = list(
    rational = "Except if in EXTREME cases, it will be very rare for many/any HHs to have such low FCS scores reflecting a very dire situation where the households did not even consume cereals daily. For FCS between 0-13, reflecting cereal consumption of less than 7 days. Unless in contexts that are seeing famine-like conditions, it is very unusual for households to have such low food staple food consumption that they are unable to eat even cereal daily.",
    action   = "Check issue by enumerator and triangulate with other related indicators. If all flagged cases are coming from the same enumerator(s), this could indicate a data quality issue. If all other food security indicators are pointing towards more food secure households (no/low coping, acceptable FCS, high HDDS), then replace all food groups under FCS as missing."
  ),
  flag_high_fcs = list(
    rational = "FCS total score is 112 which corresponds to consuming all food groups every day, highly unlikely in any context. WFP set threshold starting from 100 meaning that households eat nearly all eight food groups all days of the week. In most contexts, even well-off households will not eat all food groups every day.",
    action   = "Review with enumerators if corresponds to observed vulnerability of households. If high coping strategies (rCSI, HHS) and low HDDS but high FCS, replace all food groups under FCS as missing."
  ),
  flag_full_fcs = list(
    rational = "7s across the module (total FCS of 112), unlikely that households ate every food group in the past 7 days.",
    action   = "Review with enumerators if corresponds to their understanding of the households' capacities, if not change to 'NA'."
  ),
  flag_fcs_zero = list(
    rational = "If in contexts that are not expected to be seeing famine-like conditions, triangulate with other indicators (e.g., HHS, rCSI) if they support this. If not, flag to team leader.",
    action   = "If famine-like findings are consistent throughout the food security data, flag immediately to the team leader to confirm whether starvation may be happening in the area."
  ),
  flag_low_oil = list(
    rational = "In contexts where oil consumption is daily (high FCS threshold), so if weekly consumption is less than 3 days should be flagged as potential underreporting. Threshold can be contextualized.",
    action   = "If reported consumption is low (less than 4 days), review according to food sources and livelihoods systems for coherence with field teams."
  ),
  flag_high_protein = list(
    rational = "In contexts where these protein groups are normally not frequently eaten, this can indicate issues with understanding of small quantities. Threshold can be contextualized depending on dietary patterns.",
    action   = "Review for each enumerator and teams, if at least 10% of entries per enumerator or teams are flagged, please check with the field teams their understanding of collecting 'small quantities' through the FCS module."
  ),
  flag_sd_foodgroup = list(
    rational = "",
    action   = ""
  ),
  flag_protein_rcsi = list(
    rational = "If rCSI score is high (in contexts of early crisis stages) while protein consumption is also reported as frequent (min. 4-5 days), it could be that either dimension wasn't understood or collected properly.",
    action   = "Review with field teams if consumption-based coping was really applied because of a lack of food, and/or well understood (review frequency) AND/OR review which type of protein is mainly reported: meat, chicken, or eggs? Depending on the livelihood system or market prices, high protein consumption could be explained, but if not (HH doesn't appear to own livestock), remove rCSI entry if other food groups are also frequently consumed."
  ),
  flag_fcs_rcsi = list(
    rational = "FCS and rCSI are strongly correlated with a negative relation. This combination isn't impossible but needs to be verified within its context. If collected in early stages of a crisis, would be expected that rCSI will still be sensitive enough to measure early consumption-based coping and measure a higher score.",
    action   = "During data collection, review with field teams based on context and crisis stage, whether low rCSI scores (not engaging in consumption-based coping) would be linked to exhaustion of these strategies (in a protracted context). If rCSI entries are low but due to a misunderstanding by field teams, the erroneous entries should be replaced by 'NA'."
  ),
  flag_high_rcsi = list(
    rational = "Semi-official threshold tested by IPC AFI for potential cut-off of rCSI score indicative of IPC AFI phase 4, meaning that households had a very high usage of food-based coping. Cut-off can then be applied for analysis and results presentation.",
    action   = "If large % of HHs score rCSI above 42, review if relevant within a protracted or new crisis. If all flagged cases are coming from the same enumerator(s), this could indicate a data quality issue. If all other food security indicators are pointing towards more food secure households, replace all strategies and rCSI value as missing."
  ),
  flag_fcsrcsi_box = list(
    rational = "Any HH that would have an acceptable FCS score (higher scores) and a high rCSI score is most likely indicative of data quality issue with one or both indicators.",
    action   = "Review both FCS and rCSI entries with concerned enumerators."
  ),
  flag_sd_rcsicoping = list(
    rational = "Script calculates 'sd_rcsicoping' measuring the standard deviation among consumption-based coping entries. If sd_rcsicoping is lower than 0.8, high discrepancies among the rCSI entry should be flagged. Repetitive entry (5,4,5,4,...), all high (rcsi=56) or all low (rcsi=0) entries should be reviewed for enumerator bias.",
    action   = "If this check is flagged for at least 10% of entries per enumerator, review for enumerator bias or under/over-reporting of some food groups."
  ),
  flag_severe_hhs = list(
    rational = "Reports of severe and very severe experiences of hunger are flags for particularly At-Risk Households suffering from prolonged acute food insecurity. It represents a very severe situation in terms of food consumption gaps and should be reviewed seriously.",
    action   = "For HHS of 5 and 6, triangulate with other indicators and check potential issues by enumerator. If no/low coping strategies, acceptable FCS, high HDDS, no/little livelihood coping, replace HHS as missing. If not possible to rule out that the high HHS could be true, always take a no-regret approach and leave it as is. Please flag to PHU immediately."
  ),
  flag_lcsi_coherence = list(
    rational = "HHs report using crisis or emergency strategies but not stress strategies (not even exhausted). Livelihood coping isn't linear but to check for coherence among severity of strategies used and exhausted.",
    action   = "If no stress level strategies are either exhausted or applied ('yes'), but crisis or emergency are (same scenario if no crisis strategies are applied or exhausted). Either the strategies selected aren't context appropriate, or review with enumerators their understanding of module and strategies. Keep data entries but be aware that the whole LCS-FS module could be considered as non-informative."
  ),
  flag_lcsi_severity = list(
    rational = "",
    action   = ""
  ),
  flag_lcsi_na = list(
    rational = "This corresponds either to an enumeration problem or indicates that the LCS-FS module is potentially irrelevant to the household. It may warrant a need to review and change the strategies used to capture livelihood coping in the context of acute food insecurity.",
    action   = "If 4 to 9 strategies are 'not applicable', please verify with the field teams if the strategies were well understood and why this answer might be so often selected. Assess whether the LCS-FS module itself needs to be revised for this context."
  ),
  flag_fc_cell = list(
    rational = "According to the fewsnet matrix cells and combination they reflect between FCS score, rCSI score and HHS score, about 6 combinations would indicate a non-logical situation where FCS score is acceptable and rCSI is low but HHS score is moderate to very severe. Does not include LCSI.",
    action   = "Enumerators with multiple cases flagged by this check (at least 5% of their entries) should be flagged to the team leader for review of the indicators and their comprehension."
  ),
  flag_low_hdds = list(
    rational = "If the respondent reports that the household consumed nothing yesterday (0), very unlikely except in extreme conditions.",
    action   = "If HDDS values are all 0, please review early during data collection with enumerators. If post-data collection, please replace with 'NA'."
  ),
  flag_high_hdds = list(
    rational = "If the respondent reports that the household consumed all 12 items yesterday (12), very unlikely.",
    action   = "If HDDS values are all 1, please review early during data collection with enumerators. If post-data collection, please replace with 'NA'."
  )
)

# Canonical flag order (matches reference report)
TARGET_FLAGS <- c(
  "flag_meat_cereal_ratio", "flag_low_cereal",   "flag_low_fcs",      "flag_high_fcs",
  "flag_full_fcs",          "flag_fcs_zero",      "flag_low_oil",      "flag_high_protein",
  "flag_sd_foodgroup",      "flag_protein_rcsi",  "flag_fcs_rcsi",     "flag_high_rcsi",
  "flag_fcsrcsi_box",       "flag_sd_rcsicoping", "flag_severe_hhs",
  "flag_lcsi_coherence",    "flag_lcsi_severity", "flag_lcsi_na",
  "flag_fc_cell",           "flag_low_hdds",      "flag_high_hdds"
)

if (is.null(fsl_da)) {
  cat("  fsl_da is NULL — run Step 7 first\n")
} else {
  flag_data <- fsl_da$data
  enum_col  <- tryCatch(obj$variable_map[["enum_id"]], error = function(e) NULL)

  if (is.null(flag_data)) {
    cat("  fsl_da$data is NULL\n")
  } else {
    avail   <- intersect(TARGET_FLAGS, names(flag_data))
    missing <- setdiff(TARGET_FLAGS, names(flag_data))
    extra   <- setdiff(grep("^flag_", names(flag_data), value = TRUE), TARGET_FLAGS)

    cat(sprintf("  Flags in data:  %d / %d expected\n", length(avail), length(TARGET_FLAGS)))
    if (length(missing) > 0) cat("  Not in data:   ", paste(missing, collapse = ", "), "\n")
    if (length(extra)   > 0) cat("  Extra flag cols:", paste(extra,   collapse = ", "), "\n")

    # ── Overall flag table ──────────────────────────────────────────────────
    cat("\n  === OVERALL FLAG TABLE ===\n")
    .int_flag <- function(x) suppressWarnings(as.integer(x))
    overall <- do.call(rbind, lapply(avail, function(f) {
      v <- .int_flag(flag_data[[f]])
      n_s <- sum(!is.na(v))
      n_f <- sum(v == 1L, na.rm = TRUE)
      data.frame(flag = f, num_samples = n_s, flagged = n_f,
                 percentage_flagged = if (n_s > 0) sprintf("%.2f%%", n_f / n_s * 100) else "N/A",
                 stringsAsFactors = FALSE)
    }))
    print(overall, row.names = FALSE)

    # ── Per-flag breakdown by enumerator ────────────────────────────────────
    has_enum <- !is.null(enum_col) && nzchar(enum_col) && enum_col %in% names(flag_data)
    if (!has_enum) {
      cat("\n  NOTE: 'enum_id' role not mapped or not in data — skipping enumerator breakdown\n")
    } else {
      cat(sprintf("\n  === PER-FLAG ENUMERATOR BREAKDOWN (column: '%s') ===\n", enum_col))
      for (f in avail) {
        info <- FSL_FLAG_INFO[[f]]
        cat(sprintf("\n  --- %s ---\n", f))
        if (!is.null(info) && nzchar(info$rational))
          cat("  Rational:", info$rational, "\n")
        if (!is.null(info) && nzchar(info$action))
          cat("  Action:  ", info$action, "\n")

        v <- .int_flag(flag_data[[f]])
        grps <- split(
          data.frame(flag_val = v, stringsAsFactors = FALSE),
          flag_data[[enum_col]]
        )
        by_enum <- do.call(rbind, lapply(names(grps), function(enum_val) {
          g   <- grps[[enum_val]]
          n_s <- sum(!is.na(g$flag_val))
          n_f <- sum(g$flag_val == 1L, na.rm = TRUE)
          data.frame(enumerator = enum_val, num_samples = n_s, flagged = n_f,
                     percentage_flagged = if (n_s > 0) sprintf("%.2f%%", n_f / n_s * 100) else "N/A",
                     stringsAsFactors = FALSE)
        }))
        rownames(by_enum) <- NULL
        print(by_enum)
      }
    }
  }
}

# ── DONE ─────────────────────────────────────────────────────────────────────
.sep("DONE")
cat("  Objects available in environment:\n")
cat("  - raw_df          : raw input data.frame\n")
cat("  - obj             : phr HouseholdData R6 object\n")
cat("  - obj$raw_data    : after validate()\n")
cat("  - obj$standardized_data : after standardize()\n")
cat("  - obj$clean_data  : after clean()\n")
if (exists("fsl_da") && !is.null(fsl_da)) {
  cat("  - fsl_da                    : FSL DataAnalytics object\n")
  cat("  - fsl_da$plausibility_results : named list of 19 quality checks\n")
  cat("  - fsl_da$get_results()        : list(survey_design=df, base=df)\n")
  cat("  - fsl_da$overall_score        : numeric penalty score\n")
}
cat("\n  Use View(obj$standardized_data) or View(fsl_da$data) to inspect interactively.\n")
