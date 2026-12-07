#' @title Context Settings
#' @description
#' Helpers for the project's context settings edited in Settings > Context
#' Settings (see [mod_phr_context_settings_server()]): the expected
#' demographics of the population and the water / sanitation response
#' classification. Both are stored in the [PHRSession] and saved with the
#' project.
#'
#' `phr_get_demographics()` returns a list with:
#' \describe{
#'   \item{`scope`}{`"overall"` or `"strata"`.}
#'   \item{`strata`}{Character vector of stratum names (used when `scope` is
#'     `"strata"`).}
#'   \item{`death_mode`}{`"overall"` or `"age"`: whether the death rate is a
#'     single value or given per 5-year age group.}
#'   \item{`tables`}{Named list of data frames with one numeric column for
#'     `"Overall"` and one per stratum: `scalars` (rows `sex_pct_male`,
#'     `in_migration`, `out_migration`, `birth_rate`), `age` (% of population
#'     in 5-year age bins), `u5` (% of under-5 population in 6-month age
#'     bins), `death_overall` (per 10,000 per day) and `death_age` (per 10,000
#'     per day by 5-year age bin).}
#' }
#'
#' `phr_get_wash_mapping()` returns a mapping with the same columns as
#' [phr_get_livelihoods_mapping()] whose categories are given by
#' `phr_wash_category_choices()`.
#'
#' @param session Shiny session object.
#' @param demographics A list as returned by `phr_get_demographics()`.
#' @param mapping A data frame with at least `variable` and `category`.
#' @return `phr_get_demographics()` and `phr_set_demographics()` a
#'   demographics list; `phr_get_wash_mapping()` and `phr_set_wash_mapping()`
#'   a mapping data frame; `phr_wash_category_choices()` a character vector.
#' @name phr_context_settings
NULL

# Row keys / labels of the demographics tables.
#' @noRd
phr_demographics_rows <- function() {
  age <- c(paste0(seq(0, 95, 5), "-", seq(4, 99, 5), " years"), "100+ years")
  u5 <- paste0(seq(0, 54, 6), "-", seq(5, 59, 6), " months")
  list(
    sex = c(sex_male = "Male (%)", sex_female = "Female (%)"),
    scalars = c(
      in_migration = "In-migration (per 1000 per month)",
      out_migration = "Out-migration (per 1000 per month)",
      birth_rate = "Birth rate (per 1000 per year)"
    ),
    age = age,
    u5 = u5,
    death_overall = c(death_rate = "Death rate (per 10,000 per day)"),
    death_age = age
  )
}

#' @noRd
phr_demographics_columns <- function(demographics) {
  if (identical(demographics$scope, "strata") && length(demographics$strata)) {
    demographics$strata
  } else {
    "Overall"
  }
}

#' @noRd
phr_demographics_blank_table <- function(n, cols) {
  as.data.frame(
    stats::setNames(rep(list(rep(NA_real_, n)), length(cols)), cols),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

# Make every table carry exactly the columns "Overall" + strata, keeping the
# values of columns that already exist.
#' @noRd
phr_demographics_resize <- function(demographics) {
  cols <- unique(c("Overall", demographics$strata))
  rows <- phr_demographics_rows()
  for (nm in names(rows)) {
    old <- demographics$tables[[nm]]
    new <- phr_demographics_blank_table(length(rows[[nm]]), cols)
    if (is.data.frame(old) && nrow(old) == nrow(new)) {
      keep <- intersect(cols, names(old))
      for (cl in keep) new[[cl]] <- suppressWarnings(as.numeric(old[[cl]]))
    }
    demographics$tables[[nm]] <- new
  }
  demographics
}

#' @rdname phr_context_settings
#' @export
phr_demographics_default <- function() {
  phr_demographics_resize(list(
    scope = "overall", strata = character(0), death_mode = "overall", tables = list()
  ))
}

# Parse "a, b; c" into unique, trimmed stratum names.
#' @noRd
phr_parse_strata <- function(x) {
  x <- trimws(unlist(strsplit(x %||% "", "[,;\n]")))
  unique(x[nzchar(x) & x != "Overall"])
}

#' @rdname phr_context_settings
#' @export
phr_get_demographics <- function(session = shiny::getDefaultReactiveDomain()) {
  phr_session <- phr_get_session(session)
  tryCatch(phr_session$version_signal()(), error = function(e) NULL)
  stored <- phr_session$get_context_setting("demographics")
  if (!is.list(stored)) return(phr_demographics_default())
  out <- phr_demographics_default()
  out$scope <- if (identical(stored$scope, "strata")) "strata" else "overall"
  out$strata <- as.character(stored$strata %||% character(0))
  out$death_mode <- if (identical(stored$death_mode, "age")) "age" else "overall"
  out$tables <- stored$tables
  phr_demographics_resize(out)
}

#' @rdname phr_context_settings
#' @export
phr_set_demographics <- function(demographics,
                                 session = shiny::getDefaultReactiveDomain()) {
  stopifnot(is.list(demographics), is.list(demographics$tables))
  demographics <- phr_demographics_resize(demographics)
  problems <- phr_demographics_problems(demographics)
  if (length(problems)) stop(paste(problems, collapse = " "), call. = FALSE)
  phr_get_session(session)$set_context_setting("demographics", demographics)
  phr_set_unsaved_changes(TRUE, session)
  invisible(demographics)
}

# Percent distributions must sum to 100 (+/- 0.5) when any value is entered;
# rates must not be negative.
#' @noRd
phr_demographics_problems <- function(demographics) {
  problems <- character(0)
  cols <- phr_demographics_columns(demographics)
  tb <- demographics$tables
  for (cl in cols) {
    for (nm in c("sex", "age", "u5")) {
      v <- tb[[nm]][[cl]]
      if (any(!is.na(v)) && abs(sum(v, na.rm = TRUE) - 100) > 0.5) {
        problems <- c(problems, sprintf(
          "'%s': the %s distribution must sum to 100 (currently %s).", cl,
          switch(nm, sex = "sex", age = "5-year age", "under-5 age"),
          format(round(sum(v, na.rm = TRUE), 2))))
      }
      if (any(v > 100, na.rm = TRUE)) {
        problems <- c(problems, sprintf("'%s': percentages cannot exceed 100.", cl))
      }
    }
    for (nm in names(tb)) {
      if (any(tb[[nm]][[cl]] < 0, na.rm = TRUE)) {
        problems <- c(problems, sprintf("'%s': values cannot be negative.", cl))
        break
      }
    }
  }
  unique(problems)
}

#' @rdname phr_context_settings
#' @export
phr_wash_category_choices <- function() {
  c("Improved water source", "Unimproved water source",
    "Improved sanitation facility", "Unimproved sanitation facility")
}

#' @rdname phr_context_settings
#' @export
phr_default_wash_mapping <- function() phr_livelihoods_normalize(NULL)

#' @rdname phr_context_settings
#' @export
phr_get_wash_mapping <- function(session = shiny::getDefaultReactiveDomain()) {
  phr_session <- phr_get_session(session)
  tryCatch(phr_session$version_signal()(), error = function(e) NULL)
  mapping <- phr_session$get_context_setting("wash_mapping")
  if (is.null(mapping)) phr_default_wash_mapping() else phr_livelihoods_normalize(mapping)
}

#' @rdname phr_context_settings
#' @export
phr_set_wash_mapping <- function(mapping,
                                 session = shiny::getDefaultReactiveDomain()) {
  stopifnot(is.data.frame(mapping), "variable" %in% names(mapping),
            "category" %in% names(mapping))
  mapping <- phr_livelihoods_normalize(mapping)
  if (anyNA(mapping$variable)) {
    stop("Every WASH mapping row needs a variable.", call. = FALSE)
  }
  bad <- setdiff(unique(mapping$category), phr_wash_category_choices())
  if (length(bad)) {
    stop("Invalid WASH categor", if (length(bad) > 1) "ies: " else "y: ",
         paste(bad, collapse = ", "), call. = FALSE)
  }
  phr_get_session(session)$set_context_setting("wash_mapping", mapping)
  phr_set_unsaved_changes(TRUE, session)
  invisible(mapping)
}
