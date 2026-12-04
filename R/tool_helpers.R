#' Tool data helpers
#'
#' Helpers for reading and editing the data of a [phr::Tool]-like object (survey,
#' choices, per-tool fields) and for building editable tables.
#'
#' @name phr_tool_helpers
#' @param tool A tool object exposing get()/set() on ..-prefixed fields.
#' @param field,list_name,qname,code Field, choice-list, question names.
#' @param df,sv A data frame (choices or survey).
#' @param extra_cols,n,readonly,height,renderer,dropdowns,keep,after Helper-specific options.
#' @return Helper-specific; see the function names.
NULL

#' @rdname phr_tool_helpers
#' @export
phr_tool_field <- function(tool, field) {
  if (is.null(tool)) return(NULL)
  if (!startsWith(field, "..")) field <- paste0("..", field)
  tryCatch(tool$get(field = field), error = function(e) NULL)
}

#' @rdname phr_tool_helpers
#' @export
phr_blank_to_na <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  df[] <- lapply(df, function(x) {
    x <- as.character(x)
    x[!nzchar(trimws(x))] <- NA_character_
    x
  })
  df
}

#' @rdname phr_tool_helpers
#' @export
phr_tool_languages <- function(tool) {
  sv <- phr_tool_field(tool, "revised_survey")
  if (!is.data.frame(sv) || !ncol(sv)) sv <- phr_tool_field(tool, "survey")
  sub("^label::", "", grep("^label::", names(sv), value = TRUE))
}

#' @rdname phr_tool_helpers
#' @export
phr_tool_choices <- function(tool) {
  ch <- phr_tool_field(tool, "revised_choices")
  if (!is.data.frame(ch) || !nrow(ch)) ch <- phr_tool_field(tool, "choices")
  ch
}

# Choice list as an editable data frame (name + label::<language> columns).
#' @rdname phr_tool_helpers
#' @export
phr_choice_list_df <- function(tool, list_name, extra_cols = character(0)) {
  cols <- c("name", paste0("label::", phr_tool_languages(tool)), extra_cols)
  ch <- phr_tool_choices(tool)
  df <- NULL
  if (is.data.frame(ch) && "list_name" %in% names(ch)) {
    df <- ch[ch$list_name %in% list_name, intersect(cols, names(ch)), drop = FALSE]
  }
  if (is.null(df) || !nrow(df)) {
    df <- as.data.frame(
      stats::setNames(rep(list(NA_character_), length(cols)), cols),
      stringsAsFactors = FALSE, check.names = FALSE
    )[0, , drop = FALSE]
  }
  for (cl in setdiff(cols, names(df))) df[[cl]] <- rep(NA_character_, nrow(df))
  df <- df[, cols, drop = FALSE]
  df[] <- lapply(df, as.character)
  rownames(df) <- NULL
  df
}

#' @rdname phr_tool_helpers
#' @export
phr_blank_rows <- function(df, n = 10L) {
  if (n <= 0L) return(df)
  add <- as.data.frame(
    stats::setNames(rep(list(rep(NA_character_, n)), ncol(df)), names(df)),
    stringsAsFactors = FALSE, check.names = FALSE
  )
  rbind(df, add)
}

#' @rdname phr_tool_helpers
#' @export
phr_drop_empty_rows <- function(df) {
  df <- phr_blank_to_na(df)
  keep <- rowSums(!is.na(df)) > 0
  out <- df[keep, , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Returns NULL on success, or a message describing why the list was rejected.
#' @rdname phr_tool_helpers
#' @export
phr_save_choice_list <- function(tool, list_name, df) {
  df <- phr_blank_to_na(df)
  df <- phr_drop_empty_rows(df)
  df <- df[!is.na(df$name), , drop = FALSE]
  if (anyDuplicated(df$name)) {
    return(paste0("List '", list_name, "' has duplicated names: ",
                  paste(unique(df$name[duplicated(df$name)]), collapse = ", ")))
  }
  ch <- phr_tool_choices(tool)
  code <- NA
  if (is.data.frame(ch) && all(c("list_name", "indicator_code") %in% names(ch))) {
    prev <- ch$indicator_code[ch$list_name %in% list_name & !is.na(ch$indicator_code)]
    if (length(prev)) code <- prev[[1]]
  }
  if (is.na(code)) code <- 10000
  df$indicator_code <- code
  tool$update_choice_list(list_name = list_name, new_choices = df)
  NULL
}

#' @rdname phr_tool_helpers
#' @export
phr_survey_rows <- function(tool, qname) {
  sv <- phr_tool_field(tool, "revised_survey")
  list(survey = sv, idx = which(sv$name %in% qname))
}

# Survey rows that use a choice list (select_one/select_multiple <list>), or
# that are named after it.
#' @rdname phr_tool_helpers
#' @export
phr_list_question_idx <- function(sv, list_name) {
  if (!is.data.frame(sv) || !all(c("name", "type") %in% names(sv))) return(integer(0))
  uses <- grepl(paste0("^select_(one|multiple)\\s+", list_name, "(\\s|$)"), sv$type)
  which(uses | sv$name %in% list_name)
}

#' @rdname phr_tool_helpers
#' @export
phr_core_question_df <- function(tool, list_name) {
  sv <- phr_tool_field(tool, "revised_survey")
  idx <- phr_list_question_idx(sv, list_name)
  cols <- intersect(c("name", "type", grep("^label::", names(sv), value = TRUE)), names(sv))
  out <- sv[idx, cols, drop = FALSE]
  out[] <- lapply(out, as.character)
  rownames(out) <- NULL
  out
}

# Adds the list's question to the survey when missing, removes it when the
# list is dropped. Returns a short description of what changed (or NULL).
#' @rdname phr_tool_helpers
#' @export
phr_sync_core_question <- function(tool, list_name, keep, after = NULL) {
  sv <- phr_tool_field(tool, "revised_survey")
  idx <- phr_list_question_idx(sv, list_name)
  priv <- tool$.__enclos_env__$private
  if (is.null(priv)) stop("Cannot access the tool's question helpers.")
  if (keep && !length(idx)) {
    new_row <- data.frame(name = list_name, type = paste("select_one", list_name), stringsAsFactors = FALSE)
    for (cl in grep("^label::", names(sv), value = TRUE)) new_row[[cl]] <- list_name
    if ("required" %in% names(sv)) new_row$required <- "yes"
    if (!is.null(after) && !after %in% sv$name) after <- NULL
    priv$.add_question(new_row, after = after)
    return(paste("added", list_name))
  }
  if (!keep && length(idx)) {
    for (nm in unique(sv$name[idx])) priv$.remove_question(nm)
    return(paste("removed", list_name))
  }
  NULL
}

#' @rdname phr_tool_helpers
#' @export
phr_hot <- function(df, readonly = character(0), height = 260, renderer = NULL,
                      dropdowns = list()) {
  if (!nrow(df)) {
    df[1, ] <- NA_character_
  }
  h <- rhandsontable::rhandsontable(
    df, stretchH = "all", rowHeaders = NULL, height = height, useTypes = FALSE
  )
  for (cl in names(df)) {
    ro <- cl %in% readonly
    if (cl %in% names(dropdowns)) {
      h <- rhandsontable::hot_col(h, cl, type = "dropdown", source = dropdowns[[cl]], strict = FALSE)
    } else if (ro || !is.null(renderer)) {
      h <- if (is.null(renderer)) {
        rhandsontable::hot_col(h, cl, readOnly = ro)
      } else {
        rhandsontable::hot_col(h, cl, readOnly = ro, renderer = renderer)
      }
    }
    if (ro && cl %in% names(dropdowns)) h <- rhandsontable::hot_col(h, cl, readOnly = TRUE)
  }
  h
}

