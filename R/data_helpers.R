# Helpers shared by the data modules (import, standardization, cleaning, quality)
# and by any app module that browses Data objects, nested results or logs.

#' Stages ("raw", "standardized", "clean") for which the Data object holds a
#' non-empty data frame.
#' @noRd
#' @noRd
#' @export
phr_available_stages <- function(obj) {
  if (is.null(obj)) return(character(0))
  fields <- c(raw = "..raw_data", standardized = "..standardized_data", clean = "..clean_data")
  keep <- vapply(fields, function(f) {
    x <- tryCatch(obj$get(field = f), error = function(e) NULL)
    is.data.frame(x) && nrow(x) > 0
  }, logical(1))
  names(fields)[keep]
}

#' Resolve an exported phr data class generator, with a clear error if the
#' installed phr build lacks it.
#' @noRd
#' @noRd
#' @export
phr_get_class <- function(name) {
  if (!name %in% getNamespaceExports("phr")) {
    stop("phr does not provide the data class '", name, "'. Update the phr package.", call. = FALSE)
  }
  getExportedValue("phr", name)
}

#' Read every sheet of an Excel workbook, or the single table of a CSV.
#' @return Named list of data frames (empty sheets dropped).
#' @noRd
#' @noRd
#' @export
phr_read_import_file <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  out <- if (ext %in% c("xlsx", "xlsm", "xls")) {
    sheets <- readxl::excel_sheets(path)
    res <- lapply(sheets, function(s) {
      as.data.frame(readxl::read_excel(path, sheet = s, .name_repair = "unique"),
                    stringsAsFactors = FALSE, check.names = FALSE)
    })
    stats::setNames(res, sheets)
  } else if (ext %in% c("csv", "txt")) {
    df <- utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE,
                          fileEncoding = "UTF-8-BOM", na.strings = c("", "NA"))
    stats::setNames(list(df), tools::file_path_sans_ext(name))
  } else {
    stop("Unsupported file type: .", ext)
  }
  out[vapply(out, function(d) ncol(d) > 0L, logical(1))]
}

# First column matching one of `patterns` (case-insensitive, in priority order).
#' @noRd
#' @export
phr_guess_column <- function(cols, patterns) {
  hit <- match(tolower(patterns), tolower(cols))
  hit <- hit[!is.na(hit)]
  if (length(hit)) cols[hit[1]] else NULL
}

# Table of a Data object at the given stage (raw = as imported).
#' @noRd
#' @export
phr_dataset_frame <- function(obj, stage = "raw") {
  df <- obj$get_data(stage)
  if (is.null(df)) NULL else as.data.frame(df)
}

# Make every column safe for display in rhandsontable.
#' @noRd
#' @export
phr_display_frame <- function(df) {
  df[] <- lapply(df, function(x) {
    if (inherits(x, c("POSIXct", "POSIXlt", "Date"))) format(x)
    else if (is.numeric(x) || is.logical(x) || is.character(x)) x
    else as.character(x)
  })
  df
}

# A node of a nested result structure that can be navigated into: a plain,
# non-empty list (data frames and classed objects such as ggplot or flextable
# are leaves).
#' @noRd
#' @export
phr_is_container <- function(x) {
  is.list(x) && !is.data.frame(x) && is.null(attr(x, "class")) && length(x) > 0L
}

# Chain of dropdowns, one per nesting level, that walks down a nested list.
# Returns the dropdown UI and the leaf the current selections point at.
#' @noRd
#' @export
phr_nested_nav <- function(ns, prefix, x, input) {
  ui <- list()
  node <- x
  level <- 0L
  while (phr_is_container(node)) {
    level <- level + 1L
    nms <- names(node)
    if (is.null(nms)) nms <- rep("", length(node))
    nms[!nzchar(nms)] <- as.character(seq_along(node))[!nzchar(nms)]
    id <- paste0(prefix, "_", level)
    cur <- input[[id]]
    if (is.null(cur) || !cur %in% nms) cur <- nms[1]
    labels <- gsub("_", " ", nms, fixed = TRUE)
    ui[[level]] <- shiny::div(
      style = "min-width:170px; flex:1;",
      shiny::selectInput(ns(id), NULL, choices = stats::setNames(nms, labels),
                         selected = cur, width = "100%")
    )
    node <- node[[match(cur, nms)]]
  }
  list(
    ui = shiny::div(style = "display:flex; gap:8px; flex-wrap:wrap;", ui),
    leaf = node
  )
}

#' @noRd
#' @export
phr_print_leaf <- function(x, max_lines = 300L) {
  out <- tryCatch(utils::capture.output(print(x)), error = function(e) conditionMessage(e))
  shiny::tags$pre(style = "max-height:520px; overflow:auto;",
                  paste(utils::head(out, max_lines), collapse = "\n"))
}

# Recursively list the leaf items (non-plain-list objects) of a nested list
#' @noRd
#' @export
phr_flatten_items <- function(x, path = character()) {
  if (is.null(x)) return(list())
  is_container <- is.list(x) && !is.data.frame(x) && is.null(attr(x, "class"))
  if (!is_container) return(stats::setNames(list(x), paste(path, collapse = "/")))
  out <- list()
  nms <- names(x) %||% as.character(seq_along(x))
  for (i in seq_along(x)) out <- c(out, phr_flatten_items(x[[i]], c(path, nms[i])))
  out
}

# Underlying data frame of a flextable (or the data frame itself)
#' @noRd
#' @export
phr_flextable_df <- function(x) {
  if (inherits(x, "flextable")) as.data.frame(x$body$dataset, check.names = FALSE) else x
}

# Client-side column sorting for tables rendered inside `.phr-sortable`
# (click a header cell to sort, click again to reverse).
#' @noRd
#' @export
phr_table_sort_js <- "
(function() {
  if (window.phrSortInit) return; window.phrSortInit = true;
  var num = function(s) {
    var v = parseFloat(String(s).replace(/[,%\\s]/g, ''));
    return isNaN(v) ? null : v;
  };
  document.addEventListener('click', function(e) {
    var th = e.target.closest ? e.target.closest('.phr-sortable thead th') : null;
    if (!th) return;
    var table = th.closest('table'), row = th.parentNode;
    var heads = table.querySelectorAll('thead tr');
    if (row !== heads[heads.length - 1]) return;
    var idx = Array.prototype.indexOf.call(row.children, th);
    var dir = th.classList.contains('phr-asc') ? -1 : 1;
    Array.prototype.forEach.call(row.children, function(c) { c.classList.remove('phr-asc', 'phr-desc'); });
    th.classList.add(dir === 1 ? 'phr-asc' : 'phr-desc');
    var body = table.querySelector('tbody');
    var rows = Array.prototype.slice.call(body.querySelectorAll('tr'));
    rows.sort(function(a, b) {
      var x = (a.children[idx] || {}).textContent || '', y = (b.children[idx] || {}).textContent || '';
      var nx = num(x), ny = num(y);
      if (nx !== null && ny !== null) return (nx - ny) * dir;
      if (nx !== null) return -1;
      if (ny !== null) return 1;
      return x.localeCompare(y, undefined, {numeric: true}) * dir;
    });
    rows.forEach(function(r) { body.appendChild(r); });
  });
})();
"

# Render a data frame or flextable as scrollable, column-sortable read-only HTML
#' @noRd
#' @export
phr_table_html <- function(x) {
  if (is.data.frame(x)) x <- flextable::flextable(utils::head(phr_display_frame(as.data.frame(x)), 2000L))
  if (inherits(x, "flextable")) {
    shiny::div(class = "phr-sortable", style = "overflow:auto; max-height:520px;", flextable::htmltools_value(x))
  } else {
    shiny::div(class = "text-muted", "This item cannot be displayed as a table.")
  }
}

#' @noRd
#' @noRd
#' @export
phr_log_get <- function(lg, field) {
  for (f in c(paste0("..", field), field)) {
    v <- tryCatch(lg$get(f), error = function(e) NULL)
    if (!is.null(v)) return(v)
  }
  NULL
}

#' @noRd
#' @export
phr_log_set <- function(lg, field, value) {
  err <- NULL
  for (f in c(paste0("..", field), field)) {
    r <- tryCatch({ lg$set(f, value); TRUE }, error = function(e) { err <<- e; FALSE })
    if (isTRUE(r)) return(NULL)
  }
  err
}

#' Status of one log of a Data object: "red" not generated, "yellow" generated
#' but not marked complete, "green" marked complete.
#' @noRd
#' @noRd
#' @export
phr_log_status <- function(obj, kind = c("cleaning", "deletion")) {
  kind <- match.arg(kind)
  lg <- tryCatch(obj$get(field = paste0("..", kind, "_log")), error = function(e) NULL)
  if (is.null(lg)) return("red")
  md <- phr_log_get(lg, "metadata")
  if (is.list(md) && isTRUE(md$complete)) return("green")
  df <- phr_log_get(lg, "log_df")
  if (is.data.frame(df) && nrow(df) > 0L) "yellow" else "red"
}
