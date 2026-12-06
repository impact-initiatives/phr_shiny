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
