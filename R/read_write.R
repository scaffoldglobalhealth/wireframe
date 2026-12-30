#' Read or write a data dictionary
#'
#' Facade functions that dispatch to format-specific adapters under the hood.
#' Supported formats in this release are `"odk"` (ODK XLSForm `.xlsx`),
#' `"csv"` (flat dictionary CSV), and `"xlsx"` (two-sheet `variables` /
#' `choices` workbook). When `format = NULL`, the format is auto-detected from
#' the file extension and (for `.xlsx`) sheet names.
#'
#' @param path File path to read from or write to.
#' @param format Optional character format override (`"odk"`, `"csv"`, or
#'   `"xlsx"`). Auto-detected when `NULL`.
#' @param ... Additional arguments passed to the format adapter (e.g.
#'   `clean = FALSE` for `read_dict()`, or `form_title` / `form_id` for ODK
#'   `write_dict()`).
#'
#' @return `read_dict()` returns a canonical `<wireframe_dict>`. `write_dict()`
#'   returns `path` invisibly.
#' @export
read_dict <- function(path, format = NULL, ...) {
  if (!is.character(path) || length(path) != 1L || !nzchar(path)) {
    stop("`path` must be a non-empty file path string.", call. = FALSE)
  }
  if (!file.exists(path)) {
    stop(sprintf("File not found: %s", path), call. = FALSE)
  }
  dots <- list(...)
  fmt <- if (is.null(format)) {
    detect_dict_format(path, for_write = FALSE, sheet = dots[["sheet"]])
  } else {
    tolower(format)
  }

  switch(fmt,
    odk = read_dict_odk(path, ...),
    csv = read_dict_csv(path, ...),
    xlsx = read_dict_xlsx(path, ...),
    yaml = ,
    datadict = stop("Format 'datadict' (data-dict.yaml) is not yet implemented (planned Phase 3).", call. = FALSE),
    redcap = stop("Format 'redcap' is not yet implemented (planned Phase 3).", call. = FALSE),
    dhis2 = stop("Format 'dhis2' is not yet implemented (planned Phase 3).", call. = FALSE),
    stop(sprintf("Unsupported dictionary format: '%s'.", fmt), call. = FALSE)
  )
}

#' @rdname read_dict
#' @param dict A `<wireframe_dict>` object.
#' @export
write_dict <- function(dict, path, format = NULL, ...) {
  validate_dict(dict, error = TRUE)
  if (!is.character(path) || length(path) != 1L || !nzchar(path)) {
    stop("`path` must be a non-empty file path string.", call. = FALSE)
  }
  fmt <- if (is.null(format)) detect_dict_format(path, for_write = TRUE, dict = dict) else tolower(format)

  switch(fmt,
    odk = write_dict_odk(dict, path, ...),
    csv = write_dict_csv(dict, path, ...),
    xlsx = write_dict_xlsx(dict, path, ...),
    yaml = ,
    datadict = stop("Format 'datadict' (data-dict.yaml) is not yet implemented (planned Phase 3).", call. = FALSE),
    redcap = stop("Format 'redcap' is not yet implemented (planned Phase 3).", call. = FALSE),
    dhis2 = stop("Format 'dhis2' is not yet implemented (planned Phase 3).", call. = FALSE),
    stop(sprintf("Unsupported dictionary format: '%s'.", fmt), call. = FALSE)
  )
  invisible(path)
}

detect_dict_format <- function(path, for_write = FALSE, dict = NULL, sheet = NULL) {
  ext <- tolower(tools::file_ext(path))
  if (ext == "csv") return("csv")
  if (ext %in% c("yaml", "yml")) return("datadict")
  if (ext == "xls" && for_write) {
    stop("Writing legacy '.xls' files is not supported. Use '.xlsx' instead.", call. = FALSE)
  }
  if (ext %in% c("xlsx", "xls")) {
    if (for_write) {
      src <- if (!is.null(dict)) dict_meta(dict)$source_format else NULL
      if (identical(src, "xlsx")) return("xlsx")
      return("odk")
    }
    require_pkg("readxl", "to inspect Excel dictionary sheets")
    sheets <- tolower(readxl::excel_sheets(path))
    if (!is.null(sheet) &&
        tolower(sheet) %in% sheets &&
        paste0(tolower(sheet), "_options") %in% sheets) {
      return("odk")
    }
    if ("survey" %in% sheets) return("odk")
    if (all(c("variables", "choices") %in% sheets)) return("xlsx")
    return("xlsx")
  }
  stop(
    sprintf("Could not detect dictionary format from extension '.%s'. Please pass `format =` explicitly.", ext),
    call. = FALSE
  )
}
