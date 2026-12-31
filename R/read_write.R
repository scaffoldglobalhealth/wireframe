WIREFRAME_FORMATS <- c(
  "odk", "tabular", "datadict_yaml", "redcap", "dhis2", "godata", "cdisc"
)

validate_dict_format <- function(format) {
  if (missing(format) || is.null(format) || !is.character(format) ||
      length(format) != 1L || is.na(format) || !nzchar(trimws(format))) {
    stop(
      "`format` must be a single non-empty string. Supported formats: ",
      "'odk', 'tabular', 'datadict_yaml', 'redcap', 'dhis2', 'godata', 'cdisc'.",
      call. = FALSE
    )
  }
  tolower(trimws(format))
}

#' Read or write a data dictionary
#'
#' Facade functions that dispatch to format-specific adapters under the hood.
#' Supported formats are `"odk"` (ODK XLSForm `.xlsx`), `"tabular"` (CSV flat
#' dictionary or two-sheet XLSX `variables` / `choices` workbook; `read_dict()`
#' also accepts an in-memory flat data frame or named list with `variables` and
#' `choices` data frames), `"datadict_yaml"` (`tidyverse/data-dict`
#' `data-dict.yaml`), `"redcap"` (18-column REDCap CSV or XLSX), `"dhis2"`
#' (DHIS2 metadata JSON or `OptionCodes` XLSX), `"godata"` (WHO Go.Data
#' outbreak template JSON), and `"cdisc"` (CDISC Define-XML 1.0/2.0/2.1).
#'
#' @param path File path to read from or write to. For `read_dict()` with
#'   `format = "tabular"`, `path` may also be a data frame (flat
#'   variables+options layout) or a named list of `variables` and `choices`
#'   data frames.
#' @param format Character string specifying the dictionary format (`"odk"`,
#'   `"tabular"`, `"datadict_yaml"`, `"redcap"`, `"dhis2"`, `"godata"`, or
#'   `"cdisc"`).
#' @param ... Additional arguments passed to the format adapter (e.g.
#'   `clean = FALSE` for `read_dict()`, `sheet` for multi-form ODK or DHIS2
#'   XLSX workbooks, or `form_title` / `form_id` for ODK `write_dict()`).
#'
#' @return `read_dict()` returns a canonical `<wireframe_dict>`. `write_dict()`
#'   returns `path` invisibly.
#' @export
read_dict <- function(path, format, ...) {
  fmt <- validate_dict_format(format)
  if (is.character(path)) {
    if (length(path) != 1L || is.na(path) || !nzchar(path)) {
      stop("`path` must be a non-empty file path string.", call. = FALSE)
    }
    if (!file.exists(path)) {
      stop(sprintf("File not found: %s", path), call. = FALSE)
    }
  } else if (is.data.frame(path) || is.list(path)) {
    if (fmt != "tabular") {
      stop("In-memory data frames or lists are only supported with `format = \"tabular\"`.", call. = FALSE)
    }
  } else {
    stop("`path` must be a non-empty file path string, or a data frame/list for `format = \"tabular\"`.", call. = FALSE)
  }

  switch(fmt,
    odk = read_dict_odk(path, ...),
    tabular = read_dict_tabular(path, ...),
    datadict_yaml = read_dict_datadict_yaml(path, ...),
    redcap = read_dict_redcap(path, ...),
    dhis2 = read_dict_dhis2(path, ...),
    godata = read_dict_godata(path, ...),
    cdisc = read_dict_cdisc(path, ...),
    stop(sprintf("Unsupported dictionary format: '%s'.", fmt), call. = FALSE)
  )
}

#' @rdname read_dict
#' @param dict A `<wireframe_dict>` object.
#' @export
write_dict <- function(dict, path, format, ...) {
  validate_dict(dict, error = TRUE)
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("`path` must be a non-empty file path string.", call. = FALSE)
  }
  fmt <- validate_dict_format(format)
  if (tolower(tools::file_ext(path)) == "xls") {
    stop("Writing legacy '.xls' files is not supported. Use '.xlsx' instead.", call. = FALSE)
  }

  switch(fmt,
    odk = write_dict_odk(dict, path, ...),
    tabular = write_dict_tabular(dict, path, ...),
    datadict_yaml = write_dict_datadict_yaml(dict, path, ...),
    redcap = write_dict_redcap(dict, path, ...),
    dhis2 = write_dict_dhis2(dict, path, ...),
    godata = write_dict_godata(dict, path, ...),
    cdisc = write_dict_cdisc(dict, path, ...),
    stop(sprintf("Unsupported dictionary format: '%s'.", fmt), call. = FALSE)
  )
  invisible(path)
}
