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
#' `read_dict()` reads a data dictionary from a file (or from a data frame or
#' list for tabular dictionaries) and returns a standardised
#' \code{<wireframe_dict>} object. `write_dict()` saves a \code{<wireframe_dict>} in one
#' of the supported formats.
#'
#' Supported formats:
#'
#' - `"odk"`: ODK XLSForm (`.xlsx`)
#' - `"tabular"`: flat CSV or two-sheet XLSX with `variables` and `choices`
#'   sheets (or a data frame / named list when reading)
#' - `"datadict_yaml"`: `data-dict.yaml` (requires `{yaml}`)
#' - `"redcap"`: 18-column REDCap CSV or XLSX data dictionary
#' - `"dhis2"`: DHIS2 metadata JSON or `OptionCodes` XLSX
#' - `"godata"`: WHO Go.Data outbreak template JSON
#' - `"cdisc"`: CDISC Define-XML 1.0, 2.0, or 2.1
#'
#' @param path File path to read from or write to. When reading with
#'   `format = "tabular"`, this can also be a data frame (one row per variable
#'   and option) or a named list with `variables` and `choices` data frames.
#' @param format Format of the dictionary: `"odk"`, `"tabular"`,
#'   `"datadict_yaml"`, `"redcap"`, `"dhis2"`, `"godata"`, or `"cdisc"`.
#' @param dict A \code{<wireframe_dict>} object.
#' @param ... Extra arguments for a specific format. See "Format-specific
#'   arguments".
#'
#' @details
#' Extra arguments in `...` depend on `format`.
#'
#' **Reading**
#'
#' - `clean = FALSE`: standardise variable and table names to lower snake_case
#'   (where applicable). Works with `"odk"`, `"datadict_yaml"`, `"redcap"`,
#'   `"dhis2"`, `"godata"`, and `"cdisc"`. Not used by `"tabular"`.
#' - `sheet`: choose a worksheet. For `"odk"`, use the name of the survey sheet
#'   in a multi-form workbook; the choices sheet is \code{<sheet>_options} (or
#'   `"choices"`) and the settings sheet is \code{<sheet>_settings} (or
#'   `"settings"`). For `"redcap"`, use the Excel sheet number or name (default
#'   `1L`). For `"dhis2"`, use the name of the data element sheet in an XLSX
#'   workbook (default: the first sheet that is not `"OptionCodes"`).
#'   `"tabular"` looks for `variables` and `choices` sheets automatically.
#'
#' **Writing**
#'
#' - `form_title`, `form_id`: for `"odk"`, override the form title and ID from
#'   the dictionary metadata.
#' - `sheet = "dictionary"`: for `"redcap"` XLSX output, the name of the
#'   worksheet to write.
#'
#' @return `read_dict()` returns a \code{<wireframe_dict>}. `write_dict()` returns
#'   `path` invisibly.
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
