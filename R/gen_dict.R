#' Create a dictionary from a data frame
#'
#' Creates a \code{<wireframe_dict>} from an existing data frame, or from a
#' named list of data frames for multi-table data. Labels from `{haven}` and
#' `{labelled}` are read directly, even if those packages are not installed.
#'
#' Bounds, `relevant` skip logic, and `constraint` rules are not added
#' automatically. Use [suggest_restrictions()] to review suggestions and
#' [apply_restrictions()] to add selected rules.
#'
#' @param x A data frame, or a named list of data frames (each element becomes
#'   a table in the dictionary).
#' @param max_choices Integer; maximum number of unique non-missing values for
#'   a character column to be treated as `"select_one"` rather than `"text"`.
#'   Character columns where every value is unique (with 5 or more values) are
#'   always treated as `"text"`. Defaults to `20L`.
#' @param id_cols Character vector of column names to treat as identifiers
#'   (`type = "text"`, `unique = TRUE`).
#' @param clean Logical; if `TRUE`, convert variable names to unique lower
#'   snake_case. Option codes are kept as they are so they still match the
#'   values in the data. Defaults to `FALSE`.
#' @param path Optional file path. If supplied, the dictionary is written with
#'   [write_dict()] and returned invisibly.
#' @param format Dictionary format to use with [write_dict()] when `path` is
#'   supplied.
#' @param ... Additional arguments passed to [write_dict()].
#'
#' @return A \code{<wireframe_dict>}. When `path` is supplied, the dictionary is
#'   returned invisibly after writing.
#' @export
gen_dict <- function(x,
                     max_choices = 20L,
                     id_cols = NULL,
                     clean = FALSE,
                     path = NULL,
                     format = NULL,
                     ...) {
  if (is.data.frame(x)) {
    tables <- list(main = x)
  } else if (is.list(x) && length(x) > 0L && all(vapply(x, is.data.frame, logical(1)))) {
    tbl_names <- names(x)
    if (is.null(tbl_names) || any(is_blank(tbl_names))) {
      stop("When `x` is a list of data frames, every element must be named.", call. = FALSE)
    }
    tables <- x
  } else {
    stop("`x` must be a data frame or a named list of data frames.", call. = FALSE)
  }

  rows <- list()
  for (tbl_nm in names(tables)) {
    tbl_df <- tables[[tbl_nm]]
    raw_names <- names(tbl_df)
    col_names <- if (clean) make.unique(clean_snake(raw_names), sep = "_") else raw_names

    types <- character(length(col_names))
    choice_lists <- rep(NA_character_, length(col_names))
    opt_list <- vector("list", length(col_names))
    labels <- character(length(col_names))
    uniques <- rep(NA, length(col_names))

    for (i in seq_along(col_names)) {
      col <- tbl_df[[i]]
      cn <- col_names[i]
      raw_cn <- raw_names[i]
      is_id <- !is.null(id_cols) && (raw_cn %in% id_cols || cn %in% id_cols)

      # Variable label from haven/labelled attribute if present
      vl <- attr(col, "label", exact = TRUE)
      labels[i] <- if (!is.null(vl) && length(vl) == 1L && !is.na(vl) && nzchar(as.character(vl))) {
        as.character(vl)
      } else {
        cn
      }

      val_lbl <- attr(col, "labels", exact = TRUE)
      na_vals <- attr(col, "na_values", exact = TRUE)
      # If a numeric haven_labelled vector only labels sentinel missing values,
      # treat it as continuous numeric rather than select_one.
      only_na_labels <- !is.null(val_lbl) && length(val_lbl) > 0L &&
        !is.null(na_vals) && is.numeric(col) &&
        all(unname(val_lbl) %in% na_vals)

      if (is_id) {
        types[i] <- "text"
        uniques[i] <- TRUE
        opt_list[[i]] <- empty_options()
      } else if (inherits(col, "Date")) {
        types[i] <- "date"
        opt_list[[i]] <- empty_options()
      } else if (inherits(col, c("POSIXct", "POSIXlt"))) {
        types[i] <- "datetime"
        opt_list[[i]] <- empty_options()
      } else if (is.logical(col)) {
        types[i] <- "boolean"
        opt_list[[i]] <- empty_options()
      } else if (!is.null(val_lbl) && length(val_lbl) > 0L && !only_na_labels) {
        types[i] <- "select_one"
        choice_lists[i] <- cn
        raw_vals <- unname(val_lbl)
        # Skip haven tagged NAs / NA codes so option_code stays non-NA
        keep_lbl <- !is.na(raw_vals)
        raw_vals <- raw_vals[keep_lbl]
        lbls <- names(val_lbl)
        if (is.null(lbls)) lbls <- as.character(raw_vals) else lbls <- lbls[keep_lbl]
        codes <- as.character(raw_vals)
        is_miss <- if (!is.null(na_vals)) raw_vals %in% na_vals else rep(FALSE, length(codes))
        opt_list[[i]] <- tibble::tibble(
          option_code = codes,
          option_label = as.character(lbls),
          option_order = seq_along(codes),
          is_missing = as.logical(is_miss)
        )
      } else if (is.factor(col)) {
        types[i] <- "select_one"
        choice_lists[i] <- cn
        lvls <- as.character(levels(col))
        opt_list[[i]] <- tibble::tibble(
          option_code = lvls,
          option_label = lvls,
          option_order = seq_along(lvls),
          is_missing = rep(FALSE, length(lvls))
        )
      } else if (is.integer(col)) {
        types[i] <- "integer"
        opt_list[[i]] <- empty_options()
      } else if (is.numeric(col)) {
        non_na <- col[!is.na(col) & is.finite(col)]
        is_whole <- length(non_na) > 0L &&
          all(abs(non_na - round(non_na)) < .Machine$double.eps^0.5) &&
          all(abs(non_na) <= .Machine$integer.max)
        types[i] <- if (is_whole) "integer" else "decimal"
        opt_list[[i]] <- empty_options()
      } else if (is.character(col)) {
        non_na_ch <- stats::na.omit(col)
        non_na_ch <- non_na_ch[nzchar(trimws(non_na_ch))]
        uvals <- sort(unique(non_na_ch))
        # Avoid leaking all-unique character values (e.g. names/IDs) in small data frames
        all_unique <- length(non_na_ch) >= 5L && length(uvals) == length(non_na_ch)
        if (length(uvals) > 0L && length(uvals) <= as.integer(max_choices) && !all_unique) {
          types[i] <- "select_one"
          choice_lists[i] <- cn
          opt_list[[i]] <- tibble::tibble(
            option_code = uvals,
            option_label = uvals,
            option_order = seq_along(uvals),
            is_missing = rep(FALSE, length(uvals))
          )
        } else {
          types[i] <- "text"
          if (all_unique) uniques[i] <- TRUE
          opt_list[[i]] <- empty_options()
        }
      } else {
        types[i] <- "text"
        opt_list[[i]] <- empty_options()
      }
    }

    rows[[tbl_nm]] <- tibble::tibble(
      table = rep(tbl_nm, length(col_names)),
      name = col_names,
      type = types,
      label = labels,
      choice_list = choice_lists,
      options = opt_list,
      unique = uniques
    )
  }

  dict <- new_wireframe_dict(
    dplyr::bind_rows(rows),
    meta = list(source_format = "data.frame")
  )

  if (!is.null(path)) {
    if (is.null(format)) {
      stop("`format` must be supplied when `path` is provided to `gen_dict()`.", call. = FALSE)
    }
    write_dict(dict, path = path, format = format, ...)
    return(invisible(dict))
  }
  dict
}
