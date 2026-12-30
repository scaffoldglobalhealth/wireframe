#' Construct a canonical `wireframe_dict` object
#'
#' Builds a `<wireframe_dict>` S3 object subclassing [tibble::tibble()] with
#' all canonical columns normalised and table-level metadata stored in the
#' `"meta"` attribute.
#'
#' @param x A data frame or tibble containing at least variable definitions
#'   (missing canonical columns are added with typed defaults).
#' @param meta Optional named list of table-level metadata (`title`, `id`,
#'   `version`, `source_format`, `languages`, `settings`, `relationships`).
#'
#' @return A `<wireframe_dict>` object (subclass of `tbl_df`).
#' @importFrom tibble as_tibble new_tibble tibble
#' @export
new_wireframe_dict <- function(x = tibble::tibble(), meta = list()) {
  if (!is.data.frame(x)) {
    stop("`x` must be a data frame or tibble.", call. = FALSE)
  }
  df <- tibble::as_tibble(x)
  n <- nrow(df)

  char_cols <- c(
    "table", "name", "type", "label", "choice_list", "description",
    "units", "min", "max", "constraint", "constraint_message",
    "relevant", "group"
  )
  for (cn in char_cols) {
    if (!cn %in% names(df)) {
      df[[cn]] <- if (cn == "table") rep("main", n) else rep(NA_character_, n)
    } else {
      df[[cn]] <- as.character(df[[cn]])
      if (cn == "table") df[[cn]][is_blank(df[[cn]])] <- "main"
    }
  }

  for (cn in c("required", "unique")) {
    if (!cn %in% names(df)) {
      df[[cn]] <- rep(NA, n)
    } else {
      df[[cn]] <- parse_logical_col(df[[cn]])
    }
  }

  meta_out <- default_meta(meta)
  var_langs <- sub("^label_", "", grep("^label_.+", names(df), value = TRUE))
  opt_langs <- character()
  if ("options" %in% names(df) && is.list(df$options)) {
    for (opt in df$options) {
      if (is.data.frame(opt)) {
        ol <- sub("^option_label_", "", grep("^option_label_.+", names(opt), value = TRUE))
        opt_langs <- union(opt_langs, ol)
      }
    }
  }
  langs <- unique(c(meta_out$languages %||% character(), var_langs, opt_langs))

  if (!"options" %in% names(df)) {
    df$options <- replicate(n, empty_options(langs), simplify = FALSE)
  } else {
    df$options <- lapply(as.list(df$options), normalise_options_df, langs = langs)
  }
  if (!"ext" %in% names(df)) {
    df$ext <- replicate(n, list(), simplify = FALSE)
  } else {
    df$ext <- lapply(as.list(df$ext), function(el) if (is.list(el)) el else list())
  }
  meta_out$languages <- langs

  # Order: table, name, type, label, label_<lang>, remaining core cols, extras
  lang_cols <- grep("^label_.+", names(df), value = TRUE)
  ordered_cols <- c(
    "table", "name", "type", "label",
    lang_cols,
    setdiff(WIREFRAME_CORE_COLS, c("table", "name", "type", "label"))
  )
  extra_cols <- setdiff(names(df), ordered_cols)
  df <- df[, c(ordered_cols, extra_cols), drop = FALSE]

  tibble::new_tibble(df, meta = meta_out, class = "wireframe_dict")
}

#' Test whether an object is a `wireframe_dict`
#'
#' @param x Object to test.
#' @return Logical scalar.
#' @export
is_wireframe_dict <- function(x) {
  inherits(x, "wireframe_dict")
}

#' Access metadata stored on a `wireframe_dict`
#'
#' @param x A `<wireframe_dict>` object.
#' @return A named list of dictionary-level metadata.
#' @export
dict_meta <- function(x) {
  attr(x, "meta", exact = TRUE) %||% list()
}

#' Validate a canonical `wireframe_dict`
#'
#' Checks required canonical columns, non-empty variable names, uniqueness of
#' `(table, name)`, valid `type` values, nested `options` structure, `min`/`max`
#' ordering, and mini-DSL syntax of `relevant` and `constraint`.
#'
#' @param dict A `<wireframe_dict>` object.
#' @param error Logical; if `TRUE` (default) throws an error on validation
#'   failure and returns `dict` invisibly when valid. If `FALSE`, returns a
#'   list with elements `valid` (`logical`) and `errors` (`character`).
#'
#' @return Invisibly `dict` when `error = TRUE`, or `list(valid, errors)` when
#'   `error = FALSE`.
#' @export
validate_dict <- function(dict, error = TRUE) {
  errs <- character()

  row_label <- function(i) {
    if ("name" %in% names(dict) && !is.na(dict$name[i]) && nzchar(dict$name[i])) {
      dict$name[i]
    } else {
      paste0("#", i)
    }
  }

  if (!is.data.frame(dict)) {
    errs <- c(errs, "Dictionary must be a data frame / <wireframe_dict>.")
  } else {
    missing_cols <- setdiff(WIREFRAME_CORE_COLS, names(dict))
    if (length(missing_cols) > 0L) {
      errs <- c(errs, sprintf(
        "Missing core column(s): %s", paste(missing_cols, collapse = ", ")
      ))
    }

    if (all(c("table", "name") %in% names(dict))) {
      if (any(is_blank(dict$name))) {
        errs <- c(errs, "Variable `name` must not contain NA or empty values.")
      }
      if (any(is_blank(dict$table))) {
        errs <- c(errs, "`table` must not contain NA or empty values.")
      }
      dup_idx <- anyDuplicated(dict[, c("table", "name"), drop = FALSE])
      if (dup_idx > 0L) {
        dup_mask <- duplicated(dict[, c("table", "name"), drop = FALSE])
        dup_pairs <- unique(paste0(dict$table[dup_mask], ".", dict$name[dup_mask]))
        errs <- c(errs, sprintf(
          "Duplicate (table, name) entries: %s", paste(dup_pairs, collapse = ", ")
        ))
      }
    }

    for (lcol in c("required", "unique")) {
      if (lcol %in% names(dict) && !is.logical(dict[[lcol]])) {
        errs <- c(errs, sprintf("`%s` must be a logical column.", lcol))
      }
    }

    if ("type" %in% names(dict)) {
      bad_types <- unique(stats::na.omit(dict$type[!dict$type %in% WIREFRAME_TYPES]))
      if (any(is.na(dict$type)) || length(bad_types) > 0L) {
        errs <- c(errs, sprintf(
          "Invalid `type` value(s): %s. Allowed: %s.",
          paste(c(if (any(is.na(dict$type))) "NA", bad_types), collapse = ", "),
          paste(WIREFRAME_TYPES, collapse = ", ")
        ))
      }
    }

    if ("options" %in% names(dict)) {
      if (!is.list(dict$options)) {
        errs <- c(errs, "`options` must be a list-column of data frames.")
      } else {
        for (i in seq_len(nrow(dict))) {
          opt <- dict$options[[i]]
          if (!is.data.frame(opt)) {
            errs <- c(errs, sprintf(
              "Row %d (%s): `options` element must be a data frame.", i, row_label(i)
            ))
          } else {
            need <- c("option_code", "option_label", "option_order")
            miss <- setdiff(need, names(opt))
            if (length(miss) > 0L) {
              errs <- c(errs, sprintf(
                "Row %d (%s): `options` missing column(s): %s.",
                i, row_label(i), paste(miss, collapse = ", ")
              ))
            } else if (nrow(opt) > 0L) {
              if (any(is_blank(opt$option_code))) {
                errs <- c(errs, sprintf(
                  "Row %d (%s): `options$option_code` must not contain NA or empty values.",
                  i, row_label(i)
                ))
              }
              if (anyDuplicated(opt$option_code[!is.na(opt$option_code)]) > 0L) {
                errs <- c(errs, sprintf(
                  "Row %d (%s): `options$option_code` contains duplicate values.",
                  i, row_label(i)
                ))
              }
            }
          }
        }
      }
    }

    if ("ext" %in% names(dict)) {
      if (!is.list(dict$ext)) {
        errs <- c(errs, "`ext` must be a list-column of lists.")
      } else {
        bad_ext <- which(!vapply(dict$ext, is.list, logical(1)))
        if (length(bad_ext) > 0L) {
          errs <- c(errs, sprintf(
            "`ext` elements must be lists (invalid row(s): %s).",
            paste(bad_ext, collapse = ", ")
          ))
        }
      }
    }

    if (all(c("type", "min", "max") %in% names(dict))) {
      bounded_types <- c("integer", "decimal", "date", "datetime")
      for (i in seq_len(nrow(dict))) {
        tp <- dict$type[i]
        if (is.na(tp) || !tp %in% bounded_types) next
        lo_raw <- dict$min[i]
        hi_raw <- dict$max[i]
        lo <- parse_bound_value(lo_raw, tp)
        hi <- parse_bound_value(hi_raw, tp)
        if (!is_blank(lo_raw) && is.null(lo)) {
          errs <- c(errs, sprintf(
            "Row %d (%s): invalid `min` value '%s' for type '%s'.",
            i, row_label(i), lo_raw, tp
          ))
        }
        if (!is_blank(hi_raw) && is.null(hi)) {
          errs <- c(errs, sprintf(
            "Row %d (%s): invalid `max` value '%s' for type '%s'.",
            i, row_label(i), hi_raw, tp
          ))
        }
        if (!is.null(lo) && !is.null(hi) && lo > hi) {
          errs <- c(errs, sprintf(
            "Row %d (%s): `min` (%s) is greater than `max` (%s).",
            i, row_label(i), lo_raw, hi_raw
          ))
        } else if (tp == "integer" && !is.null(lo) && !is.null(hi) && ceiling(lo) > floor(hi)) {
          errs <- c(errs, sprintf(
            "Row %d (%s): integer bounds [%s, %s] contain no valid integer.",
            i, row_label(i), lo_raw, hi_raw
          ))
        }
      }
    }

    for (col in c("relevant", "constraint")) {
      if (col %in% names(dict)) {
        for (i in seq_len(nrow(dict))) {
          expr <- dict[[col]][i]
          if (!is.na(expr) && nzchar(trimws(expr))) {
            res <- tryCatch(expr_parse(expr), error = function(e) e)
            if (inherits(res, "error")) {
              errs <- c(errs, sprintf(
                "Row %d (%s): invalid `%s` expression '%s': %s",
                i, row_label(i), col, expr, conditionMessage(res)
              ))
            }
          }
        }
      }
    }

    if (all(c("type", "choice_list", "options") %in% names(dict)) && is.list(dict$options)) {
      cat_idx <- which(dict$type %in% c("select_one", "select_multiple"))
      if (length(cat_idx) > 0L) {
        lists <- dict$choice_list[cat_idx]
        tbls <- if ("table" %in% names(dict)) dict$table[cat_idx] else rep("main", length(cat_idx))
        for (cl in unique(stats::na.omit(lists))) {
          rows <- cat_idx[!is.na(lists) & lists == cl]
          if (length(rows) > 1L) {
            # Compare option codes across variables sharing the same table + choice_list
            sub_tbls <- tbls[match(rows, cat_idx)]
            for (tb in unique(sub_tbls)) {
              t_rows <- rows[sub_tbls == tb]
              if (length(t_rows) > 1L && is.data.frame(dict$options[[t_rows[1L]]])) {
                codes_ref <- dict$options[[t_rows[1L]]]$option_code
                for (r in t_rows[-1L]) {
                  if (is.data.frame(dict$options[[r]]) &&
                      !identical(dict$options[[r]]$option_code, codes_ref)) {
                    warning(sprintf(
                      "Choice list '%s' in table '%s' has inconsistent option codes across variables (%s, %s).",
                      cl, tb, row_label(t_rows[1L]), row_label(r)
                    ), call. = FALSE)
                  }
                }
              }
            }
          }
        }
      }
    }

    rels <- dict_meta(dict)$relationships
    if (is.data.frame(rels) && nrow(rels) > 0L && "table" %in% names(dict)) {
      known_tbls <- unique(dict$table)
      bad_parent <- setdiff(rels$parent_table, known_tbls)
      bad_child <- setdiff(rels$child_table, known_tbls)
      if (length(bad_parent) > 0L) {
        errs <- c(errs, sprintf(
          "`meta$relationships` references unknown parent table(s): %s.",
          paste(bad_parent, collapse = ", ")
        ))
      }
      if (length(bad_child) > 0L) {
        errs <- c(errs, sprintf(
          "`meta$relationships` references unknown child table(s): %s.",
          paste(bad_child, collapse = ", ")
        ))
      }
    }
  }

  if (length(errs) > 0L) {
    if (error) {
      stop(
        "Invalid wireframe_dict:\n  - ",
        paste(errs, collapse = "\n  - "),
        call. = FALSE
      )
    }
    return(list(valid = FALSE, errors = errs))
  }

  if (error) invisible(dict) else list(valid = TRUE, errors = character())
}

#' Flatten or split a `wireframe_dict`
#'
#' `as_flat()` unnests the `options` list-column into a flat tibble ready for
#' [matchmaker::match_df()] (both code-to-label recoding and multilingual value
#' translation via `option_label_<lang>`). `as_split()` returns separate
#' `variables` and `choices` tibbles suitable for spreadsheet review.
#'
#' @param dict A `<wireframe_dict>` object.
#' @param keep_empty Logical; if `FALSE` (default) only variables with at least
#'   one option appear in `as_flat()` output (ideal for `{matchmaker}`). Set to
#'   `TRUE` to keep non-categorical variables (used by CSV export).
#' @param include_ext Logical; whether to drop (`FALSE`, default) or retain
#'   (`TRUE`) the `ext` list-column in `as_flat()`.
#'
#' @return For `as_flat()`, a tibble with one row per variable-option pair. For
#'   `as_split()`, a named list with elements `variables` and `choices`.
#' @importFrom dplyr bind_rows
#' @importFrom tibble as_tibble tibble
#' @export
as_flat <- function(dict, keep_empty = FALSE, include_ext = FALSE) {
  if (!is.data.frame(dict)) {
    stop("`dict` must be a <wireframe_dict> or data frame.", call. = FALSE)
  }
  langs <- detect_dict_langs(dict)
  drop_cols <- if (include_ext) "options" else c("options", "ext")
  var_df <- tibble::as_tibble(dict[, setdiff(names(dict), drop_cols), drop = FALSE])

  rows <- vector("list", nrow(dict))
  for (i in seq_len(nrow(dict))) {
    opt <- normalise_options_df(dict$options[[i]], langs = langs)
    if (nrow(opt) == 0L) {
      if (!keep_empty) next
      opt <- empty_options(langs)[NA_integer_, , drop = FALSE]
    }
    base_rep <- var_df[rep(i, nrow(opt)), , drop = FALSE]
    rows[[i]] <- tibble::as_tibble(c(as.list(base_rep), as.list(opt)))
  }

  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0L) {
    return(tibble::as_tibble(c(as.list(var_df[0L, , drop = FALSE]), as.list(empty_options(langs)))))
  }
  dplyr::bind_rows(rows)
}

#' @rdname as_flat
#' @export
as_split <- function(dict) {
  if (!is.data.frame(dict)) {
    stop("`dict` must be a <wireframe_dict> or data frame.", call. = FALSE)
  }
  langs <- detect_dict_langs(dict)
  variables <- tibble::as_tibble(
    dict[, setdiff(names(dict), c("options", "ext")), drop = FALSE]
  )

  choice_rows <- list()
  seen_lists <- list()
  for (i in seq_len(nrow(dict))) {
    opt <- normalise_options_df(dict$options[[i]], langs = langs)
    if (nrow(opt) == 0L) next
    cl_name <- dict$choice_list[i]
    if (is.na(cl_name) || !nzchar(cl_name)) cl_name <- dict$name[i]
    # Disambiguate colliding choice_list names when full option sets differ
    # (codes, labels, order, or missingness — not just option_code).
    if (cl_name %in% names(seen_lists) && !identical(seen_lists[[cl_name]], opt)) {
      tbl_prefix <- if ("table" %in% names(dict)) dict$table[i] else "tbl"
      cl_name <- paste0(tbl_prefix, "_", cl_name)
      if (cl_name %in% names(seen_lists) && !identical(seen_lists[[cl_name]], opt)) {
        cl_name <- paste0(tbl_prefix, "_", dict$name[i])
      }
      variables$choice_list[i] <- cl_name
    }
    seen_lists[[cl_name]] <- opt
    opt$choice_list <- rep(cl_name, nrow(opt))
    opt <- opt[, c("choice_list", setdiff(names(opt), "choice_list")), drop = FALSE]
    choice_rows[[length(choice_rows) + 1L]] <- opt
  }

  if (length(choice_rows) == 0L) {
    empty_c <- empty_options(langs)
    empty_c$choice_list <- character()
    choices <- empty_c[, c("choice_list", setdiff(names(empty_c), "choice_list")), drop = FALSE]
  } else {
    choices <- unique(dplyr::bind_rows(choice_rows))
  }

  list(variables = variables, choices = tibble::as_tibble(choices))
}

restore_dict <- function(data, template) {
  if (is.data.frame(data) && all(WIREFRAME_CORE_COLS %in% names(data))) {
    meta <- dict_meta(template)
    # Prune relationships to tables still present so dplyr::filter() stays valid
    if (is.data.frame(meta$relationships) && nrow(meta$relationships) > 0L) {
      keep_tbls <- unique(data$table)
      meta$relationships <- meta$relationships[
        meta$relationships$parent_table %in% keep_tbls &
          meta$relationships$child_table %in% keep_tbls,
        ,
        drop = FALSE
      ]
    }
    tibble::new_tibble(data, meta = meta, class = "wireframe_dict")
  } else if (is.data.frame(data)) {
    tibble::as_tibble(data)
  } else {
    data
  }
}

#' Preserve `wireframe_dict` class across `dplyr` and `[` operations
#'
#' @param data Reconstructed tibble from `dplyr`.
#' @param template Original `<wireframe_dict>`.
#' @return A `<wireframe_dict>` when all core columns remain, otherwise a plain
#'   tibble.
#' @importFrom dplyr dplyr_reconstruct
#' @export
dplyr_reconstruct.wireframe_dict <- function(data, template) {
  restore_dict(data, template)
}

#' @export
`[.wireframe_dict` <- function(x, i, j, drop = FALSE) {
  restore_dict(NextMethod("["), x)
}
