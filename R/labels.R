#' Add variable and value labels from a dictionary
#'
#' Adds `"label"`, `"labels"`, and `"na_values"` attributes to columns of a
#' data frame or named list of data frames. The attributes are compatible with
#' `{labelled}` and `{haven}`. When `lang` is supplied, \code{label_<lang>} and
#' \code{option_label_<lang>} are used when available; otherwise the main `label`
#' and `option_label` columns are used.
#'
#' For a single data frame, labels are taken from the `"main"` table, or from
#' the first table if there is no `"main"` table. For a named list, each data
#' frame is matched to the table with the same name.
#'
#' @param x A data frame or named list of data frames.
#' @param dict A \code{<wireframe_dict>} object.
#' @param lang Optional language code (for example `"en"` or `"fr"`).
#'
#' @return `x` with variable and value label attributes added.
#' @export
apply_labels <- function(x, dict, lang = NULL) {
  validate_dict(dict, error = TRUE)

  apply_one <- function(df, sub_dict) {
    var_lbl_col <- resolve_label_col(names(sub_dict), "label", lang = lang)
    for (i in seq_len(nrow(sub_dict))) {
      nm <- sub_dict$name[i]
      if (!nm %in% names(df)) next

      # Coerce factor to character BEFORE attaching label attributes so
      # as.character() does not strip the variable "label" attribute.
      if (is.factor(df[[nm]])) {
        df[[nm]] <- as.character(df[[nm]])
      }

      # Variable label
      if (!is.null(var_lbl_col)) {
        vl <- sub_dict[[var_lbl_col]][i]
        if ((is.na(vl) || !nzchar(vl)) && "label" %in% names(sub_dict)) {
          vl <- sub_dict$label[i]
        }
        if (!is.na(vl) && nzchar(vl)) {
          attr(df[[nm]], "label") <- as.character(vl)
        }
      }

      # Value labels & na_values for select_one columns
      opt <- sub_dict$options[[i]]
      if (sub_dict$type[i] == "select_one" && is.data.frame(opt) && nrow(opt) > 0L) {
        opt_lbl_col <- resolve_label_col(names(opt), "option_label", lang = lang)
        codes <- opt$option_code
        lbls <- if (!is.null(opt_lbl_col)) opt[[opt_lbl_col]] else opt$option_label
        miss_lbl <- is.na(lbls) | !nzchar(lbls)
        lbls[miss_lbl] <- opt$option_label[miss_lbl]

        col <- df[[nm]]
        if (is.integer(col)) {
          icodes <- suppressWarnings(as.integer(codes))
          if (!any(is.na(icodes))) {
            codes <- icodes
          } else {
            warning(sprintf(
              "Skipping value labels for integer column '%s': contains non-integer option code(s).", nm
            ), call. = FALSE)
          }
        } else if (is.numeric(col)) {
          ncodes <- suppressWarnings(as.numeric(codes))
          if (!any(is.na(ncodes))) {
            codes <- ncodes
          } else {
            warning(sprintf(
              "Skipping value labels for numeric column '%s': contains non-numeric option code(s).", nm
            ), call. = FALSE)
          }
        } else if (is.character(col)) {
          codes <- as.character(codes)
        }

        if ((is.numeric(df[[nm]]) && is.numeric(codes)) ||
            (is.character(df[[nm]]) && is.character(codes))) {
          lbl_vec <- stats::setNames(codes, as.character(lbls))
          if (requireNamespace("labelled", quietly = TRUE)) {
            labelled::val_labels(df[[nm]]) <- lbl_vec
          } else {
            attr(df[[nm]], "labels") <- lbl_vec
          }

          if ("is_missing" %in% names(opt) && any(!is.na(opt$is_missing) & opt$is_missing)) {
            na_codes <- codes[!is.na(opt$is_missing) & opt$is_missing]
            if (length(na_codes) > 0L) {
              if (requireNamespace("labelled", quietly = TRUE)) {
                labelled::na_values(df[[nm]]) <- na_codes
              } else {
                attr(df[[nm]], "na_values") <- na_codes
              }
            }
          }
        }
      }
    }
    df
  }

  if (is.data.frame(x)) {
    tbls <- unique(dict$table)
    target <- if ("main" %in% tbls) "main" else tbls[1L]
    return(apply_one(x, dict[dict$table == target, , drop = FALSE]))
  }

  if (is.list(x) && length(x) > 0L && all(vapply(x, is.data.frame, logical(1)))) {
    if (is.null(names(x)) || any(is_blank(names(x)))) {
      stop("When `x` is a list of data frames, every element must be named.", call. = FALSE)
    }
    for (tn in names(x)) {
      if (tn %in% dict$table) {
        x[[tn]] <- apply_one(x[[tn]], dict[dict$table == tn, , drop = FALSE])
      }
    }
    return(x)
  }

  stop("`x` must be a data frame or a named list of data frames.", call. = FALSE)
}
