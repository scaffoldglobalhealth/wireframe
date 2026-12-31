#' Infer a canonical `wireframe_dict` from a data frame
#'
#' Builds a `<wireframe_dict>` directly from an existing data frame (or a named
#' list of data frames for multi-table datasets). Reads `label`, `labels`, and
#' `na_values` attributes directly so `{haven}` and `{labelled}` metadata is
#' preserved even when those packages are not installed.
#'
#' @param x A data frame, or a named list of data frames (each element becomes
#'   a distinct `table` value).
#' @param max_choices Integer; maximum unique non-NA values before a character
#'   column is treated as free `text` rather than `select_one`. Default `20L`.
#' @param id_cols Character vector of column names forced to `type = "text"` and
#'   `unique = TRUE`.
#' @param clean Logical; if `TRUE`, converts variable names to unique lower
#'   snake_case (option codes are preserved so they continue to match stored
#'   data values). Defaults to `FALSE`.
#' @param constraints Logical; if `TRUE` (default), infers `min`/`max` bounds
#'   for numeric and date columns and adds basic sex-to-pregnancy `relevant`
#'   rules in the neutral mini-DSL.
#' @param path Optional file path; if supplied, the dictionary is written via
#'   [write_dict()] and returned invisibly.
#' @param format Optional format passed to [write_dict()] when `path` is given.
#' @param ... Additional arguments passed to [write_dict()].
#'
#' @return A `<wireframe_dict>` (invisibly when `path` is supplied).
#' @export
gen_dict <- function(x,
                     max_choices = 20L,
                     id_cols = NULL,
                     clean = FALSE,
                     constraints = TRUE,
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
    mins <- rep(NA_character_, length(col_names))
    maxs <- rep(NA_character_, length(col_names))
    relevants <- rep(NA_character_, length(col_names))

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

      if (constraints) {
        if (types[i] %in% c("integer", "decimal")) {
          vals <- as.numeric(col[!is.na(col) & is.finite(col)])
          if (!is.null(na_vals)) vals <- vals[!vals %in% na_vals]
          if (length(vals) > 0L) {
            if (types[i] == "integer") {
              lo <- floor(min(vals))
              hi <- ceiling(max(vals))
            } else {
              # Outward rounding preserving precision for tiny (< 1e-3) magnitudes
              rng_d <- max(vals) - min(vals)
              if (rng_d > 0 && rng_d < 1e-2) {
                lo <- min(vals)
                hi <- max(vals)
              } else {
                lo <- floor(min(vals) * 1e4) / 1e4
                hi <- ceiling(max(vals) * 1e4) / 1e4
              }
            }
            if (lo < hi) {
              mins[i] <- format(lo, digits = 15L, scientific = FALSE, trim = TRUE)
              maxs[i] <- format(hi, digits = 15L, scientific = FALSE, trim = TRUE)
            }
          }
        } else if (types[i] == "date") {
          vals <- col[!is.na(col)]
          if (length(vals) > 0L && min(vals) < max(vals)) {
            mins[i] <- format(min(vals), "%Y-%m-%d")
            maxs[i] <- format(max(vals), "%Y-%m-%d")
          }
        } else if (types[i] == "datetime") {
          vals <- col[!is.na(col)]
          if (length(vals) > 0L && min(vals) < max(vals)) {
            mins[i] <- format(min(vals), "%Y-%m-%dT%H:%M:%S")
            maxs[i] <- format(max(vals), "%Y-%m-%dT%H:%M:%S")
          }
        }
      }
    }

    # Basic heuristic: sex -> pregnancy relevant condition (neutral mini-DSL)
    if (constraints) {
      sex_idx <- match_sex_col(col_names)
      if (!is.na(sex_idx) && types[sex_idx] == "select_one" &&
          grepl("^[A-Za-z_][A-Za-z0-9_.]*$", col_names[sex_idx])) {
        fem_val <- match_female_val(opt_list[[sex_idx]])
        if (!is.null(fem_val)) {
          preg_idx <- which(is_preg_col(col_names))
          for (idx in preg_idx) {
            if (idx != sex_idx) {
              relevants[idx] <- sprintf("%s == %s", col_names[sex_idx], format_lit_dsl(fem_val))
            }
          }
        }
      }
    }

    rows[[tbl_nm]] <- tibble::tibble(
      table = rep(tbl_nm, length(col_names)),
      name = col_names,
      type = types,
      label = labels,
      choice_list = choice_lists,
      options = opt_list,
      unique = uniques,
      min = mins,
      max = maxs,
      relevant = relevants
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

match_sex_col <- function(col_names) {
  pats <- c("^sex$", "^gender$", "^sexe$", "^genre$", "sex_at_birth")
  for (p in pats) {
    m <- grep(p, col_names, ignore.case = TRUE)
    if (length(m) > 0L) return(m[1L])
  }
  NA_integer_
}

match_female_val <- function(opt_df) {
  if (is.null(opt_df) || nrow(opt_df) == 0L) return(NULL)
  f_vals <- c("female", "f", "femme", "fem", "mujer")
  idx <- which(tolower(opt_df$option_code) %in% f_vals)
  if (length(idx) > 0L) return(opt_df$option_code[idx[1L]])
  idx_lbl <- which(tolower(opt_df$option_label) %in% f_vals)
  if (length(idx_lbl) > 0L) return(opt_df$option_code[idx_lbl[1L]])
  NULL
}

is_preg_col <- function(col_names) {
  pat <- "preg|trimester|gravid|parity|^lmp$|postpartum|lactating|breastfeed"
  grepl(pat, col_names, ignore.case = TRUE)
}
