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
#' @param sanitise Logical; if `TRUE`, applies [sanitise_dict()] before
#'   returning. Defaults to `FALSE`.
#' @param min_count Integer; minimum category count passed to [sanitise_dict()]
#'   when `sanitise = TRUE`. Default `5L`.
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
                     sanitise = FALSE,
                     min_count = 5L,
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
  cleaned_tables <- list()
  id_col_maps <- list()
  for (tbl_nm in names(tables)) {
    tbl_df <- tables[[tbl_nm]]
    raw_names <- names(tbl_df)
    col_names <- if (clean) make.unique(clean_snake(raw_names), sep = "_") else raw_names
    id_col_maps[[tbl_nm]] <- stats::setNames(col_names, raw_names)
    tbl_for_sanitise <- tbl_df
    names(tbl_for_sanitise) <- col_names
    cleaned_tables[[tbl_nm]] <- tbl_for_sanitise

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

  if (sanitise) {
    cleaned_id_cols <- if (!is.null(id_cols) && clean) {
      unique(unlist(lapply(id_col_maps, function(mp) {
        hits <- id_cols %in% names(mp)
        c(unname(mp[id_cols[hits]]), id_cols[!hits])
      }), use.names = FALSE))
    } else {
      id_cols
    }
    dict <- sanitise_dict(dict, x = cleaned_tables, min_count = min_count, id_cols = cleaned_id_cols)
  }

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

normalise_pii_name <- function(nm) {
  s <- gsub("([a-z0-9])([A-Z])", "\\1_\\2", as.character(nm))
  s <- tolower(s)
  s <- gsub("[^a-z0-9]+", "_", s)
  gsub("^_+|_+$", "", s)
}

nice_step <- function(raw_step) {
  if (!is.finite(raw_step) || raw_step <= 0) return(1)
  mag <- 10^floor(log10(raw_step))
  mag * c(1, 2, 5, 10)[which(c(1, 2, 5, 10) * mag >= raw_step)[1L]]
}

coarsen_num_bounds <- function(lo, hi, is_int, pad_frac = 0.05) {
  if (is.null(lo) && is.null(hi)) return(list(lo = NULL, hi = NULL))
  if (!is.null(lo) && !is.null(hi)) {
    rng <- hi - lo
    if (!is.finite(rng) || rng <= 0) {
      step <- nice_step(max(1, abs(lo) * pad_frac))
      new_lo <- floor((lo - step) / step) * step
      new_hi <- ceiling((hi + step) / step) * step
    } else {
      pad <- rng * pad_frac
      step <- nice_step(max(rng / 10, pad))
      new_lo <- floor((lo - pad) / step) * step
      new_hi <- ceiling((hi + pad) / step) * step
    }
    if (lo >= 0 && new_lo < 0) new_lo <- 0
    if (is_int) { new_lo <- floor(new_lo); new_hi <- ceiling(new_hi) }
    return(list(lo = new_lo, hi = new_hi))
  }
  if (!is.null(lo)) {
    step <- nice_step(max(1, abs(lo) * pad_frac))
    new_lo <- floor((lo - step) / step) * step
    if (lo >= 0 && new_lo < 0) new_lo <- 0
    if (is_int) new_lo <- floor(new_lo)
    return(list(lo = new_lo, hi = NULL))
  }
  step <- nice_step(max(1, abs(hi) * pad_frac))
  new_hi <- ceiling((hi + step) / step) * step
  if (is_int) new_hi <- ceiling(new_hi)
  list(lo = NULL, hi = new_hi)
}

coarsen_date_bounds <- function(lo_date, hi_date) {
  new_lo <- if (!is.null(lo_date)) format(as.Date(format(lo_date, "%Y-%m-01")), "%Y-%m-%d") else NULL
  new_hi <- if (!is.null(hi_date)) {
    y <- as.integer(format(hi_date, "%Y"))
    m <- as.integer(format(hi_date, "%m"))
    next_first <- if (m == 12L) {
      as.Date(sprintf("%04d-01-01", y + 1L))
    } else {
      as.Date(sprintf("%04d-%02d-01", y, m + 1L))
    }
    format(next_first - 1L, "%Y-%m-%d")
  } else {
    NULL
  }
  list(lo = new_lo, hi = new_hi)
}

#' Apply privacy sanitisation guardrails to a dictionary
#'
#' Prepares a data-derived `<wireframe_dict>` for external sharing without
#' leaking sensitive values: flags identifier/PII/free-text columns (clearing
#' options and numeric/date bounds), suppresses rare categorical values below
#' `min_count` (when `x` is supplied), coarsens numeric and date bounds outward,
#' and records a **non-disclosive** `privacy_audit` table inside
#' `dict_meta(dict)`.
#'
#' @param dict A `<wireframe_dict>` object.
#' @param x Optional source data frame (or named list of data frames) used to
#'   count category frequencies for rare-category suppression.
#' @param min_count Integer; minimum count required to retain a category code
#'   when `x` is supplied. Default `5L`.
#' @param id_cols Optional character vector of additional identifier/PII column
#'   names to flag and clear options/bounds from.
#' @param bound_pad Numeric fraction by which numeric bounds are padded outward
#'   before rounding. Default `0.05`.
#' @param quiet Logical; if `FALSE` (default), prints a concise privacy summary
#'   message.
#'
#' @return A sanitised `<wireframe_dict>` with `meta$sanitised` (`TRUE` only if
#'   all applicable checks ran), `meta$rare_suppression_run`, and
#'   `meta$privacy_audit`.
#' @export
sanitise_dict <- function(dict,
                          x = NULL,
                          min_count = 5L,
                          id_cols = NULL,
                          bound_pad = 0.05,
                          quiet = FALSE) {
  if (!is.numeric(bound_pad) || length(bound_pad) != 1L || is.na(bound_pad) || bound_pad < 0) {
    stop("`bound_pad` must be a non-negative number.", call. = FALSE)
  }
  validate_dict(dict, error = TRUE)
  tables <- if (is.null(x)) {
    list()
  } else if (is.data.frame(x)) {
    tbls <- unique(dict$table)
    stats::setNames(list(x), if ("main" %in% tbls) "main" else tbls[1L])
  } else {
    x
  }

  # Token-bounded PII pattern applied to camelCase/punctuation-normalised names
  pii_pat <- "(^|_)(id|hhid|mrn|ssn|name|firstname|lastname|surname|dob|birth|birthdate|phone|tel|email|address|village|facility|clinic|hospital|postcode|zipcode|passport|gps|coord|lat|lon|latitude|longitude|note|comment|remarks|free_text)($|_)"
  # Structural ext keys safe to retain on masked PII rows (never raw choices, annotations, or examples)
  pii_safe_ext <- c(
    "raw_name", "redcap_field_type", "redcap_validation", "redcap_form_name",
    "redcap_section_header", "redcap_matrix_group", "datadict_type", "primary_key",
    "dhis2_entity", "dhis2_value_type", "dhis2_uid", "dhis2_domain_type",
    "dhis2_aggregation_type", "godata_template", "godata_answer_type",
    "cdisc_item_oid", "cdisc_data_type", "cdisc_origin_type"
  )
  audit_rows <- list()
  record <- function(tbl, var, action, detail) {
    audit_rows[[length(audit_rows) + 1L]] <<- tibble::tibble(
      table = tbl, name = var, action = action, detail = detail
    )
  }

  langs <- detect_dict_langs(dict)
  has_cat <- any(dict$type %in% c("select_one", "select_multiple"))
  all_rare_checks_ran <- TRUE
  suppressed_codes <- list()
  pii_vars <- character()
  pii_var_names <- character()

  for (i in seq_len(nrow(dict))) {
    tbl_nm <- dict$table[i]
    nm <- dict$name[i]
    tp <- dict$type[i]

    ext_i <- dict$ext[[i]] %||% list()
    ext_id <- ext_i$identifier
    is_ext_id <- !is.null(ext_id) && length(ext_id) == 1L && !is.na(ext_id) &&
      tolower(trimws(as.character(ext_id))) %in% c("y", "yes", "true", "1")
    rc_val <- tolower(trimws(as.character(ext_i$redcap_validation %||% "")))
    is_rc_pii_val <- !is.na(rc_val) && grepl("^(email|phone|zipcode|postalcode|ssn|mrn|vmrn|signature)", rc_val)
    rc_ft <- tolower(trimws(as.character(ext_i$redcap_field_type %||% "")))
    is_rc_notes <- !is.na(rc_ft) && rc_ft == "notes"
    is_dhis2_conf <- isTRUE(ext_i$dhis2_confidential)

    is_pii <- (!is.null(id_cols) && nm %in% id_cols) ||
      isTRUE(dict$unique[i]) ||
      is_ext_id ||
      is_rc_pii_val ||
      is_rc_notes ||
      is_dhis2_conf ||
      tp == "geopoint" ||
      grepl(pii_pat, normalise_pii_name(nm), ignore.case = TRUE)

    if (is_pii) {
      pii_vars <- c(pii_vars, paste0(tbl_nm, "\x1f", nm))
      pii_var_names <- unique(c(pii_var_names, nm))
      did_mask <- FALSE
      if (nrow(dict$options[[i]]) > 0L) {
        suppressed_codes[[paste0(tbl_nm, "\x1f", nm)]] <- dict$options[[i]]$option_code
        dict$options[[i]] <- empty_options(langs)
        dict$type[i] <- "text"
        dict$choice_list[i] <- NA_character_
        did_mask <- TRUE
        record(tbl_nm, nm, "masked_pii", "Cleared category options for identifier/PII column")
      }
      if (!is.na(dict$min[i]) || !is.na(dict$max[i])) {
        dict$min[i] <- NA_character_
        dict$max[i] <- NA_character_
        did_mask <- TRUE
        record(tbl_nm, nm, "masked_pii_bounds", "Cleared numeric/date bounds for identifier/PII column")
      }
      # Strip non-structural ext entries (e.g. redcap_choices_raw, examples, annotations, raw_*)
      drop_ext <- setdiff(names(ext_i), pii_safe_ext)
      if (length(drop_ext) > 0L) {
        dict$ext[[i]] <- ext_i[intersect(names(ext_i), pii_safe_ext)]
        did_mask <- TRUE
        record(tbl_nm, nm, "scrubbed_pii_ext",
               sprintf("Removed %d non-structural ext field(s) for identifier/PII column", length(drop_ext)))
      }
      if (!did_mask) {
        record(tbl_nm, nm, "flagged_pii", "Identifier/free-text column (no raw values retained)")
      }
      next
    }

    # Rare category suppression when raw data x is supplied
    if (tp %in% c("select_one", "select_multiple") && nrow(dict$options[[i]]) > 0L) {
      src_df <- tables[[tbl_nm]]
      if (is.null(src_df) || !nm %in% names(src_df)) {
        all_rare_checks_ran <- FALSE
        record(tbl_nm, nm, "skipped_rare_check",
               "Rare-category suppression skipped (source column not provided)")
      } else {
        opt <- dict$options[[i]]
        col_vals <- as.character(src_df[[nm]])
        if (tp == "select_multiple") {
          tokens <- unlist(strsplit(trimws(stats::na.omit(col_vals)), "\\s+"))
          counts <- table(tokens[nzchar(tokens)])
        } else {
          counts <- table(stats::na.omit(col_vals))
        }
        freq <- vapply(opt$option_code, function(code) {
          if (code %in% names(counts)) as.integer(counts[[code]]) else 0L
        }, integer(1))

        # Never suppress missing sentinel codes or an existing other_suppressed row
        is_sentinel <- if ("is_missing" %in% names(opt)) !is.na(opt$is_missing) & opt$is_missing else rep(FALSE, nrow(opt))
        is_other_sup <- opt$option_code == "other_suppressed"
        rare_idx <- which(freq > 0L & freq < as.integer(min_count) & !is_sentinel & !is_other_sup)
        if (length(rare_idx) > 0L) {
          sup_key <- paste0(tbl_nm, "\x1f", nm)
          suppressed_codes[[sup_key]] <- unique(c(suppressed_codes[[sup_key]], opt$option_code[rare_idx]))
          keep_opt <- opt[-rare_idx, , drop = FALSE]
          suppressed_total <- sum(freq[rare_idx])
          if (suppressed_total >= as.integer(min_count)) {
            if (!"other_suppressed" %in% keep_opt$option_code) {
              other_row <- empty_options(langs)[NA_integer_, , drop = FALSE]
              other_row$option_code <- "other_suppressed"
              other_row$option_label <- "Other (suppressed)"
              other_row$option_order <- if (nrow(keep_opt) > 0L) max(keep_opt$option_order, na.rm = TRUE) + 1L else 1L
              other_row$is_missing <- FALSE
              keep_opt <- dplyr::bind_rows(keep_opt, other_row)
            }
            detail_msg <- sprintf(
              "Collapsed %d rare category(ies) below min_count threshold into 'other_suppressed'",
              length(rare_idx)
            )
          } else {
            detail_msg <- sprintf(
              "Dropped %d rare category(ies) below min_count threshold",
              length(rare_idx)
            )
          }
          keep_opt$option_order <- seq_len(nrow(keep_opt))
          dict$options[[i]] <- keep_opt
          # Remove raw choice strings / examples that would re-expose suppressed values
          if (!is.null(dict$ext[[i]]$redcap_choices_raw)) dict$ext[[i]]$redcap_choices_raw <- NULL
          if (!is.null(dict$ext[[i]]$examples)) dict$ext[[i]]$examples <- NULL
          # Non-disclosive audit detail (never log raw small cell counts)
          record(tbl_nm, nm, "suppressed_rare", detail_msg)
        }
      }
    }

    # Bound coarsening (handles two-sided, one-sided, and degenerate bounds)
    has_min <- !is.na(dict$min[i]) && nzchar(trimws(dict$min[i]))
    has_max <- !is.na(dict$max[i]) && nzchar(trimws(dict$max[i]))
    if (has_min || has_max) {
      lo <- if (has_min) parse_bound_value(dict$min[i], tp) else NULL
      hi <- if (has_max) parse_bound_value(dict$max[i], tp) else NULL
      if (!is.null(lo) || !is.null(hi)) {
        if (tp %in% c("integer", "decimal")) {
          cb <- coarsen_num_bounds(lo, hi, is_int = (tp == "integer"), pad_frac = bound_pad)
          if (!is.null(cb$lo)) dict$min[i] <- format(cb$lo, digits = 15L, scientific = FALSE, trim = TRUE)
          if (!is.null(cb$hi)) dict$max[i] <- format(cb$hi, digits = 15L, scientific = FALSE, trim = TRUE)
          record(tbl_nm, nm, "coarsened_bounds",
                 sprintf("Coarsened numeric bounds to [%s, %s]",
                         if (is.na(dict$min[i])) "-Inf" else dict$min[i],
                         if (is.na(dict$max[i])) "Inf" else dict$max[i]))
        } else if (tp %in% c("date", "datetime")) {
          lo_d <- if (!is.null(lo)) as.Date(lo) else NULL
          hi_d <- if (!is.null(hi)) as.Date(hi) else NULL
          cb <- coarsen_date_bounds(lo_d, hi_d)
          if (!is.null(cb$lo)) {
            dict$min[i] <- if (tp == "datetime") paste0(cb$lo, "T00:00:00") else cb$lo
          }
          if (!is.null(cb$hi)) {
            dict$max[i] <- if (tp == "datetime") paste0(cb$hi, "T23:59:59") else cb$hi
          }
          record(tbl_nm, nm, "coarsened_bounds",
                 sprintf("Coarsened date bounds to [%s, %s]",
                         if (is.na(dict$min[i])) "-Inf" else dict$min[i],
                         if (is.na(dict$max[i])) "Inf" else dict$max[i]))
        }
      }
    }
  }

  # Scrub any relevant/constraint (and raw_*) expressions referencing suppressed rare codes or PII columns
  if (length(suppressed_codes) > 0L || length(pii_vars) > 0L) {
    all_sup_codes <- unique(unlist(suppressed_codes, use.names = FALSE))
    for (i in seq_len(nrow(dict))) {
      tbl_nm <- dict$table[i]
      nm <- dict$name[i]
      for (ecol in c("relevant", "constraint")) {
        ex <- dict[[ecol]][i]
        raw_key <- paste0("raw_", ecol)
        scrubbed <- FALSE
        if (!is.na(ex) && nzchar(trimws(ex))) {
          ast <- tryCatch(expr_parse(ex), error = function(e) NULL)
          if (!is.null(ast)) {
            refs <- ast_vars(ast)
            lits_in_ex <- ast_literals(ast)
            hits_pii <- any(paste0(tbl_nm, "\x1f", refs) %in% pii_vars) && length(lits_in_ex) > 0L
            hits_sup <- FALSE
            for (rv in refs) {
              sk <- paste0(tbl_nm, "\x1f", rv)
              if (sk %in% names(suppressed_codes) && any(lits_in_ex %in% suppressed_codes[[sk]])) {
                hits_sup <- TRUE
                break
              }
            }
            if (hits_pii || hits_sup) {
              dict[[ecol]][i] <- NA_character_
              if (!is.null(dict$ext[[i]][[raw_key]])) dict$ext[[i]][[raw_key]] <- NULL
              scrubbed <- TRUE
              record(tbl_nm, nm, "scrubbed_expr",
                     sprintf("Cleared `%s` referencing suppressed or PII value(s)", ecol))
            }
          }
        }
        # Independently scrub untranslated raw_relevant / raw_constraint stored only in ext
        raw_ex <- dict$ext[[i]][[raw_key]]
        if (!scrubbed && !is.null(raw_ex) && length(raw_ex) == 1L && !is.na(raw_ex) && nzchar(trimws(as.character(raw_ex)))) {
          raw_s <- as.character(raw_ex)
          tbl_pii <- sub("^.*\x1f", "", pii_vars[startsWith(pii_vars, paste0(tbl_nm, "\x1f"))])
          hits_raw_pii <- length(tbl_pii) > 0L && any(vapply(tbl_pii, function(pv) {
            grepl(paste0("(?<![A-Za-z0-9_])", pv, "(?![A-Za-z0-9_])"), raw_s, perl = TRUE)
          }, logical(1)))
          hits_raw_sup <- length(all_sup_codes) > 0L && any(vapply(all_sup_codes, function(sc) {
            grepl(paste0("['\"(]", gsub("([][{}()+*^$.|\\\\?])", "\\\\\\1", sc), "['\")]"), raw_s)
          }, logical(1)))
          if (hits_raw_pii || hits_raw_sup) {
            dict$ext[[i]][[raw_key]] <- NULL
            record(tbl_nm, nm, "scrubbed_expr",
                   sprintf("Cleared `ext$%s` referencing suppressed or PII value(s)", raw_key))
          }
        }
      }
    }
  }

  audit_df <- if (length(audit_rows) > 0L) {
    dplyr::bind_rows(audit_rows)
  } else {
    tibble::tibble(table = character(), name = character(), action = character(), detail = character())
  }

  if (has_cat && !all_rare_checks_ran && !quiet) {
    warning(
      "Rare-category suppression was skipped for one or more categorical variables because source data `x` was missing; `dict_meta(dict)$sanitised` set to FALSE.",
      call. = FALSE
    )
  }

  meta <- dict_meta(dict)
  meta$rare_suppression_run <- all_rare_checks_ran
  meta$sanitised <- isTRUE(all_rare_checks_ran)
  meta$privacy_audit <- audit_df
  attr(dict, "meta") <- meta

  if (!quiet) {
    message(sprintf(
      "wireframe sanitisation complete (sanitised = %s): %d action(s) recorded in dict_meta(dict)$privacy_audit. Review before sharing.",
      meta$sanitised, nrow(audit_df)
    ))
  }
  dict
}
