#' Suggest variables that may need sanitising
#'
#' Finds variables in a \code{<wireframe_dict>} that look like identifiers or may
#' contain identifiable information, which should not be shared in a
#' dictionary or synthetic dataset. This function only suggests candidates; it
#' does not change the dictionary. Review the result, then pass the rows you
#' want to [apply_sanitisation()].
#'
#' Reasons for a suggestion include `unique` variables, identifier metadata
#' from REDCap or DHIS2, `geopoint` variables, and matches to common name terms.
#'
#' @param dict A \code{<wireframe_dict>} object.
#' @param terms Optional character vector of name terms to look for instead of
#'   the built-in list. Terms are matched case-insensitively against normalised
#'   variable names (lower snake_case, as whole words or separated by
#'   underscores). Supplying `terms` replaces the default name terms, but checks
#'   based on metadata still run. The default terms are: `id`, `hhid`, `mrn`, `ssn`,
#'   `name`, `firstname`, `lastname`, `surname`, `dob`, `birth`, `birthdate`,
#'   `phone`, `tel`, `email`, `address`, `village`, `facility`, `clinic`,
#'   `hospital`, `postcode`, `zipcode`, `passport`, `gps`, `coord`, `lat`,
#'   `lon`, `latitude`, `longitude`, `note`, `comment`, `remarks`, `free_text`.
#'
#' @return A tibble with one row per suggested variable and columns `id`
#'   (sequential integer), `table`, `name`, `reason` (why it was suggested),
#'   and `note` (expressions that refer to the variable, or `NA_character_`
#'   when none). Each entry in `note` is formatted as
#'   \code{<table>.<name> (relevant)}, `(constraint)`, `(raw_relevant)`, or
#'   `(raw_constraint)`, separated by `", "`.
#' @export
suggest_sanitisation <- function(dict, terms = NULL) {
  validate_dict(dict, error = TRUE)

  terms_norm <- if (is.null(terms)) {
    normalise_pii_name(default_pii_terms())
  } else {
    if (!is.character(terms) || length(terms) == 0L ||
        anyNA(terms) || any(!nzchar(trimws(terms)))) {
      stop("`terms` must be a non-empty character vector with no missing or blank values.", call. = FALSE)
    }
    out <- unique(normalise_pii_name(trimws(terms)))
    if (!length(out) || any(!nzchar(out))) {
      stop("`terms` must contain at least one non-empty name term.", call. = FALSE)
    }
    out
  }

  rows <- list()
  n <- nrow(dict)
  if (n == 0L) {
    return(tibble::tibble(
      id = integer(), table = character(), name = character(),
      reason = character(), note = character()
    ))
  }

  for (i in seq_len(n)) {
    tbl_nm <- dict$table[i]
    nm <- dict$name[i]
    ext_i <- dict$ext[[i]] %||% list()

    reasons <- character()

    if (isTRUE(dict$unique[i])) {
      reasons <- c(reasons, "unique")
    }

    ext_id <- ext_i$identifier
    is_ext_id <- !is.null(ext_id) && length(ext_id) == 1L && !is.na(ext_id) &&
      tolower(trimws(as.character(ext_id))) %in% c("y", "yes", "true", "1")
    if (is_ext_id) {
      reasons <- c(reasons, "identifier")
    }

    rc_val <- tolower(trimws(as.character(ext_i$redcap_validation %||% "")))
    if (length(rc_val) == 1L && !is.na(rc_val) &&
        grepl("^(email|phone|zipcode|postalcode|ssn|mrn|vmrn|signature)", rc_val)) {
      reasons <- c(reasons, paste0("redcap_validation:", rc_val))
    }

    rc_ft <- tolower(trimws(as.character(ext_i$redcap_field_type %||% "")))
    if (length(rc_ft) == 1L && !is.na(rc_ft) && rc_ft == "notes") {
      reasons <- c(reasons, "redcap_field_type:notes")
    }

    if (isTRUE(ext_i$dhis2_confidential)) {
      reasons <- c(reasons, "dhis2_confidential")
    }

    if (isTRUE(dict$type[i] == "geopoint")) {
      reasons <- c(reasons, "geopoint")
    }

    norm_nm <- normalise_pii_name(nm)
    matched_terms <- terms_norm[vapply(
      terms_norm,
      function(tm) pii_token_match(norm_nm, tm),
      logical(1)
    )]
    if (length(matched_terms) > 0L) {
      reasons <- c(reasons, paste0("name_term:", matched_terms[1L]))
    }

    if (length(reasons) == 0L) next

    rows[[length(rows) + 1L]] <- list(
      table = tbl_nm,
      name = nm,
      reason = paste(reasons, collapse = "; "),
      note = build_pii_note(dict, i)
    )
  }

  if (length(rows) == 0L) {
    return(tibble::tibble(
      id = integer(), table = character(), name = character(),
      reason = character(), note = character()
    ))
  }

  out <- dplyr::bind_rows(lapply(rows, tibble::as_tibble))
  out <- tibble::tibble(
    id = seq_len(nrow(out)),
    table = as.character(out$table),
    name = as.character(out$name),
    reason = as.character(out$reason),
    note = as.character(out$note)
  )
  out
}

default_pii_terms <- function() {
  c(
    "id", "hhid", "mrn", "ssn", "name", "firstname", "lastname", "surname",
    "dob", "birth", "birthdate", "phone", "tel", "email",
    "address", "village", "facility", "clinic", "hospital", "postcode",
    "zipcode", "passport", "gps", "coord", "lat", "lon", "latitude",
    "longitude", "note", "comment", "remarks", "free_text"
  )
}

normalise_pii_name <- function(nm) {
  s <- gsub("([a-z0-9])([A-Z])", "\\1_\\2", as.character(nm))
  s <- tolower(s)
  s <- gsub("[^a-z0-9]+", "_", s)
  gsub("^_+|_+$", "", s)
}

pii_token_match <- function(nm_norm, term_norm) {
  if (!nzchar(nm_norm) || !nzchar(term_norm)) return(FALSE)
  nm_norm == term_norm ||
    startsWith(nm_norm, paste0(term_norm, "_")) ||
    endsWith(nm_norm, paste0("_", term_norm)) ||
    grepl(paste0("_", term_norm, "_"), nm_norm, fixed = TRUE)
}

escape_regex_literal <- function(x) {
  gsub("([][{}()+*^$.|\\\\?])", "\\\\\\1", as.character(x))
}

expr_mentions_var <- function(expr, var) {
  ast <- tryCatch(expr_parse(expr), error = function(e) NULL)
  if (!is.null(ast)) {
    return(var %in% ast_vars(ast))
  }
  pat <- paste0("(?<![A-Za-z0-9_])", escape_regex_literal(var), "(?![A-Za-z0-9_])")
  grepl(pat, expr, perl = TRUE)
}

build_pii_note <- function(dict, i) {
  tb <- dict$table[i]
  var <- dict$name[i]
  same <- which(dict$table == tb)
  out <- character()
  for (j in same) {
    for (ecol in c("relevant", "constraint")) {
      ex <- dict[[ecol]][j]
      if (!is.na(ex) && nzchar(trimws(ex)) && expr_mentions_var(ex, var)) {
        out <- c(out, sprintf("%s.%s (%s)", dict$table[j], dict$name[j], ecol))
      }
      raw_key <- paste0("raw_", ecol)
      ext_j <- dict$ext[[j]] %||% list()
      raw_ex <- ext_j[[raw_key]]
      if (!is.null(raw_ex) && length(raw_ex) == 1L && !is.na(raw_ex) &&
          nzchar(trimws(as.character(raw_ex))) &&
          expr_mentions_var(as.character(raw_ex), var)) {
        out <- c(out, sprintf("%s.%s (%s)", dict$table[j], dict$name[j], raw_key))
      }
    }
  }
  out <- unique(out)
  if (length(out) == 0L) NA_character_ else paste(out, collapse = ", ")
}

#' Sanitise selected variables in a dictionary
#'
#' Removes possible identifiers and other details from selected variables in a
#' \code{<wireframe_dict>}, so the dictionary can be shared safely or used to
#' generate synthetic data. For each selected variable, option lists (for
#' categorical variables, which are changed to `type = "text"`), `min`/`max`
#' bounds, and format-specific metadata that could contain identifiers are
#' removed. Variable names, labels, descriptions, and `relevant`/`constraint`
#' expressions are left unchanged.
#'
#' Use the `note` column from [suggest_sanitisation()] to check whether any
#' expressions refer to the variables you plan to sanitise.
#'
#' @param dict A \code{<wireframe_dict>} object.
#' @param vars A character vector of variable names, or a data frame with
#'   `table` and `name` columns (for example, a filtered result from
#'   [suggest_sanitisation()]).
#' @param table Optional table name to use with a character `vars` when the
#'   same variable name appears in more than one table. Do not use `table` when
#'   `vars` is a data frame, because the data frame already has a `table`
#'   column.
#'
#' @return The updated \code{<wireframe_dict>}. For each selected variable, a row
#'   with `action = "sanitised_pii"` is appended to
#'   `dict_meta(dict)$privacy_audit`, and `dict_meta(dict)$sanitised` is set to
#'   `TRUE`.
#' @export
apply_sanitisation <- function(dict, vars, table = NULL) {
  validate_dict(dict, error = TRUE)
  if (missing(vars)) {
    stop("`vars` must be a character vector of variable names or a data frame with `table` and `name` columns.", call. = FALSE)
  }

  if (is.data.frame(vars)) {
    if (!all(c("table", "name") %in% names(vars))) {
      stop("`vars` data frame must contain `table` and `name` columns.", call. = FALSE)
    }
    if (!is.null(table)) {
      stop("`table` cannot be supplied when `vars` is a data frame.", call. = FALSE)
    }
    sel <- unique(data.frame(
      table = as.character(vars$table),
      name = as.character(vars$name),
      stringsAsFactors = FALSE
    ))
    if (nrow(sel) == 0L) {
      stop("No variables selected for sanitisation.", call. = FALSE)
    }
  } else if (is.character(vars)) {
    if (length(vars) == 0L || anyNA(vars) || any(!nzchar(trimws(vars)))) {
      stop("`vars` must be a non-empty character vector with no missing or blank values.", call. = FALSE)
    }
    vars <- unique(trimws(vars))
    if (!is.null(table)) {
      if (!is.character(table) || length(table) != 1L || is.na(table) ||
          !nzchar(trimws(table))) {
        stop("`table` must be a single non-empty string.", call. = FALSE)
      }
      table <- trimws(table)
      if (!table %in% dict$table) {
        stop(sprintf("Variable(s) not found: %s", paste(paste0(table, ".", vars), collapse = ", ")), call. = FALSE)
      }
      sel <- data.frame(
        table = rep(table, length(vars)),
        name = vars,
        stringsAsFactors = FALSE
      )
    } else {
      has_match <- vapply(vars, function(v) any(dict$name == v), logical(1))
      if (any(!has_match)) {
        stop(sprintf(
          "Variable(s) not found: %s",
          paste(vars[!has_match], collapse = ", ")
        ), call. = FALSE)
      }
      ambiguous <- vars[vapply(vars, function(v) {
        length(unique(dict$table[dict$name == v])) > 1L
      }, logical(1))]
      if (length(ambiguous) > 0L) {
        stop(sprintf(
          "Variable name(s) found in multiple tables: %s. Supply `table` to disambiguate.",
          paste(ambiguous, collapse = ", ")
        ), call. = FALSE)
      }
      sel_tables <- vapply(vars, function(v) {
        unique(dict$table[dict$name == v])[1L]
      }, character(1))
      sel <- data.frame(table = sel_tables, name = vars, stringsAsFactors = FALSE)
    }
  } else {
    stop("`vars` must be a character vector of variable names or a data frame with `table` and `name` columns.", call. = FALSE)
  }

  key_dict <- paste(dict$table, dict$name, sep = "\x1f")
  key_sel <- paste(sel$table, sel$name, sep = "\x1f")
  missing_sel <- !key_sel %in% key_dict
  if (any(missing_sel)) {
    stop(sprintf(
      "Variable(s) not found: %s",
      paste(paste0(sel$table[missing_sel], ".", sel$name[missing_sel]), collapse = ", ")
    ), call. = FALSE)
  }
  idx <- match(key_sel, key_dict)

  langs <- detect_dict_langs(dict)
  audit_rows <- list()
  for (k in seq_along(idx)) {
    i <- idx[k]
    opt <- dict$options[[i]]
    n_opts <- if (is.data.frame(opt)) nrow(opt) else 0L
    if (n_opts > 0L) {
      dict$options[[i]] <- empty_options(langs)
      dict$type[i] <- "text"
      dict$choice_list[i] <- NA_character_
    } else {
      dict$options[[i]] <- empty_options(langs)
    }

    had_bounds <- (!is.na(dict$min[i]) && nzchar(trimws(dict$min[i]))) ||
      (!is.na(dict$max[i]) && nzchar(trimws(dict$max[i])))
    dict$min[i] <- NA_character_
    dict$max[i] <- NA_character_

    ext_i <- dict$ext[[i]] %||% list()
    keep_keys <- pii_safe_ext_keys()
    dropped <- setdiff(names(ext_i), keep_keys)
    dict$ext[[i]] <- ext_i[intersect(names(ext_i), keep_keys)]

    audit_rows[[k]] <- tibble::tibble(
      table = dict$table[i],
      name = dict$name[i],
      action = "sanitised_pii",
      detail = sprintf(
        "Cleared %d option(s); cleared bounds: %s; removed %d non-structural ext field(s)",
        n_opts, if (had_bounds) "yes" else "no", length(dropped)
      )
    )
  }

  new_audit <- dplyr::bind_rows(audit_rows)
  meta <- dict_meta(dict)
  old_audit <- meta$privacy_audit
  if (is.data.frame(old_audit) &&
      all(c("table", "name", "action", "detail") %in% names(old_audit))) {
    meta$privacy_audit <- dplyr::bind_rows(old_audit, new_audit)
  } else {
    meta$privacy_audit <- new_audit
  }
  meta$sanitised <- TRUE
  attr(dict, "meta") <- meta

  dict
}

pii_safe_ext_keys <- function() {
  c(
    "raw_name", "redcap_field_type", "redcap_validation", "redcap_form_name",
    "redcap_section_header", "redcap_matrix_group", "datadict_type", "primary_key",
    "dhis2_entity", "dhis2_value_type", "dhis2_uid", "dhis2_domain_type",
    "dhis2_aggregation_type", "godata_template", "godata_answer_type",
    "cdisc_item_oid", "cdisc_data_type", "cdisc_origin_type",
    "raw_relevant", "raw_constraint"
  )
}
