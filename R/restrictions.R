# Internal name heuristics shared by restriction suggestions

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

RULE_REQUIRED_COLS <- c("table", "name", "restriction_type", "value")
RULE_TYPES <- c("relevant", "constraint", "min", "max")
RULE_BOUNDED_TYPES <- c("integer", "decimal", "date", "datetime")

normalise_optional_rule_chr <- function(x, n, col_name) {
  if (is.null(x)) return(rep(NA_character_, n))
  if (is.character(x)) return(as.character(x))
  if (is.logical(x) && all(is.na(x))) return(rep(NA_character_, length(x)))
  stop(sprintf("`rules$%s` must be character.", col_name), call. = FALSE)
}

validate_restriction_rules <- function(dict, rules) {
  if (!is.data.frame(rules)) {
    stop("`rules` must be a data frame.", call. = FALSE)
  }
  missing_req <- setdiff(RULE_REQUIRED_COLS, names(rules))
  if (length(missing_req) > 0L) {
    stop(sprintf(
      "`rules` is missing required column(s): %s.",
      paste(missing_req, collapse = ", ")
    ), call. = FALSE)
  }
  for (cn in RULE_REQUIRED_COLS) {
    col <- rules[[cn]]
    if (!is.character(col)) {
      if (all(is.na(col))) next
      bad_row <- which(!is.na(col))[1L]
      stop(sprintf("Rule row %d: `%s` must be a non-empty string.", bad_row, cn), call. = FALSE)
    }
  }

  n <- nrow(rules)
  reason <- normalise_optional_rule_chr(
    if ("reason" %in% names(rules)) rules$reason else NULL,
    n, "reason"
  )
  cmsg <- normalise_optional_rule_chr(
    if ("constraint_message" %in% names(rules)) rules$constraint_message else NULL,
    n, "constraint_message"
  )

  out_table <- character(n)
  out_name <- character(n)
  out_type <- character(n)
  out_value <- character(n)
  out_reason <- rep(NA_character_, n)
  out_cmsg <- rep(NA_character_, n)
  seen_bounds <- character()

  if (n == 0L) {
    return(tibble::tibble(
      table = character(), name = character(), restriction_type = character(),
      value = character(), reason = character(), constraint_message = character()
    ))
  }

  for (i in seq_len(n)) {
    tb <- rules$table[i]
    nm <- rules$name[i]
    rt_raw <- rules$restriction_type[i]
    val_raw <- rules$value[i]

    if (is.na(tb) || !nzchar(trimws(as.character(tb)))) {
      stop(sprintf("Rule row %d: `table` must be a non-empty string.", i), call. = FALSE)
    }
    if (is.na(nm) || !nzchar(trimws(as.character(nm)))) {
      stop(sprintf("Rule row %d: `name` must be a non-empty string.", i), call. = FALSE)
    }
    tb <- trimws(as.character(tb))
    nm <- trimws(as.character(nm))

    if (is.na(rt_raw) || !nzchar(trimws(as.character(rt_raw)))) {
      stop(sprintf("Rule row %d: `restriction_type` must be a non-empty string.", i), call. = FALSE)
    }
    rt <- tolower(trimws(as.character(rt_raw)))
    if (!rt %in% RULE_TYPES) {
      stop(sprintf(
        "Rule row %d: invalid `restriction_type` '%s'. Must be one of: %s.",
        i, as.character(rt_raw), paste(RULE_TYPES, collapse = ", ")
      ), call. = FALSE)
    }

    if (is.na(val_raw) || !nzchar(trimws(as.character(val_raw)))) {
      stop(sprintf("Rule row %d: `value` must be a non-empty string.", i), call. = FALSE)
    }
    val <- trimws(as.character(val_raw))

    idx <- which(dict$table == tb & dict$name == nm)
    if (length(idx) == 0L) {
      stop(sprintf(
        "Rule row %d: variable '%s.%s' was not found in the dictionary.",
        i, tb, nm
      ), call. = FALSE)
    }
    target_type <- dict$type[idx[1L]]

    if (rt %in% c("relevant", "constraint")) {
      ast <- tryCatch(expr_parse(val), error = function(e) e)
      if (inherits(ast, "error")) {
        stop(sprintf(
          "Rule row %d: invalid `%s` expression '%s': %s",
          i, rt, val, conditionMessage(ast)
        ), call. = FALSE)
      }
      refs <- ast_vars(ast)
      unknown <- setdiff(refs, dict$name[dict$table == tb])
      if (length(unknown) > 0L) {
        stop(sprintf(
          "Rule row %d: `%s` expression references unknown variable(s) in table '%s': %s",
          i, rt, tb, paste(unknown, collapse = ", ")
        ), call. = FALSE)
      }
    } else {
      if (!target_type %in% RULE_BOUNDED_TYPES) {
        stop(sprintf(
          "Rule row %d: `%s` is not valid for variable '%s' of type '%s'.",
          i, rt, nm, target_type
        ), call. = FALSE)
      }
      if (is.null(parse_bound_value(val, target_type))) {
        stop(sprintf(
          "Rule row %d: invalid `%s` value '%s' for %s variable '%s'.",
          i, rt, val, target_type, nm
        ), call. = FALSE)
      }
    }

    rs <- reason[i]
    if (!is.na(rs) && !nzchar(trimws(rs))) rs <- NA_character_
    cm <- cmsg[i]
    if (!is.na(cm)) {
      if (!nzchar(trimws(cm))) {
        stop(sprintf(
          "Rule row %d: `constraint_message` must be a non-empty string or NA.", i
        ), call. = FALSE)
      }
      if (rt != "constraint") {
        stop(sprintf(
          "Rule row %d: `constraint_message` is only allowed when `restriction_type` is 'constraint'.",
          i
        ), call. = FALSE)
      }
    }

    if (rt %in% c("min", "max")) {
      key <- paste(tb, nm, rt, sep = "\x1f")
      if (key %in% seen_bounds) {
        stop(sprintf(
          "Rule row %d: duplicate `%s` rule for variable '%s.%s'.",
          i, rt, tb, nm
        ), call. = FALSE)
      }
      seen_bounds <- c(seen_bounds, key)
    }

    out_table[i] <- tb
    out_name[i] <- nm
    out_type[i] <- rt
    out_value[i] <- val
    out_reason[i] <- rs
    out_cmsg[i] <- if (is.na(cm)) NA_character_ else trimws(cm)
  }

  tibble::tibble(
    table = out_table,
    name = out_name,
    restriction_type = out_type,
    value = out_value,
    reason = out_reason,
    constraint_message = out_cmsg
  )
}

combine_rule_and <- function(parts) {
  parts <- trimws(as.character(parts))
  if (length(parts) == 1L) return(parts)
  paste0("(", parts, ")", collapse = " and ")
}

#' Apply restriction rules to a dictionary
#'
#' Writes user-selected rules (from \code{suggest_restrictions()} or a
#' manually constructed data frame) into a \code{<wireframe_dict>}. Rules must
#' contain \code{table}, \code{name}, \code{restriction_type}, and
#' \code{value}; optional columns are \code{reason} and
#' \code{constraint_message}. Validation errors identify the offending row and
#' reason. Existing \code{constraint}/\code{relevant} values are combined with
#' \code{and}; a single warning lists all appended existing expressions.
#' Existing \code{min}/\code{max} values are overwritten. When selected
#' constraint rows supply \code{constraint_message}, unique non-NA messages are
#' joined with \code{"; "} and replace the existing message; if none are
#' supplied the existing message is left unchanged. Extra columns (such as
#' \code{id}/\code{note} from \code{suggest_restrictions()}) are ignored.
#'
#' @param dict A \code{<wireframe_dict>} object.
#' @param rules A data frame of rules with required columns \code{table},
#'   \code{name}, \code{restriction_type} (\code{"relevant"},
#'   \code{"constraint"}, \code{"min"}, \code{"max"}), and \code{value};
#'   optional \code{reason} and \code{constraint_message} (only allowed on
#'   \code{constraint} rows).
#'
#' @return The updated \code{<wireframe_dict>}.
#' @export
apply_restrictions <- function(dict, rules) {
  validate_dict(dict, error = TRUE)
  rr <- validate_restriction_rules(dict, rules)
  if (nrow(rr) == 0L) return(dict)

  keys <- unique(paste(rr$table, rr$name, sep = "\x1f"))
  append_notes <- character()

  for (key in keys) {
    sub <- rr[paste(rr$table, rr$name, sep = "\x1f") == key, , drop = FALSE]
    tb <- sub$table[1L]
    nm <- sub$name[1L]
    i <- which(dict$table == tb & dict$name == nm)[1L]

    cons <- sub[sub$restriction_type == "constraint", , drop = FALSE]
    if (nrow(cons) > 0L) {
      existing <- dict$constraint[i]
      parts <- cons$value
      if (!is_blank(existing)) {
        append_notes <- c(append_notes, sprintf("%s.%s (`constraint`)", tb, nm))
        parts <- c(existing, parts)
      }
      dict$constraint[i] <- combine_rule_and(parts)
      msgs <- cons$constraint_message[!is.na(cons$constraint_message) & nzchar(trimws(cons$constraint_message))]
      if (length(msgs) > 0L) {
        dict$constraint_message[i] <- paste(unique(trimws(msgs)), collapse = "; ")
      }
    }

    rel <- sub[sub$restriction_type == "relevant", , drop = FALSE]
    if (nrow(rel) > 0L) {
      existing <- dict$relevant[i]
      parts <- rel$value
      if (!is_blank(existing)) {
        append_notes <- c(append_notes, sprintf("%s.%s (`relevant`)", tb, nm))
        parts <- c(existing, parts)
      }
      dict$relevant[i] <- combine_rule_and(parts)
    }

    mins <- sub[sub$restriction_type == "min", , drop = FALSE]
    if (nrow(mins) > 0L) dict$min[i] <- mins$value[1L]

    maxs <- sub[sub$restriction_type == "max", , drop = FALSE]
    if (nrow(maxs) > 0L) dict$max[i] <- maxs$value[1L]
  }

  if (length(append_notes) > 0L) {
    warning(sprintf(
      "Appending to existing restriction(s) with `and`: %s.",
      paste(append_notes, collapse = ", ")
    ), call. = FALSE)
  }

  validate_dict(dict, error = TRUE)
  dict
}

empty_rule_tibble <- function() {
  tibble::tibble(
    table = character(), name = character(), restriction_type = character(),
    value = character(), reason = character(), constraint_message = character()
  )
}

format_existing_rule_note <- function(dict, i, restriction_type) {
  existing <- dict[[restriction_type]][i]
  if (is_blank(existing)) return(NA_character_)
  sprintf("Existing %s: %s", restriction_type, as.character(existing))
}

format_restriction_suggestions <- function(dict, rr) {
  if (nrow(rr) == 0L) {
    return(tibble::tibble(
      id = integer(), table = character(), name = character(),
      restriction_type = character(), value = character(),
      reason = character(), note = character(),
      constraint_message = character()
    ))
  }
  keys <- paste(dict$table, dict$name, sep = "\x1f")
  row_idx <- match(paste(rr$table, rr$name, sep = "\x1f"), keys)
  notes <- vapply(seq_len(nrow(rr)), function(k) {
    format_existing_rule_note(dict, row_idx[k], rr$restriction_type[k])
  }, character(1))
  tibble::tibble(
    id = seq_len(nrow(rr)),
    table = as.character(rr$table),
    name = as.character(rr$name),
    restriction_type = as.character(rr$restriction_type),
    value = as.character(rr$value),
    reason = as.character(rr$reason),
    note = as.character(notes),
    constraint_message = as.character(rr$constraint_message)
  )
}

resolve_restriction_data <- function(dict, x) {
  if (is.null(x)) return(list())
  if (is.data.frame(x)) {
    tbls <- unique(dict$table)
    nm <- if ("main" %in% tbls) "main" else tbls[1L]
    return(stats::setNames(list(x), nm))
  }
  if (is.list(x) && length(x) > 0L && all(vapply(x, is.data.frame, logical(1)))) {
    nms <- names(x)
    if (is.null(nms) || any(is_blank(nms))) {
      stop("`x` must be a data frame or a named list of data frames.", call. = FALSE)
    }
    return(x)
  }
  stop("`x` must be a data frame or a named list of data frames.", call. = FALSE)
}

observed_var_bounds <- function(col, type) {
  na_vals <- attr(col, "na_values", exact = TRUE)
  if (type %in% c("integer", "decimal")) {
    if (!is.numeric(col) || inherits(col, c("Date", "POSIXct", "POSIXlt", "difftime"))) {
      return(NULL)
    }
    vals <- suppressWarnings(as.numeric(col[!is.na(col) & is.finite(col)]))
    if (!is.null(na_vals)) vals <- vals[!vals %in% na_vals]
    if (length(vals) == 0L) return(NULL)
    lo <- min(vals)
    hi <- max(vals)
    if (!(lo < hi)) return(NULL)
    if (type == "integer") {
      lo <- floor(lo)
      hi <- ceiling(hi)
    } else {
      rng_d <- hi - lo
      if (!(rng_d > 0 && rng_d < 1e-2)) {
        lo <- floor(lo * 1e4) / 1e4
        hi <- ceiling(hi * 1e4) / 1e4
      }
    }
    if (!(lo < hi)) return(NULL)
    return(list(
      lo = format(lo, digits = 15L, scientific = FALSE, trim = TRUE),
      hi = format(hi, digits = 15L, scientific = FALSE, trim = TRUE)
    ))
  }
  if (type == "date") {
    if (!inherits(col, "Date") || inherits(col, c("POSIXct", "POSIXlt"))) return(NULL)
    vals <- col[!is.na(col)]
    if (length(vals) < 2L) return(NULL)
    lo <- min(vals)
    hi <- max(vals)
    if (!(lo < hi)) return(NULL)
    return(list(lo = format(lo, "%Y-%m-%d"), hi = format(hi, "%Y-%m-%d")))
  }
  if (type == "datetime") {
    if (!inherits(col, c("POSIXct", "POSIXlt"))) return(NULL)
    vals <- col[!is.na(col)]
    if (length(vals) < 2L) return(NULL)
    lo <- min(vals)
    hi <- max(vals)
    if (!(lo < hi)) return(NULL)
    return(list(
      lo = format(lo, "%Y-%m-%dT%H:%M:%S"),
      hi = format(hi, "%Y-%m-%dT%H:%M:%S")
    ))
  }
  NULL
}

rule_name_has_token <- function(nm, terms) {
  norm <- normalise_pii_name(nm)
  any(vapply(terms, function(tm) {
    pii_token_match(norm, normalise_pii_name(tm))
  }, logical(1)))
}

DSL_RESERVED_WORDS <- c("and", "or", "not", "in", "is_na", "contains", "true", "false")

valid_dsl_ident <- function(nm) {
  grepl("^[A-Za-z_][A-Za-z0-9_.]*$", nm) && !tolower(nm) %in% DSL_RESERVED_WORDS
}

match_yes_no_codes <- function(opt_df) {
  if (is.null(opt_df) || !is.data.frame(opt_df) || nrow(opt_df) == 0L) return(NULL)
  code_low <- tolower(trimws(as.character(opt_df$option_code)))
  lbl_low <- tolower(trimws(as.character(opt_df$option_label)))
  yes_set <- c("yes", "y", "true", "1")
  no_set <- c("no", "n", "false", "0")
  yes_idx <- which(code_low %in% yes_set | lbl_low %in% yes_set)
  no_idx <- which(code_low %in% no_set | lbl_low %in% no_set)
  if (length(yes_idx) == 0L || length(no_idx) == 0L) return(NULL)
  list(
    yes = as.character(opt_df$option_code[yes_idx[1L]]),
    no = as.character(opt_df$option_code[no_idx[1L]])
  )
}

yes_no_followup_match <- function(follow_name, yn_name) {
  nf <- normalise_pii_name(follow_name)
  ny <- normalise_pii_name(yn_name)
  if (pii_token_match(nf, ny)) return(TRUE)
  if (grepl("vaccin|immuni", ny) &&
      any(vapply(c("dose", "doses"), function(tm) pii_token_match(nf, tm), logical(1)))) {
    return(TRUE)
  }
  FALSE
}

yes_no_polarity_no <- function(follow_name) {
  nf <- normalise_pii_name(follow_name)
  any(vapply(c("reason", "why", "not", "no"), function(tm) {
    pii_token_match(nf, tm)
  }, logical(1)))
}

build_default_restriction_rules <- function(dict, x = NULL) {
  x_tables <- resolve_restriction_data(dict, x)
  rows <- list()
  add_rule <- function(table, name, restriction_type, value, reason) {
    rows[[length(rows) + 1L]] <<- list(
      table = table, name = name, restriction_type = restriction_type,
      value = value, reason = reason
    )
  }

  tbls <- unique(dict$table)
  observed_keys <- character()

  # Observed bounds from optional source data
  for (tb in tbls) {
    idxs <- which(dict$table == tb)
    src <- x_tables[[tb]]
    if (is.null(src) || !is.data.frame(src)) next
    for (idx in idxs) {
      nm <- dict$name[idx]
      if (!nm %in% names(src)) next
      b <- observed_var_bounds(src[[nm]], dict$type[idx])
      if (is.null(b)) next
      key <- paste(tb, nm, sep = "\x1f")
      observed_keys <- c(observed_keys, key)
      if (!is.null(b$lo)) add_rule(tb, nm, "min", b$lo, "observed range")
      if (!is.null(b$hi)) add_rule(tb, nm, "max", b$hi, "observed range")
    }
  }

  # Fixed age/month bounds (suppressed by observed bounds for the same variable)
  for (tb in tbls) {
    idxs <- which(dict$table == tb)
    for (idx in idxs) {
      nm <- dict$name[idx]
      tp <- dict$type[idx]
      key <- paste(tb, nm, sep = "\x1f")
      if (key %in% observed_keys) next
      if (!tp %in% c("integer", "decimal")) next
      if (rule_name_has_token(nm, "age")) {
        add_rule(tb, nm, "min", "0", "heuristic: age bounds")
        add_rule(tb, nm, "max", "120", "heuristic: age bounds")
      } else if (rule_name_has_token(nm, c("month", "months"))) {
        add_rule(tb, nm, "min", "0", "heuristic: month bounds")
        add_rule(tb, nm, "max", "12", "heuristic: month bounds")
      }
    }
  }

  # Sex-to-pregnancy relevance
  for (tb in tbls) {
    idxs <- which(dict$table == tb)
    col_names <- dict$name[idxs]
    types <- dict$type[idxs]
    opts <- dict$options[idxs]
    sex_idx <- match_sex_col(col_names)
    if (!is.na(sex_idx) && isTRUE(types[sex_idx] == "select_one") &&
        valid_dsl_ident(col_names[sex_idx])) {
      fem_val <- match_female_val(opts[[sex_idx]])
      if (!is.null(fem_val)) {
        preg_idx <- which(is_preg_col(col_names))
        for (p in preg_idx) {
          if (p != sex_idx) {
            add_rule(
              tb, col_names[p], "relevant",
              sprintf("%s == %s", col_names[sex_idx], format_lit_dsl(fem_val)),
              "heuristic: sex-pregnancy"
            )
          }
        }
      }
    }
  }

  # Date-pair ordering constraints
  for (tb in tbls) {
    idxs <- which(dict$table == tb)
    find_role <- function(tokens) {
      for (idx in idxs) {
        nm <- dict$name[idx]
        if (dict$type[idx] %in% c("date", "datetime") &&
            valid_dsl_ident(nm) &&
            rule_name_has_token(nm, tokens)) {
          return(idx)
        }
      }
      NA_integer_
    }
    adm <- find_role("admission")
    dis <- find_role("discharge")
    if (!is.na(adm) && !is.na(dis) && adm != dis) {
      add_rule(
        tb, dict$name[dis], "constraint",
        sprintf("%s >= %s", dict$name[dis], dict$name[adm]),
        "heuristic: admission/discharge dates"
      )
    }
    bir <- find_role("birth")
    dea <- find_role("death")
    if (!is.na(bir) && !is.na(dea) && bir != dea) {
      add_rule(
        tb, dict$name[dea], "constraint",
        sprintf("%s >= %s", dict$name[dea], dict$name[bir]),
        "heuristic: birth/death dates"
      )
    }
  }

  # Yes/no follow-up relevance
  for (tb in tbls) {
    idxs <- which(dict$table == tb)
    if (length(idxs) < 2L) next
    for (pos in seq_along(idxs)) {
      i <- idxs[pos]
      nm <- dict$name[i]
      tp <- dict$type[i]
      if (!valid_dsl_ident(nm)) next
      yn_yes <- NULL
      yn_no <- NULL
      if (identical(unname(as.character(tp)), "boolean")) {
        yn_yes <- sprintf("%s == true", nm)
        yn_no <- sprintf("%s == false", nm)
      } else if (identical(unname(as.character(tp)), "select_one")) {
        codes <- match_yes_no_codes(dict$options[[i]])
        if (!is.null(codes)) {
          yn_yes <- sprintf("%s == %s", nm, format_lit_dsl(codes$yes))
          yn_no <- sprintf("%s == %s", nm, format_lit_dsl(codes$no))
        }
      }
      if (is.null(yn_yes) || pos >= length(idxs)) next
      for (q in (pos + 1L):length(idxs)) {
        j <- idxs[q]
        fname <- dict$name[j]
        if (!valid_dsl_ident(fname)) next
        if (!yes_no_followup_match(fname, nm)) next
        val <- if (yes_no_polarity_no(fname)) yn_no else yn_yes
        add_rule(tb, fname, "relevant", val, "heuristic: yes/no follow-up")
      }
    }
  }

  if (length(rows) == 0L) return(empty_rule_tibble())
  out <- dplyr::bind_rows(lapply(rows, tibble::as_tibble))
  key <- paste(out$table, out$name, out$restriction_type, out$value, sep = "\x1f")
  out <- out[!duplicated(key), , drop = FALSE]
  out$constraint_message <- rep(NA_character_, nrow(out))
  tibble::tibble(
    table = as.character(out$table),
    name = as.character(out$name),
    restriction_type = as.character(out$restriction_type),
    value = as.character(out$value),
    reason = as.character(out$reason),
    constraint_message = as.character(out$constraint_message)
  )
}

#' Suggest restriction rules for a dictionary
#'
#' Returns reviewable, numbered suggestions for \code{relevant},
#' \code{constraint}, \code{min}, and \code{max} rules after
#' \code{gen_dict()}. Built-in defaults include observed bounds from
#' \code{x}, age bounds (0-120), month bounds (0-12), sex-to-pregnancy
#' relevance, date-pair ordering (admission/discharge and birth/death), and
#' yes/no follow-up relevance. Supplying \code{rules} replaces the built-in
#' heuristics with user-provided rules and ignores \code{x}. For observed
#' bounds, a data-frame \code{x} is matched to \code{"main"} (or the first
#' dictionary table); a named list is matched by table name. Missing
#' tables/columns, single unique values, and source columns whose class does not
#' match the dictionary type are skipped. Suggestions are emitted in rule
#' category order (observed bounds, fixed bounds, sex-pregnancy, date pairs,
#' yes/no follow-up), then dictionary row order within each category, with
#' duplicates removed.
#'
#' The shared rule dataframe requires columns \code{table}, \code{name},
#' \code{restriction_type} (\code{"relevant"}, \code{"constraint"},
#' \code{"min"}, \code{"max"}), and \code{value}; optional columns are
#' \code{reason} (defaults to \code{"user-supplied"} for user rules) and
#' \code{constraint_message} (only allowed on \code{constraint} rows).
#' User-supplied rules are validated and errors identify the offending row
#' and reason.
#'
#' @param dict A \code{<wireframe_dict>} object.
#' @param x Optional source data frame or named list of data frames used to
#'   derive observed \code{min}/\code{max} bounds. Ignored when \code{rules}
#'   is supplied.
#' @param rules Optional rule data frame with required columns \code{table},
#'   \code{name}, \code{restriction_type}, \code{value}, and optional
#'   \code{reason}, \code{constraint_message}. When supplied, replaces
#'   built-in heuristics.
#'
#' @return A tibble with columns \code{id} (sequential integer), \code{table},
#'   \code{name}, \code{restriction_type}, \code{value}, \code{reason},
#'   \code{note} (existing target values formatted as
#'   \code{"Existing <restriction_type>: <value>"}, or \code{NA_character_}),
#'   and \code{constraint_message}.
#' @export
suggest_restrictions <- function(dict, x = NULL, rules = NULL) {
  validate_dict(dict, error = TRUE)
  if (!is.null(rules)) {
    rr <- validate_restriction_rules(dict, rules)
    rr$reason[is.na(rr$reason)] <- "user-supplied"
    return(format_restriction_suggestions(dict, rr))
  }
  rr <- build_default_restriction_rules(dict, x)
  format_restriction_suggestions(dict, rr)
}
