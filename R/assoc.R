ASSOC_SCHEMA_VERSION <- "0.1"
ASSOC_TYPES <- c("integer", "decimal", "date", "datetime", "boolean", "select_one")
ASSOC_CATEGORICAL_TYPES <- c("boolean", "select_one")
ASSOC_MEASURES <- c("odds_ratio", "spearman", "cramers_v", "correlation_ratio")

empty_assoc_categories <- function() {
  tibble::tibble(code = character(), probability = numeric())
}

empty_assoc_quantiles <- function() {
  list(probs = numeric(), values = numeric())
}

empty_assoc_marginals <- function() {
  tibble::tibble(
    name = character(),
    type = character(),
    missing_rate = numeric(),
    categories = list(),
    quantiles = list()
  )
}

empty_assoc_associations <- function() {
  tibble::tibble(
    from = character(),
    to = character(),
    latent_correlation = numeric(),
    measure = character(),
    estimate = numeric()
  )
}

empty_assoc_audit <- function() {
  tibble::tibble(
    table = character(),
    name = character(),
    action = character(),
    detail = character()
  )
}

normalise_assoc_marginals <- function(x) {
  if (is.null(x)) return(empty_assoc_marginals())
  if (!is.data.frame(x)) return(empty_assoc_marginals())
  x <- tibble::as_tibble(x)
  if (!"name" %in% names(x)) x$name <- character(nrow(x))
  if (!"type" %in% names(x)) x$type <- character(nrow(x))
  if (!"missing_rate" %in% names(x)) x$missing_rate <- numeric(nrow(x))
  if (!"categories" %in% names(x)) x$categories <- replicate(nrow(x), empty_assoc_categories(), simplify = FALSE)
  if (!"quantiles" %in% names(x)) x$quantiles <- replicate(nrow(x), empty_assoc_quantiles(), simplify = FALSE)
  x$name <- as.character(x$name)
  x$type <- as.character(x$type)
  x$missing_rate <- as.numeric(x$missing_rate)
  x$categories <- lapply(as.list(x$categories), function(el) {
    if (is.null(el) || !is.data.frame(el)) empty_assoc_categories()
    else normalise_assoc_categories(el)
  })
  x$quantiles <- lapply(as.list(x$quantiles), function(el) {
    if (is.null(el) || !is.list(el)) empty_assoc_quantiles()
    else list(
      probs = as.numeric(el$probs %||% numeric()),
      values = el$values %||% numeric()
    )
  })
  x[, c("name", "type", "missing_rate", "categories", "quantiles"), drop = FALSE]
}

normalise_assoc_categories <- function(x) {
  if (!is.data.frame(x) || nrow(x) == 0L) return(empty_assoc_categories())
  x <- tibble::as_tibble(x)
  if (!"code" %in% names(x)) x$code <- rep(NA_character_, nrow(x))
  if (!"probability" %in% names(x)) x$probability <- rep(NA_real_, nrow(x))
  codes <- if (is.logical(x$code)) {
    ifelse(is.na(x$code), NA_character_, ifelse(x$code, "true", "false"))
  } else {
    as.character(x$code)
  }
  tibble::tibble(code = codes, probability = as.numeric(x$probability))
}

normalise_assoc_associations <- function(x) {
  if (is.null(x)) return(empty_assoc_associations())
  if (!is.data.frame(x)) return(empty_assoc_associations())
  x <- tibble::as_tibble(x)
  if (!"from" %in% names(x)) x$from <- character(nrow(x))
  if (!"to" %in% names(x)) x$to <- character(nrow(x))
  if (!"latent_correlation" %in% names(x)) x$latent_correlation <- numeric(nrow(x))
  if (!"measure" %in% names(x)) x$measure <- rep(NA_character_, nrow(x))
  if (!"estimate" %in% names(x)) x$estimate <- rep(NA_real_, nrow(x))
  tibble::tibble(
    from = as.character(x$from),
    to = as.character(x$to),
    latent_correlation = as.numeric(x$latent_correlation),
    measure = as.character(x$measure),
    estimate = as.numeric(x$estimate)
  )
}

new_wireframe_assoc <- function(tables = list(), meta = list(), privacy = list()) {
  if (!is.list(tables)) tables <- list()
  if (is.null(names(tables)) && length(tables) > 0L) names(tables) <- rep("", length(tables))
  tables_out <- lapply(tables, function(tbl) {
    if (!is.list(tbl)) tbl <- list()
    list(
      marginals = normalise_assoc_marginals(tbl$marginals),
      associations = normalise_assoc_associations(tbl$associations)
    )
  })
  if (length(tables) > 0L) names(tables_out) <- names(tables)

  meta_defaults <- list(
    generator = "wireframe",
    generator_version = NA_character_,
    source_format = NA_character_
  )
  meta_out <- meta_defaults
  if (is.list(meta)) {
    for (k in names(meta)) meta_out[[k]] <- meta[[k]]
  }

  privacy_out <- list(sanitised = FALSE, audit = empty_assoc_audit())
  if (is.list(privacy)) {
    if (!is.null(privacy$sanitised)) privacy_out$sanitised <- isTRUE(privacy$sanitised)
    if (!is.null(privacy$audit)) {
      if (is.data.frame(privacy$audit)) {
        privacy_out$audit <- privacy$audit
      } else if (is.list(privacy$audit)) {
        privacy_out$audit <- dplyr::bind_rows(privacy$audit)
      }
    }
  }
  if (!is.data.frame(privacy_out$audit)) privacy_out$audit <- empty_assoc_audit()
  need_audit <- c("table", "name", "action", "detail")
  for (cn in need_audit) {
    if (!cn %in% names(privacy_out$audit)) privacy_out$audit[[cn]] <- rep(NA_character_, nrow(privacy_out$audit))
  }
  privacy_out$audit <- tibble::as_tibble(privacy_out$audit[, need_audit, drop = FALSE])
  for (cn in need_audit) privacy_out$audit[[cn]] <- as.character(privacy_out$audit[[cn]])

  structure(
    list(
      schema_version = ASSOC_SCHEMA_VERSION,
      meta = meta_out,
      tables = tables_out,
      privacy = privacy_out
    ),
    class = c("wireframe_assoc", "list")
  )
}

validate_assoc <- function(assoc, dict = NULL, error = TRUE) {
  errs <- character()
  add_err <- function(msg) errs <<- c(errs, msg)

  if (!inherits(assoc, "wireframe_assoc") || !is.list(assoc)) {
    add_err("Association object must be a <wireframe_assoc>.")
  } else {
    sv <- assoc$schema_version
    if (!is.character(sv) || length(sv) != 1L || is.na(sv) || !identical(sv, ASSOC_SCHEMA_VERSION)) {
      add_err(sprintf(
        "Unsupported association schema version '%s'. Expected '%s'.",
        if (length(sv) == 0L || is.na(sv)) "NA" else as.character(sv)[1L],
        ASSOC_SCHEMA_VERSION
      ))
    }

    if (!is.list(assoc$meta)) add_err("`meta` must be a list.")
    if (!is.list(assoc$privacy)) {
      add_err("`privacy` must be a list.")
    } else {
      if (!is.logical(assoc$privacy$sanitised) || length(assoc$privacy$sanitised) != 1L ||
          is.na(assoc$privacy$sanitised)) {
        add_err("`privacy$sanitised` must be TRUE or FALSE.")
      }
      if (!is.data.frame(assoc$privacy$audit) ||
          !all(c("table", "name", "action", "detail") %in% names(assoc$privacy$audit))) {
        add_err("`privacy$audit` must be a data frame with `table`, `name`, `action`, `detail` columns.")
      } else if (nrow(assoc$privacy$audit) > 0L) {
        aud <- assoc$privacy$audit
        bad_audit <- any(is.na(aud$table) | !nzchar(trimws(as.character(aud$table)))) ||
          any(is.na(aud$name) | !nzchar(trimws(as.character(aud$name)))) ||
          any(is.na(aud$action) | !nzchar(trimws(as.character(aud$action)))) ||
          any(is.na(aud$detail))
        if (bad_audit) {
          add_err("`privacy$audit` table/name/action/detail fields must be non-missing strings with non-empty identifiers.")
        }
      }
    }

    if (!is.list(assoc$tables) || length(assoc$tables) == 0L ||
        is.null(names(assoc$tables)) || any(is_blank(names(assoc$tables))) ||
        anyDuplicated(names(assoc$tables)) > 0L) {
      add_err("`tables` must be a non-empty named list with unique table names.")
    } else {
      for (tn in names(assoc$tables)) {
        tbl <- assoc$tables[[tn]]
        if (!is.list(tbl)) {
          add_err(sprintf("Table '%s' must be a list with `marginals` and `associations`.", tn))
          next
        }
        marg <- tbl$marginals
        asso <- tbl$associations
        if (!is.data.frame(marg) ||
            !all(c("name", "type", "missing_rate", "categories", "quantiles") %in% names(marg))) {
          add_err(sprintf("Table '%s' has invalid `marginals`.", tn))
          marg <- empty_assoc_marginals()
        }
        if (!is.data.frame(asso) ||
            !all(c("from", "to", "latent_correlation", "measure", "estimate") %in% names(asso))) {
          add_err(sprintf("Table '%s' has invalid `associations`.", tn))
          asso <- empty_assoc_associations()
        }

        if (nrow(marg) > 0L) {
          if (any(is_blank(marg$name))) add_err(sprintf("Table '%s': marginal `name` must not be empty.", tn))
          if (anyDuplicated(marg$name) > 0L) {
            add_err(sprintf("Table '%s': Duplicate marginal name(s): %s.", tn,
                            paste(unique(marg$name[duplicated(marg$name)]), collapse = ", ")))
          }
          bad_type <- setdiff(unique(as.character(marg$type)), ASSOC_TYPES)
          if (anyNA(marg$type) || length(bad_type) > 0L) {
            add_err(sprintf(
              "Table '%s': unsupported marginal type(s): %s.",
              tn, paste(c(if (anyNA(marg$type)) "NA", bad_type), collapse = ", ")
            ))
          }
          if (!is.numeric(marg$missing_rate) || anyNA(marg$missing_rate) ||
              any(marg$missing_rate < 0 | marg$missing_rate > 1)) {
            add_err(sprintf("Table '%s': `missing_rate` must be numeric in [0, 1].", tn))
          }
          if (!is.list(marg$categories) || !is.list(marg$quantiles)) {
            add_err(sprintf("Table '%s': `categories` and `quantiles` must be list-columns.", tn))
          } else {
            for (i in seq_len(nrow(marg))) {
              nm <- marg$name[i]
              tp <- marg$type[i]
              if (tp %in% ASSOC_CATEGORICAL_TYPES) {
                cat <- marg$categories[[i]]
                if (!is.data.frame(cat) || !all(c("code", "probability") %in% names(cat))) {
                  add_err(sprintf("Table '%s' variable '%s': `categories` must have `code` and `probability`.", tn, nm))
                } else if (nrow(cat) == 0L) {
                  add_err(sprintf("Table '%s' variable '%s': categorical marginal must have at least one category.", tn, nm))
                } else {
                  if (any(is_blank(cat$code))) {
                    add_err(sprintf("Table '%s' variable '%s': category `code` must not be empty.", tn, nm))
                  }
                  if (anyDuplicated(cat$code) > 0L) {
                    add_err(sprintf("Table '%s' variable '%s': duplicate category codes.", tn, nm))
                  }
                  if (tp == "boolean" &&
                      !all(as.character(cat$code) %in% c("true", "false"))) {
                    add_err(sprintf(
                      "Table '%s' variable '%s': boolean categories must use 'true'/'false' codes.",
                      tn, nm
                    ))
                  }
                  probs <- as.numeric(cat$probability)
                  if (anyNA(probs) || any(!is.finite(probs)) || any(probs <= 0)) {
                    add_err(sprintf("Table '%s' variable '%s': category probabilities must be positive.", tn, nm))
                  } else if (abs(sum(probs) - 1) > 1e-6) {
                    add_err(sprintf("Table '%s' variable '%s': probabilities must sum to 1.", tn, nm))
                  }
                }
              } else {
                q <- marg$quantiles[[i]]
                if (!is.list(q) || is.null(q$probs) || is.null(q$values)) {
                  add_err(sprintf("Table '%s' variable '%s': `quantiles` must have `probs` and `values`.", tn, nm))
                } else {
                  probs <- suppressWarnings(as.numeric(q$probs))
                  vals <- q$values
                  if (length(probs) < 2L || anyNA(probs) || any(!is.finite(probs)) ||
                      any(probs < 0 | probs > 1) || is.unsorted(probs, strictly = TRUE)) {
                    add_err(sprintf("Table '%s' variable '%s': quantile `probs` must be strictly increasing in [0, 1].", tn, nm))
                  }
                  if (length(vals) != length(probs)) {
                    add_err(sprintf("Table '%s' variable '%s': quantile `probs` and `values` lengths must match.", tn, nm))
                  } else if (tp %in% c("integer", "decimal")) {
                    nums <- suppressWarnings(as.numeric(vals))
                    if (anyNA(nums) || any(!is.finite(nums)) || is.unsorted(nums)) {
                      add_err(sprintf("Table '%s' variable '%s': quantile values must be finite and non-decreasing.", tn, nm))
                    }
                  } else {
                    chars <- as.character(vals)
                    parsed <- lapply(chars, function(v) {
                      if (is.na(v) || !nzchar(trimws(v))) return(NULL)
                      parse_bound_value(v, tp)
                    })
                    ok_parsed <- vapply(parsed, function(p) {
                      !is.null(p) && length(p) == 1L && !is.na(as.numeric(p))
                    }, logical(1))
                    if (anyNA(vals) || any(!ok_parsed)) {
                      add_err(sprintf("Table '%s' variable '%s': quantile values must be valid ISO %s strings.", tn, nm, tp))
                    } else {
                      num_parsed <- vapply(parsed, function(p) as.numeric(p), numeric(1))
                      if (is.unsorted(num_parsed)) {
                        add_err(sprintf("Table '%s' variable '%s': quantile values must be non-decreasing.", tn, nm))
                      }
                    }
                  }
                }
              }
            }
          }
        }

        if (nrow(asso) > 0L) {
          if (any(is_blank(asso$from)) || any(is_blank(asso$to))) {
            add_err(sprintf("Table '%s': association `from`/`to` must not be empty.", tn))
          }
          unknown <- unique(c(
            setdiff(asso$from, marg$name),
            setdiff(asso$to, marg$name)
          ))
          if (length(unknown) > 0L) {
            add_err(sprintf(
              "Table '%s': Unknown variable(s) in associations: %s.",
              tn, paste(unknown, collapse = ", ")
            ))
          }
          if (any(asso$from == asso$to, na.rm = TRUE)) {
            add_err(sprintf("Table '%s': association `from` and `to` must differ.", tn))
          }
          pair_key <- paste(
            pmin(asso$from, asso$to, na.rm = TRUE),
            pmax(asso$from, asso$to, na.rm = TRUE),
            sep = "\x1f"
          )
          if (anyDuplicated(pair_key) > 0L) {
            add_err(sprintf("Table '%s': duplicate association pair(s).", tn))
          }
          lc <- suppressWarnings(as.numeric(asso$latent_correlation))
          if (anyNA(lc) || any(!is.finite(lc)) || any(lc < -1 | lc > 1)) {
            add_err(sprintf("Table '%s': `latent_correlation` must be finite and in [-1, 1].", tn))
          }
          if (!all(is.na(asso$measure) | as.character(asso$measure) %in% ASSOC_MEASURES)) {
            add_err(sprintf("Table '%s': unsupported association `measure`.", tn))
          }
          if (!is.numeric(asso$estimate) && !all(is.na(asso$estimate))) {
            add_err(sprintf("Table '%s': `estimate` must be numeric or NA.", tn))
          } else if (any(!is.na(asso$estimate) & !is.finite(as.numeric(asso$estimate)))) {
            add_err(sprintf("Table '%s': `estimate` must be finite or NA.", tn))
          }
        }
      }
    }

    if (!is.null(dict)) {
      if (!is.data.frame(dict) || !all(c("table", "name", "type") %in% names(dict))) {
        add_err("`dict` must be a valid <wireframe_dict> for association validation.")
      } else {
        dict_tbls <- unique(dict$table)
        for (tn in names(assoc$tables)) {
          if (!tn %in% dict_tbls) {
            add_err(sprintf("Association table '%s' was not found in dictionary.", tn))
            next
          }
          tbl <- assoc$tables[[tn]]
          marg <- tbl$marginals
          if (!is.data.frame(marg)) next
          dsub <- dict[dict$table == tn, , drop = FALSE]
          missing_vars <- setdiff(marg$name, dsub$name)
          if (length(missing_vars) > 0L) {
            add_err(sprintf(
              "Unknown variable(s) in association marginals not present in dictionary: %s.",
              paste(missing_vars, collapse = ", ")
            ))
          } else if (nrow(marg) > 0L) {
            dtypes <- dsub$type[match(marg$name, dsub$name)]
            bad <- which(!is.na(marg$type) & marg$type != dtypes)
            if (length(bad) > 0L) {
              add_err(sprintf(
                "Association marginal type(s) do not match dictionary for: %s.",
                paste(marg$name[bad], collapse = ", ")
              ))
            }
            for (i in seq_len(nrow(marg))) {
              row_i <- dsub[match(marg$name[i], dsub$name), , drop = FALSE]
              if (isTRUE(row_i$unique[1L])) {
                add_err(sprintf(
                  "Association marginal '%s' must not be a unique dictionary variable (unique = TRUE).",
                  marg$name[i]
                ))
                next
              }
              if (!identical(marg$type[i], "select_one")) next
              opt <- row_i$options[[1L]]
              if (!is.data.frame(opt) || nrow(opt) == 0L) {
                add_err(sprintf(
                  "Dictionary options for '%s' are unavailable (empty or sanitised); association marginals cannot reference it.",
                  marg$name[i]
                ))
                next
              }
              allowed <- as.character(opt$option_code[is.na(opt$is_missing) | !opt$is_missing])
              cat <- marg$categories[[i]]
              if (!is.data.frame(cat)) next
              bad_codes <- setdiff(as.character(cat$code), allowed)
              if (length(bad_codes) > 0L) {
                add_err(sprintf(
                  "Association marginal codes for '%s' do not match dictionary options: %s.",
                  marg$name[i], paste(bad_codes, collapse = ", ")
                ))
              }
            }
          }
        }
      }
    }
  }

  if (length(errs) > 0L) {
    if (error) {
      stop("Invalid wireframe_assoc:\n  - ", paste(errs, collapse = "\n  - "), call. = FALSE)
    }
    return(list(valid = FALSE, errors = errs))
  }
  if (error) invisible(assoc) else list(valid = TRUE, errors = character())
}

validate_assoc_quantile_probs <- function(probs) {
  if (!is.numeric(probs) || length(probs) < 2L || anyNA(probs) ||
      any(!is.finite(probs)) || any(probs < 0 | probs > 1) ||
      is.unsorted(probs, strictly = TRUE)) {
    stop("`quantile_probs` must be a strictly increasing numeric vector in [0, 1] with at least two values.", call. = FALSE)
  }
  as.numeric(probs)
}

assoc_format_iso <- function(vals, type) {
  if (type == "date") {
    d <- if (inherits(vals, "Date")) vals else as.Date(vals)
    return(format(d, "%Y-%m-%d"))
  }
  dt <- if (inherits(vals, "POSIXct")) vals else as.POSIXct(vals, tz = "UTC")
  format(dt, "%Y-%m-%dT%H:%M:%S", tz = "UTC")
}

assoc_parse_date_strings <- function(v, nm) {
  out <- rep(as.Date(NA), length(v))
  for (i in seq_along(v)) {
    if (is.na(v[i])) next
    s <- trimws(v[i])
    parsed <- NULL
    for (fmt in c("%Y-%m-%d", "%Y/%m/%d")) {
      candidate <- tryCatch(as.Date(s, format = fmt), error = function(e) NULL)
      if (!is.null(candidate) && length(candidate) == 1L && !is.na(candidate)) {
        parsed <- candidate
        break
      }
    }
    if (is.null(parsed)) {
      stop(sprintf("Column '%s' contains invalid date value(s).", nm), call. = FALSE)
    }
    out[i] <- parsed
  }
  out
}

assoc_parse_datetime_strings <- function(v, nm) {
  out <- rep(as.POSIXct(NA, tz = "UTC"), length(v))
  for (i in seq_along(v)) {
    if (is.na(v[i])) next
    s <- trimws(v[i])
    s <- sub("T", " ", s, fixed = TRUE)
    parsed <- NULL
    for (fmt in c("%Y-%m-%d %H:%M:%S", "%Y-%m-%d %H:%M", "%Y-%m-%d")) {
      candidate <- tryCatch(as.POSIXct(s, format = fmt, tz = "UTC"), error = function(e) NULL)
      if (!is.null(candidate) && length(candidate) == 1L && !is.na(candidate)) {
        parsed <- candidate
        break
      }
    }
    if (is.null(parsed)) {
      stop(sprintf("Column '%s' contains invalid datetime value(s).", nm), call. = FALSE)
    }
    out[i] <- parsed
  }
  out
}

assoc_coerce_values <- function(v, row) {
  tp <- row$type[1L]
  nm <- row$name[1L]
  if (tp == "boolean") {
    if (is.logical(v)) {
      return(list(values = v))
    }
    stop(sprintf("Column '%s' must be logical for a boolean dictionary variable.", nm), call. = FALSE)
  }
  if (tp == "select_one") {
    opt <- row$options[[1L]]
    if (!is.data.frame(opt) || nrow(opt) == 0L) {
      stop(sprintf("Dictionary variable '%s' is select_one but has no options.", nm), call. = FALSE)
    }
    chars <- as.character(v)
    missing_codes <- as.character(opt$option_code[!is.na(opt$is_missing) & opt$is_missing])
    if (length(missing_codes) > 0L) chars[chars %in% missing_codes] <- NA_character_
    allowed <- as.character(opt$option_code[is.na(opt$is_missing) | !opt$is_missing])
    unknown <- setdiff(unique(stats::na.omit(chars)), allowed)
    if (length(unknown) > 0L) {
      stop(sprintf(
        "Unknown option code(s) for '%s': %s.",
        nm, paste(unknown, collapse = ", ")
      ), call. = FALSE)
    }
    return(list(values = chars))
  }
  if (tp %in% c("integer", "decimal")) {
    if (!is.numeric(v)) {
      stop(sprintf("Column '%s' must be numeric for a %s dictionary variable.", nm, tp), call. = FALSE)
    }
    out <- as.numeric(v)
    if (any(!is.na(out) & !is.finite(out))) {
      stop(sprintf("Column '%s' contains non-finite numeric value(s).", nm), call. = FALSE)
    }
    return(list(values = out))
  }
  if (tp == "date") {
    if (inherits(v, "Date")) return(list(values = v))
    if (inherits(v, "POSIXt")) return(list(values = as.Date(v, tz = "UTC")))
    if (is.character(v)) return(list(values = assoc_parse_date_strings(v, nm)))
    stop(sprintf("Column '%s' must be Date or ISO date strings for a date dictionary variable.", nm), call. = FALSE)
  }
  if (tp == "datetime") {
    if (inherits(v, "Date")) {
      return(list(values = as.POSIXct(as.character(v), tz = "UTC")))
    }
    if (inherits(v, "POSIXt")) {
      return(list(values = as.POSIXct(as.numeric(v), origin = "1970-01-01", tz = "UTC")))
    }
    if (is.character(v)) return(list(values = assoc_parse_datetime_strings(v, nm)))
    stop(sprintf("Column '%s' must be Date/POSIXt or ISO datetime strings for a datetime dictionary variable.", nm), call. = FALSE)
  }
  stop(sprintf("Unsupported dictionary type '%s' for '%s'.", tp, nm), call. = FALSE)
}

assoc_relevant_eligible <- function(row, x) {
  rel <- row$relevant[1L]
  if (is.na(rel) || !nzchar(trimws(rel))) return(NULL)
  tryCatch(
    expr_eval(rel, x, na_false = TRUE),
    error = function(e) rep(TRUE, nrow(x))
  )
}

assoc_build_marginal <- function(values, row, probs_grid, eligible = NULL) {
  tp <- row$type[1L]
  nm <- row$name[1L]
  missing_rate <- if (!is.null(eligible) && length(eligible) == length(values) &&
                      any(eligible, na.rm = TRUE)) {
    mean(is.na(values[eligible %in% TRUE]))
  } else {
    mean(is.na(values))
  }
  if (all(is.na(values))) return(NULL)

  if (tp %in% ASSOC_CATEGORICAL_TYPES) {
    if (tp == "boolean") {
      codes_order <- c("false", "true")
      vals_chr <- ifelse(is.na(values), NA_character_, ifelse(values, "true", "false"))
    } else {
      opt <- row$options[[1L]]
      opt <- opt[order(opt$option_order), , drop = FALSE]
      codes_order <- as.character(opt$option_code[is.na(opt$is_missing) | !opt$is_missing])
      codes_order <- unique(codes_order)
      vals_chr <- values
    }
    obs <- vals_chr[!is.na(vals_chr)]
    if (length(obs) == 0L) return(NULL)
    counts <- vapply(codes_order, function(cd) sum(obs == cd), integer(1))
    keep <- counts > 0L
    codes <- codes_order[keep]
    probs <- as.numeric(counts[keep]) / length(obs)
    cats <- tibble::tibble(code = codes, probability = probs)
    # Latent interval scores for categorical values. Clamp cumulative
    # probabilities to avoid qnorm() NaNs from floating-point overshoot.
    cdf <- cumsum(probs)
    bounds <- if (length(probs) > 1L) {
      stats::qnorm(pmin(pmax(cdf[-length(cdf)], .Machine$double.eps), 1 - .Machine$double.eps))
    } else {
      numeric()
    }
    lower <- c(-Inf, bounds)
    upper <- c(bounds, Inf)
    scores_cat <- (stats::dnorm(lower) - stats::dnorm(upper)) / probs
    names(scores_cat) <- codes
    score_var <- sum(probs * scores_cat^2)
    scores <- unname(scores_cat[match(vals_chr, codes)])
    return(list(
      marginal = list(
        name = nm, type = tp, missing_rate = missing_rate,
        categories = cats, quantiles = empty_assoc_quantiles()
      ),
      values = vals_chr,
      scores = scores,
      score_var = score_var,
      categorical = TRUE,
      n_categories = length(codes)
    ))
  }

  non_na <- !is.na(values)
  if (tp %in% c("integer", "decimal")) {
    num_vals <- as.numeric(values)
    qvals <- as.numeric(stats::quantile(
      num_vals[non_na], probs = probs_grid, na.rm = TRUE, names = FALSE, type = 7
    ))
    stored_vals <- qvals
    latent <- num_vals
  } else {
    num_vals <- as.numeric(values)
    qnum <- as.numeric(stats::quantile(
      num_vals[non_na], probs = probs_grid, na.rm = TRUE, names = FALSE, type = 7
    ))
    if (tp == "date") {
      qvals <- as.Date(round(qnum), origin = "1970-01-01")
      stored_vals <- assoc_format_iso(qvals, "date")
    } else {
      qvals <- as.POSIXct(round(qnum), origin = "1970-01-01", tz = "UTC")
      stored_vals <- assoc_format_iso(qvals, "datetime")
    }
    latent <- num_vals
  }

  ranks <- rank(latent[non_na], ties.method = "average")
  scores <- rep(NA_real_, length(latent))
  scores[non_na] <- stats::qnorm((ranks - 0.5) / sum(non_na))

  list(
    marginal = list(
      name = nm, type = tp, missing_rate = missing_rate,
      categories = empty_assoc_categories(),
      quantiles = list(probs = probs_grid, values = stored_vals)
    ),
    values = values,
    scores = scores,
    categorical = FALSE,
    n_categories = NA_integer_
  )
}

assoc_mean_target <- function(cont_vals, cat_vals) {
  ok <- !is.na(cont_vals) & !is.na(cat_vals)
  if (sum(ok) < 2L) return(NA_real_)
  x <- as.numeric(cont_vals[ok])
  g <- as.character(cat_vals[ok])
  if (stats::var(x) == 0) return(NA_real_)
  grand <- mean(x)
  groups <- unique(g)
  ss_between <- sum(vapply(groups, function(k) {
    xk <- x[g == k]
    length(xk) * (mean(xk) - grand)^2
  }, numeric(1)))
  ss_total <- sum((x - grand)^2)
  if (ss_total <= 0) NA_real_ else sqrt(max(0, ss_between / ss_total))
}

assoc_cramers_v <- function(v1, v2) {
  ok <- !is.na(v1) & !is.na(v2)
  if (sum(ok) < 2L) return(NA_real_)
  tab <- table(as.character(v1[ok]), as.character(v2[ok]))
  if (nrow(tab) < 2L || ncol(tab) < 2L) return(NA_real_)
  n <- sum(tab)
  expct <- outer(rowSums(tab), colSums(tab)) / n
  chi2 <- sum((as.matrix(tab) - expct)^2 / expct)
  denom <- n * (min(nrow(tab), ncol(tab)) - 1)
  if (denom <= 0) NA_real_ else sqrt(max(0, chi2 / denom))
}

assoc_odds_ratio <- function(v1, v2, codes1, codes2) {
  ok <- !is.na(v1) & !is.na(v2)
  if (sum(ok) < 2L) return(NA_real_)
  c1 <- match(as.character(v1[ok]), codes1)
  c2 <- match(as.character(v2[ok]), codes2)
  keep <- !is.na(c1) & !is.na(c2)
  if (sum(keep) < 2L) return(NA_real_)
  counts <- tabulate(c1[keep] + 2L * (c2[keep] - 1L), nbins = 4L)
  tab <- matrix(counts, nrow = 2L, ncol = 2L)
  if (any(tab == 0)) tab <- tab + 0.5
  or <- (tab[1, 1] * tab[2, 2]) / (tab[1, 2] * tab[2, 1])
  if (is.finite(or)) or else NA_real_
}

assoc_pair_target <- function(meta_i, meta_j, values_i, values_j) {
  cat_i <- meta_i$categorical
  cat_j <- meta_j$categorical
  if (!cat_i && !cat_j) {
    est <- suppressWarnings(stats::cor(
      as.numeric(values_i), as.numeric(values_j),
      method = "spearman", use = "complete.obs"
    ))
    return(list(measure = "spearman", estimate = if (is.finite(est)) est else NA_real_))
  }
  if (!cat_i && cat_j) {
    return(list(measure = "correlation_ratio", estimate = assoc_mean_target(values_i, values_j)))
  }
  if (cat_i && !cat_j) {
    return(list(measure = "correlation_ratio", estimate = assoc_mean_target(values_j, values_i)))
  }
  if (meta_i$n_categories == 2L && meta_j$n_categories == 2L) {
    codes_i <- meta_i$marginal$categories$code
    codes_j <- meta_j$marginal$categories$code
    return(list(
      measure = "odds_ratio",
      estimate = assoc_odds_ratio(values_i, values_j, codes_i, codes_j)
    ))
  }
  list(measure = "cramers_v", estimate = assoc_cramers_v(values_i, values_j))
}

assoc_bvn_cdf <- function(a, b, rho) {
  if (rho >= 1 - 1e-8) return(stats::pnorm(min(a, b)))
  if (rho <= -1 + 1e-8) return(max(0, stats::pnorm(a) + stats::pnorm(b) - 1))
  if (a == Inf) return(stats::pnorm(b))
  if (b == Inf) return(stats::pnorm(a))
  if (a == -Inf || b == -Inf) return(0)
  integrand <- function(z) {
    stats::dnorm(z) * stats::pnorm((b - rho * z) / sqrt(1 - rho^2))
  }
  res <- tryCatch(
    stats::integrate(integrand, lower = -Inf, upper = a, rel.tol = 1e-7, abs.tol = 1e-8),
    error = function(e) NULL
  )
  if (is.null(res) || !is.finite(res$value)) {
    res <- tryCatch(
      stats::integrate(integrand, lower = -Inf, upper = a,
                       rel.tol = 1e-5, abs.tol = 1e-6, subdivisions = 500L),
      error = function(e) NULL
    )
  }
  if (is.null(res) || !is.finite(res$value)) return(NA_real_)
  res$value
}

assoc_binary_rho_fallback <- function(c1, c2) {
  x <- as.numeric(c1 == 1L)
  y <- as.numeric(c2 == 1L)
  corr <- suppressWarnings(stats::cor(x, y))
  if (!is.finite(corr)) return(NULL)
  max(-0.99, min(0.99, sin(pi / 2 * corr)))
}

assoc_polychoric_binary <- function(v1, v2, codes1, codes2) {
  ok <- !is.na(v1) & !is.na(v2)
  if (sum(ok) < 2L) return(NULL)
  c1 <- match(as.character(v1[ok]), codes1)
  c2 <- match(as.character(v2[ok]), codes2)
  keep <- !is.na(c1) & !is.na(c2)
  if (sum(keep) < 2L) return(NULL)
  c1 <- c1[keep]
  c2 <- c2[keep]
  p1 <- mean(c1 == 1L)
  p2 <- mean(c2 == 1L)
  if (p1 <= 0 || p1 >= 1 || p2 <= 0 || p2 >= 1) return(NULL)
  p11 <- mean(c1 == 1L & c2 == 1L)
  lower_bound <- max(0, p1 + p2 - 1)
  if (p11 <= lower_bound + 1e-12) return(-0.99)
  if (p11 >= min(p1, p2) - 1e-12) return(0.99)
  t1 <- stats::qnorm(p1)
  t2 <- stats::qnorm(p2)
  f <- function(r) {
    val <- assoc_bvn_cdf(t1, t2, r)
    if (is.na(val)) NA_real_ else val - p11
  }
  lo <- -0.99
  hi <- 0.99
  flo <- f(lo)
  fhi <- f(hi)
  if (!is.finite(flo) || !is.finite(fhi)) {
    return(assoc_binary_rho_fallback(c1, c2))
  }
  if (flo * fhi > 0) {
    return(if (abs(flo) < abs(fhi)) lo else hi)
  }
  root <- tryCatch(stats::uniroot(f, c(lo, hi), tol = 1e-7)$root, error = function(e) NULL)
  if (is.null(root) || !is.finite(root)) root <- assoc_binary_rho_fallback(c1, c2)
  root
}

assoc_latent_correlation <- function(mi, mj) {
  si <- mi$scores
  sj <- mj$scores
  cat_i <- mi$categorical
  cat_j <- mj$categorical
  ok <- !is.na(si) & !is.na(sj)
  if (sum(ok) < 2L) return(NULL)
  a <- si[ok]
  b <- sj[ok]
  if (stats::var(a) == 0 || stats::var(b) == 0) return(NULL)
  if (!cat_i && !cat_j) {
    rho <- suppressWarnings(stats::cor(a, b))
  } else if (cat_i && cat_j) {
    if (mi$n_categories == 2L && mj$n_categories == 2L) {
      rho <- assoc_polychoric_binary(
        mi$values, mj$values,
        mi$marginal$categories$code, mj$marginal$categories$code
      )
    } else {
      v_i <- mi$score_var %||% stats::var(a)
      v_j <- mj$score_var %||% stats::var(b)
      denom <- sqrt(v_i * v_j)
      if (is.null(denom) || !is.finite(denom) || denom <= 0) return(NULL)
      rho <- suppressWarnings(stats::cor(a, b)) / denom
    }
  } else {
    if (cat_i) {
      scat <- a
      sc <- b
    } else {
      scat <- b
      sc <- a
    }
    sc0 <- sc - mean(sc)
    scat0 <- scat - mean(scat)
    denom <- sum(scat0^2)
    if (!is.finite(denom) || denom <= 0) return(NULL)
    rho <- sum(sc0 * scat0) / denom
  }
  if (is.null(rho) || !is.finite(rho)) return(NULL)
  max(-0.99, min(0.99, rho))
}

assoc_nearest_pd <- function(R) {
  R <- as.matrix(R)
  if (nrow(R) == 0L) return(R)
  R <- (R + t(R)) / 2
  diag(R) <- 1
  eig <- eigen(R, symmetric = TRUE)
  if (min(eig$values) >= 1e-6) return(R)
  vals <- pmax(eig$values, 1e-6)
  out <- eig$vectors %*% (vals * t(eig$vectors))
  out <- (out + t(out)) / 2
  d <- sqrt(pmax(diag(out), 1e-12))
  out <- out / outer(d, d)
  diag(out) <- 1
  out
}

assoc_project_stored_correlations <- function(R, present) {
  R <- as.matrix(R)
  present <- as.matrix(present)
  n <- nrow(R)
  if (n == 0L) return(R)
  R <- (R + t(R)) / 2
  diag(R) <- 1
  present <- present | t(present)
  diag(present) <- FALSE
  if (!any(present)) return(R)

  off <- R
  diag(off) <- 0
  max_abs <- max(abs(off[present]))
  if (is.finite(max_abs) && max_abs > 0.99) {
    scale <- 0.99 / max_abs
    R <- diag(1, n) + scale * off
    off <- R
    diag(off) <- 0
  }
  ev <- min(eigen(R, symmetric = TRUE)$values)
  if (ev < 1e-8) {
    alpha <- 0.999 * (1 - 1e-8) / (1 - ev)
    alpha <- min(1, max(0, alpha))
    R <- diag(1, n) + alpha * off
  }
  dimnames(R) <- dimnames(R)
  R
}

assoc_sanitised_keys <- function(dict) {
  audit <- dict_meta(dict)$privacy_audit
  if (!is.data.frame(audit) || !all(c("table", "name", "action") %in% names(audit))) {
    return(character())
  }
  rows <- audit[!is.na(audit$action) & audit$action == "sanitised_pii", , drop = FALSE]
  if (nrow(rows) == 0L) return(character())
  paste(rows$table, rows$name, sep = "\x1f")
}

#' Extract a companion association object from data
#'
#' Extracts per-variable marginal summaries and pairwise latent associations
#' from a data frame using a single-table \code{<wireframe_dict>}. The result
#' is a \code{<wireframe_assoc>} object suitable for [write_assoc()] and
#' `gen_data(dict, assoc = ...)`.
#'
#' Supported marginal types are `integer`, `decimal`, `date`, `datetime`,
#' `boolean`, and `select_one`. `text`, `select_multiple`, `geopoint`,
#' `unique = TRUE`, and already-sanitised variables are omitted. No raw row
#' records or free-text values are stored; category probabilities and
#' quantiles are statistical summaries and should still be reviewed before
#' sharing.
#'
#' @param x A data frame.
#' @param dict A single-table \code{<wireframe_dict>}.
#' @param quantile_probs Strictly increasing probability grid in `[0, 1]` for
#'   continuous/date marginals. Defaults to `seq(0, 1, by = 0.05)`.
#' @return A \code{<wireframe_assoc>} object.
#' @seealso [read_assoc()], [write_assoc()], [suggest_assoc_sanitisation()]
#' @export
gen_assoc <- function(x, dict, quantile_probs = seq(0, 1, by = 0.05)) {
  probs_grid <- validate_assoc_quantile_probs(quantile_probs)
  validate_dict(dict, error = TRUE)
  if (!is.data.frame(x)) stop("`x` must be a data frame.", call. = FALSE)

  tbls <- unique(dict$table)
  if (length(tbls) != 1L) {
    stop("`gen_assoc()` currently supports a single-table dictionary only.", call. = FALSE)
  }
  tn <- tbls[1L]
  dsub <- dict[dict$table == tn, , drop = FALSE]

  missing_cols <- setdiff(dsub$name, names(x))
  if (length(missing_cols) > 0L) {
    stop(sprintf("Missing column(s) in `x`: %s.", paste(missing_cols, collapse = ", ")), call. = FALSE)
  }

  rows <- lapply(seq_len(nrow(dsub)), function(i) dsub[i, , drop = FALSE])
  sanitised_keys <- assoc_sanitised_keys(dict)
  eval_x <- x
  for (r in rows) {
    if (r$type[1L] %in% ASSOC_TYPES &&
        !(paste(r$table[1L], r$name[1L], sep = "\x1f") %in% sanitised_keys)) {
      coerced_eval <- tryCatch(assoc_coerce_values(x[[r$name[1L]]], r), error = function(e) NULL)
      if (!is.null(coerced_eval)) eval_x[[r$name[1L]]] <- coerced_eval$values
    }
  }
  supported_rows <- Filter(function(r) {
    r$type[1L] %in% ASSOC_TYPES &&
      !isTRUE(r$unique[1L]) &&
      !(paste(r$table[1L], r$name[1L], sep = "\x1f") %in% sanitised_keys)
  }, rows)

  marg_list <- list()
  assoc_list <- list()
  info <- list()
  for (r in supported_rows) {
    nm <- r$name[1L]
    coerced <- assoc_coerce_values(x[[nm]], r)
    eligible <- assoc_relevant_eligible(r, eval_x)
    built <- assoc_build_marginal(coerced$values, r, probs_grid, eligible = eligible)
    if (is.null(built)) next
    info[[nm]] <- built
    marg_list[[length(marg_list) + 1L]] <- built$marginal
  }

  names_supported <- names(info)
  if (length(names_supported) >= 2L) {
    for (i in seq_len(length(names_supported) - 1L)) {
      for (j in seq.int(i + 1L, length(names_supported))) {
        ni <- names_supported[i]
        nj <- names_supported[j]
        mi <- info[[ni]]
        mj <- info[[nj]]
        rho <- assoc_latent_correlation(mi, mj)
        if (is.null(rho)) next
        target <- assoc_pair_target(mi, mj, mi$values, mj$values)
        assoc_list[[length(assoc_list) + 1L]] <- list(
          from = ni,
          to = nj,
          latent_correlation = rho,
          measure = target$measure,
          estimate = target$estimate
        )
      }
    }
  }

  if (length(assoc_list) > 0L && length(names_supported) >= 2L) {
    K <- length(names_supported)
    R <- diag(1, K, K)
    present <- matrix(FALSE, K, K)
    dimnames(R) <- list(names_supported, names_supported)
    for (z in assoc_list) {
      ii <- match(z$from, names_supported)
      jj <- match(z$to, names_supported)
      if (!is.na(ii) && !is.na(jj)) {
        R[ii, jj] <- z$latent_correlation
        R[jj, ii] <- z$latent_correlation
        present[ii, jj] <- TRUE
        present[jj, ii] <- TRUE
      }
    }
    Rpd <- assoc_project_stored_correlations(R, present)
    for (k in seq_along(assoc_list)) {
      ii <- match(assoc_list[[k]]$from, names_supported)
      jj <- match(assoc_list[[k]]$to, names_supported)
      assoc_list[[k]]$latent_correlation <- Rpd[ii, jj]
    }
  }

  if (length(marg_list) == 0L) {
    marg_tbl <- empty_assoc_marginals()
  } else {
    marg_tbl <- tibble::tibble(
      name = vapply(marg_list, function(z) z$name, character(1)),
      type = vapply(marg_list, function(z) z$type, character(1)),
      missing_rate = vapply(marg_list, function(z) z$missing_rate, numeric(1)),
      categories = lapply(marg_list, function(z) z$categories),
      quantiles = lapply(marg_list, function(z) z$quantiles)
    )
  }
  if (length(assoc_list) == 0L) {
    asso_tbl <- empty_assoc_associations()
  } else {
    asso_tbl <- tibble::tibble(
      from = vapply(assoc_list, function(z) z$from, character(1)),
      to = vapply(assoc_list, function(z) z$to, character(1)),
      latent_correlation = vapply(assoc_list, function(z) z$latent_correlation, numeric(1)),
      measure = vapply(assoc_list, function(z) z$measure, character(1)),
      estimate = vapply(assoc_list, function(z) {
        if (is.na(z$estimate)) NA_real_ else as.numeric(z$estimate)
      }, numeric(1))
    )
  }

  tables <- list()
  tables[[tn]] <- list(marginals = marg_tbl, associations = asso_tbl)
  out <- new_wireframe_assoc(
    tables = tables,
    meta = list(
      generator = "wireframe",
      generator_version = tryCatch(
        as.character(utils::packageVersion("wireframe")),
        error = function(e) NA_character_
      ),
      source_format = dict_meta(dict)$source_format
    ),
    privacy = list(sanitised = FALSE, audit = empty_assoc_audit())
  )
  validate_assoc(out, dict = dict, error = TRUE)
  out
}

assoc_marginal_tables <- function(assoc, name) {
  hits <- character()
  for (tn in names(assoc$tables)) {
    marg <- assoc$tables[[tn]]$marginals
    if (is.data.frame(marg) && name %in% marg$name) hits <- c(hits, tn)
  }
  hits
}

#' Suggest association variables that may need sanitising
#'
#' Reviews variables present in a \code{<wireframe_assoc>} using the same
#' dictionary-based identifier heuristics as [suggest_sanitisation()]. No
#' cell-count, coarsening or complexity thresholds are applied. Review the
#' result and pass selected rows to [apply_assoc_sanitisation()].
#'
#' @param assoc A \code{<wireframe_assoc>} object.
#' @param dict The \code{<wireframe_dict>} used to produce `assoc`.
#' @param terms Optional character vector of name terms passed to
#'   [suggest_sanitisation()]. Supplying `terms` replaces the default name
#'   terms, while metadata heuristics still run.
#' @return A tibble with columns `id`, `table`, `name`, `reason`, and `note`.
#' @seealso [apply_assoc_sanitisation()]
#' @export
suggest_assoc_sanitisation <- function(assoc, dict, terms = NULL) {
  validate_dict(dict, error = TRUE)
  validate_assoc(assoc, dict = dict, error = TRUE)

  base <- suggest_sanitisation(dict, terms = terms)
  if (nrow(base) == 0L) {
    return(tibble::tibble(
      id = integer(), table = character(), name = character(),
      reason = character(), note = character()
    ))
  }

  keep <- vapply(seq_len(nrow(base)), function(i) {
    tn <- base$table[i]
    nm <- base$name[i]
    tn %in% names(assoc$tables) &&
      is.data.frame(assoc$tables[[tn]]$marginals) &&
      nm %in% assoc$tables[[tn]]$marginals$name
  }, logical(1))
  base <- base[keep, , drop = FALSE]
  if (nrow(base) == 0L) {
    return(tibble::tibble(
      id = integer(), table = character(), name = character(),
      reason = character(), note = character()
    ))
  }

  notes <- vapply(seq_len(nrow(base)), function(i) {
    tn <- base$table[i]
    nm <- base$name[i]
    asso <- assoc$tables[[tn]]$associations
    n_inc <- if (is.data.frame(asso) && nrow(asso) > 0L) {
      sum(asso$from == nm | asso$to == nm, na.rm = TRUE)
    } else {
      0L
    }
    sprintf("marginal; %d association(s)", n_inc)
  }, character(1))

  tibble::tibble(
    id = seq_len(nrow(base)),
    table = as.character(base$table),
    name = as.character(base$name),
    reason = as.character(base$reason),
    note = notes
  )
}

#' Sanitise selected variables in an association object
#'
#' Removes selected variables' marginals and all associations involving them
#' from a \code{<wireframe_assoc>}. An audit row is appended to
#' `privacy$audit` and `privacy$sanitised` is set to `TRUE`.
#'
#' @param assoc A \code{<wireframe_assoc>} object.
#' @param vars A character vector of variable names, or a data frame with
#'   `table` and `name` columns (for example a filtered
#'   [suggest_assoc_sanitisation()] result).
#' @param table Optional table name to disambiguate character `vars`.
#' @return The updated \code{<wireframe_assoc>} object.
#' @seealso [suggest_assoc_sanitisation()]
#' @export
apply_assoc_sanitisation <- function(assoc, vars, table = NULL) {
  validate_assoc(assoc, error = TRUE)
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
      table = trimws(as.character(vars$table)),
      name = trimws(as.character(vars$name)),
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
      if (!table %in% names(assoc$tables)) {
        stop(sprintf("Variable(s) not found: %s", paste(paste0(table, ".", vars), collapse = ", ")), call. = FALSE)
      }
      marg_names <- assoc$tables[[table]]$marginals$name
      missing_vars <- setdiff(vars, marg_names)
      if (length(missing_vars) > 0L) {
        stop(sprintf("Variable(s) not found: %s",
                     paste(paste0(table, ".", missing_vars), collapse = ", ")), call. = FALSE)
      }
      sel <- data.frame(table = rep(table, length(vars)), name = vars, stringsAsFactors = FALSE)
    } else {
      matches <- lapply(vars, function(v) assoc_marginal_tables(assoc, v))
      no_match <- vapply(matches, length, integer(1)) == 0L
      if (any(no_match)) {
        stop(sprintf("Variable(s) not found: %s", paste(vars[no_match], collapse = ", ")), call. = FALSE)
      }
      ambiguous <- vapply(matches, length, integer(1)) > 1L
      if (any(ambiguous)) {
        stop(sprintf(
          "Variable name(s) found in multiple tables: %s. Supply `table` to disambiguate.",
          paste(vars[ambiguous], collapse = ", ")
        ), call. = FALSE)
      }
      sel <- data.frame(
        table = vapply(matches, function(z) z[1L], character(1)),
        name = vars,
        stringsAsFactors = FALSE
      )
    }
  } else {
    stop("`vars` must be a character vector of variable names or a data frame with `table` and `name` columns.", call. = FALSE)
  }

  key_assoc <- character()
  for (tn in names(assoc$tables)) {
    key_assoc <- c(key_assoc, paste(tn, assoc$tables[[tn]]$marginals$name, sep = "\x1f"))
  }
  key_sel <- paste(sel$table, sel$name, sep = "\x1f")
  missing_sel <- !key_sel %in% key_assoc
  if (any(missing_sel)) {
    stop(sprintf(
      "Variable(s) not found: %s",
      paste(paste0(sel$table[missing_sel], ".", sel$name[missing_sel]), collapse = ", ")
    ), call. = FALSE)
  }

  for (k in seq_len(nrow(sel))) {
    tn <- sel$table[k]
    nm <- sel$name[k]
    tbl <- assoc$tables[[tn]]
    marg <- tbl$marginals
    asso <- tbl$associations
    n_removed <- if (is.data.frame(asso) && nrow(asso) > 0L) {
      sum(asso$from == nm | asso$to == nm, na.rm = TRUE)
    } else {
      0L
    }
    tbl$marginals <- marg[marg$name != nm, , drop = FALSE]
    if (is.data.frame(asso) && nrow(asso) > 0L) {
      tbl$associations <- asso[!(asso$from == nm | asso$to == nm), , drop = FALSE]
    }
    assoc$tables[[tn]] <- tbl

    audit_row <- tibble::tibble(
      table = tn,
      name = nm,
      action = "sanitised_assoc",
      detail = sprintf("Removed marginal; removed %d association(s)", n_removed)
    )
    assoc$privacy$audit <- dplyr::bind_rows(assoc$privacy$audit, audit_row)
    assoc$privacy$sanitised <- TRUE
  }

  validate_assoc(assoc, error = TRUE)
  assoc
}
