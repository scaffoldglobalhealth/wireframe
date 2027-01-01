assoc_yaml_bool_handler <- function(x) {
  low <- tolower(trimws(as.character(x)))
  if (low == "true") return(TRUE)
  if (low == "false") return(FALSE)
  as.character(x)
}

assoc_check_wire_keys <- function(x, allowed, context) {
  if (is.null(x)) return(invisible(NULL))
  if (!is.list(x)) stop(sprintf("%s must be a mapping.", context), call. = FALSE)
  nms <- names(x)
  if (length(x) > 0L && (is.null(nms) || any(!nzchar(nms)))) {
    stop(sprintf("%s must be a named mapping.", context), call. = FALSE)
  }
  unknown <- setdiff(nms, allowed)
  if (length(unknown) > 0L) {
    stop(sprintf("%s has unknown key(s): %s.", context, paste(unknown, collapse = ", ")), call. = FALSE)
  }
  invisible(NULL)
}

assoc_wire_scalar_chr <- function(x) {
  if (is.null(x) || length(x) != 1L || is.list(x)) return(NA_character_)
  if (is.na(x)) return(NA_character_)
  if (is.logical(x)) return(if (isTRUE(x)) "true" else "false")
  as.character(x)
}

assoc_wire_scalar_num <- function(x) {
  if (is.null(x) || length(x) != 1L || is.list(x)) return(NA_real_)
  if (is.logical(x) && is.na(x)) return(NA_real_)
  val <- suppressWarnings(as.numeric(x))
  if (length(val) != 1L) NA_real_ else val
}

assoc_wire_num_vec <- function(x) {
  if (is.null(x)) return(numeric())
  if (is.list(x)) {
    return(vapply(x, function(el) {
      if (is.null(el) || length(el) != 1L || is.list(el)) NA_real_ else assoc_wire_scalar_num(el)
    }, numeric(1)))
  }
  if (!is.atomic(x)) return(numeric())
  suppressWarnings(as.numeric(x))
}

assoc_wire_chr_vec <- function(x) {
  if (is.null(x)) return(character())
  if (is.list(x)) {
    return(vapply(x, function(el) {
      if (is.null(el) || length(el) != 1L || is.list(el)) return(NA_character_)
      if (is.logical(el)) {
        if (is.na(el)) NA_character_ else if (isTRUE(el)) "true" else "false"
      } else if (is.na(el)) {
        NA_character_
      } else {
        as.character(el)
      }
    }, character(1)))
  }
  if (!is.atomic(x)) return(character())
  if (is.logical(x)) {
    return(ifelse(is.na(x), NA_character_, ifelse(x, "true", "false")))
  }
  as.character(x)
}

assoc_wire_name <- function(m) {
  if (is.list(m) && !is.null(m$name) && length(m$name) == 1L && !is.list(m$name)) {
    as.character(m$name)
  } else {
    "?"
  }
}

assoc_to_wire <- function(assoc) {
  tables <- lapply(assoc$tables, function(tbl) {
    marg <- tbl$marginals
    marg_list <- lapply(seq_len(nrow(marg)), function(i) {
      out <- list(
        name = marg$name[i],
        type = marg$type[i],
        missing_rate = marg$missing_rate[i]
      )
      if (marg$type[i] %in% ASSOC_CATEGORICAL_TYPES) {
        cat <- marg$categories[[i]]
        out$categories <- lapply(seq_len(nrow(cat)), function(j) {
          list(code = as.character(cat$code[j]), probability = as.numeric(cat$probability[j]))
        })
      } else {
        q <- marg$quantiles[[i]]
        vals <- q$values
        if (marg$type[i] %in% c("date", "datetime")) {
          vals <- as.character(vals)
        } else {
          vals <- as.numeric(vals)
        }
        out$quantiles <- list(probs = as.numeric(q$probs), values = vals)
      }
      out
    })

    asso <- tbl$associations
    asso_list <- lapply(seq_len(nrow(asso)), function(i) {
      out <- list(
        from = asso$from[i],
        to = asso$to[i],
        latent_correlation = asso$latent_correlation[i]
      )
      if (!is.na(asso$measure[i])) out$measure <- as.character(asso$measure[i])
      if (!is.na(asso$estimate[i])) out$estimate <- as.numeric(asso$estimate[i])
      out
    })

    list(marginals = marg_list, associations = asso_list)
  })
  if (length(tables) > 0L) names(tables) <- names(assoc$tables)

  audit <- assoc$privacy$audit
  audit_list <- if (is.data.frame(audit) && nrow(audit) > 0L) {
    lapply(seq_len(nrow(audit)), function(i) {
      list(
        table = as.character(audit$table[i]),
        name = as.character(audit$name[i]),
        action = as.character(audit$action[i]),
        detail = as.character(audit$detail[i])
      )
    })
  } else {
    list()
  }

  meta_out <- assoc$meta
  if (is.list(meta_out)) {
    keep <- !vapply(meta_out, function(el) {
      is.null(el) || (is.atomic(el) && length(el) == 1L && is.na(el))
    }, logical(1))
    meta_out <- meta_out[keep]
  }

  list(
    schema_version = assoc$schema_version,
    meta = meta_out,
    tables = tables,
    privacy = list(
      sanitised = yaml::verbatim_logical(isTRUE(assoc$privacy$sanitised)),
      audit = audit_list
    )
  )
}

assoc_from_wire <- function(wire) {
  if (!is.list(wire)) stop("Association file must contain a YAML mapping.", call. = FALSE)
  assoc_check_wire_keys(wire, c("schema_version", "meta", "tables", "privacy"), "Association file")
  sv <- wire$schema_version
  if (is.numeric(sv) && length(sv) == 1L && !is.na(sv) && isTRUE(all.equal(as.numeric(sv), 0.1))) {
    sv <- "0.1"
  }
  if (!is.character(sv) || length(sv) != 1L || is.na(sv) || !identical(sv, ASSOC_SCHEMA_VERSION)) {
    stop(sprintf(
      "Unsupported association schema version '%s'. Expected '%s'.",
      if (length(sv) == 0L || is.na(sv)) "NA" else as.character(sv)[1L],
      ASSOC_SCHEMA_VERSION
    ), call. = FALSE)
  }
  if (!is.null(wire$meta) && !is.list(wire$meta)) {
    stop("`meta` must be a mapping.", call. = FALSE)
  }
  if (!is.list(wire$tables) || length(wire$tables) == 0L ||
      is.null(names(wire$tables)) || any(!nzchar(names(wire$tables)))) {
    stop("`tables` must be a non-empty named mapping of table entries.", call. = FALSE)
  }
  if (!is.list(wire$privacy)) {
    stop("`privacy` must be a mapping with `sanitised` and `audit`.", call. = FALSE)
  }
  assoc_check_wire_keys(wire$privacy, c("sanitised", "audit"), "`privacy`")
  if (!is.logical(wire$privacy$sanitised) || length(wire$privacy$sanitised) != 1L ||
      is.na(wire$privacy$sanitised)) {
    stop("`privacy$sanitised` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.list(wire$privacy$audit) && !is.data.frame(wire$privacy$audit)) {
    stop("`privacy$audit` must be a list of audit entries.", call. = FALSE)
  }

  tables <- list()
  for (tn in names(wire$tables)) {
    tw <- wire$tables[[tn]]
    if (!is.list(tw)) {
      stop(sprintf("Table '%s' must be a mapping with `marginals` and `associations`.", tn), call. = FALSE)
    }
    assoc_check_wire_keys(tw, c("marginals", "associations"), sprintf("Table '%s'", tn))
    if (!is.list(tw$marginals)) {
      stop(sprintf("Table '%s' must define a `marginals` list.", tn), call. = FALSE)
    }
    if (!is.list(tw$associations)) {
      stop(sprintf("Table '%s' must define an `associations` list.", tn), call. = FALSE)
    }
    marg_list <- tw$marginals
    marg_rows <- lapply(marg_list, function(m) {
      if (!is.list(m)) {
        stop(sprintf("Table '%s' marginal entries must be mappings.", tn), call. = FALSE)
      }
      var_lab <- assoc_wire_name(m)
      if (!all(c("name", "type", "missing_rate") %in% names(m))) {
        stop(sprintf("Table '%s' marginal '%s' must define `name`, `type`, and `missing_rate`.", tn, var_lab), call. = FALSE)
      }
      assoc_check_wire_keys(
        m, c("name", "type", "missing_rate", "categories", "quantiles"),
        sprintf("Table '%s' marginal '%s'", tn, var_lab)
      )
      tp <- if (is.character(m$type) && length(m$type) == 1L) m$type else NA_character_
      cats <- empty_assoc_categories()
      quants <- empty_assoc_quantiles()
      if (tp %in% ASSOC_CATEGORICAL_TYPES) {
        if ("quantiles" %in% names(m)) {
          stop(sprintf("Table '%s' marginal '%s': categorical marginals must not define `quantiles`.", tn, var_lab), call. = FALSE)
        }
        if (!is.null(m$categories)) {
          if (!is.list(m$categories)) {
            stop(sprintf("Table '%s' marginal '%s': `categories` must be a list.", tn, var_lab), call. = FALSE)
          }
          if (length(m$categories) > 0L) {
            codes <- vapply(m$categories, function(z) {
              if (!is.list(z)) {
                stop(sprintf("Table '%s' marginal '%s': category entries must be mappings.", tn, var_lab), call. = FALSE)
              }
              assoc_check_wire_keys(
                z, c("code", "probability"),
                sprintf("Table '%s' marginal '%s' category", tn, var_lab)
              )
              assoc_wire_scalar_chr(z$code)
            }, character(1))
            probs <- vapply(m$categories, function(z) {
              assoc_wire_scalar_num(z$probability)
            }, numeric(1))
            cats <- tibble::tibble(code = codes, probability = probs)
          }
        }
      } else if (tp %in% c("integer", "decimal", "date", "datetime")) {
        if ("categories" %in% names(m)) {
          stop(sprintf("Table '%s' marginal '%s': continuous marginals must not define `categories`.", tn, var_lab), call. = FALSE)
        }
        if (!is.null(m$quantiles)) {
          if (!is.list(m$quantiles)) {
            stop(sprintf("Table '%s' marginal '%s': `quantiles` must be a mapping.", tn, var_lab), call. = FALSE)
          }
          assoc_check_wire_keys(
            m$quantiles, c("probs", "values"),
            sprintf("Table '%s' marginal '%s' quantiles", tn, var_lab)
          )
          if (!all(c("probs", "values") %in% names(m$quantiles))) {
            stop(sprintf("Table '%s' marginal '%s': `quantiles` must define `probs` and `values`.", tn, var_lab), call. = FALSE)
          }
          qv <- if (tp %in% c("date", "datetime")) {
            assoc_wire_chr_vec(m$quantiles$values)
          } else {
            assoc_wire_num_vec(m$quantiles$values)
          }
          quants <- list(probs = assoc_wire_num_vec(m$quantiles$probs), values = qv)
        }
      } else {
        if ("quantiles" %in% names(m) && !is.null(m$quantiles)) {
          if (!is.list(m$quantiles)) {
            stop(sprintf("Table '%s' marginal '%s': `quantiles` must be a mapping.", tn, var_lab), call. = FALSE)
          }
          quants <- list(
            probs = assoc_wire_num_vec(m$quantiles$probs),
            values = assoc_wire_num_vec(m$quantiles$values)
          )
        }
        if ("categories" %in% names(m) && !is.null(m$categories)) {
          if (!is.list(m$categories)) {
            stop(sprintf("Table '%s' marginal '%s': `categories` must be a list.", tn, var_lab), call. = FALSE)
          }
          if (length(m$categories) > 0L) {
            cats <- tibble::tibble(
              code = vapply(m$categories, function(z) if (is.list(z)) assoc_wire_scalar_chr(z$code) else NA_character_, character(1)),
              probability = vapply(m$categories, function(z) if (is.list(z)) assoc_wire_scalar_num(z$probability) else NA_real_, numeric(1))
            )
          }
        }
      }
      list(
        name = assoc_wire_scalar_chr(m$name),
        type = tp,
        missing_rate = assoc_wire_scalar_num(m$missing_rate),
        categories = cats,
        quantiles = quants
      )
    })
    marg <- if (length(marg_rows) == 0L) {
      empty_assoc_marginals()
    } else {
      tibble::tibble(
        name = vapply(marg_rows, function(z) z$name, character(1)),
        type = vapply(marg_rows, function(z) z$type, character(1)),
        missing_rate = vapply(marg_rows, function(z) z$missing_rate, numeric(1)),
        categories = lapply(marg_rows, function(z) z$categories),
        quantiles = lapply(marg_rows, function(z) z$quantiles)
      )
    }

    asso_list <- tw$associations
    asso_rows <- lapply(asso_list, function(a) {
      if (!is.list(a)) {
        stop(sprintf("Table '%s' association entries must be mappings.", tn), call. = FALSE)
      }
      assoc_check_wire_keys(
        a, c("from", "to", "latent_correlation", "measure", "estimate"),
        sprintf("Table '%s' association entry", tn)
      )
      if (!all(c("from", "to", "latent_correlation") %in% names(a))) {
        stop(sprintf("Table '%s' association entries must define `from`, `to`, and `latent_correlation`.", tn), call. = FALSE)
      }
      list(
        from = assoc_wire_scalar_chr(a$from),
        to = assoc_wire_scalar_chr(a$to),
        latent_correlation = assoc_wire_scalar_num(a$latent_correlation),
        measure = if (is.null(a$measure) || length(a$measure) == 0L) NA_character_ else assoc_wire_scalar_chr(a$measure),
        estimate = if (is.null(a$estimate) || length(a$estimate) == 0L) NA_real_ else assoc_wire_scalar_num(a$estimate)
      )
    })
    asso <- if (length(asso_rows) == 0L) {
      empty_assoc_associations()
    } else {
      tibble::tibble(
        from = vapply(asso_rows, function(z) z$from, character(1)),
        to = vapply(asso_rows, function(z) z$to, character(1)),
        latent_correlation = vapply(asso_rows, function(z) z$latent_correlation, numeric(1)),
        measure = vapply(asso_rows, function(z) z$measure, character(1)),
        estimate = vapply(asso_rows, function(z) z$estimate, numeric(1))
      )
    }

    tables[[tn]] <- list(marginals = marg, associations = asso)
  }

  audit_list <- wire$privacy$audit
  audit <- if (is.data.frame(audit_list)) {
    tibble::as_tibble(audit_list)
  } else if (length(audit_list) > 0L) {
    if (!all(vapply(audit_list, is.list, logical(1)))) {
      stop("`privacy$audit` entries must be mappings.", call. = FALSE)
    }
    audit_rows <- lapply(audit_list, function(z) {
      assoc_check_wire_keys(z, c("table", "name", "action", "detail"), "`privacy$audit` entry")
      if (!all(c("table", "name", "action", "detail") %in% names(z))) {
        stop("`privacy$audit` entries must define `table`, `name`, `action`, and `detail`.", call. = FALSE)
      }
      list(
        table = assoc_wire_scalar_chr(z$table),
        name = assoc_wire_scalar_chr(z$name),
        action = assoc_wire_scalar_chr(z$action),
        detail = assoc_wire_scalar_chr(z$detail)
      )
    })
    tibble::tibble(
      table = vapply(audit_rows, function(z) z$table, character(1)),
      name = vapply(audit_rows, function(z) z$name, character(1)),
      action = vapply(audit_rows, function(z) z$action, character(1)),
      detail = vapply(audit_rows, function(z) z$detail, character(1))
    )
  } else {
    empty_assoc_audit()
  }

  out <- new_wireframe_assoc(
    tables = tables,
    meta = wire$meta %||% list(),
    privacy = list(sanitised = wire$privacy$sanitised, audit = audit)
  )
  validate_assoc(out, error = TRUE)
  out
}

#' Read a companion association file
#'
#' Reads a \code{<wireframe_assoc>} object from the wireframe association YAML
#' format.
#'
#' @param path File path to read from.
#' @return A \code{<wireframe_assoc>} object.
#' @seealso [write_assoc()], [gen_assoc()]
#' @export
read_assoc <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("`path` must be a non-empty file path string.", call. = FALSE)
  }
  if (!file.exists(path)) {
    stop(sprintf("File not found: %s", path), call. = FALSE)
  }
  wire <- yaml::read_yaml(
    path,
    eval.expr = FALSE,
    handlers = list(
      "bool#yes" = assoc_yaml_bool_handler,
      "bool#no" = assoc_yaml_bool_handler
    )
  )
  assoc_from_wire(wire)
}

#' Write a companion association file
#'
#' Writes a \code{<wireframe_assoc>} object in the wireframe association YAML
#' format.
#'
#' @param assoc A \code{<wireframe_assoc>} object.
#' @param path File path to write to.
#' @return `path` invisibly.
#' @seealso [read_assoc()], [gen_assoc()]
#' @export
write_assoc <- function(assoc, path) {
  if (!inherits(assoc, "wireframe_assoc")) {
    stop("`assoc` must be a <wireframe_assoc> object.", call. = FALSE)
  }
  validate_assoc(assoc, error = TRUE)
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("`path` must be a non-empty file path string.", call. = FALSE)
  }
  yaml::write_yaml(assoc_to_wire(assoc), path, precision = 15)
  invisible(path)
}
