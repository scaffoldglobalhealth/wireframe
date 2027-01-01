#' Generate synthetic data from a \code{<wireframe_dict>}
#'
#' Creates synthetic data for one or more tables from a dictionary. Values
#' follow each variable's type, allowed options (excluding options marked
#' `is_missing`), `min`/`max` bounds, `required` and `unique` flags, `relevant`
#' skip logic, `constraint` rules, missingness, and links between tables
#' (`meta$relationships`). When a \code{<wireframe_assoc>} is supplied, its
#' calibrated marginals and associations are used for a single-table
#' dictionary while dictionary rules still apply.
#'
#' @param dict A \code{<wireframe_dict>} object.
#' @param n Integer; number of rows to generate for each table. Default `300L`.
#' @param assoc Optional \code{<wireframe_assoc>} object (see [gen_assoc()] and
#'   [read_assoc()]). When supplied, calibrated marginals and associations are
#'   used for a single-table dictionary while dictionary rules still apply.
#' @param seed Optional integer random seed. The random number generator state
#'   is restored when the function finishes.
#' @param lang Optional language code (for example `"en"` or `"fr"`). When
#'   supplied and `labelled = FALSE`, categorical columns use the
#'   \code{option_label_<lang>} text instead of the raw `option_code` values.
#' @param missing_rate Numeric between 0 and 1; baseline share of missing
#'   values for columns that are not required or unique. Default `0.05`. When
#'   `assoc` supplies a marginal for a column, its `missing_rate` is used
#'   instead for that column.
#' @param labelled Logical; if `TRUE`, return raw codes and add variable and
#'   value labels with [apply_labels()]. Default `FALSE`.
#'
#' @return A tibble for a single-table dictionary, or a named list of tibbles
#'   (one per table) for a multi-table dictionary.
#' @export
gen_data <- function(dict,
                     n = 300L,
                     assoc = NULL,
                     seed = NULL,
                     lang = NULL,
                     missing_rate = 0.05,
                     labelled = FALSE) {
  validate_dict(dict, error = TRUE)
  assoc_tbl <- NULL
  if (!is.null(assoc)) {
    if (!inherits(assoc, "wireframe_assoc")) {
      stop("`assoc` must be a <wireframe_assoc> object.", call. = FALSE)
    }
    validate_assoc(assoc, dict = dict, error = TRUE)
    tbls_check <- unique(dict$table)
    if (length(tbls_check) != 1L) {
      stop("`assoc` is currently supported for single-table dictionaries only.", call. = FALSE)
    }
    if (!tbls_check[1L] %in% names(assoc$tables)) {
      stop(sprintf("Association object has no entry for table '%s'.", tbls_check[1L]), call. = FALSE)
    }
    assoc_tbl <- assoc$tables[[tbls_check[1L]]]
  }
  n <- as.integer(n)
  if (is.na(n) || n < 1L) stop("`n` must be a positive integer.", call. = FALSE)
  if (!is.numeric(missing_rate) || length(missing_rate) != 1L || missing_rate < 0 || missing_rate >= 1) {
    stop("`missing_rate` must be a number in [0, 1).", call. = FALSE)
  }

  # Preserve caller RNG state when seed is supplied
  if (!is.null(seed)) {
    has_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    old_seed <- if (has_seed) get(".Random.seed", envir = .GlobalEnv, inherits = FALSE) else NULL
    on.exit({
      if (has_seed) {
        assign(".Random.seed", old_seed, envir = .GlobalEnv)
      } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
        rm(".Random.seed", envir = .GlobalEnv)
      }
    }, add = TRUE)
    set.seed(as.integer(seed))
  }

  # Warn if any rows have untranslatable raw expressions saved in ext
  for (i in seq_len(nrow(dict))) {
    ext_i <- dict$ext[[i]] %||% list()
    if (!is.null(ext_i[["raw_relevant"]]) && !is.na(ext_i[["raw_relevant"]])) {
      warning(sprintf(
        "Variable '%s' has an untranslatable `relevant` expression preserved in ext; skipped during simulation.",
        dict$name[i]
      ), call. = FALSE)
    }
    if (!is.null(ext_i[["raw_constraint"]]) && !is.na(ext_i[["raw_constraint"]])) {
      warning(sprintf(
        "Variable '%s' has an untranslatable `constraint` expression preserved in ext; skipped during simulation.",
        dict$name[i]
      ), call. = FALSE)
    }
  }

  tbls <- unique(dict$table)
  assoc_marginals <- if (!is.null(assoc_tbl)) assoc_tbl$marginals else NULL
  assoc_vals <- NULL
  assoc_names <- character()
  assoc_R <- NULL
  assoc_z <- NULL
  if (!is.null(assoc_tbl)) {
    marg <- assoc_tbl$marginals
    assoc_vals <- list()
    if (is.data.frame(marg) && nrow(marg) > 0L) {
      R <- assoc_correlation_matrix(assoc_tbl)
      p <- nrow(marg)
      assoc_names <- as.character(marg$name)
      assoc_R <- R
      eig <- eigen(R, symmetric = TRUE)
      L <- eig$vectors %*% diag(sqrt(pmax(eig$values, 0)), nrow = p, ncol = p)
      z <- matrix(stats::rnorm(n * p), nrow = n, ncol = p) %*% t(L)
      assoc_z <- z
      sub_one <- dict[dict$table == tbls[1L], , drop = FALSE]
      for (j in seq_len(p)) {
        nm <- marg$name[j]
        row <- sub_one[match(nm, sub_one$name), , drop = FALSE]
        if (isTRUE(row$unique[1L])) next
        assoc_vals[[nm]] <- assoc_draw_values(
          nm, marg[j, , drop = FALSE], row, n, z[, j],
          lang = lang, labelled = labelled
        )
      }
    }
  }

  rels <- dict_meta(dict)$relationships
  if (!is.data.frame(rels)) {
    rels <- tibble::tibble(
      parent_table = character(), parent_key = character(),
      child_table = character(), child_key = character()
    )
  }

  tbl_deps <- lapply(tbls, function(tn) {
    if (nrow(rels) == 0L) return(character())
    unique(rels$parent_table[rels$child_table == tn])
  })
  names(tbl_deps) <- tbls
  tbl_order <- topo_sort(tbls, tbl_deps, warn_label = "tables")

  out_tables <- list()
  out_eval_tables <- list()
  for (tn in tbl_order) {
    sub_dict <- dict[dict$table == tn, , drop = FALSE]
    col_order <- order_vars_topo(sub_dict)
    df <- tibble::tibble(.rows = n)
    eval_df <- tibble::tibble(.rows = n)

    # First inject foreign keys from parent tables (use raw codes in eval_df)
    fk_rels <- if (nrow(rels) > 0L) rels[rels$child_table == tn, , drop = FALSE] else rels
    fk_cols <- character()
    for (ri in seq_len(nrow(fk_rels))) {
      pt <- fk_rels$parent_table[ri]
      pk <- fk_rels$parent_key[ri]
      ck <- fk_rels$child_key[ri]
      if (pt %in% names(out_tables) && pk %in% names(out_tables[[pt]])) {
        valid_idx <- which(!is.na(out_eval_tables[[pt]][[pk]]))
        if (length(valid_idx) > 0L) {
          fk_idx <- sample_vec(valid_idx, size = n, replace = TRUE)
          df[[ck]] <- out_tables[[pt]][[pk]][fk_idx]
          eval_df[[ck]] <- out_eval_tables[[pt]][[pk]][fk_idx]
          fk_cols <- c(fk_cols, ck)
        } else {
          warning(sprintf(
            "Foreign key relationship %s.%s -> %s.%s could not be linked; all parent key values are NA.",
            pt, pk, tn, ck
          ), call. = FALSE)
        }
      } else {
        warning(sprintf(
          "Foreign key relationship %s.%s -> %s.%s could not be linked; key column '%s' not found in parent table.",
          pt, pk, tn, ck, pk
        ), call. = FALSE)
      }
    }

    for (cn in col_order) {
      if (cn %in% fk_cols) next
      row_idx <- match(cn, sub_dict$name)
      row <- sub_dict[row_idx, , drop = FALSE]
      req <- isTRUE(row$required[1L])
      uniq <- isTRUE(row$unique[1L])
      miss_p <- if (req || uniq) {
        0
      } else if (!is.null(assoc_marginals) && cn %in% assoc_marginals$name) {
        assoc_marginals$missing_rate[match(cn, assoc_marginals$name)]
      } else {
        missing_rate
      }

      id_offset <- 0L
      if (!is.null(assoc_vals) && cn %in% names(assoc_vals)) {
        vals <- assoc_vals[[cn]]$display
        eval_vals <- assoc_vals[[cn]]$codes
      } else {
        drawn <- draw_column(row, n = n, lang = lang, labelled = labelled, return_both = TRUE, id_offset = id_offset)
        id_offset <- id_offset + n
        vals <- drawn$display
        eval_vals <- drawn$codes
      }

      # Apply baseline missingness
      if (miss_p > 0 && n > 0L) {
        miss_mask <- stats::runif(n) < miss_p
        vals[miss_mask] <- NA
        eval_vals[miss_mask] <- NA
      }

      df[[cn]] <- vals
      eval_df[[cn]] <- eval_vals

      # Enforce `relevant` skip logic (skip -> NA)
      rel_expr <- row$relevant[1L]
      if (!is.na(rel_expr) && nzchar(trimws(rel_expr))) {
        keep <- tryCatch(
          expr_eval(rel_expr, eval_df, na_false = TRUE),
          error = function(e) {
            warning(sprintf("Could not evaluate `relevant` for '%s': %s", cn, conditionMessage(e)), call. = FALSE)
            rep(TRUE, n)
          }
        )
        df[[cn]][!keep] <- NA
        eval_df[[cn]][!keep] <- NA
      }

      # Enforce cross-column `constraint` via vectorized resampling retries
      con_expr <- row$constraint[1L]
      if (!is.na(con_expr) && nzchar(trimws(con_expr))) {
        con_vars <- setdiff(tryCatch(expr_vars(con_expr), error = function(e) character()), cn)
        if (all(con_vars %in% names(eval_df))) {
          con_failed_eval <- FALSE
          for (attempt in seq_len(10L)) {
            ok <- tryCatch(
              expr_eval(con_expr, eval_df, na_false = FALSE),
              error = function(e) {
                warning(sprintf("Could not evaluate `constraint` for '%s': %s", cn, conditionMessage(e)), call. = FALSE)
                con_failed_eval <<- TRUE
                rep(TRUE, n)
              }
            )
            if (con_failed_eval) break
            bad <- which(!is.na(eval_df[[cn]]) & !is.na(ok) & !ok)
            if (length(bad) == 0L) break
            used_vals <- if (uniq) stats::na.omit(eval_df[[cn]][-bad]) else NULL
            if (!is.null(assoc_vals) && cn %in% names(assoc_vals)) {
              marg_row <- assoc_marginals[match(cn, assoc_marginals$name), , drop = FALSE]
              j_assoc <- match(cn, assoc_names)
              new_z <- if (!is.na(j_assoc) && !is.null(assoc_z) && !is.null(assoc_R)) {
                assoc_conditional_draw(assoc_z, assoc_R, j_assoc, bad)
              } else {
                stats::rnorm(length(bad))
              }
              if (!is.na(j_assoc) && !is.null(assoc_z)) assoc_z[bad, j_assoc] <- new_z
              redrawn <- assoc_draw_values(
                cn, marg_row, row, length(bad), new_z,
                lang = lang, labelled = labelled
              )
            } else {
              redrawn <- draw_column(
                row, n = length(bad), lang = lang, labelled = labelled,
                return_both = TRUE, id_offset = id_offset, total_n = n,
                used = used_vals
              )
            }
            id_offset <- id_offset + length(bad)
            df[[cn]][bad] <- redrawn$display
            eval_df[[cn]][bad] <- redrawn$codes
          }
          if (!con_failed_eval) {
            ok_final <- tryCatch(expr_eval(con_expr, eval_df, na_false = FALSE), error = function(e) rep(TRUE, n))
            still_bad <- which(!is.na(eval_df[[cn]]) & !is.na(ok_final) & !ok_final)
            if (length(still_bad) > 0L) {
              if (!req) {
                df[[cn]][still_bad] <- NA
                eval_df[[cn]][still_bad] <- NA
              } else {
                warning(sprintf(
                  "Constraint for required variable '%s' could not be satisfied for %d row(s) after 10 retries.",
                  cn, length(still_bad)
                ), call. = FALSE)
              }
            }
          }
        }
      }
    }

    extra_fks <- setdiff(fk_cols, sub_dict$name)
    final_cols <- intersect(c(extra_fks, sub_dict$name), names(df))
    df <- df[, final_cols, drop = FALSE]
    eval_df <- eval_df[, final_cols, drop = FALSE]

    if (labelled) {
      df <- apply_labels(df, sub_dict, lang = lang)
    }
    out_tables[[tn]] <- df
    out_eval_tables[[tn]] <- eval_df
  }

  if (length(out_tables) == 1L) out_tables[[1L]] else out_tables
}

# Detect reachability (from -> target) in a dependency map
can_reach <- function(from, target, deps) {
  visited <- character()
  stack <- deps[[from]] %||% character()
  while (length(stack) > 0L) {
    cur <- stack[1L]
    stack <- stack[-1L]
    if (cur == target) return(TRUE)
    if (cur %in% visited) next
    visited <- c(visited, cur)
    stack <- c(stack, deps[[cur]] %||% character())
  }
  FALSE
}

# Order variables so `relevant` dependencies are hard edges and `constraint`
# dependencies are added only when they do not introduce a cycle (handles
# symmetric constraints like start <= end and end >= start cleanly).
order_vars_topo <- function(sub_dict) {
  vars <- sub_dict$name
  deps <- stats::setNames(vector("list", length(vars)), vars)

  for (i in seq_len(nrow(sub_dict))) {
    nm <- sub_dict$name[i]
    rel_v <- if (!is.na(sub_dict$relevant[i]) && nzchar(trimws(sub_dict$relevant[i]))) {
      intersect(expr_vars(sub_dict$relevant[i]), setdiff(vars, nm))
    } else {
      character()
    }
    deps[[nm]] <- unique(rel_v)
  }

  for (i in seq_len(nrow(sub_dict))) {
    nm <- sub_dict$name[i]
    if (!is.na(sub_dict$constraint[i]) && nzchar(trimws(sub_dict$constraint[i]))) {
      con_v <- intersect(expr_vars(sub_dict$constraint[i]), setdiff(vars, nm))
      for (cv in con_v) {
        if (!cv %in% deps[[nm]] && !can_reach(cv, nm, deps)) {
          deps[[nm]] <- c(deps[[nm]], cv)
        }
      }
    }
  }

  topo_sort(vars, deps, warn_label = "variables")
}

bound_decimals <- function(a, b) {
  decs <- function(x) {
    s <- format(x, digits = 10L, scientific = FALSE, trim = TRUE)
    if (!grepl("\\.", s)) return(0L)
    nchar(sub("^[^.]*\\.", "", s))
  }
  max(2L, decs(a), decs(b))
}

draw_column <- function(row, n, lang = NULL, labelled = FALSE, return_both = FALSE,
                        id_offset = 0L, total_n = n, used = NULL) {
  wrap <- function(display, codes = display) {
    if (return_both) list(display = display, codes = codes) else display
  }
  tp <- row$type[1L]
  nm <- row$name[1L]
  uniq <- isTRUE(row$unique[1L])
  lo <- parse_bound_value(row$min[1L], tp)
  hi <- parse_bound_value(row$max[1L], tp)

  if (tp == "integer") {
    if (is.null(lo) && is.null(hi)) {
      a <- 0; b <- 100
    } else if (!is.null(lo) && is.null(hi)) {
      a <- ceiling(as.numeric(lo)); b <- a + 100
    } else if (is.null(lo) && !is.null(hi)) {
      b <- floor(as.numeric(hi)); a <- b - 100
    } else {
      a <- ceiling(as.numeric(lo)); b <- floor(as.numeric(hi))
    }
    span <- b - a + 1
    if (span < 1) {
      stop(sprintf("Integer variable '%s' has bounds containing no valid integer.", nm), call. = FALSE)
    }
    if (span <= 1e7) {
      if (uniq && !is.null(used) && length(used) > 0L) {
        pool <- setdiff(seq.int(a, b), used)
        can_uniq <- length(pool) >= n
        if (!can_uniq) {
          warning(sprintf("Cannot maintain `unique = TRUE` for integer '%s': unused pool exhausted.", nm), call. = FALSE)
          pool <- seq.int(a, b)
        }
        raw <- sample_vec(pool, size = n, replace = !can_uniq)
      } else {
        can_uniq <- uniq && span >= n
        if (uniq && span < n) {
          warning(sprintf("Cannot enforce `unique = TRUE` for integer '%s': range [%g, %g] has fewer than %d values.", nm, a, b, n), call. = FALSE)
        }
        raw <- a + sample.int(span, size = n, replace = !can_uniq) - 1
      }
    } else {
      if (uniq) {
        raw <- numeric()
        seen <- if (!is.null(used)) as.numeric(used) else numeric()
        tries <- 0L
        while (length(raw) < n && tries < 20L) {
          need <- n - length(raw)
          cand <- pmin(pmax(floor(stats::runif(need * 2L, min = a, max = b + 1)), a), b)
          cand <- setdiff(unique(cand), c(seen, raw))
          raw <- c(raw, utils::head(cand, need))
          tries <- tries + 1L
        }
        if (length(raw) < n) {
          extra <- pmin(pmax(floor(stats::runif(n - length(raw), min = a, max = b + 1)), a), b)
          raw <- c(raw, extra)
        }
      } else {
        raw <- pmin(pmax(floor(stats::runif(n, min = a, max = b + 1)), a), b)
      }
    }
    if (abs(a) <= .Machine$integer.max && abs(b) <= .Machine$integer.max) {
      raw <- as.integer(raw)
    }
    return(wrap(raw))
  }

  if (tp == "decimal") {
    if (is.null(lo) && is.null(hi)) {
      a <- 0; b <- 100
    } else if (!is.null(lo) && is.null(hi)) {
      a <- as.numeric(lo); b <- a + 100
    } else if (is.null(lo) && !is.null(hi)) {
      b <- as.numeric(hi); a <- b - 100
    } else {
      a <- as.numeric(lo); b <- as.numeric(hi)
    }
    digits <- bound_decimals(a, b)
    vals <- if (a == b) {
      rep(a, n)
    } else {
      v <- round(stats::runif(n, min = a, max = b), digits)
      pmin(pmax(v, a), b)
    }
    return(wrap(vals))
  }

  if (tp == "date") {
    if (is.null(lo) && is.null(hi)) {
      a <- as.Date("2025-01-01"); b <- as.Date("2025-12-31")
    } else if (!is.null(lo) && is.null(hi)) {
      a <- as.Date(lo); b <- a + 365L
    } else if (is.null(lo) && !is.null(hi)) {
      b <- as.Date(hi); a <- b - 365L
    } else {
      a <- as.Date(lo); b <- as.Date(hi)
    }
    # O(n) integer day-offset sampling (never allocates huge seq.Date vectors)
    days <- as.numeric(b - a)
    span <- days + 1
    if (uniq && !is.null(used) && length(used) > 0L && span <= 1e7) {
      used_off <- as.numeric(as.Date(used) - a)
      pool_off <- setdiff(seq.int(0, days), used_off)
      can_uniq <- length(pool_off) >= n
      if (!can_uniq) {
        warning(sprintf("Cannot maintain `unique = TRUE` for date '%s': unused pool exhausted.", nm), call. = FALSE)
        pool_off <- seq.int(0, days)
      }
      offsets <- sample_vec(pool_off, size = n, replace = !can_uniq)
    } else if (span <= 1e7) {
      can_uniq <- uniq && span >= n
      if (uniq && span < n) {
        warning(sprintf("Cannot enforce `unique = TRUE` for date '%s': range has fewer than %d days.", nm, n), call. = FALSE)
      }
      offsets <- sample.int(span, size = n, replace = !can_uniq) - 1
    } else {
      offsets <- pmin(pmax(floor(stats::runif(n, min = 0, max = span)), 0), days)
    }
    return(wrap(a + offsets))
  }

  if (tp == "datetime") {
    if (is.null(lo) && is.null(hi)) {
      a <- as.POSIXct("2025-01-01 00:00:00", tz = "UTC")
      b <- as.POSIXct("2025-12-31 23:59:59", tz = "UTC")
    } else if (!is.null(lo) && is.null(hi)) {
      a <- as.POSIXct(lo, tz = "UTC"); b <- a + 365 * 86400
    } else if (is.null(lo) && !is.null(hi)) {
      b <- as.POSIXct(hi, tz = "UTC"); a <- b - 365 * 86400
    } else {
      a <- as.POSIXct(lo, tz = "UTC"); b <- as.POSIXct(hi, tz = "UTC")
    }
    an <- as.numeric(a)
    bn <- as.numeric(b)
    secs <- if (an == bn) {
      rep(an, n)
    } else {
      pmin(pmax(round(stats::runif(n, min = an, max = bn)), an), bn)
    }
    return(wrap(as.POSIXct(secs, origin = "1970-01-01", tz = "UTC")))
  }

  if (tp == "boolean") {
    return(wrap(sample_vec(c(TRUE, FALSE), size = n, replace = TRUE)))
  }

  if (tp %in% c("select_one", "select_multiple")) {
    opt <- row$options[[1L]]
    if (!is.data.frame(opt) || nrow(opt) == 0L) {
      return(wrap(rep(NA_character_, n)))
    }
    if ("is_missing" %in% names(opt)) {
      non_miss <- is.na(opt$is_missing) | !opt$is_missing
      if (any(non_miss)) opt <- opt[non_miss, , drop = FALSE]
    }
    raw_codes <- as.character(opt$option_code)
    disp_vals <- if (!is.null(lang) && !labelled) {
      col_nm <- resolve_label_col(names(opt), "option_label", lang = lang)
      out_v <- opt[[col_nm]]
      miss_v <- is.na(out_v) | !nzchar(out_v)
      out_v[miss_v] <- opt$option_label[miss_v]
      as.character(out_v)
    } else {
      raw_codes
    }
    if (tp == "select_one") {
      avail_idx <- seq_along(raw_codes)
      if (uniq && !is.null(used) && length(used) > 0L) {
        avail_idx <- which(!raw_codes %in% as.character(used))
      }
      can_uniq <- uniq && length(avail_idx) >= n
      if (uniq && length(avail_idx) < n) {
        warning(sprintf("Cannot enforce `unique = TRUE` for select_one '%s': only %d unused option(s) available.", nm, length(avail_idx)), call. = FALSE)
        if (length(avail_idx) == 0L) avail_idx <- seq_along(raw_codes)
      }
      idx <- sample_vec(avail_idx, size = n, replace = !can_uniq)
      return(wrap(disp_vals[idx], raw_codes[idx]))
    } else {
      max_k <- min(3L, length(raw_codes))
      idxs <- lapply(seq_len(n), function(i) {
        k <- sample.int(max_k, size = 1L)
        sample.int(length(raw_codes), size = k, replace = FALSE)
      })
      d_out <- vapply(idxs, function(ii) paste(disp_vals[ii], collapse = " "), character(1))
      c_out <- vapply(idxs, function(ii) paste(raw_codes[ii], collapse = " "), character(1))
      return(wrap(d_out, c_out))
    }
  }

  if (tp == "geopoint") {
    lat <- round(stats::runif(n, -15, 15), 5)
    lon <- round(stats::runif(n, -15, 45), 5)
    return(wrap(sprintf("%.5f %.5f", lat, lon)))
  }

  # Default: text
  if (uniq) {
    width <- max(4L, nchar(as.character(id_offset + total_n)))
    prefix <- toupper(substr(gsub("[^A-Za-z0-9]", "", nm), 1L, 3L))
    if (!nzchar(prefix)) prefix <- "ID"
    return(wrap(sprintf(paste0("%s_%0", width, "d"), prefix, seq.int(id_offset + 1L, id_offset + n))))
  }
  wrap(paste0(nm, "_", sample.int(9999L, size = n, replace = TRUE)))
}
