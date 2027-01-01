assoc_correlation_matrix <- function(assoc_table) {
  marg <- assoc_table$marginals
  nm <- as.character(marg$name)
  p <- length(nm)
  if (p == 0L) {
    return(matrix(numeric(), nrow = 0L, ncol = 0L))
  }
  R <- diag(1, nrow = p, ncol = p)
  dimnames(R) <- list(nm, nm)
  asso <- assoc_table$associations
  if (is.data.frame(asso) && nrow(asso) > 0L) {
    for (i in seq_len(nrow(asso))) {
      fi <- match(asso$from[i], nm)
      ti <- match(asso$to[i], nm)
      if (!is.na(fi) && !is.na(ti) && fi != ti) {
        val <- as.numeric(asso$latent_correlation[i])
        if (is.finite(val)) {
          val <- max(-0.99, min(0.99, val))
          R[fi, ti] <- val
          R[ti, fi] <- val
        }
      }
    }
  }
  out <- assoc_nearest_pd(R)
  dimnames(out) <- list(nm, nm)
  out
}

assoc_parse_quantile_values <- function(values, type) {
  if (type == "date") {
    as.numeric(as.Date(as.character(values)))
  } else if (type == "datetime") {
    as.numeric(as.POSIXct(gsub("T", " ", as.character(values)), tz = "UTC"))
  } else {
    as.numeric(values)
  }
}

assoc_apply_bounds <- function(values, row, type) {
  lo <- parse_bound_value(row$min[1L], type)
  hi <- parse_bound_value(row$max[1L], type)
  if (type == "date") {
    if (!is.null(lo)) values <- pmax(values, as.numeric(as.Date(lo)))
    if (!is.null(hi)) values <- pmin(values, as.numeric(as.Date(hi)))
  } else if (type == "datetime") {
    if (!is.null(lo)) values <- pmax(values, as.numeric(lo))
    if (!is.null(hi)) values <- pmin(values, as.numeric(hi))
  } else {
    if (!is.null(lo)) values <- pmax(values, if (type == "integer") ceiling(as.numeric(lo)) else as.numeric(lo))
    if (!is.null(hi)) values <- pmin(values, if (type == "integer") floor(as.numeric(hi)) else as.numeric(hi))
  }
  values
}

assoc_conditional_draw <- function(zmat, R, j, rows) {
  m <- length(rows)
  p <- ncol(zmat)
  if (p <= 1L || is.null(R)) return(stats::rnorm(m))
  other <- setdiff(seq_len(p), j)
  S <- R[other, other, drop = FALSE]
  rj <- R[j, other]
  coef <- tryCatch(as.numeric(solve(S, rj)), error = function(e) rep(0, length(other)))
  if (length(coef) != length(other) || any(!is.finite(coef))) coef <- rep(0, length(other))
  cond_var <- 1 - sum(rj * coef)
  cond_var <- if (is.finite(cond_var) && cond_var > 0) cond_var else 1
  means <- as.numeric(zmat[rows, other, drop = FALSE] %*% coef)
  means + sqrt(cond_var) * stats::rnorm(m)
}

assoc_draw_values <- function(col_name, marginal, dict_row, n, z, lang = NULL, labelled = FALSE) {
  tp <- as.character(marginal$type[1L])
  u <- stats::pnorm(z)

  if (tp %in% ASSOC_CATEGORICAL_TYPES) {
    cats <- marginal$categories[[1L]]
    if (!is.data.frame(cats) || nrow(cats) == 0L) {
      stop(sprintf("Association marginal for '%s' has no categories.", col_name), call. = FALSE)
    }
    codes <- as.character(cats$code)
    probs <- as.numeric(cats$probability)
    keep <- probs > 0
    codes <- codes[keep]
    probs <- probs[keep]
    probs <- probs / sum(probs)
    cum <- pmin(cumsum(probs), 1)
    idx <- findInterval(u, cum) + 1L
    idx <- pmin(pmax(idx, 1L), length(codes))
    raw <- codes[idx]

    if (tp == "boolean") {
      raw_low <- tolower(raw)
      if (!all(raw_low %in% c("true", "false"))) {
        stop(sprintf("Boolean association marginal for '%s' must use 'true'/'false' codes.", col_name), call. = FALSE)
      }
      vals <- raw_low == "true"
      return(list(display = vals, codes = vals))
    }

    display <- raw
    if (!is.null(lang) && nzchar(lang) && !isTRUE(labelled)) {
      opt <- dict_row$options[[1L]]
      if (is.data.frame(opt) && nrow(opt) > 0L) {
        col_nm <- resolve_label_col(names(opt), "option_label", lang = lang)
        if (!is.null(col_nm)) {
          lbls <- as.character(opt[[col_nm]])
          fallback <- as.character(opt$option_label)
          bad <- is.na(lbls) | !nzchar(lbls)
          lbls[bad] <- fallback[bad]
          mapped <- lbls[match(raw, as.character(opt$option_code))]
          no_map <- is.na(mapped)
          mapped[no_map] <- raw[no_map]
          display <- mapped
        }
      }
    }
    return(list(display = display, codes = raw))
  }

  q <- marginal$quantiles[[1L]]
  probs <- as.numeric(q$probs)
  vals_num <- assoc_parse_quantile_values(q$values, tp)
  u_clamped <- pmin(pmax(u, probs[1L]), probs[length(probs)])
  mapped <- stats::approx(
    x = probs, y = vals_num, xout = u_clamped,
    rule = 2, ties = "ordered"
  )$y
  low <- u < probs[1L]
  if (any(low)) {
    slope <- (vals_num[2L] - vals_num[1L]) / (probs[2L] - probs[1L])
    mapped[low] <- vals_num[1L] + (u[low] - probs[1L]) * slope
  }
  high <- u > probs[length(probs)]
  if (any(high)) {
    k <- length(probs)
    slope <- (vals_num[k] - vals_num[k - 1L]) / (probs[k] - probs[k - 1L])
    mapped[high] <- vals_num[k] + (u[high] - probs[k]) * slope
  }

  if (tp == "integer") {
    mapped <- round(mapped)
    mapped <- assoc_apply_bounds(mapped, dict_row, tp)
    lo <- parse_bound_value(dict_row$min[1L], tp)
    hi <- parse_bound_value(dict_row$max[1L], tp)
    within_int <- all(abs(mapped) <= .Machine$integer.max) &&
      (is.null(lo) || abs(as.numeric(lo)) <= .Machine$integer.max) &&
      (is.null(hi) || abs(as.numeric(hi)) <= .Machine$integer.max)
    if (within_int) mapped <- as.integer(mapped)
    return(list(display = mapped, codes = mapped))
  }
  if (tp == "decimal") {
    mapped <- assoc_apply_bounds(as.numeric(mapped), dict_row, tp)
    return(list(display = mapped, codes = mapped))
  }
  if (tp == "date") {
    mapped <- round(mapped)
    mapped <- assoc_apply_bounds(mapped, dict_row, tp)
    out <- as.Date(mapped, origin = "1970-01-01")
    return(list(display = out, codes = out))
  }
  if (tp == "datetime") {
    mapped <- round(mapped)
    mapped <- assoc_apply_bounds(mapped, dict_row, tp)
    out <- as.POSIXct(mapped, origin = "1970-01-01", tz = "UTC")
    return(list(display = out, codes = out))
  }
  stop(sprintf("Unsupported association marginal type '%s' for '%s'.", tp, col_name), call. = FALSE)
}
