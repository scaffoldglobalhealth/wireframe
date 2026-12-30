# Safe, dependency-free recursive-descent parser and evaluator for the
# wireframe expression mini-DSL (see spec/expr-dsl.md).
# Never calls eval(parse()).

expr_tokenize <- function(text) {
  chars <- strsplit(text, "", fixed = TRUE)[[1L]]
  n <- length(chars)
  i <- 1L
  tokens <- list()
  push <- function(type, value) {
    tokens[[length(tokens) + 1L]] <<- list(type = type, value = value)
  }
  prev_is_value <- function() {
    length(tokens) > 0L && tokens[[length(tokens)]]$type %in% c("IDENT", "STRING", "NUMBER", "BOOL", "RPAREN")
  }

  while (i <= n) {
    ch <- chars[i]
    if (grepl("\\s", ch)) {
      i <- i + 1L
      next
    }
    # Two-character operators
    two <- if (i < n) paste0(ch, chars[i + 1L]) else ""
    if (two %in% c("==", "!=", "<=", ">=")) {
      push("OP", two)
      i <- i + 2L
      next
    }
    if (ch %in% c("<", ">")) {
      push("OP", ch)
      i <- i + 1L
      next
    }
    if (ch == "(") { push("LPAREN", ch); i <- i + 1L; next }
    if (ch == ")") { push("RPAREN", ch); i <- i + 1L; next }
    if (ch == ",") { push("COMMA", ch); i <- i + 1L; next }

    # String literals (single or double quotes with backslash escapes)
    if (ch %in% c("'", "\"")) {
      quote <- ch
      i <- i + 1L
      buf <- character()
      closed <- FALSE
      while (i <= n) {
        c2 <- chars[i]
        if (c2 == "\\") {
          if (i == n) {
            stop("Unterminated escape sequence in expression: ", text, call. = FALSE)
          }
          buf <- c(buf, chars[i + 1L])
          i <- i + 2L
          next
        }
        if (c2 == quote) {
          closed <- TRUE
          i <- i + 1L
          break
        }
        buf <- c(buf, c2)
        i <- i + 1L
      }
      if (!closed) stop("Unterminated string literal in expression: ", text, call. = FALSE)
      push("STRING", paste(buf, collapse = ""))
      next
    }

    # Numeric literals (leading dot, unary +/-, scientific notation 1e-5)
    is_num_start <- grepl("[0-9]", ch) ||
      (ch == "." && i < n && grepl("[0-9]", chars[i + 1L])) ||
      (ch %in% c("-", "+") && i < n && (grepl("[0-9]", chars[i + 1L]) || (chars[i + 1L] == "." && i + 1L < n && grepl("[0-9]", chars[i + 2L]))) && !prev_is_value())
    if (is_num_start) {
      start <- i
      if (ch %in% c("-", "+")) i <- i + 1L
      while (i <= n && grepl("[0-9.]", chars[i])) i <- i + 1L
      if (i <= n && chars[i] %in% c("e", "E")) {
        i <- i + 1L
        if (i <= n && chars[i] %in% c("-", "+")) i <- i + 1L
        while (i <= n && grepl("[0-9]", chars[i])) i <- i + 1L
      }
      num_str <- paste(chars[start:(i - 1L)], collapse = "")
      num_val <- suppressWarnings(as.numeric(num_str))
      if (is.na(num_val)) stop("Invalid number '", num_str, "' in expression: ", text, call. = FALSE)
      push("NUMBER", num_val)
      next
    }

    # Identifiers and keywords
    if (grepl("[A-Za-z_]", ch)) {
      start <- i
      while (i <= n && grepl("[A-Za-z0-9_.]", chars[i])) i <- i + 1L
      word <- paste(chars[start:(i - 1L)], collapse = "")
      low <- tolower(word)
      if (low %in% c("and", "or", "not", "in", "is_na", "contains")) {
        push(toupper(low), low)
      } else if (low == "true") {
        push("BOOL", TRUE)
      } else if (low == "false") {
        push("BOOL", FALSE)
      } else {
        push("IDENT", word)
      }
      next
    }

    stop(sprintf("Unexpected character '%s' in expression: %s", ch, text), call. = FALSE)
  }

  push("EOF", "")
  tokens
}

expr_parse <- function(text) {
  if (is.null(text) || length(text) != 1L || is.na(text) || !nzchar(trimws(text))) {
    return(NULL)
  }
  tokens <- expr_tokenize(text)
  pos <- 1L
  peek <- function() tokens[[pos]]
  advance <- function() {
    tok <- tokens[[pos]]
    pos <<- pos + 1L
    tok
  }
  expect <- function(type) {
    tok <- peek()
    if (tok$type != type) {
      stop(sprintf("Expected %s but got %s ('%s') in expression: %s",
                   type, tok$type, tok$value, text), call. = FALSE)
    }
    advance()
  }

  parse_literal <- function() {
    tok <- peek()
    if (tok$type %in% c("STRING", "NUMBER", "BOOL")) {
      advance()
      list(kind = "lit", value = tok$value)
    } else {
      stop(sprintf("Expected literal value but got %s ('%s') in expression: %s",
                   tok$type, tok$value, text), call. = FALSE)
    }
  }

  parse_value <- function() {
    tok <- peek()
    if (tok$type == "IDENT") {
      advance()
      list(kind = "var", name = tok$value)
    } else {
      parse_literal()
    }
  }

  parse_or <- function() {
    node <- parse_and()
    while (peek()$type == "OR") {
      advance()
      node <- list(kind = "or", left = node, right = parse_and())
    }
    node
  }

  parse_and <- function() {
    node <- parse_not()
    while (peek()$type == "AND") {
      advance()
      node <- list(kind = "and", left = node, right = parse_not())
    }
    node
  }

  parse_not <- function() {
    if (peek()$type == "NOT") {
      advance()
      return(list(kind = "not", expr = parse_not()))
    }
    parse_primary()
  }

  parse_primary <- function() {
    tok <- peek()
    if (tok$type == "LPAREN") {
      advance()
      node <- parse_or()
      expect("RPAREN")
      return(node)
    }
    if (tok$type == "IS_NA") {
      advance()
      expect("LPAREN")
      id <- expect("IDENT")
      expect("RPAREN")
      return(list(kind = "is_na", var = id$value))
    }
    if (tok$type == "CONTAINS") {
      advance()
      expect("LPAREN")
      id <- expect("IDENT")
      expect("COMMA")
      lit <- parse_literal()
      expect("RPAREN")
      return(list(kind = "contains", var = id$value, value = lit$value))
    }
    if (tok$type == "IDENT") {
      id <- advance()
      nxt <- peek()
      if (nxt$type == "IN") {
        advance()
        expect("LPAREN")
        vals <- list(parse_literal()$value)
        while (peek()$type == "COMMA") {
          advance()
          vals[[length(vals) + 1L]] <- parse_literal()$value
        }
        expect("RPAREN")
        return(list(kind = "in", var = id$value, values = unlist(vals, use.names = FALSE)))
      }
      if (nxt$type == "OP") {
        op <- advance()$value
        rhs <- parse_value()
        return(list(kind = "cmp", op = op, left = list(kind = "var", name = id$value), right = rhs))
      }
      return(list(kind = "var", name = id$value))
    }
    stop(sprintf("Unexpected token %s ('%s') in expression: %s",
                 tok$type, tok$value, text), call. = FALSE)
  }

  ast <- parse_or()
  if (peek()$type != "EOF") {
    stop(sprintf("Unexpected trailing token '%s' in expression: %s",
                 peek()$value, text), call. = FALSE)
  }
  ast
}

ast_vars <- function(node) {
  if (is.null(node)) return(character())
  switch(node$kind,
    or = unique(c(ast_vars(node$left), ast_vars(node$right))),
    and = unique(c(ast_vars(node$left), ast_vars(node$right))),
    not = ast_vars(node$expr),
    is_na = node$var,
    contains = node$var,
    `in` = node$var,
    cmp = unique(c(ast_vars(node$left), ast_vars(node$right))),
    var = node$name,
    lit = character(),
    character()
  )
}

ast_literals <- function(node) {
  if (is.null(node)) return(character())
  switch(node$kind,
    or = unique(c(ast_literals(node$left), ast_literals(node$right))),
    and = unique(c(ast_literals(node$left), ast_literals(node$right))),
    not = ast_literals(node$expr),
    contains = as.character(node$value),
    `in` = as.character(node$values),
    cmp = unique(c(ast_literals(node$left), ast_literals(node$right))),
    lit = as.character(node$value),
    character()
  )
}

expr_vars <- function(text) {
  if (is.null(text) || length(text) != 1L || is.na(text) || !nzchar(trimws(text))) {
    return(character())
  }
  ast_vars(expr_parse(text))
}

safe_tzone <- function(x) {
  tz <- attr(x, "tzone")
  if (is.null(tz) || length(tz) == 0L || !nzchar(tz[1L])) "UTC" else tz[1L]
}

parse_dates_elem <- function(x) {
  vals <- vapply(as.character(x), function(val) {
    if (is.na(val) || !nzchar(trimws(val))) return(NA_real_)
    d <- tryCatch(suppressWarnings(as.Date(val)), error = function(e) as.Date(NA))
    as.numeric(d)
  }, numeric(1), USE.NAMES = FALSE)
  as.Date(vals, origin = "1970-01-01")
}

parse_datetimes_elem <- function(x, tz = "UTC") {
  vals <- vapply(as.character(x), function(val) {
    if (is.na(val) || !nzchar(trimws(val))) return(NA_real_)
    dt <- tryCatch(suppressWarnings(as.POSIXct(gsub("T", " ", val), tz = tz)), error = function(e) as.POSIXct(NA, tz = tz))
    as.numeric(dt)
  }, numeric(1), USE.NAMES = FALSE)
  as.POSIXct(vals, origin = "1970-01-01", tz = tz)
}

coerce_pair_for_cmp <- function(a, b) {
  # Coerce both factors independently before date/numeric checks
  if (is.factor(a)) a <- as.character(a)
  if (is.factor(b)) b <- as.character(b)

  if (inherits(a, "Date") && inherits(b, "POSIXt")) {
    b <- as.Date(b, tz = safe_tzone(b))
  } else if (inherits(b, "Date") && inherits(a, "POSIXt")) {
    a <- as.Date(a, tz = safe_tzone(a))
  } else if (inherits(a, "Date") && is.character(b)) {
    b <- parse_dates_elem(b)
  } else if (inherits(b, "Date") && is.character(a)) {
    a <- parse_dates_elem(a)
  } else if (inherits(a, "POSIXt") && is.character(b)) {
    b <- parse_datetimes_elem(b, tz = safe_tzone(a))
  } else if (inherits(b, "POSIXt") && is.character(a)) {
    a <- parse_datetimes_elem(a, tz = safe_tzone(b))
  } else if (is.numeric(a) && is.character(b)) {
    bn <- suppressWarnings(as.numeric(b))
    if (!any(is.na(bn) & !is.na(b))) b <- bn
  } else if (is.numeric(b) && is.character(a)) {
    an <- suppressWarnings(as.numeric(a))
    if (!any(is.na(an) & !is.na(a))) a <- an
  }
  list(a = a, b = b)
}

eval_ast <- function(node, data, n) {
  switch(node$kind,
    or = {
      l <- as.logical(eval_ast(node$left, data, n))
      r <- as.logical(eval_ast(node$right, data, n))
      l | r
    },
    and = {
      l <- as.logical(eval_ast(node$left, data, n))
      r <- as.logical(eval_ast(node$right, data, n))
      l & r
    },
    not = {
      !as.logical(eval_ast(node$expr, data, n))
    },
    is_na = {
      if (!node$var %in% names(data)) {
        stop(sprintf("Unknown column '%s' in expression.", node$var), call. = FALSE)
      }
      col <- data[[node$var]]
      if (is.character(col) || is.factor(col)) {
        is.na(col) | !nzchar(trimws(as.character(col)))
      } else {
        is.na(col)
      }
    },
    contains = {
      if (!node$var %in% names(data)) {
        stop(sprintf("Unknown column '%s' in expression.", node$var), call. = FALSE)
      }
      col <- trimws(as.character(data[[node$var]]))
      target <- as.character(node$value)
      vapply(col, function(val) {
        if (is.na(val) || !nzchar(val)) return(FALSE)
        target %in% strsplit(val, "\\s+")[[1L]]
      }, logical(1), USE.NAMES = FALSE)
    },
    `in` = {
      if (!node$var %in% names(data)) {
        stop(sprintf("Unknown column '%s' in expression.", node$var), call. = FALSE)
      }
      pair <- coerce_pair_for_cmp(data[[node$var]], node$values)
      res <- pair$a %in% pair$b
      res[is.na(pair$a)] <- NA
      res
    },
    cmp = {
      l <- eval_ast(node$left, data, n)
      r <- eval_ast(node$right, data, n)
      pair <- coerce_pair_for_cmp(l, r)
      a <- pair$a
      b <- pair$b
      switch(node$op,
        `==` = a == b,
        `!=` = a != b,
        `<`  = a < b,
        `<=` = a <= b,
        `>`  = a > b,
        `>=` = a >= b
      )
    },
    var = {
      if (!node$name %in% names(data)) {
        stop(sprintf("Unknown column '%s' in expression.", node$name), call. = FALSE)
      }
      data[[node$name]]
    },
    lit = {
      rep(node$value, n)
    }
  )
}

expr_eval <- function(text, data, na_false = TRUE) {
  n <- nrow(data)
  if (is.null(text) || length(text) != 1L || is.na(text) || !nzchar(trimws(text))) {
    return(rep(TRUE, n))
  }
  ast <- expr_parse(text)
  out <- as.logical(eval_ast(ast, data, n))
  if (length(out) == 1L && n != 1L) out <- rep(out, n)
  if (na_false) out[is.na(out)] <- FALSE
  out
}

# ---- ODK XPath <-> mini-DSL translation --------------------------------------

format_lit_dsl <- function(val) {
  if (length(val) == 1L && is.na(val)) return("''")
  if (is.logical(val)) return(if (val) "true" else "false")
  if (is.numeric(val)) return(format(val, digits = 15L, scientific = FALSE, trim = TRUE))
  s <- as.character(val)
  s <- gsub("\\", "\\\\", s, fixed = TRUE)
  s <- gsub("'", "\\'", s, fixed = TRUE)
  paste0("'", s, "'")
}

# Valid XPath 1.0 string quoting (no \' escapes; preserves trailing single quotes)
format_lit_odk <- function(val) {
  if (length(val) == 1L && is.na(val)) return("''")
  if (is.logical(val)) return(if (val) "true()" else "false()")
  if (is.numeric(val)) return(format(val, digits = 15L, scientific = FALSE, trim = TRUE))
  s <- as.character(val)
  has_sq <- grepl("'", s, fixed = TRUE)
  has_dq <- grepl("\"", s, fixed = TRUE)
  if (!has_sq) return(paste0("'", s, "'"))
  if (!has_dq) return(paste0("\"", s, "\""))
  # Contains both single and double quotes: split cleanly preserving trailing empty token
  parts <- strsplit(paste0(s, "\x01"), "'", fixed = TRUE)[[1L]]
  parts[length(parts)] <- sub("\x01$", "", parts[length(parts)])
  quoted <- vapply(parts, function(p) paste0("'", p, "'"), character(1))
  paste0("concat(", paste(quoted, collapse = ", \"'\", "), ")")
}

# Replace quoted string literals with temporary placeholders so regex rewrites
# never corrupt contents inside quotes.
# Note: XPath 1.0 strings have NO backslash escapes, so callers parsing XPath
# must pass allow_backslash_escape = FALSE.
mask_quoted_strings <- function(s, allow_backslash_escape = TRUE) {
  chars <- strsplit(s, "", fixed = TRUE)[[1L]]
  n <- length(chars)
  i <- 1L
  out <- character()
  lits <- character()
  while (i <= n) {
    ch <- chars[i]
    if (ch %in% c("'", "\"")) {
      q <- ch
      start <- i
      i <- i + 1L
      while (i <= n) {
        if (allow_backslash_escape && chars[i] == "\\") {
          i <- i + 2L
          next
        }
        if (chars[i] == q) {
          i <- i + 1L
          break
        }
        i <- i + 1L
      }
      end <- min(i - 1L, n)
      idx <- length(lits) + 1L
      lits[idx] <- paste(chars[start:end], collapse = "")
      out <- c(out, sprintf("__WF_STR_%d__", idx))
      next
    }
    out <- c(out, ch)
    i <- i + 1L
  }
  list(text = paste(out, collapse = ""), lits = lits)
}

unmask_quoted_strings <- function(s, lits) {
  if (length(lits) == 0L) return(s)
  for (idx in seq_along(lits)) {
    s <- gsub(sprintf("__WF_STR_%d__", idx), lits[idx], s, fixed = TRUE)
  }
  s
}

# Rewrite variable identifiers in a mini-DSL expression using a named vector
# map (old_name -> new_name), leaving string literals untouched.
ast_to_dsl <- function(node, name_map = NULL) {
  rn <- function(nm) {
    if (!is.null(name_map) && nm %in% names(name_map)) unname(name_map[[nm]]) else nm
  }
  switch(node$kind,
    or = sprintf("(%s or %s)", ast_to_dsl(node$left, name_map), ast_to_dsl(node$right, name_map)),
    and = sprintf("%s and %s", ast_to_dsl(node$left, name_map), ast_to_dsl(node$right, name_map)),
    not = {
      inner <- ast_to_dsl(node$expr, name_map)
      if (node$expr$kind %in% c("and", "or")) sprintf("not (%s)", inner) else sprintf("not %s", inner)
    },
    is_na = sprintf("is_na(%s)", rn(node$var)),
    contains = sprintf("contains(%s, %s)", rn(node$var), format_lit_dsl(node$value)),
    `in` = sprintf("%s in (%s)", rn(node$var), paste(vapply(node$values, format_lit_dsl, character(1)), collapse = ", ")),
    cmp = sprintf("%s %s %s", ast_to_dsl(node$left, name_map), node$op, ast_to_dsl(node$right, name_map)),
    var = rn(node$name),
    lit = format_lit_dsl(node$value)
  )
}

expr_rename_vars <- function(text, name_map) {
  if (is.null(text) || length(text) != 1L || is.na(text) || !nzchar(trimws(text))) {
    return(text)
  }
  ast <- expr_parse(text)
  out <- ast_to_dsl(ast, name_map = name_map)
  if (ast$kind == "or" && startsWith(out, "(") && endsWith(out, ")")) {
    out <- substr(out, 2L, nchar(out) - 1L)
  }
  out
}

ast_to_odk <- function(node) {
  switch(node$kind,
    or = sprintf("(%s or %s)", ast_to_odk(node$left), ast_to_odk(node$right)),
    and = sprintf("%s and %s", ast_to_odk(node$left), ast_to_odk(node$right)),
    not = sprintf("not(%s)", ast_to_odk(node$expr)),
    is_na = sprintf("${%s} = ''", node$var),
    contains = sprintf("selected(${%s}, %s)", node$var, format_lit_odk(node$value)),
    `in` = {
      parts <- vapply(node$values, function(v) {
        sprintf("${%s} = %s", node$var, format_lit_odk(v))
      }, character(1))
      if (length(parts) == 1L) parts else paste0("(", paste(parts, collapse = " or "), ")")
    },
    cmp = {
      op <- if (node$op == "==") "=" else node$op
      sprintf("%s %s %s", ast_to_odk(node$left), op, ast_to_odk(node$right))
    },
    var = sprintf("${%s}", node$name),
    lit = format_lit_odk(node$value)
  )
}

expr_to_odk <- function(text) {
  if (is.null(text) || length(text) != 1L || is.na(text) || !nzchar(trimws(text))) {
    return(NA_character_)
  }
  ast <- expr_parse(text)
  out <- ast_to_odk(ast)
  # Strip redundant outermost parentheses from top-level OR
  if (ast$kind == "or" && startsWith(out, "(") && endsWith(out, ")")) {
    out <- substr(out, 2L, nchar(out) - 1L)
  }
  out
}

expr_from_odk <- function(xpath, var_name = NULL) {
  if (is.null(xpath) || length(xpath) != 1L || is.na(xpath) || !nzchar(trimws(xpath))) {
    return(list(expr = NA_character_, ok = TRUE))
  }
  raw <- trimws(xpath)
  # XPath 1.0 strings do NOT use backslash escapes
  masked <- mask_quoted_strings(raw, allow_backslash_escape = FALSE)
  s <- masked$text
  lits <- masked$lits

  # Reject known unsupported XPath functions (checked against masked text so strings never trigger)
  unsupported <- c(
    "regex\\s*\\(", "coalesce\\s*\\(", "indexed-repeat\\s*\\(",
    "count-selected\\s*\\(", "concat\\s*\\(", "today\\s*\\(",
    "now\\s*\\(", "if\\s*\\(", "jr:choice-name\\s*\\(", "distance\\s*\\("
  )
  if (any(vapply(unsupported, grepl, logical(1), x = s, ignore.case = TRUE, perl = TRUE))) {
    return(list(expr = NA_character_, ok = FALSE))
  }

  # Resolve standalone `.` self-reference BEFORE selected()/string-length()/= '' rewrites,
  # excluding `..` parent axis and decimal dots.
  if (!is.null(var_name) && nzchar(var_name)) {
    s <- gsub("(?<![A-Za-z0-9_.])\\.(?![A-Za-z0-9_.])", paste0("${", var_name, "}"), s, perl = TRUE)
  }

  # Helper to check if a placeholder maps to empty string literal '' or ""
  is_empty_lit <- function(tok) {
    idx <- suppressWarnings(as.integer(sub("^__WF_STR_([0-9]+)__$", "\\1", tok)))
    !is.na(idx) && idx <= length(lits) && lits[idx] %in% c("''", "\"\"")
  }

  # selected(${col}, __WF_STR_k__) -> contains(col, __WF_STR_k__)
  s <- gsub(
    "selected\\s*\\(\\s*\\$\\{([A-Za-z_][A-Za-z0-9_.]*)\\}\\s*,\\s*(__WF_STR_[0-9]+__)\\s*\\)",
    "contains(\\1, \\2)",
    s
  )
  # string-length(${col}) = 0 -> is_na(col); > 0 / != 0 -> not is_na(col)
  s <- gsub(
    "string-length\\s*\\(\\s*\\$\\{([A-Za-z_][A-Za-z0-9_.]*)\\}\\s*\\)\\s*=\\s*0",
    "is_na(\\1)",
    s
  )
  s <- gsub(
    "string-length\\s*\\(\\s*\\$\\{([A-Za-z_][A-Za-z0-9_.]*)\\}\\s*\\)\\s*(?:>|!=)\\s*0",
    "not is_na(\\1)",
    s
  )
  # ${col} = '' / "" -> is_na(col); != '' / "" -> not is_na(col)
  empty_matches <- gregexpr("\\$\\{([A-Za-z_][A-Za-z0-9_.]*)\\}\\s*(=|!=)\\s*(__WF_STR_[0-9]+__)", s, perl = TRUE)
  if (empty_matches[[1L]][1L] != -1L) {
    hits <- regmatches(s, empty_matches)[[1L]]
    for (h in unique(hits)) {
      g <- regmatches(h, regexec("^\\$\\{([A-Za-z_][A-Za-z0-9_.]*)\\}\\s*(=|!=)\\s*(__WF_STR_[0-9]+__)$", h))[[1L]]
      if (length(g) == 4L && is_empty_lit(g[4L])) {
        repl <- if (g[3L] == "=") sprintf("is_na(%s)", g[2L]) else sprintf("not is_na(%s)", g[2L])
        s <- gsub(h, repl, s, fixed = TRUE)
      }
    }
  }
  # Unwrap ${col} -> col
  s <- gsub("\\$\\{([A-Za-z_][A-Za-z0-9_.]*)\\}", "\\1", s)
  # Boolean function literals true()/false() -> true/false
  s <- gsub("\\btrue\\s*\\(\\s*\\)", "true", s, ignore.case = TRUE)
  s <- gsub("\\bfalse\\s*\\(\\s*\\)", "false", s, ignore.case = TRUE)
  # Standalone '=' -> '==' (safe because string literals are masked)
  s <- gsub("(?<![<>=!])=(?!=)", "==", s, perl = TRUE)
  # Collapse extra whitespace outside quoted strings
  s <- trimws(gsub("\\s+", " ", s))
  # Escape backslashes inside XPath string literals before restoring for DSL parser
  lits_dsl <- vapply(lits, function(lit) {
    if (nchar(lit) >= 2L) {
      q <- substr(lit, 1L, 1L)
      inner <- substr(lit, 2L, nchar(lit) - 1L)
      inner <- gsub("\\", "\\\\", inner, fixed = TRUE)
      paste0(q, inner, q)
    } else {
      lit
    }
  }, character(1), USE.NAMES = FALSE)
  s <- unmask_quoted_strings(s, lits_dsl)

  parsed <- tryCatch(expr_parse(s), error = function(e) e)
  if (inherits(parsed, "error")) {
    return(list(expr = NA_character_, ok = FALSE))
  }
  list(expr = s, ok = TRUE)
}

# Parse simple ODK numeric/date bounds like ". >= 0 and . <= 120" into min/max.
odk_parse_bounds <- function(constraint_str, type = NULL) {
  out <- list(min = NA_character_, max = NA_character_, remainder = NA_character_)
  if (is.null(constraint_str) || length(constraint_str) != 1L ||
      is.na(constraint_str) || !nzchar(trimws(constraint_str))) {
    return(out)
  }
  s <- trimws(constraint_str)
  masked <- mask_quoted_strings(s, allow_backslash_escape = FALSE)
  # Do not split if expression contains parentheses or top-level `or` (preserves precedence!)
  if (grepl("\\(", masked$text) || grepl("\\bor\\b", masked$text, ignore.case = TRUE)) {
    out$remainder <- s
    return(out)
  }
  parts_m <- trimws(strsplit(masked$text, "\\s+[Aa][Nn][Dd]\\s+")[[1L]])
  parts <- vapply(parts_m, unmask_quoted_strings, character(1), lits = masked$lits, USE.NAMES = FALSE)
  leftover <- character()
  num_pat <- "^[+-]?[0-9]+(?:\\.[0-9]+)?$"
  date_pat <- "^['\"]?\\d{4}-\\d{2}-\\d{2}(?:[T ]\\d{2}:\\d{2}:\\d{2})?['\"]?$"
  valid_bound <- function(val) {
    val_clean <- trimws(val)
    if (!is.null(type) && type %in% c("integer", "decimal")) return(grepl(num_pat, val_clean))
    if (!is.null(type) && type %in% c("date", "datetime")) return(grepl(date_pat, val_clean))
    if (!is.null(type) && !type %in% c("integer", "decimal", "date", "datetime")) return(FALSE)
    grepl(num_pat, val_clean) || grepl(date_pat, val_clean)
  }

  for (p in parts) {
    m_ge <- regexec("^\\.\\s*>=\\s*(.+)$", p)
    g_ge <- regmatches(p, m_ge)[[1L]]
    if (length(g_ge) == 2L && valid_bound(g_ge[2L])) {
      out$min <- gsub("^['\"]|['\"]$", "", trimws(g_ge[2L]))
      next
    }
    m_le <- regexec("^\\.\\s*<=\\s*(.+)$", p)
    g_le <- regmatches(p, m_le)[[1L]]
    if (length(g_le) == 2L && valid_bound(g_le[2L])) {
      out$max <- gsub("^['\"]|['\"]$", "", trimws(g_le[2L]))
      next
    }
    leftover <- c(leftover, p)
  }

  if (length(leftover) > 0L) {
    out$remainder <- paste(leftover, collapse = " and ")
  }
  out
}

odk_format_bounds <- function(min_val, max_val, type, constraint = NA_character_, raw_constraint = NA_character_) {
  parts <- character()
  quote_bound <- function(v) {
    if (type %in% c("date", "datetime")) paste0("'", v, "'") else v
  }
  if (!is.na(min_val) && nzchar(trimws(min_val))) {
    parts <- c(parts, sprintf(". >= %s", quote_bound(trimws(min_val))))
  }
  if (!is.na(max_val) && nzchar(trimws(max_val))) {
    parts <- c(parts, sprintf(". <= %s", quote_bound(trimws(max_val))))
  }
  # Canonical non-NA `constraint` wins over stale `raw_constraint`
  extra <- if (!is.na(constraint) && nzchar(trimws(constraint))) {
    expr_to_odk(constraint)
  } else if (!is.null(raw_constraint) && !is.na(raw_constraint) && nzchar(trimws(raw_constraint))) {
    trimws(raw_constraint)
  } else {
    NA_character_
  }
  if (!is.na(extra)) {
    # Wrap extra expression in parens when combining with bounds if it contains `or`
    if (length(parts) > 0L && grepl("\\bor\\b", mask_quoted_strings(extra, allow_backslash_escape = FALSE)$text, ignore.case = TRUE)) {
      extra <- paste0("(", extra, ")")
    }
    parts <- c(parts, extra)
  }
  if (length(parts) == 0L) NA_character_ else paste(parts, collapse = " and ")
}

# ---- REDCap branching logic <-> mini-DSL translation -------------------------

format_lit_redcap <- function(val) {
  if (length(val) == 1L && is.na(val)) return("''")
  if (is.logical(val)) return(if (val) "'1'" else "'0'")
  if (is.numeric(val)) return(format(val, digits = 15L, scientific = FALSE, trim = TRUE))
  s <- as.character(val)
  if (!grepl("'", s, fixed = TRUE)) return(paste0("'", s, "'"))
  if (!grepl("\"", s, fixed = TRUE)) return(paste0("\"", s, "\""))
  # REDCap does not support backslash escapes inside quoted literals
  stop(sprintf("Cannot represent string containing both single and double quotes in REDCap logic: %s", s), call. = FALSE)
}

ast_to_redcap <- function(node) {
  switch(node$kind,
    or = sprintf("(%s or %s)", ast_to_redcap(node$left), ast_to_redcap(node$right)),
    and = sprintf("%s and %s", ast_to_redcap(node$left), ast_to_redcap(node$right)),
    not = {
      if (node$expr$kind == "contains") {
        sprintf("[%s(%s)] = '0'", node$expr$var, as.character(node$expr$value))
      } else if (node$expr$kind == "is_na") {
        sprintf("[%s] <> ''", node$expr$var)
      } else {
        sprintf("!(%s)", ast_to_redcap(node$expr))
      }
    },
    is_na = sprintf("[%s] = ''", node$var),
    contains = sprintf("[%s(%s)] = '1'", node$var, as.character(node$value)),
    `in` = {
      parts <- vapply(node$values, function(v) {
        sprintf("[%s] = %s", node$var, format_lit_redcap(v))
      }, character(1))
      if (length(parts) == 1L) parts else paste0("(", paste(parts, collapse = " or "), ")")
    },
    cmp = {
      op <- if (node$op == "==") "=" else if (node$op == "!=") "<>" else node$op
      sprintf("%s %s %s", ast_to_redcap(node$left), op, ast_to_redcap(node$right))
    },
    var = sprintf("[%s]", node$name),
    lit = format_lit_redcap(node$value),
    stop(sprintf("Unsupported expression node kind '%s' for REDCap.", node$kind), call. = FALSE)
  )
}

expr_to_redcap <- function(text) {
  if (is.null(text) || length(text) != 1L || is.na(text) || !nzchar(trimws(text))) {
    return(NA_character_)
  }
  ast <- expr_parse(text)
  out <- ast_to_redcap(ast)
  if (ast$kind == "or" && startsWith(out, "(") && endsWith(out, ")")) {
    out <- substr(out, 2L, nchar(out) - 1L)
  }
  out
}

expr_from_redcap <- function(logic) {
  if (is.null(logic) || length(logic) != 1L || is.na(logic) || !nzchar(trimws(logic))) {
    return(list(expr = NA_character_, ok = TRUE))
  }
  raw <- trimws(logic)
  masked <- mask_quoted_strings(raw, allow_backslash_escape = FALSE)
  s <- masked$text
  lits <- masked$lits

  # Reject unsupported REDCap functions and cross-event/instance syntax
  unsupported <- c(
    "\\bdatediff\\s*\\(", "\\bsum\\s*\\(", "\\bmean\\s*\\(",
    "\\bif\\s*\\(", "\\bround\\s*\\(", "\\brounddown\\s*\\(", "\\broundup\\s*\\(",
    "\\bmin\\s*\\(", "\\bmax\\s*\\(", "\\babs\\s*\\(", "\\bsqrt\\s*\\(",
    "\\bstdev\\s*\\(", "\\bconcat_ws\\s*\\(", "\\btoday\\s*\\(", "\\bnow\\s*\\(",
    "\\bcontains\\s*\\(", "\\bis_na\\s*\\(", "\\bisblank\\s*\\(",
    "\\bstarts_with\\s*\\(", "\\bends_with\\s*\\(",
    "\\[[^\\]]+\\]\\s*\\[[^\\]]+\\]"
  )
  if (any(vapply(unsupported, grepl, logical(1), x = s, ignore.case = TRUE, perl = TRUE))) {
    return(list(expr = NA_character_, ok = FALSE))
  }

  lit_value <- function(tok) {
    if (grepl("^__WF_STR_[0-9]+__$", tok)) {
      idx <- suppressWarnings(as.integer(sub("^__WF_STR_([0-9]+)__$", "\\1", tok)))
      if (!is.na(idx) && idx <= length(lits)) {
        val <- lits[idx]
        if (nchar(val) >= 2L) return(substr(val, 2L, nchar(val) - 1L))
        return(val)
      }
    }
    tok
  }

  # Rewrite checkbox references: [col(code)] <op> '1'/'0'/1/0 (with trailing boundary)
  cb_pat <- "\\[([A-Za-z_][A-Za-z0-9_.]*)\\(([^\\)]+)\\)\\]\\s*(=|==|<>|!=)\\s*(__WF_STR_[0-9]+__|0|1)(?![A-Za-z0-9_.])"
  cb_matches <- gregexpr(cb_pat, s, perl = TRUE)
  if (cb_matches[[1L]][1L] != -1L) {
    hits <- regmatches(s, cb_matches)[[1L]]
    for (h in unique(hits)) {
      g <- regmatches(h, regexec(paste0("^", cb_pat, "$"), h, perl = TRUE))[[1L]]
      if (length(g) == 5L) {
        col <- g[2L]
        code <- trimws(g[3L])
        op <- g[4L]
        rhs <- trimws(lit_value(g[5L]))
        dsl_call <- sprintf("contains(%s, %s)", col, format_lit_dsl(code))
        if ((op %in% c("=", "==") && rhs == "1") || (op %in% c("<>", "!=") && rhs == "0")) {
          repl <- dsl_call
        } else if ((op %in% c("=", "==") && rhs == "0") || (op %in% c("<>", "!=") && rhs == "1")) {
          repl <- paste0("not ", dsl_call)
        } else {
          return(list(expr = NA_character_, ok = FALSE))
        }
        s <- gsub(h, repl, s, fixed = TRUE)
      }
    }
  }
  # Any leftover checkbox notation is unsupported
  if (grepl("\\[[A-Za-z_][A-Za-z0-9_.]*\\([^\\)]+\\)\\]", s)) {
    return(list(expr = NA_character_, ok = FALSE))
  }

  # Rewrite [col] = '' / "" -> is_na(col); <> '' / != '' -> not is_na(col)
  empty_pat <- "\\[([A-Za-z_][A-Za-z0-9_.]*)\\]\\s*(=|==|<>|!=)\\s*(__WF_STR_[0-9]+__)"
  empty_matches <- gregexpr(empty_pat, s, perl = TRUE)
  if (empty_matches[[1L]][1L] != -1L) {
    hits <- regmatches(s, empty_matches)[[1L]]
    for (h in unique(hits)) {
      g <- regmatches(h, regexec(paste0("^", empty_pat, "$"), h, perl = TRUE))[[1L]]
      if (length(g) == 4L && lit_value(g[4L]) == "") {
        repl <- if (g[3L] %in% c("=", "==")) {
          sprintf("is_na(%s)", g[2L])
        } else {
          sprintf("not is_na(%s)", g[2L])
        }
        s <- gsub(h, repl, s, fixed = TRUE)
      }
    }
  }

  # Rewrite [col] -> col
  s <- gsub("\\[([A-Za-z_][A-Za-z0-9_.]*)\\]", "\\1", s)
  # Operators: <> -> !=, standalone = -> ==
  s <- gsub("<>", "!=", s, fixed = TRUE)
  s <- gsub("(?<![<>=!])=(?!=)", "==", s, perl = TRUE)
  s <- trimws(gsub("\\s+", " ", s))

  lits_dsl <- vapply(lits, function(lit) {
    if (nchar(lit) >= 2L) {
      q <- substr(lit, 1L, 1L)
      inner <- substr(lit, 2L, nchar(lit) - 1L)
      inner <- gsub("\\", "\\\\", inner, fixed = TRUE)
      paste0(q, inner, q)
    } else {
      lit
    }
  }, character(1), USE.NAMES = FALSE)
  s <- unmask_quoted_strings(s, lits_dsl)

  parsed <- tryCatch(expr_parse(s), error = function(e) e)
  if (inherits(parsed, "error")) {
    return(list(expr = NA_character_, ok = FALSE))
  }
  list(expr = s, ok = TRUE)
}
