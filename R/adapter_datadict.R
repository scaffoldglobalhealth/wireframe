# Adapter for tidyverse/data-dict (data-dict.yaml v0.1.0)
# Requires suggested package: yaml

datadict_type_from_yaml <- function(tp) {
  if (is.null(tp) || length(tp) != 1L || is.na(tp) || !nzchar(trimws(as.character(tp)))) {
    return("text")
  }
  low <- tolower(trimws(as.character(tp)))
  base <- trimws(sub("\\(.*\\)$", "", low))
  switch(base,
    string = , character = , str = "text",
    integer = , int = "integer",
    number = , float = , double = , numeric = , decimal = "decimal",
    boolean = , bool = , logical = "boolean",
    date = "date",
    datetime = , timestamp = "datetime",
    enum = , categorical = , factor = "select_one",
    list = , array = "select_multiple",
    geopoint = "geopoint",
    "text"
  )
}

datadict_type_to_yaml <- function(tp, orig = NULL) {
  if (!is.null(orig) && length(orig) == 1L && !is.na(orig) && nzchar(trimws(as.character(orig)))) {
    orig_low <- tolower(trimws(as.character(orig)))
    if (identical(datadict_type_from_yaml(orig_low), tp)) {
      return(as.character(orig))
    }
  }
  switch(tp,
    text = "string",
    integer = "integer",
    decimal = "number",
    boolean = "boolean",
    date = "date",
    datetime = "datetime",
    select_one = "enum",
    select_multiple = "list",
    geopoint = "string",
    "string"
  )
}

parse_datadict_values <- function(vals, langs_env) {
  if (is.null(vals) || length(vals) == 0L) {
    return(empty_options())
  }
  # Named YAML mapping: {M: Male, F: Female, U: Unknown}
  v_names <- names(vals)
  if (is.list(vals) && !is.null(v_names) && all(nzchar(v_names))) {
    codes <- as.character(v_names)
    lbls <- vapply(vals, function(v) {
      if (is.null(v) || length(v) == 0L) NA_character_ else as.character(v)[1L]
    }, character(1), USE.NAMES = FALSE)
    lbls[is.na(lbls)] <- codes[is.na(lbls)]
    return(tibble::tibble(
      option_code = codes,
      option_label = lbls,
      option_order = seq_along(codes),
      is_missing = rep(FALSE, length(codes))
    ))
  }
  rows <- vector("list", length(vals))
  for (i in seq_along(vals)) {
    item <- vals[[i]]
    if (is.list(item)) {
      code <- item$value %||% item$code %||% item$name %||% NA_character_
      lbl <- item$label %||% as.character(code)
      is_miss <- isTRUE(item$is_missing)
      ord <- if (!is.null(item$order) && !is.na(suppressWarnings(as.integer(item$order)))) {
        as.integer(item$order)
      } else {
        i
      }
      row <- list(
        option_code = as.character(code),
        option_label = as.character(lbl),
        option_order = ord,
        is_missing = is_miss
      )
      lbl_lang_keys <- grep("^label_.+", names(item), value = TRUE)
      for (lk in lbl_lang_keys) {
        lg <- sub("^label_", "", lk)
        langs_env$langs <- unique(c(langs_env$langs, lg))
        row[[paste0("option_label_", lg)]] <- as.character(item[[lk]])
      }
      rows[[i]] <- tibble::as_tibble(row)
    } else {
      ch <- as.character(item)
      rows[[i]] <- tibble::tibble(
        option_code = ch,
        option_label = ch,
        option_order = i,
        is_missing = FALSE
      )
    }
  }
  dplyr::bind_rows(rows)
}

parse_datadict_fk <- function(fk, child_table, child_col) {
  if (is.null(fk)) return(NULL)
  if (is.character(fk) && length(fk) == 1L && nzchar(trimws(fk))) {
    parts <- strsplit(trimws(fk), ".", fixed = TRUE)[[1L]]
    if (length(parts) == 2L) {
      return(tibble::tibble(
        parent_table = parts[1L],
        parent_key = parts[2L],
        child_table = child_table,
        child_key = child_col
      ))
    }
    return(NULL)
  }
  if (is.list(fk) && !is.null(fk$table) && !is.null(fk$column)) {
    return(tibble::tibble(
      parent_table = as.character(fk$table),
      parent_key = as.character(fk$column),
      child_table = child_table,
      child_key = child_col
    ))
  }
  NULL
}

datadict_bool_handler <- function(x) {
  low <- tolower(trimws(as.character(x)))
  if (low == "true") return(TRUE)
  if (low == "false") return(FALSE)
  as.character(x)
}

read_dict_datadict_yaml <- function(path, clean = FALSE) {
  require_pkg("yaml", "to read data-dict.yaml files")
  doc <- yaml::read_yaml(
    path,
    eval.expr = FALSE,
    handlers = list(
      "bool#yes" = datadict_bool_handler,
      "bool#no" = datadict_bool_handler
    )
  )
  if (is.null(doc) || !is.list(doc)) {
    stop("Invalid data-dict.yaml file: expected a YAML mapping at the top level.", call. = FALSE)
  }

  # Extract table list: multi-table (`tables:`) or single-table (`columns:`)
  tbl_specs <- list()
  tbl_meta <- list()
  if (!is.null(doc$tables) && is.list(doc$tables)) {
    t_names <- names(doc$tables)
    if (!is.null(t_names) && all(nzchar(t_names))) {
      for (tn in t_names) {
        entry <- doc$tables[[tn]]
        tbl_specs[[tn]] <- entry$columns %||% list()
        extra_t <- entry[setdiff(names(entry), c("columns", "name"))]
        if (length(extra_t) > 0L) tbl_meta[[tn]] <- extra_t
      }
    } else {
      for (idx in seq_along(doc$tables)) {
        entry <- doc$tables[[idx]]
        tn <- as.character(entry$name %||% paste0("table_", idx))
        tbl_specs[[tn]] <- entry$columns %||% list()
        extra_t <- entry[setdiff(names(entry), c("columns", "name"))]
        if (length(extra_t) > 0L) tbl_meta[[tn]] <- extra_t
      }
    }
  } else if (!is.null(doc$columns) && is.list(doc$columns)) {
    tn <- as.character(doc$table_name %||% doc$name %||% "main")
    if (is_blank(tn)) tn <- "main"
    tbl_specs[[tn]] <- doc$columns
  } else {
    stop("Invalid data-dict.yaml file: expected top-level 'columns' or 'tables'.", call. = FALSE)
  }

  langs_env <- new.env(parent = emptyenv())
  langs_env$langs <- character()

  var_rows <- list()
  rel_rows <- list()
  name_maps <- list()
  known_col_keys <- c(
    "name", "type", "label", "description", "units", "unit",
    "range", "values", "constraints", "required", "unique",
    "primary_key", "foreign_key", "constraint_message", "relevant", "group"
  )

  for (tn in names(tbl_specs)) {
    cols <- tbl_specs[[tn]]
    if (length(cols) == 0L) next
    c_names <- names(cols)
    is_named_map <- !is.null(c_names) && all(nzchar(c_names))

    raw_names <- character(length(cols))
    col_defs <- vector("list", length(cols))
    for (j in seq_along(cols)) {
      cdef <- cols[[j]]
      if (is.null(cdef) || !is.list(cdef)) cdef <- list()
      nm <- if (is_named_map) c_names[j] else as.character(cdef$name %||% paste0("col_", j))
      raw_names[j] <- nm
      col_defs[[j]] <- cdef
    }

    final_names <- if (clean) make.unique(clean_snake(raw_names), sep = "_") else raw_names
    name_map <- stats::setNames(final_names, raw_names)
    name_maps[[tn]] <- name_map

    for (j in seq_along(col_defs)) {
      cdef <- col_defs[[j]]
      nm <- final_names[j]
      raw_nm <- raw_names[j]

      raw_type <- cdef$type
      tp <- datadict_type_from_yaml(raw_type)
      has_vals <- !is.null(cdef$values) && length(cdef$values) > 0L
      if (has_vals && tp == "text") {
        tp <- "select_one"
      } else if (!has_vals && tp == "select_multiple") {
        tp <- "text"
      }

      opt_df <- parse_datadict_values(cdef$values, langs_env)
      cl <- if (nrow(opt_df) > 0L) nm else NA_character_

      lbl <- as.character(cdef$label %||% nm)
      desc <- if (!is.null(cdef$description)) as.character(cdef$description) else NA_character_
      units <- if (!is.null(cdef$units %||% cdef$unit)) as.character(cdef$units %||% cdef$unit) else NA_character_
      grp <- if (!is.null(cdef$group)) as.character(cdef$group) else NA_character_
      cmsg <- if (!is.null(cdef$constraint_message)) as.character(cdef$constraint_message) else NA_character_

      min_v <- NA_character_
      max_v <- NA_character_
      if (!is.null(cdef$range) && (is.list(cdef$range) || is.atomic(cdef$range))) {
        rng <- as.list(cdef$range)
        if (length(rng) >= 1L && !is.null(rng[[1L]]) && !is.na(rng[[1L]])) {
          min_v <- as.character(rng[[1L]])
        }
        if (length(rng) >= 2L && !is.null(rng[[2L]]) && !is.na(rng[[2L]])) {
          max_v <- as.character(rng[[2L]])
        }
      }

      con <- cdef$constraints
      req <- NA
      uniq <- NA
      ext_col <- list()
      if (!is.null(raw_type) && length(raw_type) == 1L && !is.na(raw_type)) {
        ext_col$datadict_type <- as.character(raw_type)
      }
      if (clean && !identical(raw_nm, nm)) {
        ext_col$raw_name <- raw_nm
      }

      c_expr <- NA_character_
      if (is.list(con)) {
        con_names <- names(con)
        is_con_list <- is.null(con_names) || !all(nzchar(con_names))
        if (is_con_list) {
          flags <- tolower(trimws(as.character(unlist(con, use.names = FALSE))))
          if ("required" %in% flags) req <- TRUE
          if ("unique" %in% flags) uniq <- TRUE
          if ("primary_key" %in% flags) {
            uniq <- TRUE
            ext_col$primary_key <- TRUE
          }
          if ("foreign_key" %in% flags) ext_col$foreign_key_flag <- TRUE
        } else {
          if (!is.null(con$required)) req <- isTRUE(con$required)
          if (!is.null(con$unique)) uniq <- isTRUE(con$unique)
          if (!is.null(con$primary_key) && isTRUE(con$primary_key)) {
            uniq <- TRUE
            ext_col$primary_key <- TRUE
          }
          if (!is.null(con$foreign_key)) {
            fk_tbl <- parse_datadict_fk(con$foreign_key, tn, nm)
            if (!is.null(fk_tbl)) {
              rel_rows[[length(rel_rows) + 1L]] <- fk_tbl
            } else {
              ext_col$foreign_key <- con$foreign_key
            }
          }
          if (!is.null(con$assert)) {
            assert_vec <- as.character(unlist(con$assert, use.names = FALSE))
            assert_vec <- trimws(assert_vec[!is_blank(assert_vec)])
            if (length(assert_vec) > 0L) {
              joined <- if (length(assert_vec) > 1L) {
                paste(sprintf("(%s)", assert_vec), collapse = " and ")
              } else {
                assert_vec[1L]
              }
              parsed <- tryCatch(expr_parse(joined), error = function(e) e)
              if (!inherits(parsed, "error")) {
                c_expr <- if (clean) expr_rename_vars(joined, name_map) else joined
              } else {
                ext_col$raw_constraint <- joined
              }
            }
          }
          extra_con <- con[setdiff(names(con), c("required", "unique", "primary_key", "foreign_key", "assert"))]
          if (length(extra_con) > 0L) ext_col$datadict_constraints <- extra_con
        }
      } else if (is.character(con) && length(con) > 0L) {
        flags <- tolower(trimws(con))
        if ("required" %in% flags) req <- TRUE
        if ("unique" %in% flags) uniq <- TRUE
        if ("primary_key" %in% flags) {
          uniq <- TRUE
          ext_col$primary_key <- TRUE
        }
        if ("foreign_key" %in% flags) ext_col$foreign_key_flag <- TRUE
      }
      if (is.na(req) && !is.null(cdef$required)) req <- isTRUE(cdef$required)
      if (is.na(uniq) && !is.null(cdef$unique)) uniq <- isTRUE(cdef$unique)
      if (!is.null(cdef$primary_key) && isTRUE(cdef$primary_key)) {
        uniq <- TRUE
        ext_col$primary_key <- TRUE
      }
      if (!is.null(cdef$foreign_key)) {
        fk_tbl <- parse_datadict_fk(cdef$foreign_key, tn, nm)
        if (!is.null(fk_tbl)) {
          rel_rows[[length(rel_rows) + 1L]] <- fk_tbl
        } else {
          ext_col$foreign_key <- cdef$foreign_key
        }
      }

      rel_expr <- NA_character_
      if (!is.null(cdef$relevant) && length(cdef$relevant) == 1L && !is.na(cdef$relevant) && nzchar(trimws(as.character(cdef$relevant)))) {
        r_raw <- trimws(as.character(cdef$relevant))
        parsed_r <- tryCatch(expr_parse(r_raw), error = function(e) e)
        if (!inherits(parsed_r, "error")) {
          rel_expr <- if (clean) expr_rename_vars(r_raw, name_map) else r_raw
        } else {
          ext_col$raw_relevant <- r_raw
        }
      }

      # Preserve extra column-level keys (details, time_zone, examples, todo, fields, etc.)
      lbl_lang_keys <- grep("^label_.+", names(cdef), value = TRUE)
      extra_keys <- setdiff(names(cdef), c(known_col_keys, lbl_lang_keys))
      for (ek in extra_keys) {
        ext_col[[ek]] <- cdef[[ek]]
      }

      row_list <- list(
        table = tn,
        name = nm,
        type = tp,
        label = lbl,
        choice_list = cl,
        options = list(opt_df),
        description = desc,
        units = units,
        required = req,
        unique = uniq,
        min = min_v,
        max = max_v,
        constraint = c_expr,
        constraint_message = cmsg,
        relevant = rel_expr,
        group = grp,
        ext = list(ext_col)
      )
      for (lk in lbl_lang_keys) {
        lg <- sub("^label_", "", lk)
        langs_env$langs <- unique(c(langs_env$langs, lg))
        row_list[[lk]] <- as.character(cdef[[lk]])
      }
      var_rows[[length(var_rows) + 1L]] <- tibble::as_tibble(row_list)
    }
  }

  df <- if (length(var_rows) > 0L) dplyr::bind_rows(var_rows) else tibble::tibble()
  known_tbls <- if (nrow(df) > 0L) unique(df$table) else character()
  raw_rels <- if (is.list(doc$relationships)) doc$relationships else NULL
  if (!is.null(raw_rels)) {
    for (r_item in raw_rels) {
      if (!is.list(r_item) || is.null(r_item$join)) next
      j_parts <- trimws(strsplit(as.character(r_item$join), "=", fixed = TRUE)[[1L]])
      if (length(j_parts) != 2L) next
      lhs <- trimws(strsplit(j_parts[1L], ".", fixed = TRUE)[[1L]])
      rhs <- trimws(strsplit(j_parts[2L], ".", fixed = TRUE)[[1L]])
      if (length(lhs) != 2L || length(rhs) != 2L) next
      if (!all(c(lhs[1L], rhs[1L]) %in% known_tbls)) next
      card <- tolower(trimws(as.character(r_item$cardinality %||% "one-to-many")))
      if (card == "many-to-one") {
        p_t <- rhs[1L]; p_k <- rhs[2L]; c_t <- lhs[1L]; c_k <- lhs[2L]
      } else {
        p_t <- lhs[1L]; p_k <- lhs[2L]; c_t <- rhs[1L]; c_k <- rhs[2L]
      }
      rel_rows[[length(rel_rows) + 1L]] <- tibble::tibble(
        parent_table = p_t, parent_key = p_k,
        child_table = c_t, child_key = c_k
      )
    }
  }
  rels <- if (length(rel_rows) > 0L) {
    r_df <- unique(dplyr::bind_rows(rel_rows))
    if (clean && nrow(r_df) > 0L) {
      for (rk in seq_len(nrow(r_df))) {
        pt <- r_df$parent_table[rk]
        pk <- r_df$parent_key[rk]
        ct <- r_df$child_table[rk]
        ck <- r_df$child_key[rk]
        if (!is.null(name_maps[[pt]]) && pk %in% names(name_maps[[pt]])) {
          r_df$parent_key[rk] <- unname(name_maps[[pt]][[pk]])
        }
        if (!is.null(name_maps[[ct]]) && ck %in% names(name_maps[[ct]])) {
          r_df$child_key[rk] <- unname(name_maps[[ct]][[ck]])
        }
      }
    }
    unique(r_df)
  } else {
    tibble::tibble(
      parent_table = character(), parent_key = character(),
      child_table = character(), child_key = character()
    )
  }

  extra_top <- doc[setdiff(names(doc), c("title", "id", "version", "$version", "columns", "tables", "table_name", "name", "relationships"))]
  meta_title <- doc$title %||% doc$name
  meta_ver <- doc$version %||% doc[["$version"]]
  meta <- list(
    title = if (!is.null(meta_title)) as.character(meta_title) else NA_character_,
    id = if (!is.null(doc$id)) as.character(doc$id) else NA_character_,
    version = if (!is.null(meta_ver)) as.character(meta_ver) else NA_character_,
    source_format = "datadict_yaml",
    languages = langs_env$langs,
    relationships = rels,
    settings = extra_top
  )
  if (!is.null(raw_rels)) meta$datadict_relationships <- raw_rels
  if (length(tbl_meta) > 0L) meta$datadict_table_meta <- tbl_meta

  new_wireframe_dict(df, meta = meta)
}

build_datadict_column <- function(dict, i, langs, rels, emit_col_fk = TRUE) {
  col_tbl <- dict$table[i]
  col_nm <- dict$name[i]
  tp <- dict$type[i]
  ext <- dict$ext[[i]] %||% list()

  entry <- list(
    type = datadict_type_to_yaml(tp, ext$datadict_type)
  )
  if (!is.na(dict$label[i]) && nzchar(dict$label[i])) entry$label <- dict$label[i]
  for (lg in langs) {
    cn <- paste0("label_", lg)
    if (cn %in% names(dict) && !is.na(dict[[cn]][i]) && nzchar(dict[[cn]][i])) {
      entry[[cn]] <- dict[[cn]][i]
    }
  }
  if (!is.na(dict$description[i]) && nzchar(dict$description[i])) {
    entry$description <- dict$description[i]
  }
  if (!is.na(dict$units[i]) && nzchar(dict$units[i])) {
    entry$units <- dict$units[i]
  }
  if (!is.na(dict$group[i]) && nzchar(dict$group[i])) {
    entry$group <- dict$group[i]
  }

  has_min <- !is.na(dict$min[i]) && nzchar(trimws(dict$min[i]))
  has_max <- !is.na(dict$max[i]) && nzchar(trimws(dict$max[i]))
  if (has_min || has_max) {
    fmt_bound <- function(val) {
      if (is.na(val) || !nzchar(trimws(val))) return(NULL)
      if (tp %in% c("integer", "decimal")) {
        num <- suppressWarnings(as.numeric(trimws(val)))
        if (!is.na(num) && is.finite(num)) return(num)
      }
      trimws(val)
    }
    entry$range <- list(
      if (has_min) fmt_bound(dict$min[i]) else NULL,
      if (has_max) fmt_bound(dict$max[i]) else NULL
    )
  }

  opt <- dict$options[[i]]
  if (is.data.frame(opt) && nrow(opt) > 0L) {
    opt_lang_cols <- grep("^option_label_.+", names(opt), value = TRUE)
    has_rich <- any(opt$option_label != opt$option_code, na.rm = TRUE) ||
      any(!is.na(opt$is_missing) & opt$is_missing) ||
      any(vapply(opt_lang_cols, function(lc) any(!is.na(opt[[lc]])), logical(1)))
    if (has_rich) {
      entry$values <- lapply(seq_len(nrow(opt)), function(k) {
        v_obj <- list(value = opt$option_code[k])
        if (!is.na(opt$option_label[k]) && nzchar(opt$option_label[k])) {
          v_obj$label <- opt$option_label[k]
        }
        for (lc in opt_lang_cols) {
          val_l <- opt[[lc]][k]
          if (!is.na(val_l) && nzchar(val_l)) {
            v_obj[[sub("^option_", "", lc)]] <- val_l
          }
        }
        if (isTRUE(opt$is_missing[k])) v_obj$is_missing <- TRUE
        v_obj
      })
    } else {
      entry$values <- as.list(opt$option_code)
    }
  }

  con <- list()
  if (isTRUE(dict$required[i])) con$required <- TRUE
  if (isTRUE(dict$unique[i])) con$unique <- TRUE
  if (isTRUE(ext$primary_key)) con$primary_key <- TRUE
  if (emit_col_fk && is.data.frame(rels) && nrow(rels) > 0L) {
    fk_hit <- rels[rels$child_table == col_tbl & rels$child_key == col_nm, , drop = FALSE]
    if (nrow(fk_hit) > 0L) {
      con$foreign_key <- sprintf("%s.%s", fk_hit$parent_table[1L], fk_hit$parent_key[1L])
    }
  }
  if (emit_col_fk && is.null(con$foreign_key) && !is.null(ext$foreign_key)) {
    con$foreign_key <- ext$foreign_key
  }
  if (!is.na(dict$constraint[i]) && nzchar(trimws(dict$constraint[i]))) {
    con$assert <- dict$constraint[i]
  } else if (!is.null(ext$raw_constraint) && !is.na(ext$raw_constraint) && nzchar(trimws(ext$raw_constraint))) {
    con$assert <- ext$raw_constraint
  }
  if (is.list(ext$datadict_constraints)) {
    for (ck in names(ext$datadict_constraints)) {
      if (is.null(con[[ck]])) con[[ck]] <- ext$datadict_constraints[[ck]]
    }
  }
  if (length(con) > 0L) entry$constraints <- con

  if (!is.na(dict$constraint_message[i]) && nzchar(dict$constraint_message[i])) {
    entry$constraint_message <- dict$constraint_message[i]
  }
  if (!is.na(dict$relevant[i]) && nzchar(trimws(dict$relevant[i]))) {
    entry$relevant <- dict$relevant[i]
  } else if (!is.null(ext$raw_relevant) && !is.na(ext$raw_relevant) && nzchar(trimws(ext$raw_relevant))) {
    entry$relevant <- ext$raw_relevant
  }

  # Re-attach preserved extra column metadata
  skip_ext <- c("datadict_type", "primary_key", "foreign_key", "foreign_key_flag", "raw_constraint",
                "raw_relevant", "raw_name", "datadict_constraints")
  for (ek in setdiff(names(ext), skip_ext)) {
    if (is.null(entry[[ek]])) entry[[ek]] <- ext[[ek]]
  }
  entry
}

write_dict_datadict_yaml <- function(dict, path) {
  require_pkg("yaml", "to write data-dict.yaml files")
  meta <- dict_meta(dict)
  langs <- detect_dict_langs(dict)
  rels <- meta$relationships
  tbls <- unique(dict$table)

  doc <- list()
  if (!is.null(meta$title) && length(meta$title) == 1L && !is.na(meta$title)) {
    doc$title <- meta$title
  }
  if (!is.null(meta$id) && length(meta$id) == 1L && !is.na(meta$id)) {
    doc$id <- meta$id
  }
  if (!is.null(meta$version) && length(meta$version) == 1L && !is.na(meta$version)) {
    doc$version <- meta$version
  }
  if (is.list(meta$settings) && length(meta$settings) > 0L) {
    for (sk in names(meta$settings)) {
      if (is.null(doc[[sk]])) doc[[sk]] <- meta$settings[[sk]]
    }
  }

  has_top_rels <- !is.null(meta$datadict_relationships)
  emit_col_fk <- !has_top_rels

  t_meta <- meta$datadict_table_meta %||% list()
  use_tables_section <- length(tbls) > 1L || length(t_meta) > 0L

  if (!use_tables_section) {
    cols_out <- list()
    for (i in seq_len(nrow(dict))) {
      cols_out[[dict$name[i]]] <- build_datadict_column(dict, i, langs, rels, emit_col_fk = emit_col_fk)
    }
    if (length(tbls) == 1L && tbls[1L] != "main") {
      doc$name <- tbls[1L]
    }
    doc$columns <- cols_out
  } else {
    tables_out <- list()
    for (tn in tbls) {
      idx <- which(dict$table == tn)
      cols_out <- list()
      for (i in idx) {
        cols_out[[dict$name[i]]] <- build_datadict_column(dict, i, langs, rels, emit_col_fk = emit_col_fk)
      }
      t_obj <- list(columns = cols_out)
      if (is.list(t_meta[[tn]])) {
        for (tk in names(t_meta[[tn]])) {
          t_obj[[tk]] <- t_meta[[tn]][[tk]]
        }
      }
      tables_out[[tn]] <- t_obj
    }
    doc$tables <- tables_out
  }

  if (has_top_rels) {
    # Keep top-level relationships synchronized with current dict tables/columns
    keep_rels <- list()
    covered <- character()
    valid_pairs <- paste0(dict$table, ".", dict$name)
    for (r_item in meta$datadict_relationships) {
      if (!is.list(r_item) || is.null(r_item$join)) next
      j_parts <- trimws(strsplit(as.character(r_item$join), "=", fixed = TRUE)[[1L]])
      if (length(j_parts) != 2L) next
      if (!all(j_parts %in% valid_pairs)) next
      keep_rels[[length(keep_rels) + 1L]] <- r_item
      covered <- c(covered, paste0(j_parts[1L], "=", j_parts[2L]), paste0(j_parts[2L], "=", j_parts[1L]))
    }
    if (is.data.frame(rels) && nrow(rels) > 0L) {
      for (rk in seq_len(nrow(rels))) {
        lhs <- paste0(rels$parent_table[rk], ".", rels$parent_key[rk])
        rhs <- paste0(rels$child_table[rk], ".", rels$child_key[rk])
        if (all(c(lhs, rhs) %in% valid_pairs) && !paste0(lhs, "=", rhs) %in% covered) {
          keep_rels[[length(keep_rels) + 1L]] <- list(
            cardinality = "one-to-many",
            join = sprintf("%s = %s", lhs, rhs)
          )
        }
      }
    }
    if (length(keep_rels) > 0L) doc$relationships <- keep_rels
  }

  yaml::write_yaml(doc, file = path)
  invisible(path)
}
