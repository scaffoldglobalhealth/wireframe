# Adapter for WHO Go.Data outbreak investigation template JSON
# Requires suggested package: jsonlite

GODATA_TEMPLATE_MAP <- c(
  caseInvestigationTemplate = "case",
  contactInvestigationTemplate = "contact",
  contactFollowUpTemplate = "follow_up",
  eventInvestigationTemplate = "event",
  labResultsTemplate = "lab"
)

GODATA_TABLE_TO_TEMPLATE <- stats::setNames(names(GODATA_TEMPLATE_MAP), unname(GODATA_TEMPLATE_MAP))
GODATA_TABLE_TO_TEMPLATE[["main"]] <- "caseInvestigationTemplate"

godata_type_from_raw <- function(answer_type, multi_answer = FALSE) {
  raw <- toupper(trimws(as.character(answer_type %||% "")))
  tp <- switch(raw,
    LNG_REFERENCE_DATA_CATEGORY_QUESTION_ANSWER_TYPE_FREE_TEXT = ,
    FREE_TEXT = , STRING = , TEXT = "text",
    LNG_REFERENCE_DATA_CATEGORY_QUESTION_ANSWER_TYPE_NUMERIC = ,
    NUMERIC = , NUMBER = "decimal",
    LNG_REFERENCE_DATA_CATEGORY_QUESTION_ANSWER_TYPE_DATE_TIME = ,
    DATE_TIME = , DATE = "date",
    LNG_REFERENCE_DATA_CATEGORY_QUESTION_ANSWER_TYPE_BOOLEAN = ,
    BOOLEAN = "boolean",
    LNG_REFERENCE_DATA_CATEGORY_QUESTION_ANSWER_TYPE_SINGLE_ANSWER = ,
    SINGLE_ANSWER = , OPTIONS = "select_one",
    LNG_REFERENCE_DATA_CATEGORY_QUESTION_ANSWER_TYPE_MULTIPLE_ANSWERS = ,
    MULTIPLE_ANSWERS = , MULTI_SELECT = "select_multiple",
    LNG_REFERENCE_DATA_CATEGORY_QUESTION_ANSWER_TYPE_MARKUP = ,
    MARKUP = "text",
    "text"
  )
  if (isTRUE(multi_answer) && tp == "select_one") tp <- "select_multiple"
  tp
}

godata_type_to_raw <- function(tp, orig = NULL) {
  if (!is.null(orig) && !is.na(orig) && nzchar(trimws(as.character(orig)))) {
    if (startsWith(toupper(trimws(orig)), "LNG_REFERENCE_DATA_CATEGORY_QUESTION_ANSWER_TYPE_") &&
        identical(godata_type_from_raw(orig, multi_answer = (tp == "select_multiple")), tp)) {
      return(toupper(trimws(as.character(orig))))
    }
  }
  switch(tp,
    select_one = "LNG_REFERENCE_DATA_CATEGORY_QUESTION_ANSWER_TYPE_SINGLE_ANSWER",
    select_multiple = "LNG_REFERENCE_DATA_CATEGORY_QUESTION_ANSWER_TYPE_MULTIPLE_ANSWERS",
    integer = ,
    decimal = "LNG_REFERENCE_DATA_CATEGORY_QUESTION_ANSWER_TYPE_NUMERIC",
    date = ,
    datetime = "LNG_REFERENCE_DATA_CATEGORY_QUESTION_ANSWER_TYPE_DATE_TIME",
    boolean = "LNG_REFERENCE_DATA_CATEGORY_QUESTION_ANSWER_TYPE_BOOLEAN",
    "LNG_REFERENCE_DATA_CATEGORY_QUESTION_ANSWER_TYPE_FREE_TEXT"
  )
}

GODATA_LANG_MAP <- c(
  english_us = "en",
  french_fr = "fr",
  spanish_es = "es",
  arabic = "ar",
  russian_ru = "ru",
  portuguese_pt = "pt"
)

godata_resolve_token <- function(token, translations, langs_env) {
  out <- list(primary = as.character(token %||% ""), langs = list())
  if (is.null(token) || length(token) != 1L || is.na(token) || !nzchar(token)) {
    return(out)
  }
  tok_s <- as.character(token)
  if (!is.list(translations) || !tok_s %in% names(translations)) {
    return(out)
  }
  entry <- translations[[tok_s]]
  if (!is.list(entry)) return(out)
  lang_keys <- setdiff(names(entry), "modules")
  if (length(lang_keys) == 0L) return(out)

  primary <- NA_character_
  for (lk in lang_keys) {
    val <- entry[[lk]]
    if (is.null(val) || length(val) != 1L || is.na(val)) next
    val_s <- trimws(as.character(val))
    if (!nzchar(val_s)) next
    lg <- if (lk %in% names(GODATA_LANG_MAP)) unname(GODATA_LANG_MAP[[lk]]) else clean_snake(lk)
    if (is.na(lg) || !nzchar(lg)) next
    out$langs[[lg]] <- val_s
    langs_env$langs <- unique(c(langs_env$langs, lg))
    if (lg == "en" || is.na(primary)) primary <- val_s
  }
  if (!is.na(primary)) out$primary <- primary
  out
}

flatten_godata_questions <- function(questions, tbl_name, tmpl_key, parent_conds = character(),
                                     clean = FALSE, rows_env, translations = NULL, langs_env = NULL) {
  if (!is.list(questions) || length(questions) == 0L) return(invisible(NULL))
  if (is.null(langs_env)) {
    langs_env <- new.env(parent = emptyenv())
    langs_env$langs <- character()
  }

  for (idx in seq_along(questions)) {
    q <- questions[[idx]]
    if (!is.list(q)) next
    raw_nm <- as.character(q$variable %||% q$name %||% q$id %||% paste0("q_", idx))
    nm <- if (clean) clean_snake(raw_nm) else raw_nm
    # Ensure uniqueness within table inside accumulator
    existing <- rows_env$names_by_tbl[[tbl_name]] %||% character()
    if (nm %in% existing) {
      nm <- make.unique(c(existing, nm), sep = "_")[length(existing) + 1L]
    }
    rows_env$names_by_tbl[[tbl_name]] <- c(existing, nm)

    raw_at <- q$answerType %||% q$type %||% "LNG_REFERENCE_DATA_CATEGORY_QUESTION_ANSWER_TYPE_FREE_TEXT"
    multi <- isTRUE(q$multiAnswer)
    tp <- godata_type_from_raw(raw_at, multi_answer = multi)

    raw_text <- as.character(q$text %||% q$label %||% nm)
    text_res <- godata_resolve_token(raw_text, translations, langs_env)
    cat_raw <- if (!is.null(q$category)) as.character(q$category) else NA_character_
    cat_res <- if (!is.na(cat_raw)) godata_resolve_token(cat_raw, translations, langs_env) else list(primary = NA_character_, langs = list())

    nm_valid_dsl <- grepl("^[A-Za-z_][A-Za-z0-9_.]*$", nm)
    ans_list <- q$answers %||% q$options %||% list()
    opt_rows <- list()
    seen_codes <- character()
    nested_tasks <- list()
    if (is.list(ans_list) && length(ans_list) > 0L) {
      for (k in seq_along(ans_list)) {
        a <- ans_list[[k]]
        if (!is.list(a)) next
        code <- trimws(coalesce_chr(a$value, a$id, paste0("opt_", k)))
        if (is_blank(code)) next
        if (code %in% seen_codes) next
        seen_codes <- c(seen_codes, code)
        raw_albl <- coalesce_chr(a$label, a$text, code)
        albl_res <- godata_resolve_token(raw_albl, translations, langs_env)
        ord <- if (!is.null(a$order) && !is.na(suppressWarnings(as.integer(a$order)))) {
          as.integer(a$order)
        } else {
          k
        }
        opt_row <- list(
          option_code = code,
          option_label = albl_res$primary,
          option_order = ord,
          is_missing = FALSE
        )
        for (lg in names(albl_res$langs)) {
          opt_row[[paste0("option_label_", lg)]] <- albl_res$langs[[lg]]
        }
        opt_rows[[length(opt_rows) + 1L]] <- tibble::as_tibble(opt_row)
        add_qs <- a$additionalQuestions
        if (is.list(add_qs) && length(add_qs) > 0L) {
          if (nm_valid_dsl) {
            cond <- if (tp == "select_multiple") {
              sprintf("contains(%s, %s)", nm, format_lit_dsl(code))
            } else {
              sprintf("%s == %s", nm, format_lit_dsl(code))
            }
            nested_tasks[[length(nested_tasks) + 1L]] <- list(questions = add_qs, cond = cond, raw_cond = NULL)
          } else {
            raw_c <- sprintf("%s == %s", nm, code)
            nested_tasks[[length(nested_tasks) + 1L]] <- list(questions = add_qs, cond = NULL, raw_cond = raw_c)
          }
        }
      }
    }
    opt_df <- if (length(opt_rows) > 0L) dplyr::bind_rows(opt_rows) else empty_options()
    if (nrow(opt_df) > 0L) {
      opt_df <- opt_df[order(opt_df$option_order), , drop = FALSE]
      opt_df$option_order <- seq_len(nrow(opt_df))
    }
    if (nrow(opt_df) > 0L && tp == "text") tp <- "select_one"

    valid_conds <- parent_conds$dsl
    raw_conds <- parent_conds$raw
    rel_str <- if (length(raw_conds) == 0L && length(valid_conds) > 0L) {
      paste(valid_conds, collapse = " and ")
    } else {
      NA_character_
    }

    known_q <- c("variable", "name", "id", "text", "label", "description", "answerType", "type",
                 "multiAnswer", "required", "answers", "options", "category", "order")
    ext_i <- list(
      godata_template = tmpl_key,
      godata_answer_type = as.character(raw_at)
    )
    if (!identical(raw_text, text_res$primary)) ext_i$godata_text_token <- raw_text
    if (!is.na(cat_raw)) {
      ext_i$godata_category <- cat_res$primary
      if (!identical(cat_raw, cat_res$primary)) ext_i$godata_category_token <- cat_raw
    }
    if (length(raw_conds) > 0L) {
      ext_i$raw_relevant <- paste(c(valid_conds, raw_conds), collapse = " and ")
    }
    if (!is.null(q$order)) ext_i$godata_order <- q$order
    if (!is.null(q$multiAnswer)) ext_i$godata_multi_answer <- isTRUE(q$multiAnswer)
    if (clean && !identical(raw_nm, nm)) ext_i$raw_name <- raw_nm
    for (ek in setdiff(names(q), known_q)) {
      ext_i[[paste0("godata_", ek)]] <- q[[ek]]
    }

    row_list <- list(
      table = tbl_name,
      name = nm,
      type = tp,
      label = text_res$primary,
      choice_list = if (nrow(opt_df) > 0L) nm else NA_character_,
      options = list(opt_df),
      description = if (!is.null(q$description)) as.character(q$description) else NA_character_,
      required = if (!is.null(q$required)) isTRUE(q$required) else NA,
      relevant = rel_str,
      group = cat_res$primary,
      ext = list(ext_i)
    )
    for (lg in names(text_res$langs)) {
      row_list[[paste0("label_", lg)]] <- text_res$langs[[lg]]
    }
    rows_env$rows[[length(rows_env$rows) + 1L]] <- tibble::as_tibble(row_list)

    # Recurse into additionalQuestions after parent row so topological order is preserved
    for (nt in nested_tasks) {
      next_conds <- list(
        dsl = c(valid_conds, nt$cond),
        raw = c(raw_conds, nt$raw_cond)
      )
      flatten_godata_questions(
        nt$questions, tbl_name = tbl_name, tmpl_key = tmpl_key,
        parent_conds = next_conds, clean = clean, rows_env = rows_env,
        translations = translations, langs_env = langs_env
      )
    }
  }
}

read_dict_godata <- function(path, clean = FALSE) {
  require_pkg("jsonlite", "to read WHO Go.Data JSON templates")
  obj <- jsonlite::read_json(path, simplifyVector = FALSE)
  if (!is.list(obj)) {
    stop("Invalid Go.Data JSON file: expected an object at top level.", call. = FALSE)
  }

  translations <- if (is.list(obj$translations)) obj$translations else NULL
  is_bundle <- is.list(obj$outbreakTemplates) && length(obj$outbreakTemplates) > 0L
  if (is_bundle && length(obj$outbreakTemplates) > 1L) {
    warning(
      sprintf("Go.Data bundle contains %d outbreak templates; only the first template is read.",
              length(obj$outbreakTemplates)),
      call. = FALSE
    )
  }
  tmpl_obj <- if (is_bundle) obj$outbreakTemplates[[1L]] else obj

  rows_env <- new.env(parent = emptyenv())
  rows_env$rows <- list()
  rows_env$names_by_tbl <- list()
  langs_env <- new.env(parent = emptyenv())
  langs_env$langs <- character()

  found <- FALSE
  empty_conds <- list(dsl = character(), raw = character())
  for (tmpl_key in names(GODATA_TEMPLATE_MAP)) {
    if (!is.null(tmpl_obj[[tmpl_key]]) && is.list(tmpl_obj[[tmpl_key]])) {
      found <- TRUE
      flatten_godata_questions(
        tmpl_obj[[tmpl_key]],
        tbl_name = unname(GODATA_TEMPLATE_MAP[[tmpl_key]]),
        tmpl_key = tmpl_key,
        parent_conds = empty_conds,
        clean = clean,
        rows_env = rows_env,
        translations = translations,
        langs_env = langs_env
      )
    }
  }

  layout <- "templates"
  if (!found && is.list(tmpl_obj$sections)) {
    found <- TRUE
    layout <- "sections"
    for (s_idx in seq_along(tmpl_obj$sections)) {
      sec <- tmpl_obj$sections[[s_idx]]
      if (!is.list(sec)) next
      sec_nm <- as.character(sec$name %||% paste0("section_", s_idx))
      flatten_godata_questions(
        sec$questions %||% list(),
        tbl_name = if (clean) clean_snake(sec_nm) else sec_nm,
        tmpl_key = sec_nm,
        parent_conds = empty_conds,
        clean = clean,
        rows_env = rows_env,
        translations = translations,
        langs_env = langs_env
      )
    }
  }

  if (!found) {
    stop("Go.Data JSON contains no recognized investigation template keys or 'sections'.", call. = FALSE)
  }

  df <- if (length(rows_env$rows) > 0L) dplyr::bind_rows(rows_env$rows) else tibble::tibble()
  extra_meta <- tmpl_obj[setdiff(names(tmpl_obj), c(names(GODATA_TEMPLATE_MAP), "sections", "name", "id", "translations", "referenceData", "outbreakTemplates"))]
  meta <- list(
    title = if (!is.null(tmpl_obj$name)) as.character(tmpl_obj$name) else NA_character_,
    id = if (!is.null(tmpl_obj$id)) as.character(tmpl_obj$id) else NA_character_,
    source_format = "godata",
    languages = langs_env$langs,
    godata_layout = layout,
    godata_bundle = is_bundle,
    settings = extra_meta
  )
  new_wireframe_dict(df, meta = meta)
}

GODATA_LANG_TO_KEY <- stats::setNames(names(GODATA_LANG_MAP), unname(GODATA_LANG_MAP))

godata_split_and <- function(rel_str) {
  if (is.null(rel_str) || length(rel_str) != 1L || is.na(rel_str) || !nzchar(trimws(rel_str))) {
    return(list())
  }
  ast <- tryCatch(expr_parse(rel_str), error = function(e) NULL)
  if (is.null(ast)) return(NULL)
  extract_preds <- function(node) {
    if (node$kind == "and") {
      c(extract_preds(node$left), extract_preds(node$right))
    } else {
      list(node)
    }
  }
  extract_preds(ast)
}

# Match a direct parent-answer condition only when ALL prefix predicates match
# the parent's own `relevant` chain (never drops unrelated root conditions).
match_godata_direct_child <- function(rel_str, known_names, rel_by_name) {
  preds <- godata_split_and(rel_str)
  if (is.null(preds) || length(preds) == 0L) return(NULL)

  last <- preds[[length(preds)]]
  parent <- NULL
  val <- NULL
  if (last$kind == "cmp" && last$op == "==" &&
      last$left$kind == "var" && last$right$kind == "lit" &&
      last$left$name %in% known_names) {
    parent <- last$left$name
    val <- as.character(last$right$value)
  } else if (last$kind == "contains" && last$var %in% known_names) {
    parent <- last$var
    val <- as.character(last$value)
  } else {
    return(NULL)
  }

  parent_rel <- rel_by_name[[parent]]
  parent_preds <- godata_split_and(parent_rel)
  if (is.null(parent_preds)) return(NULL)
  child_prefix <- if (length(preds) > 1L) preds[-length(preds)] else list()
  if (length(child_prefix) != length(parent_preds)) return(NULL)
  if (length(child_prefix) > 0L) {
    p_dsl <- vapply(parent_preds, ast_to_dsl, character(1))
    c_dsl <- vapply(child_prefix, ast_to_dsl, character(1))
    if (!identical(c_dsl, p_dsl)) return(NULL)
  }
  list(parent = parent, value = val)
}

write_dict_godata <- function(dict, path) {
  require_pkg("jsonlite", "to write WHO Go.Data JSON templates")
  meta <- dict_meta(dict)
  tbls <- unique(dict$table)
  langs <- detect_dict_langs(dict)
  use_translations <- length(langs) > 0L || isTRUE(meta$godata_bundle)
  translations_out <- list()

  register_translation <- function(token, primary, lang_vals) {
    entry <- list(modules = list("template"))
    for (lg in names(lang_vals)) {
      v <- lang_vals[[lg]]
      if (!is.null(v) && length(v) == 1L && !is.na(v) && nzchar(trimws(as.character(v)))) {
        gd_key <- if (lg %in% names(GODATA_LANG_TO_KEY)) unname(GODATA_LANG_TO_KEY[[lg]]) else lg
        entry[[gd_key]] <- as.character(v)
      }
    }
    if (is.null(entry$english_us) && !is.na(primary) && nzchar(trimws(primary))) {
      entry$english_us <- as.character(primary)
    }
    translations_out[[token]] <<- entry
  }

  visited_env <- new.env(parent = emptyenv())
  visited_env$seen <- integer()

  build_q_node <- function(i, child_map) {
    if (i %in% visited_env$seen) return(NULL)
    visited_env$seen <- c(visited_env$seen, i)
    ext <- dict$ext[[i]] %||% list()
    nm <- dict$name[i]
    tp <- dict$type[i]
    raw_at <- godata_type_to_raw(tp, ext$godata_answer_type)

    lbl_primary <- as.character(dict$label[i])
    text_out <- lbl_primary
    if (use_translations) {
      q_tok <- coalesce_chr(ext$godata_text_token, sprintf("LNG_WF_%s_%s_TEXT", toupper(clean_snake(dict$table[i])), toupper(clean_snake(nm))))
      lang_vals <- list()
      for (lg in langs) {
        cn <- paste0("label_", lg)
        if (cn %in% names(dict)) lang_vals[[lg]] <- dict[[cn]][i]
      }
      register_translation(q_tok, lbl_primary, lang_vals)
      text_out <- q_tok
    }

    q <- list(
      variable = nm,
      text = text_out,
      answerType = raw_at,
      required = isTRUE(dict$required[i]),
      multiAnswer = identical(tp, "select_multiple"),
      order = if (!is.null(ext$godata_order)) as.integer(ext$godata_order) else i
    )
    if (!is.na(dict$description[i]) && nzchar(dict$description[i])) {
      q$description <- dict$description[i]
    }
    if (!is.na(dict$group[i]) && nzchar(dict$group[i])) {
      q$category <- coalesce_chr(ext$godata_category_token, dict$group[i])
      if (use_translations && !is.null(ext$godata_category_token)) {
        register_translation(ext$godata_category_token, dict$group[i], list())
      }
    } else if (!is.null(ext$godata_category)) {
      q$category <- ext$godata_category
    }

    opt_df <- dict$options[[i]]
    if (is.data.frame(opt_df) && nrow(opt_df) > 0L) {
      opt_lang_cols <- grep("^option_label_.+", names(opt_df), value = TRUE)
      q$answers <- lapply(seq_len(nrow(opt_df)), function(k) {
        code <- as.character(opt_df$option_code[k])
        olbl <- as.character(opt_df$option_label[k])
        albl_out <- olbl
        if (use_translations) {
          a_tok <- sprintf("LNG_WF_%s_%s_ANSWER_%s_LABEL",
                           toupper(clean_snake(dict$table[i])),
                           toupper(clean_snake(nm)),
                           toupper(clean_snake(code)))
          a_lang_vals <- list()
          for (lc in opt_lang_cols) {
            a_lang_vals[[sub("^option_label_", "", lc)]] <- opt_df[[lc]][k]
          }
          register_translation(a_tok, olbl, a_lang_vals)
          albl_out <- a_tok
        }
        a_obj <- list(
          value = code,
          label = albl_out,
          order = as.integer(opt_df$option_order[k])
        )
        ck <- paste0(nm, "\x1f", code)
        if (ck %in% names(child_map)) {
          nested <- Filter(Negate(is.null), lapply(child_map[[ck]], build_q_node, child_map = child_map))
          if (length(nested) > 0L) a_obj$additionalQuestions <- nested
        }
        a_obj
      })
    }

    skip_ext <- c("godata_template", "godata_answer_type", "godata_category",
                  "godata_category_token", "godata_text_token",
                  "godata_order", "godata_multi_answer", "raw_name", "raw_relevant")
    for (ek in names(ext)) {
      if (startsWith(ek, "godata_") && !ek %in% skip_ext) {
        orig_k <- sub("^godata_", "", ek)
        if (is.null(q[[orig_k]])) q[[orig_k]] <- ext[[ek]]
      }
    }
    q
  }

  payload <- list()
  if (!is.null(meta$title) && length(meta$title) == 1L && !is.na(meta$title)) {
    payload$name <- meta$title
  }
  if (!is.null(meta$id) && length(meta$id) == 1L && !is.na(meta$id)) {
    payload$id <- meta$id
  }
  if (is.list(meta$settings) && length(meta$settings) > 0L) {
    for (sk in names(meta$settings)) {
      if (is.null(payload[[sk]])) payload[[sk]] <- meta$settings[[sk]]
    }
  }

  build_table_questions <- function(idx) {
    known_names <- dict$name[idx]
    rel_by_name <- stats::setNames(dict$relevant[idx], known_names)
    child_map <- list()
    roots <- integer()
    for (i in idx) {
      link <- match_godata_direct_child(dict$relevant[i], setdiff(known_names, dict$name[i]), rel_by_name)
      if (!is.null(link)) {
        parent_i <- idx[match(link$parent, dict$name[idx])]
        p_opts <- dict$options[[parent_i]]
        if (is.data.frame(p_opts) && link$value %in% p_opts$option_code) {
          ck <- paste0(link$parent, "\x1f", link$value)
          child_map[[ck]] <- c(child_map[[ck]], i)
          next
        }
      }
      roots <- c(roots, i)
    }
    q_nodes <- Filter(Negate(is.null), lapply(roots, build_q_node, child_map = child_map))
    # Any cyclic/unvisited questions are promoted to roots so nothing is dropped
    leftover <- setdiff(idx, visited_env$seen)
    if (length(leftover) > 0L) {
      warning(sprintf(
        "Promoted %d cyclic or unreachable question(s) to root level in Go.Data export.",
        length(leftover)
      ), call. = FALSE)
      extra_nodes <- Filter(Negate(is.null), lapply(leftover, build_q_node, child_map = child_map))
      q_nodes <- c(q_nodes, extra_nodes)
    }
    q_nodes
  }

  if (identical(meta$godata_layout, "sections")) {
    payload$sections <- lapply(tbls, function(tn) {
      idx <- which(dict$table == tn)
      first_ext <- dict$ext[[idx[1L]]] %||% list()
      sec_nm <- coalesce_chr(first_ext$godata_template, tn)
      list(name = sec_nm, questions = build_table_questions(idx))
    })
  } else {
    for (tn in tbls) {
      idx <- which(dict$table == tn)
      first_ext <- dict$ext[[idx[1L]]] %||% list()
      tmpl_key <- coalesce_chr(
        first_ext$godata_template,
        if (tn %in% names(GODATA_TABLE_TO_TEMPLATE)) unname(GODATA_TABLE_TO_TEMPLATE[[tn]]) else paste0(tn, "Template")
      )
      payload[[tmpl_key]] <- build_table_questions(idx)
    }
  }

  out_obj <- if (use_translations) {
    list(translations = translations_out, outbreakTemplates = list(payload))
  } else {
    payload
  }
  jsonlite::write_json(out_obj, path = path, auto_unbox = TRUE, pretty = TRUE)
  invisible(path)
}
