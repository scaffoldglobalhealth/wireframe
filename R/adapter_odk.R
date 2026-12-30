# ODK XLSForm adapter (survey / choices / settings)
# Clean-room implementation supporting multilingual label::<lang>, nested
# groups (scoped per table), nested repeat tables, mini-DSL translation,
# extra choices columns, and lossless ext preservation.

parse_odk_lang_cols <- function(col_names, base = "label") {
  exact <- col_names[tolower(col_names) == base]
  pattern <- paste0("^", base, "::(.+)$")
  prefixed <- grep(pattern, col_names, value = TRUE, ignore.case = TRUE)

  map <- list()
  if (length(exact) > 0L) {
    map$primary <- exact[1L]
  }
  lang_headers <- list()
  for (hdr in prefixed) {
    raw_lang <- sub(pattern, "\\1", hdr, ignore.case = TRUE)
    m <- regexec("\\(([^)]+)\\)", raw_lang)
    g <- regmatches(raw_lang, m)[[1L]]
    code <- if (length(g) == 2L) clean_snake(g[2L]) else clean_snake(raw_lang)
    if (is.na(code) || !nzchar(code)) {
      code <- make.unique(c(names(lang_headers), paste0("lang_", length(lang_headers) + 1L)), sep = "_")
      code <- code[length(code)]
    }
    if (code %in% names(lang_headers)) {
      code <- make.unique(c(names(lang_headers), code), sep = "_")
      code <- code[length(code)]
    }
    lang_headers[[code]] <- hdr
  }
  map$langs <- lang_headers
  map
}

# Single-pass replacement of ${...} tokens so sequential renames cannot chain.
apply_xpath_name_map <- function(x, name_map) {
  if (is.null(name_map) || is.null(x) || length(x) != 1L || is.na(x) || !nzchar(x)) {
    return(x)
  }
  m <- gregexpr("\\$\\{([^}]+)\\}", x, perl = TRUE)
  if (m[[1L]][1L] == -1L) return(x)
  hits <- regmatches(x, m)[[1L]]
  repls <- vapply(hits, function(h) {
    inner <- substr(h, 3L, nchar(h) - 1L)
    if (inner %in% names(name_map)) paste0("${", unname(name_map[[inner]]), "}") else h
  }, character(1), USE.NAMES = FALSE)
  regmatches(x, m) <- list(repls)
  x
}

read_dict_odk <- function(path, sheet = NULL, clean = FALSE) {
  require_pkg("readxl", "to read ODK XLSForm dictionaries")
  sheets <- readxl::excel_sheets(path)
  sheet_idx <- function(nm) {
    m <- match(tolower(nm), tolower(sheets))
    if (is.na(m)) NULL else sheets[m]
  }

  if (is.null(sheet)) {
    survey_nm <- sheet_idx("survey")
    choices_nm <- sheet_idx("choices")
    settings_nm <- sheet_idx("settings")
  } else {
    survey_nm <- sheet_idx(sheet)
    choices_nm <- sheet_idx(paste0(sheet, "_options")) %||% sheet_idx("choices")
    settings_nm <- sheet_idx(paste0(sheet, "_settings")) %||% sheet_idx("settings")
  }
  if (is.null(survey_nm)) {
    target <- if (is.null(sheet)) "survey" else sheet
    stop(sprintf("ODK XLSForm must contain a '%s' sheet.", target), call. = FALSE)
  }
  survey <- tibble::as_tibble(readxl::read_excel(path, sheet = survey_nm, col_types = "text"))
  if (!"type" %in% names(survey)) {
    stop(sprintf("ODK XLSForm '%s' sheet must contain a 'type' column.", survey_nm), call. = FALSE)
  }

  choices <- if (!is.null(choices_nm)) {
    tibble::as_tibble(readxl::read_excel(path, sheet = choices_nm, col_types = "text"))
  } else {
    tibble::tibble(list_name = character(), name = character(), label = character())
  }

  settings <- if (!is.null(settings_nm)) {
    s_df <- readxl::read_excel(path, sheet = settings_nm, col_types = "text")
    if (nrow(s_df) > 0L) as.list(s_df[1L, , drop = FALSE]) else list()
  } else {
    list()
  }

  # Drop completely empty rows
  survey <- survey[!is_blank(survey$type), , drop = FALSE]

  # Identify multilingual label/hint headers
  sv_lbl_map <- parse_odk_lang_cols(names(survey), "label")
  ch_lbl_map <- parse_odk_lang_cols(names(choices), "label")
  sv_hint_map <- parse_odk_lang_cols(names(survey), "hint")
  all_langs <- unique(c(names(sv_lbl_map$langs), names(ch_lbl_map$langs)))

  # Build lookup of choices by list_name, preserving any extra columns
  ch_list_col <- if ("list_name" %in% names(choices)) {
    "list_name"
  } else if ("list name" %in% names(choices)) {
    "list name"
  } else {
    NULL
  }
  known_ch_cols <- unique(stats::na.omit(c(
    ch_list_col, "name",
    ch_lbl_map$primary, unlist(ch_lbl_map$langs, use.names = FALSE)
  )))
  extra_ch_cols <- setdiff(names(choices), known_ch_cols)

  choices_by_list <- list()
  if (!is.null(ch_list_col) && nrow(choices) > 0L && "name" %in% names(choices)) {
    choices <- choices[!is_blank(choices[[ch_list_col]]) & !is_blank(choices$name), , drop = FALSE]
    ch_lists <- split(choices, choices[[ch_list_col]])
    for (ln in names(ch_lists)) {
      sub_ch <- ch_lists[[ln]]
      codes <- as.character(sub_ch$name)
      prim_lbl <- if (!is.null(ch_lbl_map$primary)) {
        as.character(sub_ch[[ch_lbl_map$primary]])
      } else if (length(ch_lbl_map$langs) > 0L) {
        as.character(sub_ch[[ch_lbl_map$langs[[1L]]]])
      } else {
        codes
      }
      opt_cols <- list(
        option_code = codes,
        option_label = ifelse(is.na(prim_lbl), codes, prim_lbl)
      )
      for (lg in all_langs) {
        hdr <- ch_lbl_map$langs[[lg]]
        opt_cols[[paste0("option_label_", lg)]] <- if (!is.null(hdr) && hdr %in% names(sub_ch)) {
          as.character(sub_ch[[hdr]])
        } else {
          rep(NA_character_, nrow(sub_ch))
        }
      }
      opt_cols$option_order <- seq_len(nrow(sub_ch))
      opt_cols$is_missing <- rep(FALSE, nrow(sub_ch))
      for (ec in extra_ch_cols) {
        opt_cols[[ec]] <- as.character(sub_ch[[ec]])
      }
      choices_by_list[[ln]] <- tibble::as_tibble(opt_cols)
    }
  }

  # Exclude whichever hint column feeds `description` from extra_sv_cols
  primary_hint_col <- if (!is.null(sv_hint_map$primary)) {
    sv_hint_map$primary
  } else if (length(sv_hint_map$langs) > 0L) {
    sv_hint_map$langs[[1L]]
  } else {
    NULL
  }
  known_sv_cols <- c(
    "type", "name", "required", "relevant",
    "constraint", "constraint_message",
    sv_lbl_map$primary, unlist(sv_lbl_map$langs, use.names = FALSE),
    primary_hint_col
  )
  extra_sv_cols <- setdiff(names(survey), unique(stats::na.omit(known_sv_cols)))

  # Build single-pass variable rename map before walking survey rows
  name_map <- NULL
  if (clean && "name" %in% names(survey)) {
    non_struct <- !tolower(trimws(as.character(survey$type))) %in%
      c("begin_group", "begin group", "end_group", "end group",
        "begin_repeat", "begin repeat", "end_repeat", "end repeat")
    raw_var_nms <- unique(stats::na.omit(as.character(survey$name[non_struct])))
    cleaned_nms <- make.unique(clean_snake(raw_var_nms), sep = "_")
    name_map <- stats::setNames(cleaned_nms, raw_var_nms)
  }

  # Walk survey rows with per-table group stacks
  group_stacks <- list(main = character())
  table_stack <- "main"
  group_meta <- list()
  repeat_meta <- list()
  rel_rows <- list()
  var_rows <- list()
  first_var_by_table <- list()

  extract_row_extras <- function(i) {
    ex <- list()
    for (ec in extra_sv_cols) {
      val <- as.character(survey[[ec]][i])
      if (!is.na(val) && nzchar(val)) {
        ex[[ec]] <- if (!is.null(name_map)) apply_xpath_name_map(val, name_map) else val
      }
    }
    ex
  }

  for (i in seq_len(nrow(survey))) {
    raw_type <- trimws(as.character(survey$type[i]))
    low_type <- tolower(raw_type)
    nm <- if ("name" %in% names(survey)) as.character(survey$name[i]) else NA_character_
    cur_tbl <- table_stack[length(table_stack)]

    if (low_type %in% c("begin_group", "begin group")) {
      g_nm <- if (!is_blank(nm)) nm else paste0("group_", i)
      g_stk <- c(group_stacks[[cur_tbl]] %||% character(), g_nm)
      group_stacks[[cur_tbl]] <- g_stk
      g_path <- paste(g_stk, collapse = "/")
      g_key <- paste0(cur_tbl, "\x1f", g_path)
      g_entry <- list(table = cur_tbl, path = g_path, name = g_nm, ext = extract_row_extras(i))
      if (!is.null(sv_lbl_map$primary)) g_entry[["label"]] <- as.character(survey[[sv_lbl_map$primary]][i])
      if ("relevant" %in% names(survey)) {
        g_rel <- as.character(survey$relevant[i])
        g_entry[["relevant"]] <- if (!is.null(name_map)) apply_xpath_name_map(g_rel, name_map) else g_rel
      }
      for (lg in names(sv_lbl_map$langs)) {
        g_entry[[paste0("label_", lg)]] <- as.character(survey[[sv_lbl_map$langs[[lg]]]][i])
      }
      group_meta[[g_key]] <- g_entry
      next
    }
    if (low_type %in% c("end_group", "end group")) {
      g_stk <- group_stacks[[cur_tbl]] %||% character()
      if (length(g_stk) > 0L) group_stacks[[cur_tbl]] <- g_stk[-length(g_stk)]
      next
    }
    if (low_type %in% c("begin_repeat", "begin repeat")) {
      parent_tbl <- cur_tbl
      r_nm <- if (!is_blank(nm)) nm else paste0("repeat_", i)
      table_stack <- c(table_stack, r_nm)
      group_stacks[[r_nm]] <- character()
      r_entry <- list(table = r_nm, parent_table = parent_tbl, ext = extract_row_extras(i))
      if (!is.null(sv_lbl_map$primary)) r_entry[["label"]] <- as.character(survey[[sv_lbl_map$primary]][i])
      if ("relevant" %in% names(survey)) {
        r_rel <- as.character(survey$relevant[i])
        r_entry[["relevant"]] <- if (!is.null(name_map)) apply_xpath_name_map(r_rel, name_map) else r_rel
      }
      for (lg in names(sv_lbl_map$langs)) {
        r_entry[[paste0("label_", lg)]] <- as.character(survey[[sv_lbl_map$langs[[lg]]]][i])
      }
      repeat_meta[[r_nm]] <- r_entry
      pk <- first_var_by_table[[parent_tbl]] %||% "id"
      rel_rows[[length(rel_rows) + 1L]] <- tibble::tibble(
        parent_table = parent_tbl,
        parent_key = pk,
        child_table = r_nm,
        child_key = paste0(parent_tbl, "_", pk)
      )
      next
    }
    if (low_type %in% c("end_repeat", "end repeat")) {
      if (length(table_stack) > 1L) table_stack <- table_stack[-length(table_stack)]
      next
    }

    if (is_blank(nm)) next
    var_name <- if (!is.null(name_map) && nm %in% names(name_map)) unname(name_map[[nm]]) else nm
    if (is.null(first_var_by_table[[cur_tbl]])) {
      first_var_by_table[[cur_tbl]] <- var_name
    }

    # Map ODK type -> canonical type + choice_list (preserving or_other / non-core types in ext)
    ext_i <- list()
    choice_list <- NA_character_
    canon_type <- "text"
    if (grepl("^select_one\\s+", low_type)) {
      canon_type <- "select_one"
      toks <- strsplit(trimws(sub("^select_one\\s+", "", raw_type, ignore.case = TRUE)), "\\s+")[[1L]]
      choice_list <- toks[1L]
      if (length(toks) > 1L) ext_i$odk_type <- raw_type
    } else if (grepl("^select_multiple\\s+", low_type)) {
      canon_type <- "select_multiple"
      toks <- strsplit(trimws(sub("^select_multiple\\s+", "", raw_type, ignore.case = TRUE)), "\\s+")[[1L]]
      choice_list <- toks[1L]
      if (length(toks) > 1L) ext_i$odk_type <- raw_type
    } else if (low_type %in% c("integer", "decimal", "date", "datetime", "geopoint", "text")) {
      canon_type <- low_type
    } else {
      canon_type <- "text"
      ext_i$odk_type <- raw_type
    }

    prim_lbl <- if (!is.null(sv_lbl_map$primary)) {
      as.character(survey[[sv_lbl_map$primary]][i])
    } else if (length(sv_lbl_map$langs) > 0L) {
      as.character(survey[[sv_lbl_map$langs[[1L]]]][i])
    } else {
      var_name
    }

    desc <- if (!is.null(primary_hint_col)) as.character(survey[[primary_hint_col]][i]) else NA_character_

    # Required (preserve conditional required expressions in ext$raw_required, mapped when clean=TRUE)
    req_val <- NA
    if ("required" %in% names(survey)) {
      raw_req <- as.character(survey$required[i])
      req_val <- parse_logical_col(raw_req)
      if (is.na(req_val) && !is_blank(raw_req)) {
        ext_i$raw_required <- if (!is.null(name_map)) apply_xpath_name_map(raw_req, name_map) else raw_req
      }
    }

    # Constraint & bounds (pass var_name to resolve `.` self-references)
    raw_constraint <- if ("constraint" %in% names(survey)) as.character(survey$constraint[i]) else NA_character_
    b <- odk_parse_bounds(raw_constraint, type = canon_type)
    canon_constraint <- NA_character_
    if (!is.na(b$remainder)) {
      rem_mapped <- if (!is.null(name_map)) apply_xpath_name_map(b$remainder, name_map) else b$remainder
      tr_c <- expr_from_odk(rem_mapped, var_name = var_name)
      if (tr_c$ok) {
        canon_constraint <- tr_c$expr
      } else {
        ext_i$raw_constraint <- rem_mapped
      }
    }

    # Skip / relevant logic
    raw_relevant <- if ("relevant" %in% names(survey)) as.character(survey$relevant[i]) else NA_character_
    canon_relevant <- NA_character_
    if (!is_blank(raw_relevant)) {
      rel_mapped <- if (!is.null(name_map)) apply_xpath_name_map(raw_relevant, name_map) else raw_relevant
      tr_r <- expr_from_odk(rel_mapped, var_name = var_name)
      if (tr_r$ok) {
        canon_relevant <- tr_r$expr
      } else {
        ext_i$raw_relevant <- rel_mapped
      }
    }

    # Preserve extra ODK columns (and extra hint::<lang>) in ext
    row_extras <- extract_row_extras(i)
    for (ec in names(row_extras)) ext_i[[ec]] <- row_extras[[ec]]

    opts_i <- if (!is.na(choice_list) && choice_list %in% names(choices_by_list)) {
      choices_by_list[[choice_list]]
    } else {
      empty_options(all_langs)
    }

    g_stk <- group_stacks[[cur_tbl]] %||% character()
    row <- list(
      table = cur_tbl,
      name = var_name,
      type = canon_type,
      label = prim_lbl
    )
    for (lg in all_langs) {
      hdr <- sv_lbl_map$langs[[lg]]
      row[[paste0("label_", lg)]] <- if (!is.null(hdr) && hdr %in% names(survey)) {
        as.character(survey[[hdr]][i])
      } else {
        NA_character_
      }
    }
    row$choice_list <- choice_list
    row$options <- list(opts_i)
    row$description <- desc
    row$units <- NA_character_
    row$required <- req_val
    row$unique <- NA
    row$min <- b$min
    row$max <- b$max
    row$constraint <- canon_constraint
    row$constraint_message <- if ("constraint_message" %in% names(survey)) as.character(survey$constraint_message[i]) else NA_character_
    row$relevant <- canon_relevant
    row$group <- if (length(g_stk) > 0L) paste(g_stk, collapse = "/") else NA_character_
    row$ext <- list(ext_i)

    var_rows[[length(var_rows) + 1L]] <- tibble::as_tibble(row)
  }

  out_df <- if (length(var_rows) > 0L) dplyr::bind_rows(var_rows) else tibble::tibble()
  relationships <- if (length(rel_rows) > 0L) {
    all_rels <- dplyr::bind_rows(rel_rows)
    if (nrow(out_df) > 0L && "table" %in% names(out_df)) {
      keep_t <- unique(out_df$table)
      all_rels <- all_rels[all_rels$parent_table %in% keep_t & all_rels$child_table %in% keep_t, , drop = FALSE]
    } else {
      all_rels[0L, , drop = FALSE]
    }
    all_rels
  } else {
    tibble::tibble(
      parent_table = character(), parent_key = character(),
      child_table = character(), child_key = character()
    )
  }

  meta <- list(
    title = if (!is.null(settings[["form_title"]])) as.character(settings[["form_title"]][1L]) else NA_character_,
    id = if (!is.null(settings[["form_id"]])) as.character(settings[["form_id"]][1L]) else NA_character_,
    version = if (!is.null(settings[["version"]])) as.character(settings[["version"]][1L]) else NA_character_,
    source_format = "odk",
    languages = all_langs,
    settings = settings,
    relationships = relationships,
    odk_label_cols = list(survey = sv_lbl_map, choices = ch_lbl_map),
    odk_groups = group_meta,
    odk_repeats = repeat_meta
  )

  new_wireframe_dict(out_df, meta = meta)
}

write_dict_odk <- function(dict, path, form_title = NULL, form_id = NULL) {
  require_pkg("writexl", "to write ODK XLSForm dictionaries")
  meta <- dict_meta(dict)
  langs <- detect_dict_langs(dict)

  # Split & disambiguate choice lists FIRST so survey and choices always match
  sp <- as_split(dict)
  disambig_lists <- sp$variables$choice_list
  ch <- sp$choices

  sv_lbl_map <- meta$odk_label_cols$survey %||% list()
  ch_lbl_map <- meta$odk_label_cols$choices %||% list()

  sv_lbl_hdr <- function(lg) sv_lbl_map$langs[[lg]] %||% paste0("label::", lg)
  ch_lbl_hdr <- function(lg) ch_lbl_map$langs[[lg]] %||% paste0("label::", lg)

  primary_distinct <- function(prim, df_obj, lang_prefix) {
    if (is.null(prim) || !any(!is.na(prim))) return(FALSE)
    if (length(langs) == 0L) return(TRUE)
    for (lg in langs) {
      cn <- paste0(lang_prefix, lg)
      if (cn %in% names(df_obj) && identical(as.character(prim), as.character(df_obj[[cn]]))) {
        return(FALSE)
      }
    }
    TRUE
  }
  has_primary_lbl <- !is.null(sv_lbl_map$primary) || length(langs) == 0L ||
    primary_distinct(dict$label, dict, "label_")

  group_meta <- meta$odk_groups %||% list()
  repeat_meta <- meta$odk_repeats %||% list()

  # Union extra ext keys across variables, groups, AND repeats
  reserved_ext <- c(
    "raw_relevant", "raw_constraint", "raw_required", "odk_type",
    "type", "name", "label", "hint", "required", "relevant",
    "constraint", "constraint_message",
    vapply(langs, sv_lbl_hdr, character(1))
  )
  var_ext_keys <- unlist(lapply(dict$ext, function(e) setdiff(names(e), reserved_ext)))
  grp_ext_keys <- unlist(lapply(group_meta, function(gm) setdiff(names(gm[["ext"]] %||% list()), reserved_ext)))
  rep_ext_keys <- unlist(lapply(repeat_meta, function(rm) setdiff(names(rm[["ext"]] %||% list()), reserved_ext)))
  extra_ext_keys <- unique(c(var_ext_keys, grp_ext_keys, rep_ext_keys))

  make_blank_row <- function() {
    r <- list(type = NA_character_, name = NA_character_)
    if (has_primary_lbl) r$label <- NA_character_
    for (lg in langs) r[[sv_lbl_hdr(lg)]] <- NA_character_
    r$hint <- NA_character_
    r$required <- NA_character_
    r$relevant <- NA_character_
    r$constraint <- NA_character_
    r$constraint_message <- NA_character_
    for (ek in extra_ext_keys) r[[ek]] <- NA_character_
    r
  }

  repeat_chain <- function(tbl_nm) {
    if (tbl_nm == "main") return("main")
    chain <- tbl_nm
    cur <- tbl_nm
    seen <- cur
    while (!is.null(repeat_meta[[cur]]) && !is.null(repeat_meta[[cur]][["parent_table"]])) {
      par <- repeat_meta[[cur]][["parent_table"]]
      if (par %in% seen) break
      chain <- c(par, chain)
      seen <- c(seen, par)
      if (par == "main") break
      cur <- par
    }
    if (chain[1L] != "main") chain <- c("main", chain)
    chain
  }

  lookup_group_meta <- function(tbl_nm, gp) {
    group_meta[[paste0(tbl_nm, "\x1f", gp)]] %||% group_meta[[gp]]
  }

  survey_rows <- list()
  cur_groups <- character()
  cur_tables <- "main"

  emit_row <- function(r) {
    survey_rows[[length(survey_rows) + 1L]] <<- tibble::as_tibble(r)
  }

  close_groups_to <- function(target_groups) {
    common <- 0L
    lim <- min(length(cur_groups), length(target_groups))
    while (common < lim && cur_groups[common + 1L] == target_groups[common + 1L]) {
      common <- common + 1L
    }
    while (length(cur_groups) > common) {
      r <- make_blank_row()
      r$type <- "end_group"
      emit_row(r)
      cur_groups <<- cur_groups[-length(cur_groups)]
    }
    common
  }

  close_repeats_to <- function(target_tbl) {
    target_chain <- repeat_chain(target_tbl)
    if (identical(cur_tables, target_chain)) return(invisible(NULL))
    close_groups_to(character())
    common <- 0L
    lim <- min(length(cur_tables), length(target_chain))
    while (common < lim && cur_tables[common + 1L] == target_chain[common + 1L]) {
      common <- common + 1L
    }
    while (length(cur_tables) > common) {
      r <- make_blank_row()
      r$type <- "end_repeat"
      emit_row(r)
      cur_tables <<- cur_tables[-length(cur_tables)]
    }
    if (length(target_chain) > common) {
      for (k in seq.int(common + 1L, length(target_chain))) {
        r_nm <- target_chain[k]
        r <- make_blank_row()
        r$type <- "begin_repeat"
        r$name <- r_nm
        rmeta <- repeat_meta[[r_nm]]
        if (!is.null(rmeta)) {
          if (has_primary_lbl && !is.null(rmeta[["label"]])) r$label <- rmeta[["label"]]
          if (!is.null(rmeta[["relevant"]])) r$relevant <- rmeta[["relevant"]]
          for (lg in langs) {
            lv <- rmeta[[paste0("label_", lg)]]
            if (!is.null(lv)) r[[sv_lbl_hdr(lg)]] <- lv
          }
          if (is.list(rmeta[["ext"]])) {
            for (ek in intersect(names(rmeta[["ext"]]), extra_ext_keys)) {
              ev <- rmeta[["ext"]][[ek]]
              if (length(ev) == 1L) r[[ek]] <- as.character(ev)
            }
          }
        }
        emit_row(r)
        cur_tables <<- c(cur_tables, r_nm)
      }
    }
  }

  for (i in seq_len(nrow(dict))) {
    tbl_i <- dict$table[i]
    close_repeats_to(tbl_i)

    grp_str <- dict$group[i]
    target_groups <- if (is.na(grp_str) || !nzchar(trimws(grp_str))) {
      character()
    } else {
      strsplit(grp_str, "/", fixed = TRUE)[[1L]]
    }
    common <- close_groups_to(target_groups)
    if (length(target_groups) > common) {
      for (k in seq.int(common + 1L, length(target_groups))) {
        cur_groups <- c(cur_groups, target_groups[k])
        gp <- paste(cur_groups, collapse = "/")
        r <- make_blank_row()
        r$type <- "begin_group"
        r$name <- target_groups[k]
        gmeta <- lookup_group_meta(tbl_i, gp)
        if (!is.null(gmeta)) {
          if (has_primary_lbl && !is.null(gmeta[["label"]])) r$label <- gmeta[["label"]]
          if (!is.null(gmeta[["relevant"]])) r$relevant <- gmeta[["relevant"]]
          for (lg in langs) {
            lv <- gmeta[[paste0("label_", lg)]]
            if (!is.null(lv)) r[[sv_lbl_hdr(lg)]] <- lv
          }
          if (is.list(gmeta[["ext"]])) {
            for (ek in intersect(names(gmeta[["ext"]]), extra_ext_keys)) {
              ev <- gmeta[["ext"]][[ek]]
              if (length(ev) == 1L) r[[ek]] <- as.character(ev)
            }
          }
        }
        emit_row(r)
      }
    }

    ext_i <- dict$ext[[i]] %||% list()
    t_i <- dict$type[i]
    cl_i <- disambig_lists[i]
    odk_type <- if (!is.null(ext_i[["odk_type"]])) {
      ext_i[["odk_type"]]
    } else if (t_i %in% c("select_one", "select_multiple")) {
      ln <- if (!is.na(cl_i) && nzchar(cl_i)) cl_i else dict$name[i]
      paste(t_i, ln)
    } else if (t_i == "datetime") {
      "dateTime"
    } else if (t_i == "boolean") {
      "select_one yes_no"
    } else {
      t_i
    }

    # Canonical non-NA columns always win over stale ext$raw_* on export
    odk_constraint <- odk_format_bounds(
      min_val = dict$min[i],
      max_val = dict$max[i],
      type = t_i,
      constraint = dict$constraint[i],
      raw_constraint = ext_i[["raw_constraint"]] %||% NA_character_
    )

    odk_relevant <- if (!is.na(dict$relevant[i]) && nzchar(trimws(dict$relevant[i]))) {
      expr_to_odk(dict$relevant[i])
    } else if (!is.null(ext_i[["raw_relevant"]]) && !is.na(ext_i[["raw_relevant"]])) {
      ext_i[["raw_relevant"]]
    } else {
      NA_character_
    }

    odk_required <- if (!is.na(dict$required[i])) {
      if (dict$required[i]) "yes" else "no"
    } else if (!is.null(ext_i[["raw_required"]]) && !is.na(ext_i[["raw_required"]])) {
      ext_i[["raw_required"]]
    } else {
      NA_character_
    }

    r <- make_blank_row()
    r$type <- odk_type
    r$name <- dict$name[i]
    if (has_primary_lbl) r$label <- dict$label[i]
    for (lg in langs) {
      col_nm <- paste0("label_", lg)
      if (col_nm %in% names(dict)) r[[sv_lbl_hdr(lg)]] <- dict[[col_nm]][i]
    }
    r$hint <- dict$description[i]
    r$required <- odk_required
    r$relevant <- odk_relevant
    r$constraint <- odk_constraint
    r$constraint_message <- dict$constraint_message[i]
    for (ek in extra_ext_keys) {
      ev <- ext_i[[ek]]
      if (!is.null(ev) && length(ev) == 1L) r[[ek]] <- as.character(ev)
    }
    emit_row(r)
  }

  close_groups_to(character())
  while (length(cur_tables) > 1L) {
    r <- make_blank_row()
    r$type <- "end_repeat"
    emit_row(r)
    cur_tables <- cur_tables[-length(cur_tables)]
  }

  survey_df <- if (length(survey_rows) > 0L) {
    dplyr::bind_rows(survey_rows)
  } else {
    tibble::as_tibble(make_blank_row())[0L, , drop = FALSE]
  }

  # Build choices sheet preserving any extra choice columns
  if (any(dict$type == "boolean") && !"yes_no" %in% ch$choice_list) {
    yn_cols <- list(
      choice_list = c("yes_no", "yes_no"),
      option_code = c("yes", "no"),
      option_label = c("Yes", "No")
    )
    for (lg in langs) yn_cols[[paste0("option_label_", lg)]] <- c(NA_character_, NA_character_)
    yn_cols$option_order <- 1:2
    yn_cols$is_missing <- c(FALSE, FALSE)
    ch <- dplyr::bind_rows(ch, tibble::as_tibble(yn_cols))
  }

  std_ch_cols <- c(
    "choice_list", "option_code", "option_label",
    if (length(langs) > 0L) paste0("option_label_", langs) else character(),
    "option_order", "is_missing"
  )
  extra_ch_write <- setdiff(names(ch), std_ch_cols)

  choices_list <- list(list_name = ch$choice_list, name = ch$option_code)
  if (!is.null(ch_lbl_map$primary) || length(langs) == 0L ||
      primary_distinct(ch$option_label, ch, "option_label_")) {
    choices_list$label <- ch$option_label
  }
  for (lg in langs) {
    col_nm <- paste0("option_label_", lg)
    choices_list[[ch_lbl_hdr(lg)]] <- if (col_nm %in% names(ch)) ch[[col_nm]] else rep(NA_character_, nrow(ch))
  }
  for (ec in extra_ch_write) {
    choices_list[[ec]] <- ch[[ec]]
  }
  choices_df <- tibble::as_tibble(choices_list)

  # Build settings sheet (filter NULL entries safely)
  s <- Filter(Negate(is.null), meta$settings %||% list())
  ft <- form_title %||% (if (!is.null(meta[["title"]]) && !is.na(meta[["title"]])) meta[["title"]] else "wireframe dictionary")
  fi <- form_id %||% (if (!is.null(meta[["id"]]) && !is.na(meta[["id"]])) meta[["id"]] else clean_snake(ft))
  ver <- if (!is.null(meta[["version"]]) && !is.na(meta[["version"]])) meta[["version"]] else format(Sys.Date(), "%Y%m%d")
  s$form_title <- ft
  s$form_id <- fi
  s$version <- ver
  settings_df <- tibble::as_tibble(lapply(s, function(v) as.character(v[1L])))

  writexl::write_xlsx(
    list(survey = survey_df, choices = choices_df, settings = settings_df),
    path = path
  )
  invisible(path)
}
