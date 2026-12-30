# Adapter for 18-column REDCap data dictionaries (CSV and XLSX)

REDCAP_HEADERS <- c(
  "Variable / Field Name",
  "Form Name",
  "Section Header",
  "Field Type",
  "Field Label",
  "Choices, Calculations, OR Slider Labels",
  "Field Note",
  "Text Validation Type OR Show Slider Number",
  "Text Validation Min",
  "Text Validation Max",
  "Identifier?",
  "Branching Logic (Show field only if...)",
  "Required Field?",
  "Custom Alignment",
  "Question Number (surveys only)",
  "Matrix Group Name",
  "Matrix Ranking?",
  "Field Annotation"
)

redcap_type_from_raw <- function(field_type, validation = NA_character_) {
  ft <- tolower(trimws(as.character(field_type %||% "")))
  vt <- tolower(trimws(as.character(validation %||% "")))
  if (is.na(ft)) ft <- ""
  if (is.na(vt)) vt <- ""
  if (ft %in% c("radio", "dropdown", "yesno", "truefalse")) return("select_one")
  if (ft == "checkbox") return("select_multiple")
  if (ft == "slider") return("integer")
  if (ft == "text") {
    if (vt %in% c("integer")) return("integer")
    if (grepl("^number(_|$)", vt)) return("decimal")
    if (grepl("^date_", vt) || vt == "date") return("date")
    if (grepl("^datetime_", vt) || vt == "datetime") return("datetime")
    return("text")
  }
  "text"
}

redcap_type_to_raw <- function(tp, ext = list()) {
  ft_orig <- ext$redcap_field_type
  vt_orig <- ext$redcap_validation
  if (!is.null(ft_orig) && !is.na(ft_orig) && nzchar(trimws(ft_orig))) {
    if (identical(redcap_type_from_raw(ft_orig, vt_orig), tp)) {
      return(list(field_type = as.character(ft_orig), validation = if (is.null(vt_orig) || is.na(vt_orig)) NA_character_ else as.character(vt_orig)))
    }
  }
  switch(tp,
    select_one = list(field_type = "radio", validation = NA_character_),
    select_multiple = list(field_type = "checkbox", validation = NA_character_),
    integer = list(field_type = "text", validation = "integer"),
    decimal = list(field_type = "text", validation = "number"),
    date = list(field_type = "text", validation = "date_ymd"),
    datetime = list(field_type = "text", validation = "datetime_ymd"),
    boolean = list(field_type = "yesno", validation = NA_character_),
    list(field_type = "text", validation = NA_character_)
  )
}

redcap_parse_choices <- function(raw_str, field_type = "") {
  ft <- tolower(trimws(as.character(field_type %||% "")))
  if (is_blank(raw_str)) {
    if (ft == "yesno") {
      return(tibble::tibble(
        option_code = c("1", "0"),
        option_label = c("Yes", "No"),
        option_order = c(1L, 2L),
        is_missing = c(FALSE, FALSE)
      ))
    }
    if (ft == "truefalse") {
      return(tibble::tibble(
        option_code = c("1", "0"),
        option_label = c("True", "False"),
        option_order = c(1L, 2L),
        is_missing = c(FALSE, FALSE)
      ))
    }
    return(empty_options())
  }
  parts <- trimws(strsplit(as.character(raw_str), "|", fixed = TRUE)[[1L]])
  parts <- parts[nzchar(parts)]
  if (length(parts) == 0L) return(empty_options())

  codes <- character(length(parts))
  lbls <- character(length(parts))
  for (k in seq_along(parts)) {
    p <- parts[k]
    comma_pos <- regexpr(",", p, fixed = TRUE)[1L]
    if (comma_pos > 0L) {
      codes[k] <- trimws(substr(p, 1L, comma_pos - 1L))
      lbls[k] <- trimws(substr(p, comma_pos + 1L, nchar(p)))
    } else {
      codes[k] <- trimws(p)
      lbls[k] <- trimws(p)
    }
  }
  keep_c <- !is_blank(codes) & !duplicated(codes)
  codes <- codes[keep_c]
  lbls <- lbls[keep_c]
  if (length(codes) == 0L) return(empty_options())
  tibble::tibble(
    option_code = codes,
    option_label = lbls,
    option_order = seq_along(codes),
    is_missing = rep(FALSE, length(codes))
  )
}

redcap_format_choices <- function(opt_df, field_type = "", raw_choices = NULL) {
  ft <- tolower(trimws(as.character(field_type %||% "")))
  if (is.na(ft)) ft <- ""
  if (ft %in% c("calc", "sql", "slider")) {
    if (!is.null(raw_choices) && !is.na(raw_choices) && nzchar(trimws(raw_choices))) {
      return(as.character(raw_choices))
    }
    return(NA_character_)
  }
  if (ft %in% c("yesno", "truefalse")) {
    return(NA_character_)
  }
  if (!is.data.frame(opt_df) || nrow(opt_df) == 0L) {
    return(NA_character_)
  }
  paste(sprintf("%s, %s", opt_df$option_code, opt_df$option_label), collapse = " | ")
}

redcap_normalise_bound <- function(val, type, validation = NA_character_) {
  if (is.null(val) || length(val) != 1L || is.na(val) || !nzchar(trimws(as.character(val)))) {
    return(list(bound = NA_character_, raw = NA_character_))
  }
  s <- trimws(as.character(val))
  vt <- tolower(trimws(as.character(validation %||% "")))
  if (is.na(vt)) vt <- ""

  if (type %in% c("integer", "decimal")) {
    cand <- if (grepl("comma_decimal", vt)) sub(",", ".", s, fixed = TRUE) else s
    if (!is.null(parse_bound_value(cand, type))) {
      return(list(bound = cand, raw = if (identical(cand, s)) NA_character_ else s))
    }
    return(list(bound = NA_character_, raw = s))
  }
  if (type == "date") {
    if (grepl("^\\d{4}-\\d{2}-\\d{2}$", s) && !is.null(parse_bound_value(s, "date"))) {
      return(list(bound = s, raw = NA_character_))
    }
    fmt_in <- if (grepl("date_dmy", vt)) "%d-%m-%Y" else if (grepl("date_mdy", vt)) "%m-%d-%Y" else NA_character_
    if (!is.na(fmt_in)) {
      d <- tryCatch(suppressWarnings(as.Date(s, format = fmt_in)), error = function(e) as.Date(NA))
      if (length(d) == 1L && !is.na(d)) {
        return(list(bound = format(d, "%Y-%m-%d"), raw = s))
      }
    }
    return(list(bound = NA_character_, raw = s))
  }
  if (type == "datetime") {
    if (grepl("^\\d{4}-\\d{2}-\\d{2}[T ]\\d{2}:\\d{2}", s) && !is.null(parse_bound_value(s, "datetime"))) {
      return(list(bound = s, raw = NA_character_))
    }
    return(list(bound = NA_character_, raw = s))
  }
  list(bound = NA_character_, raw = s)
}

read_dict_redcap <- function(path, sheet = 1L, clean = FALSE) {
  ext_file <- tolower(tools::file_ext(path))
  raw <- if (ext_file %in% c("xlsx", "xls")) {
    require_pkg("readxl", "to read REDCap Excel data dictionaries")
    as.data.frame(readxl::read_excel(path, sheet = sheet, col_types = "text"), stringsAsFactors = FALSE)
  } else {
    utils::read.csv(
      path,
      colClasses = "character",
      na.strings = "",
      stringsAsFactors = FALSE,
      check.names = FALSE,
      fileEncoding = "UTF-8-BOM"
    )
  }

  col_map <- stats::setNames(names(raw), tolower(trimws(names(raw))))
  get_col <- function(hdr) {
    key <- tolower(hdr)
    if (key %in% names(col_map)) {
      v <- as.character(raw[[col_map[[key]]]])
      v[is_blank(v)] <- NA_character_
      v
    } else {
      rep(NA_character_, nrow(raw))
    }
  }

  v_name_raw <- get_col(REDCAP_HEADERS[1L])
  if (all(is.na(v_name_raw))) {
    stop("REDCap dictionary is missing required column 'Variable / Field Name'.", call. = FALSE)
  }
  keep <- !is.na(v_name_raw)
  raw <- raw[keep, , drop = FALSE]
  v_name_raw <- v_name_raw[keep]

  v_form <- get_col(REDCAP_HEADERS[2L])
  v_sec <- get_col(REDCAP_HEADERS[3L])
  v_ft <- get_col(REDCAP_HEADERS[4L])
  v_lbl <- get_col(REDCAP_HEADERS[5L])
  v_ch <- get_col(REDCAP_HEADERS[6L])
  v_note <- get_col(REDCAP_HEADERS[7L])
  v_val <- get_col(REDCAP_HEADERS[8L])
  v_min <- get_col(REDCAP_HEADERS[9L])
  v_max <- get_col(REDCAP_HEADERS[10L])
  v_id <- get_col(REDCAP_HEADERS[11L])
  v_branch <- get_col(REDCAP_HEADERS[12L])
  v_req <- get_col(REDCAP_HEADERS[13L])
  v_align <- get_col(REDCAP_HEADERS[14L])
  v_qnum <- get_col(REDCAP_HEADERS[15L])
  v_mat_grp <- get_col(REDCAP_HEADERS[16L])
  v_mat_rnk <- get_col(REDCAP_HEADERS[17L])
  v_annot <- get_col(REDCAP_HEADERS[18L])

  # REDCap instruments share a single record table; store Form Name in ext & group
  # so cross-form branching logic evaluates cleanly in gen_data().
  v_tbl <- rep("main", length(v_name_raw))
  v_name <- if (clean) {
    make.unique(clean_snake(v_name_raw), sep = "_")
  } else {
    make.unique(trimws(v_name_raw), sep = "_")
  }
  name_map <- stats::setNames(v_name, trimws(v_name_raw))

  extra_cols <- setdiff(names(raw), unname(col_map[tolower(REDCAP_HEADERS)]))
  n <- nrow(raw)
  types <- character(n)
  choice_lists <- rep(NA_character_, n)
  opt_list <- vector("list", n)
  mins_norm <- rep(NA_character_, n)
  maxs_norm <- rep(NA_character_, n)
  relevants <- rep(NA_character_, n)
  groups <- rep(NA_character_, n)
  ext_list <- vector("list", n)

  for (i in seq_len(n)) {
    types[i] <- redcap_type_from_raw(v_ft[i], v_val[i])
    opt_df <- if (types[i] %in% c("select_one", "select_multiple")) {
      redcap_parse_choices(v_ch[i], v_ft[i])
    } else {
      empty_options()
    }
    opt_list[[i]] <- opt_df
    if (nrow(opt_df) > 0L) choice_lists[i] <- v_name[i]

    ext_i <- list()
    if (!is.na(v_form[i])) ext_i$redcap_form_name <- trimws(v_form[i])
    if (!is.na(v_ft[i])) ext_i$redcap_field_type <- v_ft[i]
    if (!is.na(v_val[i])) ext_i$redcap_validation <- v_val[i]
    if (!is.na(v_ch[i])) ext_i$redcap_choices_raw <- v_ch[i]
    if (!is.na(v_id[i])) ext_i$identifier <- v_id[i]
    if (!is.na(v_sec[i])) ext_i$redcap_section_header <- v_sec[i]
    if (!is.na(v_align[i])) ext_i$redcap_custom_alignment <- v_align[i]
    if (!is.na(v_qnum[i])) ext_i$redcap_question_number <- v_qnum[i]
    if (!is.na(v_mat_grp[i])) ext_i$redcap_matrix_group <- v_mat_grp[i]
    if (!is.na(v_mat_rnk[i])) ext_i$redcap_matrix_ranking <- v_mat_rnk[i]
    if (!is.na(v_annot[i])) ext_i$redcap_field_annotation <- v_annot[i]
    if (clean && !identical(trimws(v_name_raw[i]), v_name[i])) {
      ext_i$raw_name <- trimws(v_name_raw[i])
    }

    b_min <- redcap_normalise_bound(v_min[i], types[i], v_val[i])
    b_max <- redcap_normalise_bound(v_max[i], types[i], v_val[i])
    mins_norm[i] <- b_min$bound
    maxs_norm[i] <- b_max$bound
    if (!is.na(b_min$raw)) ext_i$redcap_min_raw <- b_min$raw
    if (!is.na(b_max$raw)) ext_i$redcap_max_raw <- b_max$raw

    groups[i] <- coalesce_chr(v_mat_grp[i], v_sec[i], v_form[i])

    if (!is.na(v_branch[i])) {
      tr <- expr_from_redcap(v_branch[i])
      if (isTRUE(tr$ok)) {
        relevants[i] <- if (clean && !is.na(tr$expr)) expr_rename_vars(tr$expr, name_map) else tr$expr
      } else {
        ext_i$raw_relevant <- v_branch[i]
      }
    }

    for (ec in extra_cols) {
      val <- raw[[ec]][i]
      if (!is.na(val) && nzchar(trimws(val))) {
        ext_i[[ec]] <- val
      }
    }
    ext_list[[i]] <- ext_i
  }

  req_log <- parse_logical_col(v_req)
  df <- tibble::tibble(
    table = v_tbl,
    name = v_name,
    type = types,
    label = ifelse(is.na(v_lbl), v_name, v_lbl),
    choice_list = choice_lists,
    options = opt_list,
    description = v_note,
    required = req_log,
    min = mins_norm,
    max = maxs_norm,
    relevant = relevants,
    group = groups,
    ext = ext_list
  )

  new_wireframe_dict(df, meta = list(source_format = "redcap"))
}

write_dict_redcap <- function(dict, path, sheet = "dictionary") {
  n <- nrow(dict)
  out_list <- vector("list", length(REDCAP_HEADERS))
  names(out_list) <- REDCAP_HEADERS
  for (h in REDCAP_HEADERS) out_list[[h]] <- rep(NA_character_, n)

  for (i in seq_len(n)) {
    ext <- dict$ext[[i]] %||% list()
    rc_tp <- redcap_type_to_raw(dict$type[i], ext)

    out_list[[1L]][i] <- dict$name[i]
    out_list[[2L]][i] <- coalesce_chr(ext$redcap_form_name, dict$table[i])
    out_list[[3L]][i] <- ext$redcap_section_header %||% NA_character_
    out_list[[4L]][i] <- rc_tp$field_type
    out_list[[5L]][i] <- dict$label[i]
    out_list[[6L]][i] <- redcap_format_choices(dict$options[[i]], rc_tp$field_type, ext$redcap_choices_raw)
    out_list[[7L]][i] <- dict$description[i]
    out_list[[8L]][i] <- rc_tp$validation
    out_list[[9L]][i] <- coalesce_chr(dict$min[i], ext$redcap_min_raw)
    out_list[[10L]][i] <- coalesce_chr(dict$max[i], ext$redcap_max_raw)
    out_list[[11L]][i] <- ext$identifier %||% NA_character_
    out_list[[12L]][i] <- if (!is.na(dict$relevant[i]) && nzchar(trimws(dict$relevant[i]))) {
      tryCatch(
        expr_to_redcap(dict$relevant[i]),
        error = function(e) {
          warning(sprintf(
            "Could not translate `relevant` for '%s' to REDCap syntax: %s",
            dict$name[i], conditionMessage(e)
          ), call. = FALSE)
          if (!is.null(ext$raw_relevant) && !is.na(ext$raw_relevant)) {
            as.character(ext$raw_relevant)
          } else {
            NA_character_
          }
        }
      )
    } else if (!is.null(ext$raw_relevant) && !is.na(ext$raw_relevant)) {
      as.character(ext$raw_relevant)
    } else {
      NA_character_
    }
    out_list[[13L]][i] <- if (isTRUE(dict$required[i])) "y" else NA_character_
    out_list[[14L]][i] <- ext$redcap_custom_alignment %||% NA_character_
    out_list[[15L]][i] <- ext$redcap_question_number %||% NA_character_
    out_list[[16L]][i] <- ext$redcap_matrix_group %||% NA_character_
    out_list[[17L]][i] <- ext$redcap_matrix_ranking %||% NA_character_
    out_list[[18L]][i] <- ext$redcap_field_annotation %||% NA_character_
  }

  out_df <- tibble::as_tibble(out_list)
  ext_file <- tolower(tools::file_ext(path))
  if (ext_file %in% c("xlsx", "xls")) {
    require_pkg("writexl", "to write REDCap Excel data dictionaries")
    sheets <- list()
    sheets[[sheet]] <- out_df
    writexl::write_xlsx(sheets, path = path)
  } else {
    utils::write.csv(out_df, file = path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  }
  invisible(path)
}
