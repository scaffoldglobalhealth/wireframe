# Generic tabular adapters: flat CSV and two-sheet XLSX (variables + choices)

renest_flat_dict <- function(df, source_format = "tabular") {
  df <- tibble::as_tibble(df)
  opt_cols <- c(
    grep("^option_", names(df), value = TRUE),
    intersect("is_missing", names(df))
  )
  var_cols <- setdiff(names(df), opt_cols)

  var_langs <- sub("^label_", "", grep("^label_.+", var_cols, value = TRUE))
  opt_langs <- sub("^option_label_", "", grep("^option_label_.+", opt_cols, value = TRUE))
  langs <- unique(c(var_langs, opt_langs))

  if (!"table" %in% names(df)) df$table <- "main"
  if (!"name" %in% names(df)) {
    stop("Tabular dictionary must contain a `name` column.", call. = FALSE)
  }

  for (lcol in intersect(c("required", "unique"), var_cols)) {
    df[[lcol]] <- parse_logical_col(df[[lcol]])
  }
  if ("is_missing" %in% opt_cols) {
    df$is_missing <- parse_logical_col(df$is_missing)
  }

  keys <- paste(df$table, df$name, sep = "\x1f")
  groups <- split(seq_len(nrow(df)), factor(keys, levels = unique(keys)))

  var_rows <- vector("list", length(groups))
  opt_list <- vector("list", length(groups))
  for (i in seq_along(groups)) {
    idx <- groups[[i]]
    var_rows[[i]] <- df[idx[1L], var_cols, drop = FALSE]
    if (length(opt_cols) > 0L) {
      sub_opt <- df[idx, opt_cols, drop = FALSE]
      keep <- if ("option_code" %in% names(sub_opt)) !is_blank(sub_opt$option_code) else rep(FALSE, nrow(sub_opt))
      sub_opt <- sub_opt[keep, , drop = FALSE]
      opt_list[[i]] <- normalise_options_df(sub_opt, langs = langs)
    } else {
      opt_list[[i]] <- empty_options(langs)
    }
  }

  out <- dplyr::bind_rows(var_rows)
  out$options <- opt_list
  new_wireframe_dict(out, meta = list(source_format = source_format, languages = langs))
}

read_tabular_csv <- function(path) {
  # colClasses = "character" preserves leading zeros ("01") and "T"/"F" codes;
  # na.strings = "" preserves legitimate "NA" codes (e.g. Namibia).
  df <- utils::read.csv(
    path,
    colClasses = "character",
    stringsAsFactors = FALSE,
    check.names = FALSE,
    na.strings = "",
    fileEncoding = "UTF-8-BOM"
  )
  renest_flat_dict(df, source_format = "tabular")
}

write_tabular_csv <- function(dict, path) {
  flat <- as_flat(dict, keep_empty = TRUE, include_ext = FALSE)
  utils::write.csv(as.data.frame(flat), file = path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  invisible(path)
}

dict_from_split_frames <- function(vars, chs, source_format = "tabular") {
  vars <- tibble::as_tibble(vars)
  chs <- tibble::as_tibble(chs)
  var_langs <- sub("^label_", "", grep("^label_.+", names(vars), value = TRUE))
  opt_langs <- sub("^option_label_", "", grep("^option_label_.+", names(chs), value = TRUE))
  langs <- unique(c(var_langs, opt_langs))

  for (lcol in intersect(c("required", "unique"), names(vars))) {
    vars[[lcol]] <- parse_logical_col(vars[[lcol]])
  }
  if ("is_missing" %in% names(chs)) {
    chs$is_missing <- parse_logical_col(chs$is_missing)
  }

  ch_map <- list()
  if (nrow(chs) > 0L && "choice_list" %in% names(chs)) {
    keep_ch <- !is_blank(chs$choice_list)
    if ("option_code" %in% names(chs)) keep_ch <- keep_ch & !is_blank(chs$option_code)
    chs <- chs[keep_ch, , drop = FALSE]
  }
  if (nrow(chs) > 0L && "choice_list" %in% names(chs)) {
    sp_ch <- split(chs, chs$choice_list)
    for (ln in names(sp_ch)) {
      sub_c <- sp_ch[[ln]][, setdiff(names(sp_ch[[ln]]), "choice_list"), drop = FALSE]
      ch_map[[ln]] <- normalise_options_df(sub_c, langs = langs)
    }
  }

  opt_list <- vector("list", nrow(vars))
  for (i in seq_len(nrow(vars))) {
    tp <- if ("type" %in% names(vars)) as.character(vars$type[i]) else NA_character_
    is_cat <- !is.na(tp) && tp %in% c("select_one", "select_multiple")
    cl <- if ("choice_list" %in% names(vars)) as.character(vars$choice_list[i]) else NA_character_
    nm <- as.character(vars$name[i])
    if (is_cat && !is.na(cl) && cl %in% names(ch_map)) {
      opt_list[[i]] <- ch_map[[cl]]
    } else if (is_cat && nm %in% names(ch_map)) {
      opt_list[[i]] <- ch_map[[nm]]
    } else {
      opt_list[[i]] <- empty_options(langs)
    }
  }
  vars$options <- opt_list
  new_wireframe_dict(vars, meta = list(source_format = source_format, languages = langs))
}

read_tabular_xlsx <- function(path) {
  require_pkg("readxl", "to read Excel dictionaries")
  sheets <- readxl::excel_sheets(path)
  s_low <- tolower(sheets)

  if (all(c("variables", "choices") %in% s_low)) {
    vars <- tibble::as_tibble(readxl::read_excel(path, sheet = sheets[match("variables", s_low)], col_types = "text"))
    chs <- tibble::as_tibble(readxl::read_excel(path, sheet = sheets[match("choices", s_low)], col_types = "text"))
    return(dict_from_split_frames(vars, chs, source_format = "tabular"))
  }

  # Fallback: single flat sheet
  df <- tibble::as_tibble(readxl::read_excel(path, sheet = 1L, col_types = "text"))
  renest_flat_dict(df, source_format = "tabular")
}

read_dict_tabular <- function(x, ...) {
  if (is.data.frame(x)) {
    return(renest_flat_dict(x, source_format = "tabular"))
  }
  if (is.list(x)) {
    nms <- names(x)
    if (length(x) == 0L || !all(vapply(x, is.data.frame, logical(1))) ||
        is.null(nms) || any(is_blank(nms))) {
      stop("`path` list for tabular dictionaries must contain data frames named `variables` and `choices`.", call. = FALSE)
    }
    low <- tolower(trimws(nms))
    iv <- match("variables", low)
    ic <- match("choices", low)
    if (is.na(iv) || is.na(ic)) {
      stop("`path` list for tabular dictionaries must contain `variables` and `choices` data frames.", call. = FALSE)
    }
    return(dict_from_split_frames(x[[iv]], x[[ic]], source_format = "tabular"))
  }
  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x)) {
    stop("`path` must be a non-empty file path string, a data frame, or a named list with `variables` and `choices` data frames.", call. = FALSE)
  }
  ext <- tolower(tools::file_ext(x))
  if (ext == "csv") return(read_tabular_csv(x))
  if (ext == "xlsx") return(read_tabular_xlsx(x))
  stop("Format 'tabular' requires a .csv or .xlsx file.", call. = FALSE)
}

write_tabular_xlsx <- function(dict, path) {
  require_pkg("writexl", "to write Excel dictionaries")
  sp <- as_split(dict)
  writexl::write_xlsx(sp, path = path)
  invisible(path)
}

write_dict_tabular <- function(dict, path, ...) {
  ext <- tolower(tools::file_ext(path))
  if (ext == "csv") return(write_tabular_csv(dict, path))
  if (ext == "xlsx") return(write_tabular_xlsx(dict, path))
  stop("Format 'tabular' requires a .csv or .xlsx file.", call. = FALSE)
}
