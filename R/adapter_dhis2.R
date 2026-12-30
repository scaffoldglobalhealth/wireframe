# Adapter for DHIS2 metadata JSON (/api/metadata) and OptionCodes XLSX

# Deterministic 11-character DHIS2 UID (starts with ASCII letter, followed by 10 alphanumeric chars).
# Arithmetic uses IEEE-754 doubles (max intermediate ~6.66e10 << 2^53) to avoid 32-bit integer overflow.
dhis2_make_uid <- function(seed_str) {
  raw_bytes <- as.numeric(charToRaw(as.character(seed_str)))
  letters_pool <- c(letters, LETTERS)
  alnum_pool <- c(letters, LETTERS, as.character(0:9))
  mod_p <- 2147483647
  h <- 0
  idx <- numeric(11L)
  n_b <- length(raw_bytes)
  for (pos in seq_len(11L)) {
    acc <- (pos * 131 + n_b * 17) %% mod_p
    for (b_i in seq_len(n_b)) {
      acc <- (acc * 31 + raw_bytes[b_i] + pos * b_i) %% mod_p
    }
    h <- (h + acc) %% mod_p
    idx[pos] <- h
  }
  first <- letters_pool[as.integer(idx[1L] %% length(letters_pool)) + 1L]
  rest <- vapply(idx[-1L], function(v) alnum_pool[as.integer(v %% length(alnum_pool)) + 1L], character(1))
  paste0(c(first, rest), collapse = "")
}

dhis2_type_and_bounds <- function(vt, has_options = FALSE) {
  raw <- toupper(trimws(as.character(vt %||% "TEXT")))
  if (has_options) {
    return(list(type = "select_one", min = NA_character_, max = NA_character_))
  }
  switch(raw,
    INTEGER = list(type = "integer", min = NA_character_, max = NA_character_),
    INTEGER_POSITIVE = list(type = "integer", min = "1", max = NA_character_),
    INTEGER_ZERO_OR_POSITIVE = list(type = "integer", min = "0", max = NA_character_),
    INTEGER_NEGATIVE = list(type = "integer", min = NA_character_, max = "-1"),
    NUMBER = list(type = "decimal", min = NA_character_, max = NA_character_),
    UNIT_INTERVAL = list(type = "decimal", min = "0", max = "1"),
    PERCENTAGE = list(type = "decimal", min = "0", max = "100"),
    BOOLEAN = ,
    TRUE_ONLY = list(type = "boolean", min = NA_character_, max = NA_character_),
    DATE = list(type = "date", min = NA_character_, max = NA_character_),
    DATETIME = list(type = "datetime", min = NA_character_, max = NA_character_),
    COORDINATE = ,
    GEOJSON = list(type = "geopoint", min = NA_character_, max = NA_character_),
    list(type = "text", min = NA_character_, max = NA_character_)
  )
}

dhis2_value_type_to_raw <- function(tp, ext = list()) {
  vt_orig <- ext$dhis2_value_type
  if (!is.null(vt_orig) && !is.na(vt_orig) && nzchar(trimws(vt_orig))) {
    mapped <- dhis2_type_and_bounds(vt_orig, has_options = (tp == "select_one"))$type
    if (identical(mapped, tp)) return(toupper(trimws(as.character(vt_orig))))
  }
  switch(tp,
    integer = "INTEGER",
    decimal = "NUMBER",
    boolean = "BOOLEAN",
    date = "DATE",
    datetime = "DATETIME",
    geopoint = "COORDINATE",
    select_one = "TEXT",
    select_multiple = "TEXT",
    "TEXT"
  )
}

read_dict_dhis2_json <- function(path, clean = FALSE) {
  require_pkg("jsonlite", "to read DHIS2 metadata JSON files")
  obj <- jsonlite::read_json(path, simplifyVector = FALSE)
  if (!is.list(obj)) {
    stop("Invalid DHIS2 JSON file: expected an object at top level.", call. = FALSE)
  }

  # Index top-level options by id (used when optionSets reference options by id only)
  opt_by_id <- list()
  if (is.list(obj$options)) {
    for (op in obj$options) {
      if (is.list(op) && !is.null(op$id)) {
        opt_by_id[[as.character(op$id)]] <- op
      }
    }
  }

  # Build optionSet lookup
  os_by_id <- list()
  if (is.list(obj$optionSets)) {
    for (os in obj$optionSets) {
      if (!is.list(os) || is.null(os$id)) next
      os_id <- as.character(os$id)
      opts <- os$options %||% list()
      opt_rows <- list()
      for (k in seq_along(opts)) {
        o <- opts[[k]]
        if (!is.list(o)) next
        # Resolve id-only reference via top-level `options`
        if (is.null(o$code) && is.null(o$name) && !is.null(o$id) && as.character(o$id) %in% names(opt_by_id)) {
          o <- opt_by_id[[as.character(o$id)]]
        }
        code <- trimws(coalesce_chr(o$code, o$id, paste0("opt_", k)))
        if (is_blank(code)) next
        lbl <- coalesce_chr(o$displayName, o$name, code)
        ord <- if (!is.null(o$sortOrder) && !is.na(suppressWarnings(as.integer(o$sortOrder)))) {
          as.integer(o$sortOrder)
        } else {
          k
        }
        opt_rows[[length(opt_rows) + 1L]] <- tibble::tibble(
          option_code = code,
          option_label = lbl,
          option_order = ord,
          is_missing = FALSE
        )
      }
      opt_df <- if (length(opt_rows) > 0L) dplyr::bind_rows(opt_rows) else empty_options()
      if (nrow(opt_df) > 0L) {
        opt_df <- opt_df[order(opt_df$option_order), , drop = FALSE]
        opt_df <- opt_df[!duplicated(opt_df$option_code), , drop = FALSE]
        opt_df$option_order <- seq_len(nrow(opt_df))
      }
      os_by_id[[os_id]] <- list(
        id = os_id,
        name = as.character(os$displayName %||% os$name %||% os_id),
        valueType = if (!is.null(os$valueType)) as.character(os$valueType) else NA_character_,
        options = opt_df
      )
    }
  }

  de_list <- obj$dataElements %||% list()
  tea_list <- obj$trackedEntityAttributes %||% list()
  has_both <- length(de_list) > 0L && length(tea_list) > 0L

  parse_entries <- function(entries, tbl_name, entity_kind) {
    if (length(entries) == 0L) return(list())
    raw_names <- vapply(entries, function(el) {
      coalesce_chr(el$code, el$shortName, el$name, el$id, "var")
    }, character(1))
    final_names <- if (clean) make.unique(clean_snake(raw_names), sep = "_") else make.unique(raw_names, sep = "_")

    out <- vector("list", length(entries))
    for (i in seq_along(entries)) {
      el <- entries[[i]]
      os_id <- if (is.list(el$optionSet) && !is.null(el$optionSet$id)) as.character(el$optionSet$id) else NA_character_
      os_obj <- if (!is.na(os_id) && os_id %in% names(os_by_id)) os_by_id[[os_id]] else NULL
      opt_df <- if (!is.null(os_obj)) os_obj$options else empty_options()
      has_opts <- nrow(opt_df) > 0L

      vt <- as.character(el$valueType %||% "TEXT")
      mapped <- dhis2_type_and_bounds(vt, has_options = has_opts)
      cl <- if (has_opts && !is.null(os_obj)) {
        if (clean) clean_snake(os_obj$name) else os_obj$name
      } else {
        NA_character_
      }

      ext_i <- list(
        dhis2_entity = entity_kind,
        dhis2_value_type = vt
      )
      if (!is.null(el$id)) ext_i$dhis2_uid <- as.character(el$id)
      if (!is.null(el$code)) ext_i$dhis2_code <- as.character(el$code)
      if (!is.null(el$shortName)) ext_i$dhis2_short_name <- as.character(el$shortName)
      if (!is.null(el$domainType)) ext_i$dhis2_domain_type <- as.character(el$domainType)
      if (!is.null(el$aggregationType)) ext_i$dhis2_aggregation_type <- as.character(el$aggregationType)
      if (!is.na(os_id)) ext_i$dhis2_optionset_uid <- os_id
      if (!is.null(os_obj)) ext_i$dhis2_optionset_name <- os_obj$name
      if (!is.null(el$categoryCombo)) ext_i$dhis2_category_combo <- el$categoryCombo
      if (identical(entity_kind, "trackedEntityAttribute") && !is.null(el$confidential)) {
        ext_i$dhis2_confidential <- isTRUE(el$confidential)
      }
      if (clean && !identical(raw_names[i], final_names[i])) ext_i$raw_name <- raw_names[i]

      out[[i]] <- tibble::tibble(
        table = tbl_name,
        name = final_names[i],
        type = mapped$type,
        label = coalesce_chr(el$displayName, el$name, final_names[i]),
        choice_list = cl,
        options = list(opt_df),
        description = if (!is.null(el$description)) as.character(el$description) else NA_character_,
        unique = if (identical(entity_kind, "trackedEntityAttribute") && !is.null(el$unique)) isTRUE(el$unique) else NA,
        min = mapped$min,
        max = mapped$max,
        ext = list(ext_i)
      )
    }
    out
  }

  rows <- c(
    parse_entries(de_list, "main", "dataElement"),
    parse_entries(tea_list, if (has_both) "tracked_entity" else "main", "trackedEntityAttribute")
  )
  df <- if (length(rows) > 0L) dplyr::bind_rows(rows) else tibble::tibble()
  new_wireframe_dict(df, meta = list(source_format = "dhis2"))
}

write_dict_dhis2_json <- function(dict, path) {
  require_pkg("jsonlite", "to write DHIS2 metadata JSON files")
  data_elements <- list()
  te_attrs <- list()
  option_sets <- list()
  os_vt_map <- list()
  os_opt_map <- list()

  for (i in seq_len(nrow(dict))) {
    ext <- dict$ext[[i]] %||% list()
    nm <- dict$name[i]
    uid <- coalesce_chr(ext$dhis2_uid, dhis2_make_uid(paste0(dict$table[i], "::", nm)))
    vt <- dhis2_value_type_to_raw(dict$type[i], ext)
    opt_df <- dict$options[[i]]

    os_ref <- NULL
    if (is.data.frame(opt_df) && nrow(opt_df) > 0L) {
      cl_key <- coalesce_chr(dict$choice_list[i], nm)
      os_uid <- coalesce_chr(ext$dhis2_optionset_uid, dhis2_make_uid(paste0("os::", cl_key)))
      os_name <- coalesce_chr(ext$dhis2_optionset_name, cl_key)
      # Disambiguate colliding optionSet UID when option contents differ (e.g. after rare suppression)
      opt_sig <- opt_df[, c("option_code", "option_label"), drop = FALSE]
      if (os_uid %in% names(option_sets) && !identical(os_opt_map[[os_uid]], opt_sig)) {
        os_uid <- dhis2_make_uid(paste0("os::", dict$table[i], "::", nm))
        os_name <- paste0(os_name, "_", nm)
      }
      os_ref <- list(id = os_uid)

      if (!os_uid %in% names(option_sets)) {
        opts_out <- lapply(seq_len(nrow(opt_df)), function(k) {
          list(
            id = dhis2_make_uid(paste0("opt::", os_uid, "::", opt_df$option_code[k])),
            code = as.character(opt_df$option_code[k]),
            name = as.character(opt_df$option_label[k]),
            sortOrder = as.integer(opt_df$option_order[k])
          )
        })
        option_sets[[os_uid]] <- list(
          id = os_uid,
          name = os_name,
          valueType = vt,
          options = opts_out
        )
        os_vt_map[[os_uid]] <- vt
        os_opt_map[[os_uid]] <- opt_sig
      } else {
        # Ensure dataElement valueType matches linked optionSet valueType
        vt <- os_vt_map[[os_uid]]
      }
    }

    is_tea <- identical(ext$dhis2_entity, "trackedEntityAttribute") ||
      identical(toupper(as.character(ext$dhis2_domain_type %||% "")), "TRACKED_ENTITY")

    item <- list(
      id = uid,
      name = as.character(dict$label[i]),
      shortName = as.character(ext$dhis2_short_name %||% substr(dict$label[i], 1L, 50L)),
      code = as.character(ext$dhis2_code %||% nm),
      valueType = vt
    )
    if (!is.na(dict$description[i]) && nzchar(dict$description[i])) {
      item$description <- dict$description[i]
    }
    if (!is.null(os_ref)) item$optionSet <- os_ref

    if (is_tea) {
      if (!is.na(dict$unique[i])) item$unique <- isTRUE(dict$unique[i])
      te_attrs[[length(te_attrs) + 1L]] <- item
    } else {
      item$domainType <- as.character(ext$dhis2_domain_type %||% "TRACKER")
      item$aggregationType <- as.character(ext$dhis2_aggregation_type %||%
        if (dict$type[i] %in% c("integer", "decimal")) "SUM" else "NONE")
      if (!is.null(ext$dhis2_category_combo)) item$categoryCombo <- ext$dhis2_category_combo
      data_elements[[length(data_elements) + 1L]] <- item
    }
  }

  payload <- list()
  if (length(data_elements) > 0L) payload$dataElements <- data_elements
  if (length(te_attrs) > 0L) payload$trackedEntityAttributes <- te_attrs
  if (length(option_sets) > 0L) payload$optionSets <- unname(option_sets)

  jsonlite::write_json(payload, path = path, auto_unbox = TRUE, pretty = TRUE)
  invisible(path)
}

read_dict_dhis2_xlsx <- function(path, sheet = NULL, clean = FALSE) {
  require_pkg("readxl", "to read DHIS2 Excel dictionary files")
  all_sheets <- readxl::excel_sheets(path)
  low_sheets <- tolower(all_sheets)
  oc_idx <- match("optioncodes", low_sheets)
  de_sheet <- if (!is.null(sheet)) {
    sheet
  } else {
    other <- all_sheets[low_sheets != "optioncodes"]
    if (length(other) == 0L) stop("DHIS2 workbook has no data element sheet.", call. = FALSE)
    other[1L]
  }
  de_df <- as.data.frame(readxl::read_excel(path, sheet = de_sheet, col_types = "text"), stringsAsFactors = FALSE)
  oc_df <- if (!is.na(oc_idx)) {
    as.data.frame(readxl::read_excel(path, sheet = all_sheets[oc_idx], col_types = "text"), stringsAsFactors = FALSE)
  } else {
    data.frame()
  }

  pick_col <- function(df, candidates) {
    if (ncol(df) == 0L) return(rep(NA_character_, nrow(df)))
    norm <- gsub("[^a-z0-9]", "", tolower(names(df)))
    for (cand in candidates) {
      m <- match(gsub("[^a-z0-9]", "", tolower(cand)), norm)
      if (!is.na(m)) {
        v <- as.character(df[[m]])
        v[is_blank(v)] <- NA_character_
        return(v)
      }
    }
    rep(NA_character_, nrow(df))
  }

  # Build OptionCodes map by option set UID or name
  opt_map <- list()
  if (nrow(oc_df) > 0L) {
    oc_os_id <- pick_col(oc_df, c("optionset_uid", "optionsetuid", "option_set_id", "optionsetid", "option_set", "optionset"))
    oc_os_nm <- pick_col(oc_df, c("optionset_name", "optionsetname", "option_set_name"))
    oc_code <- pick_col(oc_df, c("option_code", "optioncode", "code"))
    oc_name <- pick_col(oc_df, c("option_name", "optionname", "name", "label", "option_label"))
    oc_ord <- pick_col(oc_df, c("option_order_in_set", "optionorderinset", "sort_order", "order"))
    all_keys <- unique(stats::na.omit(c(oc_os_id, oc_os_nm)))
    for (k in all_keys) {
      idx <- which((!is.na(oc_os_id) & oc_os_id == k) | (!is.na(oc_os_nm) & oc_os_nm == k))
      if (length(idx) == 0L) next
      ord_num <- suppressWarnings(as.numeric(oc_ord[idx]))
      if (any(!is.na(ord_num))) {
        idx <- idx[order(ord_num, na.last = TRUE)]
      }
      codes <- trimws(oc_code[idx])
      lbls <- ifelse(is.na(oc_name[idx]), codes, oc_name[idx])
      keep_o <- !is_blank(codes) & !duplicated(codes)
      codes <- codes[keep_o]
      lbls <- lbls[keep_o]
      if (length(codes) == 0L) next
      # Strip leading "[code] " prefix commonly emitted in MSF/DHIS2 exports
      for (j in seq_along(lbls)) {
        if (!is.na(codes[j]) && !is.na(lbls[j])) {
          pref <- sprintf("[%s] ", codes[j])
          if (startsWith(lbls[j], pref)) lbls[j] <- substring(lbls[j], nchar(pref) + 1L)
        }
      }
      opt_map[[k]] <- tibble::tibble(
        option_code = codes,
        option_label = lbls,
        option_order = seq_along(codes),
        is_missing = rep(FALSE, length(codes))
      )
    }
  }

  de_uid <- pick_col(de_df, c("data_element_uid", "uid", "id", "dataelementuid"))
  de_code <- pick_col(de_df, c("data_element_code", "code", "name", "variable_name", "dataelementcode"))
  de_form <- pick_col(de_df, c("data_element_formname", "form_name", "formname"))
  de_name <- pick_col(de_df, c("data_element_name", "label", "dataelementname", "display_name"))
  de_short <- pick_col(de_df, c("data_element_shortname", "short_name", "shortname"))
  de_desc <- pick_col(de_df, c("data_element_description", "description"))
  de_vt <- pick_col(de_df, c("data_element_value_type", "value_type", "valuetype", "type"))
  de_os_id <- pick_col(de_df, c("used_optionset_uid", "usedoptionsetuid", "optionset_uid", "optionsetuid", "option_set_id", "optionsetid"))
  de_os_nm <- pick_col(de_df, c("optionset_name", "optionsetname", "option_set", "optionset"))

  raw_names <- ifelse(!is.na(de_code), de_code, ifelse(!is.na(de_short), de_short, de_name))
  keep <- !is.na(raw_names)
  raw_names <- raw_names[keep]
  final_names <- if (clean) make.unique(clean_snake(raw_names), sep = "_") else make.unique(raw_names, sep = "_")

  n <- length(final_names)
  idx_keep <- which(keep)
  types <- character(n)
  choice_lists <- rep(NA_character_, n)
  opt_list <- vector("list", n)
  mins <- rep(NA_character_, n)
  maxs <- rep(NA_character_, n)
  ext_list <- vector("list", n)

  for (i in seq_len(n)) {
    r <- idx_keep[i]
    os_key <- if (!is.na(de_os_id[r]) && de_os_id[r] %in% names(opt_map)) {
      de_os_id[r]
    } else if (!is.na(de_os_nm[r]) && de_os_nm[r] %in% names(opt_map)) {
      de_os_nm[r]
    } else {
      NA_character_
    }
    opt_df <- if (!is.na(os_key)) opt_map[[os_key]] else empty_options()
    has_opts <- nrow(opt_df) > 0L
    mapped <- dhis2_type_and_bounds(de_vt[r], has_options = has_opts)
    types[i] <- mapped$type
    mins[i] <- mapped$min
    maxs[i] <- mapped$max
    opt_list[[i]] <- opt_df
    if (has_opts) choice_lists[i] <- if (!is.na(de_os_nm[r])) de_os_nm[r] else os_key

    ext_i <- list(dhis2_entity = "dataElement")
    if (!is.na(de_uid[r])) ext_i$dhis2_uid <- de_uid[r]
    if (!is.na(de_code[r])) ext_i$dhis2_code <- de_code[r]
    if (!is.na(de_short[r])) ext_i$dhis2_short_name <- de_short[r]
    if (!is.na(de_vt[r])) ext_i$dhis2_value_type <- de_vt[r]
    if (!is.na(de_os_id[r])) ext_i$dhis2_optionset_uid <- de_os_id[r]
    if (!is.na(de_os_nm[r])) ext_i$dhis2_optionset_name <- de_os_nm[r]
    if (clean && !identical(raw_names[i], final_names[i])) ext_i$raw_name <- raw_names[i]
    ext_list[[i]] <- ext_i
  }

  df <- tibble::tibble(
    table = rep("main", n),
    name = final_names,
    type = types,
    label = ifelse(
      !is.na(de_form[idx_keep]), de_form[idx_keep],
      ifelse(!is.na(de_name[idx_keep]), de_name[idx_keep], final_names)
    ),
    choice_list = choice_lists,
    options = opt_list,
    description = de_desc[idx_keep],
    min = mins,
    max = maxs,
    ext = ext_list
  )
  new_wireframe_dict(df, meta = list(source_format = "dhis2"))
}

write_dict_dhis2_xlsx <- function(dict, path) {
  require_pkg("writexl", "to write DHIS2 Excel dictionary files")
  n <- nrow(dict)
  de_uid <- character(n)
  de_code <- character(n)
  de_name <- character(n)
  de_short <- character(n)
  de_desc <- character(n)
  de_vt <- character(n)
  de_os_uid <- rep(NA_character_, n)
  de_os_nm <- rep(NA_character_, n)

  oc_rows <- list()
  seen_os <- list()
  for (i in seq_len(n)) {
    ext <- dict$ext[[i]] %||% list()
    de_uid[i] <- coalesce_chr(ext$dhis2_uid, dhis2_make_uid(paste0(dict$table[i], "::", dict$name[i])))
    de_code[i] <- coalesce_chr(ext$dhis2_code, dict$name[i])
    de_name[i] <- as.character(dict$label[i])
    de_short[i] <- coalesce_chr(ext$dhis2_short_name, substr(dict$label[i], 1L, 50L))
    de_desc[i] <- dict$description[i]
    de_vt[i] <- dhis2_value_type_to_raw(dict$type[i], ext)

    opt_df <- dict$options[[i]]
    if (is.data.frame(opt_df) && nrow(opt_df) > 0L) {
      cl_key <- coalesce_chr(dict$choice_list[i], dict$name[i])
      os_id <- coalesce_chr(ext$dhis2_optionset_uid, dhis2_make_uid(paste0("os::", cl_key)))
      os_name <- coalesce_chr(ext$dhis2_optionset_name, cl_key)
      opt_sig <- opt_df[, c("option_code", "option_label"), drop = FALSE]
      if (os_id %in% names(seen_os) && !identical(seen_os[[os_id]], opt_sig)) {
        os_id <- dhis2_make_uid(paste0("os::", dict$table[i], "::", dict$name[i]))
        os_name <- paste0(os_name, "_", dict$name[i])
      }
      de_os_uid[i] <- os_id
      de_os_nm[i] <- os_name
      if (!os_id %in% names(seen_os)) {
        seen_os[[os_id]] <- opt_sig
        oc_rows[[length(oc_rows) + 1L]] <- tibble::tibble(
          optionset_uid = rep(os_id, nrow(opt_df)),
          optionset_name = rep(os_name, nrow(opt_df)),
          option_code = as.character(opt_df$option_code),
          option_name = sprintf("[%s] %s", opt_df$option_code, opt_df$option_label)
        )
      }
    }
  }

  de_sheet <- tibble::tibble(
    data_element_uid = de_uid,
    data_element_code = de_code,
    data_element_name = de_name,
    data_element_shortname = de_short,
    data_element_description = de_desc,
    data_element_value_type = de_vt,
    optionset_uid = de_os_uid,
    optionset_name = de_os_nm
  )
  oc_sheet <- if (length(oc_rows) > 0L) {
    dplyr::bind_rows(oc_rows)
  } else {
    tibble::tibble(
      optionset_uid = character(),
      optionset_name = character(),
      option_code = character(),
      option_name = character()
    )
  }

  writexl::write_xlsx(list(DataElements = de_sheet, OptionCodes = oc_sheet), path = path)
  invisible(path)
}

read_dict_dhis2 <- function(path, sheet = NULL, clean = FALSE) {
  ext_file <- tolower(tools::file_ext(path))
  if (ext_file %in% c("xlsx", "xls")) {
    read_dict_dhis2_xlsx(path, sheet = sheet, clean = clean)
  } else {
    read_dict_dhis2_json(path, clean = clean)
  }
}

write_dict_dhis2 <- function(dict, path) {
  ext_file <- tolower(tools::file_ext(path))
  if (ext_file %in% c("xlsx", "xls")) {
    write_dict_dhis2_xlsx(dict, path)
  } else {
    write_dict_dhis2_json(dict, path)
  }
  invisible(path)
}
