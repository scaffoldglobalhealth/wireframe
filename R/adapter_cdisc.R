# Adapter for CDISC Define-XML 2.0/2.1 / ODM 1.3 XML
# Requires suggested package: xml2

cdisc_type_from_raw <- function(dt, has_codelist = FALSE) {
  if (has_codelist) return("select_one")
  low <- tolower(trimws(as.character(dt %||% "text")))
  switch(low,
    integer = "integer",
    float = , double = , decimal = "decimal",
    boolean = "boolean",
    date = "date",
    datetime = , partialdatetime = "datetime",
    "text"
  )
}

cdisc_type_to_raw <- function(tp, orig = NULL, has_options = FALSE) {
  if (!is.null(orig) && length(orig) == 1L && !is.na(orig) && nzchar(trimws(as.character(orig)))) {
    if (identical(cdisc_type_from_raw(orig, has_codelist = has_options), tp)) {
      return(as.character(orig))
    }
  }
  switch(tp,
    integer = "integer",
    decimal = "float",
    boolean = "boolean",
    date = "date",
    datetime = "datetime",
    "text"
  )
}

cdisc_norm_lang <- function(lg, lang_map_env) {
  lg_clean <- tolower(gsub("[^A-Za-z0-9]+", "_", trimws(as.character(lg))))
  if (is.null(lang_map_env$map[[lg_clean]])) {
    lang_map_env$map[[lg_clean]] <- trimws(as.character(lg))
  }
  lg_clean
}

cdisc_get_lang <- function(node) {
  attrs <- xml2::xml_attrs(node)
  lang_key <- grep("(:|^)lang$", names(attrs), value = TRUE)
  if (length(lang_key) > 0L) as.character(attrs[[lang_key[1L]]]) else NA_character_
}

cdisc_get_attr <- function(node, name) {
  val <- xml2::xml_attr(node, name)
  if (is.na(val) || !nzchar(trimws(val))) {
    attrs <- xml2::xml_attrs(node)
    hit <- grep(paste0("(:|^)", name, "$"), names(attrs), value = TRUE)
    if (length(hit) > 0L) return(as.character(attrs[[hit[1L]]]))
    return(NA_character_)
  }
  as.character(val)
}

read_dict_cdisc <- function(path, clean = FALSE) {
  require_pkg("xml2", "to read CDISC Define-XML files")
  doc <- xml2::read_xml(path, options = c("NOBLANKS", "NONET"))

  # Helper for namespace-agnostic child lookup
  find_all <- function(node, xpath) xml2::xml_find_all(node, xpath)
  find_first <- function(node, xpath) xml2::xml_find_first(node, xpath)

  study_node <- find_first(doc, ".//*[local-name()='StudyName']")
  title <- if (!inherits(study_node, "xml_missing")) trimws(xml2::xml_text(study_node)) else NA_character_

  mdv <- find_first(doc, ".//*[local-name()='MetaDataVersion']")
  if (inherits(mdv, "xml_missing")) {
    stop("Invalid CDISC Define-XML: missing <MetaDataVersion> element.", call. = FALSE)
  }
  mdv_oid <- cdisc_get_attr(mdv, "OID")
  mdv_ver <- cdisc_get_attr(mdv, "DefineVersion")
  mdv_name <- cdisc_get_attr(mdv, "Name")
  if (is.na(title) || !nzchar(title)) title <- mdv_name

  langs_env <- new.env(parent = emptyenv())
  langs_env$langs <- character()
  lang_map_env <- new.env(parent = emptyenv())
  lang_map_env$map <- list()

  # MeasurementUnit lookup
  unit_map <- list()
  unit_nodes <- find_all(mdv, ".//*[local-name()='MeasurementUnit']")
  for (un in unit_nodes) {
    u_oid <- cdisc_get_attr(un, "OID")
    sym_n <- find_first(un, ".//*[local-name()='TranslatedText']")
    sym <- if (!inherits(sym_n, "xml_missing")) trimws(xml2::xml_text(sym_n)) else cdisc_get_attr(un, "Name")
    if (!is.na(u_oid)) unit_map[[u_oid]] <- sym
  }

  # CodeList lookup
  cl_map <- list()
  cl_nodes <- find_all(mdv, "./*[local-name()='CodeList']")
  for (cln in cl_nodes) {
    cl_oid <- cdisc_get_attr(cln, "OID")
    if (is.na(cl_oid)) next
    cl_name <- coalesce_chr(cdisc_get_attr(cln, "Name"), cl_oid)
    cl_dt <- cdisc_get_attr(cln, "DataType")

    items <- find_all(cln, "./*[local-name()='CodeListItem' or local-name()='EnumeratedItem']")
    opt_rows <- list()
    for (k in seq_along(items)) {
      it <- items[[k]]
      code <- trimws(cdisc_get_attr(it, "CodedValue") %||% "")
      if (is_blank(code)) next
      ord_raw <- cdisc_get_attr(it, "OrderNumber")
      if (is.na(ord_raw)) ord_raw <- cdisc_get_attr(it, "Rank")
      ord <- if (!is.na(ord_raw) && !is.na(suppressWarnings(as.integer(ord_raw)))) {
        as.integer(ord_raw)
      } else {
        k
      }
      tt_nodes <- find_all(it, ".//*[local-name()='Decode']/*[local-name()='TranslatedText']")
      lbl <- code
      lang_lbls <- list()
      if (length(tt_nodes) > 0L) {
        lbl <- trimws(xml2::xml_text(tt_nodes[[1L]]))
        for (tt in tt_nodes) {
          lg <- cdisc_get_lang(tt)
          txt <- trimws(xml2::xml_text(tt))
          if (!is.na(lg) && nzchar(lg)) {
            lg_clean <- cdisc_norm_lang(lg, lang_map_env)
            langs_env$langs <- unique(c(langs_env$langs, lg_clean))
            lang_lbls[[paste0("option_label_", lg_clean)]] <- txt
            if (lg_clean == "en") lbl <- txt
          }
        }
      }
      alias_n <- find_first(it, "./*[local-name()='Alias']")
      nci_code <- if (!inherits(alias_n, "xml_missing")) cdisc_get_attr(alias_n, "Name") else NA_character_
      nci_ctx <- if (!inherits(alias_n, "xml_missing")) cdisc_get_attr(alias_n, "Context") else NA_character_

      row_l <- list(
        option_code = code,
        option_label = lbl,
        option_order = ord,
        is_missing = FALSE
      )
      for (lk in names(lang_lbls)) row_l[[lk]] <- lang_lbls[[lk]]
      if (!is.na(nci_code)) {
        row_l$cdisc_alias <- nci_code
        if (!is.na(nci_ctx)) row_l$cdisc_alias_context <- nci_ctx
      }
      opt_rows[[length(opt_rows) + 1L]] <- tibble::as_tibble(row_l)
    }
    opt_df <- if (length(opt_rows) > 0L) dplyr::bind_rows(opt_rows) else empty_options()
    if (nrow(opt_df) > 0L) {
      opt_df <- opt_df[order(opt_df$option_order), , drop = FALSE]
      opt_df <- opt_df[!duplicated(opt_df$option_code), , drop = FALSE]
      opt_df$option_order <- seq_len(nrow(opt_df))
    }
    cl_map[[cl_oid]] <- list(oid = cl_oid, name = cl_name, data_type = cl_dt, options = opt_df)
  }

  # ItemDef lookup
  item_map <- list()
  item_nodes <- find_all(mdv, "./*[local-name()='ItemDef']")
  for (itn in item_nodes) {
    i_oid <- cdisc_get_attr(itn, "OID")
    if (is.na(i_oid)) next
    i_name <- cdisc_get_attr(itn, "Name")
    i_dt <- cdisc_get_attr(itn, "DataType")
    i_len <- cdisc_get_attr(itn, "Length")
    i_sig <- cdisc_get_attr(itn, "SignificantDigits")
    i_sas <- cdisc_get_attr(itn, "SASFieldName")
    i_fmt <- cdisc_get_attr(itn, "DisplayFormat")

    tt_desc <- find_all(itn, "./*[local-name()='Description']/*[local-name()='TranslatedText']")
    lbl <- coalesce_chr(cdisc_get_attr(itn, "Label"), i_name)
    lang_desc <- list()
    if (length(tt_desc) > 0L) {
      lbl <- trimws(xml2::xml_text(tt_desc[[1L]]))
      for (tt in tt_desc) {
        lg <- cdisc_get_lang(tt)
        txt <- trimws(xml2::xml_text(tt))
        if (!is.na(lg) && nzchar(lg)) {
          lg_clean <- cdisc_norm_lang(lg, lang_map_env)
          langs_env$langs <- unique(c(langs_env$langs, lg_clean))
          lang_desc[[paste0("label_", lg_clean)]] <- txt
          if (lg_clean == "en") lbl <- txt
        }
      }
    }

    clr_n <- find_first(itn, "./*[local-name()='CodeListRef']")
    cl_oid <- if (!inherits(clr_n, "xml_missing")) cdisc_get_attr(clr_n, "CodeListOID") else NA_character_

    mur_n <- find_first(itn, "./*[local-name()='MeasurementUnitRef']")
    mu_oid <- if (!inherits(mur_n, "xml_missing")) cdisc_get_attr(mur_n, "MeasurementUnitOID") else NA_character_
    unit_val <- if (!is.na(mu_oid) && mu_oid %in% names(unit_map)) unit_map[[mu_oid]] else NA_character_

    orig_n <- find_first(itn, "./*[local-name()='Origin']")
    origin_type <- if (!inherits(orig_n, "xml_missing")) cdisc_get_attr(orig_n, "Type") else cdisc_get_attr(itn, "Origin")
    origin_src <- if (!inherits(orig_n, "xml_missing")) cdisc_get_attr(orig_n, "Source") else NA_character_

    rc_nodes <- find_all(itn, "./*[local-name()='RangeCheck']")
    min_v <- NA_character_
    max_v <- NA_character_
    extra_checks <- list()
    for (rc in rc_nodes) {
      comp_raw <- cdisc_get_attr(rc, "Comparator")
      comp <- if (is.na(comp_raw)) "" else toupper(comp_raw)
      cv_n <- find_first(rc, "./*[local-name()='CheckValue']")
      cv <- if (!inherits(cv_n, "xml_missing")) trimws(xml2::xml_text(cv_n)) else NA_character_
      if (is.na(cv)) next
      if (comp == "GE") {
        min_v <- cv
      } else if (comp == "LE") {
        max_v <- cv
      } else if (comp %in% c("GT", "LT", "NE")) {
        op <- switch(comp, GT = ">", LT = "<", NE = "!=")
        extra_checks <- c(extra_checks, list(list(op = op, value = cv)))
      }
    }

    item_map[[i_oid]] <- list(
      oid = i_oid,
      name = i_name,
      data_type = i_dt,
      length = i_len,
      sig_digits = i_sig,
      sas_name = i_sas,
      display_format = i_fmt,
      label = lbl,
      lang_labels = lang_desc,
      cl_oid = cl_oid,
      mu_oid = mu_oid,
      units = unit_val,
      origin_type = origin_type,
      origin_source = origin_src,
      min = min_v,
      max = max_v,
      extra_checks = extra_checks
    )
  }

  # ItemGroupDef -> tables
  ig_nodes <- find_all(mdv, "./*[local-name()='ItemGroupDef']")
  var_rows <- list()
  domain_meta <- list()

  for (ign in ig_nodes) {
    ig_oid <- cdisc_get_attr(ign, "OID")
    ig_name <- coalesce_chr(cdisc_get_attr(ign, "Name"), cdisc_get_attr(ign, "Domain"), ig_oid, "main")
    tbl_nm <- if (clean) clean_snake(ig_name) else ig_name
    domain_meta[[tbl_nm]] <- list(
      oid = ig_oid,
      name = ig_name,
      domain = cdisc_get_attr(ign, "Domain"),
      purpose = cdisc_get_attr(ign, "Purpose"),
      repeating = cdisc_get_attr(ign, "Repeating"),
      is_reference_data = cdisc_get_attr(ign, "IsReferenceData")
    )

    ref_nodes <- find_all(ign, "./*[local-name()='ItemRef']")
    ord_vals <- vapply(ref_nodes, function(rn) {
      suppressWarnings(as.integer(cdisc_get_attr(rn, "OrderNumber")))
    }, integer(1))
    if (all(!is.na(ord_vals))) ref_nodes <- ref_nodes[order(ord_vals)]

    seen_tbl_names <- character()
    for (rn in ref_nodes) {
      i_oid <- cdisc_get_attr(rn, "ItemOID")
      if (is.na(i_oid) || !i_oid %in% names(item_map)) next
      it <- item_map[[i_oid]]
      raw_nm <- coalesce_chr(it$name, i_oid)
      nm <- if (clean) clean_snake(raw_nm) else raw_nm
      if (nm %in% seen_tbl_names) {
        nm <- make.unique(c(seen_tbl_names, nm), sep = "_")[length(seen_tbl_names) + 1L]
      }
      seen_tbl_names <- c(seen_tbl_names, nm)

      cl_obj <- if (!is.na(it$cl_oid) && it$cl_oid %in% names(cl_map)) cl_map[[it$cl_oid]] else NULL
      opt_df <- if (!is.null(cl_obj)) cl_obj$options else empty_options()
      has_opts <- nrow(opt_df) > 0L
      tp <- cdisc_type_from_raw(it$data_type, has_codelist = has_opts)

      mand_raw <- cdisc_get_attr(rn, "Mandatory")
      mand <- if (is.na(mand_raw)) "" else tolower(mand_raw)
      req <- if (mand == "yes") TRUE else if (mand == "no") FALSE else NA

      con_str <- NA_character_
      if (length(it$extra_checks) > 0L) {
        parts <- vapply(it$extra_checks, function(chk) {
          val_fmt <- if (tp %in% c("integer", "decimal")) chk$value else format_lit_dsl(chk$value)
          sprintf("%s %s %s", nm, chk$op, val_fmt)
        }, character(1))
        cand <- paste(parts, collapse = " and ")
        parsed <- tryCatch(expr_parse(cand), error = function(e) NULL)
        if (!is.null(parsed)) con_str <- cand
      }

      ext_i <- list(
        cdisc_item_oid = it$oid,
        cdisc_data_type = it$data_type
      )
      if (!is.na(it$length)) ext_i$cdisc_length <- it$length
      if (!is.na(it$sig_digits)) ext_i$cdisc_significant_digits <- it$sig_digits
      if (!is.na(it$sas_name)) ext_i$cdisc_sas_field_name <- it$sas_name
      if (!is.na(it$display_format)) ext_i$cdisc_display_format <- it$display_format
      if (!is.na(it$cl_oid)) ext_i$cdisc_codelist_oid <- it$cl_oid
      if (!is.null(cl_obj) && !is.na(cl_obj$data_type)) ext_i$cdisc_codelist_datatype <- cl_obj$data_type
      if (!is.na(it$mu_oid)) ext_i$cdisc_unit_oid <- it$mu_oid
      if (!is.na(it$origin_type)) ext_i$cdisc_origin_type <- it$origin_type
      if (!is.na(it$origin_source)) ext_i$cdisc_origin_source <- it$origin_source
      ks <- cdisc_get_attr(rn, "KeySequence")
      if (!is.na(ks)) ext_i$cdisc_key_sequence <- ks
      role <- cdisc_get_attr(rn, "Role")
      if (!is.na(role)) ext_i$cdisc_role <- role
      meth <- cdisc_get_attr(rn, "MethodOID")
      if (!is.na(meth)) ext_i$cdisc_method_oid <- meth
      if (clean && !identical(raw_nm, nm)) ext_i$raw_name <- raw_nm

      row_l <- list(
        table = tbl_nm,
        name = nm,
        type = tp,
        label = coalesce_chr(it$label, nm),
        choice_list = if (has_opts) cl_obj$name else NA_character_,
        options = list(opt_df),
        units = it$units,
        required = req,
        min = it$min,
        max = it$max,
        constraint = con_str,
        ext = list(ext_i)
      )
      for (lk in names(it$lang_labels)) row_l[[lk]] <- it$lang_labels[[lk]]
      var_rows[[length(var_rows) + 1L]] <- tibble::as_tibble(row_l)
    }
  }

  df <- if (length(var_rows) > 0L) dplyr::bind_rows(var_rows) else tibble::tibble()

  # Infer USUBJID parent-child relationships when DM or ADSL is present
  rel_rows <- list()
  if (nrow(df) > 0L) {
    tbls <- unique(df$table)
    parent_cands <- tbls[toupper(tbls) %in% c("DM", "ADSL")]
    if (length(parent_cands) > 0L) {
      p_tbl <- parent_cands[1L]
      p_has_usubj <- any(df$table == p_tbl & toupper(df$name) == "USUBJID")
      if (p_has_usubj) {
        p_key <- df$name[df$table == p_tbl & toupper(df$name) == "USUBJID"][1L]
        for (ch_tbl in setdiff(tbls, p_tbl)) {
          ch_hits <- df$name[df$table == ch_tbl & toupper(df$name) == "USUBJID"]
          if (length(ch_hits) > 0L) {
            rel_rows[[length(rel_rows) + 1L]] <- tibble::tibble(
              parent_table = p_tbl,
              parent_key = p_key,
              child_table = ch_tbl,
              child_key = ch_hits[1L]
            )
          }
        }
      }
    }
  }
  rels <- if (length(rel_rows) > 0L) {
    dplyr::bind_rows(rel_rows)
  } else {
    tibble::tibble(
      parent_table = character(), parent_key = character(),
      child_table = character(), child_key = character()
    )
  }

  meta <- list(
    title = title,
    id = mdv_oid,
    version = mdv_ver,
    source_format = "cdisc",
    languages = langs_env$langs,
    cdisc_lang_map = lang_map_env$map,
    relationships = rels,
    cdisc_domains = domain_meta
  )
  new_wireframe_dict(df, meta = meta)
}

write_dict_cdisc <- function(dict, path) {
  require_pkg("xml2", "to write CDISC Define-XML files")
  meta <- dict_meta(dict)
  lang_map <- meta$cdisc_lang_map %||% list()
  restore_lang_tag <- function(lg_clean) {
    val <- lang_map[[lg_clean]]
    if (!is.null(val) && nzchar(val)) val else lg_clean
  }
  split_d <- as_split(dict)
  tbls <- unique(dict$table)

  base_id <- coalesce_chr(meta$id, "WF.DEFINE.001")
  file_oid <- coalesce_chr(meta$id, "WF.DEFINE.001")
  study_oid <- if (!is.null(meta$id) && length(meta$id) == 1L && !is.na(meta$id) && nzchar(trimws(meta$id))) {
    paste0("STUDY.", base_id)
  } else {
    "STUDY.001"
  }
  protocol_nm <- coalesce_chr(meta$id, "PROTOCOL.001")
  study_title <- coalesce_chr(meta$title, "wireframe Study")

  root <- xml2::xml_new_root(
    "ODM",
    xmlns = "http://www.cdisc.org/ns/odm/v1.3",
    "xmlns:def" = "http://www.cdisc.org/ns/def/v2.1",
    ODMVersion = "1.3.2",
    FileType = "Snapshot",
    FileOID = file_oid,
    CreationDateTime = format(Sys.time(), "%Y-%m-%dT%H:%M:%S")
  )
  study <- xml2::xml_add_child(root, "Study", OID = study_oid)
  gv <- xml2::xml_add_child(study, "GlobalVariables")
  xml2::xml_add_child(gv, "StudyName", study_title)
  xml2::xml_add_child(gv, "StudyDescription", coalesce_chr(meta$title, "Generated by wireframe"))
  xml2::xml_add_child(gv, "ProtocolName", protocol_nm)

  mdv_ver <- coalesce_chr(meta$version, "2.1.0")
  mdv <- xml2::xml_add_child(
    study, "MetaDataVersion",
    OID = coalesce_chr(meta$id, "MDV.001"),
    Name = coalesce_chr(meta$title, "Study Metadata"),
    "def:DefineVersion" = mdv_ver
  )

  # BasicDefinitions / MeasurementUnit (prefer preserved OIDs, deduplicated via make.unique)
  units_vals <- unique(stats::na.omit(dict$units))
  units_vals <- units_vals[nzchar(trimws(units_vals))]
  unit_oid_map <- list()
  if (length(units_vals) > 0L) {
    bd <- xml2::xml_add_child(mdv, "BasicDefinitions")
    raw_u_oids <- vapply(units_vals, function(u) {
      hit <- which(!is.na(dict$units) & dict$units == u)[1L]
      ext_u <- dict$ext[[hit]] %||% list()
      coalesce_chr(ext_u$cdisc_unit_oid, paste0("MU.", clean_snake(u)))
    }, character(1))
    uniq_u_oids <- make.unique(raw_u_oids, sep = "_")
    for (ui in seq_along(units_vals)) {
      u <- units_vals[ui]
      u_oid <- uniq_u_oids[ui]
      unit_oid_map[[u]] <- u_oid
      mu <- xml2::xml_add_child(bd, "MeasurementUnit", OID = u_oid, Name = u)
      sym <- xml2::xml_add_child(mu, "Symbol")
      xml2::xml_add_child(sym, "TranslatedText", u, "xml:lang" = "en")
    }
  }

  # Disambiguated CodeList OIDs via as_split() (preferring preserved OIDs when unique)
  cl_oid_map <- list()
  cl_dt_map <- list()
  cl_names <- unique(split_d$choices$choice_list)
  if (length(cl_names) > 0L) {
    raw_cl_oids <- vapply(cl_names, function(cl_nm) {
      hit <- which(!is.na(split_d$variables$choice_list) & split_d$variables$choice_list == cl_nm)[1L]
      ext_c <- if (!is.na(hit)) dict$ext[[hit]] %||% list() else list()
      coalesce_chr(ext_c$cdisc_codelist_oid, paste0("CL.", clean_snake(cl_nm)))
    }, character(1))
    cl_oids <- make.unique(raw_cl_oids, sep = "_")
    for (idx_cl in seq_along(cl_names)) {
      cl_nm <- cl_names[idx_cl]
      cl_oid_map[[cl_nm]] <- cl_oids[idx_cl]
      hit <- which(!is.na(split_d$variables$choice_list) & split_d$variables$choice_list == cl_nm)[1L]
      ext_c <- if (!is.na(hit)) dict$ext[[hit]] %||% list() else list()
      cl_dt_map[[cl_nm]] <- coalesce_chr(ext_c$cdisc_codelist_datatype, "text")
    }
  }

  # Ensure unique ItemDef OID per row across the entire Define-XML document
  item_oids <- character(nrow(dict))
  used_it_oids <- character()
  for (i in seq_len(nrow(dict))) {
    ext <- dict$ext[[i]] %||% list()
    cand_oid <- coalesce_chr(ext$cdisc_item_oid, paste0("IT.", dict$table[i], ".", dict$name[i]))
    if (cand_oid %in% used_it_oids) {
      cand_oid <- paste0("IT.", dict$table[i], ".", dict$name[i])
    }
    if (cand_oid %in% used_it_oids) {
      cand_oid <- make.unique(c(used_it_oids, cand_oid), sep = "_")[length(used_it_oids) + 1L]
    }
    used_it_oids <- c(used_it_oids, cand_oid)
    item_oids[i] <- cand_oid
  }

  # ItemGroupDef per table
  dom_meta <- meta$cdisc_domains %||% list()
  for (tn in tbls) {
    dm <- dom_meta[[tn]] %||% list()
    ig_oid <- coalesce_chr(dm$oid, paste0("IG.", toupper(clean_snake(tn))))
    ig_args <- list(OID = ig_oid, Name = tn, Domain = coalesce_chr(dm$domain, toupper(tn)))
    if (!is.null(dm$purpose) && !is.na(dm$purpose)) ig_args$Purpose <- dm$purpose
    if (!is.null(dm$repeating) && !is.na(dm$repeating)) ig_args$Repeating <- dm$repeating
    if (!is.null(dm$is_reference_data) && !is.na(dm$is_reference_data)) {
      ig_args$IsReferenceData <- dm$is_reference_data
    }
    ig_node <- do.call(xml2::xml_add_child, c(list(mdv, "ItemGroupDef"), ig_args))

    idx <- which(dict$table == tn)
    for (ord_k in seq_along(idx)) {
      i <- idx[ord_k]
      ext <- dict$ext[[i]] %||% list()
      it_oid <- item_oids[i]
      ref_args <- list(
        ItemOID = it_oid,
        OrderNumber = as.character(ord_k),
        Mandatory = if (isTRUE(dict$required[i])) "Yes" else "No"
      )
      if (!is.null(ext$cdisc_key_sequence)) ref_args$KeySequence <- as.character(ext$cdisc_key_sequence)
      if (!is.null(ext$cdisc_role)) ref_args$Role <- as.character(ext$cdisc_role)
      if (!is.null(ext$cdisc_method_oid)) ref_args$MethodOID <- as.character(ext$cdisc_method_oid)
      do.call(xml2::xml_add_child, c(list(ig_node, "ItemRef"), ref_args))
    }
  }

  # ItemDef nodes
  for (i in seq_len(nrow(dict))) {
    ext <- dict$ext[[i]] %||% list()
    it_oid <- item_oids[i]
    has_opts_i <- is.data.frame(dict$options[[i]]) && nrow(dict$options[[i]]) > 0L
    dt_raw <- cdisc_type_to_raw(dict$type[i], ext$cdisc_data_type, has_options = has_opts_i)
    it_args <- list(OID = it_oid, Name = dict$name[i], DataType = dt_raw)
    if (!is.null(ext$cdisc_length)) it_args$Length <- as.character(ext$cdisc_length)
    if (!is.null(ext$cdisc_significant_digits)) it_args$SignificantDigits <- as.character(ext$cdisc_significant_digits)
    if (!is.null(ext$cdisc_sas_field_name)) it_args$SASFieldName <- as.character(ext$cdisc_sas_field_name)
    if (!is.null(ext$cdisc_display_format)) it_args[["def:DisplayFormat"]] <- as.character(ext$cdisc_display_format)
    it_node <- do.call(xml2::xml_add_child, c(list(mdv, "ItemDef"), it_args))

    desc_n <- xml2::xml_add_child(it_node, "Description")
    lang_cols <- grep("^label_.+", names(dict), value = TRUE)
    primary_lbl <- as.character(dict$label[i])
    if (length(lang_cols) > 0L) {
      has_en <- "label_en" %in% lang_cols && !is.na(dict$label_en[i]) && nzchar(dict$label_en[i])
      if (!has_en && !is.na(primary_lbl) && nzchar(primary_lbl)) {
        xml2::xml_add_child(desc_n, "TranslatedText", primary_lbl, "xml:lang" = "en")
      }
      for (lc in lang_cols) {
        lv <- dict[[lc]][i]
        if (!is.na(lv) && nzchar(lv)) {
          lg_tag <- restore_lang_tag(sub("^label_", "", lc))
          xml2::xml_add_child(desc_n, "TranslatedText", lv, "xml:lang" = lg_tag)
        }
      }
    } else if (!is.na(primary_lbl) && nzchar(primary_lbl)) {
      xml2::xml_add_child(desc_n, "TranslatedText", primary_lbl, "xml:lang" = "en")
    }

    if (!is.na(dict$units[i]) && dict$units[i] %in% names(unit_oid_map)) {
      xml2::xml_add_child(it_node, "MeasurementUnitRef", MeasurementUnitOID = unit_oid_map[[dict$units[i]]])
    }

    sp_cl <- split_d$variables$choice_list[i]
    if (!is.na(sp_cl) && sp_cl %in% names(cl_oid_map)) {
      xml2::xml_add_child(it_node, "CodeListRef", CodeListOID = cl_oid_map[[sp_cl]])
    }

    if (!is.na(dict$min[i]) && nzchar(trimws(dict$min[i]))) {
      rc <- xml2::xml_add_child(it_node, "RangeCheck", Comparator = "GE", SoftHard = "Soft")
      xml2::xml_add_child(rc, "CheckValue", trimws(dict$min[i]))
    }
    if (!is.na(dict$max[i]) && nzchar(trimws(dict$max[i]))) {
      rc <- xml2::xml_add_child(it_node, "RangeCheck", Comparator = "LE", SoftHard = "Soft")
      xml2::xml_add_child(rc, "CheckValue", trimws(dict$max[i]))
    }
    if (!is.na(dict$constraint[i]) && nzchar(trimws(dict$constraint[i]))) {
      ast <- tryCatch(expr_parse(dict$constraint[i]), error = function(e) NULL)
      if (!is.null(ast)) {
        extract_cmp <- function(node) {
          if (node$kind == "and") return(c(extract_cmp(node$left), extract_cmp(node$right)))
          if (node$kind == "cmp" && node$op %in% c(">", "<", "!=") &&
              node$left$kind == "var" && node$left$name == dict$name[i] &&
              node$right$kind == "lit") {
            return(list(list(op = node$op, value = as.character(node$right$value))))
          }
          list()
        }
        for (chk in extract_cmp(ast)) {
          comp <- switch(chk$op, `>` = "GT", `<` = "LT", `!=` = "NE")
          rc <- xml2::xml_add_child(it_node, "RangeCheck", Comparator = comp, SoftHard = "Soft")
          xml2::xml_add_child(rc, "CheckValue", chk$value)
        }
      }
    }

    if (!is.null(ext$cdisc_origin_type)) {
      orig_args <- list(Type = as.character(ext$cdisc_origin_type))
      if (!is.null(ext$cdisc_origin_source)) orig_args$Source <- as.character(ext$cdisc_origin_source)
      do.call(xml2::xml_add_child, c(list(it_node, "def:Origin"), orig_args))
    }
  }

  # CodeList nodes from disambiguated as_split()
  for (cl_nm in cl_names) {
    c_df <- split_d$choices[split_d$choices$choice_list == cl_nm, , drop = FALSE]
    cl_node <- xml2::xml_add_child(
      mdv, "CodeList",
      OID = cl_oid_map[[cl_nm]],
      Name = cl_nm,
      DataType = cl_dt_map[[cl_nm]]
    )
    opt_lang_cols <- grep("^option_label_.+", names(c_df), value = TRUE)
    for (k in seq_len(nrow(c_df))) {
      cli <- xml2::xml_add_child(
        cl_node, "CodeListItem",
        CodedValue = as.character(c_df$option_code[k]),
        OrderNumber = as.character(c_df$option_order[k])
      )
      dec <- xml2::xml_add_child(cli, "Decode")
      primary_olbl <- as.character(c_df$option_label[k])
      if (length(opt_lang_cols) > 0L) {
        has_en_o <- "option_label_en" %in% opt_lang_cols && !is.na(c_df$option_label_en[k]) && nzchar(c_df$option_label_en[k])
        if (!has_en_o && !is.na(primary_olbl) && nzchar(primary_olbl)) {
          xml2::xml_add_child(dec, "TranslatedText", primary_olbl, "xml:lang" = "en")
        }
        for (lc in opt_lang_cols) {
          lv <- c_df[[lc]][k]
          if (!is.na(lv) && nzchar(lv)) {
            lg_tag <- restore_lang_tag(sub("^option_label_", "", lc))
            xml2::xml_add_child(dec, "TranslatedText", lv, "xml:lang" = lg_tag)
          }
        }
      } else if (!is.na(primary_olbl) && nzchar(primary_olbl)) {
        xml2::xml_add_child(dec, "TranslatedText", primary_olbl, "xml:lang" = "en")
      }
      if ("cdisc_alias" %in% names(c_df) && !is.na(c_df$cdisc_alias[k]) && nzchar(c_df$cdisc_alias[k])) {
        ctx <- if ("cdisc_alias_context" %in% names(c_df) && !is.na(c_df$cdisc_alias_context[k]) && nzchar(c_df$cdisc_alias_context[k])) {
          as.character(c_df$cdisc_alias_context[k])
        } else {
          "nci:ExtCodeID"
        }
        xml2::xml_add_child(cli, "Alias", Context = ctx, Name = as.character(c_df$cdisc_alias[k]))
      }
    }
  }

  xml2::write_xml(root, file = path)
  invisible(path)
}
