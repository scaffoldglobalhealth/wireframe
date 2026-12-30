WIREFRAME_TYPES <- c(
  "integer",
  "decimal",
  "text",
  "date",
  "datetime",
  "boolean",
  "select_one",
  "select_multiple",
  "geopoint"
)

WIREFRAME_CORE_COLS <- c(
  "table",
  "name",
  "type",
  "label",
  "choice_list",
  "options",
  "description",
  "units",
  "required",
  "unique",
  "min",
  "max",
  "constraint",
  "constraint_message",
  "relevant",
  "group",
  "ext"
)

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

coalesce_chr <- function(...) {
  vals <- list(...)
  for (v in vals) {
    if (!is.null(v) && length(v) == 1L && !is.na(v) && nzchar(trimws(as.character(v)))) {
      return(as.character(v))
    }
  }
  NA_character_
}

require_pkg <- function(pkg, purpose = NULL) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    msg <- if (is.null(purpose)) {
      sprintf("Package '%s' is required for this action.", pkg)
    } else {
      sprintf("Package '%s' is required %s.", pkg, purpose)
    }
    stop(
      msg,
      sprintf(" Install it with: install.packages('%s')", pkg),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

clean_snake <- function(x) {
  x <- as.character(x)
  out <- vapply(x, function(val) {
    if (is.na(val)) return(NA_character_)
    tr <- iconv(val, to = "ASCII//TRANSLIT")
    if (is.na(tr)) tr <- val
    tr <- tolower(tr)
    tr <- gsub("[^a-z0-9]+", "_", tr)
    tr <- gsub("^_+|_+$", "", tr)
    tr
  }, character(1), USE.NAMES = FALSE)
  out
}

is_blank <- function(x) {
  is.na(x) | !nzchar(trimws(as.character(x)))
}

# Safe sampling that avoids R's sample(x) length-1 integer trap.
sample_vec <- function(pool, size, replace = TRUE) {
  if (length(pool) == 0L || size == 0L) return(pool[0L])
  pool[sample.int(length(pool), size = size, replace = replace)]
}

parse_logical_col <- function(x) {
  if (is.logical(x)) return(x)
  low <- tolower(trimws(as.character(x)))
  out <- rep(NA, length(low))
  out[low %in% c("true", "yes", "y", "true()", "1")] <- TRUE
  out[low %in% c("false", "no", "n", "false()", "0")] <- FALSE
  out
}

default_meta <- function(meta = list()) {
  defaults <- list(
    title = NA_character_,
    id = NA_character_,
    version = NA_character_,
    source_format = NA_character_,
    languages = character(),
    settings = list(),
    relationships = tibble::tibble(
      parent_table = character(),
      parent_key = character(),
      child_table = character(),
      child_key = character()
    ),
    sanitised = FALSE
  )
  out <- defaults
  if (is.list(meta)) {
    for (k in names(meta)) {
      out[[k]] <- meta[[k]]
    }
  }
  out
}

empty_options <- function(langs = character()) {
  cols <- list(
    option_code = character(),
    option_label = character()
  )
  for (lg in langs) {
    cols[[paste0("option_label_", lg)]] <- character()
  }
  cols$option_order <- integer()
  cols$is_missing <- logical()
  tibble::as_tibble(cols)
}

normalise_options_df <- function(opt, langs = character()) {
  if (is.null(opt) || !is.data.frame(opt) || nrow(opt) == 0L) {
    return(empty_options(langs))
  }
  opt <- tibble::as_tibble(opt)
  if (!"option_code" %in% names(opt)) opt$option_code <- NA_character_
  if (!"option_label" %in% names(opt)) opt$option_label <- opt$option_code
  opt$option_code <- as.character(opt$option_code)
  opt$option_label <- as.character(opt$option_label)
  for (lg in langs) {
    cn <- paste0("option_label_", lg)
    if (!cn %in% names(opt)) opt[[cn]] <- NA_character_
    opt[[cn]] <- as.character(opt[[cn]])
  }
  if (!"option_order" %in% names(opt)) {
    opt$option_order <- seq_len(nrow(opt))
  } else {
    opt$option_order <- as.integer(opt$option_order)
  }
  if (!"is_missing" %in% names(opt)) {
    opt$is_missing <- rep(FALSE, nrow(opt))
  } else {
    opt$is_missing <- as.logical(opt$is_missing)
    opt$is_missing[is.na(opt$is_missing)] <- FALSE
  }
  lang_cols <- if (length(langs) > 0L) paste0("option_label_", langs) else character()
  extra_opt_lang <- setdiff(
    grep("^option_label_", names(opt), value = TRUE),
    lang_cols
  )
  all_cols <- c(
    "option_code",
    "option_label",
    lang_cols,
    extra_opt_lang,
    "option_order",
    "is_missing"
  )
  extra <- setdiff(names(opt), all_cols)
  opt[, c(all_cols, extra), drop = FALSE]
}

parse_bound_value <- function(val, type) {
  if (is.null(type) || length(type) == 0L || is.na(type)) return(NULL)
  if (is.null(val) || length(val) == 0L || is.na(val) || !nzchar(trimws(as.character(val)))) {
    return(NULL)
  }
  s <- trimws(as.character(val))
  if (type %in% c("integer", "decimal")) {
    num <- suppressWarnings(as.numeric(s))
    return(if (is.na(num) || !is.finite(num)) NULL else num)
  }
  if (type == "date") {
    d <- tryCatch(suppressWarnings(as.Date(s)), error = function(e) NA)
    return(if (length(d) != 1L || is.na(d)) NULL else d)
  }
  if (type == "datetime") {
    dt <- tryCatch(
      suppressWarnings(as.POSIXct(gsub("T", " ", s), tz = "UTC")),
      error = function(e) NA
    )
    return(if (length(dt) != 1L || is.na(dt)) NULL else dt)
  }
  NULL
}

detect_dict_langs <- function(dict) {
  var_langs <- sub("^label_", "", grep("^label_.+", names(dict), value = TRUE))
  opt_langs <- character()
  if ("options" %in% names(dict) && is.list(dict$options)) {
    for (o in dict$options) {
      if (is.data.frame(o)) {
        ol <- sub("^option_label_", "", grep("^option_label_.+", names(o), value = TRUE))
        opt_langs <- union(opt_langs, ol)
      }
    }
  }
  meta_langs <- dict_meta(dict)$languages %||% character()
  unique(c(meta_langs, var_langs, opt_langs))
}

resolve_label_col <- function(cols, prefix, lang = NULL) {
  if (!is.null(lang) && nzchar(lang)) {
    target <- paste0(prefix, "_", lang)
    if (target %in% cols) return(target)
  }
  if (prefix %in% cols) return(prefix)
  candidates <- grep(paste0("^", prefix, "_"), cols, value = TRUE)
  if (length(candidates) > 0L) candidates[1L] else NULL
}

# Topological sort over character nodes given named list of dependencies.
# Breaks cycles deterministically with a warning.
topo_sort <- function(nodes, deps, warn_label = "items") {
  nodes <- unique(as.character(nodes))
  if (length(nodes) <= 1L) return(nodes)
  deps <- lapply(nodes, function(nd) intersect(unique(deps[[nd]] %||% character()), setdiff(nodes, nd)))
  names(deps) <- nodes

  ordered <- character()
  remaining <- nodes
  while (length(remaining) > 0L) {
    ready <- remaining[vapply(remaining, function(nd) all(deps[[nd]] %in% ordered), logical(1))]
    if (length(ready) == 0L) {
      warning(
        sprintf("Circular dependency detected among %s (%s); falling back to input order.",
                warn_label, paste(remaining, collapse = ", ")),
        call. = FALSE
      )
      ordered <- c(ordered, remaining)
      break
    }
    ordered <- c(ordered, ready)
    remaining <- setdiff(remaining, ready)
  }
  ordered
}
