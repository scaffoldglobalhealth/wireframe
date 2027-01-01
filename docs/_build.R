# Build script for the wireframe Quarto documentation site.
# Run from the repository root (`Rscript docs/_build.R`) or from `docs/`.
# 1. Generates R API reference .qmd files into docs/reference/ via {pkgsite}.
# 2. Syncs language-agnostic specs from spec/ into docs/spec/_*.md partials.

if (file.exists("DESCRIPTION") && dir.exists("docs")) {
  repo_root <- normalizePath(".", mustWork = TRUE)
} else if (file.exists("../DESCRIPTION") && file.exists("_quarto.yml")) {
  repo_root <- normalizePath("..", mustWork = TRUE)
} else {
  stop("Run docs/_build.R from the repository root or the docs/ directory.")
}

docs_dir <- file.path(repo_root, "docs")
ref_dir <- file.path(docs_dir, "reference")
spec_src_dir <- file.path(repo_root, "spec")
spec_out_dir <- file.path(docs_dir, "spec")

dir.create(ref_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(spec_out_dir, recursive = TRUE, showWarnings = FALSE)

# 1. Generate API reference pages via pkgsite
if (!requireNamespace("pkgsite", quietly = TRUE)) {
  stop("Package 'pkgsite' is required. Install with install.packages('pkgsite').")
}

old_wd <- setwd(docs_dir)
on.exit(setwd(old_wd), add = TRUE)

message("Generating API reference via pkgsite...")
pkgsite::write_reference(
  pkg = repo_root,
  target_folder = ref_dir,
  quarto_file_path = docs_dir
)

# Work around pkgsite 0.1.0 emitting unescaped `[[.method()](...)` links for
# `[` S3 methods in reference/index.qmd.
ref_index_path <- file.path(ref_dir, "index.qmd")
if (file.exists(ref_index_path)) {
  ref_index_lines <- readLines(ref_index_path, warn = FALSE, encoding = "UTF-8")
  fixed_lines <- gsub("[[.", "[\\[.", ref_index_lines, fixed = TRUE)
  if (!identical(fixed_lines, ref_index_lines)) {
    writeLines(fixed_lines, ref_index_path, useBytes = TRUE)
    message("Escaped S3 `[` alias link(s) in docs/reference/index.qmd")
  }
}

# 2. Sync language-agnostic spec Markdown files into underscore-prefixed partials
#    (Quarto disallows {{< include >}} outside the project root).
sync_spec <- function(src_name, out_name, replacements = list()) {
  src_path <- file.path(spec_src_dir, src_name)
  out_path <- file.path(spec_out_dir, out_name)
  if (!file.exists(src_path)) {
    stop("Missing spec source file: ", src_path)
  }
  lines <- readLines(src_path, warn = FALSE, encoding = "UTF-8")

  # Strip leading H1 line and any immediately following blank lines
  if (length(lines) > 0 && grepl("^#\\s+", lines[1])) {
    lines <- lines[-1]
    while (length(lines) > 0 && !nzchar(trimws(lines[1]))) {
      lines <- lines[-1]
    }
  }

  for (pattern in names(replacements)) {
    lines <- gsub(pattern, replacements[[pattern]], lines, fixed = TRUE)
  }

  writeLines(lines, out_path, useBytes = TRUE)
  message("Synced ", src_name, " -> docs/spec/", out_name)
}

sync_spec(
  "canonical-schema.md",
  "_canonical-schema.md",
  replacements = list("](expr-dsl.md)" = "](expr-dsl.qmd)")
)
sync_spec("expr-dsl.md", "_expr-dsl.md")
sync_spec(
  "assoc-schema.md",
  "_assoc-schema.md",
  replacements = list(
    "](canonical-schema.md)" = "](canonical-schema.qmd)",
    "](expr-dsl.md)" = "](expr-dsl.qmd)"
  )
)

message("Done.")
