test_that("new_wireframe_assoc creates a valid association object", {
  a <- new_wireframe_assoc()
  expect_s3_class(a, "wireframe_assoc")
  expect_equal(a$schema_version, "0.1")
  expect_false(a$privacy$sanitised)
  expect_named(a$privacy$audit, c("table", "name", "action", "detail"))
  expect_true(validate_assoc(assoc_test_object(), error = FALSE)$valid)
  expect_silent(validate_assoc(assoc_test_object()))
})

test_that("validate_assoc rejects malformed association objects", {
  a <- assoc_test_object()

  bad_version <- a
  bad_version$schema_version <- "9.9"
  expect_error(validate_assoc(bad_version), "Unsupported association schema version")

  bad_probs <- a
  bad_probs$tables$main$marginals$categories[[1]]$probability <- c(0.2, 0.2)
  expect_error(validate_assoc(bad_probs), "probabilities must sum to 1")

  bad_quant <- a
  bad_quant$tables$main$marginals$quantiles[[2]]$probs <- c(0, 0.5, 0.25, 0.75, 0.95, 1, 1)
  expect_error(validate_assoc(bad_quant), "quantile")

  bad_qlen <- a
  bad_qlen$tables$main$marginals$quantiles[[2]]$values <- c(1, 2, 3)
  expect_error(validate_assoc(bad_qlen), "quantile")

  bad_cor <- a
  bad_cor$tables$main$associations$latent_correlation[1] <- 1.5
  expect_error(validate_assoc(bad_cor), "latent_correlation")

  dup <- a
  dup$tables$main$marginals <- dplyr::bind_rows(
    dup$tables$main$marginals,
    dup$tables$main$marginals[1, , drop = FALSE]
  )
  expect_error(validate_assoc(dup), "Duplicate")

  unknown <- a
  unknown$tables$main$associations$to[1] <- "missing_var"
  expect_error(validate_assoc(unknown), "Unknown variable")

  d <- assoc_test_dict()
  bad_dict <- a
  bad_dict$tables$main$marginals$name[2] <- "not_in_dict"
  expect_error(validate_assoc(bad_dict, d), "dictionary|Unknown variable")
})

test_that("write_assoc and read_assoc round-trip YAML", {
  a <- assoc_test_object()
  a$tables$main$associations$measure[1] <- NA_character_
  a$tables$main$associations$estimate[1] <- NA_real_
  a$privacy$audit <- tibble::tibble(
    table = "main", name = "phone", action = "sanitised_assoc",
    detail = "Removed marginal; removed 2 association(s)"
  )
  a$tables$main$marginals <- dplyr::bind_rows(
    a$tables$main$marginals,
    tibble::tibble(
      name = "date_var",
      type = "date",
      missing_rate = 0,
      categories = list(tibble::tibble(code = character(), probability = numeric())),
      quantiles = list(list(
        probs = c(0, 0.5, 1),
        values = c("2025-01-01", "2025-06-15", "2025-12-31")
      ))
    )
  )
  path <- tempfile(fileext = ".yaml")
  on.exit(unlink(path), add = TRUE)

  expect_invisible(write_assoc(a, path))
  expect_true(file.exists(path))
  b <- read_assoc(path)
  expect_s3_class(b, "wireframe_assoc")
  expect_equal(b$tables$main$marginals$name, a$tables$main$marginals$name)
  expect_equal(b$tables$main$marginals$quantiles[[5]], a$tables$main$marginals$quantiles[[5]])
  expect_equal(b$tables$main$associations$latent_correlation, a$tables$main$associations$latent_correlation)
  expect_true(is.na(b$tables$main$associations$measure[1]))
  expect_true(is.na(b$tables$main$associations$estimate[1]))
  expect_equal(b$privacy$audit, a$privacy$audit)

  expect_error(read_assoc(tempfile()), "not found|File")
})

test_that("read_assoc and write_assoc reject malformed files", {
  expect_error(write_assoc(list(), tempfile()), "wireframe_assoc|association")
  expect_error(read_assoc(tempfile()), "not found|File")

  path <- tempfile(fileext = ".yaml")
  on.exit(unlink(path), add = TRUE)
  writeLines("schema_version: \"9.9\"\ntables: {}\nprivacy: {}", path)
  expect_error(read_assoc(path), "Unsupported association schema version")
})

test_that("assoc schema example validates and reads", {
  path <- testthat::test_path("testdata", "assoc-example.yaml")
  a <- read_assoc(path)
  expect_s3_class(a, "wireframe_assoc")
  expect_true(validate_assoc(a, error = FALSE)$valid)

  skip_if_not_installed("jsonlite")
  schema <- jsonlite::fromJSON(testthat::test_path("testdata", "assoc-schema.json"))
  expect_equal(schema[["$schema"]], "https://json-schema.org/draft/2020-12/schema")
})

test_that("gen_assoc extracts marginals and associations from data", {
  d <- assoc_test_dict()
  df <- assoc_test_data()
  probs <- seq(0, 1, by = 0.05)
  a <- gen_assoc(df, d)

  expect_s3_class(a, "wireframe_assoc")
  expect_equal(a$schema_version, "0.1")
  expect_equal(names(a$tables), "main")
  expect_true(validate_assoc(a, d, error = FALSE)$valid)

  marg <- a$tables$main$marginals
  expect_setequal(marg$name, c("age", "sex", "exposure", "hospitalised", "onset", "pregnant", "phone"))
  expect_false("case_id" %in% marg$name)
  expect_false("notes" %in% marg$name)

  sex_m <- marg[marg$name == "sex", , drop = FALSE]
  expect_equal(sex_m$type, "select_one")
  expect_equal(sex_m$categories[[1]]$code, c("f", "m"))
  expect_equal(
    sex_m$categories[[1]]$probability,
    as.numeric(table(factor(df$sex, levels = c("f", "m"))) / sum(!is.na(df$sex)))
  )
  expect_equal(sum(sex_m$categories[[1]]$probability), 1)

  age_m <- marg[marg$name == "age", , drop = FALSE]
  expect_equal(age_m$quantiles[[1]]$probs, probs)
  expect_equal(
    age_m$quantiles[[1]]$values,
    as.numeric(stats::quantile(df$age, probs = probs, na.rm = TRUE, names = FALSE, type = 7))
  )
  expect_equal(marg$missing_rate[marg$name == "onset"], mean(is.na(df$onset)))

  asso <- a$tables$main$associations
  # sex is constant among complete sex/pregnant rows (pregnant is skipped),
  # so that pair has zero variance and is omitted.
  expect_equal(nrow(asso), choose(length(marg$name), 2) - 1L)
  expect_true(all(asso$from %in% marg$name & asso$to %in% marg$name))
  expect_true(all(is.finite(asso$latent_correlation)))
  expect_true(all(abs(asso$latent_correlation) <= 1))
  pair_row <- function(x, y) asso[(asso$from == x & asso$to == y) | (asso$from == y & asso$to == x), , drop = FALSE]
  expect_gt(pair_row("age", "exposure")$latent_correlation, 0)
  expect_gt(pair_row("age", "hospitalised")$latent_correlation, 0)

  eh <- pair_row("exposure", "hospitalised")
  expect_equal(eh$measure, "odds_ratio")
  expect_true(is.finite(eh$estimate))
  ao <- pair_row("age", "onset")
  expect_equal(ao$measure, "spearman")
  expect_true(is.finite(ao$estimate))

  # No free-text values from notes are leaked
  wire <- yaml::as.yaml(assoc_to_wire(a))
  expect_false(grepl("note-1", wire, fixed = TRUE))

  # Deterministic extraction
  expect_identical(gen_assoc(df, d), a)
})

test_that("gen_assoc validates inputs and handles degenerate data", {
  d <- assoc_test_dict()
  df <- assoc_test_data(n = 80L)

  d_multi <- new_wireframe_dict(tibble::tibble(
    table = c("a", "b"), name = c("x", "y"), type = c("integer", "integer")
  ))
  expect_error(gen_assoc(df, d_multi), "single-table")

  df_missing <- df
  df_missing$age <- NULL
  expect_error(gen_assoc(df_missing, d), "Missing column")

  df_bad <- df
  df_bad$sex[1] <- "not_a_code"
  expect_error(gen_assoc(df_bad, d), "Unknown option")

  expect_error(gen_assoc(df, d, quantile_probs = "x"), "quantile_probs")
  expect_error(gen_assoc(df, d, quantile_probs = 0.5), "quantile_probs")
  expect_error(gen_assoc(df, d, quantile_probs = c(-0.1, 0.5)), "quantile_probs")
  expect_error(gen_assoc(df, d, quantile_probs = c(0, 0.5, 0.5, 1)), "quantile_probs")

  tiny <- tibble::tibble(
    a = rep(1L, 4),
    b = c(NA_integer_, NA_integer_, NA_integer_, NA_integer_),
    c = rep("yes", 4),
    d = c(TRUE, FALSE, TRUE, FALSE)
  )
  d_tiny <- new_wireframe_dict(tibble::tibble(
    name = c("a", "b", "c", "d"),
    type = c("integer", "integer", "select_one", "boolean"),
    options = list(
      tibble::tibble(), tibble::tibble(),
      tibble::tibble(option_code = "yes", option_label = "Yes", option_order = 1L),
      tibble::tibble()
    )
  ))
  at <- gen_assoc(tiny, d_tiny)
  expect_true(validate_assoc(at, d_tiny, error = FALSE)$valid)
  if (nrow(at$tables$main$associations) > 0L) {
    expect_true(all(is.finite(at$tables$main$associations$latent_correlation)))
  }

  R <- matrix(c(1, 0.9, -0.9, 0.9, 1, 0.9, -0.9, 0.9, 1), 3, byrow = TRUE)
  Rpd <- assoc_nearest_pd(R)
  expect_equal(Rpd, t(Rpd))
  expect_equal(unname(diag(Rpd)), rep(1, 3))
  expect_gte(min(eigen(Rpd, symmetric = TRUE)$values), -1e-8)
})

test_that("suggest_assoc_sanitisation reviews dictionary PII candidates", {
  d <- assoc_test_dict()
  a <- gen_assoc(assoc_test_data(), d)
  sugs <- suggest_assoc_sanitisation(a, d)

  expect_s3_class(sugs, "tbl_df")
  expect_named(sugs, c("id", "table", "name", "reason", "note"))
  expect_type(sugs$id, "integer")
  expect_type(sugs$table, "character")
  expect_type(sugs$name, "character")
  expect_type(sugs$reason, "character")
  expect_type(sugs$note, "character")
  expect_true("phone" %in% sugs$name)
  expect_false("age" %in% sugs$name)
  expect_equal(sugs$id, seq_len(nrow(sugs)))
  expect_true(all(grepl("marginal", sugs$note)))
  expect_true(all(grepl("association", sugs$note)))
  expect_false(any(grepl("threshold|cell", sugs$reason, ignore.case = TRUE)))

  # Tiny category probability is not automatically suggested
  a2 <- a
  idx <- which(a2$tables$main$marginals$name == "hospitalised")
  a2$tables$main$marginals$categories[[idx]] <- tibble::tibble(
    code = c("false", "true"), probability = c(0.999, 0.001)
  )
  expect_false("hospitalised" %in% suggest_assoc_sanitisation(a2, d)$name)

  # Empty suggestion table has the same columns/types
  d_small <- new_wireframe_dict(tibble::tibble(
    name = c("age", "sex"),
    type = c("integer", "select_one"),
    options = list(
      tibble::tibble(),
      tibble::tibble(option_code = c("f", "m"), option_label = c("F", "M"), option_order = 1:2)
    )
  ))
  a_small <- gen_assoc(tibble::tibble(age = c(10L, 20L, 30L), sex = c("f", "m", "f")), d_small)
  empty <- suggest_assoc_sanitisation(a_small, d_small)
  expect_equal(nrow(empty), 0L)
  expect_named(empty, c("id", "table", "name", "reason", "note"))
})

test_that("apply_assoc_sanitisation removes selected variables and records audit", {
  d <- assoc_test_dict()
  a <- gen_assoc(assoc_test_data(), d)
  sugs <- suggest_assoc_sanitisation(a, d)
  phone_row <- sugs[sugs$name == "phone", , drop = FALSE]
  expect_equal(nrow(phone_row), 1L)

  before_phone <- sum(a$tables$main$associations$from == "phone" |
                        a$tables$main$associations$to == "phone")
  out <- apply_assoc_sanitisation(a, phone_row)

  marg_names <- out$tables$main$marginals$name
  expect_false("phone" %in% marg_names)
  expect_true("age" %in% marg_names)
  expect_true("hospitalised" %in% marg_names)
  expect_false(any(out$tables$main$associations$from == "phone" |
                     out$tables$main$associations$to == "phone"))
  expect_true(any(out$tables$main$associations$from == "age" &
                    out$tables$main$associations$to == "hospitalised"))
  expect_true(out$privacy$sanitised)
  expect_equal(nrow(out$privacy$audit), 1L)
  expect_equal(out$privacy$audit$table, "main")
  expect_equal(out$privacy$audit$name, "phone")
  expect_equal(out$privacy$audit$action, "sanitised_assoc")
  expect_true(grepl("Removed marginal", out$privacy$audit$detail))
  expect_true(grepl(as.character(before_phone), out$privacy$audit$detail))
  expect_true(validate_assoc(out, d, error = FALSE)$valid)

  # Character selection works, existing audit rows are kept
  out2 <- apply_assoc_sanitisation(out, "age")
  expect_equal(nrow(out2$privacy$audit), 2L)
  expect_equal(out2$privacy$audit$name, c("phone", "age"))
  expect_error(apply_assoc_sanitisation(out, "phone"), "not found")
})

test_that("apply_assoc_sanitisation validates selections", {
  d <- assoc_test_dict()
  a <- gen_assoc(assoc_test_data(), d)

  expect_error(apply_assoc_sanitisation(a, "not_a_var"), "not found")
  expect_error(apply_assoc_sanitisation(a, character()), "non-empty")
  expect_error(apply_assoc_sanitisation(a, c("phone", NA)), "non-empty|missing|blank")
  expect_error(
    apply_assoc_sanitisation(a, data.frame(table = "main", name = "phone"), table = "main"),
    "table"
  )
  expect_error(apply_assoc_sanitisation(a, "phone", table = "other"), "not found|not in")
  expect_error(apply_assoc_sanitisation(list(), "phone"), "wireframe_assoc|Invalid")
  expect_error(suggest_assoc_sanitisation(a, list()), "Invalid wireframe_dict|dictionary")
})

test_that("validate_assoc handles invalid date quantiles without crashing", {
  a <- assoc_test_object()
  a$tables$main$marginals <- dplyr::bind_rows(
    a$tables$main$marginals,
    tibble::tibble(
      name = c("d1", "d2"),
      type = c("date", "datetime"),
      missing_rate = c(0, 0),
      categories = list(tibble::tibble(code = character(), probability = numeric()),
                        tibble::tibble(code = character(), probability = numeric())),
      quantiles = list(
        list(probs = c(0, 1), values = c("not-a-date", "2025-12-31")),
        list(probs = c(0, 1), values = c(NA_character_, "2025-12-31T00:00:00"))
      )
    )
  )
  expect_error(validate_assoc(a), "valid ISO date")
  expect_error(validate_assoc(a), "valid ISO datetime")
})

test_that("validate_assoc checks boolean and dictionary option codes", {
  d <- assoc_test_dict()
  a <- assoc_test_object()

  bad_opt <- a
  idx <- which(bad_opt$tables$main$marginals$name == "sex")
  bad_opt$tables$main$marginals$categories[[idx]] <- tibble::tibble(
    code = c("f", "unknown"), probability = c(0.52, 0.48)
  )
  expect_error(validate_assoc(bad_opt, d), "dictionary options|code")

  d_missing_opt <- d
  opt_idx <- which(d_missing_opt$name == "sex")
  opt <- d_missing_opt$options[[opt_idx]]
  opt$is_missing <- c(FALSE, TRUE)
  d_missing_opt$options[[opt_idx]] <- opt
  expect_error(validate_assoc(a, d_missing_opt), "dictionary options|code")

  bad_bool <- a
  bidx <- which(bad_bool$tables$main$marginals$name == "hospitalised")
  bad_bool$tables$main$marginals$categories[[bidx]] <- tibble::tibble(
    code = c("no", "yes"), probability = c(0.6, 0.4)
  )
  expect_error(validate_assoc(bad_bool), "boolean|true|false")
})

test_that("write_assoc preserves numeric precision under low digits option", {
  old <- options(digits = 3)
  on.exit(options(old), add = TRUE)
  a <- assoc_test_object()
  idx <- which(a$tables$main$marginals$name == "sex")
  a$tables$main$marginals$categories[[idx]]$probability <- c(1 / 3, 2 / 3)
  a$tables$main$associations$latent_correlation[1] <- 0.123456789
  path <- tempfile(fileext = ".yaml")
  on.exit(unlink(path), add = TRUE)
  write_assoc(a, path)
  b <- read_assoc(path)
  expect_equal(b$tables$main$marginals$categories[[idx]]$probability, c(1 / 3, 2 / 3))
  expect_equal(b$tables$main$associations$latent_correlation[1], 0.123456789)
})

test_that("read_assoc rejects structurally malformed files", {
  make_bad <- function(text) {
    p <- tempfile(fileext = ".yaml")
    writeLines(text, p)
    p
  }
  paths <- character()
  on.exit(unlink(paths), add = TRUE)

  p1 <- make_bad("schema_version: '0.1'\nprivacy:\n  sanitised: false\n  audit: []\n")
  paths <- c(paths, p1)
  expect_error(read_assoc(p1), "tables")

  p2 <- make_bad(paste(
    "schema_version: '0.1'",
    "tables:",
    "  main:",
    "    marginals: []",
    "    associations: []",
    sep = "\n"
  ))
  paths <- c(paths, p2)
  expect_error(read_assoc(p2), "privacy")

  p3 <- make_bad("schema_version: '0.1'\ntables: []\nprivacy:\n  sanitised: false\n  audit: []\n")
  paths <- c(paths, p3)
  expect_error(read_assoc(p3), "tables")

  p4 <- make_bad(paste(
    "schema_version: '0.1'",
    "tables:",
    "  - main",
    "privacy:",
    "  sanitised: false",
    "  audit: []",
    sep = "\n"
  ))
  paths <- c(paths, p4)
  expect_error(read_assoc(p4), "tables")

  p5 <- make_bad(paste(
    "schema_version: '0.1'",
    "tables:",
    "  main:",
    "    marginals:",
    "      - foo",
    "    associations: []",
    "privacy:",
    "  sanitised: false",
    "  audit: []",
    sep = "\n"
  ))
  paths <- c(paths, p5)
  expect_error(read_assoc(p5), "marginal")

  p6 <- make_bad(paste(
    "schema_version: '0.1'",
    "tables:",
    "  main:",
    "    marginals: []",
    "    associations: []",
    "privacy:",
    "  sanitised: 'false'",
    "  audit: []",
    sep = "\n"
  ))
  paths <- c(paths, p6)
  expect_error(read_assoc(p6), "sanitised|TRUE or FALSE")

  p7 <- make_bad(paste(
    "schema_version: '0.1'",
    "tables:",
    "  main:",
    "    marginals:",
    "      - name: b",
    "        type: boolean",
    "        missing_rate: 0",
    "        categories:",
    "          - {code: null, probability: 1}",
    "    associations: []",
    "privacy:",
    "  sanitised: false",
    "  audit: []",
    sep = "\n"
  ))
  paths <- c(paths, p7)
  expect_error(read_assoc(p7), "code|boolean|empty")

  p8 <- make_bad(paste(
    "schema_version: '0.1'",
    "tables:",
    "  main:",
    "    marginals:",
    "      - name: d",
    "        type: date",
    "        missing_rate: 0",
    "        quantiles:",
    "          probs: [0, 1]",
    "          values: ['not-a-date', '2025-12-31']",
    "    associations: []",
    "privacy:",
    "  sanitised: false",
    "  audit: []",
    sep = "\n"
  ))
  paths <- c(paths, p8)
  expect_error(read_assoc(p8), "valid ISO date")
})

test_that("gen_assoc handles cumulative probability floating-point overshoot", {
  d <- new_wireframe_dict(tibble::tibble(
    name = c("grp", "outcome"),
    type = c("select_one", "select_one"),
    options = list(
      tibble::tibble(
        option_code = c("a", "b", "c"),
        option_label = c("A", "B", "C"),
        option_order = 1:3
      ),
      tibble::tibble(
        option_code = c("yes", "no"),
        option_label = c("Yes", "No"),
        option_order = 1:2
      )
    )
  ))
  df <- tibble::tibble(
    grp = c(rep("a", 9), rep("b", 18), rep("c", 1)),
    outcome = rep(c("yes", "no"), length.out = 28)
  )
  expect_silent(a <- gen_assoc(df, d))
  asso <- a$tables$main$associations
  expect_equal(nrow(asso), 1L)
  expect_true(is.finite(asso$latent_correlation[1]))
})

test_that("gen_assoc stores projected positive-definite correlations", {
  fixture <- assoc_indefinite_data()
  a <- gen_assoc(fixture$data, fixture$dict)
  asso <- a$tables$main$associations
  expect_equal(nrow(asso), 3L)
  vars <- a$tables$main$marginals$name
  R <- diag(1, length(vars), length(vars))
  dimnames(R) <- list(vars, vars)
  for (i in seq_len(nrow(asso))) {
    R[asso$from[i], asso$to[i]] <- asso$latent_correlation[i]
    R[asso$to[i], asso$from[i]] <- asso$latent_correlation[i]
  }
  expect_gte(min(eigen(R, symmetric = TRUE)$values), -1e-8)
})

test_that("write_assoc/read_assoc round-trip the full object from data", {
  d <- assoc_test_dict()
  df <- assoc_test_data(n = 160L, seed = 909L)
  a <- gen_assoc(df, d)
  path <- tempfile(fileext = ".yaml")
  on.exit(unlink(path), add = TRUE)
  write_assoc(a, path)
  b <- read_assoc(path)
  expect_equal(b, a)

  a0 <- assoc_test_object()
  write_assoc(a0, path)
  expect_equal(read_assoc(path), a0)
})

test_that("gen_assoc accepts Date columns for datetime dictionary variables", {
  d <- new_wireframe_dict(tibble::tibble(
    name = "started",
    type = "datetime"
  ))
  df <- tibble::tibble(started = as.Date(c("2025-01-01", "2025-01-02", NA)))
  a <- gen_assoc(df, d)
  expect_true(validate_assoc(a, d, error = FALSE)$valid)
  q <- a$tables$main$marginals$quantiles[[1]]
  expect_match(q$values[1], "^2025-01-01T00:00:00$")
  expect_match(q$values[length(q$values)], "^2025-01-02T00:00:00$")
  expect_true(all(grepl("^2025-01-0[12]T", q$values)))
})

test_that("validate_assoc requires non-empty tables, unique table names, and valid audit/estimate", {
  expect_error(validate_assoc(new_wireframe_assoc()), "at least one table|tables")

  dup_tbl <- assoc_test_object()
  dup_tbl$tables <- list(main = dup_tbl$tables$main, main = dup_tbl$tables$main)
  expect_error(validate_assoc(dup_tbl), "unique table|Duplicate")

  bad_est <- assoc_test_object()
  bad_est$tables$main$associations$estimate[1] <- Inf
  expect_error(validate_assoc(bad_est), "estimate|finite")

  bad_audit <- assoc_test_object()
  bad_audit$privacy$audit <- tibble::tibble(
    table = "", name = "x", action = "sanitised_assoc", detail = "d"
  )
  expect_error(validate_assoc(bad_audit), "audit")

  bad_bool_case <- assoc_test_object()
  idx <- which(bad_bool_case$tables$main$marginals$name == "hospitalised")
  bad_bool_case$tables$main$marginals$categories[[idx]] <- tibble::tibble(
    code = c("TRUE", "false"), probability = c(0.4, 0.6)
  )
  expect_error(validate_assoc(bad_bool_case), "boolean|true|false")
})

test_that("gen_assoc corrects mixed continuous-categorical latent correlation", {
  d <- new_wireframe_dict(tibble::tibble(
    name = c("x", "y"),
    type = c("decimal", "select_one"),
    options = list(
      tibble::tibble(),
      tibble::tibble(option_code = c("no", "yes"), option_label = c("No", "Yes"), option_order = 1:2)
    )
  ))
  df <- assoc_with_seed(55L, {
    n <- 4000L
    z1 <- stats::rnorm(n)
    z2 <- 0.5 * z1 + sqrt(1 - 0.25) * stats::rnorm(n)
    tibble::tibble(x = z1, y = ifelse(z2 > 0, "yes", "no"))
  })
  a <- gen_assoc(df, d)
  rho <- a$tables$main$associations$latent_correlation[1]
  expect_lt(abs(rho - 0.5), 0.12)
})

test_that("gen_assoc calibrates multi-level categorical pairs", {
  d <- new_wireframe_dict(tibble::tibble(
    name = c("a", "b"),
    type = c("select_one", "select_one"),
    options = list(
      tibble::tibble(option_code = c("l1", "l2", "l3"), option_label = c("L1", "L2", "L3"), option_order = 1:3),
      tibble::tibble(option_code = c("m1", "m2", "m3"), option_label = c("M1", "M2", "M3"), option_order = 1:3)
    )
  ))
  df <- assoc_with_seed(66L, {
    n <- 3000L
    z1 <- stats::rnorm(n)
    z2 <- 0.6 * z1 + sqrt(1 - 0.36) * stats::rnorm(n)
    a <- cut(z1, breaks = c(-Inf, stats::qnorm(1 / 3), stats::qnorm(2 / 3), Inf), labels = c("l1", "l2", "l3"))
    b <- cut(z2, breaks = c(-Inf, stats::qnorm(1 / 3), stats::qnorm(2 / 3), Inf), labels = c("m1", "m2", "m3"))
    tibble::tibble(a = as.character(a), b = as.character(b))
  })
  assoc <- gen_assoc(df, d)
  rho <- assoc$tables$main$associations$latent_correlation[1]
  expect_lt(abs(rho - 0.6), 0.15)
  s <- gen_data(d, n = 3000L, assoc = assoc, seed = 11L)
  v_obs <- assoc_cramers_v(s$a, s$b)
  expect_lt(abs(v_obs - assoc$tables$main$associations$estimate[1]), 0.1)
})

test_that("assoc_project_stored_correlations preserves omitted zero pairs and PD", {
  R <- matrix(c(1, 0.9, 0, 0.9, 1, 0.9, 0, 0.9, 1), 3, byrow = TRUE)
  present <- matrix(c(FALSE, TRUE, FALSE, TRUE, FALSE, TRUE, FALSE, TRUE, FALSE), 3, byrow = TRUE)
  out <- assoc_project_stored_correlations(R, present)
  expect_equal(unname(diag(out)), rep(1, 3))
  expect_equal(out[1, 3], 0)
  expect_equal(out[3, 1], 0)
  expect_equal(out, t(out))
  expect_gte(min(eigen(out, symmetric = TRUE)$values), -1e-8)
  expect_true(all(abs(out[present]) <= 0.99 + 1e-12))
})

test_that("gen_assoc handles malformed YAML safely and strictly", {
  make_bad <- function(text) {
    p <- tempfile(fileext = ".yaml")
    writeLines(text, p)
    p
  }
  paths <- character()
  on.exit(unlink(paths), add = TRUE)
  cases <- list(
    c("code vector", paste(
      "schema_version: '0.1'", "tables:", "  main:", "    marginals:",
      "      - name: x", "        type: select_one", "        missing_rate: 0",
      "        categories:", "          - {code: [a, b], probability: 1}",
      "    associations: []", "privacy:", "  sanitised: false", "  audit: []", sep = "\n")),
    c("null quantile", paste(
      "schema_version: '0.1'", "tables:", "  main:", "    marginals:",
      "      - name: x", "        type: decimal", "        missing_rate: 0",
      "        quantiles:", "          probs: [0, null]", "          values: [1, 2]",
      "    associations: []", "privacy:", "  sanitised: false", "  audit: []", sep = "\n")),
    c("null audit", paste(
      "schema_version: '0.1'", "tables:", "  main:", "    marginals: []",
      "    associations: []", "privacy:", "  sanitised: false", "  audit:",
      "    - table: null", "      name: x", "      action: a", "      detail: d", sep = "\n")),
    c("unknown key", paste(
      "schema_version: '0.1'", "tables:", "  main:", "    marginals: []",
      "    associations: []", "privacy:", "  sanitised: false", "  audit: []",
      "  extra: 1", sep = "\n")),
    c("categorical quantiles", paste(
      "schema_version: '0.1'", "tables:", "  main:", "    marginals:",
      "      - name: x", "        type: select_one", "        missing_rate: 0",
      "        categories:", "          - {code: a, probability: 1}",
      "        quantiles:", "          probs: [0, 1]", "          values: [1, 2]",
      "    associations: []", "privacy:", "  sanitised: false", "  audit: []", sep = "\n")),
    c("continuous categories", paste(
      "schema_version: '0.1'", "tables:", "  main:", "    marginals:",
      "      - name: x", "        type: decimal", "        missing_rate: 0",
      "        categories:", "          - {code: a, probability: 1}",
      "        quantiles:", "          probs: [0, 1]", "          values: [1, 2]",
      "    associations: []", "privacy:", "  sanitised: false", "  audit: []", sep = "\n")),
    c("string probability", paste(
      "schema_version: '0.1'", "tables:", "  main:", "    marginals:",
      "      - name: x", "        type: select_one", "        missing_rate: 0",
      "        categories:", "          - {code: a, probability: abc}",
      "    associations: []", "privacy:", "  sanitised: false", "  audit: []", sep = "\n"))
  )
  for (i in seq_along(cases)) {
    p <- make_bad(cases[[i]][2])
    paths <- c(paths, p)
    expect_error(read_assoc(p), "Association|Invalid|must|[Uu]nknown|quantile|categories|audit|probability")
  }
})

test_that("read_assoc supports unquoted yes/no codes and numeric schema version", {
  p <- tempfile(fileext = ".yaml")
  on.exit(unlink(p), add = TRUE)
  writeLines(paste(
    "schema_version: 0.1", "tables:", "  main:", "    marginals:",
    "      - name: phone", "        type: select_one", "        missing_rate: 0",
    "        categories:",
    "          - {code: yes, probability: 0.4}",
    "          - {code: no, probability: 0.6}",
    "    associations: []", "privacy:", "  sanitised: false", "  audit: []", sep = "\n"), p)
  a <- read_assoc(p)
  expect_equal(a$tables$main$marginals$categories[[1]]$code, c("yes", "no"))
})

test_that("gen_assoc handles date/datetime coercion errors and non-finite values", {
  d_date <- new_wireframe_dict(tibble::tibble(name = "d", type = "date"))
  df_bad_date <- tibble::tibble(d = c("not-a-date", "2025-01-01"))
  expect_error(gen_assoc(df_bad_date, d_date), "invalid date")

  d_dt <- new_wireframe_dict(tibble::tibble(name = "dt", type = "datetime"))
  df_mixed_dt <- tibble::tibble(dt = c("2025-01-01", "2025-01-02T14:30:00"))
  a_dt <- gen_assoc(df_mixed_dt, d_dt)
  q_dt <- a_dt$tables$main$marginals$quantiles[[1]]$values
  expect_true(any(grepl("14:30:00$", q_dt)))

  df_lt <- tibble::tibble(dt = as.POSIXlt(c("2025-01-01 00:00:00", "2025-01-02 01:00:00"), tz = "UTC"))
  expect_true(validate_assoc(gen_assoc(df_lt, d_dt), d_dt, error = FALSE)$valid)

  d_num <- new_wireframe_dict(tibble::tibble(name = "n", type = "decimal"))
  expect_error(gen_assoc(tibble::tibble(n = c(1, Inf)), d_num), "non-finite")
})

test_that("gen_assoc omits sanitised dictionary variables", {
  df <- assoc_test_data(n = 120L, seed = 12L)
  d <- assoc_test_dict()
  d_s <- apply_sanitisation(d, "phone")
  a <- gen_assoc(df, d_s)
  expect_false("phone" %in% a$tables$main$marginals$name)
  expect_true(validate_assoc(a, d_s, error = FALSE)$valid)
})

test_that("gen_data extrapolates custom interior quantile grids", {
  d <- new_wireframe_dict(tibble::tibble(name = "x", type = "decimal"))
  df <- tibble::tibble(x = seq(0, 100, length.out = 101))
  a <- gen_assoc(df, d, quantile_probs = c(0.25, 0.5, 0.75))
  expect_equal(a$tables$main$marginals$quantiles[[1]]$probs, c(0.25, 0.5, 0.75))
  s <- gen_data(d, n = 1000L, assoc = a, seed = 8L)
  expect_true(any(s$x < 25))
  expect_true(any(s$x > 75))
})

test_that("write_assoc omits NA meta values instead of emitting R tags", {
  a <- gen_assoc(assoc_test_data(n = 100L, seed = 13L), assoc_test_dict())
  p <- tempfile(fileext = ".yaml")
  on.exit(unlink(p), add = TRUE)
  write_assoc(a, p)
  txt <- paste(readLines(p), collapse = "\n")
  expect_false(grepl(".na.character", txt, fixed = TRUE))
  expect_equal(read_assoc(p), a)
})
