test_that("gen_dict infers types, bounds, relevance, and labelled metadata", {
  df <- tibble::tibble(
    case_id = sprintf("C_%03d", 1:20),
    age = c(1L:19L, NA_integer_),
    temp = seq(36.2, 40.0, by = 0.2),
    admitted = rep(c(TRUE, FALSE), 10),
    onset = seq.Date(as.Date("2025-01-01"), by = "day", length.out = 20),
    sex = rep(c("female", "male"), 10),
    pregnant = c(rep(c("yes", "no"), 5), rep(NA_character_, 10)),
    ward = factor(rep(c("A", "B"), 10), levels = c("B", "A"))
  )
  attr(df$age, "label") <- "Patient age"
  df$outcome <- c(rep(1L, 12), rep(2L, 8))
  attr(df$outcome, "label") <- "Final outcome"
  attr(df$outcome, "labels") <- c("Recovered" = 1L, "Died" = 2L, "Unknown" = 9L)
  attr(df$outcome, "na_values") <- 9L

  d <- gen_dict(df, id_cols = "case_id")
  expect_true(is_wireframe_dict(d))
  expect_silent(validate_dict(d))

  expect_equal(d$type[d$name == "case_id"], "text")
  expect_true(isTRUE(d$unique[d$name == "case_id"]))
  expect_equal(d$type[d$name == "age"], "integer")
  expect_equal(d$label[d$name == "age"], "Patient age")
  expect_equal(d$min[d$name == "age"], "1")
  expect_equal(d$max[d$name == "age"], "19")
  expect_equal(d$type[d$name == "temp"], "decimal")
  expect_equal(d$type[d$name == "admitted"], "boolean")
  expect_equal(d$type[d$name == "onset"], "date")
  expect_equal(d$relevant[d$name == "pregnant"], "sex == 'female'")
  expect_equal(d$options[[which(d$name == "ward")]]$option_code, c("B", "A"))

  out_opts <- d$options[[which(d$name == "outcome")]]
  expect_equal(out_opts$option_code, c("1", "2", "9"))
  expect_equal(out_opts$option_label, c("Recovered", "Died", "Unknown"))
  expect_equal(out_opts$is_missing, c(FALSE, FALSE, TRUE))
})

test_that("gen_dict handles named lists of data frames as multi-table dict", {
  tables <- list(
    linelist = tibble::tibble(id = c("A", "B"), age = c(10L, 20L)),
    lab = tibble::tibble(sample_id = c("S1", "S2"), positive = c(TRUE, FALSE))
  )
  d <- gen_dict(tables, id_cols = c("id", "sample_id"))
  expect_equal(unique(d$table), c("linelist", "lab"))
  expect_silent(validate_dict(d))
})

test_that("sanitise_dict masks PII, suppresses rare categories, and coarsens bounds", {
  df <- tibble::tibble(
    patient_name = c(rep("Alice", 2), rep("Bob", 2), rep("Carol", 27)),
    district = c(rep("North", 15), rep("South", 10), rep("RareA", 3), rep("RareB", 3)),
    age = c(3L, 12L, 25L, 47L, 83L, rep(30L, 26)),
    onset = as.Date(c("2025-03-14", "2025-05-19", rep("2025-04-01", 29)))
  )

  d <- gen_dict(df, constraints = TRUE)
  s <- sanitise_dict(d, x = df, min_count = 5L, quiet = TRUE)

  expect_true(isTRUE(dict_meta(s)$sanitised))
  audit <- dict_meta(s)$privacy_audit
  expect_true(is.data.frame(audit) && nrow(audit) > 0L)

  # PII options cleared
  expect_equal(nrow(s$options[[which(s$name == "patient_name")]]), 0L)
  expect_equal(s$type[s$name == "patient_name"], "text")

  # Rare categories collapsed into other_suppressed (3 + 3 = 6 >= 5)
  dist_codes <- s$options[[which(s$name == "district")]]$option_code
  expect_true("other_suppressed" %in% dist_codes)
  expect_false("RareA" %in% dist_codes)
  expect_false("RareB" %in% dist_codes)

  # Numeric bounds coarsened outward
  expect_lte(as.numeric(s$min[s$name == "age"]), 3)
  expect_gte(as.numeric(s$max[s$name == "age"]), 83)

  # Date bounds coarsened to month boundaries
  expect_equal(s$min[s$name == "onset"], "2025-03-01")
  expect_equal(s$max[s$name == "onset"], "2025-05-31")

  # privacy_audit MUST NOT leak raw pre-coarsening bounds or exact small counts
  audit_txt <- paste(audit$detail, collapse = " ")
  expect_false(grepl("83", audit_txt))
  expect_false(grepl("2025-03-14", audit_txt))
  expect_false(grepl("combined count", audit_txt))
})

test_that("gen_dict clean=TRUE + sanitise=TRUE still suppresses rare categories; x=NULL sets sanitised=FALSE", {
  df <- tibble::tibble(
    `Home District` = c(rep("North", 10), rep("South", 10), "TinyOne"),
    dob = as.Date(c("1990-04-12", rep("1985-01-01", 20))),
    hotel_type = c(rep("inn", 10), rep("hostel", 11)),
    full_name = paste0("Person_", seq_len(21))
  )
  # All-unique character col (full_name) becomes text, not select_one
  d <- gen_dict(df, clean = TRUE, sanitise = TRUE, min_count = 5L)
  expect_true(isTRUE(dict_meta(d)$sanitised))
  expect_equal(d$type[d$name == "full_name"], "text")
  expect_false("TinyOne" %in% d$options[[which(d$name == "home_district")]]$option_code)
  # dob flagged as PII -> bounds cleared; hotel_type NOT falsely flagged as PII
  expect_true(is.na(d$min[d$name == "dob"]))
  expect_true(is.na(d$max[d$name == "dob"]))
  expect_equal(d$type[d$name == "hotel_type"], "select_one")

  # Calling sanitise_dict with x = NULL warns and sets sanitised = FALSE
  d_raw <- gen_dict(tibble::tibble(grp = c(rep("a", 6), "b")))
  expect_warning(s_null <- sanitise_dict(d_raw, x = NULL), "skipped")
  expect_false(isTRUE(dict_meta(s_null)$sanitised))

  # One-sided & degenerate bounds coarsened
  d_bnd <- new_wireframe_dict(tibble::tibble(
    name = c("one_side", "degen"),
    type = c("integer", "integer"),
    min = c("13", "20"),
    max = c(NA, "20")
  ))
  s_bnd <- sanitise_dict(d_bnd, quiet = TRUE)
  expect_lt_or_eq <- as.numeric(s_bnd$min[1]) <= 12
  expect_true(expect_lt_or_eq)
  expect_true(as.numeric(s_bnd$min[2]) < 20 && as.numeric(s_bnd$max[2]) > 20)
})

test_that("sanitise_dict catches camelCase/dot PII, geopoint, scrubs relevant, preserves sentinels, and is idempotent", {
  df <- tibble::tibble(
    patientName = c(rep("Alice", 6), rep("Bob", 6)),
    birthDate = as.Date(c("1991-05-03", rep("1985-01-01", 11))),
    phone.number = c(rep("555-0100", 6), rep("555-0101", 6)),
    sex = c(rep("male", 10), rep("female", 2)),
    pregnant = c(rep(NA_character_, 10), "yes", "no"),
    grp = c(rep("A", 6), "r1", "r2", "r3", "r4", "r5", "r6")
  )
  d <- gen_dict(df, constraints = TRUE)
  # Add geopoint variable to verify type-based PII masking
  d_geo <- dplyr::bind_rows(d, new_wireframe_dict(tibble::tibble(
    name = "site_coords", type = "geopoint", min = "10", max = "20"
  )))
  # Add sentinel missing option on sex
  sex_i <- which(d_geo$name == "sex")
  d_geo$options[[sex_i]] <- dplyr::bind_rows(
    d_geo$options[[sex_i]],
    tibble::tibble(option_code = "99", option_label = "Unknown", option_order = 3L, is_missing = TRUE)
  )

  s1 <- sanitise_dict(d_geo, x = df, min_count = 5L, quiet = TRUE)
  # camelCase & dot PII cleared
  expect_equal(nrow(s1$options[[which(s1$name == "patientName")]]), 0L)
  expect_true(is.na(s1$min[s1$name == "birthDate"]))
  expect_equal(nrow(s1$options[[which(s1$name == "phone.number")]]), 0L)
  expect_true(is.na(s1$min[s1$name == "site_coords"]))
  # Suppressed rare value 'female' scrubbed from pregnant's relevant rule
  expect_true(is.na(s1$relevant[s1$name == "pregnant"]))
  # Sentinel is_missing option preserved
  expect_true("99" %in% s1$options[[which(s1$name == "sex")]]$option_code)

  # Idempotency: running sanitise_dict twice does not duplicate other_suppressed
  s2 <- sanitise_dict(s1, x = df, min_count = 5L, quiet = TRUE)
  grp_codes <- s2$options[[which(s2$name == "grp")]]$option_code
  expect_equal(sum(grp_codes == "other_suppressed"), 1L)
  expect_silent(validate_dict(s2))
})
