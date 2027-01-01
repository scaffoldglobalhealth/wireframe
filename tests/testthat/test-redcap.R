test_that("expr_from_redcap and expr_to_redcap handle REDCap logic safely", {
  r1 <- wireframe:::expr_from_redcap("[sex] = '1' and [age] >= 18")
  expect_true(r1$ok)
  expect_equal(r1$expr, "sex == '1' and age >= 18")
  expect_equal(wireframe:::expr_to_redcap(r1$expr), "[sex] = '1' and [age] >= 18")

  r2 <- wireframe:::expr_from_redcap("[symptoms(3)] = '1' or [symptoms(4)] = '0'")
  expect_true(r2$ok)
  expect_equal(r2$expr, "contains(symptoms, '3') or not contains(symptoms, '4')")
  expect_equal(wireframe:::expr_to_redcap(r2$expr), "[symptoms(3)] = '1' or [symptoms(4)] = '0'")

  r3 <- wireframe:::expr_from_redcap("[notes] <> ''")
  expect_true(r3$ok)
  expect_equal(r3$expr, "not is_na(notes)")
  expect_equal(wireframe:::expr_to_redcap(r3$expr), "[notes] <> ''")

  # Negation emits REDCap !() syntax, not undocumented not()
  expect_equal(wireframe:::expr_to_redcap("not (age >= 18)"), "!([age] >= 18)")

  # Unsupported functions/events and substring contains() fall back cleanly
  expect_false(wireframe:::expr_from_redcap("datediff([d1], [d2], 'd') > 5")$ok)
  expect_false(wireframe:::expr_from_redcap("[baseline_arm_1][sex] = '1'")$ok)
  expect_false(wireframe:::expr_from_redcap("if([age] > 18, 1, 0) = 1")$ok)
  expect_false(wireframe:::expr_from_redcap("contains([notes], 'fever')")$ok)
  expect_false(wireframe:::expr_from_redcap("isblank([notes])")$ok)
  expect_false(wireframe:::expr_from_redcap("[symptoms(1)] = 10")$ok)
})

test_that("REDCap 18-column CSV round-trip, Required y, cross-form logic, and PII ext scrubbing", {
  tmp_in <- tempfile(fileext = ".csv")
  tmp_out <- tempfile(fileext = ".csv")
  tmp_san <- tempfile(fileext = ".csv")
  on.exit(unlink(c(tmp_in, tmp_out, tmp_san)), add = TRUE)

  hdr <- wireframe:::REDCAP_HEADERS
  df <- data.frame(matrix("", nrow = 7L, ncol = 18L), stringsAsFactors = FALSE)
  names(df) <- hdr
  df[[1L]] <- c("record_id", "full_label", "contact_mail", "age", "sex", "symptoms", "preg_weeks")
  df[[2L]] <- c("demo", "demo", "demo", "demo", "demo", "clinical", "clinical")
  df[[3L]] <- c("Identification", "", "", "Demographics", "", "Symptoms", "")
  df[[4L]] <- c("text", "radio", "text", "text", "radio", "checkbox", "text")
  df[[5L]] <- c("Record ID", "Secret Clinic", "Contact email", "Age", "Sex", "Symptoms", "Weeks pregnant")
  df[[6L]] <- c("", "1, Secret Clinic A | 2, Secret Clinic B", "", "", "1, Female (adult) | 2, Male, cis", "1, Fever | 2, Cough | 3, Rash", "")
  df[[8L]] <- c("", "", "email", "integer", "", "", "integer")
  df[[9L]] <- c("", "", "", "0", "", "", "0")
  df[[10L]] <- c("", "", "", "120", "", "", "42")
  df[[11L]] <- c("y", "yes", "", "", "", "", "")
  df[[12L]] <- c("", "", "", "", "", "", "[sex] = '1' and [age] >= 12")
  df[[13L]] <- c("y", "", "", "y", "y", "", "")
  df[[16L]] <- c("", "", "", "", "", "sym_matrix", "")
  df[[18L]] <- c("@HIDDEN", "sensitive note", "", "", "", "", "")
  utils::write.csv(df, tmp_in, row.names = FALSE, na = "")

  d <- read_dict(tmp_in, format = "redcap")
  expect_s3_class(d, "wireframe_dict")
  expect_equal(dict_meta(d)$source_format, "redcap")
  expect_true(validate_dict(d, error = FALSE)$valid)
  # All forms share single record table `main` so cross-form branching works in gen_data()
  expect_equal(unique(d$table), "main")
  expect_equal(d$ext[[which(d$name == "symptoms")]]$redcap_form_name, "clinical")

  # Required Field? = "y" round-trips as TRUE
  expect_true(isTRUE(d$required[d$name == "record_id"]))
  expect_true(isTRUE(d$required[d$name == "age"]))
  expect_true(isTRUE(d$required[d$name == "sex"]))
  expect_true(is.na(d$required[d$name == "symptoms"]))

  # Commas inside labels are preserved
  sex_opts <- d$options[[which(d$name == "sex")]]
  expect_equal(sex_opts$option_label, c("Female (adult)", "Male, cis"))
  expect_equal(d$type[d$name == "symptoms"], "select_multiple")
  expect_equal(d$relevant[d$name == "preg_weeks"], "sex == '1' and age >= 12")
  expect_equal(d$ext[[which(d$name == "record_id")]]$redcap_field_annotation, "@HIDDEN")
  expect_equal(d$ext[[which(d$name == "symptoms")]]$redcap_matrix_group, "sym_matrix")

  # Cross-form branching logic executes cleanly in gen_data()
  sim <- gen_data(d, n = 40L, seed = 12L)
  expect_true(all(is.na(sim$preg_weeks[!(sim$sex == "1" & sim$age >= 12)])))

  # suggest/apply sanitisation masks selected Identifier?/validation variables and strips sensitive ext
  sugg <- suggest_sanitisation(d)
  expect_true(all(c("full_label", "contact_mail") %in% sugg$name))
  ds <- apply_sanitisation(d, sugg[sugg$name %in% c("full_label", "contact_mail"), , drop = FALSE])
  aud <- dict_meta(ds)$privacy_audit
  expect_true(all(c("full_label", "contact_mail") %in% aud$name[aud$action == "sanitised_pii"]))
  expect_true(is.null(ds$ext[[which(ds$name == "full_label")]]$redcap_choices_raw))
  expect_true(is.null(ds$ext[[which(ds$name == "full_label")]]$redcap_field_annotation))
  write_dict(ds, tmp_san, format = "redcap")
  raw_san <- paste(readLines(tmp_san, warn = FALSE), collapse = "\n")
  expect_false(grepl("Secret Clinic A", raw_san, fixed = TRUE))
  expect_false(grepl("sensitive note", raw_san, fixed = TRUE))

  # Round-trip CSV emits exact 18 columns in exact order & preserves Required = y
  write_dict(d, tmp_out, format = "redcap")
  raw_out <- utils::read.csv(tmp_out, check.names = FALSE, stringsAsFactors = FALSE)
  expect_equal(names(raw_out), hdr)
  d2 <- read_dict(tmp_out, format = "redcap")
  expect_equal(d2$name, d$name)
  expect_true(isTRUE(d2$required[d2$name == "age"]))
  expect_equal(d2$ext[[which(d2$name == "symptoms")]]$redcap_form_name, "clinical")
  expect_equal(d2$relevant[d2$name == "preg_weeks"], "sex == '1' and age >= 12")
  expect_equal(d2$options[[which(d2$name == "sex")]]$option_label, c("Female (adult)", "Male, cis"))
})

test_that("REDCap handles comma-decimal and dynamic 'today' bounds cleanly", {
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  hdr <- wireframe:::REDCAP_HEADERS
  df <- data.frame(matrix("", nrow = 2L, ncol = 18L), stringsAsFactors = FALSE)
  names(df) <- hdr
  df[[1L]] <- c("wt", "onset")
  df[[2L]] <- c("main", "main")
  df[[4L]] <- c("text", "text")
  df[[5L]] <- c("Weight", "Onset date")
  df[[8L]] <- c("number_comma_decimal", "date_dmy")
  df[[9L]] <- c("0,5", "01-01-2020")
  df[[10L]] <- c("200,5", "today")
  utils::write.csv(df, tmp, row.names = FALSE, na = "")

  d <- read_dict(tmp, format = "redcap")
  expect_silent(validate_dict(d))
  expect_equal(d$min[d$name == "wt"], "0.5")
  expect_equal(d$max[d$name == "wt"], "200.5")
  expect_equal(d$min[d$name == "onset"], "2020-01-01")
  expect_true(is.na(d$max[d$name == "onset"]))
  expect_equal(d$ext[[which(d$name == "onset")]]$redcap_max_raw, "today")
})

test_that("REDCap XLSX round-trip works when readxl/writexl are installed", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")
  tmp_xlsx <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp_xlsx), add = TRUE)

  d <- new_wireframe_dict(tibble::tibble(
    table = c("main", "main"),
    name = c("sex", "preg"),
    type = c("select_one", "boolean"),
    label = c("Sex", "Pregnant"),
    options = list(
      tibble::tibble(option_code = c("F", "M"), option_label = c("Female", "Male"), option_order = 1:2, is_missing = FALSE),
      wireframe:::empty_options()
    ),
    relevant = c(NA_character_, "sex == 'F'")
  ))
  write_dict(d, tmp_xlsx, format = "redcap")
  d2 <- read_dict(tmp_xlsx, format = "redcap")
  expect_equal(dict_meta(d2)$source_format, "redcap")
  expect_equal(d2$name, c("sex", "preg"))
  expect_equal(d2$relevant[2L], "sex == 'F'")
})
