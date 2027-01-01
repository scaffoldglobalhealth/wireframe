test_that("ODK XLSForm adapter preserves groups, repeats, multilingual labels, and ext", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")

  survey <- tibble::tibble(
    type = c(
      "begin_group", "text", "integer", "select_one sex",
      "select_multiple symp", "select_one yn", "end_group",
      "begin_repeat", "text", "date", "end_repeat"
    ),
    name = c(
      "demo", "case_id", "age", "sex",
      "symptoms", "pregnant", NA,
      "lab", "sample_id", "sample_date", NA
    ),
    `label::English (en)` = c(
      "Demographics", "Case ID", "Age (years)", "Sex",
      "Symptoms", "Currently pregnant?", NA,
      "Laboratory", "Sample ID", "Sample date", NA
    ),
    `label::French (fr)` = c(
      "Demographie", "ID cas", "Age (ans)", "Sexe",
      "Symptomes", "Enceinte ?", NA,
      "Laboratoire", "ID echantillon", "Date prelevement", NA
    ),
    hint = c(NA, "Unique ID", NA, NA, NA, NA, NA, NA, NA, NA, NA),
    required = c(NA, "yes", "yes", "yes", "no", "no", NA, NA, "yes", "no", NA),
    relevant = c(
      NA, NA, NA, NA,
      NA, "${sex} = 'f'", NA,
      NA, NA, NA, NA
    ),
    constraint = c(
      NA, "regex(., '^C-[0-9]+$')", ". >= 0 and . <= 120", NA,
      NA, NA, NA,
      NA, NA, NA, NA
    ),
    constraint_message = c(
      NA, "Bad ID", "Age 0-120", NA,
      NA, NA, NA,
      NA, NA, NA, NA
    ),
    appearance = c(
      NA, NA, NA, "horizontal",
      NA, NA, NA,
      NA, NA, NA, NA
    )
  )

  choices <- tibble::tibble(
    list_name = c("sex", "sex", "symp", "symp", "symp", "yn", "yn"),
    name = c("f", "m", "fever", "cough", "rash", "yes", "no"),
    `label::English (en)` = c("Female", "Male", "Fever", "Cough", "Rash", "Yes", "No"),
    `label::French (fr)` = c("Femme", "Homme", "Fievre", "Toux", "Eruption", "Oui", "Non")
  )

  settings <- tibble::tibble(
    form_title = "Outbreak Form",
    form_id = "outbreak_v1",
    version = "20261230"
  )

  in_path <- tempfile(fileext = ".xlsx")
  out_path <- tempfile(fileext = ".xlsx")
  on.exit(unlink(c(in_path, out_path)), add = TRUE)

  writexl::write_xlsx(list(survey = survey, choices = choices, settings = settings), in_path)

  d <- read_dict(in_path, format = "odk")
  expect_s3_class(d, "wireframe_dict")
  expect_silent(validate_dict(d))
  expect_equal(dict_meta(d)$source_format, "odk")
  expect_equal(dict_meta(d)$title, "Outbreak Form")
  expect_true(all(c("en", "fr") %in% dict_meta(d)$languages))

  # Groups and repeats preserved
  expect_equal(d$group[d$name == "age"], "demo")
  expect_equal(d$table[d$name == "age"], "main")
  expect_equal(d$table[d$name == "sample_id"], "lab")
  expect_equal(nrow(dict_meta(d)$relationships), 1L)

  # Clean un-overloaded type & choice_list
  expect_equal(d$type[d$name == "sex"], "select_one")
  expect_equal(d$choice_list[d$name == "sex"], "sex")
  expect_equal(d$type[d$name == "symptoms"], "select_multiple")
  expect_equal(d$choice_list[d$name == "symptoms"], "symp")

  # Bounds & neutral mini-DSL
  expect_equal(d$min[d$name == "age"], "0")
  expect_equal(d$max[d$name == "age"], "120")
  expect_equal(d$relevant[d$name == "pregnant"], "sex == 'f'")

  # Lossless ext for appearance & untranslatable regex constraint
  expect_equal(d$ext[[which(d$name == "sex")]]$appearance, "horizontal")
  expect_equal(d$ext[[which(d$name == "case_id")]]$raw_constraint, "regex(., '^C-[0-9]+$')")

  # Multilingual labels on both survey & choices
  expect_equal(d$label_fr[d$name == "sex"], "Sexe")
  sex_opts <- d$options[[which(d$name == "sex")]]
  expect_equal(sex_opts$option_label_fr, c("Femme", "Homme"))

  # Round-trip write -> re-read
  write_dict(d, out_path, format = "odk")
  d2 <- read_dict(out_path, format = "odk")
  expect_silent(validate_dict(d2))
  expect_equal(d2$name, d$name)
  expect_equal(d2$table, d$table)
  expect_equal(d2$group, d$group)
  expect_equal(d2$type, d$type)
  expect_equal(d2$min, d$min)
  expect_equal(d2$max, d$max)
  expect_equal(d2$relevant, d$relevant)
  expect_equal(d2$label_fr, d$label_fr)
  expect_equal(d2$ext[[which(d2$name == "sex")]]$appearance, "horizontal")
  expect_equal(d2$ext[[which(d2$name == "case_id")]]$raw_constraint, "regex(., '^C-[0-9]+$')")
})

test_that("ODK adapter handles nested repeats, or_other, conditional required, clean=TRUE, and non-ODK multilingual export", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")

  survey <- tibble::tibble(
    type = c("text", "select_one symp or_other", "text", "begin_repeat", "text", "begin_repeat", "integer", "end_repeat", "end_repeat"),
    name = c("Case ID", "Main Symptom", "Other Symptom", "visits", "visit_id", "tests", "ct_value", NA, NA),
    label = c("ID", "Symptom", "Other", "Visits", "Visit ID", "Tests", "CT", NA, NA),
    `hint::English (en)` = c("h1", NA, NA, NA, NA, NA, NA, NA, NA),
    `hint::French (fr)` = c("a1", NA, NA, NA, NA, NA, NA, NA, NA),
    required = c("yes", "no", "${Main Symptom} = 'other'", NA, "yes", NA, "no", NA, NA),
    relevant = c(NA, NA, "${Main Symptom} = 'other'", NA, NA, NA, NA, NA, NA)
  )
  choices <- tibble::tibble(list_name = c("symp", "symp"), name = c("fever", "other"), label = c("Fever", "Other"))
  in_p <- tempfile(fileext = ".xlsx")
  out_p <- tempfile(fileext = ".xlsx")
  on.exit(unlink(c(in_p, out_p)), add = TRUE)
  writexl::write_xlsx(list(survey = survey, choices = choices), in_p)

  d <- read_dict(in_p, format = "odk", clean = TRUE)
  expect_silent(validate_dict(d))
  expect_equal(d$table, c("main", "main", "main", "visits", "tests"))
  # clean=TRUE updated variable reference in relevant
  expect_equal(d$relevant[d$name == "other_symptom"], "main_symptom == 'other'")
  # or_other and extra hint::<lang> and conditional required preserved in ext
  expect_equal(d$ext[[which(d$name == "main_symptom")]]$odk_type, "select_one symp or_other")
  expect_equal(d$ext[[which(d$name == "case_id")]]$`hint::French (fr)`, "a1")
  expect_equal(d$ext[[which(d$name == "other_symptom")]]$raw_required, "${main_symptom} = 'other'")
  # Relationship uses actual parent key (case_id), not hardcoded "id"
  expect_equal(dict_meta(d)$relationships$parent_key[1], "case_id")

  # Nested repeat survives round-trip
  write_dict(d, out_p, format = "odk")
  d2 <- read_dict(out_p, format = "odk")
  expect_equal(d2$table, c("main", "main", "main", "visits", "tests"))
  expect_equal(dict_meta(d2)$odk_repeats$tests$parent_table, "visits")

  # Non-ODK multilingual dict (distinct primary label + label_fr) preserves primary label on export
  d_non <- new_wireframe_dict(
    tibble::tibble(
      name = "sex", type = "select_one", label = "Sex", label_fr = "Sexe", choice_list = "sex",
      options = list(tibble::tibble(option_code = c("f", "m"), option_label = c("Female", "Male"), option_label_fr = c("Femme", "Homme"), option_order = 1:2))
    ),
    meta = list(title = NULL, id = NULL)
  )
  out_non <- tempfile(fileext = ".xlsx")
  on.exit(unlink(out_non), add = TRUE)
  write_dict(d_non, out_non, format = "odk")
  sv_back <- readxl::read_excel(out_non, sheet = "survey")
  expect_true("label" %in% names(sv_back))
  expect_equal(sv_back$label[1], "Sex")
})

test_that("ODK round-trips colliding choice lists, structural ext, choice extras, survey-only, and edited relevant", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")

  # Colliding choice_list names in multi-table dict get distinct names in BOTH survey & choices
  d_clash <- new_wireframe_dict(tibble::tibble(
    table = c("t1", "t2"),
    name = c("status", "status"),
    type = c("select_one", "select_one"),
    label = c("Status 1", "Status 2"),
    choice_list = c("st", "st"),
    options = list(
      tibble::tibble(option_code = c("a", "b"), option_label = c("A", "B"), option_order = 1:2),
      tibble::tibble(option_code = c("x", "y"), option_label = c("X", "Y"), option_order = 1:2)
    )
  ))
  p_cl <- tempfile(fileext = ".xlsx")
  on.exit(unlink(p_cl), add = TRUE)
  write_dict(d_clash, p_cl, format = "odk")
  d_cl_back <- read_dict(p_cl, format = "odk")
  expect_equal(d_cl_back$options[[1]]$option_code, c("a", "b"))
  expect_equal(d_cl_back$options[[2]]$option_code, c("x", "y"))

  # Group-only appearance, repeat_count, and extra choices filter column survive round-trip
  sv <- tibble::tibble(
    type = c("begin_group", "select_one loc", "end_group", "begin_repeat", "text", "end_repeat"),
    name = c("g1", "district", NA, "rep1", "item", NA),
    label = c("Group 1", "District", NA, "Repeat 1", "Item", NA),
    appearance = c("field-list", NA, NA, NA, NA, NA),
    repeat_count = c(NA, NA, NA, "3", NA, NA),
    relevant = c(NA, "regex(., 'x')", NA, NA, NA, NA)
  )
  ch <- tibble::tibble(list_name = c("loc", "loc"), name = c("d1", "d2"), label = c("D1", "D2"), region = c("r1", "r2"))
  p_ex <- tempfile(fileext = ".xlsx")
  p_ex2 <- tempfile(fileext = ".xlsx")
  on.exit(unlink(c(p_ex, p_ex2)), add = TRUE)
  writexl::write_xlsx(list(survey = sv, choices = ch), p_ex)
  dx <- read_dict(p_ex, format = "odk")
  expect_equal(dx$options[[which(dx$name == "district")]]$region, c("r1", "r2"))

  # Canonical edit to relevant wins over stale ext$raw_relevant
  dx$relevant[dx$name == "district"] <- "item == 'ok'"
  write_dict(dx, p_ex2, format = "odk")
  sv2 <- readxl::read_excel(p_ex2, sheet = "survey")
  expect_equal(sv2$appearance[sv2$type == "begin_group"], "field-list")
  expect_equal(sv2$repeat_count[sv2$type == "begin_repeat"], "3")
  expect_equal(sv2$relevant[sv2$name == "district" & !is.na(sv2$name)], "${item} = 'ok'")
  ch2 <- readxl::read_excel(p_ex2, sheet = "choices")
  expect_true("region" %in% names(ch2))

  # survey-only workbook auto-detects as ODK
  p_so <- tempfile(fileext = ".xlsx")
  on.exit(unlink(p_so), add = TRUE)
  writexl::write_xlsx(list(survey = tibble::tibble(type = "text", name = "q1", label = "Q1")), p_so)
  d_so <- read_dict(p_so, format = "odk")
  expect_equal(dict_meta(d_so)$source_format, "odk")
})
