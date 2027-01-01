test_that("WHO Go.Data JSON flattens and re-nests additionalQuestions", {
  skip_if_not_installed("jsonlite")
  tmp_in <- tempfile(fileext = ".json")
  tmp_out <- tempfile(fileext = ".json")
  on.exit(unlink(c(tmp_in, tmp_out)), add = TRUE)

  payload <- list(
    name = "Cholera Outbreak Template",
    caseInvestigationTemplate = list(
      list(
        variable = "hospitalised",
        text = "Was the case hospitalised?",
        answerType = "LNG_REFERENCE_DATA_CATEGORY_QUESTION_ANSWER_TYPE_SINGLE_ANSWER",
        required = TRUE,
        answers = list(
          list(
            value = "yes",
            label = "Yes",
            order = 1L,
            additionalQuestions = list(
              list(
                variable = "ward_type",
                text = "Ward type",
                answerType = "LNG_REFERENCE_DATA_CATEGORY_QUESTION_ANSWER_TYPE_SINGLE_ANSWER",
                answers = list(
                  list(value = "ctc", label = "CTC", order = 1L),
                  list(value = "icu", label = "ICU", order = 2L)
                )
              )
            )
          ),
          list(value = "no", label = "No", order = 2L)
        )
      ),
      list(
        variable = "symptoms",
        text = "Symptoms present",
        answerType = "LNG_REFERENCE_DATA_CATEGORY_QUESTION_ANSWER_TYPE_MULTIPLE_ANSWERS",
        multiAnswer = TRUE,
        answers = list(
          list(
            value = "other",
            label = "Other",
            order = 1L,
            additionalQuestions = list(
              list(
                variable = "symptom_other_text",
                text = "Specify other symptom",
                answerType = "LNG_REFERENCE_DATA_CATEGORY_QUESTION_ANSWER_TYPE_FREE_TEXT"
              )
            )
          ),
          list(value = "fever", label = "Fever", order = 2L)
        )
      )
    ),
    contactInvestigationTemplate = list(
      list(
        variable = "exposure_days",
        text = "Days since exposure",
        answerType = "NUMERIC"
      )
    )
  )
  jsonlite::write_json(payload, tmp_in, auto_unbox = TRUE, pretty = TRUE)

  d <- read_dict(tmp_in, format = "godata")
  expect_s3_class(d, "wireframe_dict")
  expect_equal(dict_meta(d)$source_format, "godata")
  expect_true(validate_dict(d, error = FALSE)$valid)
  expect_equal(unique(d$table), c("case", "contact"))
  expect_equal(d$relevant[d$name == "ward_type"], "hospitalised == 'yes'")
  expect_equal(d$relevant[d$name == "symptom_other_text"], "contains(symptoms, 'other')")
  expect_equal(d$type[d$name == "symptoms"], "select_multiple")
  expect_equal(d$type[d$name == "exposure_days"], "decimal")

  write_dict(d, tmp_out, format = "godata")
  raw_out <- jsonlite::read_json(tmp_out, simplifyVector = FALSE)
  expect_equal(length(raw_out$caseInvestigationTemplate), 2L)
  hosp_node <- raw_out$caseInvestigationTemplate[[1L]]
  expect_equal(hosp_node$answers[[1L]]$additionalQuestions[[1L]]$variable, "ward_type")
  expect_equal(
    raw_out$contactInvestigationTemplate[[1L]]$answerType,
    "LNG_REFERENCE_DATA_CATEGORY_QUESTION_ANSWER_TYPE_NUMERIC"
  )

  d2 <- read_dict(tmp_out, format = "godata")
  expect_equal(d2$relevant[d2$name == "ward_type"], "hospitalised == 'yes'")
  sim <- gen_data(d2, n = 30, seed = 9)
  expect_true(all(is.na(sim$case$ward_type[sim$case$hospitalised != "yes"])))
})

test_that("Go.Data preserves multilingual translations, sections layout, multi-conjunct roots, and cycles", {
  skip_if_not_installed("jsonlite")
  tmp_sec <- tempfile(fileext = ".json")
  tmp_sec2 <- tempfile(fileext = ".json")
  tmp_ml <- tempfile(fileext = ".json")
  tmp_cyc <- tempfile(fileext = ".json")
  on.exit(unlink(c(tmp_sec, tmp_sec2, tmp_ml, tmp_cyc)), add = TRUE)

  # Sections layout round-trip
  sec_obj <- list(
    name = "Sectioned Template",
    sections = list(
      list(
        name = "clinical",
        questions = list(
          list(variable = "fever", text = "Fever?", answerType = "BOOLEAN")
        )
      )
    )
  )
  jsonlite::write_json(sec_obj, tmp_sec, auto_unbox = TRUE, pretty = TRUE)
  d_sec <- read_dict(tmp_sec, format = "godata")
  write_dict(d_sec, tmp_sec2, format = "godata")
  d_sec2 <- read_dict(tmp_sec2, format = "godata")
  expect_equal(d_sec2$name, "fever")
  expect_equal(d_sec2$table, "clinical")

  # Multilingual round-trip preserves label_fr and option_label_fr
  d_ml <- new_wireframe_dict(tibble::tibble(
    table = "case",
    name = "sex",
    type = "select_one",
    label = "Sex",
    label_fr = "Sexe",
    options = list(tibble::tibble(
      option_code = c("F", "M"),
      option_label = c("Female", "Male"),
      option_label_fr = c("Femme", "Homme"),
      option_order = 1:2,
      is_missing = FALSE
    ))
  ))
  write_dict(d_ml, tmp_ml, format = "godata")
  d_ml2 <- read_dict(tmp_ml, format = "godata")
  expect_true("fr" %in% dict_meta(d_ml2)$languages)
  expect_equal(d_ml2$label_fr, "Sexe")
  expect_equal(d_ml2$options[[1L]]$option_label_fr, c("Femme", "Homme"))

  # Multi-conjunct independent roots are NOT falsely nested (losing `a == '1'`)
  d_mc <- new_wireframe_dict(tibble::tibble(
    table = "case",
    name = c("a", "b", "c"),
    type = c("select_one", "select_one", "text"),
    label = c("A", "B", "C"),
    options = list(
      tibble::tibble(option_code = "1", option_label = "One", option_order = 1L, is_missing = FALSE),
      tibble::tibble(option_code = "2", option_label = "Two", option_order = 1L, is_missing = FALSE),
      wireframe:::empty_options()
    ),
    relevant = c(NA_character_, NA_character_, "a == '1' and b == '2'")
  ))
  write_dict(d_mc, tmp_cyc, format = "godata")
  raw_mc <- jsonlite::read_json(tmp_cyc, simplifyVector = FALSE)
  expect_equal(length(raw_mc$caseInvestigationTemplate), 3L)

  # Cyclic relevant conditions never drop variables or recurse infinitely
  d_cyc <- new_wireframe_dict(tibble::tibble(
    table = "case",
    name = c("x", "y"),
    type = c("select_one", "select_one"),
    label = c("X", "Y"),
    options = list(
      tibble::tibble(option_code = "1", option_label = "One", option_order = 1L, is_missing = FALSE),
      tibble::tibble(option_code = "2", option_label = "Two", option_order = 1L, is_missing = FALSE)
    ),
    relevant = c("y == '2'", "x == '1'")
  ))
  write_dict(d_cyc, tmp_cyc, format = "godata")
  d_cyc2 <- read_dict(tmp_cyc, format = "godata")
  expect_equal(sort(d_cyc2$name), c("x", "y"))
})
