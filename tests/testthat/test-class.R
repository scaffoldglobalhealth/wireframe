test_that("new_wireframe_dict builds canonical tibble subclass", {
  d <- new_wireframe_dict(
    tibble::tibble(
      name = c("age", "sex"),
      type = c("integer", "select_one"),
      label = c("Age", "Sex"),
      label_en = c("Age", "Sex"),
      label_fr = c("Age (FR)", "Sexe"),
      choice_list = c(NA, "sex"),
      min = c("0", NA),
      max = c("120", NA),
      options = list(
        tibble::tibble(),
        tibble::tibble(
          option_code = c("f", "m"),
          option_label = c("Female", "Male"),
          option_label_en = c("Female", "Male"),
          option_label_fr = c("Femme", "Homme"),
          option_order = 1:2,
          is_missing = c(FALSE, FALSE)
        )
      )
    ),
    meta = list(title = "Demo")
  )

  expect_s3_class(d, "wireframe_dict")
  expect_s3_class(d, "tbl_df")
  expect_equal(dict_meta(d)$title, "Demo")
  expect_equal(dict_meta(d)$languages, c("en", "fr"))
  expect_true(all(d$table == "main"))
  expect_silent(validate_dict(d))
})

test_that("validate_dict catches duplicates, bad types, bounds, and DSL errors", {
  bad <- new_wireframe_dict(tibble::tibble(
    name = c("a", "a", "b", "c"),
    type = c("integer", "bogus", "integer", "text"),
    min = c(NA, NA, "10", NA),
    max = c(NA, NA, "5", NA),
    relevant = c(NA, NA, NA, "sex ==")
  ))

  res <- validate_dict(bad, error = FALSE)
  expect_false(res$valid)
  expect_true(any(grepl("Duplicate", res$errors)))
  expect_true(any(grepl("Invalid `type`", res$errors)))
  expect_true(any(grepl("min", res$errors)))
  expect_true(any(grepl("invalid `relevant`", res$errors)))
  expect_error(validate_dict(bad, error = TRUE), "Invalid wireframe_dict")
})

test_that("as_flat and as_split reshape without label collisions", {
  d <- new_wireframe_dict(tibble::tibble(
    table = c("main", "lab"),
    name = c("sex", "result"),
    type = c("select_one", "select_one"),
    label = c("Sex", "Test result"),
    label_fr = c("Sexe", "Resultat"),
    choice_list = c("sex", "res"),
    options = list(
      tibble::tibble(option_code = c("f", "m"), option_label = c("Female", "Male"), option_label_fr = c("Femme", "Homme"), option_order = 1:2),
      tibble::tibble(option_code = c("pos", "neg"), option_label = c("Positive", "Negative"), option_label_fr = c("Positif", "Negatif"), option_order = 1:2)
    )
  ))

  flat <- as_flat(d)
  expect_equal(nrow(flat), 4L)
  expect_true(all(c("label", "label_fr", "option_code", "option_label", "option_label_fr", "option_order") %in% names(flat)))

  flat_ext <- as_flat(d, include_ext = TRUE)
  expect_true("ext" %in% names(flat_ext))

  sp <- as_split(d)
  expect_equal(nrow(sp$variables), 2L)
  expect_equal(nrow(sp$choices), 4L)
  expect_true(all(c("choice_list", "option_code", "option_label", "option_label_fr") %in% names(sp$choices)))
})

test_that("dplyr verbs preserve wireframe_dict when core cols remain", {
  d <- new_wireframe_dict(tibble::tibble(
    table = c("main", "lab"),
    name = c("age", "pcr"),
    type = c("integer", "text")
  ), meta = list(title = "Multi"))

  sub <- dplyr::filter(d, table == "lab")
  expect_s3_class(sub, "wireframe_dict")
  expect_equal(dict_meta(sub)$title, "Multi")
  expect_equal(nrow(sub), 1L)

  narrow <- dplyr::select(d, name, type)
  expect_false(inherits(narrow, "wireframe_dict"))
  expect_s3_class(narrow, "tbl_df")
})

test_that("validate_dict handles mixed NA choice_list, missing name, and bad bounds", {
  d_mixed <- new_wireframe_dict(tibble::tibble(
    name = c("a", "b"),
    type = c("select_one", "select_one"),
    choice_list = c(NA_character_, "yesno"),
    options = list(
      tibble::tibble(option_code = c("1", "2"), option_label = c("One", "Two"), option_order = 1:2),
      tibble::tibble(option_code = c("y", "n"), option_label = c("Yes", "No"), option_order = 1:2)
    )
  ))
  expect_silent(validate_dict(d_mixed))

  res_miss_name <- validate_dict(tibble::tibble(type = "integer"), error = FALSE)
  expect_false(res_miss_name$valid)
  expect_true(any(grepl("Missing core column", res_miss_name$errors)))

  d_bad_b <- new_wireframe_dict(tibble::tibble(
    name = c("x", "d"),
    type = c("integer", "date"),
    min = c("not_a_num", "not-a-date")
  ))
  res_b <- validate_dict(d_bad_b, error = FALSE)
  expect_false(res_b$valid)
  expect_true(any(grepl("invalid `min`", res_b$errors)))

  # Multi-table choice_list collision is disambiguated in as_split
  d_col <- new_wireframe_dict(tibble::tibble(
    table = c("t1", "t2"),
    name = c("status", "status"),
    type = c("select_one", "select_one"),
    choice_list = c("status", "status"),
    options = list(
      tibble::tibble(option_code = c("open", "closed"), option_label = c("Open", "Closed"), option_order = 1:2),
      tibble::tibble(option_code = c("pos", "neg"), option_label = c("Pos", "Neg"), option_order = 1:2)
    )
  ))
  sp <- as_split(d_col)
  expect_false(identical(sp$variables$choice_list[1], sp$variables$choice_list[2]))
  expect_equal(nrow(sp$choices), 4L)

  # Option-only languages propagate to every row
  d_opt_lg <- new_wireframe_dict(tibble::tibble(
    name = c("x", "y"),
    type = c("integer", "select_one"),
    options = list(
      tibble::tibble(),
      tibble::tibble(option_code = "a", option_label = "A", option_label_es = "A_es", option_order = 1L)
    )
  ))
  expect_true("option_label_es" %in% names(d_opt_lg$options[[1]]))

  # Fractional integer bounds with no valid integer fail validation
  d_frac <- new_wireframe_dict(tibble::tibble(
    name = "cnt", type = "integer", min = "0.2", max = "0.8"
  ))
  res_frac <- validate_dict(d_frac, error = FALSE)
  expect_false(res_frac$valid)
  expect_true(any(grepl("no valid integer", res_frac$errors)))

  # as_split disambiguates identical option_codes with DIFFERENT labels
  d_lbl_col <- new_wireframe_dict(tibble::tibble(
    table = c("t1", "t2"),
    name = c("v1", "v2"),
    type = c("select_one", "select_one"),
    choice_list = c("shared", "shared"),
    options = list(
      tibble::tibble(option_code = c("1", "2"), option_label = c("Female", "Male"), option_order = 1:2),
      tibble::tibble(option_code = c("1", "2"), option_label = c("Yes", "No"), option_order = 1:2)
    )
  ))
  sp_lbl <- as_split(d_lbl_col)
  expect_false(identical(sp_lbl$variables$choice_list[1], sp_lbl$variables$choice_list[2]))

  # dplyr::filter on multi-table dict prunes meta$relationships so result stays valid
  d_rel <- new_wireframe_dict(
    tibble::tibble(
      table = c("main", "lab"),
      name = c("id", "res"),
      type = c("text", "text")
    ),
    meta = list(relationships = tibble::tibble(
      parent_table = "main", parent_key = "id", child_table = "lab", child_key = "id"
    ))
  )
  d_main <- dplyr::filter(d_rel, table == "main")
  expect_equal(nrow(dict_meta(d_main)$relationships), 0L)
  expect_silent(validate_dict(d_main))
})
