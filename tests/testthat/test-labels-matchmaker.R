test_that("as_flat integrates with matchmaker for recoding and language translation", {
  skip_if_not_installed("matchmaker")

  d <- new_wireframe_dict(tibble::tibble(
    name = c("sex", "outcome"),
    type = c("select_one", "select_one"),
    label_en = c("Sex", "Outcome"),
    label_fr = c("Sexe", "Issue"),
    choice_list = c("sex", "outcome"),
    options = list(
      tibble::tibble(
        option_code = c("f", "m"),
        option_label = c("Female", "Male"),
        option_label_en = c("Female", "Male"),
        option_label_fr = c("Femme", "Homme"),
        option_order = 1:2
      ),
      tibble::tibble(
        option_code = c("rec", "dead"),
        option_label = c("Recovered", "Died"),
        option_label_en = c("Recovered", "Died"),
        option_label_fr = c("Gueri", "Decede"),
        option_order = 1:2
      )
    )
  ))

  flat <- as_flat(d)
  raw <- tibble::tibble(sex = c("f", "m", "f"), outcome = c("rec", "dead", "rec"))

  # Code -> English label recoding
  en_df <- matchmaker::match_df(
    raw, flat,
    from = "option_code", to = "option_label_en",
    by = "name", order = "option_order"
  )
  expect_equal(as.character(en_df$sex), c("Female", "Male", "Female"))
  expect_equal(as.character(en_df$outcome), c("Recovered", "Died", "Recovered"))

  # English -> French dataset value translation
  fr_df <- matchmaker::match_df(
    en_df, flat,
    from = "option_label_en", to = "option_label_fr",
    by = "name"
  )
  expect_equal(as.character(fr_df$sex), c("Femme", "Homme", "Femme"))
  expect_equal(as.character(fr_df$outcome), c("Gueri", "Decede", "Gueri"))
})

test_that("apply_labels and gen_dict round-trip with labelled and haven", {
  skip_if_not_installed("labelled")

  d <- new_wireframe_dict(tibble::tibble(
    name = c("age", "sex"),
    type = c("integer", "select_one"),
    label = c("Age", "Sex"),
    label_fr = c("Age (ans)", "Sexe"),
    choice_list = c(NA, "sex"),
    options = list(
      tibble::tibble(),
      tibble::tibble(
        option_code = c("1", "2"),
        option_label = c("Female", "Male"),
        option_label_fr = c("Femme", "Homme"),
        option_order = 1:2
      )
    )
  ))

  dat <- tibble::tibble(age = c(20L, 35L), sex = c(1L, 2L))
  lbl_fr <- apply_labels(dat, d, lang = "fr")

  expect_equal(labelled::var_label(lbl_fr$age), "Age (ans)")
  expect_equal(labelled::var_label(lbl_fr$sex), "Sexe")
  expect_equal(labelled::val_labels(lbl_fr$sex), c("Femme" = 1L, "Homme" = 2L))

  d2 <- gen_dict(lbl_fr)
  expect_equal(d2$label[d2$name == "sex"], "Sexe")
  expect_equal(d2$options[[which(d2$name == "sex")]]$option_label, c("Femme", "Homme"))

  # is_missing <-> na_values round-trip
  d_na <- new_wireframe_dict(tibble::tibble(
    name = "status", type = "select_one", choice_list = "st",
    options = list(tibble::tibble(
      option_code = c("1", "9"), option_label = c("Alive", "Unknown"),
      option_order = 1:2, is_missing = c(FALSE, TRUE)
    ))
  ))
  lbl_na <- apply_labels(tibble::tibble(status = c(1L, 9L)), d_na)
  expect_equal(labelled::na_values(lbl_na$status), 9L)
  d_na2 <- gen_dict(lbl_na)
  expect_equal(d_na2$options[[1]]$is_missing, c(FALSE, TRUE))

  # Unnamed list errors clearly
  expect_error(apply_labels(list(tibble::tibble(a = 1)), d_na), "named")

  # Factor column keeps its exact variable label after apply_labels()
  d_fac <- new_wireframe_dict(tibble::tibble(
    name = "sex", type = "select_one", label = "Patient sex", choice_list = "sex",
    options = list(tibble::tibble(
      option_code = c("f", "m"), option_label = c("Female", "Male"), option_order = 1:2
    ))
  ))
  res_fac <- apply_labels(tibble::tibble(sex = factor(c("f", "m"))), d_fac)
  expect_equal(attr(res_fac$sex, "label", exact = TRUE), "Patient sex")
})
