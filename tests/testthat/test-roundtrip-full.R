test_that("full always-on multi-sheet ODK round-trip mirrors complex outbreak and survey forms", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")
  skip_if_not_installed("matchmaker")
  skip_if_not_installed("labelled")

  # Original clean-room multi-sheet workbook mirroring MSF-style ODK conventions
  chol_sv <- tibble::tibble(
    type = c("text", "select_one sex_p", "integer", "date", "select_one exit_st"),
    name = c("case_id", "sex_patient", "age_years", "date_onset", "exit_status"),
    `label::english` = c("Case ID", "Sex", "Age (years)", "Onset date", "Outcome"),
    `label::french` = c("ID cas", "Sexe", "Age (ans)", "Date debut", "Issue"),
    `hint::english` = c("Unique", NA, NA, NA, NA),
    `hint::french` = c("Unique", NA, NA, NA, NA),
    required = c("yes", "yes", "yes", "no", "no"),
    constraint = c(NA, NA, ". >= 0 and . <= 120", ".<=today()", NA)
  )
  chol_ch <- tibble::tibble(
    list_name = c("sex_p", "sex_p", "exit_st", "exit_st"),
    name = c("f", "m", "rec", "dead"),
    `label::english` = c("Female", "Male", "Recovered", "Died"),
    `label::french` = c("F\u00e9minin", "Masculin", "Gu\u00e9ri", "D\u00e9c\u00e9d\u00e9")
  )
  chol_st <- tibble::tibble(form_title = "Cholera Demo", form_id = "cholera_demo", version = "1.0")

  surv_sv <- tibble::tibble(
    type = c(
      "start", "end", "begin_group", "text", "integer", "end_group",
      "begin_repeat", "begin_group", "select_one sex", "integer",
      "select_one yn", "select_multiple symp", "text", "end_group",
      "begin_repeat", "date", "end_repeat", "end_repeat"
    ),
    name = c(
      "start_t", "end_t", "g_hh", "hh_id", "members", NA,
      "r_mem", "g_mem", "sex", "age_years",
      "pregnant", "symptoms", "symp_other", NA,
      "r_visit", "visit_date", NA, NA
    ),
    `label::english` = c(
      "Start", "End", "Household", "HH ID", "Members", NA,
      "Members repeat", "Member details", "Sex", "Age",
      "Pregnant", "Symptoms", "Other symptom", NA,
      "Visits", "Visit date", NA, NA
    ),
    `label::french` = c(
      "Debut", "Fin", "Menage", "ID menage", "Membres", NA,
      "Repetition membres", "Details membre", "Sexe", "Age",
      "Enceinte", "Symptomes", "Autre symptome", NA,
      "Visites", "Date visite", NA, NA
    ),
    repeat_count = c(
      NA, NA, NA, NA, NA, NA,
      "${members}", NA, NA, NA,
      NA, NA, NA, NA,
      NA, NA, NA, NA
    ),
    relevant = c(
      NA, NA, NA, NA, NA, NA,
      NA, NA, NA, NA,
      "${sex}='female' and ${age_years} >= 15 and ${age_years} <= 49",
      NA,
      "selected(., 'other') or ${symptoms} = \"don\u2019t_know\"",
      NA, NA, NA, NA, NA
    ),
    constraint = c(
      NA, NA, NA, NA, ". >= 1 and . <= 30", NA,
      NA, NA, NA, ". >= 0 and . <= 110",
      NA, "if(selected(., 'none'), count-selected(.)=1, true())", NA, NA,
      NA, ".<=today()", NA, NA
    )
  )
  surv_ch <- tibble::tibble(
    list_name = c("sex", "sex", "yn", "yn", "symp", "symp", "symp"),
    name = c("female", "male", "yes", "no", "fever", "other", "don\u2019t_know"),
    `label::english` = c("Female", "Male", "Yes", "No", "Fever", "Other", "Don't know"),
    `label::french` = c("F\u00e9minin", "Masculin", "Oui", "Non", "Fi\u00e8vre", "Autre", "Ne sait pas")
  )
  surv_st <- tibble::tibble(form_title = "Mortality Demo", form_id = "mortality_demo", version = "1.0")

  wb_path <- tempfile(fileext = ".xlsx")
  p_odk1 <- tempfile(fileext = ".xlsx")
  p_odk2 <- tempfile(fileext = ".xlsx")
  p_csv <- tempfile(fileext = ".csv")
  p_xlsx <- tempfile(fileext = ".xlsx")
  on.exit(unlink(c(wb_path, p_odk1, p_odk2, p_csv, p_xlsx)), add = TRUE)

  writexl::write_xlsx(
    list(
      Cholera = chol_sv, Cholera_options = chol_ch, Cholera_settings = chol_st,
      Mortality = surv_sv, Mortality_options = surv_ch, Mortality_settings = surv_st
    ),
    wb_path
  )

  # Auto-detection with sheet=
  d_chol <- read_dict(wb_path, format = "odk", sheet = "Cholera")
  expect_silent(validate_dict(d_chol))
  expect_equal(dict_meta(d_chol)$source_format, "odk")
  expect_equal(dict_meta(d_chol)$title, "Cholera Demo")

  d_mort <- read_dict(wb_path, format = "odk", sheet = "Mortality")
  expect_silent(validate_dict(d_mort))
  expect_equal(unique(d_mort$table), c("main", "r_mem", "r_visit"))
  expect_equal(dict_meta(d_mort)$odk_repeats$r_mem$ext$repeat_count, "${members}")
  expect_equal(dict_meta(d_mort)$odk_repeats$r_visit$parent_table, "r_mem")

  # Double ODK round-trip fixed point
  write_dict(d_mort, p_odk1, format = "odk")
  d_m1 <- read_dict(p_odk1, format = "odk")
  expect_silent(validate_dict(d_m1))
  expect_equal(d_m1$name, d_mort$name)
  expect_equal(d_m1$table, d_mort$table)
  expect_equal(d_m1$group, d_mort$group)
  expect_equal(d_m1$label_french, d_mort$label_french)
  expect_equal(dict_meta(d_m1)$odk_repeats$r_mem$ext$repeat_count, "${members}")

  write_dict(d_m1, p_odk2, format = "odk")
  d_m2 <- read_dict(p_odk2, format = "odk")
  expect_equal(d_m2$relevant, d_m1$relevant)

  # CSV and two-sheet XLSX round-trips
  write_dict(d_mort, p_csv, format = "csv")
  d_csv <- read_dict(p_csv, format = "csv")
  expect_silent(validate_dict(d_csv))
  expect_equal(d_csv$name, d_mort$name)

  write_dict(d_mort, p_xlsx, format = "xlsx")
  d_xlsx <- read_dict(p_xlsx, format = "xlsx")
  expect_silent(validate_dict(d_xlsx))
  expect_equal(d_xlsx$name, d_mort$name)

  # Simulate -> skip logic check -> matchmaker EN->FR -> apply_labels -> gen_dict(sanitise) -> gen_data
  sim <- suppressWarnings(gen_data(d_mort, n = 60L, seed = 42L, missing_rate = 0.0))
  expect_true(all(c("main", "r_mem", "r_visit") %in% names(sim)))
  elig <- sim$r_mem$sex == "female" & sim$r_mem$age_years >= 15L & sim$r_mem$age_years <= 49L
  expect_true(all(is.na(sim$r_mem$pregnant[!elig])))

  flat_m <- dplyr::filter(as_flat(d_mort), table == "r_mem")
  en <- matchmaker::match_df(sim$r_mem, flat_m, from = "option_code", to = "option_label_english", by = "name", order = "option_order")
  fr <- matchmaker::match_df(en, flat_m, from = "option_label_english", to = "option_label_french", by = "name")
  expect_true(all(stats::na.omit(as.character(fr$sex)) %in% c("F\u00e9minin", "Masculin")))

  lbl <- apply_labels(sim, d_mort, lang = "french")
  expect_equal(labelled::var_label(lbl$r_mem$sex), "Sexe")

  d_inf <- suppressMessages(gen_dict(sim, sanitise = TRUE, min_count = 3L))
  expect_silent(validate_dict(d_inf))
  expect_true(isTRUE(dict_meta(d_inf)$sanitised))
  sim2 <- gen_data(d_inf, n = 20L, seed = 9L)
  expect_true(is.list(sim2))
})
