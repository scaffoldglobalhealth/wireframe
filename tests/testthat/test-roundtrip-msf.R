test_that("full round-trip with vendored MSF Cholera (ODK intersectional) dictionary", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")
  skip_if_not_installed("matchmaker")

  path <- test_path("testdata", "MSF-outbreak-intersectional-dict.xlsx")
  expect_true(file.exists(path))

  d <- read_dict(path, format = "odk", sheet = "Cholera")
  expect_true(is_wireframe_dict(d))
  expect_silent(validate_dict(d))
  expect_equal(dict_meta(d)$source_format, "odk")
  expect_true(all(c("english", "french") %in% dict_meta(d)$languages))

  # ODK round-trip
  p_odk <- tempfile(fileext = ".xlsx")
  p_csv <- tempfile(fileext = ".csv")
  p_xlsx <- tempfile(fileext = ".xlsx")
  on.exit(unlink(c(p_odk, p_csv, p_xlsx)), add = TRUE)

  write_dict(d, p_odk, format = "odk")
  d_odk <- read_dict(p_odk, format = "odk")
  expect_silent(validate_dict(d_odk))
  expect_equal(d_odk$name, d$name)
  expect_equal(d_odk$table, d$table)
  expect_equal(d_odk$group, d$group)
  expect_equal(d_odk$type, d$type)
  expect_equal(d_odk$label_french, d$label_french)

  # CSV and two-sheet XLSX round-trips
  write_dict(d, p_csv, format = "csv")
  d_csv <- read_dict(p_csv, format = "csv")
  expect_silent(validate_dict(d_csv))
  expect_equal(d_csv$name, d$name)
  expect_equal(d_csv$type, d$type)

  write_dict(d, p_xlsx, format = "xlsx")
  d_xlsx <- read_dict(p_xlsx, format = "xlsx")
  expect_silent(validate_dict(d_xlsx))
  expect_equal(d_xlsx$name, d$name)
  expect_equal(d_xlsx$type, d$type)

  # Simulation + matchmaker recode + re-infer + sanitise + re-simulate
  sim <- gen_data(d, n = 40L, seed = 42L)
  expect_equal(nrow(sim), 40L)
  expect_equal(ncol(sim), nrow(d))

  flat <- as_flat(d)
  en <- matchmaker::match_df(
    sim, flat,
    from = "option_code", to = "option_label_english",
    by = "name", order = "option_order"
  )
  fr <- matchmaker::match_df(
    en, flat,
    from = "option_label_english", to = "option_label_french",
    by = "name"
  )
  expect_equal(nrow(fr), 40L)

  d_inf <- suppressMessages(gen_dict(sim, sanitise = TRUE))
  expect_silent(validate_dict(d_inf))
  expect_true(isTRUE(dict_meta(d_inf)$sanitised))
  sim2 <- gen_data(d_inf, n = 20L, seed = 7L)
  expect_equal(nrow(sim2), 20L)
})

test_that("full round-trip with vendored MSF Mortality (ODK survey) dictionary", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")
  skip_if_not_installed("matchmaker")

  path <- test_path("testdata", "MSF-survey-dict.xlsx")
  expect_true(file.exists(path))

  d <- read_dict(path, format = "odk", sheet = "Mortality")
  expect_true(is_wireframe_dict(d))
  expect_silent(validate_dict(d))
  expect_true(all(c("main", "r1", "r2") %in% unique(d$table)))
  expect_true(all(c("english", "french") %in% dict_meta(d)$languages))

  # All 88 MSF skip-logic rules translate cleanly to the mini-DSL
  n_raw_rel <- sum(vapply(d$ext, function(e) !is.null(e[["raw_relevant"]]), logical(1)))
  expect_equal(n_raw_rel, 0L)

  p_odk1 <- tempfile(fileext = ".xlsx")
  p_odk2 <- tempfile(fileext = ".xlsx")
  p_csv <- tempfile(fileext = ".csv")
  p_xlsx <- tempfile(fileext = ".xlsx")
  on.exit(unlink(c(p_odk1, p_odk2, p_csv, p_xlsx)), add = TRUE)

  # Double ODK round-trip reaches an exact canonical fixed point
  write_dict(d, p_odk1, format = "odk")
  d_odk1 <- read_dict(p_odk1, format = "odk")
  expect_silent(validate_dict(d_odk1))
  expect_equal(d_odk1$name, d$name)
  expect_equal(d_odk1$table, d$table)
  expect_equal(d_odk1$group, d$group)
  expect_equal(d_odk1$type, d$type)
  expect_equal(d_odk1$label_french, d$label_french)

  write_dict(d_odk1, p_odk2, format = "odk")
  d_odk2 <- read_dict(p_odk2, format = "odk")
  expect_equal(d_odk2$relevant, d_odk1$relevant)

  # CSV and two-sheet XLSX round-trips
  write_dict(d, p_csv, format = "csv")
  d_csv <- read_dict(p_csv, format = "csv")
  expect_silent(validate_dict(d_csv))
  expect_equal(d_csv$name, d$name)

  write_dict(d, p_xlsx, format = "xlsx")
  d_xlsx <- read_dict(p_xlsx, format = "xlsx")
  expect_silent(validate_dict(d_xlsx))
  expect_equal(d_xlsx$name, d$name)

  # Simulation (expected warnings only for MSF's today()/if() constraints and upstream typo)
  sim <- suppressWarnings(gen_data(d, n = 40L, seed = 42L))
  expect_true(is.list(sim))
  expect_true(all(c("main", "r1", "r2") %in% names(sim)))
  expect_equal(nrow(sim$r1), 40L)

  # French value translation on repeat table r1
  flat_r1 <- dplyr::filter(as_flat(d), table == "r1")
  en <- matchmaker::match_df(
    sim$r1, flat_r1,
    from = "option_code", to = "option_label_english",
    by = "name", order = "option_order"
  )
  fr <- matchmaker::match_df(
    en, flat_r1,
    from = "option_label_english", to = "option_label_french",
    by = "name"
  )
  expect_true(any(stats::na.omit(as.character(fr$sex)) %in% c("F\u00e9minin", "Masculin")))

  # Re-infer + sanitise + re-simulate
  d_inf <- suppressMessages(gen_dict(sim, sanitise = TRUE))
  expect_silent(validate_dict(d_inf))
  expect_true(isTRUE(dict_meta(d_inf)$sanitised))
  sim2 <- suppressWarnings(gen_data(d_inf, n = 20L, seed = 7L))
  expect_true(is.list(sim2))
})
