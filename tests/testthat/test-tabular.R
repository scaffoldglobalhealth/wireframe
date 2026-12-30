test_that("CSV flat adapter round-trips single and multi-table dictionaries", {
  d <- new_wireframe_dict(tibble::tibble(
    table = c("main", "main", "lab"),
    name = c("age", "sex", "result"),
    type = c("integer", "select_one", "select_one"),
    label = c("Age", "Sex", "Result"),
    label_fr = c("Age", "Sexe", "Resultat"),
    choice_list = c(NA, "sex", "res"),
    min = c("0", NA, NA),
    max = c("110", NA, NA),
    options = list(
      tibble::tibble(),
      tibble::tibble(option_code = c("f", "m"), option_label = c("Female", "Male"), option_label_fr = c("Femme", "Homme"), option_order = 1:2),
      tibble::tibble(option_code = c("pos", "neg"), option_label = c("Positive", "Negative"), option_label_fr = c("Positif", "Negatif"), option_order = 1:2)
    )
  ))

  p <- tempfile(fileext = ".csv")
  on.exit(unlink(p), add = TRUE)

  write_dict(d, p, format = "csv")
  d2 <- read_dict(p, format = "csv")
  expect_true(is_wireframe_dict(d2))
  expect_silent(validate_dict(d2))
  expect_equal(d2$table, d$table)
  expect_equal(d2$name, d$name)
  expect_equal(d2$type, d$type)
  expect_equal(d2$min, d$min)
  expect_equal(d2$max, d$max)
  expect_equal(d2$label_fr, d$label_fr)
  expect_equal(d2$options[[2]]$option_label_fr, c("Femme", "Homme"))
})

test_that("two-sheet XLSX adapter round-trips and auto-detects format", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")

  d <- new_wireframe_dict(tibble::tibble(
    name = c("age", "outcome"),
    type = c("integer", "select_one"),
    label = c("Age", "Outcome"),
    choice_list = c(NA, "outcome"),
    min = c("0", NA),
    max = c("99", NA),
    options = list(
      tibble::tibble(),
      tibble::tibble(option_code = c("alive", "dead"), option_label = c("Alive", "Dead"), option_order = 1:2)
    )
  ))

  p <- tempfile(fileext = ".xlsx")
  on.exit(unlink(p), add = TRUE)

  write_dict(d, p, format = "xlsx")
  expect_equal(sort(tolower(readxl::excel_sheets(p))), c("choices", "variables"))

  d2 <- read_dict(p, format = "xlsx")
  expect_equal(dict_meta(d2)$source_format, "xlsx")
  expect_silent(validate_dict(d2))
  expect_equal(d2$name, d$name)
  expect_equal(d2$options[[2]]$option_code, c("alive", "dead"))
})

test_that("missing, invalid, or unsupported format errors clearly and .xls write is blocked", {
  p <- tempfile(fileext = ".csv")
  writeLines("name,type\nx,text", p)
  on.exit(unlink(p), add = TRUE)

  expect_error(read_dict(p), "`format` must be a single non-empty string")
  expect_error(read_dict(p, format = NULL), "`format` must be a single non-empty string")
  expect_error(read_dict(p, format = NA_character_), "`format` must be a single non-empty string")
  expect_error(read_dict(p, format = "unknown_fmt"), "Unsupported dictionary format")
  d <- new_wireframe_dict(tibble::tibble(name = "x", type = "text"))
  expect_error(write_dict(d, p), "`format` must be a single non-empty string")
  expect_error(write_dict(d, p, format = "unknown_fmt"), "Unsupported dictionary format")

  # Explicit format cannot bypass legacy .xls guard
  p_xls <- tempfile(fileext = ".xls")
  expect_error(write_dict(d, p_xls, format = "redcap"), "legacy '.xls'")
  expect_error(write_dict(d, p_xls, format = "dhis2"), "legacy '.xls'")
})

test_that("CSV preserves leading zeros, T/F, and NA codes; xlsx respects types and .xls errors on write", {
  d <- new_wireframe_dict(tibble::tibble(
    name = "country",
    type = "select_one",
    label = "Country",
    choice_list = "iso",
    required = TRUE,
    options = list(tibble::tibble(
      option_code = c("01", "T", "NA"),
      option_label = c("Code 01", "TrueLand", "Namibia"),
      option_order = 1:3
    ))
  ))
  p <- tempfile(fileext = ".csv")
  on.exit(unlink(p), add = TRUE)
  write_dict(d, p, format = "csv")
  d2 <- read_dict(p, format = "csv")
  expect_equal(d2$options[[1]]$option_code, c("01", "T", "NA"))
  expect_true(isTRUE(d2$required[1]))

  # Writing .xls errors cleanly
  p_xls <- tempfile(fileext = ".xls")
  expect_error(write_dict(d, p_xls, format = "xlsx"), "legacy '.xls'")

  # read_dict_xlsx does not attach choice list to non-categorical variable sharing a name
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")
  p_x <- tempfile(fileext = ".xlsx")
  on.exit(unlink(p_x), add = TRUE)
  writexl::write_xlsx(list(
    variables = tibble::tibble(name = c("status", "note"), type = c("text", "text")),
    choices = tibble::tibble(choice_list = "status", option_code = "a", option_label = "A", option_order = 1L)
  ), p_x)
  dx <- read_dict(p_x, format = "xlsx")
  expect_equal(nrow(dx$options[[which(dx$name == "status")]]), 0L)
})

test_that("CSV round-trip preserves is_missing flags and handles UTF-8 BOM", {
  d <- new_wireframe_dict(tibble::tibble(
    name = "status",
    type = "select_one",
    label = "Status",
    choice_list = "st",
    options = list(tibble::tibble(
      option_code = c("1", "9"),
      option_label = c("Alive", "Unknown"),
      option_order = 1:2,
      is_missing = c(FALSE, TRUE)
    ))
  ))
  p <- tempfile(fileext = ".csv")
  on.exit(unlink(p), add = TRUE)
  write_dict(d, p, format = "csv")
  d2 <- read_dict(p, format = "csv")
  expect_false("is_missing" %in% names(d2))
  expect_equal(d2$options[[1]]$is_missing, c(FALSE, TRUE))

  # Prepend UTF-8 BOM and verify `name` column is still detected
  raw_bytes <- readBin(p, "raw", n = file.info(p)$size)
  p_bom <- tempfile(fileext = ".csv")
  on.exit(unlink(p_bom), add = TRUE)
  writeBin(c(as.raw(c(0xef, 0xbb, 0xbf)), raw_bytes), p_bom)
  d_bom <- read_dict(p_bom, format = "csv")
  expect_equal(d_bom$name, "status")
})
