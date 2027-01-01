test_that("dhis2_make_uid generates valid unique 11-char UIDs without overflow", {
  seeds <- c("main::age", "main::sex", "os::outcome", "opt::osOut123456::REC", "opt::osOut123456::DIE")
  uids <- vapply(seeds, function(s) wireframe:::dhis2_make_uid(s), character(1))
  expect_equal(length(unique(uids)), length(seeds))
  expect_true(all(grepl("^[A-Za-z][A-Za-z0-9]{10}$", uids)))
  expect_equal(unname(uids[1L]), wireframe:::dhis2_make_uid(seeds[1L]))
})

test_that("DHIS2 metadata JSON round-trip preserves UIDs, bounds, confidential flag, and optionSet valueType", {
  skip_if_not_installed("jsonlite")
  tmp_in <- tempfile(fileext = ".json")
  tmp_out <- tempfile(fileext = ".json")
  on.exit(unlink(c(tmp_in, tmp_out)), add = TRUE)

  payload <- list(
    dataElements = list(
      list(
        id = "deAge123456",
        code = "age_yrs",
        name = "Age in years",
        shortName = "Age",
        valueType = "INTEGER_ZERO_OR_POSITIVE",
        domainType = "TRACKER",
        aggregationType = "AVERAGE"
      ),
      list(
        id = "dePct123456",
        code = "vax_cov",
        name = "Coverage",
        shortName = "Cov",
        valueType = "PERCENTAGE",
        domainType = "AGGREGATE",
        aggregationType = "AVERAGE"
      ),
      list(
        id = "deOut123456",
        code = "outcome",
        name = "Outcome",
        shortName = "Outcome",
        valueType = "TEXT",
        domainType = "TRACKER",
        aggregationType = "NONE",
        optionSet = list(id = "osOut123456")
      ),
      list(
        id = "deGps123456",
        code = "loc",
        name = "Location",
        shortName = "Loc",
        valueType = "COORDINATE",
        domainType = "TRACKER",
        aggregationType = "NONE"
      )
    ),
    trackedEntityAttributes = list(
      list(
        id = "teaId123456",
        code = "pat_id",
        name = "Patient ID",
        shortName = "PID",
        valueType = "TEXT",
        unique = TRUE,
        confidential = TRUE
      )
    ),
    optionSets = list(
      list(
        id = "osOut123456",
        name = "Outcome Set",
        valueType = "TEXT",
        options = list(
          list(id = "opt12345678", code = "REC", name = "Recovered", sortOrder = 1L),
          list(id = "opt22345678", code = "DIE", name = "Died", sortOrder = 2L)
        )
      )
    )
  )
  jsonlite::write_json(payload, tmp_in, auto_unbox = TRUE, pretty = TRUE)

  d <- read_dict(tmp_in, format = "dhis2")
  expect_s3_class(d, "wireframe_dict")
  expect_equal(dict_meta(d)$source_format, "dhis2")
  expect_true(validate_dict(d, error = FALSE)$valid)
  expect_equal(d$table[d$name == "pat_id"], "tracked_entity")
  expect_true(isTRUE(d$unique[d$name == "pat_id"]))
  expect_true(isTRUE(d$ext[[which(d$name == "pat_id")]]$dhis2_confidential))
  expect_equal(d$min[d$name == "age_yrs"], "0")
  expect_equal(d$min[d$name == "vax_cov"], "0")
  expect_equal(d$max[d$name == "vax_cov"], "100")
  expect_equal(d$type[d$name == "outcome"], "select_one")
  expect_equal(d$type[d$name == "loc"], "geopoint")
  expect_equal(d$ext[[which(d$name == "outcome")]]$dhis2_uid, "deOut123456")

  write_dict(d, tmp_out, format = "dhis2")
  out_json <- jsonlite::read_json(tmp_out, simplifyVector = FALSE)
  expect_true(length(out_json$dataElements) == 4L)
  expect_true(length(out_json$trackedEntityAttributes) == 1L)
  expect_equal(out_json$optionSets[[1L]]$valueType, "TEXT")
  expect_equal(out_json$dataElements[[3L]]$id, "deOut123456")

  d2 <- read_dict(tmp_out, format = "dhis2")
  expect_equal(d2$name, d$name)
  expect_equal(d2$options[[which(d2$name == "outcome")]]$option_code, c("REC", "DIE"))

  # Writing a fresh dict with no ext produces valid unique UIDs for every element & optionSet
  d_fresh <- new_wireframe_dict(tibble::tibble(
    name = c("status_a", "status_b"),
    type = c("select_one", "select_one"),
    label = c("Status A", "Status B"),
    choice_list = c("shared_os", "shared_os"),
    options = list(
      tibble::tibble(option_code = c("Y", "N"), option_label = c("Yes", "No"), option_order = 1:2, is_missing = FALSE),
      tibble::tibble(option_code = c("Y", "X"), option_label = c("Yes", "Other"), option_order = 1:2, is_missing = FALSE)
    )
  ))
  tmp_fresh <- tempfile(fileext = ".json")
  on.exit(unlink(tmp_fresh), add = TRUE)
  write_dict(d_fresh, tmp_fresh, format = "dhis2")
  j_fresh <- jsonlite::read_json(tmp_fresh, simplifyVector = FALSE)
  de_uids <- vapply(j_fresh$dataElements, function(el) el$id, character(1))
  os_uids <- vapply(j_fresh$optionSets, function(os) os$id, character(1))
  expect_true(all(grepl("^[A-Za-z][A-Za-z0-9]{10}$", c(de_uids, os_uids))))
  expect_equal(length(unique(de_uids)), 2L)
  expect_equal(length(unique(os_uids)), 2L)
})

test_that("DHIS2 OptionCodes XLSX round-trip strips [code] prefix", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")
  tmp_in <- tempfile(fileext = ".xlsx")
  tmp_out <- tempfile(fileext = ".xlsx")
  on.exit(unlink(c(tmp_in, tmp_out)), add = TRUE)

  de <- data.frame(
    data_element_uid = c("uid1", "uid2"),
    data_element_code = c("sex", "alive"),
    data_element_name = c("Sex", "Alive"),
    data_element_value_type = c("TEXT", "TRUE_ONLY"),
    optionset_uid = c("osSex", NA_character_),
    optionset_name = c("Sex Options", NA_character_),
    stringsAsFactors = FALSE
  )
  oc <- data.frame(
    optionset_uid = c("osSex", "osSex"),
    optionset_name = c("Sex Options", "Sex Options"),
    option_code = c("F", "M"),
    option_name = c("[F] Female", "[M] Male"),
    stringsAsFactors = FALSE
  )
  writexl::write_xlsx(list(Outbreak = de, OptionCodes = oc), tmp_in)

  d <- read_dict(tmp_in, format = "dhis2")
  expect_equal(dict_meta(d)$source_format, "dhis2")
  expect_equal(d$type, c("select_one", "boolean"))
  expect_equal(d$options[[1L]]$option_label, c("Female", "Male"))

  write_dict(d, tmp_out, format = "dhis2")
  expect_equal(readxl::excel_sheets(tmp_out), c("DataElements", "OptionCodes"))
  d2 <- read_dict(tmp_out, format = "dhis2")
  expect_equal(d2$options[[1L]]$option_label, c("Female", "Male"))
})
