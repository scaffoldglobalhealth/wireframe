test_that("real WHO Go.Data Cholera and Measles JSON templates round-trip and simulate", {
  skip_if_not_installed("jsonlite")

  # --- Cholera ---
  p_chol <- test_path("testdata", "WHO-godata-cholera.json")
  expect_true(file.exists(p_chol))

  d_chol <- read_dict(p_chol, format = "godata")
  expect_true(is_wireframe_dict(d_chol))
  expect_silent(validate_dict(d_chol))
  expect_equal(dict_meta(d_chol)$source_format, "godata")
  expect_equal(dict_meta(d_chol)$title, "Cholera")
  expect_true(all(c("en", "fr", "es", "ar", "ru", "pt") %in% dict_meta(d_chol)$languages))
  expect_true("treatment_plan" %in% d_chol$name)
  expect_false(startsWith(d_chol$label[d_chol$name == "treatment_plan"], "LNG_TEMPLATE_"))
  expect_true(any(!is.na(d_chol$relevant)))

  p_json <- tempfile(fileext = ".json")
  p_csv <- tempfile(fileext = ".csv")
  on.exit(unlink(c(p_json, p_csv)), add = TRUE)

  write_dict(d_chol, p_json, format = "godata")
  d_chol_rt <- read_dict(p_json, format = "godata")
  expect_silent(validate_dict(d_chol_rt))
  expect_equal(d_chol_rt$name, d_chol$name)
  expect_equal(d_chol_rt$type, d_chol$type)
  expect_equal(d_chol_rt$relevant, d_chol$relevant)
  expect_true(all(c("en", "fr", "es", "ar", "ru", "pt") %in% dict_meta(d_chol_rt)$languages))

  write_dict(d_chol, p_csv, format = "csv")
  d_chol_csv <- read_dict(p_csv, format = "csv")
  expect_silent(validate_dict(d_chol_csv))
  expect_equal(d_chol_csv$name, d_chol$name)

  sim_chol <- gen_data(d_chol, n = 35L, seed = 42L)
  expect_equal(nrow(sim_chol), 35L)
  if (requireNamespace("matchmaker", quietly = TRUE)) {
    flat_chol <- as_flat(d_chol)
    rec_chol <- matchmaker::match_df(
      sim_chol, flat_chol,
      from = "option_code", to = "option_label_en",
      by = "name", order = "option_order"
    )
    expect_equal(nrow(rec_chol), 35L)
  }

  d_chol_inf <- suppressMessages(gen_dict(sim_chol, sanitise = TRUE))
  expect_silent(validate_dict(d_chol_inf))
  expect_true(isTRUE(dict_meta(d_chol_inf)$sanitised))
  expect_equal(nrow(gen_data(d_chol_inf, n = 15L, seed = 5L)), 15L)

  # --- Measles / Rubella ---
  p_meas <- test_path("testdata", "WHO-godata-measles.json")
  expect_true(file.exists(p_meas))

  d_meas <- read_dict(p_meas, format = "godata")
  expect_true(is_wireframe_dict(d_meas))
  expect_silent(validate_dict(d_meas))
  expect_equal(dict_meta(d_meas)$source_format, "godata")
  expect_true(nrow(d_meas) >= 28L)

  p_meas_json <- tempfile(fileext = ".json")
  on.exit(unlink(p_meas_json), add = TRUE)
  write_dict(d_meas, p_meas_json, format = "godata")
  d_meas_rt <- read_dict(p_meas_json, format = "godata")
  expect_silent(validate_dict(d_meas_rt))
  expect_equal(d_meas_rt$name, d_meas$name)
  expect_equal(d_meas_rt$type, d_meas$type)

  sim_meas <- gen_data(d_meas, n = 30L, seed = 17L)
  expect_equal(nrow(sim_meas), 30L)
})

test_that("real DHIS2 MSF Cholera XLSX and Pregnancy JSON round-trip and simulate", {
  skip_if_not_installed("jsonlite")

  # --- DHIS2 Pregnancy metadata JSON (BSD-3-Clause, included in tarball) ---
  p_preg <- test_path("testdata", "dhis2-pregnancy-metadata.json")
  expect_true(file.exists(p_preg))

  d_preg <- read_dict(p_preg, format = "dhis2")
  expect_true(is_wireframe_dict(d_preg))
  expect_silent(validate_dict(d_preg))
  expect_equal(dict_meta(d_preg)$source_format, "dhis2")
  expect_true(all(c("main", "tracked_entity") %in% unique(d_preg$table)))

  p_preg_out <- tempfile(fileext = ".json")
  on.exit(unlink(p_preg_out), add = TRUE)
  write_dict(d_preg, p_preg_out, format = "dhis2")
  d_preg_rt <- read_dict(p_preg_out, format = "dhis2")
  expect_silent(validate_dict(d_preg_rt))
  expect_equal(d_preg_rt$name, d_preg$name)
  expect_equal(d_preg_rt$table, d_preg$table)

  sim_preg <- gen_data(d_preg, n = 25L, seed = 11L)
  expect_true(is.list(sim_preg))
  expect_true(all(c("main", "tracked_entity") %in% names(sim_preg)))

  # --- MSF DHIS2 OptionCodes XLSX ---
  p_xlsx <- test_path("testdata", "MSF-outbreak-dhis2-dict.xlsx")
  expect_true(file.exists(p_xlsx))
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")

  d_msf <- read_dict(p_xlsx, format = "dhis2", sheet = "Cholera")
  expect_true(is_wireframe_dict(d_msf))
  expect_silent(validate_dict(d_msf))
  expect_equal(dict_meta(d_msf)$source_format, "dhis2")
  expect_true(nrow(d_msf) > 10L)

  all_opt_lbls <- unlist(lapply(d_msf$options, function(o) o$option_label), use.names = FALSE)
  expect_true(length(all_opt_lbls) > 0L)
  expect_false(any(grepl("^\\[[^]]+\\] ", all_opt_lbls)))

  p_msf_out <- tempfile(fileext = ".xlsx")
  p_msf_json <- tempfile(fileext = ".json")
  p_msf_csv <- tempfile(fileext = ".csv")
  on.exit(unlink(c(p_msf_out, p_msf_json, p_msf_csv)), add = TRUE)

  write_dict(d_msf, p_msf_out, format = "dhis2")
  d_msf_rt <- read_dict(p_msf_out, format = "dhis2")
  expect_silent(validate_dict(d_msf_rt))
  expect_equal(d_msf_rt$name, d_msf$name)
  expect_equal(d_msf_rt$type, d_msf$type)

  write_dict(d_msf, p_msf_json, format = "dhis2")
  d_msf_j <- read_dict(p_msf_json, format = "dhis2")
  expect_silent(validate_dict(d_msf_j))
  expect_equal(d_msf_j$name, d_msf$name)

  write_dict(d_msf, p_msf_csv, format = "csv")
  d_msf_c <- read_dict(p_msf_csv, format = "csv")
  expect_silent(validate_dict(d_msf_c))
  expect_equal(d_msf_c$name, d_msf$name)

  sim_msf <- gen_data(d_msf, n = 30L, seed = 42L)
  expect_equal(nrow(sim_msf), 30L)
  d_msf_inf <- suppressMessages(gen_dict(sim_msf, sanitise = TRUE))
  expect_silent(validate_dict(d_msf_inf))
  expect_true(isTRUE(dict_meta(d_msf_inf)$sanitised))
})

test_that("real tidyverse data-dict.yaml (Alaska otters) round-trips with FK integrity", {
  skip_if_not_installed("yaml")

  p_ot <- test_path("testdata", "tidyverse-otters-datadict.yaml")
  expect_true(file.exists(p_ot))

  d <- read_dict(p_ot, format = "datadict")
  expect_true(is_wireframe_dict(d))
  expect_silent(validate_dict(d))
  expect_equal(dict_meta(d)$source_format, "datadict")
  expect_true(all(c("otters", "measurements", "replicates", "fetuses", "locations") %in% unique(d$table)))
  expect_equal(dict_meta(d)$title, "alaska-otters")

  lat_idx <- which(d$table == "measurements" & d$name == "lat")
  expect_equal(d$type[lat_idx], "decimal")
  expect_equal(d$ext[[lat_idx]]$datadict_type, "number(quantity)")

  sex_opts <- d$options[[which(d$table == "otters" & d$name == "sex")]]
  expect_equal(sex_opts$option_code, c("M", "F", "U"))
  expect_equal(sex_opts$option_label, c("Male", "Female", "Unknown"))

  rels <- dict_meta(d)$relationships
  expect_true(nrow(rels) >= 4L)

  p_yaml <- tempfile(fileext = ".yaml")
  p_csv <- tempfile(fileext = ".csv")
  on.exit(unlink(c(p_yaml, p_csv)), add = TRUE)

  write_dict(d, p_yaml, format = "datadict")
  d_rt <- read_dict(p_yaml, format = "datadict")
  expect_silent(validate_dict(d_rt))
  expect_equal(d_rt$name, d$name)
  expect_equal(d_rt$table, d$table)
  expect_equal(nrow(dict_meta(d_rt)$relationships), nrow(rels))

  write_dict(d, p_csv, format = "csv")
  d_csv <- read_dict(p_csv, format = "csv")
  expect_silent(validate_dict(d_csv))
  expect_equal(d_csv$name, d$name)

  sim <- suppressWarnings(gen_data(d, n = 25L, seed = 42L))
  expect_true(is.list(sim))
  expect_true(all(sim$measurements$otter_no %in% sim$otters$otter_no))
  expect_true(all(sim$replicates$measurement_id %in% sim$measurements$measurement_id))
  expect_true(all(sim$fetuses$measurement_id %in% sim$measurements$measurement_id))
  expect_true(all(sim$measurements$location %in% sim$locations$location))

  d_inf <- suppressMessages(gen_dict(sim, sanitise = TRUE))
  expect_silent(validate_dict(d_inf))
  expect_true(isTRUE(dict_meta(d_inf)$sanitised))
})

test_that("real REDCapR CSV dictionaries round-trip, sanitise identifiers, and simulate", {
  # --- validation-types-1 ---
  p_vt <- test_path("testdata", "redcap-validation-types.csv")
  expect_true(file.exists(p_vt))

  d_vt <- read_dict(p_vt, format = "redcap")
  expect_true(is_wireframe_dict(d_vt))
  expect_silent(validate_dict(d_vt))
  expect_equal(dict_meta(d_vt)$source_format, "redcap")
  expect_equal(d_vt$type[d_vt$name == "v_number_3dp"], "decimal")
  expect_equal(d_vt$type[d_vt$name == "v_number_4dp_comma_decimal"], "decimal")

  p_vt_csv <- tempfile(fileext = ".csv")
  on.exit(unlink(p_vt_csv), add = TRUE)

  write_dict(d_vt, p_vt_csv, format = "redcap")
  raw_vt <- utils::read.csv(p_vt_csv, check.names = FALSE, stringsAsFactors = FALSE)
  expect_equal(names(raw_vt), wireframe:::REDCAP_HEADERS)
  d_vt_rt <- read_dict(p_vt_csv, format = "redcap")
  expect_silent(validate_dict(d_vt_rt))
  expect_equal(d_vt_rt$name, d_vt$name)

  if (requireNamespace("readxl", quietly = TRUE) && requireNamespace("writexl", quietly = TRUE)) {
    p_vt_xlsx <- tempfile(fileext = ".xlsx")
    on.exit(unlink(p_vt_xlsx), add = TRUE)
    write_dict(d_vt, p_vt_xlsx, format = "redcap")
    d_vt_x <- read_dict(p_vt_xlsx, format = "redcap")
    expect_silent(validate_dict(d_vt_x))
    expect_equal(d_vt_x$name, d_vt$name)
  }

  # --- simple ---
  p_sm <- test_path("testdata", "redcap-simple.csv")
  expect_true(file.exists(p_sm))

  d_sm <- read_dict(p_sm, format = "redcap")
  expect_true(is_wireframe_dict(d_sm))
  expect_silent(validate_dict(d_sm))
  expect_equal(dict_meta(d_sm)$source_format, "redcap")
  expect_equal(unique(d_sm$table), "main")

  ds <- sanitise_dict(d_sm, quiet = TRUE)
  aud <- dict_meta(ds)$privacy_audit
  pii_names <- aud$name[grepl("pii", aud$action)]
  expect_true(all(c("name_first", "name_last", "dob", "email") %in% pii_names))

  sim_sm <- gen_data(d_sm, n = 30L, seed = 42L)
  expect_true(is.data.frame(sim_sm))
  expect_equal(nrow(sim_sm), 30L)
  d_sm_inf <- suppressMessages(gen_dict(sim_sm, sanitise = TRUE))
  expect_silent(validate_dict(d_sm_inf))
})

test_that("real CDISC Define-XML 1.0 (pilot01) and 2.1 (rwdl) round-trip and simulate", {
  skip_if_not_installed("xml2")

  # --- Define-XML 1.0 (22 SDTM domains, 313 ItemGroupDef vars, 68 CodeLists) ---
  p_p01 <- test_path("testdata", "cdisc-pilot01-define.xml")
  expect_true(file.exists(p_p01))

  d_p01 <- read_dict(p_p01, format = "cdisc")
  expect_true(is_wireframe_dict(d_p01))
  expect_silent(validate_dict(d_p01))
  expect_equal(dict_meta(d_p01)$source_format, "cdisc")
  expect_equal(length(unique(d_p01$table)), 22L)
  # 313 domain-level ItemGroupDef variables (the remaining 226 ItemDefs are value-level ValueListDef rows)
  expect_equal(nrow(d_p01), 313L)

  rels <- dict_meta(d_p01)$relationships
  expect_true(nrow(rels) > 0L)
  expect_true(all(rels$parent_table == "DM"))
  expect_true(all(c("AE", "VS") %in% rels$child_table))

  p_p01_xml <- tempfile(fileext = ".xml")
  p_p01_csv <- tempfile(fileext = ".csv")
  on.exit(unlink(c(p_p01_xml, p_p01_csv)), add = TRUE)

  write_dict(d_p01, p_p01_xml, format = "cdisc")
  d_p01_rt <- read_dict(p_p01_xml, format = "cdisc")
  expect_silent(validate_dict(d_p01_rt))
  expect_equal(d_p01_rt$table, d_p01$table)
  expect_equal(d_p01_rt$name, d_p01$name)
  expect_equal(nrow(dict_meta(d_p01_rt)$relationships), nrow(rels))

  write_dict(d_p01, p_p01_csv, format = "csv")
  d_p01_csv <- read_dict(p_p01_csv, format = "csv")
  expect_silent(validate_dict(d_p01_csv))
  expect_equal(nrow(d_p01_csv), nrow(d_p01))

  sim_p01 <- gen_data(d_p01, n = 15L, seed = 42L)
  expect_true(is.list(sim_p01))
  expect_true(all(sim_p01$AE$USUBJID %in% sim_p01$DM$USUBJID))
  expect_true(all(sim_p01$VS$USUBJID %in% sim_p01$DM$USUBJID))

  d_p01_inf <- suppressMessages(gen_dict(sim_p01, sanitise = TRUE))
  expect_silent(validate_dict(d_p01_inf))
  expect_true(isTRUE(dict_meta(d_p01_inf)$sanitised))

  # --- Define-XML 2.1 (RWD Lineage Example 1) ---
  p_rwd <- test_path("testdata", "cdisc-rwdl-define21.xml")
  expect_true(file.exists(p_rwd))

  d_rwd <- read_dict(p_rwd, format = "cdisc")
  expect_true(is_wireframe_dict(d_rwd))
  expect_silent(validate_dict(d_rwd))
  expect_equal(dict_meta(d_rwd)$source_format, "cdisc")
  expect_equal(unique(d_rwd$table), "CE")

  p_rwd_xml <- tempfile(fileext = ".xml")
  on.exit(unlink(p_rwd_xml), add = TRUE)
  write_dict(d_rwd, p_rwd_xml, format = "cdisc")
  d_rwd_rt <- read_dict(p_rwd_xml, format = "cdisc")
  expect_silent(validate_dict(d_rwd_rt))
  expect_equal(d_rwd_rt$name, d_rwd$name)
})
