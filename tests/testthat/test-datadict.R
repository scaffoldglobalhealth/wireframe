test_that("data-dict.yaml single-table round-trip preserves schema and metadata", {
  skip_if_not_installed("yaml")
  tmp_in <- tempfile(fileext = ".yaml")
  tmp_out <- tempfile(fileext = ".yaml")
  on.exit(unlink(c(tmp_in, tmp_out)), add = TRUE)

  yaml_text <- paste(
    "title: Outbreak Linelist",
    "version: '1.0'",
    "columns:",
    "  case_id:",
    "    type: string",
    "    label: Case ID",
    "    constraints:",
    "      required: true",
    "      unique: true",
    "  age:",
    "    type: integer",
    "    label: Age",
    "    label_fr: Age (ans)",
    "    units: years",
    "    range: [0, 120]",
    "    description: Age at admission",
    "    details: Self-reported if unknown",
    "  temp_c:",
    "    type: number",
    "    range: [34.0, null]",
    "  sex:",
    "    type: enum",
    "    label: Sex",
    "    values:",
    "      - value: F",
    "        label: Female",
    "        label_fr: Femme",
    "      - value: M",
    "        label: Male",
    "        label_fr: Homme",
    "      - value: U",
    "        label: Unknown",
    "        is_missing: true",
    "  pregnant:",
    "    type: boolean",
    "    relevant: sex == 'F'",
    "  symptoms:",
    "    type: list",
    "    values: [fever, cough, diarrhea]",
    "  onset_date:",
    "    type: date",
    "    range: ['2024-01-01', '2024-12-31']",
    "    constraints:",
    "      assert: onset_date >= '2024-01-01'",
    sep = "\n"
  )
  writeLines(yaml_text, tmp_in)

  d <- read_dict(tmp_in, format = "datadict_yaml")
  expect_s3_class(d, "wireframe_dict")
  expect_true(validate_dict(d, error = FALSE)$valid)
  expect_equal(dict_meta(d)$source_format, "datadict_yaml")
  expect_equal(dict_meta(d)$title, "Outbreak Linelist")
  expect_true("fr" %in% dict_meta(d)$languages)

  age_row <- d[d$name == "age", ]
  expect_equal(age_row$type, "integer")
  expect_equal(age_row$min, "0")
  expect_equal(age_row$max, "120")
  expect_equal(age_row$units, "years")
  expect_equal(age_row$label_fr, "Age (ans)")
  expect_equal(age_row$ext[[1L]]$details, "Self-reported if unknown")

  temp_row <- d[d$name == "temp_c", ]
  expect_equal(temp_row$type, "decimal")
  expect_equal(temp_row$min, "34")
  expect_true(is.na(temp_row$max))

  sex_opt <- d$options[[which(d$name == "sex")]]
  expect_equal(sex_opt$option_code, c("F", "M", "U"))
  expect_equal(sex_opt$option_label_fr[1L], "Femme")
  expect_true(sex_opt$is_missing[3L])

  expect_equal(d$type[d$name == "symptoms"], "select_multiple")
  expect_equal(d$relevant[d$name == "pregnant"], "sex == 'F'")

  # Write back and re-read
  write_dict(d, tmp_out, format = "datadict_yaml")
  d2 <- read_dict(tmp_out, format = "datadict_yaml")
  expect_true(validate_dict(d2, error = FALSE)$valid)
  expect_equal(d2$name, d$name)
  expect_equal(d2$type, d$type)
  expect_equal(d2$min, d$min)
  expect_equal(d2$max, d$max)
  expect_equal(d2$ext[[which(d2$name == "age")]]$details, "Self-reported if unknown")

  # Simulate synthetic data directly
  sim <- gen_data(d, n = 40, seed = 11)
  expect_equal(nrow(sim), 40L)
  expect_true(all(is.na(sim$pregnant[sim$sex != "F"])))
})

test_that("data-dict.yaml multi-table round-trip preserves foreign keys", {
  skip_if_not_installed("yaml")
  tmp <- tempfile(fileext = ".yml")
  tmp2 <- tempfile(fileext = ".yml")
  on.exit(unlink(c(tmp, tmp2)), add = TRUE)

  yaml_text <- paste(
    "title: Multi-table study",
    "tables:",
    "  patients:",
    "    columns:",
    "      pid:",
    "        type: string",
    "        constraints:",
    "          primary_key: true",
    "      age:",
    "        type: integer",
    "        range: [0, 99]",
    "  visits:",
    "    columns:",
    "      vid:",
    "        type: string",
    "      pid:",
    "        type: string",
    "        constraints:",
    "          foreign_key: patients.pid",
    "      temp:",
    "        type: number",
    "        range: [35, 42]",
    sep = "\n"
  )
  writeLines(yaml_text, tmp)

  d <- read_dict(tmp, format = "datadict_yaml")
  expect_true(validate_dict(d, error = FALSE)$valid)
  expect_equal(unique(d$table), c("patients", "visits"))
  rels <- dict_meta(d)$relationships
  expect_equal(nrow(rels), 1L)
  expect_equal(rels$parent_table, "patients")
  expect_equal(rels$parent_key, "pid")
  expect_equal(rels$child_table, "visits")

  write_dict(d, tmp2, format = "datadict_yaml")
  d2 <- read_dict(tmp2, format = "datadict_yaml")
  expect_equal(nrow(dict_meta(d2)$relationships), 1L)
  sim <- gen_data(d2, n = 20, seed = 7)
  expect_true(is.list(sim))
  expect_true(all(sim$visits$pid %in% sim$patients$pid))
})

test_that("data-dict.yaml regression fixes: YAML 1.1 codes, multi-assert parens, clean FKs, filter sync, examples PII", {
  skip_if_not_installed("yaml")
  tmp <- tempfile(fileext = ".yaml")
  tmp_out <- tempfile(fileext = ".yaml")
  on.exit(unlink(c(tmp, tmp_out)), add = TRUE)

  yaml_text <- paste(
    "tables:",
    "  Patients:",
    "    columns:",
    "      PatientID:",
    "        type: string",
    "        examples: ['SECRET-001', 'SECRET-002']",
    "        constraints: [primary_key]",
    "      country:",
    "        type: enum",
    "        values: {NO: Norway, Y: YesCode, N: NoCode}",
    "      yn_flag:",
    "        type: enum",
    "        values: [yes, no]",
    "      tags:",
    "        type: list",
    "      score:",
    "        type: integer",
    "        constraints:",
    "          assert:",
    "            - \"score > 1 or score < -1\"",
    "            - \"score != 0\"",
    "  Visits:",
    "    columns:",
    "      VisitID:",
    "        type: string",
    "      PatientID:",
    "        type: string",
    "        constraints:",
    "          foreign_key: Patients.PatientID",
    "  Labs:",
    "    columns:",
    "      LabID:",
    "        type: string",
    "relationships:",
    "  - cardinality: one-to-many",
    "    join: Patients.PatientID = Visits.PatientID",
    "  - cardinality: one-to-many",
    "    join: Patients.PatientID = Labs.LabID",
    sep = "\n"
  )
  writeLines(yaml_text, tmp)

  d <- read_dict(tmp, format = "datadict_yaml", clean = TRUE)
  expect_true(validate_dict(d, error = FALSE)$valid)

  # YAML 1.1 boolean-like codes remain literal strings
  c_opt <- d$options[[which(d$name == "country")]]
  expect_equal(c_opt$option_code, c("NO", "Y", "N"))
  yn_opt <- d$options[[which(d$name == "yn_flag")]]
  expect_equal(yn_opt$option_code, c("yes", "no"))

  # list without values maps to text (not select_multiple)
  expect_equal(d$type[d$name == "tags"], "text")

  # multi-assert preserves precedence via parentheses
  expect_equal(d$constraint[d$name == "score"], "(score > 1 or score < -1) and score != 0")

  # clean = TRUE remaps FK keys in meta$relationships
  rels <- dict_meta(d)$relationships
  pv_rel <- rels[rels$child_table == "Visits", ]
  expect_equal(pv_rel$parent_key, "patientid")
  expect_equal(pv_rel$child_key, "patientid")

  # Filtering out Labs drops Labs relationship on YAML write
  d_sub <- dplyr::filter(d, table %in% c("Patients", "Visits"))
  write_dict(d_sub, tmp_out, format = "datadict_yaml")
  raw_out <- yaml::read_yaml(tmp_out, eval.expr = FALSE)
  expect_equal(length(raw_out$relationships), 1L)

  # apply_sanitisation strips ext$examples from selected PII rows
  ds <- apply_sanitisation(d_sub, "patientid", table = "Patients")
  pid_ext <- ds$ext[[which(ds$table == "Patients" & ds$name == "patientid")]]
  expect_true(is.null(pid_ext$examples))
})
