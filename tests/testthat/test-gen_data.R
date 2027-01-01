test_that("gen_data enforces types, bounds, skip logic, constraints, and seed", {
  d <- new_wireframe_dict(tibble::tibble(
    name = c("case_id", "age", "temp", "sex", "pregnant", "symptoms", "admit_date", "discharge_date", "hospitalised", "loc"),
    type = c("text", "integer", "decimal", "select_one", "select_one", "select_multiple", "date", "date", "boolean", "geopoint"),
    label = c("ID", "Age", "Temp", "Sex", "Pregnant", "Symptoms", "Admit", "Discharge", "Hospitalised", "Location"),
    choice_list = c(NA, NA, NA, "sex", "yn", "symp", NA, NA, NA, NA),
    required = c(TRUE, TRUE, FALSE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE),
    unique = c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE),
    min = c(NA, "0", "35.0", NA, NA, NA, "2025-01-01", "2025-01-01", NA, NA),
    max = c(NA, "90", "42.0", NA, NA, NA, "2025-03-01", "2025-04-01", NA, NA),
    relevant = c(NA, NA, NA, NA, "sex == 'f'", NA, NA, NA, NA, NA),
    constraint = c(NA, NA, NA, NA, NA, NA, NA, "discharge_date >= admit_date", NA, NA),
    options = list(
      tibble::tibble(), tibble::tibble(), tibble::tibble(),
      tibble::tibble(option_code = c("f", "m"), option_label = c("Female", "Male"), option_label_fr = c("Femme", "Homme"), option_order = 1:2),
      tibble::tibble(option_code = c("yes", "no"), option_label = c("Yes", "No"), option_label_fr = c("Oui", "Non"), option_order = 1:2),
      tibble::tibble(option_code = c("fever", "cough", "rash"), option_label = c("Fever", "Cough", "Rash"), option_label_fr = c("Fievre", "Toux", "Eruption"), option_order = 1:3),
      tibble::tibble(), tibble::tibble(), tibble::tibble(), tibble::tibble()
    )
  ))

  set.seed(999)
  marker_before <- .Random.seed
  s1 <- gen_data(d, n = 100L, seed = 42L, missing_rate = 0.05)
  marker_after <- .Random.seed
  s2 <- gen_data(d, n = 100L, seed = 42L, missing_rate = 0.05)

  # Deterministic and preserves caller RNG state
  expect_identical(marker_before, marker_after)
  expect_identical(s1, s2)

  expect_equal(nrow(s1), 100L)
  expect_equal(length(unique(s1$case_id)), 100L)
  expect_false(anyNA(s1$age))
  expect_true(all(s1$age >= 0L & s1$age <= 90L))
  expect_true(all(stats::na.omit(s1$temp) >= 35.0 & stats::na.omit(s1$temp) <= 42.0))
  expect_true(is.logical(s1$hospitalised))

  # Skip logic: pregnant must be NA whenever sex != 'f'
  expect_true(all(is.na(s1$pregnant[s1$sex != "f"])))

  # Cross-column constraint: discharge_date >= admit_date for all non-NA rows
  both <- !is.na(s1$admit_date) & !is.na(s1$discharge_date)
  expect_true(all(s1$discharge_date[both] >= s1$admit_date[both]))

  # Language output still enforces skip logic using raw codes internally
  s_fr <- gen_data(d, n = 80L, seed = 7L, lang = "fr")
  expect_true(all(stats::na.omit(s_fr$sex) %in% c("Femme", "Homme")))
  expect_true(all(is.na(s_fr$pregnant[s_fr$sex != "Femme"])))

  # Labelled output attaches attributes
  s_lbl <- gen_data(d, n = 30L, seed = 7L, labelled = TRUE)
  expect_equal(attr(s_lbl$sex, "label"), "Sex")
  expect_equal(attr(s_lbl$sex, "labels"), c("Female" = "f", "Male" = "m"))
})

test_that("gen_data handles multi-table foreign keys and full ODK round-trip", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")

  # Multi-table FK integrity
  d_multi <- new_wireframe_dict(
    tibble::tibble(
      table = c("patients", "patients", "labs", "labs"),
      name = c("patient_id", "age", "sample_id", "result"),
      type = c("text", "integer", "text", "select_one"),
      unique = c(TRUE, FALSE, TRUE, FALSE),
      required = c(TRUE, TRUE, TRUE, TRUE),
      options = list(
        tibble::tibble(), tibble::tibble(), tibble::tibble(),
        tibble::tibble(option_code = c("pos", "neg"), option_label = c("Positive", "Negative"), option_order = 1:2)
      )
    ),
    meta = list(
      relationships = tibble::tibble(
        parent_table = "patients",
        parent_key = "patient_id",
        child_table = "labs",
        child_key = "patient_id"
      )
    )
  )

  sim_multi <- gen_data(d_multi, n = 25L, seed = 11L)
  expect_true(is.list(sim_multi))
  expect_equal(names(sim_multi), c("patients", "labs"))
  expect_true(all(sim_multi$labs$patient_id %in% sim_multi$patients$patient_id))

  # Full end-to-end: df -> gen_dict -> write_dict(odk) -> read_dict -> gen_data
  src_df <- tibble::tibble(
    id = sprintf("P%03d", 1:30),
    age = sample(10:70, 30, replace = TRUE),
    sex = sample(c("female", "male"), 30, replace = TRUE),
    pregnant = sample(c("yes", "no"), 30, replace = TRUE)
  )
  p <- tempfile(fileext = ".xlsx")
  on.exit(unlink(p), add = TRUE)

  d_inf <- gen_dict(src_df, id_cols = "id")
  d_inf$relevant[d_inf$name == "pregnant"] <- "sex == 'female'"
  write_dict(d_inf, p, format = "odk")
  d_back <- read_dict(p, format = "odk")
  sim_rt <- gen_data(d_back, n = 50L, seed = 123L)
  expect_equal(nrow(sim_rt), 50L)
  expect_true(all(is.na(sim_rt$pregnant[sim_rt$sex != "female"])))
})

test_that("gen_data rejects invalid assoc parameter clearly", {
  d <- new_wireframe_dict(tibble::tibble(name = "x", type = "text"))
  expect_error(gen_data(d, assoc = list()), "wireframe_assoc")
})

test_that("gen_data handles one-sided bounds, min==max, huge int, n=1 numeric FK, and is_missing", {
  d <- new_wireframe_dict(tibble::tibble(
    name = c("hi_int", "neg_int", "const_int", "late_date", "tight_dec", "big_int", "st"),
    type = c("integer", "integer", "integer", "date", "decimal", "integer", "select_one"),
    required = rep(TRUE, 7L),
    min = c("150", NA, "10", "2026-06-01", "0.001", "0", NA),
    max = c(NA, "-10", "10", NA, "0.004", "2000000000", NA),
    options = c(
      replicate(6L, tibble::tibble(), simplify = FALSE),
      list(tibble::tibble(
        option_code = c("ok", "unk"), option_label = c("OK", "Unknown"),
        option_order = 1:2, is_missing = c(FALSE, TRUE)
      ))
    )
  ))
  s <- gen_data(d, n = 40L, seed = 1L)
  expect_true(all(s$hi_int >= 150L))
  expect_true(all(s$neg_int <= -10L))
  expect_true(all(s$const_int == 10L))
  expect_true(all(s$late_date >= as.Date("2026-06-01")))
  expect_true(all(s$tight_dec >= 0.001 & s$tight_dec <= 0.004))
  expect_true(all(s$big_int >= 0 & s$big_int <= 2e9))
  expect_true(all(s$st == "ok"))

  # n = 1 numeric parent FK (no sample(x) 1:x trap)
  d_fk <- new_wireframe_dict(
    tibble::tibble(
      table = c("p", "c"),
      name = c("pid", "val"),
      type = c("integer", "integer"),
      min = c("105", "1"), max = c("105", "5"),
      required = c(TRUE, TRUE)
    ),
    meta = list(relationships = tibble::tibble(
      parent_table = "p", parent_key = "pid", child_table = "c", child_key = "pid"
    ))
  )
  s_fk <- gen_data(d_fk, n = 1L, seed = 2L)
  expect_equal(s_fk$c$pid, 105L)

  # Unsatisfiable required constraint warns clearly
  d_bad_con <- new_wireframe_dict(tibble::tibble(
    name = "x", type = "integer", min = "1", max = "5",
    required = TRUE, constraint = "x > 10"
  ))
  expect_warning(gen_data(d_bad_con, n = 5L, seed = 1L), "could not be satisfied")

  # Wide date range uses O(n) offsets without materialising huge seq.Date
  d_wide <- new_wireframe_dict(tibble::tibble(
    name = "hist_date", type = "date", min = "1900-01-01", max = "2100-01-01", required = TRUE
  ))
  sw <- gen_data(d_wide, n = 20L, seed = 3L)
  expect_true(all(sw$hist_date >= as.Date("1900-01-01") & sw$hist_date <= as.Date("2100-01-01")))

  # Symmetric constraints do NOT trigger cycle warning and still hold
  d_sym <- new_wireframe_dict(tibble::tibble(
    name = c("start_d", "end_d"),
    type = c("date", "date"),
    min = c("2025-01-01", "2025-01-15"),
    max = c("2025-02-01", "2025-02-15"),
    required = c(TRUE, TRUE),
    constraint = c("start_d <= end_d", "end_d >= start_d")
  ))
  expect_silent(ss <- gen_data(d_sym, n = 30L, seed = 4L))
  expect_true(all(ss$end_d >= ss$start_d))

  # unique = TRUE maintained across constraint redraws
  d_uniq_con <- new_wireframe_dict(tibble::tibble(
    name = c("base", "code_num"),
    type = c("integer", "integer"),
    min = c("1", "1"),
    max = c("50", "100"),
    unique = c(FALSE, TRUE),
    required = c(TRUE, TRUE),
    constraint = c(NA, "code_num > base")
  ))
  su <- gen_data(d_uniq_con, n = 25L, seed = 5L)
  expect_equal(length(unique(su$code_num)), 25L)
  expect_true(all(su$code_num > su$base))
})
