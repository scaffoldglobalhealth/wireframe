test_that("suggest_sanitisation returns numbered PII suggestions with notes without modifying dict", {
  df <- tibble::tibble(
    patient_name = rep(c("Alice", "Bob"), 5),
    prenom = rep(c("Anne", "Paul"), 5),
    age = rep(c(20L, 40L), 5)
  )
  d <- gen_dict(df)
  before <- d
  s <- suggest_sanitisation(d)
  expect_s3_class(s, "tbl_df")
  expect_equal(names(s), c("id", "table", "name", "reason", "note"))
  expect_equal(s$id, seq_len(nrow(s)))
  expect_true("patient_name" %in% s$name)
  expect_false("prenom" %in% s$name)
  expect_false("age" %in% s$name)
  expect_true(any(grepl("name_term:name", s$reason[s$name == "patient_name"], fixed = TRUE)))
  expect_identical(d, before)

  s_prenom <- suggest_sanitisation(d, terms = c("prenom"))
  expect_true("prenom" %in% s_prenom$name)
  expect_false("patient_name" %in% s_prenom$name)

  d$relevant[d$name == "age"] <- "patient_name == 'Alice'"
  d$constraint[d$name == "age"] <- "patient_name != 'Bob'"
  s2 <- suggest_sanitisation(d)
  note_name <- s2$note[s2$name == "patient_name"]
  expect_true(grepl("main.age (relevant)", note_name, fixed = TRUE))
  expect_true(grepl("main.age (constraint)", note_name, fixed = TRUE))
})

test_that("suggest_sanitisation uses metadata heuristics and custom terms replace defaults", {
  d <- new_wireframe_dict(tibble::tibble(
    table = rep("main", 7),
    name = c("patient_name", "patient_nom", "geburtsdatum", "site", "secret", "rec", "algo"),
    type = c("text", "text", "text", "geopoint", "select_one", "text", "text"),
    unique = c(NA, NA, NA, NA, NA, TRUE, NA),
    ext = list(list(), list(), list(), list(), list(identifier = "y"),
               list(), list(redcap_validation = "email"))
  ))
  s_default <- suggest_sanitisation(d)
  expect_true(all(c("patient_name", "site", "secret", "rec", "algo") %in% s_default$name))
  expect_false("patient_nom" %in% s_default$name)
  expect_false("geburtsdatum" %in% s_default$name)
  expect_true(any(grepl("geopoint", s_default$reason[s_default$name == "site"])))
  expect_true(any(grepl("identifier", s_default$reason[s_default$name == "secret"])))
  expect_true(any(grepl("unique", s_default$reason[s_default$name == "rec"])))
  expect_true(any(grepl("redcap_validation:email", s_default$reason[s_default$name == "algo"], fixed = TRUE)))

  s_custom <- suggest_sanitisation(d, terms = c("geburtsdatum"))
  expect_true("geburtsdatum" %in% s_custom$name)
  expect_false("patient_name" %in% s_custom$name)
  expect_true(all(c("site", "secret", "rec", "algo") %in% s_custom$name))
  s_nom <- suggest_sanitisation(d, terms = c("nom"))
  expect_true("patient_nom" %in% s_nom$name)
  expect_false("patient_name" %in% s_nom$name)

  # Named type vectors must not defeat the geopoint heuristic
  d_named <- new_wireframe_dict(tibble::tibble(
    table = "main",
    name = "site_named",
    type = "geopoint"
  ))
  d_named$type <- stats::setNames(d_named$type, "row1")
  s_named <- suggest_sanitisation(d_named)
  expect_true("site_named" %in% s_named$name)
  expect_true(any(grepl("geopoint", s_named$reason[s_named$name == "site_named"])))
})

test_that("suggest_sanitisation validates terms and handles regex metacharacters", {
  d <- gen_dict(tibble::tibble(age_years = rep(c(1L, 2L), 5)))
  expect_error(suggest_sanitisation(d, terms = character()), "terms")
  expect_error(suggest_sanitisation(d, terms = c("name", NA)), "terms")
  expect_error(suggest_sanitisation(d, terms = 1), "terms")
  expect_error(suggest_sanitisation(d, terms = ""), "terms")
  expect_error(suggest_sanitisation(d, terms = "   "), "terms")
  expect_error(suggest_sanitisation(d, terms = "***"), "terms")
  s <- suggest_sanitisation(d, terms = c("age (years)", "x+y"))
  expect_equal(s$name, "age_years")

  d_meta <- new_wireframe_dict(tibble::tibble(
    table = rep("main", 3),
    name = c("x+y", "age (years)", "other"),
    type = rep("text", 3),
    ext = list(
      list(), list(),
      list(raw_relevant = "[x+y] = 'A'", raw_constraint = "[age (years)] = 'B'")
    )
  ))
  s_meta <- suggest_sanitisation(d_meta, terms = c("x+y", "age (years)"))
  expect_equal(s_meta$name, c("x+y", "age (years)"))
  expect_true(grepl("main.other (raw_relevant)", s_meta$note[s_meta$name == "x+y"], fixed = TRUE))
  expect_true(grepl("main.other (raw_constraint)", s_meta$note[s_meta$name == "age (years)"], fixed = TRUE))
})

test_that("apply_sanitisation masks only selected variables and records audit", {
  df <- tibble::tibble(
    patient_name = rep(c("Alice", "Bob"), 5),
    clinic = rep(c("A", "B"), 5),
    age = rep(c(20L, 30L), 5),
    dob = as.Date(rep(c("1980-01-15", "1990-06-20"), 5))
  )
  d <- gen_dict(df)
  i_name <- which(d$name == "patient_name")
  i_dob <- which(d$name == "dob")
  d$min[i_dob] <- "1980-01-15"
  d$max[i_dob] <- "1990-06-20"
  d$ext[[i_name]] <- list(
    redcap_choices_raw = "1, Alice | 2, Bob",
    redcap_field_annotation = "@HIDDEN",
    examples = "Alice",
    dhis2_uid = "UID123",
    raw_relevant = "patient_name == 'Alice'",
    raw_constraint = "age >= 18"
  )
  d$relevant[which(d$name == "age")] <- "patient_name == 'Alice'"
  before_relevant <- d$relevant
  before_constraint <- d$constraint

  chosen <- suggest_sanitisation(d)
  chosen <- chosen[chosen$name %in% c("patient_name", "dob"), , drop = FALSE]
  out <- apply_sanitisation(d, chosen)

  expect_equal(nrow(out$options[[i_name]]), 0L)
  expect_equal(out$type[i_name], "text")
  expect_true(is.na(out$choice_list[i_name]))
  expect_null(out$ext[[i_name]]$redcap_choices_raw)
  expect_null(out$ext[[i_name]]$redcap_field_annotation)
  expect_null(out$ext[[i_name]]$examples)
  expect_equal(out$ext[[i_name]]$dhis2_uid, "UID123")
  expect_equal(out$ext[[i_name]]$raw_relevant, "patient_name == 'Alice'")
  expect_equal(out$ext[[i_name]]$raw_constraint, "age >= 18")
  expect_identical(out$relevant, before_relevant)
  expect_identical(out$constraint, before_constraint)
  expect_equal(out$options[[which(out$name == "clinic")]], d$options[[which(d$name == "clinic")]])
  expect_true(is.na(out$min[which(out$name == "dob")]))
  expect_true(is.na(out$max[which(out$name == "dob")]))
  expect_true(isTRUE(dict_meta(out)$sanitised))
  expect_true("sanitised_pii" %in% dict_meta(out)$privacy_audit$action)
  expect_silent(validate_dict(out))
  sim <- suppressWarnings(gen_data(out, n = 5L, seed = 1L))
  expect_true(all(c("patient_name", "clinic", "age", "dob") %in% names(sim)))
  expect_false(any(sim$patient_name %in% c("Alice", "Bob")))
})

test_that("apply_sanitisation accepts character vectors, disambiguates tables, and errors cleanly", {
  d <- new_wireframe_dict(tibble::tibble(
    table = c("a", "b", "a"),
    name = c("name", "name", "other"),
    type = c("text", "text", "text")
  ))
  expect_error(apply_sanitisation(d, "name"), "multiple tables")
  out_a <- apply_sanitisation(d, "name", table = "a")
  expect_true(isTRUE(dict_meta(out_a)$sanitised))
  expect_equal(nrow(dict_meta(out_a)$privacy_audit), 1L)
  out_b <- apply_sanitisation(d, c("name"), table = "b")
  expect_equal(dict_meta(out_b)$privacy_audit$table, "b")

  chosen_a <- suggest_sanitisation(d)
  chosen_a <- chosen_a[chosen_a$table == "a" & chosen_a$name == "name", , drop = FALSE]
  expect_equal(nrow(chosen_a), 1L)
  out_df <- apply_sanitisation(d, chosen_a)
  expect_equal(dict_meta(out_df)$privacy_audit$table, "a")
  expect_error(apply_sanitisation(d, chosen_a, table = "a"), "table")
  out_both <- apply_sanitisation(d, data.frame(table = c("a", "b"), name = c("name", "name")))
  expect_equal(dict_meta(out_both)$privacy_audit$table, c("a", "b"))

  expect_error(apply_sanitisation(d, "missing"), "not found")
  expect_error(apply_sanitisation(d, character()), "vars")
  expect_error(apply_sanitisation(d, "missing", table = "a"), "not found")
})

test_that("apply_sanitisation is repeatable on already-sanitised variables", {
  d <- gen_dict(tibble::tibble(patient_name = rep(c("Alice", "Bob"), 5)))
  out1 <- apply_sanitisation(d, "patient_name")
  out2 <- apply_sanitisation(out1, "patient_name")
  expect_equal(out2$type[out2$name == "patient_name"], "text")
  expect_equal(nrow(out2$options[[which(out2$name == "patient_name")]]), 0L)
  expect_equal(nrow(dict_meta(out1)$privacy_audit), 1L)
  expect_equal(nrow(dict_meta(out2)$privacy_audit), 2L)
  expect_equal(dict_meta(out2)$privacy_audit$name, c("patient_name", "patient_name"))
  expect_silent(validate_dict(out2))
})
