test_that("apply_restrictions combines expressions, overwrites bounds, and handles messages", {
  d <- new_wireframe_dict(tibble::tibble(
    table = rep("main", 4),
    name = c("age", "consent", "reason_consent", "discharge_date"),
    type = c("integer", "select_one", "text", "date"),
    options = replicate(4L, tibble::tibble(option_code = character(), option_label = character(), option_order = integer()), simplify = FALSE),
    min = c("10", NA, NA, NA),
    max = c("90", NA, NA, NA),
    constraint = c("age >= 10", NA, NA, NA),
    relevant = c(NA, NA, "consent == 'yes'", NA),
    constraint_message = c("old message", NA, NA, NA)
  ))
  rules <- tibble::tibble(
    table = "main",
    name = c("age", "age", "reason_consent", "discharge_date", "consent"),
    restriction_type = c("constraint", "min", "relevant", "constraint", "constraint"),
    value = c("age <= 90", "0", "consent == 'no'", "discharge_date >= '2020-01-01'", "consent == 'no'"),
    constraint_message = c("age message A", NA, NA, NA, "consent message")
  )
  expect_warning(out <- apply_restrictions(d, rules), "existing")
  expect_equal(out$constraint[out$name == "age"], "(age >= 10) and (age <= 90)")
  expect_equal(out$constraint_message[out$name == "age"], "age message A")
  expect_equal(out$min[out$name == "age"], "0")
  expect_equal(out$max[out$name == "age"], "90")
  expect_equal(out$relevant[out$name == "reason_consent"], "(consent == 'yes') and (consent == 'no')")
  expect_silent(validate_dict(out))
})

test_that("apply_restrictions applies multiple constraints and leaves messages alone unless supplied", {
  d <- new_wireframe_dict(tibble::tibble(
    table = "main", name = c("x", "y"),
    type = c("integer", "integer"),
    options = list(tibble::tibble(), tibble::tibble())
  ))
  rules <- tibble::tibble(
    table = "main", name = "x", restriction_type = "constraint",
    value = c("x > 0", "x < 10")
  )
  out <- apply_restrictions(d, rules)
  expect_equal(out$constraint[out$name == "x"], "(x > 0) and (x < 10)")
  expect_true(is.na(out$constraint_message[out$name == "x"]))
  expect_silent(validate_dict(out))

  # Multiple constraints for one field only warn when appending to existing
  d_exist <- d
  d_exist$constraint[d_exist$name == "x"] <- "x != 5"
  expect_warning(
    out2 <- apply_restrictions(d_exist, rules),
    "existing"
  )
  expect_equal(out2$constraint[out2$name == "x"], "(x != 5) and (x > 0) and (x < 10)")
})

test_that("rule validation errors identify invalid rules clearly", {
  d <- new_wireframe_dict(tibble::tibble(
    table = "main", name = c("x", "txt", "d"),
    type = c("integer", "text", "date"),
    options = list(tibble::tibble(), tibble::tibble(), tibble::tibble())
  ))
  expect_error(apply_restrictions(d, list()), "data frame")
  expect_error(apply_restrictions(d, tibble::tibble(table = "main")), "required")
  base <- tibble::tibble(table = "main", name = "x", restriction_type = "min", value = "1")
  expect_error(apply_restrictions(d, transform(base, name = NA_character_)), "row 1")
  expect_error(apply_restrictions(d, transform(base, restriction_type = "bad")), "row 1")
  expect_error(apply_restrictions(d, transform(base, name = "missing")), "row 1")
  expect_error(apply_restrictions(d, tibble::tibble(
    table = "main", name = "txt", restriction_type = "min", value = "1"
  )), "row 1")
  expect_error(apply_restrictions(d, tibble::tibble(
    table = "main", name = "x", restriction_type = "constraint", value = "x >"
  )), "row 1")
  expect_error(apply_restrictions(d, tibble::tibble(
    table = "main", name = "x", restriction_type = "constraint", value = "nope > 1"
  )), "row 1")
  expect_error(apply_restrictions(d, tibble::tibble(
    table = "main", name = "x", restriction_type = "min", value = "abc"
  )), "row 1")
  expect_error(apply_restrictions(d, tibble::tibble(
    table = "main", name = "x", restriction_type = c("min", "min"), value = c("1", "2")
  )), "row 2")
  expect_error(apply_restrictions(d, tibble::tibble(
    table = "main", name = "x", restriction_type = "min", value = "1",
    constraint_message = "not allowed"
  )), "row 1")
})

test_that("suggest_restrictions returns user rules with ids, notes, and messages", {
  d <- new_wireframe_dict(tibble::tibble(
    table = rep("main", 3),
    name = c("age", "consent", "reason_consent"),
    type = c("integer", "select_one", "text"),
    options = list(tibble::tibble(), tibble::tibble(), tibble::tibble()),
    constraint = c("age >= 18", NA, NA),
    min = c(NA_character_, NA_character_, NA_character_),
    max = c(NA_character_, NA_character_, NA_character_),
    relevant = c(NA_character_, NA_character_, "consent == 'yes'")
  ))
  rules <- tibble::tibble(
    table = "main",
    name = c("age", "reason_consent"),
    restriction_type = c("constraint", "relevant"),
    value = c("age <= 90", "consent == 'no'"),
    constraint_message = c("custom msg", NA),
    extra = c("ignored", "ignored")
  )
  s <- suggest_restrictions(d, rules = rules)
  expect_equal(names(s), c("id", "table", "name", "restriction_type", "value",
                           "reason", "note", "constraint_message"))
  expect_equal(s$id, c(1L, 2L))
  expect_equal(s$reason, c("user-supplied", "user-supplied"))
  expect_true(grepl("Existing constraint: age >= 18", s$note[1], fixed = TRUE))
  expect_true(grepl("Existing relevant: consent == 'yes'", s$note[2], fixed = TRUE))
  expect_equal(s$constraint_message[1], "custom msg")

  s_x_ignored <- suggest_restrictions(d, x = "ignored", rules = rules)
  expect_equal(s_x_ignored, s)

  empty_rules <- tibble::tibble(
    table = character(), name = character(), restriction_type = character(), value = character()
  )
  s0 <- suggest_restrictions(d, rules = empty_rules)
  expect_equal(nrow(s0), 0L)
  expect_equal(names(s0), names(s))
  expect_error(suggest_restrictions(d, rules = rules[, 1:2]), "required")
  expect_error(suggest_restrictions(d, rules = tibble::tibble(
    table = "main", name = "age", restriction_type = "constraint", value = "age >"
  )), "row 1")
  expect_error(suggest_restrictions(d, rules = tibble::tibble(
    table = "main", name = "missing", restriction_type = "min", value = "0"
  )), "row 1")
})

test_that("suggest_restrictions built-in bounds and date pairs use heuristics", {
  df <- tibble::tibble(
    age = c(10L, 20L, 30L, 40L),
    birth_month = c(1L, 2L, 3L, 4L),
    temp = c(36.5, 37.0, 37.5, 38.0),
    admission_date = as.Date("2025-01-01") + 1:4,
    discharge_date = as.Date("2025-01-05") + 1:4,
    birth_date = as.Date("1990-01-01") + 1:4,
    death_date = as.Date("2025-02-01") + 1:4,
    onset_date = as.Date("2024-12-01") + 1:4
  )
  d <- gen_dict(df)
  s <- suggest_restrictions(d)
  expect_equal(s$id, seq_len(nrow(s)))
  expect_equal(s$value[s$name == "age" & s$restriction_type == "min"], "0")
  expect_equal(s$value[s$name == "age" & s$restriction_type == "max"], "120")
  expect_equal(s$value[s$name == "birth_month" & s$restriction_type == "min"], "0")
  expect_equal(s$value[s$name == "birth_month" & s$restriction_type == "max"], "12")
  expect_false(any(s$name == "temp"))
  expect_true(any(s$name == "discharge_date" & s$restriction_type == "constraint" &
    s$value == "discharge_date >= admission_date"))
  expect_true(any(s$name == "death_date" & s$restriction_type == "constraint" &
    s$value == "death_date >= birth_date"))
  expect_false(any(s$name %in% c("onset_date", "admission_date") & s$restriction_type == "constraint"))
  expect_false(any(grepl("onset", s$value, fixed = TRUE)))
  expect_true(all(grepl("heuristic:", s$reason)))
})

test_that("suggest_restrictions observed bounds replace fixed bounds and handle x variants", {
  df <- tibble::tibble(
    age = c(4L, 83L, 30L),
    birth_month = c(1L, 12L, 6L),
    weight = c(0.001, 0.004, 0.002),
    constant = c(5L, 5L, 5L),
    visit_date = as.Date(c("2025-01-02", "2025-03-04", "2025-02-01")),
    visit_at = as.POSIXct(c("2025-01-01 10:00:00", "2025-01-02 11:00:00", "2025-01-03 12:00:00"), tz = "UTC")
  )
  d <- gen_dict(df)
  s <- suggest_restrictions(d, x = df)
  expect_equal(s$value[s$name == "age" & s$restriction_type == "min"], "4")
  expect_equal(s$value[s$name == "age" & s$restriction_type == "max"], "83")
  expect_true(all(grepl("observed", s$reason[s$name == "age"])))
  expect_false(any(s$name == "age" & s$value == "0"))
  expect_equal(s$value[s$name == "birth_month" & s$restriction_type == "min"], "1")
  expect_equal(s$value[s$name == "birth_month" & s$restriction_type == "max"], "12")
  expect_false(any(s$name == "birth_month" & s$value == "0"))
  expect_equal(s$value[s$name == "weight" & s$restriction_type == "min"], "0.001")
  expect_equal(s$value[s$name == "weight" & s$restriction_type == "max"], "0.004")
  expect_false(any(s$name == "constant"))
  expect_equal(s$value[s$name == "visit_date" & s$restriction_type == "min"], "2025-01-02")
  expect_equal(s$value[s$name == "visit_date" & s$restriction_type == "max"], "2025-03-04")
  expect_equal(s$value[s$name == "visit_at" & s$restriction_type == "min"],
               format(min(df$visit_at), "%Y-%m-%dT%H:%M:%S"))
  expect_equal(s$value[s$name == "visit_at" & s$restriction_type == "max"],
               format(max(df$visit_at), "%Y-%m-%dT%H:%M:%S"))

  tables <- list(
    a = tibble::tibble(age = c(2L, 8L)),
    b = tibble::tibble(month = c(1L, 7L))
  )
  d2 <- gen_dict(tables)
  s2 <- suggest_restrictions(d2, x = tables)
  expect_equal(s2$value[s2$table == "a" & s2$name == "age" & s2$restriction_type == "min"], "2")
  expect_equal(s2$value[s2$table == "b" & s2$name == "month" & s2$restriction_type == "max"], "7")
  expect_true(all(grepl("observed", s2$reason)))

  s3 <- suggest_restrictions(d2, x = list(a = tables$a))
  expect_true(any(s3$table == "a" & s3$name == "age" & s3$reason == "observed range"))
  expect_true(any(s3$table == "b" & s3$name == "month" & s3$value == "0"))
  expect_true(any(s3$table == "b" & s3$name == "month" & s3$value == "12"))
  expect_error(suggest_restrictions(d, x = "bad"), "x")
})

test_that("suggest_restrictions sex-pregnancy, yes/no follow-up, notes, and table scoping", {
  df <- tibble::tibble(
    other = c("a", "b", "a", "b"),
    consent = c("yes", "no", "yes", "no"),
    reason_consent = c("x", NA, "y", NA),
    vaccinated = c("yes", "no", "yes", "no"),
    doses = c(2L, NA_integer_, 1L, NA_integer_),
    reason_not_vaccinated = c(NA, "fear", NA, "time"),
    flag = c(TRUE, FALSE, TRUE, FALSE),
    reason_flag = c(NA, "why", NA, "why")
  )
  d <- gen_dict(df)
  d$relevant[d$name == "reason_consent"] <- "consent == 'yes'"
  s <- suggest_restrictions(d)
  expect_true(any(s$name == "reason_consent" & s$restriction_type == "relevant" &
    s$value == "consent == 'no'"))
  expect_true(any(grepl("Existing relevant: consent == 'yes'",
    s$note[s$name == "reason_consent"], fixed = TRUE)))
  expect_true(any(s$name == "doses" & s$restriction_type == "relevant" &
    s$value == "vaccinated == 'yes'"))
  expect_true(any(s$name == "reason_not_vaccinated" & s$restriction_type == "relevant" &
    s$value == "vaccinated == 'no'"))
  expect_true(any(s$name == "reason_flag" & s$restriction_type == "relevant" &
    s$value == "flag == false"))
  expect_false(any(s$name == "other" & s$restriction_type == "relevant"))
  expect_false(any(s$name == "consent" & s$restriction_type == "relevant"))
  follow_names <- c("reason_consent", "doses", "reason_not_vaccinated", "reason_flag")
  expect_true(all(grepl("yes/no follow-up",
    s$reason[s$restriction_type == "relevant" & s$name %in% follow_names])))

  df2 <- tibble::tibble(
    sex = c("female", "male", "female", "male"),
    pregnant = c("yes", "no", NA, NA)
  )
  d2 <- gen_dict(df2)
  d2$relevant[d2$name == "pregnant"] <- "sex == 'male'"
  s2 <- suggest_restrictions(d2)
  expect_true(any(s2$name == "pregnant" & s2$restriction_type == "relevant" &
    s2$value == "sex == 'female'"))
  expect_true(any(grepl("Existing relevant: sex == 'male'",
    s2$note[s2$name == "pregnant"], fixed = TRUE)))
  expect_true(any(grepl("sex-pregnancy", s2$reason)))

  tables <- list(
    a = tibble::tibble(consent = c("yes", "no", "yes", "no")),
    b = tibble::tibble(reason_consent = c("x", "y", "x", "y"))
  )
  d3 <- gen_dict(tables)
  s3 <- suggest_restrictions(d3)
  expect_false(any(s3$table == "b" & s3$name == "reason_consent" & s3$restriction_type == "relevant"))
})

test_that("suggest_restrictions skips yes/no follow-ups for invalid identifiers", {
  df <- tibble::tibble(
    `consent?` = c("yes", "no", "yes", "no"),
    reason_consent = c("x", "y", "x", "y"),
    `in` = c("yes", "no", "yes", "no"),
    reason_in = c("a", "b", "a", "b")
  )
  d <- gen_dict(df)
  s <- suggest_restrictions(d)
  expect_false(any(s$name == "reason_consent"))
  expect_false(any(s$name == "reason_in"))
})

test_that("suggest_restrictions skips observed bounds for mismatched source classes", {
  d <- gen_dict(tibble::tibble(
    age = c(1L, 2L, 3L),
    visit_date = as.Date(c("2025-01-01", "2025-01-02", "2025-01-03"))
  ))
  x_bad <- tibble::tibble(
    age = c("4", "83"),
    visit_date = c("2020-01-01", "2020-03-01")
  )
  s <- suggest_restrictions(d, x = x_bad)
  expect_equal(s$value[s$name == "age" & s$restriction_type == "min"], "0")
  expect_equal(s$value[s$name == "age" & s$restriction_type == "max"], "120")
  expect_false(any(s$name == "visit_date"))

  x_factor <- tibble::tibble(
    age = factor(c("4", "83")),
    visit_date = as.Date(c("2020-01-01", "2020-03-01"))
  )
  s2 <- suggest_restrictions(d, x = x_factor)
  expect_equal(s2$value[s2$name == "age" & s2$restriction_type == "min"], "0")

  x_date_for_int <- tibble::tibble(age = as.Date(c("2020-01-01", "2020-03-01")))
  s3 <- suggest_restrictions(d, x = x_date_for_int)
  expect_equal(s3$value[s3$name == "age" & s3$restriction_type == "min"], "0")
})

test_that("rule validation covers blank fields, wrong types, unknown tables, dates, and duplicate max", {
  d <- new_wireframe_dict(tibble::tibble(
    table = "main", name = c("x", "d"),
    type = c("integer", "date"),
    options = list(tibble::tibble(), tibble::tibble())
  ))
  req <- tibble::tibble(table = "main", name = "x", restriction_type = "min", value = "1")
  expect_error(apply_restrictions(d, transform(req, table = " ")), "row 1")
  expect_error(apply_restrictions(d, transform(req, restriction_type = "")), "row 1")
  expect_error(apply_restrictions(d, transform(req, value = " ")), "row 1")
  expect_error(apply_restrictions(d, transform(req, value = 1)), "row 1")
  expect_error(apply_restrictions(d, transform(req, table = "other")), "row 1")
  expect_error(apply_restrictions(d, tibble::tibble(
    table = "main", name = "d", restriction_type = "max", value = "not-a-date"
  )), "row 1")
  expect_error(apply_restrictions(d, tibble::tibble(
    table = "main", name = "x", restriction_type = c("max", "max"), value = c("5", "6")
  )), "row 2")
  expect_error(apply_restrictions(d, tibble::tibble(
    table = "main", name = "x", restriction_type = "min", value = "1",
    reason = NA_real_
  )), "reason")
})

test_that("apply_restrictions overwrites max, combines messages, and preserves existing messages when omitted", {
  d <- new_wireframe_dict(tibble::tibble(
    table = "main", name = c("x", "y"),
    type = c("integer", "integer"),
    options = list(tibble::tibble(), tibble::tibble()),
    constraint_message = c("keep me", "keep y")
  ))
  d$max[d$name == "x"] <- "90"
  out <- apply_restrictions(d, tibble::tibble(
    table = "main", name = "x",
    restriction_type = c("max", "constraint", "constraint"),
    value = c("80", "x >= 0", "x <= 100"),
    constraint_message = c(NA, "msg A", "msg B")
  ))
  expect_equal(out$max[out$name == "x"], "80")
  expect_equal(out$constraint[out$name == "x"], "(x >= 0) and (x <= 100)")
  expect_equal(out$constraint_message[out$name == "x"], "msg A; msg B")

  out2 <- apply_restrictions(d, tibble::tibble(
    table = "main", name = "y", restriction_type = "constraint", value = "y >= 0"
  ))
  expect_equal(out2$constraint_message[out2$name == "y"], "keep y")
})

test_that("suggest_restrictions observed bounds handle single unique values, rounding, and sentinels", {
  df_const <- tibble::tibble(age = c(30L, 30L, 30L), birth_month = c(5L, 5L, 5L))
  d_const <- gen_dict(df_const)
  s_const <- suggest_restrictions(d_const, x = df_const)
  expect_equal(s_const$value[s_const$name == "age" & s_const$restriction_type == "min"], "0")
  expect_equal(s_const$value[s_const$name == "age" & s_const$restriction_type == "max"], "120")
  expect_equal(s_const$value[s_const$name == "birth_month" & s_const$restriction_type == "min"], "0")
  expect_equal(s_const$value[s_const$name == "birth_month" & s_const$restriction_type == "max"], "12")

  df_round <- tibble::tibble(age = c(1.2, 4.8))
  d_round <- gen_dict(tibble::tibble(age = c(1L, 5L)))
  s_round <- suggest_restrictions(d_round, x = df_round)
  expect_equal(s_round$value[s_round$name == "age" & s_round$restriction_type == "min"], "1")
  expect_equal(s_round$value[s_round$name == "age" & s_round$restriction_type == "max"], "5")

  x_sent <- tibble::tibble(age = structure(c(1L, 5L, 99L), na_values = 99L))
  d_sent <- gen_dict(tibble::tibble(age = c(1L, 5L, 6L)))
  s_sent <- suggest_restrictions(d_sent, x = x_sent)
  expect_equal(s_sent$value[s_sent$name == "age" & s_sent$restriction_type == "min"], "1")
  expect_equal(s_sent$value[s_sent$name == "age" & s_sent$restriction_type == "max"], "5")
})

test_that("suggest_restrictions handles yes/no label variants, why polarity, and typed empty output", {
  d <- new_wireframe_dict(tibble::tibble(
    table = rep("main", 3),
    name = c("smoked", "why_smoked", "month"),
    type = c("select_one", "text", "integer"),
    options = list(
      tibble::tibble(option_code = c("y", "n"), option_label = c("Yes", "No"), option_order = 1:2),
      tibble::tibble(),
      tibble::tibble()
    )
  ))
  s <- suggest_restrictions(d)
  expect_true(any(s$name == "why_smoked" & s$restriction_type == "relevant" & s$value == "smoked == 'n'"))
  expect_equal(sum(s$name == "month" & s$restriction_type == "min"), 1L)
  expect_equal(sum(s$name == "month" & s$restriction_type == "max"), 1L)
  expect_equal(s$id, seq_len(nrow(s)))
  expect_false(anyDuplicated(paste(s$table, s$name, s$restriction_type, s$value, sep = "|")) > 0L)

  d_empty <- new_wireframe_dict(tibble::tibble(table = "main", name = "notes", type = "text"))
  s_empty <- suggest_restrictions(d_empty)
  expect_equal(nrow(s_empty), 0L)
  expect_equal(names(s_empty), c("id", "table", "name", "restriction_type", "value", "reason", "note", "constraint_message"))
})
