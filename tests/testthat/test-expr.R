test_that("expr mini-DSL parses, lists vars, and evaluates vectorized", {
  df <- tibble::tibble(
    sex = c("female", "male", "female", NA),
    age = c(25, 30, 10, 40),
    status = c("confirmed", "negative", "probable", "confirmed"),
    symptoms = c("fever cough", "cough", NA, "fever"),
    onset = as.Date(c("2025-01-05", "2025-01-10", "2025-01-15", NA)),
    admit = as.Date(c("2025-01-08", "2025-01-09", "2025-01-20", "2025-01-25"))
  )

  expect_equal(
    wireframe:::expr_vars("sex == 'female' and age >= 12 or contains(symptoms, 'fever')"),
    c("sex", "age", "symptoms")
  )
  expect_equal(
    wireframe:::expr_eval("sex == 'female' and age >= 12", df),
    c(TRUE, FALSE, FALSE, FALSE)
  )
  expect_equal(
    wireframe:::expr_eval("sex == 'female' and age >= 12", df, na_false = FALSE),
    c(TRUE, FALSE, FALSE, NA)
  )
  expect_equal(
    wireframe:::expr_eval("status in ('confirmed', 'probable')", df),
    c(TRUE, FALSE, TRUE, TRUE)
  )
  expect_equal(
    wireframe:::expr_eval("contains(symptoms, 'fever')", df),
    c(TRUE, FALSE, FALSE, TRUE)
  )
  expect_equal(
    wireframe:::expr_eval("is_na(onset)", df),
    c(FALSE, FALSE, FALSE, TRUE)
  )
  expect_equal(
    wireframe:::expr_eval("not is_na(onset) and admit >= onset", df),
    c(TRUE, FALSE, TRUE, FALSE)
  )
  expect_equal(
    wireframe:::expr_eval("onset >= '2025-01-10'", df),
    c(FALSE, TRUE, TRUE, FALSE)
  )
})

test_that("expr mini-DSL handles unary minus and rejects invalid syntax", {
  df <- tibble::tibble(temp = c(-5, 0, 3))
  expect_equal(wireframe:::expr_eval("temp >= -2 and temp <= 2", df), c(FALSE, TRUE, FALSE))
  expect_error(wireframe:::expr_parse("sex == 'unclosed"))
  expect_error(wireframe:::expr_parse("a =="))
  expect_error(wireframe:::expr_parse("a == 1 2"))
})

test_that("ODK XPath translation round-trips supported expressions and flags exotic ones", {
  tr1 <- wireframe:::expr_from_odk("${sex} = 'female' and ${age} >= 12")
  expect_true(tr1$ok)
  expect_equal(tr1$expr, "sex == 'female' and age >= 12")
  expect_equal(wireframe:::expr_to_odk(tr1$expr), "${sex} = 'female' and ${age} >= 12")

  tr2 <- wireframe:::expr_from_odk("selected(${symptoms}, 'fever') and string-length(${other}) = 0")
  expect_true(tr2$ok)
  expect_equal(tr2$expr, "contains(symptoms, 'fever') and is_na(other)")
  expect_equal(wireframe:::expr_to_odk(tr2$expr), "selected(${symptoms}, 'fever') and ${other} = ''")

  tr_bad <- wireframe:::expr_from_odk("regex(., '^[A-Z]{3}$')")
  expect_false(tr_bad$ok)
  expect_true(is.na(tr_bad$expr))

  expect_equal(
    wireframe:::expr_to_odk("status in ('confirmed', 'probable')"),
    "(${status} = 'confirmed' or ${status} = 'probable')"
  )

  b1 <- wireframe:::odk_parse_bounds(". >= 0 and . <= 120")
  expect_equal(b1$min, "0")
  expect_equal(b1$max, "120")
  expect_true(is.na(b1$remainder))
  expect_equal(wireframe:::odk_format_bounds("0", "120", "integer"), ". >= 0 and . <= 120")

  b2 <- wireframe:::odk_parse_bounds(". >= 0 and . >= ${other}")
  expect_equal(b2$min, "0")
  expect_true(is.na(b2$max))
  expect_equal(b2$remainder, ". >= ${other}")
})

test_that("expr handles ODK precedence, string literals, booleans, dots, and sci notation", {
  # `or` prevents odk_parse_bounds from splitting and corrupting precedence
  b_or <- wireframe:::odk_parse_bounds(". >= 0 and . <= 10 or . = 99")
  expect_true(is.na(b_or$min))
  expect_true(is.na(b_or$max))
  expect_equal(b_or$remainder, ". >= 0 and . <= 10 or . = 99")

  # odk_format_bounds parenthesises `or` when joined with bounds
  expect_equal(
    wireframe:::odk_format_bounds("0", NA_character_, "integer", constraint = "a == 1 or b == 2"),
    ". >= 0 and (${a} = 1 or ${b} = 2)"
  )

  # Quoted literals containing '=' or double spaces are NOT corrupted
  tr_lit <- wireframe:::expr_from_odk("${code} = 'a=b' and ${note} = 'x  y'")
  expect_true(tr_lit$ok)
  expect_equal(tr_lit$expr, "code == 'a=b' and note == 'x  y'")

  # true() / false() round-trip
  tr_bool <- wireframe:::expr_from_odk("${flag} = true() and ${other} != false()")
  expect_true(tr_bool$ok)
  expect_equal(tr_bool$expr, "flag == true and other != false")
  expect_equal(wireframe:::expr_to_odk("flag == true"), "${flag} = true()")

  # Cross-column `.` self-reference resolved with var_name
  tr_dot <- wireframe:::expr_from_odk(". >= ${admit_date}", var_name = "discharge_date")
  expect_true(tr_dot$ok)
  expect_equal(tr_dot$expr, "discharge_date >= admit_date")

  # Valid XPath 1.0 quote escaping (no \')
  expect_equal(wireframe:::format_lit_odk("it's"), "\"it's\"")

  # Factor/Date and `in` with Date/POSIXt and sci notation
  df2 <- tibble::tibble(
    d = as.Date(c("2025-01-01", "2025-02-01")),
    f = factor(c("2025-01-01", "2025-03-01")),
    v = c(1e-5, 5e-5)
  )
  expect_equal(wireframe:::expr_eval("d == f", df2), c(TRUE, FALSE))
  expect_equal(wireframe:::expr_eval("d in ('2025-01-01', '2025-04-01')", df2), c(TRUE, FALSE))
  expect_equal(wireframe:::expr_eval("v <= 2e-5", df2), c(TRUE, FALSE))

  # Round 2 regressions:
  # 1. ast_to_dsl preserves parentheses on not (a and b)
  expect_equal(
    wireframe:::expr_rename_vars("not (a == 1 and b == 2)", c(a = "x", b = "y")),
    "not (x == 1 and y == 2)"
  )
  # 2. format_lit_odk preserves trailing single quote when both quote types present
  expect_equal(wireframe:::format_lit_odk("a\"b'"), "concat('a\"b', \"'\", '')")
  # 3. expr_from_odk does NOT corrupt `..` parent axis and DOES resolve selected(., 'x')
  tr_sel_dot <- wireframe:::expr_from_odk("selected(., 'fever')", var_name = "symptoms")
  expect_true(tr_sel_dot$ok)
  expect_equal(tr_sel_dot$expr, "contains(symptoms, 'fever')")
  tr_parent <- wireframe:::expr_from_odk(".. = 5", var_name = "age")
  expect_false(tr_parent$ok)
  # 4. XPath strings treat backslash literally (not as escape)
  tr_bs <- wireframe:::expr_from_odk("${path} = 'a\\b'")
  expect_true(tr_bs$ok)
  expect_equal(wireframe:::expr_eval(tr_bs$expr, tibble::tibble(path = c("a\\b", "ab"))), c(TRUE, FALSE))
  # 5. Per-element date parsing (one bad string doesn't wipe valid dates)
  df_bad_d <- tibble::tibble(
    d = as.Date(c("2025-01-05", "2025-01-05")),
    s = c("not-a-date", "2025-01-05")
  )
  expect_equal(wireframe:::expr_eval("d == s", df_bad_d, na_false = FALSE), c(NA, TRUE))
})
