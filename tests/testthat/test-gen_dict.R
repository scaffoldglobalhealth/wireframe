test_that("gen_dict infers types, labels, options, and labelled metadata", {
  df <- tibble::tibble(
    case_id = sprintf("C_%03d", 1:20),
    age = c(1L:19L, NA_integer_),
    temp = seq(36.2, 40.0, by = 0.2),
    admitted = rep(c(TRUE, FALSE), 10),
    onset = seq.Date(as.Date("2025-01-01"), by = "day", length.out = 20),
    sex = rep(c("female", "male"), 10),
    pregnant = c(rep(c("yes", "no"), 5), rep(NA_character_, 10)),
    ward = factor(rep(c("A", "B"), 10), levels = c("B", "A"))
  )
  attr(df$age, "label") <- "Patient age"
  df$outcome <- c(rep(1L, 12), rep(2L, 8))
  attr(df$outcome, "label") <- "Final outcome"
  attr(df$outcome, "labels") <- c("Recovered" = 1L, "Died" = 2L, "Unknown" = 9L)
  attr(df$outcome, "na_values") <- 9L

  d <- gen_dict(df, id_cols = "case_id")
  expect_s3_class(d, "wireframe_dict")
  expect_silent(validate_dict(d))

  expect_equal(d$type[d$name == "case_id"], "text")
  expect_true(isTRUE(d$unique[d$name == "case_id"]))
  expect_equal(d$type[d$name == "age"], "integer")
  expect_equal(d$label[d$name == "age"], "Patient age")
  expect_true(is.na(d$min[d$name == "age"]))
  expect_true(is.na(d$max[d$name == "age"]))
  expect_equal(d$type[d$name == "temp"], "decimal")
  expect_equal(d$type[d$name == "admitted"], "boolean")
  expect_equal(d$type[d$name == "onset"], "date")
  expect_true(is.na(d$relevant[d$name == "pregnant"]))
  expect_equal(d$options[[which(d$name == "ward")]]$option_code, c("B", "A"))

  out_opts <- d$options[[which(d$name == "outcome")]]
  expect_equal(out_opts$option_code, c("1", "2", "9"))
  expect_equal(out_opts$option_label, c("Recovered", "Died", "Unknown"))
  expect_equal(out_opts$is_missing, c(FALSE, FALSE, TRUE))
})

test_that("gen_dict handles named lists of data frames as multi-table dict", {
  tables <- list(
    linelist = tibble::tibble(id = c("A", "B"), age = c(10L, 20L)),
    lab = tibble::tibble(sample_id = c("S1", "S2"), positive = c(TRUE, FALSE))
  )
  d <- gen_dict(tables, id_cols = c("id", "sample_id"))
  expect_equal(unique(d$table), c("linelist", "lab"))
  expect_silent(validate_dict(d))
})

test_that("gen_dict clean=TRUE snake-cases names and keeps categorical inference", {
  df <- tibble::tibble(
    `Home District` = c(rep("North", 10), rep("South", 10), "TinyOne"),
    dob = as.Date(c("1990-04-12", rep("1985-01-01", 20))),
    hotel_type = c(rep("inn", 10), rep("hostel", 11)),
    full_name = paste0("Person_", seq_len(21))
  )
  d <- gen_dict(df, clean = TRUE)
  expect_silent(validate_dict(d))
  expect_true("home_district" %in% d$name)
  expect_equal(d$type[d$name == "full_name"], "text")
  expect_equal(d$type[d$name == "hotel_type"], "select_one")
  expect_true(all(c("North", "South", "TinyOne") %in%
    d$options[[which(d$name == "home_district")]]$option_code))
  expect_true(is.na(d$min[d$name == "dob"]))
  expect_true(is.na(d$max[d$name == "dob"]))

  d_u <- gen_dict(tibble::tibble(all_unique = c("a", "b", "c", "d", "e")))
  expect_equal(d_u$type[d_u$name == "all_unique"], "text")
  expect_true(isTRUE(d_u$unique[d_u$name == "all_unique"]))
})

test_that("gen_dict has no automatic sanitisation or constraint arguments", {
  expect_false("sanitise" %in% names(formals(gen_dict)))
  expect_false("min_count" %in% names(formals(gen_dict)))
  expect_false("constraints" %in% names(formals(gen_dict)))

  d <- gen_dict(tibble::tibble(age = c(1L, 2L), sex = c("female", "male"), pregnant = c("yes", "no")))
  expect_true(is.na(d$min[d$name == "age"]))
  expect_true(is.na(d$max[d$name == "age"]))
  expect_true(is.na(d$relevant[d$name == "pregnant"]))
})
