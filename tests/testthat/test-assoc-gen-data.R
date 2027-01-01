or_pair <- function(x, y, codes_x, codes_y) {
  if (is.logical(x)) x <- ifelse(is.na(x), NA_character_, ifelse(x, "true", "false"))
  if (is.logical(y)) y <- ifelse(is.na(y), NA_character_, ifelse(y, "true", "false"))
  x <- as.character(x)
  y <- as.character(y)
  ok <- !is.na(x) & !is.na(y)
  xi <- match(x[ok], codes_x)
  yi <- match(y[ok], codes_y)
  keep <- !is.na(xi) & !is.na(yi)
  m <- matrix(0, nrow = 2L, ncol = 2L)
  for (k in which(keep)) m[xi[k], yi[k]] <- m[xi[k], yi[k]] + 1
  if (any(m == 0)) m <- m + 0.5
  (m[1, 1] * m[2, 2]) / (m[1, 2] * m[2, 1])
}

test_that("gen_data uses association marginals and recovers associations", {
  d <- assoc_test_dict()
  df <- assoc_test_data(n = 800L, seed = 202L)
  a <- gen_assoc(df, d)

  before <- assoc_with_seed(5L, {
    marker <- .Random.seed
    s <- gen_data(d, n = 1500L, assoc = a, seed = 77L)
    list(marker = marker, after = .Random.seed, s = s)
  })
  # gen_data restores the caller RNG state even with assoc
  expect_identical(before$marker, before$after)
  s1 <- before$s
  s2 <- gen_data(d, n = 1500L, assoc = a, seed = 77L)
  expect_identical(s1, s2)

  expect_s3_class(s1, "tbl_df")
  expect_equal(names(s1), d$name)
  expect_true(is.integer(s1$age))
  expect_true(is.logical(s1$exposure))
  expect_true(is.logical(s1$hospitalised))
  expect_true(is.character(s1$sex))
  expect_true(inherits(s1$onset, "Date"))
  expect_equal(length(unique(s1$case_id)), nrow(s1))
  expect_true(all(is.na(s1$pregnant[s1$sex != "f"])))
  expect_true(all(s1$age >= 0L & s1$age <= 90L))
  expect_true(all(is.na(s1$onset) | (s1$onset >= as.Date("2025-01-01") & s1$onset <= as.Date("2025-12-31"))))

  marg <- a$tables$main$marginals
  sex_m <- marg[marg$name == "sex", , drop = FALSE]
  p_f_target <- sex_m$categories[[1]]$probability[sex_m$categories[[1]]$code == "f"]
  expect_lt(abs(mean(s1$sex == "f") - p_f_target), 0.05)

  exp_m <- marg[marg$name == "exposure", , drop = FALSE]
  p_exp_target <- exp_m$categories[[1]]$probability[exp_m$categories[[1]]$code == "true"]
  expect_lt(abs(mean(s1$exposure) - p_exp_target), 0.05)

  hos_m <- marg[marg$name == "hospitalised", , drop = FALSE]
  p_hos_target <- hos_m$categories[[1]]$probability[hos_m$categories[[1]]$code == "true"]
  expect_lt(abs(mean(s1$hospitalised) - p_hos_target), 0.05)

  age_m <- marg[marg$name == "age", , drop = FALSE]
  q <- age_m$quantiles[[1]]
  med_target <- stats::approx(q$probs, as.numeric(q$values), xout = 0.5)$y
  expect_lt(abs(stats::median(s1$age) - med_target), 2)

  asso <- a$tables$main$associations
  odds_rows <- asso[asso$measure == "odds_ratio", , drop = FALSE]
  expect_gt(nrow(odds_rows), 0L)
  codes_for <- function(v) {
    marg$categories[[match(v, marg$name)]]$code
  }
  for (i in seq_len(nrow(odds_rows))) {
    from <- odds_rows$from[i]
    to <- odds_rows$to[i]
    or_obs <- or_pair(s1[[from]], s1[[to]], codes_for(from), codes_for(to))
    expect_true(is.finite(or_obs))
    expect_lt(abs(log(or_obs) - log(odds_rows$estimate[i])), 0.35)
  }
  eh <- odds_rows[odds_rows$from == "exposure" & odds_rows$to == "hospitalised", , drop = FALSE]
  expect_equal(nrow(eh), 1L)
  expect_gt(eh$estimate, 1.5)
  expect_gt(or_pair(s1$exposure, s1$hospitalised, codes_for("exposure"), codes_for("hospitalised")), 1.5)

  spear_rows <- asso[asso$measure == "spearman", , drop = FALSE]
  for (i in seq_len(nrow(spear_rows))) {
    from <- spear_rows$from[i]
    to <- spear_rows$to[i]
    obs <- suppressWarnings(stats::cor(
      as.numeric(s1[[from]]), as.numeric(s1[[to]]),
      method = "spearman", use = "complete.obs"
    ))
    expect_lt(abs(obs - spear_rows$estimate[i]), 0.15)
  }
})

test_that("gen_data(assoc) uses marginal missing rates and respects required/unique", {
  d <- assoc_test_dict()
  df <- assoc_test_data(n = 500L, seed = 303L)
  a <- gen_assoc(df, d)
  idx <- which(a$tables$main$marginals$name == "phone")
  a$tables$main$marginals$missing_rate[idx] <- 0.2

  s <- gen_data(d, n = 1200L, assoc = a, seed = 12L)
  expect_lt(abs(mean(is.na(s$phone)) - 0.2), 0.06)
  req_cols <- d$name[(!is.na(d$required) & d$required) | (!is.na(d$unique) & d$unique)]
  for (cn in req_cols) {
    expect_false(anyNA(s[[cn]]), info = cn)
  }
})

test_that("gen_data(assoc) supports language and labelled output", {
  d <- assoc_test_dict()
  df <- assoc_test_data(n = 400L, seed = 404L)
  a <- gen_assoc(df, d)

  s_fr <- gen_data(d, n = 300L, assoc = a, seed = 7L, lang = "fr")
  expect_true(all(stats::na.omit(s_fr$sex) %in% c("Femme", "Homme")))
  expect_true(all(is.na(s_fr$pregnant[s_fr$sex != "Femme"])))

  s_lbl <- gen_data(d, n = 120L, assoc = a, seed = 7L, labelled = TRUE)
  expect_equal(attr(s_lbl$sex, "label"), "Sex")
  expect_equal(attr(s_lbl$sex, "labels"), c("Female" = "f", "Male" = "m"))
  expect_true(all(is.na(s_lbl$pregnant[s_lbl$sex != "f"])))
})

test_that("gen_data(assoc) validates assoc and preserves assoc = NULL", {
  d <- assoc_test_dict()
  expect_error(gen_data(d, assoc = list()), "wireframe_assoc")

  d_multi <- gen_dict(list(
    main = assoc_test_data(n = 50L),
    extra = tibble::tibble(x = 1:5)
  ))
  expect_error(
    gen_data(d_multi, n = 5L, assoc = assoc_test_object(), seed = 1L),
    "single-table"
  )

  bad <- assoc_test_object()
  bad$tables$main$marginals$name[2] <- "not_in_dict"
  expect_error(gen_data(d, n = 5L, assoc = bad, seed = 1L), "Unknown variable|dictionary")

  bad_type <- assoc_test_object()
  bad_type$tables$main$marginals$type[2] <- "decimal"
  expect_error(gen_data(d, n = 5L, assoc = bad_type, seed = 1L), "type|does not match")

  # Existing assoc = NULL path is deterministic and unchanged in shape
  n1 <- gen_data(d, n = 40L, seed = 99L)
  n2 <- gen_data(d, n = 40L, seed = 99L)
  expect_identical(n1, n2)
  expect_equal(names(n1), d$name)
})

test_that("gen_data(assoc) does not double-count relevant-skipped missingness", {
  d <- assoc_test_dict()
  df <- assoc_test_data(n = 600L, seed = 404L)
  a <- gen_assoc(df, d)
  pr <- a$tables$main$marginals[a$tables$main$marginals$name == "pregnant", , drop = FALSE]
  expect_equal(pr$missing_rate, 0)

  s <- gen_data(d, n = 800L, assoc = a, seed = 5L)
  expect_true(all(is.na(s$pregnant[s$sex != "f"])))
  expect_false(anyNA(s$pregnant[s$sex == "f"]))
})

test_that("constraint retries redraw from association marginals", {
  d <- new_wireframe_dict(tibble::tibble(
    name = "status",
    type = "select_one",
    required = TRUE,
    constraint = "status == 'yes'",
    options = list(tibble::tibble(
      option_code = c("yes", "no", "maybe"),
      option_label = c("Yes", "No", "Maybe"),
      option_order = 1:3
    ))
  ))
  df <- tibble::tibble(status = c(rep("yes", 80), rep("no", 10), rep("maybe", 10)))
  a <- gen_assoc(df, d)
  expect_silent(s <- gen_data(d, n = 500L, assoc = a, seed = 123L))
  expect_true(all(s$status == "yes"))
})

test_that("gen_data(assoc) works for decimal, datetime, and sanitised assoc", {
  d <- new_wireframe_dict(tibble::tibble(
    name = c("x", "dt", "phone"),
    type = c("decimal", "datetime", "select_one"),
    min = c("0", "2025-01-01T00:00:00", NA),
    max = c("10", "2025-01-02T00:00:00", NA),
    options = list(
      tibble::tibble(), tibble::tibble(),
      tibble::tibble(option_code = c("yes", "no"), option_label = c("Yes", "No"), option_order = 1:2)
    )
  ))
  df <- tibble::tibble(
    x = seq(1, 9, length.out = 40),
    dt = as.POSIXct("2025-01-01 00:00:00", tz = "UTC") + seq(0, 39) * 300,
    phone = rep(c("yes", "no"), 20)
  )
  assoc <- gen_assoc(df, d)
  assoc <- apply_assoc_sanitisation(assoc, "phone")
  s <- gen_data(d, n = 120L, assoc = assoc, seed = 21L)
  expect_true(is.numeric(s$x) || is.integer(s$x))
  expect_true(inherits(s$dt, "POSIXct"))
  expect_true(all(is.na(s$dt) | (s$dt >= as.POSIXct("2025-01-01", tz = "UTC") & s$dt <= as.POSIXct("2025-01-02", tz = "UTC"))))
  expect_true(all(is.na(s$phone) | s$phone %in% c("yes", "no")))
})

test_that("gen_assoc handles rare binary pairs and Frechet bounds", {
  d <- new_wireframe_dict(tibble::tibble(
    name = c("a", "b"),
    type = c("select_one", "select_one"),
    options = list(
      tibble::tibble(option_code = c("yes", "no"), option_label = c("Yes", "No"), option_order = 1:2),
      tibble::tibble(option_code = c("yes", "no"), option_label = c("Yes", "No"), option_order = 1:2)
    )
  ))
  df <- tibble::tibble(
    a = c(rep("yes", 90), rep("no", 10)),
    b = c(rep("yes", 80), rep("no", 20))
  )
  expect_silent(a <- gen_assoc(df, d))
  expect_true(validate_assoc(a, d, error = FALSE)$valid)
})
