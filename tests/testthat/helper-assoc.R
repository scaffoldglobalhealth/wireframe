assoc_with_seed <- function(seed, expr) {
  has_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  old_seed <- if (has_seed) get(".Random.seed", envir = .GlobalEnv, inherits = FALSE) else NULL
  on.exit({
    if (has_seed) {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  set.seed(seed)
  force(expr)
}

assoc_test_dict <- function() {
  opts_sex <- tibble::tibble(
    option_code = c("f", "m"),
    option_label = c("Female", "Male"),
    option_label_fr = c("Femme", "Homme"),
    option_order = 1:2,
    is_missing = c(FALSE, FALSE)
  )
  opts_yn <- tibble::tibble(
    option_code = c("yes", "no"),
    option_label = c("Yes", "No"),
    option_label_fr = c("Oui", "Non"),
    option_order = 1:2,
    is_missing = c(FALSE, FALSE)
  )
  empty <- tibble::tibble()
  new_wireframe_dict(tibble::tibble(
    table = rep("main", 9L),
    name = c("case_id", "age", "sex", "exposure", "hospitalised", "onset", "pregnant", "phone", "notes"),
    type = c("text", "integer", "select_one", "boolean", "boolean", "date", "select_one", "select_one", "text"),
    label = c("Case ID", "Age", "Sex", "Exposure", "Hospitalised", "Onset", "Pregnant", "Phone", "Notes"),
    choice_list = c(NA, NA, "sex", NA, NA, NA, "yn", "yn", NA),
    required = c(TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, FALSE, FALSE, FALSE),
    unique = c(TRUE, rep(FALSE, 8L)),
    min = c(NA, "0", NA, NA, NA, "2025-01-01", NA, NA, NA),
    max = c(NA, "90", NA, NA, NA, "2025-12-31", NA, NA, NA),
    relevant = c(NA, NA, NA, NA, NA, NA, "sex == 'f'", NA, NA),
    options = list(empty, empty, opts_sex, empty, empty, empty, opts_yn, opts_yn, empty)
  ))
}

assoc_test_data <- function(n = 600L, seed = 101L) {
  assoc_with_seed(seed, {
    age <- round(stats::rnorm(n, 35, 15))
    age <- as.integer(pmin(pmax(age, 0), 90))
    z_age <- (age - 35) / 15
    z_exp <- 0.5 * z_age + sqrt(1 - 0.25) * stats::rnorm(n)
    exposure <- z_exp > 0
    resid_sd <- sqrt(1 - (0.6^2 + 0.4^2 + 2 * 0.6 * 0.4 * 0.5))
    z_hos <- 0.6 * z_age + 0.4 * z_exp + resid_sd * stats::rnorm(n)
    hospitalised <- z_hos > 0.2
    sex <- sample(c("f", "m"), n, replace = TRUE, prob = c(0.52, 0.48))
    onset <- as.Date("2025-01-01") + sample.int(365L, n, replace = TRUE) - 1L
    onset[sample.int(n, max(1L, n %/% 50L))] <- NA
    pregnant <- ifelse(
      sex == "f",
      sample(c("yes", "no"), n, replace = TRUE, prob = c(0.1, 0.9)),
      NA_character_
    )
    phone <- sample(c("yes", "no"), n, replace = TRUE, prob = c(0.3, 0.7))
    notes <- paste0("note-", seq_len(n))
    tibble::tibble(
      case_id = sprintf("C%04d", seq_len(n)),
      age = age,
      sex = sex,
      exposure = exposure,
      hospitalised = hospitalised,
      onset = onset,
      pregnant = pregnant,
      phone = phone,
      notes = notes
    )
  })
}

assoc_test_marginals <- function() {
  empty_cat <- tibble::tibble(code = character(), probability = numeric())
  empty_q <- list(probs = numeric(), values = numeric())
  tibble::tibble(
    name = c("sex", "age", "exposure", "hospitalised"),
    type = c("select_one", "integer", "boolean", "boolean"),
    missing_rate = c(0, 0, 0, 0),
    categories = list(
      tibble::tibble(code = c("f", "m"), probability = c(0.52, 0.48)),
      empty_cat,
      tibble::tibble(code = c("false", "true"), probability = c(0.45, 0.55)),
      tibble::tibble(code = c("false", "true"), probability = c(0.6, 0.4))
    ),
    quantiles = list(
      empty_q,
      list(
        probs = c(0, 0.05, 0.25, 0.5, 0.75, 0.95, 1),
        values = c(1, 5, 18, 30, 45, 65, 90)
      ),
      empty_q,
      empty_q
    )
  )
}

assoc_test_assoc <- function() {
  tibble::tibble(
    from = c("age", "age", "sex"),
    to = c("exposure", "hospitalised", "hospitalised"),
    latent_correlation = c(0.25, 0.35, -0.05),
    measure = c("correlation_ratio", "odds_ratio", "odds_ratio"),
    estimate = c(0.2, 1.8, 0.9)
  )
}

assoc_test_object <- function() {
  new_wireframe_assoc(
    tables = list(
      main = list(
        marginals = assoc_test_marginals(),
        associations = assoc_test_assoc()
      )
    ),
    meta = list(generator = "wireframe", source_format = "data.frame"),
    privacy = list(
      sanitised = FALSE,
      audit = tibble::tibble(
        table = character(), name = character(),
        action = character(), detail = character()
      )
    )
  )
}

assoc_indefinite_data <- function() {
  assoc_with_seed(14L, {
    Z <- matrix(stats::rnorm(60L * 3L), 60L, 3L)
    df <- tibble::tibble(
      a = ifelse(Z[, 1] > stats::runif(1L, -1, 1), "yes", "no"),
      b = ifelse(Z[, 2] > stats::runif(1L, -1, 1), "yes", "no"),
      c = ifelse(Z[, 3] > stats::runif(1L, -1, 1), "yes", "no")
    )
    d <- new_wireframe_dict(tibble::tibble(
      name = c("a", "b", "c"),
      type = rep("select_one", 3L),
      options = rep(list(tibble::tibble(
        option_code = c("yes", "no"),
        option_label = c("Yes", "No"),
        option_order = 1:2
      )), 3L)
    ))
    list(data = df, dict = d)
  })
}
