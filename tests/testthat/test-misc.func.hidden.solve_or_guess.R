# Tests for internal solve-or-guess engine functions (R/misc.func.hidden.solve_or_guess.R)

evaluations <- data.frame(
  item_id  = rep(paste0("s", 1:10), 2),
  rater_id = rep(c("system", "human"), each = 10),
  evaluation = c(
    "Include", "Include", "Exclude", "Exclude", "Include",
    "Exclude", "Include", "Exclude", "Include", "Exclude",
    "Include", "Include", "Exclude", "Include", "Include",
    "Exclude", "Include", "Exclude", "Exclude", "Exclude"
  ),
  stringsAsFactors = FALSE
)

test_that(".logit_inv() computes the logistic sigmoid", {
  expect_equal(.logit_inv(0), 0.5)
  expect_true(.logit_inv(10) > 0.99)
  expect_true(.logit_inv(-10) < 0.01)
})

test_that(".cohens_kappa_numerator() matches a hand-computed example", {
  Y <- cbind(c(1, 1, 2, 2), c(1, 1, 2, 2))
  out <- .cohens_kappa_numerator(Y)
  expect_equal(out[1, 2], 0.5, tolerance = 1e-8)
})

test_that(".cohens_kappa_numerator() returns 0, not NaN, for a pair with zero overlap", {
  Y <- cbind(c(1, 1, 0, 0), c(0, 0, 2, 2))
  out <- .cohens_kappa_numerator(Y)
  expect_equal(out[1, 2], 0)
  expect_false(anyNA(out))
})

test_that(".logistic_fit() recovers the intercept-only solution", {
  Z <- matrix(1, nrow = 10, ncol = 1)
  y <- rep(0.8, 10)
  beta <- .logistic_fit(Z, y)
  expect_equal(.logit_inv(beta), 0.8, tolerance = 1e-4)
})

test_that(".logistic_fit() does not fail when the outcome is exactly 0 or 1", {
  Z <- matrix(1, nrow = 10, ncol = 1)

  # Before the probabilities were kept away from 0 and 1, an outcome of all 1 stopped with
  # "system is exactly singular", because p rounds to exactly 1 and the Hessian becomes 0
  beta1 <- expect_no_error(.logistic_fit(Z, rep(1, 10)))
  beta0 <- expect_no_error(.logistic_fit(Z, rep(0, 10)))

  expect_true(is.finite(beta1) && is.finite(beta0))
  expect_gt(beta1, 20)           # The probability is pushed towards 1 ...
  expect_equal(beta0, -beta1)    # ... and towards 0 in the same way
  expect_gt(.logit_inv(beta1), 1 - 1e-6)
  expect_lt(.logit_inv(beta0), 1e-6)
})

test_that(".logistic_fit() does not fail with perfectly separated groups", {
  Z <- cbind(1, rep(c(0, 1), each = 10))
  y <- rep(c(0, 1), each = 10)

  beta <- expect_no_error(.logistic_fit(Z, y))

  expect_true(all(is.finite(beta)))
  expect_lt(beta[1], 0)          # The first group has outcome 0
  expect_gt(sum(beta), 0)        # The second group has outcome 1
})

test_that(".logistic_fit() gives the same result as before when no probability is near 0 or 1", {
  set.seed(1)
  Z <- cbind(1, rnorm(200))
  y <- stats::rbinom(200, 1, .logit_inv(Z %*% c(0.3, 0.8)))

  beta <- .logistic_fit(Z, y)
  glm_beta <- unname(stats::coef(stats::glm(y ~ Z[, 2], family = stats::binomial())))

  expect_equal(beta, glm_beta, tolerance = 1e-2)
})

test_that(".fast_E_step() is correct when the product over many raters is extremely small", {
  # 81 raters and one item: 28 say label 1, 27 say label 2 and 26 say label 3
  answers <- rep(1:3, times = c(28, 27, 26))
  h <- length(answers) - 1

  estep <- .fast_E_step(
    R0 = answers[1], R_h = matrix(answers[-1], nrow = 1), Z = matrix(1, 1, 1),
    piY = rep(1/3, 3), piG0 = rep(1/3, 3), piGa = matrix(1/3, h, 3),
    beta0 = 0, betaList = rep(list(0), h), d = 3, h = h
  )

  # With a solving probability of 0.5 and uniform guessing, a rater gives the
  # true label with probability 2/3 and each of the other labels with 1/6
  matches <- c(28, 27, 26)
  joint <- 1/3 * (2/3)^matches * (1/6)^(81 - matches)
  expect_lt(sum(joint), 1e-15) # small enough to have hit the old safeguard

  expect_equal(estep$posteriorYi[1, ], joint / sum(joint))
  expect_equal(estep$log_lik, log(sum(joint)))
})

# One row per item; TRUE in `rated` means that the rater rated the item
overlap_data <- function(...) {
  blocks <- list(...)
  raters <- c("ai", "h1", "h2", "h3", "h4")
  rows <- lapply(blocks, function(b) {
    m <- matrix(NA_character_, b$n, length(raters), dimnames = list(NULL, raters))
    m[, b$raters] <- "Include"
    as.data.frame(m)
  })
  dplyr::bind_rows(rows)
}

test_that(".check_rater_overlap() stops when no item has three ratings", {
  split <- overlap_data(
    list(n = 100, raters = c("ai", "h1")),
    list(n = 100, raters = c("ai", "h2"))
  )

  expect_error(
    .check_rater_overlap(split, "ai", c("h1", "h2")),
    "cannot be compared with 'ai': h1, h2.",
    fixed = TRUE
  )
})

test_that(".check_rater_overlap() names only the raters that are not linked to the system rater", {
  one_outside <- overlap_data(
    list(n = 100, raters = c("ai", "h1", "h2")),
    list(n = 100, raters = c("ai", "h3"))
  )

  expect_error(
    .check_rater_overlap(one_outside, "ai", c("h1", "h2", "h3")),
    "cannot be compared with 'ai': h3.",
    fixed = TRUE
  )

  # Three humans who rate items together, but never together with the system rater
  separate_group <- overlap_data(
    list(n = 100, raters = c("h1", "h2", "h3")),
    list(n = 100, raters = c("ai", "h1"))
  )

  expect_error(
    .check_rater_overlap(separate_group, "ai", c("h1", "h2", "h3")),
    "cannot be compared with 'ai': h1, h2, h3.",
    fixed = TRUE
  )
})

test_that(".check_rater_overlap() accepts raters that are linked through other raters", {
  # h3 and h4 never rate an item together with h1, but are linked to the system through h2
  chain <- overlap_data(
    list(n = 60, raters = c("h2", "h3", "h4")),
    list(n = 60, raters = c("ai", "h1", "h2"))
  )

  expect_no_error(.check_rater_overlap(chain, "ai", c("h1", "h2", "h3", "h4")))
})

test_that(".check_rater_overlap() warns when there are few items with three ratings", {
  few <- overlap_data(
    list(n = 49, raters = c("ai", "h1", "h2")),
    list(n = 100, raters = c("ai", "h1"))
  )
  expect_warning(
    .check_rater_overlap(few, "ai", c("h1", "h2")),
    "for: ai (49), h1 (49), h2 (49).",
    fixed = TRUE
  )

  enough <- overlap_data(list(n = 50, raters = c("ai", "h1", "h2")))
  expect_no_warning(.check_rater_overlap(enough, "ai", c("h1", "h2")))
})

test_that(".solve_or_guess_fast() returns valid, correctly structured output", {
  fit <- .solve_or_guess_fast(evaluations, system_rater_id = "system", verbose = FALSE)

  expect_named(
    fit,
    c("rater_ability", "item_estimates", "guessing_distribution", "class_distribution"),
    ignore.order = TRUE
  )
  expect_setequal(unique(fit$rater_ability$rater_id), c("system", "human"))
  expect_true(all(fit$item_estimates$success_prob >= 0 & fit$item_estimates$success_prob <= 1))

  guess_sums <- tapply(fit$guessing_distribution$probability, fit$guessing_distribution$rater_id, sum)
  expect_equal(as.vector(guess_sums), rep(1, length(guess_sums)), tolerance = 1e-6)
})

partial_evaluations <- data.frame(
  item_id  = c(paste0("s", 1:10), paste0("s", 1:5)),
  rater_id = rep(c("system", "human"), c(10, 5)),
  evaluation = c(
    "Include", "Include", "Exclude", "Exclude", "Include",
    "Exclude", "Include", "Exclude", "Include", "Exclude",
    "Include", "Include", "Exclude", "Exclude", "Include"
  ),
  stringsAsFactors = FALSE
)

test_that(".solve_or_guess_fast() excludes unrated items instead of treating them as a 'MISSING' answer", {
  expect_warning(
    fit <- .solve_or_guess_fast(partial_evaluations, system_rater_id = "system", verbose = FALSE),
    "no evaluation"
  )

  expect_setequal(unique(fit$guessing_distribution$evaluation), c("Include", "Exclude"))

  human_estimates <- fit$item_estimates[fit$item_estimates$rater_id == "human", ]
  rated <- human_estimates$item_id %in% paste0("s", 1:5)
  expect_true(all(!is.na(human_estimates$expected_success[rated])))
  expect_true(all(is.na(human_estimates$expected_success[!rated])))
})

no_overlap_evaluations <- data.frame(
  item_id  = c(paste0("s", 1:10), paste0("s", 1:5), paste0("s", 6:10)),
  rater_id = rep(c("system", "human1", "human2"), c(10, 5, 5)),
  evaluation = c(
    "Include", "Include", "Exclude", "Exclude", "Include",
    "Exclude", "Include", "Exclude", "Include", "Exclude",
    "Include", "Include", "Exclude", "Exclude", "Include",
    "Exclude", "Include", "Exclude", "Include", "Exclude"
  ),
  stringsAsFactors = FALSE
)

test_that(".solve_or_guess_fast() handles two raters who never rated the same item", {
  expect_warning(
    fit <- .solve_or_guess_fast(no_overlap_evaluations, system_rater_id = "system", verbose = FALSE),
    "no evaluation"
  )
  expect_setequal(unique(fit$rater_ability$rater_id), c("system", "human1", "human2"))
})

test_that(".nonparametric_bootstrap_solve_or_guess() returns B replicates", {
  boot <- .nonparametric_bootstrap_solve_or_guess(
    evaluations, system_rater_id = "system", B = 3, progress = FALSE
  )

  expect_equal(boot$n_boot, 3)
  expect_setequal(unique(boot$bootstrap_rater_ability$bootstrap_iter), 1:3)
})

gpt_tbl <- data.frame(
  studyid = 1:5, promptid = 1L, topp = 1, model = "gpt-6-luna",
  decision_binary = c(1, 0, 1, 0, 1),
  human_code      = c(1, 0, 0, 0, 1),
  stringsAsFactors = FALSE
)
class(gpt_tbl) <- c("gpt_tbl", class(gpt_tbl))

test_that(".tabscreen_to_wide() converts a gpt_tbl object into one row per item", {
  wide <- .tabscreen_to_wide(gpt_tbl, human_decision = "human_code")

  expect_setequal(names(wide), c("item_id", "human_code", "gpt-6-luna"))
  expect_equal(nrow(wide), 5)
  expect_true(all(wide[["gpt-6-luna"]] %in% c("Include", "Exclude")))
})

test_that(".tabscreen_to_wide() errors on more than one prompt/top_p configuration", {
  gpt_tbl$promptid <- c(1, 1, 2, 2, 2)

  expect_error(
    .tabscreen_to_wide(gpt_tbl, human_decision = "human_code"),
    "more than one prompt/top_p configuration"
  )
})
