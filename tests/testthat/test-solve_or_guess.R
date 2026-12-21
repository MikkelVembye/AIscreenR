# Tests for solve_or_guess() (R/solve_or_guess.R)

evaluations <- data.frame(
  item_id = paste0("s", 1:10),
  gpt     = c("Include", "Include", "Exclude", "Exclude", "Include", "Exclude", "Include", "Exclude", "Include", "Exclude"),
  human_1 = c("Include", "Include", "Exclude", "Include", "Include", "Exclude", "Include", "Exclude", "Exclude", "Exclude"),
  human_2 = c("Include", "Exclude", "Exclude", "Exclude", "Include", "Include", "Include", "Exclude", "Include", "Exclude"),
  stringsAsFactors = FALSE
)

fit_sog <- function(data, B = 5) {
  solve_or_guess(
    data,
    system_rater_id  = "gpt",
    reference_raters = c("human_1", "human_2"),
    B = B,
    seed = 1,
    progress = FALSE
  )
}

test_that("solve_or_guess() fits a plain wide data.frame and returns expected structure", {
  fit <- suppressWarnings(fit_sog(evaluations))

  expect_s3_class(fit, "sog")
  expect_setequal(fit$solving_probabilities$rater_id, c("gpt", "human_1", "human_2"))
  expect_true(all(fit$solving_probabilities$p_hat >= 0 & fit$solving_probabilities$p_hat <= 1))
  expect_equal(fit$pairwise_kappa$n_overlap, c(10, 10, 10))
  expect_equal(fit$kappa_ratios$comparison, c("gpt / human_1", "gpt / human_2"))
})

test_that("solve_or_guess() validates its arguments", {
  expect_error(
    solve_or_guess(evaluations, system_rater_id = c("gpt", "human_1"), reference_raters = "human_2"),
    "single column name"
  )
  expect_error(
    solve_or_guess(evaluations, system_rater_id = "gpt", reference_raters = "gpt"),
    "must not also appear"
  )
  expect_error(
    solve_or_guess(evaluations, system_rater_id = "gpt", reference_raters = c("human_1", "nonexistent")),
    "missing column"
  )
})

test_that("solve_or_guess() requires two different reference raters", {
  # With two raters in total the model is not identified
  expect_error(
    solve_or_guess(evaluations, system_rater_id = "gpt", reference_raters = "human_1"),
    "At least 2 different reference raters"
  )
  # Naming the same rater twice does not count as two
  expect_error(
    solve_or_guess(evaluations, system_rater_id = "gpt", reference_raters = c("human_1", "human_1")),
    "At least 2 different reference raters"
  )
})

test_that("solve_or_guess() stops if a rater column has no decisions", {
  empty <- evaluations
  empty$human_2 <- NA

  expect_error(fit_sog(empty), "contain no decisions: human_2", fixed = TRUE)
})

test_that("solve_or_guess() stops on duplicated item IDs", {
  duplicated_items <- rbind(evaluations, evaluations[c(3, 7), ])

  expect_error(fit_sog(duplicated_items), "appear more than once: s3, s7", fixed = TRUE)
})

test_that("solve_or_guess() stops on labels that differ only in case or spaces", {
  wrong_case <- evaluations
  wrong_case$human_1[1] <- "include"
  msg <- conditionMessage(expect_error(fit_sog(wrong_case), "differ only in capitalization or spaces"))
  expect_match(msg, '"Include"', fixed = TRUE)
  expect_match(msg, '"include"', fixed = TRUE)
  expect_no_match(msg, "Exclude")

  extra_space <- evaluations
  extra_space$gpt[3] <- "Exclude "
  expect_error(fit_sog(extra_space), "differ only in capitalization or spaces")
})

test_that("solve_or_guess() still accepts more than two genuinely different labels", {
  three_labels <- evaluations
  three_labels$human_1[4] <- "Unclear"

  fit <- suppressWarnings(fit_sog(three_labels))
  expect_setequal(unique(fit$evaluations$evaluation), c("Include", "Exclude", "Unclear"))
})

test_that("confidence intervals for the solving probabilities stay between 0 and 1", {
  raters <- c("gpt", "human_1", "human_2")
  logits <- function(p) {
    tibble::tibble(rater_id = raters, parameter_id = "intercept", estimate = stats::qlogis(p))
  }
  local_mocked_bindings(
    .solve_or_guess_fast = function(...) list(rater_ability = logits(c(0.95, 0.05, 0.60))),
    .nonparametric_bootstrap_solve_or_guess = function(...) {
      list(bootstrap_rater_ability = dplyr::bind_rows(
        dplyr::mutate(logits(c(0.80, 0.02, 0.55)), bootstrap_iter = 1),
        dplyr::mutate(logits(c(0.99, 0.30, 0.65)), bootstrap_iter = 2)
      ))
    }
  )

  fit <- suppressWarnings(suppressMessages(fit_sog(evaluations, B = 2)))
  ci <- fit$solving_probabilities
  ci <- ci[match(raters, ci$rater_id), ]

  # Without truncation, the upper limit for gpt would be above 1 ...
  expect_equal(ci$ci_upper[1], 1)
  # ... and the lower limit for human_1 would be below 0
  expect_equal(ci$ci_lower[2], 0)
  # An interval that is already inside the range is not changed
  q <- unname(stats::quantile(c(0.55, 0.65), c(0.025, 0.975)))
  expect_equal(c(ci$ci_lower[3], ci$ci_upper[3]), 2 * 0.60 - rev(q))
})

test_that("solve_or_guess() stops when two humans each rate their own half of the items", {
  split <- evaluations
  split$human_1[6:10] <- NA
  split$human_2[1:5] <- NA

  expect_error(fit_sog(split), "cannot be compared with 'gpt': human_1, human_2.", fixed = TRUE)
})

test_that("solve_or_guess() warns about solving probabilities close to 0 or 1", {
  raters <- c("gpt", "human_1", "human_2")
  # Enough items that there is no warning about too little overlap
  data <- evaluations[rep(1:10, 6), ]
  data$item_id <- paste0("s", 1:60)

  fit_with <- function(p) {
    logits <- tibble::tibble(rater_id = raters, parameter_id = "intercept", estimate = stats::qlogis(p))
    local_mocked_bindings(
      .solve_or_guess_fast = function(...) list(rater_ability = logits),
      .nonparametric_bootstrap_solve_or_guess = function(...) {
        list(bootstrap_rater_ability = dplyr::mutate(logits, bootstrap_iter = 1))
      }
    )
    suppressMessages(fit_sog(data, B = 1))
  }

  expect_warning(fit_with(c(0.995, 0.70, 0.60)), "below 0.01 or above 0.99 for: gpt.", fixed = TRUE)
  expect_warning(fit_with(c(0.80, 0.005, 0.999)), "below 0.01 or above 0.99 for: human_1, human_2.", fixed = TRUE)
  expect_no_warning(fit_with(c(0.98, 0.02, 0.60)))
})

test_that("solve_or_guess() supports missing decisions and drops them", {
  evaluations2 <- data.frame(
    item_id = paste0("s", 1:8),
    gpt     = c("Include", "Exclude", "Include", "Exclude", "Include", "Exclude", "Include", "Exclude"),
    human_1 = c("Include", "Exclude", "Exclude", "Exclude", "Include", "Include", "Include", "Exclude"),
    human_2 = c("Include", "Exclude", "Include", "Include", NA, NA, "Include", "Exclude"),
    stringsAsFactors = FALSE
  )

  fit <- suppressWarnings(solve_or_guess(
    evaluations2,
    system_rater_id  = "gpt",
    reference_raters = c("human_1", "human_2"),
    B = 5,
    seed = 2,
    progress = FALSE
  ))

  expect_setequal(fit$solving_probabilities$rater_id, c("gpt", "human_1", "human_2"))
  expect_equal(sum(fit$evaluations$rater_id == "human_2"), 6) # the 2 NA rows are dropped, not kept
})

test_that("solve_or_guess() accepts a tabscreen result object directly", {
  gpt_tbl <- data.frame(
    studyid = 1:10, promptid = 1L, model = "gpt-6-luna",
    decision_binary = as.integer(evaluations$gpt == "Include"),
    human_code_1    = as.integer(evaluations$human_1 == "Include"),
    human_code_2    = as.integer(evaluations$human_2 == "Include"),
    stringsAsFactors = FALSE
  )
  class(gpt_tbl) <- c("gpt_tbl", class(gpt_tbl))

  fit <- suppressWarnings(solve_or_guess(
    gpt_tbl,
    system_rater_id  = "gpt-6-luna",
    reference_raters = c("human_code_1", "human_code_2"),
    B = 5,
    seed = 1,
    progress = FALSE
  ))

  expect_s3_class(fit, "sog")
  expect_setequal(fit$solving_probabilities$rater_id, c("gpt-6-luna", "human_code_1", "human_code_2"))
})
