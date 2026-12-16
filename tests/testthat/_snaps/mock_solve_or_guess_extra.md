# .solve_or_guess_fast() warns about unrated pairs and validates input

    Code
      fit <- .solve_or_guess_fast(evals, system_rater_id = "sys", verbose = FALSE)
    Condition
      Warning in `.solve_or_guess_fast()`:
      There are 2 rater-item pairs with no evaluation; excluded from that rater's fit.

# solve_or_guess() accepts gpt result objects

    Code
      solve_or_guess(res, system_rater_id = "gpt-5-nano", reference_raters = "human_code",
        B = 2, seed = 1, progress = FALSE)
    Condition
      Error in `solve_or_guess()`:
      ! At least 2 different reference raters (3 raters in total) are needed. With only one, the solve-or-guess model is not identified: very different solving probabilities fit the data equally well, so the results would be meaningless.

