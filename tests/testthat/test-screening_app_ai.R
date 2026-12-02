# Tests for prompts and AI screening in the screening app. All API calls are mocked.

# Answers every request: include if the study ID is above 6 (the records the
# humans included). Studies in `fail` fail their first `times` requests.
screening_handler <- function(fail = integer(0), times = Inf) {
  failed <- new.env()
  function(req) {
    question <- req$body$data$input[1]
    study <- as.integer(sub(".*Study ([0-9]+):.*", "\\1", question))
    if (study %in% fail) {
      key <- as.character(study)
      count <- if (is.null(failed[[key]])) 1 else failed[[key]] + 1
      failed[[key]] <- count
      if (count <= times) {
        return(json_resp(list(error = list(message = "Mock failure")), status = 401))
      }
    }
    args <- list(decision_gpt = if (study > 6) "1" else "0")
    if ("confidence" %in% names(req$body$data$tools[[1]]$parameters$properties)) args$confidence <- 80
    if (req$body$data$tools[[1]]$name == "inclusion_decision") {
      args$detailed_description <- paste("Reason", study)
    }
    json_resp(mock_responses_body(args))
  }
}

# A project with 10 records, all in the test set, and one prompt per `prompts`
local_ai_project <- function(prompts = "Is it relevant?", reps = 2, chunk_size = 4,
                             env = parent.frame()) {
  path <- local_screening_project(env = env)
  .update_screening_project(path, function(p) {
    p <- .set_test_set(p, 10, 4)
    for (prompt in prompts) p <- .add_run(p, prompt, "gpt-6-luna", reps)
    p
  })
  withr::local_options(AIscreenR.screening_chunk_size = chunk_size, .local_envir = env)
  local_sequential_plan(env)
  testthat::local_mocked_bindings(.request_rpm = function(model, api_key) 10000, .env = env)
  path
}

finish <- function(session, chunks = 8) for (i in seq_len(chunks)) session$elapse(500)

test_that("only OpenAI models that tabscreen_gpt() accepts are offered", {
  models <- .screening_models()

  expect_true("gpt-6-luna" %in% models)
  expect_true(all(startsWith(models, "gpt-")))
  expect_false(any(grepl("^gpt-(4|3\\.5)", models)))
})

test_that("prompts are checked and numbered", {
  p <- .load_screening_project(local_screening_project())
  p <- .add_run(p, "  first  ", "gpt-6-luna", 10)

  expect_equal(p$runs$prompt, "first")
  expect_error(.add_run(p, " ", "gpt-6-luna", 10), "Write a prompt")
  expect_error(.add_run(p, "q", "unknown", 10), "Unknown model")
  for (bad in list(0, 11, 1.5, NA_real_)) {
    expect_error(.add_run(p, "q", "gpt-6-luna", bad), "from 1 to 10")
  }
  expect_error(.add_run(p, "first", "gpt-6-luna", 10), "already tried")

  p <- .add_run(.add_run(p, "first", "gpt-6-luna", 1), "second", "gpt-6-luna", 10)
  p <- .delete_run(p, 3)
  expect_equal(.add_run(p, "third", "gpt-6-luna", 10)$runs$run_id, c(1, 2, 4)) # IDs are not reused
})

test_that("prompts with other settings are other prompts", {
  p <- .load_screening_project(local_screening_project())
  p <- .add_run(p, "q", "gpt-6-luna", 1)
  p <- .add_run(p, "q", "gpt-6-luna", 1, reasoning_effort = "high", overinclusive = FALSE)
  p <- .add_run(p, "q", "gpt-6-luna", 1, confidence = TRUE)

  expect_equal(.find_run(p, " q ", "gpt-6-luna", 1), 1)
  expect_equal(.find_run(p, "q", "gpt-6-luna", 1, "high", FALSE), 2)
  expect_equal(.find_run(p, "q", "gpt-6-luna", 1, confidence = TRUE), 3)
  expect_equal(.settings_label(p$runs), c("", "reasoning high, no uncertain answers", "with confidence"))
  expect_error(.add_run(p, "q", "gpt-6-luna", 1, reasoning_effort = "max"), "low, medium or high")
  expect_gt(.approximate_cost(p, 2, 1:10), .approximate_cost(p, 1, 1:10))
})

test_that("a project saved without the settings gets the defaults", {
  path <- local_screening_project()
  p <- .add_run(.load_screening_project(path), "q", "gpt-6-luna", 1)
  p$runs <- p$runs[c("run_id", "prompt", "model", "reps")]
  p$runs$verbosity <- "high"
  p$answers$confidence <- NULL
  .save_screening_project(p, path)

  loaded <- .load_screening_project(path)
  expect_equal(loaded$runs$reasoning_effort, "medium")
  expect_true(loaded$runs$overinclusive)
  expect_false(loaded$runs$confidence)
  expect_false("verbosity" %in% names(loaded$runs))
  # New prompts and answers can still be added
  loaded <- .add_run(loaded, "other", "gpt-6-luna", 1)
  loaded <- .add_answers(loaded, "test", 1, fake_answers(1, 1, reps = 1))
  expect_true(is.na(loaded$answers$confidence))
})

test_that("the settings chosen in the app are saved and sent", {
  skip_if_no_app()
  path <- local_ai_project(reps = 1)
  sent <- new.env()
  handler <- screening_handler()
  local_mock_api(function(req) {
    sent$body <- req$body$data
    handler(req)
  }, .env = environment())

  shiny::testServer(app_dir(), {
    session$setInputs(
      api_key = "dummy", prompt = "Another", model = "gpt-6-luna", reps = 1,
      reasoning_effort = "high", overinclusive = FALSE, confidence = TRUE, test_prompt = 1
    )
    finish(session)
    expect_equal(project()$runs$reasoning_effort, c("medium", "high"))
    expect_match(output$run_list, "reasoning high, no uncertain answers, with confidence")
    expect_match(output$comparison, "Settings")

    expect_equal(unique(.stage_results(project(), "test", 2)$confidence), 80)
    expect_true(all(is.na(.stage_results(project(), "test", 1)$confidence)))
  })

  expect_equal(sent$body$reasoning$effort, "high")
  expect_equal(sent$body$text$verbosity, "low")
  expect_equal(sent$body$tools[[1]]$name, "inclusion_decision_simple_binary")
})

test_that("a prompt can only be chosen when the whole test set is screened with it", {
  p <- .load_screening_project(local_screening_project())
  p <- .add_run(.set_test_set(p, 10, 4), "q", "gpt-6-luna", 2)

  p <- .add_answers(p, "test", 1, fake_answers(1:9, rep(0, 9), reps = 2))
  expect_error(.choose_run(p, 1), "whole test set")

  p <- .add_answers(p, "test", 1, fake_answers(10, 1, reps = 2))
  p <- .choose_run(p, 1)
  expect_equal(p$chosen, list(run_id = 1L))

  p <- .add_answers(p, "full", 1, fake_answers(1, 0, reps = 2))
  p <- .add_run(p, "other", "gpt-6-luna", 2)
  p <- .add_answers(p, "test", 2, fake_answers(1:10, rep(0, 10), reps = 2))
  expect_error(.choose_run(p, 2), "full screening has started")
  expect_equal(.choose_run(p, 1)$chosen$run_id, 1) # The same prompt is fine
  expect_error(.delete_run(p, 1), "full screening")
  p <- .delete_run(p, 2)

  p <- .delete_run(.delete_full_answers(p), 1)
  expect_null(p$chosen)
  expect_true("chosen" %in% names(p))
  expect_equal(nrow(p$answers), 0)
})

test_that("prices are added up and formatted", {
  p <- list(price = 0)
  p <- .add_price(.add_price(p, 0.5), 0.25)

  expect_equal(p$price, 0.75)
  expect_equal(.add_price(p, NULL)$price, 0.75)
  expect_equal(.format_price(0.75), "$0.75")
  expect_equal(.format_price(12), "$12.00")
  expect_equal(.format_price(0.0000531), "$0.000053")
})

test_that(".token_price() uses the tokens and prices without rounding per request", {
  prices <- model_prizes[model_prizes$model == "gpt-6-luna", ]
  answers <- tibble::tibble(
    model = "gpt-6-luna",
    prompt_tokens = c(11, 11, NA), # The last request failed
    completion_tokens = c(7, 7, NA)
  )

  expect_equal(
    .token_price(answers),
    2 * (11 * prices$price_in_per_token + 7 * prices$price_out_per_token)
  )
  expect_gt(.token_price(answers), 0) # Not rounded away
})

test_that(".approximate_cost() grows with the records and repetitions", {
  p <- .load_screening_project(local_screening_project())
  p <- .add_run(p, "Is it relevant?", "gpt-6-luna", 10)

  expect_equal(.approximate_cost(p, 1, integer(0)), 0)
  expect_gt(.approximate_cost(p, 1, 1:10), .approximate_cost(p, 1, 1:2))
  expect_gt(.approximate_cost(p, 1, 1:10), .approximate_cost(p, 1, 1:10, reps = 1))
})

test_that(".request_rpm() falls back to 10000 when the limit is unknown", {
  testthat::local_mocked_bindings(
    rate_limits_per_minute = function(...) tibble::tibble(requests_per_minute = 500)
  )
  expect_equal(.request_rpm("gpt-6-luna", "key"), 500)

  testthat::local_mocked_bindings(
    rate_limits_per_minute = function(...) tibble::tibble(requests_per_minute = NA_real_)
  )
  expect_equal(.request_rpm("gpt-6-luna", "key"), 10000)

  testthat::local_mocked_bindings(rate_limits_per_minute = function(...) stop("no internet"))
  expect_equal(.request_rpm("gpt-6-luna", "key"), 10000)
})

test_that("the app screens every prompt on the test set and never saves the API key", {
  skip_if_no_app()
  path <- local_ai_project(prompts = c("First prompt", "Second prompt"), reps = 3)
  mock <- local_mock_api(screening_handler(), .env = environment())

  shiny::testServer(app_dir(), {
    session$setInputs(api_key = "sk-very-secret", screen_test = 1)
    finish(session)

    expect_false(ai_running())
    expect_equal(nrow(project()$answers), 2 * 10 * 3)
    expect_match(output$status$html, "AI screening is done")
    expect_match(output$status$html, "Total price so far")
    expect_match(output$run_list, "10 of 10")
    expect_match(output$comparison, "Prompt 1")
    expect_match(output$comparison, "Prompt 2")
  })

  expect_equal(mock$n, 60)
  saved <- readBin(path, "raw", file.size(path))
  expect_length(grepRaw("sk-very-secret", saved, fixed = TRUE), 0)
})

test_that("only a new prompt is sent when prompts are added", {
  skip_if_no_app()
  path <- local_ai_project()
  mock <- local_mock_api(screening_handler(), .env = environment())

  shiny::testServer(app_dir(), {
    session$setInputs(api_key = "dummy", screen_test = 1)
    finish(session)
    expect_equal(mock$n, 20)

    # One click adds the prompt and screens the test set with it only
    session$setInputs(prompt = "A better prompt", model = "gpt-6-luna", reps = 2, test_prompt = 1)
    finish(session)
    expect_equal(project()$runs$prompt, c("Is it relevant?", "A better prompt"))
    expect_equal(mock$n, 40)

    # The same prompt again is neither added nor sent
    session$setInputs(test_prompt = 2)
    expect_match(output$status$html, "nothing new to screen")
    expect_equal(nrow(project()$runs), 2)
    expect_equal(mock$n, 40)
  })
})

test_that("the total price is added up over chunks and printed", {
  skip_if_no_app()
  path <- local_ai_project(chunk_size = 5)
  local_mock_api(screening_handler(), .env = environment())
  prices <- model_prizes[model_prizes$model == "gpt-6-luna", ]
  # 10 records, 2 repetitions, 11 input and 7 output tokens per request
  total <- 20 * (11 * prices$price_in_per_token + 7 * prices$price_out_per_token)

  shiny::testServer(app_dir(), {
    printed <- testthat::capture_messages({
      session$setInputs(api_key = "dummy", screen_test = 1)
      finish(session)
    })

    expect_equal(project()$price, total)
    expect_match(paste(printed, collapse = " "), "Total price: \\$0\\.")
  })
})

test_that("Stop finishes the current chunk, and screening again runs the rest", {
  skip_if_no_app()
  path <- local_ai_project()
  mock <- local_mock_api(screening_handler(), .env = environment())

  shiny::testServer(app_dir(), {
    session$setInputs(api_key = "dummy", screen_test = 1)
    session$setInputs(stop = 1) # The second chunk has already started
    finish(session)

    expect_false(ai_running())
    expect_length(.missing_ids(project(), "test", 1), 2)
    expect_match(output$status$html, "Stopped")

    session$setInputs(screen_test = 2)
    finish(session)
    expect_length(.missing_ids(project(), "test", 1), 0)
  })

  expect_equal(mock$n, 20) # No request was paid for twice
})

test_that("a record with a failed request is screened again with all repetitions", {
  skip_if_no_app()
  path <- local_ai_project(reps = 3)
  mock <- local_mock_api(screening_handler(fail = 3, times = 1), .env = environment())

  shiny::testServer(app_dir(), {
    session$setInputs(api_key = "dummy", screen_test = 1)
    finish(session)

    expect_equal(.missing_ids(project(), "test", 1), 3)
    expect_match(output$status$html, "1 records got no answer")

    session$setInputs(screen_test = 2)
    finish(session)

    expect_length(.missing_ids(project(), "test", 1), 0)
    expect_equal(as.vector(table(project()$answers$studyid)), rep(3, 10))
  })

  expect_equal(mock$n, 33)
})

test_that("the run stops when no record in a chunk gets all its answers", {
  skip_if_no_app()
  path <- local_ai_project()
  mock <- local_mock_api(screening_handler(fail = 1:10), .env = environment())

  shiny::testServer(app_dir(), {
    session$setInputs(api_key = "wrong", screen_test = 1)
    finish(session)

    expect_false(ai_running())
    expect_equal(nrow(project()$answers), 0)
    expect_match(output$status$html, "no record in a chunk")
    expect_match(output$status$html, "Mock failure")
  })

  expect_equal(mock$n, 8) # Only the first chunk was sent
})

test_that("a cost above $15 must be accepted first", {
  skip_if_no_app()
  path <- local_ai_project()
  mock <- local_mock_api(screening_handler(), .env = environment())
  testthat::local_mocked_bindings(.approximate_cost = function(project, run_id, ids, reps = NULL) 20)

  shiny::testServer(app_dir(), {
    session$setInputs(api_key = "dummy", screen_test = 1)
    expect_false(ai_running())
    expect_match(output$status$html, "accept the cost of about")
    expect_equal(mock$n, 0)

    session$setInputs(accept_cost = 1)
    finish(session)
    expect_length(.missing_ids(project(), "test", 1), 0)
  })
})

test_that("choose, check the fresh sample and screen everything", {
  skip_if_no_app()
  path <- local_screening_project(12, 8, new = 2)
  .update_screening_project(path, function(p) {
    p$records$abstract[1] <- ""
    .add_run(.set_test_set(p, 8, 3), "Is it relevant?", "gpt-6-luna", 2)
  })
  withr::local_options(AIscreenR.screening_chunk_size = 5)
  local_sequential_plan()
  testthat::local_mocked_bindings(.request_rpm = function(model, api_key) 10000)
  mock <- local_mock_api(screening_handler(), .env = environment())

  shiny::testServer(app_dir(), {
    session$setInputs(api_key = "dummy")
    session$setInputs(screen_test = 1)
    finish(session)
    session$setInputs(choose_run = 1)
    expect_equal(project()$chosen, list(run_id = 1L))
    expect_match(output$full_info$html, "2 repetitions")

    session$setInputs(run_check = 1)
    finish(session)
    expect_length(.missing_ids(project(), "check", 1), 0)
    expect_length(intersect(project()$check_ids, project()$test_ids), 0)
    expect_match(output$check_table, "Fresh sample")
    expect_match(output$footer_compare$html, "Continue: Screen all")

    sent <- mock$n
    session$setInputs(start_full = 1)
    finish(session)

    # Every record with an abstract is screened, also those in the test set
    expect_equal(mock$n - sent, 21 * 2)
    expect_length(.missing_ids(project(), "full", 1), 0)
    expect_match(page_text(output$full_info$html), "21 records to screen 21 records screened")
    expect_match(output$footer_full$html, "Continue: Results")
    expect_match(output$full_info$html, "not screened: 1")
    expect_match(page_text(output$results_info$html), "2 of 2 of the records you did not screen, included")
    expect_match(output$full_performance, "Recall")
  })
})

test_that("reasons are fetched for the disagreements only", {
  skip_if_no_app()
  path <- local_ai_project()
  .update_screening_project(path, function(p) {
    # The AI missed record 7 and wrongly included record 1
    .add_answers(p, "test", 1, fake_answers(1:10, c(1, 0, 0, 0, 0, 0, 0, 1, 1, 1), reps = 2))
  })
  mock <- local_mock_api(screening_handler(), .env = environment())

  shiny::testServer(app_dir(), {
    session$setInputs(api_key = "dummy", get_reasons = 1)
    finish(session)

    expect_equal(mock$n, 2) # One request per disagreement
    reasons <- .disagreements(project(), "test", 1)
    expect_equal(reasons$studyid, c(1, 7))
    expect_equal(
      reasons$reason,
      c("Exclude when asked again: Reason 1", "Include when asked again: Reason 7")
    )
    # The first decisions are kept
    expect_equal(reasons$ai, c(1, 0))
  })
})

test_that("deleting answers needs a confirmation", {
  skip_if_no_app()
  path <- local_ai_project()
  .update_screening_project(path, function(p) {
    .add_answers(p, "test", 1, fake_answers(1:10, rep(1, 10), reps = 2))
  })

  shiny::testServer(app_dir(), {
    session$setInputs(delete_test = 1)
    expect_equal(nrow(project()$answers), 20)

    session$setInputs(confirm_delete = 1)
    expect_equal(nrow(project()$answers), 0)
    expect_equal(nrow(project()$runs), 1)

    session$setInputs(run = "1", delete_run = 1)
    expect_equal(nrow(project()$runs), 1)
    session$setInputs(confirm_delete = 2)
    expect_equal(nrow(project()$runs), 0)
  })
})
