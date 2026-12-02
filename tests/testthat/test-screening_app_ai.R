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
    choose_ai(session)
    session$setInputs(
      prompt = "Another", model = "gpt-6-luna", reps = 1,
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
    choose_ai(session)
    session$setInputs(screen_test = 1)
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
    choose_ai(session)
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
    session$setInputs(goto = "prompts")
    expect_match(output$footer$html, "Continue: Screen everything")

    sent <- mock$n
    session$setInputs(start_full = 1)
    finish(session)

    # Every record with an abstract is screened, also those in the test set
    expect_equal(mock$n - sent, 21 * 2)
    expect_length(.missing_ids(project(), "full", 1), 0)
    expect_match(page_text(output$full_info$html), "21 records to screen 21 records screened")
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

#.........................................
# Choice of AI ----
#.........................................

test_that("every AI has a tabscreen function and models with a known price", {
  expect_equal(
    names(.screening_engines), c("gpt", "claude", "gemini", "mistral", "groq", "ollama")
  )
  for (engine in .screening_engines) {
    expect_true(is.function(getExportedValue("AIscreenR", engine$fun)))
  }

  expect_true(all(startsWith(.screening_models("claude"), "claude")))
  expect_true(all(startsWith(.screening_models("gemini"), "gemini")))
  expect_true(length(.screening_models("mistral")) > 0)
  expect_true(length(.screening_models("groq")) > 0)
  expect_length(.screening_models("ollama"), 0) # Any installed model can be used

  # The model that each function uses when none is given has a price
  for (engine in setdiff(names(.screening_engines), "ollama")) {
    expect_true(.screening_engines[[engine]]$default_model %in% .screening_models(engine))
  }
})

test_that("prompts are saved with the AI they were written for", {
  p <- .load_screening_project(local_screening_project())
  p <- .add_run(p, "Same prompt", "gpt-6-luna", 1)
  p <- .add_run(p, "Same prompt", "claude-sonnet-4-6", 1, engine = "claude")
  p <- .add_run(p, "Same prompt", "my-local-model", 1, engine = "ollama")

  expect_equal(p$runs$engine, c("gpt", "claude", "ollama"))
  expect_equal(.find_run(p, "Same prompt", "claude-sonnet-4-6", 1, engine = "claude"), 2)
  expect_length(.find_run(p, "Same prompt", "claude-sonnet-4-6", 1, engine = "gemini"), 0)

  expect_error(.add_run(p, "q", "claude-sonnet-4-6", 1, engine = "gpt"), "Unknown model")
  expect_error(.add_run(p, "q", "gpt-6-luna", 1, engine = "claude"), "Unknown model")
  expect_error(.add_run(p, "q", " ", 1, engine = "ollama"), "name of the model")
  expect_error(.add_run(p, "q", "gpt-6-luna", 1, engine = "nonsense"), "Unknown AI")
  expect_error(.add_run(p, "Same prompt", "my-local-model", 1, engine = "ollama"), "already tried")
})

test_that("a project saved before other AIs could be chosen uses OpenAI", {
  path <- local_screening_project()
  .update_screening_project(path, function(p) .add_run(p, "Old prompt", "gpt-6-luna", 1))
  old <- readRDS(path)
  old$runs$engine <- NULL
  saveRDS(old, path)

  expect_equal(.load_screening_project(path)$runs$engine, "gpt")
})

test_that("each AI is sent only the arguments its function has", {
  args <- function(engine) {
    .engine_arguments(engine, "m", 5, TRUE, "key", "high", FALSE, TRUE)
  }

  expect_equal(args("gpt")$reasoning_effort, "high")
  expect_equal(args("gpt")$verbosity, "low")
  expect_equal(args("gpt")$rpm, 5)
  expect_equal(args("claude")$reasoning_effort, "high")
  expect_null(args("claude")$verbosity)
  expect_equal(args("gemini")$api_key, "key")
  expect_null(args("mistral")$reasoning_effort)
  expect_equal(args("mistral")$api_key, "key")
  expect_null(args("groq")$reasoning_effort)
  expect_null(args("ollama")$api_key)
  expect_null(args("ollama")$rpm)
  expect_false(args("ollama")$overinclusive)
  expect_true(args("ollama")$confidence)

  # Every argument exists in the function that gets it
  for (engine in names(.screening_engines)) {
    fun <- getExportedValue("AIscreenR", .screening_engines[[engine]]$fun)
    expect_true(all(names(args(engine)) %in% names(formals(fun))), info = engine)
  }
})

test_that("the key in the environment is found for each AI", {
  withr::local_envvar(
    OPENAI_API_KEY = "openai-key", ANTHROPIC_API_KEY = "claude-key", GEMINI_API_KEY = "gemini-key",
    MISTRAL_API_KEY = "mistral-key", GROQ_API_KEY = "groq-key"
  )

  expect_equal(.engine_env_key("gpt"), "openai-key")
  expect_equal(.engine_env_key("claude"), "claude-key")
  expect_equal(.engine_env_key("gemini"), "gemini-key")
  expect_equal(.engine_env_key("mistral"), "mistral-key")
  expect_equal(.engine_env_key("groq"), "groq-key")
  expect_equal(.engine_env_key("ollama"), "")
})

test_that("the price is unknown for a model without a price, and the tokens may be missing", {
  p <- .load_screening_project(local_screening_project())
  p <- .add_run(p, "Local prompt", "my-local-model", 1, engine = "ollama")
  p <- .add_run(p, "Claude prompt", "claude-sonnet-4-6", 1, engine = "claude")
  p$records$abstract <- "An abstract"

  expect_true(is.na(.approximate_cost(p, 1, 1:3)))
  expect_gt(.approximate_cost(p, 2, 1:3), 0)
  expect_equal(.token_price(data.frame(model = "my-local-model", decision_binary = 1)), 0)
})

test_that("the app uses the chosen AI and the key that was chosen, and never saves the key", {
  skip_if_no_app()
  withr::local_envvar(ANTHROPIC_API_KEY = "saved-claude-key")
  path <- local_ai_project(reps = 1)
  calls <- list()
  testthat::local_mocked_bindings(
    .start_chunk = function(chunk, prompt, model, reps, rpm, reasons, api_key, reasoning_effort,
                            overinclusive, confidence, engine = "gpt") {
      calls[[length(calls) + 1]] <<- list(engine = engine, api_key = api_key, model = model, rpm = rpm)
      answers <- list(data.frame(
        studyid = chunk$studyid, n = 1, decision_binary = 1, decision_gpt = "1", model = model
      ))
      future::future(answers, globals = list(answers = answers))
    }
  )

  shiny::testServer(app_dir(), {
    expect_false(ai_ready())
    expect_match(output$footer$html, "Choose an AI")

    session$setInputs(pick_engine = "claude")
    expect_equal(chosen_engine(), "claude")
    expect_null(key_mode()) # A saved key exists, so the user is asked
    expect_false(ai_ready())
    expect_match(output$key_panel$html, "Use the saved key \\(ends in -key\\)")
    expect_match(output$key_panel$html, "Type a new key")
    expect_true(has_reasoning())

    # The saved key is used
    session$setInputs(pick_key_mode = "env")
    expect_true(ai_ready())
    expect_no_match(output$key_panel$html, "type=\"password\"")
    session$setInputs(prompt = "Claude prompt", model = "claude-sonnet-4-6", reps = 1, test_prompt = 1)
    finish(session)
    expect_equal(project()$runs$engine, c("gpt", "claude"))
    expect_equal(calls[[1]]$engine, "claude")
    expect_equal(calls[[1]]$api_key, "saved-claude-key")
    expect_equal(calls[[1]]$model, "claude-sonnet-4-6")
    expect_equal(calls[[1]]$rpm, 10000)

    # A new key is used when that is chosen
    session$setInputs(pick_key_mode = "new")
    expect_false(ai_ready())
    expect_match(output$key_panel$html, "type=\"password\"")
    session$setInputs(api_key = "typed-secret-key")
    expect_true(ai_ready())
    session$setInputs(prompt = "Another Claude prompt", test_prompt = 2)
    finish(session)
    # Every chunk of the screening is sent with the typed key
    expect_equal(unique(vapply(calls[-(1:3)], function(x) x$api_key, "")), "typed-secret-key")

    # Ollama needs no key
    session$setInputs(pick_engine = "ollama")
    expect_true(ai_ready())
    expect_false(has_reasoning())
    expect_match(output$key_panel$html, "No API key needed")
    session$setInputs(prompt = "Local prompt", model = "llama3", reps = 1)
    expect_match(output$prompt_cost$html, "not known")
    n_before <- length(calls)
    session$setInputs(test_prompt = 3)
    finish(session)
    local_calls <- calls[-seq_len(n_before)]
    expect_gt(length(local_calls), 0)
    expect_equal(unique(vapply(local_calls, function(x) x$engine, "")), "ollama")
    expect_equal(unique(vapply(local_calls, function(x) x$api_key, "")), "")
    expect_equal(project()$runs$model[project()$runs$engine == "ollama"], "llama3")
  })

  saved <- readBin(path, "raw", file.size(path))
  expect_length(grepRaw("typed-secret-key", saved, fixed = TRUE), 0)
  expect_length(grepRaw("saved-claude-key", saved, fixed = TRUE), 0)
})

test_that("a prompt cannot be tested before an AI is chosen, and a missing key is reported", {
  skip_if_no_app()
  withr::local_envvar(GEMINI_API_KEY = "saved-gemini-key")
  local_ai_project(reps = 1)

  shiny::testServer(app_dir(), {
    session$setInputs(prompt = "A prompt", test_prompt = 1)
    expect_equal(nrow(project()$runs), 1) # Nothing was added
    expect_false(ai_running())

    # A prompt of an AI whose key is not available (here: typed, but left empty)
    session$setInputs(pick_engine = "gemini")
    session$setInputs(pick_key_mode = "new", api_key = "")
    expect_false(ai_ready())
    session$setInputs(prompt = "A prompt", model = "gemini-3.1-flash-lite", reps = 1, test_prompt = 2)
    expect_match(output$status$html, "No API key found for Google \\(Gemini\\)")
    expect_false(ai_running())
  })
})

test_that("the app writes a prompt from a protocol with the chosen AI and key", {
  skip_if_no_app()
  withr::local_envvar(OPENAI_API_KEY = "saved-openai-key")
  local_ai_project(reps = 1)
  protocol <- withr::local_tempfile(fileext = ".txt")
  writeLines("Include randomised trials of tutoring.", protocol)
  calls <- list()
  testthat::local_mocked_bindings(
    build_prompt = function(protocol, ..., model, api_key, reasoning_effort) {
      calls[[length(calls) + 1]] <<- list(
        protocol = protocol, model = model, api_key = api_key, reasoning_effort = reasoning_effort, extra = list(...)
      )
      list(prompt = "Built prompt", unclear_points = c("Comparator unclear"), price_dollar = 0.05)
    }
  )

  shiny::testServer(app_dir(), {
    session$setInputs(protocol_file = list(name = "p.txt", datapath = protocol))

    # Nothing happens before the AI is chosen
    session$setInputs(build_from_protocol = 1)
    expect_length(calls, 0)

    choose_ai(session, "gpt")
    session$setInputs(model = "gpt-6-luna", reasoning_effort = "high", build_from_protocol = 2)

    expect_length(calls, 1)
    expect_equal(calls[[1]]$protocol, protocol)
    expect_equal(calls[[1]]$model, "gpt-6-luna")
    expect_equal(calls[[1]]$api_key, "saved-openai-key")
    expect_equal(calls[[1]]$reasoning_effort, "high")
    expect_false(calls[[1]]$extra$messages)
    expect_false(calls[[1]]$extra$progress)
  })
})

test_that("writing a prompt from a protocol needs OpenAI, a key and a file", {
  skip_if_no_app()
  withr::local_envvar(OPENAI_API_KEY = "saved-openai-key", ANTHROPIC_API_KEY = "saved-claude-key")
  local_ai_project(reps = 1)
  protocol <- withr::local_tempfile(fileext = ".txt")
  writeLines("Protocol", protocol)
  n <- 0
  testthat::local_mocked_bindings(
    build_prompt = function(...) {
      n <<- n + 1
      stop("The AI did not answer")
    }
  )

  shiny::testServer(app_dir(), {
    # Another AI: nothing is sent
    choose_ai(session, "claude")
    session$setInputs(protocol_file = list(name = "p.txt", datapath = protocol), build_from_protocol = 1)
    expect_equal(n, 0)

    # OpenAI, but no file
    choose_ai(session, "gpt")
    session$setInputs(protocol_file = NULL, build_from_protocol = 2)
    expect_equal(n, 0)

    # An error from the function is shown and does not stop the app
    session$setInputs(protocol_file = list(name = "p.txt", datapath = protocol), model = "gpt-6-luna", build_from_protocol = 3)
    expect_equal(n, 1)
    expect_no_error(session$setInputs(prompt = "still works"))
  })
})
