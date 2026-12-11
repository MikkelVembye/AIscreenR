local_ollama_sequential <- function(.env = parent.frame()) {
  old <- future::plan()
  future::plan(future::sequential)
  withr::defer(future::plan(old), envir = .env)
}

structured_ollama_body <- function(tools = tools_simple, model = "llama3") {
  list(
    model = model,
    messages = list(list(role = "user", content = "Screen this study")),
    tools = tools,
    tool_choice = list(
      type = "function",
      `function` = list(name = tools[[1]]$`function`$name)
    )
  )
}

structured_ollama_engine <- function(body = structured_ollama_body(), ...) {
  .ollama_engine(
    body = body,
    time_inf = FALSE,
    max_t = 1,
    max_s = NULL,
    back = NULL,
    aft = NULL,
    endpoint_url = "http://localhost:11434/api/chat",
    ...
  )
}

structured_screen <- function(...) {
  tabscreen_ollama(
    data = mock_dat(1),
    prompt = "Is this relevant?",
    studyid = studyid,
    title = title,
    abstract = abstract,
    model = "llama3",
    progress = FALSE,
    messages = FALSE,
    time_info = FALSE,
    max_tries = 1,
    ...
  )
}

test_that("public auto mode retries once with the first tool's schema", {
  local_ollama_sequential()
  chats <- 0L
  state <- local_mock_api(function(req) {
    if (grepl("/tags$", req$url)) {
      return(json_resp(list(models = list(list(name = "llama3:latest")))))
    }
    if (grepl("/show$", req$url)) {
      return(json_resp(list(capabilities = list("completion", "tools"))))
    }
    chats <<- chats + 1L
    if (chats == 1L) {
      return(json_resp(list(message = list(content = "Not JSON"))))
    }
    json_resp(list(message = list(content = '{"decision_gpt":"1.1"}')))
  })

  res <- structured_screen()
  expect_equal(res$answer_data$decision_gpt, "1.1")
  expect_equal(res$answer_data$decision_binary, 1)
  expect_null(res$error_data)
  expect_identical(attr(res, "arg_list")$response_format, "auto")
  expect_equal(chats, 2L)
  first <- state$reqs[[3]]$body$data
  second <- state$reqs[[4]]$body$data
  expect_null(first$tool_choice)
  expect_identical(first$stream, FALSE)
  expect_null(first$format)
  expect_null(second$tools)
  expect_null(second$tool_choice)
  expect_identical(second$stream, FALSE)
  expect_equal(second$format, first$tools[[1]]$`function`$parameters)
  expect_equal(second$messages[[2]], first$messages[[2]])
  expect_match(second$messages[[1]]$content, "JSON object")
  expect_no_match(second$messages[[1]]$content, "function-calling agent")
})

test_that("content JSON is accepted in every mode without retry", {
  local_ollama_sequential()
  state <- local_mock_api(\(req) {
    json_resp(list(message = list(content = '{"decision":"0"}')))
  })
  for (mode in c("auto", "tools", "json_schema")) {
    before <- state$n
    res <- structured_ollama_engine(response_format = mode)
    expect_equal(res$decision_gpt, "0")
    expect_equal(res$decision_binary, 0)
    expect_equal(state$n - before, 1L)
  }
  expect_equal(formals(.ollama_engine)$response_format, "tools")
  expect_equal(formals(.rep_ollama_engine)$response_format, "auto")
  expect_equal(
    eval(formals(tabscreen_ollama)$response_format),
    c("auto", "tools", "json_schema")
  )
})

test_that("tools mode never retries non-JSON and auto stops after one fallback", {
  local_ollama_sequential()
  state <- local_mock_api(\(req) {
    json_resp(list(message = list(content = "not JSON", tool_calls = list())))
  })
  res <- structured_ollama_engine(response_format = "tools")
  expect_equal(state$n, 1L)
  expect_match(res$decision_gpt, "did not return")
  expect_identical(res$decision_binary, NA_real_)

  res <- structured_ollama_engine(response_format = "auto")
  expect_equal(state$n, 3L)
  expect_match(res$decision_gpt, "did not return")
  expect_null(state$reqs[[3]]$body$data$tools)
})

test_that("auto accepts a tool call even when content is not JSON", {
  state <- local_mock_api(\(req) {
    json_resp(list(
      message = list(
        content = "not JSON",
        tool_calls = list(list(
          `function` = list(
            name = "inclusion_decision_simple",
            arguments = list(decision_gpt = "1")
          )
        ))
      )
    ))
  })
  res <- structured_ollama_engine(response_format = "auto")
  expect_equal(state$n, 1L)
  expect_equal(res$decision_binary, 1)
})

test_that("auto does not fall back on Ollama Cloud endpoints or models", {
  state <- local_mock_api(\(req) {
    json_resp(list(message = list(content = "not JSON")))
  })
  cases <- list(
    list(url = "https://ollama.com/api/chat", model = "llama3"),
    list(url = "https://api.ollama.com/api/chat", model = "llama3"),
    list(url = "http://localhost:11434/api/chat", model = "llama3:cloud"),
    list(url = "http://localhost:11434/api/chat", model = "llama3-cloud")
  )
  for (case in cases) {
    before <- state$n
    res <- .ollama_engine(
      body = structured_ollama_body(model = case$model),
      time_inf = FALSE,
      max_t = 1,
      max_s = NULL,
      back = NULL,
      aft = NULL,
      endpoint_url = case$url,
      response_format = "auto"
    )
    expect_equal(state$n - before, 1L)
    expect_match(res$decision_gpt, "did not return")
  }
})

test_that("direct schema supports completion-only models and all default schemas", {
  local_ollama_sequential()
  state <- local_mock_api(function(req) {
    if (grepl("/tags$", req$url)) {
      return(json_resp(list(models = list(list(name = "llama3:latest")))))
    }
    if (grepl("/show$", req$url)) {
      return(json_resp(list(capabilities = list("completion"))))
    }
    json_resp(list(
      message = list(
        content = '{"decision_gpt":"1","detailed_description":"Relevant","confidence":80}'
      )
    ))
  })

  for (overinclusive in c(FALSE, TRUE)) {
    for (description in c(FALSE, TRUE)) {
      for (confidence in c(FALSE, TRUE)) {
        before <- state$n
        res <- structured_screen(
          response_format = "json_schema",
          overinclusive = overinclusive,
          decision_description = description,
          confidence = confidence
        )
        expect_equal(state$n - before, 3L)
        body <- state$reqs[[state$n]]$body$data
        schema <- attr(res, "arg_list")$tools[[1]]$`function`$parameters
        expect_equal(body$format, schema)
        expect_null(body$tools)
        expect_null(body$tool_choice)
        expect_identical(body$stream, FALSE)
        expect_equal(
          unlist(schema$properties$decision_gpt$enum),
          if (overinclusive) c("1", "0", "1.1") else c("1", "0")
        )
        expect_identical(
          "detailed_description" %in% names(schema$properties),
          description
        )
        expect_identical("confidence" %in% names(schema$properties), confidence)
        expect_equal(res$answer_data$decision_binary, 1)
        if (description) {
          expect_equal(res$answer_data$detailed_description, "Relevant")
        }
        if (confidence) expect_equal(res$answer_data$confidence, 80)
      }
    }
  }
})

test_that("sampling options and context length are correctly placed on the wire", {
  local_ollama_sequential()
  state <- local_mock_api(llm_handler("ollama"))
  res <- structured_screen(
    response_format = "tools",
    top_p = 0.7,
    temperature = 0.2,
    top_k = 23,
    num_ctx = 1000,
    context_length = 4096,
    options = list(
      temperature = 0.8,
      num_ctx = 2000,
      num_predict = 42,
      top_p = 0.1
    ),
    stop = "END",
    keep_alive = "5m",
    stream = TRUE
  )
  expect_equal(res$answer_data$decision_binary, 1)
  body <- state$reqs[[3]]$body$data
  expect_equal(body$options$top_p, 0.7)
  expect_equal(body$options$temperature, 0.8)
  expect_equal(body$options$top_k, 23)
  expect_equal(body$options$num_predict, 42)
  expect_equal(body$options$num_ctx, 4096)
  expect_identical(body$options$stop, list("END"))
  expect_null(body$temperature)
  expect_null(body$top_k)
  expect_null(body$num_ctx)
  expect_equal(body$keep_alive, "5m")
  expect_null(body$tool_choice)
  expect_identical(body$stream, FALSE)
})

test_that("malformed decisions and confidence values do not produce valid numbers", {
  args <- '{"decision_gpt":"1","confidence":50}'
  local_mock_api(function(req) {
    json_resp(list(
      message = list(
        tool_calls = list(list(
          `function` = list(
            name = "inclusion_decision_simple",
            arguments = args
          )
        ))
      )
    ))
  })
  body <- structured_ollama_body(tools_simple_conf)
  for (decision in c('["1","0"]', '["0"]', '[null]', 'null', '"maybe"')) {
    args <- paste0('{"decision_gpt":', decision, ',"confidence":50}')
    res <- structured_ollama_engine(body)
    expect_match(res$decision_gpt, "Error:")
    expect_identical(res$decision_binary, NA_real_)
  }
  for (confidence in c('-1', '101', '"not a number"', '[50,60]', 'null')) {
    args <- paste0('{"decision_gpt":"1","confidence":', confidence, '}')
    res <- structured_ollama_engine(body)
    expect_equal(res$decision_binary, 1)
    expect_identical(res$confidence, NA_real_)
  }
  for (confidence in c(0, 100)) {
    args <- paste0('{"decision_gpt":"1","confidence":', confidence, '}')
    expect_equal(structured_ollama_engine(body)$confidence, confidence)
  }
})

test_that("JSON field names must match exactly", {
  local_mock_api(\(req) {
    json_resp(list(
      message = list(
        content = '{"decision_gpt_explanation":"0"}'
      )
    ))
  })
  res <- structured_ollama_engine()
  expect_match(res$decision_gpt, "missing decision")
  expect_identical(res$decision_binary, NA_real_)
})

test_that("schema mode preserves screening questions with the system role", {
  local_ollama_sequential()
  handler <- llm_handler(
    "ollama",
    raw = list(message = list(content = '{"decision_gpt":"1"}'))
  )
  state <- local_mock_api(handler)
  res <- structured_screen(response_format = "json_schema", role = "system")
  body <- state$reqs[[3]]$body$data
  expect_length(body$messages, 2L)
  expect_identical(body$messages[[2]]$role, "system")
  expect_match(body$messages[[2]]$content, "Title 1")
  expect_match(body$messages[[2]]$content, "Is this relevant?")
  expect_equal(res$answer_data$decision_binary, 1)
})

test_that("selected tools determine the schema and allowed decisions", {
  body <- structured_ollama_body()
  selected <- tools_simple_binary_conf[[1]]
  body$tools <- c(body$tools, list(selected))
  body$tool_choice$`function`$name <- selected$`function`$name
  content <- '{"decision_gpt":"1.1","confidence":75}'
  state <- local_mock_api(function(req) {
    json_resp(list(message = list(content = content)))
  })
  res <- structured_ollama_engine(body, response_format = "json_schema")
  expect_match(res$decision_gpt, "invalid decision")
  expect_equal(res$confidence, 75)
  expect_equal(state$reqs[[1]]$body$data$format, selected$`function`$parameters)
  content <- '{"decision_gpt":"1","confidence":75}'
  expect_equal(structured_ollama_engine(body)$decision_binary, 1)
})

test_that("singleton schema arrays stay arrays in serialized requests", {
  body <- structured_ollama_body()
  body$tools[[1]]$`function`$parameters$required <- "decision_gpt"
  body$tools[[1]]$`function`$parameters$properties$decision_gpt$enum <- "1"
  state <- local_mock_api(\(req) {
    json_resp(list(message = list(content = '{"decision_gpt":"1"}')))
  })
  structured_ollama_engine(body, response_format = "json_schema")
  wire <- jsonlite::fromJSON(
    jsonlite::toJSON(state$reqs[[1]]$body$data, auto_unbox = TRUE),
    simplifyVector = FALSE
  )
  expect_identical(wire$format$required, list("decision_gpt"))
  expect_identical(wire$format$properties$decision_gpt$enum, list("1"))
})

test_that("request failures retain the original cause in the returned error row", {
  local_ollama_sequential()
  local_mock_api(function(req) {
    if (grepl("/tags$", req$url)) {
      return(json_resp(list(models = list(list(name = "llama3")))))
    }
    if (grepl("/show$", req$url)) {
      return(json_resp(list(capabilities = list("tools"))))
    }
    stop("deliberate transport failure")
  })
  res <- structured_screen(decision_description = TRUE, confidence = TRUE)
  expect_match(res$answer_data$decision_gpt, "deliberate transport failure")
  expect_identical(res$answer_data$decision_binary, NA_real_)
  expect_identical(res$answer_data$detailed_description, NA_character_)
  expect_identical(res$answer_data$confidence, NA_real_)
  expect_equal(nrow(res$error_data), 1L)
})

test_that("truncated responses give an actionable error without guessing", {
  local_mock_api(\(req) {
    json_resp(list(
      message = list(content = '{"decision_gpt":'),
      done_reason = "length"
    ))
  })
  res <- structured_ollama_engine()
  expect_match(res$decision_gpt, "truncated; increase options\\$num_predict")
  expect_identical(res$decision_binary, NA_real_)
})
