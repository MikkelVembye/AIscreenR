# Internal functions for the screening app: prompts and AI screening
#
# A "run" is one prompt with a model, a number of repetitions and the settings
# in .screening_defaults. It is screened in three possible stages: "test" (the
# test set), "check" (a fresh sample) and "full" (all records).

#.........................................
# AI choices ----
#.........................................

# The tabscreen functions the app can use. `fun` is the function, `key_fun` finds the
# API key in the environment, `models` picks the models with a known price, and
# `reasoning` tells whether the function has the `reasoning_effort` setting.
.screening_engines <- list(
  gpt = list(
    label = "OpenAI (GPT)", fun = "tabscreen_gpt", key_fun = "get_api_key", env_var = "OPENAI_API_KEY",
    needs_key = TRUE, default_model = "gpt-6-luna", reasoning = TRUE, models = "^gpt-"
  ),
  claude = list(
    label = "Anthropic (Claude)", fun = "tabscreen_claude", key_fun = "get_api_key_anthropic",
    env_var = "ANTHROPIC_API_KEY", needs_key = TRUE, default_model = "claude-sonnet-4-6",
    reasoning = TRUE, models = "^claude"
  ),
  gemini = list(
    label = "Google (Gemini)", fun = "tabscreen_gemini", key_fun = "get_api_key_gemini",
    env_var = "GEMINI_API_KEY", needs_key = TRUE, default_model = "gemini-3.1-flash-lite",
    reasoning = TRUE, models = "^gemini"
  ),
  mistral = list(
    label = "Mistral", fun = "tabscreen_mistral", key_fun = "get_api_key_mistral",
    env_var = "MISTRAL_API_KEY", needs_key = TRUE, default_model = "mistral-small-latest",
    reasoning = FALSE, models = "^(mistral|open-mistral|magistral)"
  ),
  groq = list(
    label = "Groq", fun = "tabscreen_groq", key_fun = "get_api_key_groq", env_var = "GROQ_API_KEY",
    needs_key = TRUE, default_model = "llama-3.1-8b-instant", reasoning = FALSE,
    models = "^(llama|openai/)"
  ),
  ollama = list(
    label = "Ollama (on your computer)", fun = "tabscreen_ollama", key_fun = NULL, env_var = NULL,
    needs_key = FALSE, default_model = "", reasoning = FALSE, models = NULL
  )
)

# The API key in the environment, or "" if there is none
.engine_env_key <- function(engine) {
  key_fun <- .screening_engines[[engine]]$key_fun
  if (is.null(key_fun)) return("")
  key <- tryCatch(get(key_fun, envir = asNamespace("AIscreenR"))(), error = function(e) "")
  if (is.character(key) && length(key) == 1 && !is.na(key)) key else ""
}

# The models of an AI that have a known price. tabscreen_gpt() rejects gpt-4 and
# gpt-3.5. The models of Ollama are the ones installed on the computer, so any
# name is allowed (character(0) means "any").
.screening_models <- function(engine = "gpt") {
  pattern <- .screening_engines[[engine]]$models
  if (is.null(pattern)) return(character(0))
  models <- unique(grep(pattern, model_prizes$model, value = TRUE))
  if (engine == "gpt") models <- models[!grepl("^gpt-(4|3\\.5)", models)]
  models
}

#.........................................
# Prompts ----
#.........................................

# The settings of tabscreen_gpt() that can be chosen in the app, with its
# defaults. The verbosity is always "low".
.screening_defaults <- list(reasoning_effort = "medium", overinclusive = TRUE, confidence = FALSE)

# The ID of the run with this prompt and these settings. Empty if there is none.
.find_run <- function(project, prompt, model, reps,
                      reasoning_effort = .screening_defaults$reasoning_effort,
                      overinclusive = .screening_defaults$overinclusive,
                      confidence = .screening_defaults$confidence,
                      engine = "gpt") {
  runs <- project$runs
  runs$run_id[which(
    runs$prompt == trimws(prompt) & runs$model == model & runs$reps == reps &
      runs$engine == engine &
      runs$reasoning_effort == reasoning_effort & runs$overinclusive == overinclusive &
      runs$confidence == confidence
  )]
}

# The settings of runs that differ from the defaults, as text. "" if none do.
.settings_label <- function(runs) {
  default <- .screening_defaults
  parts <- cbind(
    ifelse(runs$reasoning_effort != default$reasoning_effort, paste("reasoning", runs$reasoning_effort), NA),
    ifelse(runs$overinclusive != default$overinclusive, "no uncertain answers", NA),
    ifelse(runs$confidence != default$confidence, "with confidence", NA)
  )
  apply(parts, 1, function(x) paste(x[!is.na(x)], collapse = ", "))
}

.add_run <- function(project, prompt, model, reps,
                     reasoning_effort = .screening_defaults$reasoning_effort,
                     overinclusive = .screening_defaults$overinclusive,
                     confidence = .screening_defaults$confidence,
                     engine = "gpt") {
  prompt <- trimws(prompt)
  if (!nzchar(prompt)) stop("Write a prompt.", call. = FALSE)
  if (!isTRUE(engine %in% names(.screening_engines))) stop("Unknown AI.", call. = FALSE)
  known <- .screening_models(engine)
  if (length(known) == 0) {
    if (!is.character(model) || length(model) != 1 || is.na(model) || !nzchar(trimws(model))) {
      stop("Write the name of the model.", call. = FALSE)
    }
    model <- trimws(model)
  } else if (!isTRUE(model %in% known)) {
    stop("Unknown model. Pick one from the list.", call. = FALSE)
  }
  if (!is.numeric(reps) || length(reps) != 1 || !reps %in% 1:10) {
    stop("Repetitions must be a whole number from 1 to 10.", call. = FALSE)
  }
  if (!isTRUE(reasoning_effort %in% c("low", "medium", "high"))) {
    stop("Reasoning effort must be low, medium or high.", call. = FALSE)
  }
  if (!isTRUE(overinclusive) && !isFALSE(overinclusive)) {
    stop("`overinclusive` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!isTRUE(confidence) && !isFALSE(confidence)) {
    stop("`confidence` must be TRUE or FALSE.", call. = FALSE)
  }
  if (length(.find_run(project, prompt, model, reps, reasoning_effort, overinclusive, confidence, engine)) > 0) {
    stop("This prompt is already tried with the same model and settings.", call. = FALSE)
  }

  project$runs <- rbind(
    project$runs,
    data.frame(
      run_id = project$next_run_id, prompt = prompt, model = model, reps = as.integer(reps),
      reasoning_effort = reasoning_effort, overinclusive = overinclusive, confidence = confidence,
      engine = engine
    )
  )
  project$next_run_id <- project$next_run_id + 1L
  project
}

.get_run <- function(project, run_id) {
  run <- project$runs[project$runs$run_id == run_id, ]
  if (nrow(run) != 1) stop("The prompt does not exist.", call. = FALSE)
  run
}

.delete_run <- function(project, run_id) {
  if (isTRUE(project$chosen$run_id == run_id)) {
    if (any(project$answers$stage == "full")) {
      stop("This prompt is used for the full screening. Delete the full screening first.", call. = FALSE)
    }
    project["chosen"] <- list(NULL)
  }
  project$runs <- project$runs[project$runs$run_id != run_id, ]
  project$answers <- project$answers[project$answers$run_id != run_id, ]
  project$reasons <- project$reasons[project$reasons$run_id != run_id, ]
  project
}

# Select the prompt for the full screening
.choose_run <- function(project, run_id) {
  .get_run(project, run_id)
  if (any(project$answers$stage == "full") && !isTRUE(project$chosen$run_id == run_id)) {
    stop("The full screening has started. Delete it to choose another prompt.", call. = FALSE)
  }
  if (length(project$test_ids) == 0 || length(.missing_ids(project, "test", run_id)) > 0) {
    stop("Screen the whole test set with this prompt first.", call. = FALSE)
  }

  # A check of another prompt no longer applies
  if (!isTRUE(project$chosen$run_id == run_id)) {
    project$answers <- project$answers[project$answers$stage != "check", ]
    project$reasons <- project$reasons[project$reasons$stage != "check", ]
  }
  project$chosen <- list(run_id = as.integer(run_id))
  project
}

.delete_full_answers <- function(project) {
  project$answers <- project$answers[project$answers$stage != "full", ]
  project$reasons <- project$reasons[project$reasons$stage != "full", ]
  project
}

#.........................................
# Answers ----
#.........................................

# One row per request that is kept
.empty_answers <- function() {
  data.frame(
    stage = character(0), run_id = integer(0), studyid = integer(0), n = integer(0),
    decision_gpt = character(0), decision_binary = numeric(0), model = character(0),
    prompt_tokens = numeric(0), completion_tokens = numeric(0), submodel = character(0),
    run_date = character(0), confidence = numeric(0)
  )
}

# The study IDs that a stage covers
.stage_ids <- function(project, stage) {
  switch(
    stage,
    test = project$test_ids,
    check = project$check_ids,
    full = project$records$studyid[nzchar(project$records$abstract)],
    stop("Unknown stage.", call. = FALSE)
  )
}

.stage_answers <- function(project, stage, run_id) {
  a <- project$answers
  a[a$stage == stage & a$run_id == run_id, ]
}

# Study IDs without answers
.missing_ids <- function(project, stage, run_id) {
  setdiff(.stage_ids(project, stage), .stage_answers(project, stage, run_id)$studyid)
}

# `answers` are rows from the answer_data of tabscreen_gpt()
.add_answers <- function(project, stage, run_id, answers) {
  if (is.null(answers) || nrow(answers) == 0) return(project)

  new <- as.data.frame(answers)
  new$stage <- stage
  new$run_id <- as.integer(run_id)
  empty <- .empty_answers()
  for (column in setdiff(names(empty), names(new))) new[[column]] <- NA

  a <- project$answers
  old <- a[!(a$stage == stage & a$run_id == run_id & a$studyid %in% new$studyid), ]
  project$answers <- rbind(old, new[, names(empty)])
  project
}

# The reasons come from one extra request per record
.add_reasons <- function(project, stage, run_id, answers) {
  if (is.null(answers) || nrow(answers) == 0) return(project)

  new <- data.frame(
    stage = stage, run_id = as.integer(run_id), studyid = answers$studyid,
    # The new request can decide differently from the first screening
    reason = paste0(
      ifelse(answers$decision_binary == 1, "Include", "Exclude"), " when asked again: ",
      answers$detailed_description
    )
  )
  r <- project$reasons
  old <- r[!(r$stage == stage & r$run_id == run_id & r$studyid %in% new$studyid), ]
  project$reasons <- rbind(old, new)
  project
}

#.........................................
# Prices ----
#.........................................

# Add the price of one chunk to the total price
.add_price <- function(project, price) {
  project$price <- sum(project$price, price, na.rm = TRUE)
  project
}

# Price (USD) of the answers, from the tokens used and the package's price list.
# The price_dollar of tabscreen_gpt() is not used, because it rounds the input
# price of every request to 4 decimals, which distorts the total for cheap models.
.token_price <- function(answers) {
  # Some AIs (such as Ollama) report no tokens
  if (!all(c("model", "prompt_tokens", "completion_tokens") %in% names(answers))) return(0)
  prices <- .model_prices(answers)
  sum(
    prices$prompt_tokens * prices$price_in_per_token +
      prices$completion_tokens * prices$price_out_per_token,
    na.rm = TRUE
  )
}

.format_price <- function(price) {
  paste0("$", if (price >= 0.01) sprintf("%.2f", price) else format(signif(price, 2), scientific = FALSE))
}

# Approximate price of screening the records `ids` with a run. NA if the price of
# the model is not known (e.g. a model in Ollama).
.approximate_cost <- function(project, run_id, ids, reps = NULL) {
  if (length(ids) == 0) return(0)
  run <- .get_run(project, run_id)
  if (!run$model %in% model_prizes$model) return(NA_real_)

  approximate_price_gpt(
    data = project$records[ids, c("studyid", "title", "abstract")],
    prompt = run$prompt,
    studyid = studyid,
    title = title,
    abstract = abstract,
    model = run$model,
    reps = if (is.null(reps)) run$reps else reps,
    reasoning_effort = if (run$engine == "gpt") run$reasoning_effort else .screening_defaults$reasoning_effort
  )$price_dollar
}

#.........................................
# Requests ----
#.........................................

# Requests per minute allowed for the model. 10000 (the default of
# tabscreen_gpt()) if it cannot be found.
.request_rpm <- function(model, api_key) {
  rpm <- tryCatch(
    suppressMessages(rate_limits_per_minute(model, api_key = api_key))$requests_per_minute,
    error = function(e) NULL
  )
  if (length(rpm) == 1 && !is.na(rpm) && rpm > 0) rpm else 10000
}

# Screen some records in the background. The API key is passed on, never saved.
# Returns the answer_data of all repetitions.
#
# Each repetition is its own call with reps = 1, because tabscreen_gpt() with
# reps > 1 stops with an error (and loses all answers) if a record has both
# failed and successful requests.
.start_chunk <- function(chunk, prompt, model, reps, rpm, reasons, api_key,
                         reasoning_effort = .screening_defaults$reasoning_effort,
                         overinclusive = .screening_defaults$overinclusive,
                         confidence = .screening_defaults$confidence,
                         engine = "gpt") {
  fun_name <- .screening_engines[[engine]]$fun
  args <- .engine_arguments(
    engine, model, rpm, reasons, api_key, reasoning_effort, overinclusive, confidence
  )
  future::future(
    lapply(seq_len(reps), function(i) {
      screen <- getExportedValue("AIscreenR", fun_name)
      answers <- do.call(
        screen,
        c(list(
          data = chunk, prompt = prompt,
          studyid = quote(studyid), title = quote(title), abstract = quote(abstract)
        ), args)
      )$answer_data
      answers$n <- i
      answers
    }),
    globals = list(chunk = chunk, prompt = prompt, reps = reps, fun_name = fun_name, args = args),
    packages = "AIscreenR",
    seed = TRUE
  )
}

# The arguments that differ between the tabscreen functions. Only the ones that a
# function has are sent: Ollama has no key and no request limit, and only some
# AIs have `reasoning_effort`. The `verbosity` of tabscreen_gpt() is always "low".
.engine_arguments <- function(engine, model, rpm, reasons, api_key, reasoning_effort,
                              overinclusive, confidence) {
  info <- .screening_engines[[engine]]
  args <- list(
    model = model, decision_description = reasons, messages = FALSE, progress = FALSE,
    overinclusive = overinclusive, confidence = confidence
  )
  if (info$needs_key) {
    args$api_key <- api_key
    args$rpm <- rpm
  }
  if (info$reasoning) args$reasoning_effort <- reasoning_effort
  if (engine == "gpt") args$verbosity <- "low"
  args
}

# Split the result of a finished chunk into good answers and failed requests. A
# record is only kept when all its repetitions worked, so it is later screened
# again with all of them.
.chunk_result <- function(job) {
  res <- tryCatch(suppressWarnings(future::value(job)), error = function(e) e)
  if (inherits(res, "error")) {
    return(list(answers = NULL, error = conditionMessage(res), price = 0))
  }

  all_answers <- as.data.frame(dplyr::bind_rows(res))
  answers <- all_answers
  answers$studyid <- as.integer(as.character(answers$studyid)) # tabscreen_gpt() returns a factor
  failed <- is.na(answers$decision_binary)

  list(
    answers = answers[!answers$studyid %in% answers$studyid[failed], ],
    error = if (any(failed)) as.character(answers$decision_gpt[failed][1]),
    price = .token_price(all_answers) # Includes failed requests that used tokens
  )
}
