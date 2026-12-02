# Internal functions for the screening app: prompts and AI screening
#
# A "run" is one prompt with a model, a number of repetitions and the settings
# in .screening_defaults. It is screened in three possible stages: "test" (the
# test set), "check" (a fresh sample) and "full" (all records).

# OpenAI models with a known price. tabscreen_gpt() rejects gpt-4 and gpt-3.5.
.screening_models <- function() {
  models <- unique(grep("^gpt-", model_prizes$model, value = TRUE))
  models[!grepl("^gpt-(4|3\\.5)", models)]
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
                      confidence = .screening_defaults$confidence) {
  runs <- project$runs
  runs$run_id[which(
    runs$prompt == trimws(prompt) & runs$model == model & runs$reps == reps &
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
                     confidence = .screening_defaults$confidence) {
  prompt <- trimws(prompt)
  if (!nzchar(prompt)) stop("Write a prompt.", call. = FALSE)
  if (!isTRUE(model %in% .screening_models())) stop("Unknown model.", call. = FALSE)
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
  if (length(.find_run(project, prompt, model, reps, reasoning_effort, overinclusive, confidence)) > 0) {
    stop("This prompt is already tried with the same model and settings.", call. = FALSE)
  }

  project$runs <- rbind(
    project$runs,
    data.frame(
      run_id = project$next_run_id, prompt = prompt, model = model, reps = as.integer(reps),
      reasoning_effort = reasoning_effort, overinclusive = overinclusive, confidence = confidence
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

# Approximate price of screening the records `ids` with a run
.approximate_cost <- function(project, run_id, ids, reps = NULL) {
  if (length(ids) == 0) return(0)
  run <- .get_run(project, run_id)

  approximate_price_gpt(
    data = project$records[ids, c("studyid", "title", "abstract")],
    prompt = run$prompt,
    studyid = studyid,
    title = title,
    abstract = abstract,
    model = run$model,
    reps = if (is.null(reps)) run$reps else reps,
    reasoning_effort = run$reasoning_effort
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
                         confidence = .screening_defaults$confidence) {
  future::future(
    lapply(seq_len(reps), function(i) {
      answers <- AIscreenR::tabscreen_gpt(
        data = chunk, prompt = prompt, studyid = studyid, title = title, abstract = abstract,
        model = model, rpm = rpm, api_key = api_key, decision_description = reasons,
        messages = FALSE, progress = FALSE, reasoning_effort = reasoning_effort,
        verbosity = "low", overinclusive = overinclusive, confidence = confidence
      )$answer_data
      answers$n <- i
      answers
    }),
    globals = list(
      chunk = chunk, prompt = prompt, model = model, reps = reps, rpm = rpm,
      reasons = reasons, api_key = api_key, reasoning_effort = reasoning_effort,
      overinclusive = overinclusive, confidence = confidence
    ),
    packages = "AIscreenR",
    seed = TRUE
  )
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
