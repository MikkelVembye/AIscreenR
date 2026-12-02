#' @title Build a screening prompt from a review protocol
#'
#' @description
#' `r lifecycle::badge("experimental")`<br>
#' <br>
#' Reads a review protocol (a Word, PDF or text file) and uses an AI model to write a prompt for
#' screening titles and abstracts with [tabscreen_gpt()]. The prompt is built in three
#' requests, which follow common prompt-writing strategies:
#' \enumerate{
#'   \item **Extract**: the AI breaks the task down and lists the eligibility criteria of the
#'     protocol (population, intervention, outcomes, designs, limits, inclusion and
#'     exclusion criteria, borderline cases). It also collects the concrete terms that
#'     qualify, the look-alikes that resemble a criterion but do not meet it, and the
#'     evidence in a title and abstract that settles each criterion. It picks at most three
#'     criteria that identify the topic of the review, and treats all other criteria as
#'     details that abstracts often omit. It notes what the protocol says about studies
#'     with too little information, and points out what is unclear or lenient.
#'   \item **Draft**: the AI writes the prompt as plain paragraphs: the scope and one clear
#'     test for inclusion, what qualifies, the distinctions between look-alikes and real
#'     matches, and the evidence to classify by. The prompt separates three cases for each
#'     criterion: the abstract shows that it is met, the abstract shows that it is not met
#'     (it describes that part of the study and the feature is missing or the opposite),
#'     or the abstract says too little to tell. Only the second excludes a study, because
#'     abstracts state few features and a prompt that requires a positive sign for many of
#'     them would exclude most eligible studies. The protocol's rule for too little
#'     information is stated once, and the prompt ends with the evidence to classify by,
#'     not with more rules. The prompt has no headings or lists, because [tabscreen_gpt()]
#'     removes line breaks, and it does not describe an answer format, because the decision
#'     is collected through a function call.
#'   \item **Revise**: the AI tests the draft on seven imagined abstracts (a clear fit, a
#'     clear exclusion, an eligible study with a thin abstract that must be retained, one
#'     that says too little about a defining criterion, one silent on an often omitted
#'     detail, one that shows a criterion is not met, and a look-alike), checks the draft
#'     against the protocol and a checklist (missing or invented criteria, contradictions,
#'     concrete terms, distinctions, what silence means, form, repetition) and rewrites it.
#' }
#' Each request is sent with retry, rate limiting and error handling, and the AI answers
#' through function calls, so every answer has a fixed form.
#'
#' @param protocol Path to the protocol, a `.docx` file (read with `readtext`, which is installed if it is missing), a `.pdf` file
#'   (needs the package `pdftools`; a scanned PDF without text cannot be read) or a `.txt` file.
#' @param engine The provider. Only `"gpt"` (OpenAI) is available so far.
#' @param model Character string with the name of the model. Default = `"gpt-6-luna"`. Models
#'   in the package's price list can be used, or set `custom_model = TRUE` for other models.
#'   gpt-4 and gpt-3.5 models cannot be used.
#' @param verbosity Length of the AI's answers, `"low"`, `"medium"` or `"high"`. Default is
#'   `"medium"`, because a low verbosity can shorten the prompt. Only for gpt-5 and newer.
#' @inheritParams tabscreen_gpt
#' @param progress Logical. If `TRUE` (default), a message is shown for each of the three steps.
#' @param messages Logical. If `TRUE` (default), the approximate price is shown before the
#'   requests are sent.
#'
#' @details The protocol is sent to the AI company's API. The approximate price is calculated
#'   before the requests are sent, and the price of the requests is returned afterwards.
#'   A protocol longer than about 100,000 tokens is refused.
#'
#'   The prompt is a draft that you should read and edit. Test it on a test set, for example
#'   in [run_screening_app()], before you use it for all records.
#'
#' @return An object of class `'gpt_prompt'`, a list with
#' \item{prompt}{the final prompt, which can be used as the `prompt` argument of [tabscreen_gpt()].}
#' \item{criteria}{the criteria extracted from the protocol (a list).}
#' \item{unclear_points}{what the AI found vague, missing or contradictory in the protocol.}
#' \item{self_test}{the AI's test of its draft on imagined abstracts: the decision the draft gave for each and what was changed.}
#' \item{problems_found}{the problems the AI found in its draft and fixed.}
#' \item{draft_prompt}{the prompt before it was checked.}
#' \item{request_data}{one row for each of the three requests, with tokens, time and date.}
#' \item{price_dollar}{the total price (in USD) of the three requests, calculated from the tokens the API reported (the reasoning tokens are included), in the same way as the price of a screening. `NA` if the model is not in the price list.}
#' \item{price_data}{the price data: the model, the prompt and completion tokens, and the input, output and total price in USD.}
#' \item{input_tokens, output_tokens}{the tokens used in all three requests.}
#'
#' @export
#'
#' @examples
#' \dontrun{
#' set_api_key()
#'
#' res <- build_prompt("protocol.docx")
#' res
#'
#' # Use the prompt for screening
#' tabscreen_gpt(data = my_data, prompt = res$prompt, studyid = studyid,
#'               title = title, abstract = abstract)
#' }
build_prompt <- function(
  protocol,
  engine = "gpt",
  api_url = "https://api.openai.com/v1/responses",
  model = "gpt-6-luna",
  time_info = TRUE,
  token_info = TRUE,
  api_key = get_api_key(),
  max_tries = 16,
  max_seconds = NULL,
  is_transient = gpt_is_transient,
  backoff = NULL,
  after = NULL,
  rpm = 10000,
  progress = TRUE,
  messages = TRUE,
  custom_model = FALSE,
  reasoning_effort = "medium",
  verbosity = "medium",
  ...
) {

  #......................................
  # Start up - Generic stop messages ----
  #......................................

  if (!identical(engine, "gpt")) {
    stop("Only engine = \"gpt\" (OpenAI) is available so far.", call. = FALSE)
  }

  if (!is.character(model) || length(model) != 1 || is.na(model)) {
    stop("`model` must be one model name.", call. = FALSE)
  }
  if (stringr::str_detect(model, "^gpt-(4|3\\.5)")) {
    stop("gpt-4 and gpt-3.5 models are deprecated and can no longer be used. Use a gpt-5 model or newer.")
  }
  if (!custom_model && !model %in% model_prizes$model) {
    stop("Unknown gpt model used - check model name or set `custom_model = TRUE` if you are using a fine-tuned or newer model not included in the package as default!")
  }
  if (!is.numeric(rpm) || length(rpm) != 1 || is.na(rpm) || rpm <= 0) {
    stop("`rpm` must be one positive number.", call. = FALSE)
  }

  # Reasoning settings apply to gpt-5 and newer only
  if (stringr::str_detect(model, "^gpt-[5-9]")) {
    if (!reasoning_effort %in% c("low", "medium", "high")) {
      stop("reasoning_effort must be one of 'low','medium','high'.")
    }
    if (!verbosity %in% c("low", "medium", "high")) {
      stop("verbosity must be one of 'low','medium','high'.")
    }
  } else {
    reasoning_effort <- NULL
    verbosity <- NULL
  }

  protocol_text <- .read_protocol(protocol)
  if (nchar(protocol_text) > .max_protocol_chars) {
    stop(
      "The protocol is too long (", format(nchar(protocol_text), big.mark = ","),
      " characters). The limit is about ", format(.max_protocol_chars, big.mark = ","), ".",
      call. = FALSE
    )
  }

  #.......................
  # Startup messages ----
  #.......................

  app_price <- if (custom_model) NA_real_ else .approximate_prompt_price(protocol_text, model, reasoning_effort)

  if (messages) {
    if (is.na(app_price)) {
      message("* Cannot approximate the price since a non-standard model is used.")
    } else {
      message(paste0("* The approximate price of building the prompt will be around $", signif(app_price, 2), "."))
      message("* Be aware that the price approximation is rough. The actual price may deviate from it.")
    }
    message("* The protocol is sent to the API of the AI company.")
  }

  #...................................................
  # RUNNING THE THREE REQUESTS - the heart of the function ----
  #...................................................

  body_args <- list(
    model = model, reasoning_effort = reasoning_effort, verbosity = verbosity,
    extra = list(...)
  )
  send_args <- list(
    RPM = rpm, key = api_key, max_t = max_tries, max_s = max_seconds,
    is_trans = is_transient, back = backoff, aft = after, endpoint_url = api_url
  )
  say <- function(text) if (progress) message(text)

  # 1. Extract the criteria
  say("* Step 1 of 3: reading the protocol and extracting the criteria...")
  extract <- .protocol_step(
    "extract",
    .protocol_messages(.instruction_extract(), .protocol_in_tags(protocol_text)),
    .tool_extract(), body_args, send_args
  )
  criteria <- extract$answer
  criteria_text <- .criteria_text(criteria)

  # 2. Write the first prompt
  say("* Step 2 of 3: writing the prompt...")
  draft <- .protocol_step(
    "draft",
    .protocol_messages(
      .instruction_draft(),
      paste0(
        .protocol_in_tags(protocol_text), "\n\n",
        "<extracted_criteria>\n", criteria_text, "\n</extracted_criteria>\n\n",
        "<unclear_points>\n",
        if (length(criteria$unclear_points) == 0) "None" else paste0("- ", unlist(criteria$unclear_points), collapse = "\n"),
        "\n</unclear_points>"
      )
    ),
    .tool_draft(), body_args, send_args
  )
  draft_prompt <- .plain_paragraphs(draft$answer$prompt)

  # 3. Check and improve it
  say("* Step 3 of 3: checking and improving the prompt...")
  revise <- .protocol_step(
    "revise",
    .protocol_messages(
      .instruction_revise(),
      paste0(
        .protocol_in_tags(protocol_text), "\n\n",
        "<extracted_criteria>\n", criteria_text, "\n</extracted_criteria>\n\n",
        "<draft>\n", draft_prompt, "\n</draft>"
      )
    ),
    .tool_revise(), body_args, send_args
  )
  final_prompt <- .plain_paragraphs(revise$answer$final_prompt)
  if (!nzchar(final_prompt)) final_prompt <- draft_prompt

  #.......................
  # The result ----
  #.......................

  steps <- list(extract = extract, draft = draft, revise = revise)

  request_data <- tibble::tibble(
    step = names(steps),
    model = model,
    submodel = vapply(steps, function(s) s$submodel, character(1), USE.NAMES = FALSE),
    prompt_tokens = vapply(steps, function(s) as.numeric(s$prompt_tokens), numeric(1), USE.NAMES = FALSE),
    completion_tokens = vapply(steps, function(s) as.numeric(s$completion_tokens), numeric(1), USE.NAMES = FALSE),
    run_time = vapply(steps, function(s) s$run_time, numeric(1), USE.NAMES = FALSE),
    run_date = vapply(steps, function(s) s$run_date, character(1), USE.NAMES = FALSE)
  )
  if (!time_info) request_data <- request_data |> dplyr::select(-run_time)
  if (!token_info) request_data <- request_data |> dplyr::select(-c(prompt_tokens, completion_tokens))

  # The total price, from the tokens the API reported (the reasoning tokens are part of the output tokens).
  # It is calculated with the same function as the price of a screening.
  input_tokens <- vapply(steps, function(s) as.numeric(s$prompt_tokens), numeric(1), USE.NAMES = FALSE)
  output_tokens <- vapply(steps, function(s) as.numeric(s$completion_tokens), numeric(1), USE.NAMES = FALSE)
  price_data <- NULL
  price_dollar <- NA_real_
  if (!custom_model && model %in% model_prizes$model && !all(is.na(input_tokens)) && !all(is.na(output_tokens))) {
    price_data <-
      tibble::tibble(
        promptid = 1L, model = model, iterations = 1L,
        prompt_tokens = input_tokens, completion_tokens = output_tokens
      ) |>
      structure(class = c("gpt_tbl", "tbl_df", "tbl", "data.frame")) |>
      .price_gpt()
    price_dollar <- sum(price_data$total_price_dollar, na.rm = TRUE)
  }

  if (messages) message(.price_message(price_dollar, input_tokens, output_tokens))

  text_list <- function(x) as.character(unlist(x))

  structure(
    list(
      prompt = final_prompt,
      criteria = criteria,
      unclear_points = text_list(criteria$unclear_points),
      self_test = text_list(revise$answer$self_test),
      problems_found = text_list(revise$answer$problems_found),
      draft_prompt = draft_prompt,
      request_data = request_data,
      price_dollar = price_dollar,
      price_data = price_data,
      input_tokens = sum(input_tokens, na.rm = TRUE),
      output_tokens = sum(output_tokens, na.rm = TRUE)
    ),
    class = c("gpt_prompt", "list")
  )
}

#' @export
print.gpt_prompt <- function(x, ...) {
  cat("Screening prompt built from the protocol\n")
  cat(strrep("-", 40), "\n", sep = "")
  cat(x$prompt, "\n", sep = "")
  cat(strrep("-", 40), "\n", sep = "")

  if (length(x$unclear_points) > 0) {
    cat("\nUnclear in the protocol:\n")
    cat(paste0("* ", x$unclear_points), sep = "\n")
  }
  if (length(x$self_test) > 0) {
    cat("\nTest of the draft on imagined abstracts:\n")
    cat(paste0("* ", x$self_test), sep = "\n")
  }
  if (length(x$problems_found) > 0) {
    cat("\nFixed after checking the draft:\n")
    cat(paste0("* ", x$problems_found), sep = "\n")
  }
  cat("\n", .price_message(x$price_dollar, x$input_tokens, x$output_tokens), "\n", sep = "")
  cat("\nRead and edit the prompt, and test it on a test set before you use it.\n")
  invisible(x)
}
