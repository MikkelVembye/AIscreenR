###############################################################
# Helpers for Ollama's native chat API
###############################################################

.ollama_schema_arrays <- function(schema) {
  if (!is.list(schema)) {
    return(schema)
  }
  for (key in names(schema)) {
    if (key %in% c("required", "enum") && is.atomic(schema[[key]])) {
      schema[[key]] <- as.list(schema[[key]])
    } else if (is.list(schema[[key]])) {
      schema[[key]] <- .ollama_schema_arrays(schema[[key]])
    }
  }
  schema
}

.ollama_engine <- function(
  body,
  time_inf,
  max_t,
  max_s,
  back,
  aft,
  endpoint_url,
  response_format = "tools"
) {
  functions <- lapply(body$tools, function(tool) {
    if (!is.null(tool[["function"]])) tool[["function"]] else tool
  })
  expected_fn <- NULL
  if (is.list(body$tool_choice)) {
    expected_fn <- body$tool_choice$`function`$name
    if (is.null(expected_fn)) expected_fn <- body$tool_choice$name
  } else if (
    is.character(body$tool_choice) &&
      !body$tool_choice %in% c("auto", "required")
  ) {
    expected_fn <- body$tool_choice
  }
  selected_fn <- if (length(functions)) functions[[1]] else NULL
  if (is.null(expected_fn)) {
    expected_fn <- selected_fn$name
  } else {
    matched <- which(vapply(
      functions,
      \(fn) identical(fn$name, expected_fn),
      logical(1)
    ))
    if (length(matched)) selected_fn <- functions[[matched[[1]]]]
  }
  schema <- selected_fn$parameters
  if (is.null(schema)) {
    schema <- body$format
  }
  schema <- .ollama_schema_arrays(schema)
  decision_props <- if (is.list(schema)) schema$properties else NULL
  detailed <- "detailed_description" %in%
    names(decision_props) ||
    (length(expected_fn) == 1L &&
      expected_fn %in% c("inclusion_decision", "inclusion_decision_binary"))
  detail_desc_default <- if (detailed) NA_character_ else NULL
  conf <- "confidence" %in% names(decision_props)
  conf_val <- NA_real_
  allowed_decisions <- c("1", "0", "1.1")
  tool_enum <- decision_props[["decision_gpt"]][["enum"]]
  if (is.null(tool_enum)) {
    tool_enum <- decision_props[["decision"]][["enum"]]
  }
  if (length(tool_enum)) {
    allowed_decisions <- as.character(unlist(tool_enum, use.names = FALSE))
  }

  # Function to validate the decision value returned from the model
  validate_decision <- function(x) {
    if (is.null(x) || length(x) == 0) {
      return("Error: Tool call was missing decision value.")
    }
    if (length(x) != 1L || is.list(x) || is.na(x)) {
      return("Error: Model returned a non-scalar or missing decision value.")
    }
    decision <- trimws(as.character(x[[1]]))
    if (!nzchar(decision)) {
      return("Error: Tool call returned an empty decision value.")
    }
    if (decision %in% allowed_decisions) {
      return(decision)
    }

    # Some Ollama models return a numeric-looking decision (e.g. "1.0", "0.0")
    # instead of the exact canonical string. Normalize by value so these are
    # still recognized rather than rejected as an invalid decision.
    decision_num <- suppressWarnings(as.numeric(decision))
    if (!is.na(decision_num)) {
      allowed_num <- suppressWarnings(as.numeric(allowed_decisions))
      match_idx <- which(!is.na(allowed_num) & allowed_num == decision_num)
      if (length(match_idx) > 0) {
        return(allowed_decisions[match_idx[1]])
      }
    }

    paste0(
      "Error: Tool call returned invalid decision '",
      substr(decision, 1, 80),
      "'. Allowed values are: ",
      paste(allowed_decisions, collapse = ", "),
      "."
    )
  }

  if (max_t == 0) {
    max_t <- NULL
  }

  start_time <- proc.time()[["elapsed"]]

  headers <- list(
    content_type = "application/json",
    accept = "application/json",
    user_agent = "AIscreenR"
  )

  # Keep tool_choice as parser metadata, not an unsupported native API field.
  wire_body <- body
  wire_body$tool_choice <- NULL
  wire_body$stream <- FALSE
  wire_body$tools <- lapply(wire_body$tools, function(tool) {
    if (!is.null(tool[["function"]])) {
      tool[["function"]]$parameters <- .ollama_schema_arrays(
        tool[["function"]]$parameters
      )
    } else {
      tool$parameters <- .ollama_schema_arrays(tool$parameters)
    }
    tool
  })
  if (!length(wire_body$tools)) {
    wire_body$tools <- NULL
  }

  schema_body <- function(x) {
    x$tools <- NULL
    x$format <- schema
    # Replace the tool-only guard; it contradicts structured JSON output.
    if (
      length(x$messages) &&
        identical(x$messages[[1]]$role, "system") &&
        startsWith(x$messages[[1]]$content, "You are a function-calling agent.")
    ) {
      x$messages <- x$messages[-1]
    }
    x$messages <- c(
      list(list(
        role = "system",
        content = paste0(
          "Evaluate the study using the user's screening criteria. ",
          "Return only a JSON object matching this schema: ",
          jsonlite::toJSON(schema, auto_unbox = TRUE)
        )
      )),
      x$messages
    )
    x
  }
  if (identical(response_format, "json_schema")) {
    if (!is.list(schema)) {
      stop("JSON-schema output requires a tool parameter schema.")
    }
    wire_body <- schema_body(wire_body)
  }

  perform <- function(request_body) {
    httr2::request(endpoint_url) |>
      httr2::req_method("POST") |>
      httr2::req_headers(!!!headers) |>
      httr2::req_body_json(request_body) |>
      httr2::req_retry(
        max_tries = max_t,
        max_seconds = max_s,
        backoff = back,
        after = aft
      ) |>
      httr2::req_user_agent(
        "AIscreenR (http://mikkelvembye.github.io/AIscreenR/)"
      ) |>
      httr2::req_perform() |>
      httr2::resp_body_json()
  }
  parse_content <- function(resp) {
    content <- resp$message$content
    if (!is.character(content) || length(content) != 1L || is.na(content)) {
      return(NULL)
    }
    parsed <- tryCatch(
      jsonlite::fromJSON(content, simplifyVector = FALSE),
      error = function(e) NULL
    )
    if (!is.list(parsed) || is.null(names(parsed))) {
      return(NULL)
    }
    parsed
  }

  resp <- perform(wire_body)
  content_args <- parse_content(resp)
  # A missing tool call is not an HTTP failure. Retry once using constrained
  # JSON, without adding the failed assistant reply to the screening prompt.
  is_cloud <- grepl(
    "(^https?://([^/]+\\.)?ollama\\.com([/:]|$))",
    endpoint_url
  ) ||
    grepl(":cloud$|-cloud$", body$model)
  if (
    identical(response_format, "auto") &&
      !is_cloud &&
      length(resp$message$tool_calls) == 0L &&
      is.null(content_args) &&
      is.list(schema)
  ) {
    resp <- perform(schema_body(wire_body))
    content_args <- parse_content(resp)
  }
  decision_val <- NA_character_
  detailed_desc_val <- detail_desc_default
  tc <- NULL

  # Extract tool calls from the response for validation and parsing
  if (!is.null(resp$message) && !is.null(resp$message$tool_calls)) {
    tc <- resp$message$tool_calls
  }
  if (length(tc) == 0L) {
    tc <- NULL
  }
  if (is.null(tc) && !is.null(content_args)) {
    tc <- list(list(
      `function` = list(name = expected_fn, arguments = content_args)
    ))
  }

  # Validate that a tool call is present in the response
  if (!is.null(tc)) {
    call <- if (is.list(tc) && !is.null(tc[[1]])) tc[[1]] else tc
    fn_obj <- call[["function"]]
    if (!is.null(fn_obj)) {
      # Validate that the function called by the model matches the expected function name if available
      actual_fn <- fn_obj[["name"]]
      if (
        !is.null(expected_fn) &&
          !is.null(actual_fn) &&
          !identical(actual_fn, expected_fn)
      ) {
        decision_val <- paste0(
          "Error: Received wrong function call '",
          actual_fn,
          "'. Expected '",
          expected_fn,
          "'."
        )
      } else {
        # If function name is as expected or no expected function name is defined, proceed to parse arguments
        args_raw <- fn_obj[["arguments"]]
        func_args <- NULL
        # Attempt to parse arguments as list or JSON, and extract the decision value
        if (is.list(args_raw)) {
          func_args <- args_raw

          # If arguments are provided as a character string, attempt to parse as JSON
        } else if (is.character(args_raw)) {
          parsed <- try(
            jsonlite::fromJSON(args_raw, simplifyVector = FALSE),
            silent = TRUE
          )
          # If parsing is successful and results in a list, use that as function arguments
          if (!inherits(parsed, "try-error") && is.list(parsed)) {
            func_args <- parsed
          }
        }

        # Extract the decision value from the function arguments using multiple possible keys, and validate the decision value
        if (!is.null(func_args)) {
          decision_candidate <- if (!is.null(func_args[["decision_gpt"]])) {
            func_args[["decision_gpt"]]
          } else if (!is.null(func_args[["decision"]])) {
            func_args[["decision"]]
          } else {
            NULL
          }
          decision_val <- validate_decision(decision_candidate)

          if (conf && !is.null(func_args[["confidence"]])) {
            value <- func_args[["confidence"]]
            if (is.atomic(value) && length(value) == 1L) {
              value <- suppressWarnings(as.numeric(value))
              if (is.finite(value) && value >= 0 && value <= 100) {
                conf_val <- value
              }
            }
          }

          # If detailed description is expected, attempt to extract it from multiple possible keys
          if (detailed) {
            if (!is.null(func_args$detailed_description)) {
              detailed_desc_val <- paste(
                as.character(func_args$detailed_description),
                collapse = " "
              )
            } else if (!is.null(func_args$description)) {
              detailed_desc_val <- paste(
                as.character(func_args$description),
                collapse = " "
              )
            } else if (!is.null(func_args$reasoning)) {
              detailed_desc_val <- paste(
                as.character(func_args$reasoning),
                collapse = " "
              )
            } else if (!is.null(func_args$explanation)) {
              detailed_desc_val <- paste(
                as.character(func_args$explanation),
                collapse = " "
              )
            } else {
              detailed_desc_val <- NA_character_
            }
          }
        } else {
          decision_val <- paste0(
            "Error: Failed to parse tool call arguments. JSON: ",
            substr(as.character(args_raw), 1, 100)
          )
        }
      }
    } else {
      decision_val <- "Error: Missing function object in tool_call response."
    }
  } else {
    decision_val <- paste0(
      "Error: Model did not return a function call (tool_calls missing) or a valid JSON object. ",
      if (identical(resp$done_reason, "length")) {
        "Output was truncated; increase options$num_predict. "
      } else {
        ""
      },
      "Try response_format = 'json_schema' for a local model, check the model's capabilities, ",
      "and ensure sufficient context and output tokens."
    )
  }

  # Map decision values to binary numeric valueS
  decision_bin_val <- dplyr::case_when(
    decision_val %in% c("1", "1.1") ~ 1,
    decision_val == "0" ~ 0,
    TRUE ~ NA_real_
  )

  # Compile results into a tibble, including the decision value, binary mapping, and detailed description if applicable
  res_list <- list(
    decision_gpt = decision_val,
    decision_binary = decision_bin_val
  )
  if (detailed) {
    res_list$detailed_description <- detailed_desc_val
  }
  if (conf) {
    res_list$confidence <- conf_val
  }
  res <- tibble::as_tibble(res_list) |>
    dplyr::relocate(
      tidyselect::any_of("detailed_description"),
      .after = tidyselect::all_of("decision_binary")
    ) |>
    dplyr::relocate(
      tidyselect::any_of("confidence"),
      .after = tidyselect::all_of("decision_binary")
    )

  run_time_val <- round(proc.time()[["elapsed"]] - start_time, 1)
  if (time_inf) {
    res <- res |> dplyr::mutate(run_time = run_time_val)
  }
  if (!time_inf) {
    res <- res |> dplyr::select(-tidyselect::any_of("run_time"))
  }
  return(res)
}

################################################################
# Function to send repeated requests to ollama's API models
################################################################

.rep_ollama_engine <- function(
  question,
  model_gpt,
  topp,
  iterations,
  role_gpt,
  tool,
  t_choice,
  ctx_length = NULL,
  seeds,
  time_inf,
  max_t,
  max_s,
  back,
  aft,
  system_guard_msg = NULL,
  endpoint_url,
  response_format = "auto",
  ...
) {
  selected_tool <- if (length(tool)) tool[[1]] else NULL
  selected_name <- if (is.list(t_choice)) {
    if (!is.null(t_choice$`function`)) {
      t_choice$`function`$name
    } else {
      t_choice$name
    }
  } else {
    t_choice
  }
  for (candidate in tool) {
    fn <- if (!is.null(candidate[["function"]])) {
      candidate[["function"]]
    } else {
      candidate
    }
    if (identical(fn$name, selected_name)) selected_tool <- candidate
  }
  selected_fn <- if (!is.null(selected_tool[["function"]])) {
    selected_tool[["function"]]
  } else {
    selected_tool
  }
  properties <- selected_fn$parameters$properties
  detailed_for_wrapper <- "detailed_description" %in% names(properties)
  if (!detailed_for_wrapper && is.list(t_choice)) {
    if (
      !is.null(t_choice$name) &&
        t_choice$name %in% c("inclusion_decision", "inclusion_decision_binary")
    ) {
      detailed_for_wrapper <- TRUE
    }
    if (
      !is.null(t_choice$type) &&
        identical(t_choice$type, "function") &&
        !is.null(t_choice$`function`) &&
        t_choice$`function`$name %in%
          c("inclusion_decision", "inclusion_decision_binary")
    ) {
      detailed_for_wrapper <- TRUE
    }
  }

  t_info_wrapper <- if (time_inf) NA_real_ else NULL

  conf_for_wrapper <- "confidence" %in% names(properties)

  create_error_df <- function(is_detailed, error = NULL) {
    error_list <- list(
      decision_gpt = paste0(
        "Error: Request failed at endpoint '",
        endpoint_url,
        "'. Check that Ollama is running and api_url points to '/api/chat' ",
        "(e.g., 'http://127.0.0.1:11434/api/chat').",
        if (!is.null(error)) paste0(" Cause: ", conditionMessage(error)) else ""
      ),
      decision_binary = NA_real_
    )
    if (is_detailed) {
      error_list$detailed_description <- NA_character_
    }
    if (conf_for_wrapper) {
      error_list$confidence <- NA_real_
    }
    if (time_inf) {
      error_list$run_time <- t_info_wrapper
    }
    df <- tibble::as_tibble(error_list)
    if (is_detailed && !"detailed_description" %in% names(df)) {
      df$detailed_description <- NA_character_
    }
    if (is_detailed) {
      df <- df |>
        dplyr::relocate(
          tidyselect::any_of("detailed_description"),
          .after = tidyselect::all_of("decision_binary")
        )
    }
    if (conf_for_wrapper) {
      df <- df |>
        dplyr::relocate(
          tidyselect::any_of("confidence"),
          .after = tidyselect::all_of("decision_binary")
        )
    }
    if (!time_inf) {
      df <- df |> dplyr::select(-tidyselect::any_of("run_time"))
    }
    df
  }
  safe_ollama_engine <- function(...) {
    tryCatch(.ollama_engine(...), error = function(e) {
      create_error_df(detailed_for_wrapper, e)
    })
  }

  messages <- if (!is.null(system_guard_msg)) {
    list(
      list(role = "system", content = system_guard_msg),
      list(role = role_gpt, content = question)
    )
  } else {
    list(list(role = role_gpt, content = question))
  }

  api_body <- list(
    model = model_gpt,
    messages = messages,
    options = list(top_p = topp),
    stream = FALSE
  )
  if (!is.null(tool)) {
    api_body$tools <- tool
  }
  if (
    is.null(t_choice) ||
      (is.character(t_choice) && identical(t_choice, "required"))
  ) {
    fn_name <- tryCatch(tool[[1]][["function"]][["name"]], error = function(e) {
      NULL
    })
    if (!is.null(fn_name)) {
      api_body$tool_choice <- list(
        type = "function",
        "function" = list(name = fn_name)
      )
    }
  } else if (is.character(t_choice) && !identical(t_choice, "auto")) {
    api_body$tool_choice <- list(
      type = "function",
      "function" = list(name = t_choice)
    )
  } else {
    api_body$tool_choice <- t_choice
  }

  additional_args <- list(...)
  # Accept familiar sampling arguments through ... but send them where the
  # native Ollama API expects them. Explicit options take precedence.
  option_names <- c(
    "temperature",
    "top_k",
    "min_p",
    "seed",
    "num_predict",
    "num_ctx",
    "repeat_penalty",
    "repeat_last_n",
    "stop",
    "mirostat",
    "mirostat_eta",
    "mirostat_tau"
  )
  sampling <- intersect(names(additional_args), option_names)
  options <- utils::modifyList(api_body$options, additional_args[sampling])
  if (!is.null(additional_args$options)) {
    options <- utils::modifyList(options, additional_args$options)
  }
  additional_args[c(sampling, "options")] <- NULL
  api_body$options <- options
  # top_p labels the screening grid, so it must match the effective value.
  api_body$options$top_p <- topp
  if (is.character(api_body$options$stop)) {
    api_body$options$stop <- as.list(api_body$options$stop)
  }
  if (length(additional_args) > 0) {
    api_body <- utils::modifyList(api_body, additional_args)
  }
  if (!is.null(ctx_length)) {
    if (is.null(api_body$options)) {
      api_body$options <- list()
    }
    api_body$options$num_ctx <- as.integer(ctx_length)
  }
  iter_seq <- if (iterations > 1) 1:iterations else 1
  furrr_seed_opt <- if (is.null(seeds)) TRUE else NULL

  final_res <-
    suppressWarnings(
      furrr::future_map_dfr(
        iter_seq,
        \(i) {
          result <- safe_ollama_engine(
            body = api_body,
            time_inf = time_inf,
            max_t = max_t,
            max_s = max_s,
            back = back,
            aft = aft,
            endpoint_url = endpoint_url,
            response_format = response_format
          )
          result <- dplyr::mutate(result, n = i)
          return(result)
        },
        .options = furrr::furrr_options(seed = furrr_seed_opt)
      )
    )

  final_res
}

################################################################################
# Function used to aggregate responses when repeating the same question is used.
################################################################################

.aggregate_res_ollama <- function(answer_data, incl_cutoff_u, incl_cutoff_l) {
  sum_dat <-
    answer_data |>
    dplyr::summarise(
      # Proportion of inclusion decisions
      incl_p = mean(decision_binary == 1, na.rm = TRUE),

      # Map proportion to final decision
      final_decision_gpt = dplyr::case_when(
        incl_p < incl_cutoff_u & incl_p >= incl_cutoff_l ~ "Check",
        incl_p >= incl_cutoff_u ~ "Include",
        incl_p < incl_cutoff_l ~ "Exclude",
        TRUE ~ NA_character_
      ),

      # Numeric mapping of final decision
      final_decision_gpt_num = dplyr::case_when(
        incl_p < incl_cutoff_u & incl_p >= incl_cutoff_l ~ 1,
        incl_p >= incl_cutoff_u ~ 1,
        incl_p < incl_cutoff_l ~ 0,
        TRUE ~ NA_real_
      ),

      reps = dplyr::n(),

      n_mis_answers = sum(is.na(decision_binary)),

      .by = c(studyid:topp)
    )

  # Average confidence across the repeated answers
  if ("confidence" %in% names(answer_data)) {
    conf_dat_sum <-
      answer_data |>
      dplyr::summarise(
        mean_confidence = mean(confidence, na.rm = TRUE),
        .by = c(studyid:topp)
      )

    sum_dat <-
      dplyr::left_join(
        sum_dat,
        conf_dat_sum,
        by = c("studyid", "promptid", "prompt", "model", "topp")
      ) |>
      suppressMessages() |>
      dplyr::relocate(mean_confidence, .after = final_decision_gpt_num)
  }

  # If detailed description is present, extract the longest answer among those
  if ("detailed_description" %in% names(answer_data)) {
    long_answer_dat_sum <-
      answer_data |>
      dplyr::mutate(
        incl_p = mean(decision_binary == 1, na.rm = TRUE),

        final_decision_gpt_num = dplyr::case_when(
          incl_p < incl_cutoff_u & incl_p >= incl_cutoff_l ~ 1,
          incl_p >= incl_cutoff_u ~ 1,
          incl_p < incl_cutoff_l ~ 0,
          TRUE ~ NA_real_
        ),

        n_words_answer = stringr::str_count(detailed_description, '\\w+'),

        .by = c(studyid:topp)
      ) |>
      # Filter to only those matching the final decision
      dplyr::filter(decision_binary == final_decision_gpt_num) |>
      dplyr::arrange(
        promptid,
        model,
        topp,
        iterations,
        studyid,
        dplyr::desc(n_words_answer)
      ) |>
      dplyr::summarise(
        longest_answer = detailed_description[1],
        .by = c(studyid:topp)
      )

    # Join longest answer back to summary data
    sum_dat <-
      dplyr::left_join(
        sum_dat,
        long_answer_dat_sum,
        by = c("studyid", "promptid", "prompt", "model", "topp")
      ) |>
      suppressMessages() |>
      dplyr::relocate(longest_answer, .after = final_decision_gpt_num)
  }

  sum_dat
}
