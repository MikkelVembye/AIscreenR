# Internal functions for the screening app: comparing prompts, results and export

.decision_label <- function(x, missing = "No answer") {
  out <- ifelse(x == 1, "Include", "Exclude")
  out[is.na(x)] <- missing
  out
}

# The screened records of a stage with the AI decision. With more than one
# repetition, a record is included if any of them includes it. The confidence is
# the mean of the repetitions, and NA if it was not asked for.
.stage_results <- function(project, stage, run_id) {
  answers <- .stage_answers(project, stage, run_id)
  ids <- intersect(.stage_ids(project, stage), answers$studyid)

  res <- project$records[ids, ]
  res$ai <- as.integer(ids %in% answers$studyid[answers$decision_binary %in% 1])
  known <- answers[!is.na(answers$confidence), ]
  res$confidence <- as.numeric(tapply(known$confidence, factor(known$studyid, levels = ids), mean))
  res
}

# screen_analyzer() on the records with a human decision. NULL if there are none.
.screening_performance <- function(project, stage, run_id) {
  res <- .stage_results(project, stage, run_id)
  res <- res[!is.na(res$human), ]
  if (nrow(res) == 0) return(NULL)
  run <- .get_run(project, run_id)

  # The same form as the answer data of tabscreen_gpt()
  data <- tibble::new_tibble(
    tibble::tibble(
      studyid = res$studyid, promptid = run$run_id, model = run$model, iterations = run$reps,
      decision_binary = res$ai, human_code = res$human
    ),
    class = "gpt_tbl"
  )
  screen_analyzer(data, key_result = FALSE)
}

#.........................................
# solve_or_guess() ----
#.........................................

# The decisions of both reviewers and the AI. NULL if no record has all three.
.analysis_data <- function(project, stage, run_id) {
  res <- .stage_results(project, stage, run_id)
  res <- res[.has_both_reviewers(res), ]
  if (nrow(res) == 0) return(NULL)
  data <- res[, c("studyid", "human1", "human2", "ai")]
  rownames(data) <- NULL
  data
}

.analysis_key <- function(stage, run_id) paste(stage, run_id)

# The saved result, or NULL if there is none or the decisions have changed since
.analysis_result <- function(project, stage, run_id) {
  saved <- project$analysis[[.analysis_key(stage, run_id)]]
  if (is.null(saved) || !identical(saved$data, .analysis_data(project, stage, run_id))) {
    return(NULL)
  }
  saved$summary
}

# solve_or_guess() is slow, so it runs in the background. `data` is a named list
# with one table of decisions per analysis. A failed analysis gives its message.
.start_analysis <- function(data, B) {
  future::future(
    lapply(data, function(decisions) {
      tryCatch(
        AIscreenR::solve_or_guess(
          decisions, system_rater_id = "ai", reference_raters = c("human1", "human2"),
          item_id = "studyid", B = B, progress = FALSE
        )[c("solving_probabilities", "kappa_ratios", "pairwise_kappa", "B")],
        error = function(e) conditionMessage(e)
      )
    }),
    globals = list(data = data, B = B),
    packages = "AIscreenR",
    seed = TRUE
  )
}

.format_interval <- function(estimate, lower, upper) {
  sprintf("%.2f (%.2f to %.2f)", estimate, lower, upper)
}

# The AI's solving probability and its ratio to each reviewer, as text
.analysis_columns <- function(summary) {
  out <- c(ai_solving = "", vs_human1 = "", vs_human2 = "")
  if (!is.list(summary)) return(out)

  p <- summary$solving_probabilities
  p <- p[p$rater_id == "ai", ]
  out[["ai_solving"]] <- .format_interval(p$p_hat, p$ci_lower, p$ci_upper)
  ratios <- summary$kappa_ratios
  for (rater in .screening_raters) {
    row <- ratios[ratios$comparison == paste("ai /", rater), ]
    out[[paste0("vs_", rater)]] <- .format_interval(row$ratio_hat, row$ci_lower, row$ci_upper)
  }
  out
}

# One row per prompt with answers, for comparing prompts
.comparison_table <- function(project, stage, run_ids = project$runs$run_id) {
  rows <- lapply(run_ids, function(run_id) {
    performance <- .screening_performance(project, stage, run_id)
    if (is.null(performance)) return(NULL)
    run <- .get_run(project, run_id)
    answered <- nrow(.stage_results(project, stage, run_id))

    data.frame(
      prompt = paste("Prompt", run_id),
      model = run$model,
      reps = run$reps,
      settings = .settings_label(run),
      answered = paste(answered, "of", length(.stage_ids(project, stage))),
      recall = performance$recall,
      specificity = performance$specificity,
      agreement = performance$p_agreement,
      missed = as.integer(performance$human_in_gpt_ex),
      extra = as.integer(performance$human_ex_gpt_in),
      as.list(.analysis_columns(.analysis_result(project, stage, run_id)))
    )
  })
  do.call(rbind, rows)
}

#.........................................
# Disagreements and report() ----
#.........................................

# Records where the AI differs from the final human decision
.disagreements <- function(project, stage, run_id) {
  res <- .stage_results(project, stage, run_id)
  res <- res[which(res$human != res$ai), ]

  reasons <- project$reasons[project$reasons$stage == stage & project$reasons$run_id == run_id, ]
  res$reason <- reasons$reason[match(res$studyid, reasons$studyid)]
  res$reason[is.na(res$reason)] <- ""
  res
}

# One column of the original references for the records `ids`
.refs_column <- function(project, ids, column) {
  vapply(ids, function(i) {
    r <- project$records[i, ]
    value <- project$refs[[r$source]][[column]]
    if (is.null(value)) NA_character_ else as.character(value[r$row])
  }, character(1))
}

# The disagreements in the form report() uses
.report_data <- function(project, stage, run_id) {
  rows <- .disagreements(project, stage, run_id)
  data <- data.frame(
    studyid = rows$studyid,
    title = rows$title,
    abstract = rows$abstract,
    human_code = rows$human,
    final_decision_gpt_num = rows$ai,
    # The AI's reason if it was asked for, otherwise its decision in words
    decision_gpt = ifelse(nzchar(rows$reason), rows$reason, .decision_label(rows$ai))
  )

  # Extra information that report() shows when it is there
  if (any(!is.na(rows$confidence))) data$confidence <- rows$confidence
  for (column in c("author", "year", "journal")) {
    value <- .refs_column(project, rows$studyid, column)
    if (!all(is.na(value))) data[[column]] <- value
  }
  answers <- .stage_answers(project, stage, run_id)
  answers <- answers[match(rows$studyid, answers$studyid), ]
  for (column in c("model", "submodel", "run_date")) data[[column]] <- answers[[column]]
  data
}

.quarto_available <- function() {
  requireNamespace("quarto", quietly = TRUE) && !is.null(quarto::quarto_path())
}

# Write the report as one file, "html" or "docx"
.write_screening_report <- function(data, file, format) {
  folder <- tempfile("screening_report")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)

  confidence <- if ("confidence" %in% names(data)) list(gpt_confidence = quote(confidence))
  out <- suppressMessages(rlang::inject(report(
    data = data,
    studyid = studyid,
    title = title,
    abstract = abstract,
    gpt_answer = decision_gpt,
    human_code = human_code,
    final_decision_gpt_num = final_decision_gpt_num,
    file = "AI_disagreements",
    format = format,
    document_title = "AI screening disagreements",
    directory = folder,
    open = FALSE,
    !!!confidence
  )))

  # report() puts the styles of an HTML file in a separate folder. Render again
  # with everything inside the file, so one file can be downloaded.
  if (format == "html") {
    quarto::quarto_render(
      file.path(folder, "AI_disagreements.qmd"), output_format = "html",
      metadata = list("embed-resources" = TRUE), quiet = TRUE
    )
  }

  if (!file.copy(out, file, overwrite = TRUE)) stop("Could not create the report.", call. = FALSE)
}

#.........................................
# Export ----
#.........................................

# Study IDs that the AI includes in the full screening
.relevant_ids <- function(project) {
  if (is.null(project$chosen)) return(integer(0))
  res <- .stage_results(project, "full", project$chosen$run_id)
  res$studyid[res$ai == 1]
}

# Excel cannot hold more than 32,767 characters in a cell
.fit_excel_cells <- function(data) {
  data <- as.data.frame(data)
  text <- vapply(data, is.character, logical(1))
  data[text] <- lapply(data[text], substr, 1, 32767)
  data
}

# One sheet of results: every request of the `stages` joined with its record, so
# each row holds the study, the human decisions and what the AI answered. With
# `all_records`, records without an AI answer (e.g. no abstract) are added too.
.screening_sheet <- function(project, stages, all_records = FALSE, with_prompt = FALSE) {
  a <- project$answers[project$answers$stage %in% stages, ]
  a <- a[order(a$stage, a$run_id, a$studyid, a$n), ]
  r <- project$records
  rows <- match(a$studyid, r$studyid)
  run_key <- paste(a$stage, a$run_id)
  runs <- project$runs[match(a$run_id, project$runs$run_id), ]

  # The decision over all repetitions, and the reasons if they were asked for
  final <- rep(NA_integer_, nrow(a))
  for (key in unique(run_key)) {
    first <- match(key, run_key)
    res <- .stage_results(project, a$stage[first], a$run_id[first])
    in_run <- run_key == key
    final[in_run] <- res$ai[match(a$studyid[in_run], res$studyid)]
  }
  reasons <- project$reasons
  reason <- reasons$reason[match(
    paste(a$stage, a$run_id, a$studyid), paste(reasons$stage, reasons$run_id, reasons$studyid)
  )]

  human <- r$human[rows]
  out <- data.frame(
    studyid = a$studyid,
    id = r$id[rows],
    source = unname(.screening_sources[r$source[rows]]),
    title = r$title[rows],
    abstract = r$abstract[rows],
    human_code = human,
    human1 = r$human1[rows],
    human2 = r$human2[rows],
    set = if (length(stages) > 1) {
      c(test = "Test set", check = "Fresh sample")[a$stage]
    } else {
      rep("Full screening", nrow(a))
    },
    prompt_number = a$run_id,
    ai = unname(vapply(runs$engine, function(e) .screening_engines[[e]]$label, character(1))),
    model = a$model,
    repetition = a$n,
    decision_gpt = a$decision_gpt,
    decision_binary = a$decision_binary,
    final_decision_gpt_num = final,
    agrees_with_human = ifelse(is.na(human) | is.na(final), "", ifelse(human == final, "Yes", "No")),
    confidence = a$confidence,
    reason = reason,
    prompt_tokens = a$prompt_tokens,
    completion_tokens = a$completion_tokens,
    date = a$run_date
  )
  if (with_prompt) out$prompt <- runs$prompt

  if (all_records) {
    rest <- r[!r$studyid %in% a$studyid, ]
    out <- dplyr::bind_rows(out, data.frame(
      studyid = rest$studyid, id = rest$id, source = unname(.screening_sources[rest$source]),
      title = rest$title, abstract = rest$abstract,
      human_code = rest$human,
      human1 = rest$human1,
      human2 = rest$human2
    ))
    out <- out[order(out$studyid, out$repetition), ]
  }
  rownames(out) <- NULL
  out
}

# Excel file with two sheets
#   Full screening: every record with the AI results of the full screening
#   Test set:       the same for the test set and the fresh sample, for every prompt tried
.write_screening_xlsx <- function(project, file) {
  writexl::write_xlsx(
    lapply(
      list(
        "Full screening" = .screening_sheet(project, "full", all_records = TRUE),
        "Test set" = .screening_sheet(project, c("test", "check"), with_prompt = TRUE)
      ),
      .fit_excel_cells
    ),
    file
  )
}


# Data from an .rds file can have columns that are not RIS fields, such as
# human_code. They are left out, and a reference type is added if there is none.
.ris_fields <- function(data) {
  fields <- names(.get_reverse_ris_tag_map())
  keep <- names(data) %in% fields | sub("[0-9]+$", "", names(data)) %in% fields
  data <- data[, keep, drop = FALSE]
  if (!"source_type" %in% names(data)) data <- cbind(source_type = rep("GEN", nrow(data)), data)
  data
}

# A RIS file with the original fields of the records `ids`
.write_screening_ris <- function(project, file, ids) {
  records <- project$records[project$records$studyid %in% ids, ]

  # Write each source file in full, and pick the wanted records from it
  lines <- lapply(unique(records$source), function(source) {
    tmp <- tempfile(fileext = ".ris")
    on.exit(unlink(tmp), add = TRUE)
    refs <- project$refs[[source]]
    # References read from a RIS file remember their original tags
    if (is.null(attr(refs, "ris_tag_used"))) refs <- .ris_fields(refs)
    utils::capture.output(save_dataframe_to_ris(refs, tmp))
    all_lines <- readLines(tmp, encoding = "UTF-8")

    ends <- which(all_lines == "ER  - ")
    if (length(ends) != nrow(project$refs[[source]])) {
      stop("Could not create the RIS file.", call. = FALSE)
    }
    starts <- c(1L, utils::head(ends, -1) + 1L)
    unlist(lapply(records$row[records$source == source], function(i) {
      block <- all_lines[starts[i]:ends[i]]
      c(block[nzchar(block)], "")
    }))
  })

  writeLines(enc2utf8(as.character(unlist(lines))), file, useBytes = TRUE)
}
