# Tests for comparing prompts, results and export in the screening app

# 40 records: 28 excluded (1 to 28) and 12 included (29 to 40), all in the test
# set. The AI includes 11 of the 12 (not record 40) and 1 excluded record (1).
# With 10 repetitions, records 1 and 39 are only included by some of them.
local_screened_project <- function(reps = 10, env = parent.frame()) {
  path <- local_screening_project(28, 12, env = env)
  incl_p <- c(0.7, rep(0, 27), rep(1, 10), 0.2, 0)
  .update_screening_project(path, function(p) {
    p <- .add_reviewer_decisions(p, reviewer_decisions(p, differs = c(2, 3, 30)))
    p$test_ids <- 1:40
    p <- .add_run(p, "Is it relevant?", "gpt-6-luna", reps)
    .add_answers(p, "test", 1, fake_answers(1:40, if (reps == 1) ceiling(incl_p) else incl_p, reps))
  })
  path
}

test_that(".stage_results() includes a record if any repetition includes it", {
  p <- .load_screening_project(local_screened_project())

  res <- .stage_results(p, "test", 1)
  expect_equal(nrow(res), 40)
  expect_equal(res$ai[c(1, 2, 39, 40)], c(1, 0, 1, 0))
  expect_equal(sum(res$ai), 12)
  expect_equal(nrow(.stage_results(p, "full", 1)), 0)

  one <- .load_screening_project(local_screened_project(reps = 1))
  expect_equal(.stage_results(one, "test", 1)$ai, res$ai)
})

test_that(".screening_performance() gives the result of screen_analyzer()", {
  for (reps in c(1, 10)) {
    p <- .load_screening_project(local_screened_project(reps = reps))

    performance <- .screening_performance(p, "test", 1)

    expect_equal(performance$recall, 11 / 12)
    expect_equal(performance$specificity, 27 / 28)
    expect_equal(performance$p_agreement, 38 / 40)
    expect_equal(performance$n_screened, 40)
    expect_equal(performance$reps, reps)
    expect_null(.screening_performance(p, "full", 1))
  }
})

test_that("records not screened by humans are left out of the performance", {
  p <- .load_screening_project(local_screening_project(2, 2, new = 2))
  p <- .add_run(p, "q", "gpt-6-luna", 1)
  p <- .add_answers(p, "full", 1, fake_answers(1:6, c(0, 0, 1, 1, 1, 0), reps = 1))

  expect_equal(.screening_performance(p, "full", 1)$n_screened, 4)
  expect_equal(nrow(.disagreements(p, "full", 1)), 0)
})

test_that(".analysis_data() holds both reviewers and the AI", {
  p <- .load_screening_project(local_screened_project())
  p$records$human1[5] <- NA

  data <- .analysis_data(p, "test", 1)

  expect_named(data, c("studyid", "human1", "human2", "ai"))
  expect_equal(nrow(data), 39)
  p$records$human2 <- NA
  expect_null(.analysis_data(p, "test", 1))
})

test_that("a saved analysis is only used while the decisions are the same", {
  p <- .load_screening_project(local_screened_project())
  p$analysis[[.analysis_key("test", 1)]] <- list(data = .analysis_data(p, "test", 1), summary = "saved")

  expect_equal(.analysis_result(p, "test", 1), "saved")
  expect_null(.analysis_result(p, "full", 1))
  p$records$human1[1] <- 1L
  expect_null(.analysis_result(p, "test", 1))
})

test_that("the comparison table has one row per screened prompt", {
  p <- .load_screening_project(local_screened_project())
  p <- .add_run(p, "Another prompt", "gpt-6-luna", 10)
  expect_equal(.comparison_table(p, "test")$prompt, "Prompt 1") # Prompt 2 has no answers

  p <- .add_answers(p, "test", 2, fake_answers(1:40, rep(1, 40)))
  table <- .comparison_table(p, "test")

  expect_equal(table$prompt, c("Prompt 1", "Prompt 2"))
  expect_equal(table$recall, c(11 / 12, 1))
  expect_equal(table$missed, c(1, 0))
  expect_equal(table$extra, c(1, 28))
  expect_equal(table$answered, rep("40 of 40", 2))
  expect_equal(table$ai_solving, c("", "")) # solve_or_guess() has not run
})

test_that("the app runs solve_or_guess() for the prompts and saves it", {
  skip_if_no_app()
  path <- local_screened_project()
  local_sequential_plan()
  withr::local_options(AIscreenR.screening_B = 5)

  shiny::testServer(app_dir(), {
    session$setInputs(run = "1")
    suppressWarnings(suppressMessages({
      session$setInputs(run_analysis = 1)
      session$elapse(500)
    }))

    expect_false(analysis_running())
    expect_null(analysis_message())
    expect_length(project()$analysis, 1)
    expect_match(output$comparison, "[0-9]\\.[0-9]{2} \\(-?[0-9]")
    expect_match(output$kappa_detail$html, "ai and human1|human1 and human2")
    expect_match(output$kappa_detail$html, "Bootstrap repeats: 5")

    session$setInputs(run_analysis = 2)
    expect_match(output$analysis_box$html, "Nothing new to analyse")
  })

  summary <- .analysis_result(.load_screening_project(path), "test", 1)
  expect_equal(summary$kappa_ratios$comparison, c("ai / human1", "ai / human2"))
})

test_that("a failed analysis shows its message", {
  skip_if_no_app()
  path <- local_screened_project()
  local_sequential_plan()
  testthat::local_mocked_bindings(solve_or_guess = function(...) stop("could not be fitted"))

  shiny::testServer(app_dir(), {
    session$setInputs(run_analysis = 1)
    session$elapse(500)

    expect_match(output$analysis_box$html, "could not be fitted")
    expect_match(output$comparison, "Prompt 1")
  })
})

test_that("the confidence is the mean of the repetitions and goes into the report data", {
  p <- .load_screening_project(local_screened_project())
  expect_false("confidence" %in% names(.report_data(p, "test", 1)))

  p$answers$confidence <- ifelse(p$answers$n %% 2 == 0, 60, 80)
  expect_equal(unique(.stage_results(p, "test", 1)$confidence), 70)
  expect_equal(unique(.report_data(p, "test", 1)$confidence), 70)
})

test_that(".report_data() holds the records where the AI differs from the humans", {
  p <- .load_screening_project(local_screened_project())
  p$refs$included$author <- paste("Author", 1:12)
  p <- .add_reasons(p, "test", 1, data.frame(studyid = 40, decision_binary = 0, detailed_description = "Not about it"))

  data <- .report_data(p, "test", 1)

  expect_equal(data$studyid, c(1, 40))
  expect_equal(data$human_code, c(0, 1))
  expect_equal(data$final_decision_gpt_num, c(1, 0))
  expect_equal(data$decision_gpt, c("Include", "Exclude when asked again: Not about it"))
  expect_equal(data$author, c(NA, "Author 12"))
  expect_equal(data$model, rep("gpt-6-luna", 2))
})

test_that("the report is written as one self-contained HTML file and as Word", {
  skip_on_cran()
  skip_if_not(.quarto_available(), "Quarto is not installed")
  p <- .load_screening_project(local_screened_project())
  data <- .report_data(p, "test", 1)
  html <- withr::local_tempfile(fileext = ".html")
  docx <- withr::local_tempfile(fileext = ".docx")

  .write_screening_report(data, html, "html")
  .write_screening_report(data, docx, "docx")

  text <- paste(readLines(html, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_match(text, "AI screening disagreements")
  expect_match(text, "False exclusion")
  expect_match(text, "False inclusion")
  expect_match(text, "Title I 12")
  expect_no_match(text, "AI_disagreements_files/", fixed = TRUE) # Needs no other files
  expect_equal(readBin(docx, "raw", 2), charToRaw("PK"))
})

test_that("the report can be downloaded from the Prompt lab", {
  skip_if_no_app()
  path <- local_screened_project()
  testthat::local_mocked_bindings(
    .quarto_available = function() TRUE,
    .write_screening_report = function(data, file, format) writeLines(paste(format, nrow(data)), file)
  )

  shiny::testServer(app_dir(), {
    session$setInputs(run = "1")

    expect_match(output$test_report$html, "Disagreements: 2")
    expect_match(output$test_report$html, "report_html_lab")
    expect_equal(readLines(output$report_html_lab), "html 2")
    expect_equal(readLines(output$report_docx_lab), "docx 2")

    ai_running(TRUE)
    session$flushReact()
    expect_no_match(paste(output$test_report$html, ""), "report_html_lab")
  })
})

test_that("the RIS export keeps the original fields of the chosen records", {
  path <- file.path(withr::local_tempdir(), "review.rds")
  excl <- read_ris_to_dataframe(system.file("extdata", "excl_tutorial.ris", package = "AIscreenR"))
  incl <- read_ris_to_dataframe(system.file("extdata", "incl_tutorial.ris", package = "AIscreenR"))
  p <- .create_screening_project(list(excluded = excl, included = incl), c(excluded = "e", included = "i"), path)
  ids <- c(2, 5, nrow(excl) + c(1, 7))
  file <- withr::local_tempfile(fileext = ".ris")

  .write_screening_ris(p, file, ids)
  back <- read_ris_to_dataframe(file)

  expect_equal(nrow(back), 4)
  expect_equal(back$eppi_id, c(excl$eppi_id[c(2, 5)], incl$eppi_id[c(1, 7)]))
  expect_equal(back$title, c(excl$title[c(2, 5)], incl$title[c(1, 7)]))
  expect_equal(back$abstract, c(excl$abstract[c(2, 5)], incl$abstract[c(1, 7)]))
})

test_that("the Excel file has everything", {
  skip_if_no_excel()
  p <- .load_screening_project(local_screened_project())
  p$records$abstract[1] <- strrep("x", 40000)
  p <- .choose_run(p, 1)
  p <- .add_answers(p, "full", 1, fake_answers(1:2, c(1, 0)))
  file <- withr::local_tempfile(fileext = ".xlsx")

  .write_screening_xlsx(p, file)

  expect_equal(readxl::excel_sheets(file), c("records", "prompts", "full_answers", "test_answers"))
  records <- readxl::read_excel(file, "records")
  expect_equal(nrow(records), 40)
  expect_equal(records$ai[1:3], c(1, 0, NA))
  expect_equal(nchar(records$abstract[1]), 32767) # Excel's limit for a cell
  prompts <- readxl::read_excel(file, "prompts")
  expect_true(prompts$chosen)
  expect_equal(nrow(readxl::read_excel(file, "full_answers")), 20)
  expect_equal(nrow(readxl::read_excel(file, "test_answers")), 400)
})

test_that("the Export tab downloads the files and warns about missing parts", {
  skip_if_no_app()
  skip_if_no_excel()
  path <- local_screened_project()
  .update_screening_project(path, function(p) {
    p$records$abstract[40] <- ""
    p
  })

  shiny::testServer(app_dir(), {
    expect_match(output$export_panel$html, "has not been run")
    expect_no_match(output$export_panel$html, "download_relevant")
    expect_match(output$export_panel$html, "without an abstract \\(1\\)")
    expect_match(output$footer_full$html, "Screen all records to continue")
    expect_equal(nrow(read_ris_to_dataframe(output$download_no_abstract)), 1)

    change_project(function(p) {
      p <- .choose_run(p, 1)
      .add_answers(p, "full", 1, fake_answers(1:3, c(1, 0, 1)))
    })
    session$flushReact()

    expect_match(output$export_panel$html, "not complete. Records without an answer: 36")
    expect_match(output$export_panel$html, "records the AI includes \\(2\\)")
    expect_equal(nrow(read_ris_to_dataframe(output$download_relevant)), 2)
    expect_equal(nrow(readxl::read_excel(output$download_xlsx, "records")), 40)
  })
})

test_that("the app opens at the first step that is not done", {
  skip_if_no_app()
  local_screened_project()
  opened <- NULL
  testthat::local_mocked_bindings(
    updateTabsetPanel = function(session, inputId, selected = NULL) opened <<- c(opened, selected),
    .package = "shiny"
  )

  shiny::testServer(app_dir(), {
    # The project has a screened test set, but no chosen prompt
    expect_equal(current(), "compare")
    expect_match(output$stepper$html, "Choose prompt")
    expect_match(output$footer_compare$html, "Choose a prompt to continue")
    expect_match(output$footer_data$html, "Continue: Test set")

    session$setInputs(goto = "data")
    expect_equal(current(), "data")
    session$setInputs(goto = "nonsense")
    expect_equal(current(), "data")

    session$setInputs(choose_run = 1)
    expect_match(output$footer_compare$html, "Continue: Screen all")
  })

  expect_equal(opened, c("compare", "data"))
})

test_that("a warning shows when the AI excludes every record", {
  skip_if_no_app()
  path <- local_screened_project()

  shiny::testServer(app_dir(), {
    session$setInputs(run = "1")
    expect_match(page_text(output$compare_overview$html), "11 of 12 of your included studies found")
    expect_no_match(output$compare_overview$html, "excluded every record")

    change_project(function(p) .add_answers(p, "test", 1, fake_answers(1:40, rep(0, 40))))
    session$flushReact()
    expect_match(output$compare_overview$html, "excluded every record")
  })
})
