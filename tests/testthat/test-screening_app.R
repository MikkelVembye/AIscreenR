# Tests for the screening app: files, the project file and test sets
# (R/run_screening_app.R, R/misc.func.hidden.screening_app.R and inst/app/app.R)

ris_file <- function(lines, env = parent.frame()) {
  file <- withr::local_tempfile(fileext = ".ris", .local_envir = env)
  writeLines(lines, file)
  file
}

text_file <- function(lines, extension = ".csv", env = parent.frame()) {
  file <- withr::local_tempfile(fileext = extension, .local_envir = env)
  writeLines(lines, file)
  file
}

two_records <- c(
  "TY  - JOUR", "TI  - First title", "AB  - First abstract", "ER  - ", "",
  "TY  - JOUR", "TI  - Second title", "ER  - "
)

test_that(".read_screening_ris() reads a good file", {
  res <- .read_screening_ris(ris_file(two_records))

  expect_equal(nrow(res$refs), 2)
  expect_length(res$warnings, 0)
})

test_that(".read_screening_ris() gives a clear error for unusable files", {
  expect_error(.read_screening_ris(ris_file(character(0))), "No records found")
  expect_error(.read_screening_ris(ris_file(c("just", "text"))), "No records found")
  expect_error(
    .read_screening_ris(ris_file(c("TY  - JOUR", "AB  - text", "ER  - "))),
    "No titles found"
  )
})

test_that(".screening_records() gives each file its human decision", {
  records <- .screening_records(list(
    excluded = data.frame(eppi_id = "1", title = "A", abstract = "NA"),
    included = data.frame(eppi_id = c("2", "3"), title = c("B", NA), abstract = c("text", NA)),
    new = data.frame(title = "C")
  ))

  expect_equal(records$studyid, 1:4)
  expect_equal(records$source, c("excluded", "included", "included", "new"))
  expect_equal(records$row, c(1, 1, 2, 1))
  expect_equal(records$human, c(0, 1, 1, NA))
  expect_equal(records$id, c("1", "2", "3", ""))
  expect_equal(records$title, c("A", "B", "", "C"))
  expect_equal(records$abstract, c("", "text", "", ""))
})

rds_file <- function(data, env = parent.frame()) {
  file <- withr::local_tempfile(fileext = ".rds", .local_envir = env)
  saveRDS(data, file)
  file
}

data_records <- tibble::tibble(
  studyid = 1:4,
  title = paste("Title", 1:4),
  abstract = paste("Abstract", 1:4),
  human_code = c(1, 0, NA, 0),
  conflict = 0
)

test_that(".read_screening_data() splits the records by human_code", {
  sources <- .read_screening_data(rds_file(data_records))

  expect_named(sources, c("excluded", "included", "new"))
  expect_equal(sources$excluded$studyid, c(2, 4))
  expect_equal(sources$included$studyid, 1)
  expect_equal(sources$new$studyid, 3)

  records <- .screening_records(sources)
  expect_equal(records$human, c(0, 0, 1, NA))
  expect_equal(records$id, c("2", "4", "1", "3")) # studyid is the ID when there is no other

  # Text codes are fine, and there is no "new" group without missing codes
  text <- .read_screening_data(rds_file(data.frame(title = c("A", "B"), abstract = "", human_code = c("1", "0"))))
  expect_named(text, c("excluded", "included"))
})

test_that(".read_screening_data() rejects unusable files", {
  not_rds <- ris_file("text")
  expect_error(.read_screening_data(not_rds), "with a data frame")
  expect_error(.read_screening_data(rds_file(list(a = 1))), "with a data frame")
  expect_error(.read_screening_data(rds_file(data_records[c("title", "abstract")])), "human_code")
  expect_error(.read_screening_data(rds_file(transform(data_records, human_code = 2))), "only contain")
  expect_error(.read_screening_data(rds_file(transform(data_records, human_code = 1))), "needs both")
  expect_error(.read_screening_data(rds_file(transform(data_records, title = NA))), "No titles")
})

test_that("records from a data file are exported as RIS with RIS fields only", {
  path <- file.path(withr::local_tempdir(), "review.rds")
  p <- .create_screening_project(
    .read_screening_data(rds_file(data_records)),
    c(excluded = "d.rds", included = "d.rds", new = "d.rds"), path
  )
  file <- withr::local_tempfile(fileext = ".ris")

  .write_screening_ris(p, file, c(1, 3))
  lines <- readLines(file)
  back <- read_ris_to_dataframe(file)

  expect_equal(back$title, c("Title 2", "Title 1"))
  expect_equal(back$source_type, c("GEN", "GEN"))
  expect_false(any(grepl("human_code|conflict|studyid", lines)))
})

test_that("the app creates a project from one data file", {
  skip_if_no_app()
  path <- file.path(withr::local_tempdir(), "review.rds")
  withr::local_options(AIscreenR.screening_project = path)
  upload <- rds_file(data_records)
  bad <- rds_file(data_records[c("title", "abstract")])
  ris <- ris_file(two_records)

  shiny::testServer(app_dir(), {
    session$setInputs(data_file = list(datapath = bad, name = "bad.rds"))
    expect_match(output$load_summary$html, "bad.rds: The data lacks")

    session$setInputs(data_file = list(datapath = upload, name = "mine.rds"))
    expect_match(page_text(output$load_summary$html), "4 records")
    expect_match(page_text(output$load_summary$html), "1 not screened")
    expect_match(output$load_summary$html, "Create project")

    # A RIS file replaces the data file, and the other way around
    session$setInputs(ris_excluded = list(datapath = ris, name = "e.ris"))
    expect_match(page_text(output$load_summary$html), "2 records")
    expect_no_match(output$load_summary$html, "Create project")
    session$setInputs(data_file = list(datapath = upload, name = "again.rds"))
    session$setInputs(create = 1)

    expect_equal(project()$records$human, c(0, 0, 1, NA))
    expect_equal(unname(project()$files), rep("again.rds", 3))
  })
})

test_that(".duplicated_ids() counts IDs used more than once and ignores empty ones", {
  expect_equal(.duplicated_ids(data.frame(id = c("1", "1", "2", "", ""))), 1)
})

test_that("a project survives saving and loading, including the RIS information", {
  path <- file.path(withr::local_tempdir(), "review.rds")
  refs <- .read_screening_ris(system.file("extdata", "incl_tutorial.ris", package = "AIscreenR"))$refs

  .create_screening_project(
    list(included = refs, excluded = refs), c(included = "i.ris", excluded = "e.ris"), path
  )
  loaded <- .load_screening_project(path)

  # identical() also compares the attributes that RIS export depends on
  expect_identical(loaded$refs$included, refs)
  expect_named(loaded$refs, c("excluded", "included"))
  expect_equal(unname(loaded$files), c("e.ris", "i.ris"))
  expect_equal(loaded$records$id[1], refs$eppi_id[1])
  expect_equal(list.files(dirname(path)), "review.rds") # No temporary file is left behind
})

test_that("an existing project is never replaced, and both decisions are needed", {
  path <- local_screening_project()
  sources <- list(excluded = screening_refs(1, "X"), included = screening_refs(1, "Y"))

  expect_error(.create_screening_project(sources, c(excluded = "x", included = "y"), path), "already exists")
  expect_equal(nrow(.load_screening_project(path)$records), 10)
  expect_error(
    .create_screening_project(sources[1], c(excluded = "x"), paste0(path, "2.rds")),
    "are needed"
  )
})

test_that(".load_screening_project() rejects other files and old projects", {
  dir <- withr::local_tempdir()
  other_rds <- file.path(dir, "other.rds")
  saveRDS(mtcars, other_rds)
  text <- file.path(dir, "text.rds")
  writeLines("not an rds file", text)
  old <- file.path(dir, "old.rds")
  saveRDS(structure(list(), class = "screening_project"), old)

  expect_error(.load_screening_project(other_rds), "not a screening project")
  expect_error(.load_screening_project(text), "not a screening project")
  expect_error(.load_screening_project(old), "older version")
})

test_that(".read_reviewer_file() reads CSV files with commas or semicolons", {
  expected <- data.frame(id = c("11", "12"), human1 = c(0L, 1L), human2 = c(1L, NA))

  expect_equal(.read_reviewer_file(text_file(c("eppi_id,human1,human2", "11,0,1", "12,1,"))), expected)
  expect_equal(
    .read_reviewer_file(text_file(c("﻿EPPI_ID;Human1;Human2", "11;0;1", "12;1;NA"))), expected
  )
})

test_that(".read_reviewer_file() reads Excel files", {
  skip_if_no_excel()
  file <- withr::local_tempfile(fileext = ".xlsx")
  writexl::write_xlsx(data.frame(eppi_id = c(9434957, 9433838), human1 = c(0, 1), human2 = c(1, 1)), file)

  expect_equal(
    .read_reviewer_file(file),
    data.frame(id = c("9434957", "9433838"), human1 = c(0L, 1L), human2 = c(1L, 1L))
  )
})

test_that(".read_reviewer_file() rejects unusable files", {
  expect_error(.read_reviewer_file(text_file("x", ".txt")), "csv or .xlsx")
  expect_error(.read_reviewer_file(text_file(c("eppi_id,human1", "1,0"))), "needs the columns")
  expect_error(.read_reviewer_file(text_file(c("eppi_id,human1,human2", "1,0,yes"))), "only contain")
  expect_error(
    .read_reviewer_file(text_file(c("eppi_id,human1,human2", "1,0,0", "1,1,1"))), "more than once"
  )
})

test_that(".add_reviewer_decisions() matches on the ID", {
  p <- .load_screening_project(local_screening_project(2, 1))
  p <- .add_reviewer_decisions(p, data.frame(id = c("I1", "E2", "zzz"), human1 = c(1L, 0L, 1L), human2 = c(0L, 0L, 1L)))

  expect_equal(p$records$human1, c(NA, 0, 1))
  expect_equal(p$records$human2, c(NA, 0, 0))
  expect_equal(.has_both_reviewers(p$records), c(FALSE, TRUE, TRUE))
  expect_error(.add_reviewer_decisions(p, data.frame(id = "zzz", human1 = 1L, human2 = 1L)), "None of the IDs")
})

test_that("the test set has the chosen mix and is the same every time", {
  p <- .load_screening_project(local_screening_project(20, 8, new = 3))
  p$records$abstract[1] <- ""

  set <- .set_test_set(p, 10, 4)$test_ids
  test <- p$records[set, ]

  expect_length(set, 10)
  expect_equal(sum(test$human == 1), 4)
  expect_false(1 %in% set) # No abstract
  expect_false(any(test$source == "new"))
  expect_equal(.set_test_set(p, 10, 4)$test_ids, set)
  # Takes all there are, if there are too few
  expect_equal(sum(p$records$human[.set_test_set(p, 20, 15)$test_ids] == 1), 8)
})

test_that("the test set can be limited to records with both reviewers", {
  p <- .load_screening_project(local_screening_project(20, 8))
  decisions <- reviewer_decisions(p)
  p <- .add_reviewer_decisions(p, decisions[c(1:6, 21:24), ])

  expect_true(all(.has_both_reviewers(p$records[.set_test_set(p, 8, 3, reviewed_only = TRUE)$test_ids, ])))
  expect_length(.set_test_set(p, 20, 5, reviewed_only = FALSE)$test_ids, 20)

  # Without any reviewer decisions, the choice has no effect
  none <- .load_screening_project(local_screening_project(20, 8))
  expect_length(.set_test_set(none, 8, 3, reviewed_only = TRUE)$test_ids, 8)
})

test_that("an unusable test set is refused", {
  p <- .load_screening_project(local_screening_project(5, 3))

  expect_error(.set_test_set(p, 4, 0), "at least 1")
  expect_error(.set_test_set(p, 4, 4), "less than the size")
  expect_error(.set_test_set(p, 4, NA_integer_), "at least 1")

  p$records$abstract[p$records$human == 1] <- ""
  expect_error(.set_test_set(p, 4, 2), "both included and excluded")
})

test_that("a screened test set cannot be redrawn, and the fresh sample is separate", {
  p <- .load_screening_project(local_screening_project(20, 10))
  p <- .set_test_set(p, 10, 4)
  p <- .set_check_set(p)

  expect_length(intersect(p$test_ids, p$check_ids), 0)
  expect_length(p$check_ids, 10)
  expect_equal(sum(p$records$human[p$check_ids] == 1), 4)

  p <- .add_run(p, "q", "gpt-6-luna", 1)
  p <- .add_answers(p, "test", 1, fake_answers(p$test_ids, rep(1, 10), reps = 1))
  p <- .add_answers(p, "full", 1, fake_answers(1, 1, reps = 1))
  expect_error(.set_test_set(p, 8, 2), "Delete the test results")

  p <- .delete_test_answers(p)
  expect_equal(p$answers$stage, "full")
  expect_length(p$check_ids, 0)
  expect_length(.set_test_set(p, 8, 2)$test_ids, 8)
})

test_that("run_screening_app() checks the project path before starting", {
  skip_if_no_app()
  dir <- withr::local_tempdir()
  other <- file.path(dir, "other.rds")
  saveRDS(mtcars, other)
  testthat::local_mocked_bindings(runApp = function(...) stop("the app started"), .package = "shiny")

  expect_error(run_screening_app("review.ris"), "ending in")
  expect_error(run_screening_app(file.path(dir, "missing", "review.rds")), "does not exist")
  expect_error(run_screening_app(other), "not a screening project")
  expect_equal(nrow(readRDS(other)), nrow(mtcars)) # The other file is left alone
})

test_that("run_screening_app() passes the full path to the app and restores the options", {
  skip_if_no_app()
  local_sequential_plan() # Restored after the test
  withr::local_dir(withr::local_tempdir())
  withr::local_options(AIscreenR.screening_project = NULL, shiny.maxRequestSize = NULL)
  seen <- NULL
  testthat::local_mocked_bindings(
    runApp = function(appDir, ...) {
      seen <<- list(
        app = file.exists(file.path(appDir, "app.R")),
        project = getOption("AIscreenR.screening_project"),
        max_size = getOption("shiny.maxRequestSize"),
        background = inherits(future::plan(), "multisession")
      )
    },
    .package = "shiny"
  )

  run_screening_app("review.rds")

  expect_true(seen$app)
  expect_equal(seen$project, file.path(normalizePath(getwd(), winslash = "/"), "review.rds"))
  expect_equal(seen$max_size, 50 * 1024^2)
  expect_true(seen$background)
  expect_true(inherits(future::plan(), "sequential"))
  expect_null(getOption("AIscreenR.screening_project"))
  expect_null(getOption("shiny.maxRequestSize"))
})

test_that("run_screening_app() lets background jobs use `workers` processes", {
  skip_if_no_app()
  local_sequential_plan() # Restored after the test
  withr::local_dir(withr::local_tempdir())
  inside <- NULL
  testthat::local_mocked_bindings(
    # Ask a real background job how many workers it can use
    runApp = function(...) {
      # Suppresses "package 'future' was built under R version ..." from the job
      inside <<- suppressWarnings(future::value(future::future(future::nbrOfWorkers())))
    },
    .package = "shiny"
  )

  run_screening_app("review.rds", workers = 2)
  expect_equal(inside, 2, ignore_attr = TRUE)

  run_screening_app("review.rds", workers = 1)
  expect_equal(inside, 1, ignore_attr = TRUE)

  # The default is the available cores minus one
  testthat::local_mocked_bindings(availableCores = function(...) 4L, .package = "future")
  run_screening_app("review.rds")
  expect_equal(inside, 3, ignore_attr = TRUE)

  expect_length(future::plan("list"), 1) # The earlier plan is back
})

test_that("run_screening_app() rejects an unusable number of workers", {
  skip_if_no_app()
  testthat::local_mocked_bindings(runApp = function(...) stop("the app started"), .package = "shiny")
  path <- file.path(withr::local_tempdir(), "review.rds")

  for (bad in list(0, 1.5, NA_real_, "4", c(2, 3))) {
    expect_error(run_screening_app(path, workers = bad), "whole number")
  }
})

test_that(".project_path() checks the folder and the name", {
  folder <- normalizePath(withr::local_tempdir(), winslash = "/")

  expect_equal(.project_path(folder, " my review "), paste0(folder, "/my review.rds"))
  expect_equal(.project_path(paste0("\"", folder, "\""), "a.RDS"), paste0(folder, "/a.RDS"))
  expect_error(.project_path(file.path(folder, "nope"), "a"), "folder does not exist")
  expect_error(.project_path("", "a"), "folder does not exist")
  for (bad in c("", "sub/a", "sub\\a", "a?", "C:a")) {
    expect_error(.project_path(folder, bad), "project name")
  }
})

test_that("run_screening_app() can start without a project", {
  skip_if_no_app()
  local_sequential_plan()
  folder <- withr::local_tempdir()
  withr::local_dir(folder)
  withr::local_options(AIscreenR.screening_project = NULL, AIscreenR.screening_folder = NULL)
  seen <- NULL
  testthat::local_mocked_bindings(
    runApp = function(...) {
      seen <<- list(
        project = getOption("AIscreenR.screening_project"),
        folder = getOption("AIscreenR.screening_folder")
      )
    },
    .package = "shiny"
  )

  run_screening_app()

  expect_null(seen$project)
  expect_equal(seen$folder, normalizePath(folder, winslash = "/"))
  expect_null(getOption("AIscreenR.screening_folder"))
})

test_that("a project is created and opened inside the app", {
  skip_if_no_app()
  folder <- normalizePath(withr::local_tempdir(), winslash = "/")
  withr::local_options(AIscreenR.screening_project = NULL, AIscreenR.screening_folder = folder)
  upload <- ris_file(two_records)
  saveRDS(mtcars, file.path(folder, "other.rds"))

  shiny::testServer(app_dir(), {
    expect_null(project())
    expect_equal(current(), "ai") # The AI is chosen first
    choose_ai(session)
    session$setInputs(goto = "data")
    expect_equal(current(), "data")
    expect_match(output$location_info$html, "new project will be saved as .*my_review.rds")

    session$setInputs(project_folder = file.path(folder, "nope"), project_name = "first")
    expect_match(output$location_info$html, "folder does not exist")

    session$setInputs(project_folder = folder)
    session$setInputs(ris_excluded = list(datapath = upload, name = "e.ris"))
    session$setInputs(ris_included = list(datapath = upload, name = "i.ris"))
    session$setInputs(create = 1)

    expect_equal(path(), file.path(folder, "first.rds"))
    expect_true(file.exists(path()))
    expect_match(output$project_bar$html, "first.rds")

    # Close it, and open it again
    session$setInputs(close_project = 1)
    expect_null(project())
    expect_null(path())
    expect_equal(current(), "data")
    expect_match(output$location_info$html, "saved project with this name exists")

    session$setInputs(open_project = 1)
    expect_equal(path(), file.path(folder, "first.rds"))
    expect_equal(current(), "testset") # The first step that is not done

    # Another file cannot be opened as a project
    session$setInputs(close_project = 2, project_name = "other.rds")
    session$setInputs(open_project = 2)
    expect_null(project())
    expect_match(output$load_summary$html, "not a screening project")
  })

  expect_equal(nrow(readRDS(file.path(folder, "other.rds"))), nrow(mtcars))
})

test_that("the browse menu lists folders without hidden ones", {
  folder <- withr::local_tempdir()
  for (name in c("b", "a", ".hidden", "$system")) dir.create(file.path(folder, name))
  file.create(file.path(folder, "file.txt"))

  expect_equal(.subfolders(folder), c("a", "b"))
  expect_equal(.subfolders(file.path(folder, "a")), character(0))
})

test_that("the browse menu moves between folders", {
  skip_if_no_app()
  folder <- normalizePath(withr::local_tempdir(), winslash = "/")
  dir.create(file.path(folder, "my reviews"))
  withr::local_options(AIscreenR.screening_project = NULL, AIscreenR.screening_folder = folder)

  shiny::testServer(app_dir(), {
    # A folder that does not exist: start in the first folder instead
    session$setInputs(project_folder = file.path(folder, "nope"), browse_folder = 1)
    expect_equal(browsing(), folder)
    expect_match(output$browser$html, "my reviews")

    session$setInputs(browse_into = "my reviews")
    expect_equal(browsing(), file.path(folder, "my reviews"))
    expect_match(output$browser$html, "no folders in this folder")

    session$setInputs(browse_up = 1)
    expect_equal(browsing(), folder)

    # Quotes from "Copy as path" are removed
    session$setInputs(project_folder = paste0("\"", folder, "/my reviews\""), browse_folder = 2)
    expect_equal(browsing(), file.path(folder, "my reviews"))
  })
})

test_that("any size of the test set can be typed", {
  skip_if_no_app()
  local_screening_project(excluded = 20, included = 10)

  shiny::testServer(app_dir(), {
    # The drop-down sends its value as text
    session$setInputs(test_size = "13", test_included = 4, reviewed_only = FALSE, draw_test = 1)
    expect_length(project()$test_ids, 13)
  })
})

test_that("an existing project is not replaced by new files", {
  skip_if_no_app()
  path <- local_screening_project()
  withr::local_options(AIscreenR.screening_project = NULL, AIscreenR.screening_folder = dirname(path))
  upload <- ris_file(two_records)

  shiny::testServer(app_dir(), {
    session$setInputs(project_name = "review")
    session$setInputs(ris_excluded = list(datapath = upload, name = "e.ris"))
    session$setInputs(ris_included = list(datapath = upload, name = "i.ris"))
    expect_match(output$load_summary$html, "write a new project name")

    session$setInputs(create = 1)
    expect_null(project())
  })

  expect_equal(nrow(.load_screening_project(path)$records), 10)
})

test_that("the app creates a project from the uploaded files", {
  skip_if_no_app()
  project_file <- file.path(withr::local_tempdir(), "review.rds")
  withr::local_options(AIscreenR.screening_project = project_file)
  upload <- ris_file(two_records)

  shiny::testServer(app_dir(), {
    session$setInputs(ris_excluded = list(datapath = upload, name = "excl.ris"))

    expect_match(page_text(output$load_summary$html), "2 excluded by you")
    expect_match(output$load_summary$html, "which the AI will not screen: 1")
    expect_match(output$load_summary$html, "records are needed")
    expect_no_match(output$load_summary$html, "Create project")

    session$setInputs(ris_included = list(datapath = upload, name = "incl.ris"))
    expect_match(output$load_summary$html, "Create project")
    expect_false(file.exists(project_file)) # Nothing is saved before the button is clicked

    session$setInputs(create = 1)

    expect_true(file.exists(project_file))
    expect_equal(project()$records$human, c(0, 0, 1, 1))
    expect_match(output$load_summary$html, "saved automatically")
    expect_no_match(output$load_summary$html, "Create project")
  })
})

test_that("the app shows an error for an unusable file and saves nothing", {
  skip_if_no_app()
  project_file <- file.path(withr::local_tempdir(), "review.rds")
  withr::local_options(AIscreenR.screening_project = project_file)
  upload <- ris_file(c("just", "text"))

  shiny::testServer(app_dir(), {
    session$setInputs(ris_excluded = list(datapath = upload, name = "bad.ris"))

    expect_match(output$load_summary$html, "bad.ris: No records found")
    expect_no_match(output$load_summary$html, "Create project")
    expect_false(file.exists(project_file))
  })
})

test_that("the app continues a project, adds reviewer decisions and draws a test set", {
  skip_if_no_app()
  path <- local_screening_project(30, 12)
  csv <- text_file(c("eppi_id,human1,human2", "E1,0,0", "I1,1,0"))

  shiny::testServer(app_dir(), {
    expect_match(page_text(output$load_summary$html), "42 records")
    expect_match(output$test_info$html, "No test set yet")

    session$setInputs(reviewer_file = list(datapath = csv, name = "reviewers.csv"))
    expect_match(output$reviewer_info$html, "both reviewers(&#39;|') decisions: 2")

    session$setInputs(test_size = 100, test_included = 5, reviewed_only = FALSE, draw_test = 1)
    expect_length(project()$test_ids, 35) # All 30 excluded and 5 included
    expect_match(page_text(output$test_info$html), "35 records in the test set 5 of them included")
    expect_match(output$test_info$html, "fewer than 10 included")
  })

  expect_length(.load_screening_project(path)$test_ids, 35)
})
