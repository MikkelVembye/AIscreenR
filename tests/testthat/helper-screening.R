# Helpers for the screening app tests

screening_refs <- function(n, prefix) {
  data.frame(
    eppi_id = paste0(prefix, seq_len(n)),
    title = paste("Title", prefix, seq_len(n)),
    abstract = paste("Abstract", prefix, seq_len(n))
  )
}

# A project in a temporary folder. Study IDs: first the excluded records, then
# the included ones, then those not screened by humans.
local_screening_project <- function(excluded = 6, included = 4, new = 0, env = parent.frame()) {
  path <- file.path(withr::local_tempdir(.local_envir = env), "review.rds")
  sources <- list(excluded = screening_refs(excluded, "E"), included = screening_refs(included, "I"))
  if (new > 0) sources$new <- screening_refs(new, "N")
  .create_screening_project(sources, c(excluded = "e.ris", included = "i.ris", new = "n.ris"), path)
  withr::local_options(AIscreenR.screening_project = path, .local_envir = env)
  path
}

# Decisions of two reviewers for every record of a project: human1 agrees with
# the final decision, human2 does not for the records in `differs`
reviewer_decisions <- function(project, differs = integer(0)) {
  human <- project$records$human
  human[is.na(human)] <- 0L
  data.frame(
    id = project$records$id,
    human1 = human,
    human2 = replace(human, differs, 1L - human[differs])
  )
}

# Answers shaped like the answer_data from tabscreen_gpt(). `incl_p` is the share
# of the repetitions that include each record (0 or 1 with one repetition).
fake_answers <- function(studyid, incl_p, reps = 10) {
  data.frame(
    studyid = rep(studyid, each = reps),
    n = rep(seq_len(reps), length(studyid)),
    decision_binary = unlist(lapply(incl_p, function(p) as.numeric(seq_len(reps) <= round(p * reps)))),
    model = "gpt-6-luna"
  )
}

# Run background jobs in this process, so the mocks apply to them
local_sequential_plan <- function(env = parent.frame()) {
  old <- future::plan(future::sequential)
  withr::defer(future::plan(old), envir = env)
}

app_dir <- function() system.file("app", package = "AIscreenR")

skip_if_no_app <- function() {
  testthat::skip_if_not_installed("shiny")
  testthat::skip_if_not_installed("DT")
  testthat::skip_if_not_installed("future")
}

skip_if_no_excel <- function() {
  testthat::skip_if_not_installed("writexl")
  testthat::skip_if_not_installed("readxl")
}

# The visible text of a piece of HTML, with single spaces
page_text <- function(html) trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", html)))

# Does what step 1 of the app does: picks an AI and the key saved on the computer
choose_ai <- function(session, engine = "gpt") {
  session$setInputs(pick_engine = engine)
  session$setInputs(pick_key_mode = "env")
}
