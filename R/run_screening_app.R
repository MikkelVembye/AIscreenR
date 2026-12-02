#' @title Use an AI model as second screener in a Shiny app
#'
#' @description
#' `r lifecycle::badge("experimental")`<br>
#' <br>
#' Opens a local Shiny app that follows the vignette
#' "Using GPT API Models For Screening". The humans screen titles and abstracts
#' \emph{before} using the app. In the app, you first choose which `tabscreen_*()`
#' function to use ([tabscreen_gpt()], [tabscreen_claude()], [tabscreen_gemini()],
#' [tabscreen_mistral()], [tabscreen_groq()] or [tabscreen_ollama()]) and which
#' API key to use. Prompts are then refined on a test set, and the chosen prompt
#' is used to screen all records.
#'
#' @param project Optional path to a project file, ending in `.rds`. By default
#'   (`NULL`), the project is created or opened inside the app. If the file
#'   exists, the app opens it. Otherwise, the app suggests that folder and name
#'   for a new project. An existing file is never replaced by an upload.
#' @param workers Number of R processes that work at the same time during AI
#'   screening (requests sent at once) and during the [solve_or_guess()]
#'   analysis. Default is the number of available cores minus one. Each worker uses
#'   memory, and more requests at once can reach the rate limit of your account
#'   (see [rate_limits_per_minute()] for OpenAI). Use a lower number if that
#'   happens, or `1` to send one request at a time.
#' @param ... Further arguments passed to `shiny::runApp()`.
#'
#' @details The steps of the app are used in this order. The bar with the steps and
#' the Back and Continue buttons are always in view.
#' \enumerate{
#'   \item **Choose AI**: click the function to use. Then choose the API key: the
#'     key saved in the environment (e.g. `OPENAI_API_KEY`, `ANTHROPIC_API_KEY`,
#'     `GEMINI_API_KEY`, `MISTRAL_API_KEY` or `GROQ_API_KEY`) if there is one, or a
#'     new key that is typed in. A typed key is only used while the app is open.
#'     [tabscreen_ollama()] needs no key.
#'   \item **Your records**: open a saved project, or choose a folder and a name for a new
#'     one. For a new project, load a RIS file with the records the humans excluded
#'     and one with the records they included (the final human decision). A third file with
#'     records no human has screened is optional. Instead of RIS files, one `.rds`
#'     file with a data frame can be loaded, with the columns `title`, `abstract`
#'     and `human_code` (1 = include, 0 = exclude, missing = not screened by
#'     humans). To use [solve_or_guess()], also load a CSV or Excel file with the columns `eppi_id`, `human1` and `human2`
#'     (1 = include, 0 = exclude): the decisions of each reviewer.
#'   \item **Test set**: draw a random sample of a chosen size (e.g. 200 records)
#'     with a chosen number of included records. See [sample_references()].
#'   \item **Try prompts**: on one page, write a prompt, test it on the test set,
#'     compare the prompts with [screen_analyzer()] and [solve_or_guess()], look at
#'     the disagreements, ask for the model's reasons and choose a prompt. The
#'     chosen prompt can be checked on a fresh sample.
#'   \item **Screen everything**: screen every record with an abstract, including
#'     those in the test set, with the chosen prompt. The results are on the same
#'     page: the full screening against the human decisions, the disagreements, and
#'     downloads. The Excel file has two sheets: "Full screening" (every record with
#'     the human decisions and the AI results) and "Test set" (the same for the test
#'     set and the fresh sample). There are also RIS files with the records the AI
#'     includes and the records without an abstract.
#' }
#' Each prompt is screened with the AI that was chosen when it was written, and
#' this is saved in the project. Each record is asked once by default. If more
#' repetitions are chosen, the AI includes a record when any of them includes it.
#' Uncertain AI answers count as include. Records without an abstract are not
#' screened. With OpenAI (`tabscreen_gpt()`), "Write a prompt from my protocol" sends a Word, PDF or text protocol to the AI, which writes a prompt with [build_prompt()] and puts it in the prompt box. Under "More settings", the repetitions and the `overinclusive` and
#' `confidence` arguments can be chosen for each prompt. The `reasoning_effort` can
#' be chosen for [tabscreen_gpt()], [tabscreen_claude()] and [tabscreen_gemini()].
#' The `verbosity` of [tabscreen_gpt()] is always `"low"`. Only [tabscreen_gpt()]
#' has its request limit looked up. The other functions use their default.
#'
#' The Try prompts and Screen everything steps offer a [report()] of the
#' disagreements, as HTML or Word. This needs Quarto and the package `quarto`.
#'
#' The total price is shown in the app and printed in the R console. It is
#' calculated from the tokens used and the package's price list, and may differ
#' from the `price_dollar` of [tabscreen_gpt()], which rounds each request. Models
#' that are not in the price list (such as models in Ollama) have no price. The
#' API key is not saved in the project file.
#'
#' The app requires the packages `shiny`, `DT`, `future` and `writexl`. Reading
#' Excel files needs `readxl`, and loading a prompt from Word needs `readtext`. Writing a prompt from a protocol with [build_prompt()] needs no extra package for Word and text files, and `pdftools` for PDF files.
#'
#' @return No return value, called to start the app.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' run_screening_app()
#'
#' # Open a project directly
#' run_screening_app("my_review.rds")
#'
#' # Send at most 4 requests at once
#' run_screening_app(workers = 4)
#' }
run_screening_app <- function(project = NULL, workers = max(1, future::availableCores() - 1), ...) {

  if (!is.null(project)) {
    if (!is.character(project) || length(project) != 1 || !grepl("\\.rds$", project, ignore.case = TRUE)) {
      stop("`project` must be a file path ending in \".rds\", e.g. \"my_review.rds\".", call. = FALSE)
    }
    if (!dir.exists(dirname(project))) {
      stop("The folder \"", dirname(project), "\" does not exist.", call. = FALSE)
    }
  }

  rlang::check_installed(c("shiny", "DT", "future", "writexl"), reason = "to run the screening app.")

  if (!is.numeric(workers) || length(workers) != 1 || is.na(workers) ||
      workers < 1 || workers != round(workers)) {
    stop("`workers` must be a whole number of at least 1.", call. = FALSE)
  }

  if (!is.null(project)) {
    # Use the full path, because Shiny changes the working directory while the app runs
    project <- file.path(normalizePath(dirname(project), winslash = "/"), basename(project))

    # Fail before the app opens if the file is not a screening project
    if (file.exists(project)) .load_screening_project(project)
  }

  old_options <- options(
    AIscreenR.screening_project = project,
    # The app suggests to save projects here
    AIscreenR.screening_folder = normalizePath(getwd(), winslash = "/"),
    shiny.maxRequestSize = 50 * 1024^2 # Shiny's default upload limit is 5 MB
  )
  on.exit(options(old_options), add = TRUE)

  # Two levels of background R sessions. The first keeps the app responsive while
  # the AI screening and the analysis run. The second is what tabscreen_gpt() and
  # solve_or_guess() use to work in parallel inside such a background job.
  # I() tells future to use the number even though it is more than it would pick
  # inside a background session.
  parallel_level <- if (workers > 1) {
    future::tweak(future::multisession, workers = I(workers))
  } else {
    future::sequential
  }
  old_plan <- future::plan(list(
    future::tweak(future::multisession, workers = 2),
    parallel_level
  ))
  on.exit(future::plan(old_plan), add = TRUE)

  shiny::runApp(system.file("app", package = "AIscreenR"), ...)
}
