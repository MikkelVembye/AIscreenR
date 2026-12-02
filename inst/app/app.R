# Screening app. Start it with AIscreenR::run_screening_app().
# The logic is in the package: R/misc.func.hidden.screening_app*.R
#
# The app is a row of steps with one job each. The top bar (where you are) and the
# bottom bar (Back and Continue) are always visible, so there is no need to scroll to
# find them. The input fields are fixed parts of the page, so they keep their
# content when the AI saves answers in the background.

# The package must be attached, because its functions use data such as
# model_prizes, which is not found with only AIscreenR::run_screening_app()
library(AIscreenR)

app <- asNamespace("AIscreenR") # Gives access to the internal functions

steps <- c(
  ai = "Choose AI",
  data = "Your records",
  testset = "Test set",
  prompts = "Try prompts",
  results = "Screen everything"
)

engines <- app$.screening_engines

or_default <- function(x, default) if (is.null(x)) default else x

# What the project fields show at start. `start_path` is only set when a project
# is given to run_screening_app().
start_path <- getOption("AIscreenR.screening_project")
start_folder <- if (is.null(start_path)) {
  getOption("AIscreenR.screening_folder", getwd())
} else {
  dirname(start_path)
}
start_name <- if (is.null(start_path)) "my_review" else basename(start_path)

#.........................................
# Looks ----
#.........................................

style <- "
  /* Colors: sage background, cream cards and teal for actions */
  :root {
    --page: #dfe7e2; --card: #f5f2e9; --field: #fbf9f3; --line: #c9d1c6;
    --text: #24343a; --muted: #55676a; --accent: #2f6d70; --accent-dark: #23575a;
    --tint: #e6ede5; --good: #55794a; --bad: #a4503f;
  }
  body { background: var(--page); color: var(--text); font-size: 15px; }
  a, a:hover, a:focus { color: var(--accent-dark); }
  .container-fluid { padding: 0; }

  /* The top bar and the bottom bar stay in view, so the page never has to be scrolled
     to see where you are or to go to the next step */
  .topbar { position: sticky; top: 0; z-index: 30; background: var(--page);
            border-bottom: 1px solid var(--line); padding: 10px 16px 8px; }
  .bottombar { position: fixed; left: 0; right: 0; bottom: 0; z-index: 30; background: var(--card);
               border-top: 1px solid var(--line); padding: 10px 16px; }
  .inner { max-width: 1140px; margin: 0 auto; }
  .page { max-width: 1140px; margin: 0 auto; padding: 16px 16px 110px; }

  .title-row { display: flex; flex-wrap: wrap; align-items: baseline; gap: 4px 16px; margin-bottom: 8px; }
  h2.app-title { margin: 0; font-size: 22px; font-weight: 600; color: var(--accent-dark); }
  .title-row p { margin: 0; }
  h3.step-title { margin: 4px 0 4px; font-weight: 600; }
  p.step-help { color: var(--muted); margin-bottom: 16px; font-size: 16px; }

  .stepper { display: flex; flex-wrap: wrap; gap: 6px; }
  .step { flex: 1 1 130px; display: flex; align-items: center; gap: 8px; padding: 8px 12px;
          background: var(--card); border: 1px solid var(--line); border-radius: 8px; color: var(--muted); }
  .step:hover { border-color: var(--accent); }
  .step .number { display: inline-block; width: 24px; height: 24px; line-height: 24px;
                  border-radius: 12px; background: var(--tint); text-align: center; font-size: 13px; }
  .step.done .number { background: var(--good); color: var(--field); }
  .step.current { border-color: var(--accent); background: var(--accent); color: var(--field); font-weight: 600; }
  .step.current .number { background: var(--field); color: var(--accent); }
  .topbar .alert { margin: 8px 0 0; padding: 8px 12px; }
  .topbar .muted { margin: 4px 0 0; }

  /* Buttons */
  .btn { border-radius: 6px; }
  .btn-default { background: var(--card); border-color: var(--line); color: var(--text); }
  .btn-default:hover, .btn-default:focus, .btn-default:active {
    background: var(--tint); border-color: var(--accent); color: var(--text); }
  .btn-primary, .btn-success { background: var(--accent); border-color: var(--accent); color: var(--field); }
  .btn-success { background: var(--good); border-color: var(--good); }
  .btn-primary:hover, .btn-primary:focus, .btn-primary:active,
  .btn-primary:active:focus, .btn-primary:active:hover {
    background: var(--accent-dark); border-color: var(--accent-dark); color: var(--field); }
  .btn-success:hover, .btn-success:focus, .btn-success:active,
  .btn-success:active:focus, .btn-success:active:hover {
    background: #45633c; border-color: #45633c; color: var(--field); }
  .btn-danger { background: var(--bad); border-color: var(--bad); }

  /* Input fields */
  .form-control, .selectize-input, .selectize-input.full, .selectize-dropdown,
  .selectize-control.single .selectize-input.input-active {
    background: var(--field); border-color: var(--line); color: var(--text); }
  .form-control:focus { border-color: var(--accent); box-shadow: 0 0 0 2px rgba(47, 109, 112, .2); }
  .form-control[readonly] { background: var(--tint); }
  .selectize-dropdown .active { background: var(--tint); color: var(--text); }
  input[type=radio], input[type=checkbox] { accent-color: var(--accent); }

  /* Messages, tables and pop-ups */
  .well { background: var(--tint); border-color: var(--line); box-shadow: none; }
  .alert-info { background: #d5e6e4; border-color: #b3d0cd; color: #1f4a4d; }
  .alert-warning { background: #f2e3bd; border-color: #e2cd93; color: #6b5113; }
  .alert-danger { background: #efd8d0; border-color: #ddb6a9; color: #7a3527; }
  .progress { background: var(--tint); }
  .progress-bar { background-color: var(--accent); }
  .table > thead > tr > th { border-bottom: 2px solid var(--line); }
  .table > tbody > tr > td, .table > tbody > tr > th { border-top: 1px solid var(--line); }
  /* Long texts (such as the reasons of the AI) wrap and are never cut off */
  table.dataTable tbody td { white-space: normal; word-break: break-word; vertical-align: top; }
  table.dataTable thead th, table.dataTable.no-footer { border-bottom-color: var(--line) !important; }
  table.dataTable tbody tr, table.dataTable tbody td { background: transparent !important; box-shadow: none !important; }
  table.dataTable tbody tr:nth-child(odd) { background: var(--tint) !important; }
  .pagination > li > a, .pagination > li > span, .pagination > .disabled > a {
    background: var(--card); border-color: var(--line); color: var(--accent-dark); }
  .pagination > .active > a, .pagination > .active > a:hover, .pagination > .active > a:focus {
    background: var(--accent); border-color: var(--accent); color: var(--field); }
  .modal-content, .shiny-notification { background: var(--card); color: var(--text); }
  .modal-header, .modal-footer { border-color: var(--line); }
  .nav-tabs { border-color: var(--line); margin-bottom: 12px; }
  .nav-tabs > li > a { color: var(--muted); }
  .nav-tabs > li.active > a, .nav-tabs > li.active > a:hover, .nav-tabs > li.active > a:focus {
    background: var(--card); border-color: var(--line); border-bottom-color: var(--card);
    color: var(--accent-dark); font-weight: 600; }

  .box { background: var(--card); border: 1px solid var(--line); border-radius: 10px; padding: 20px;
         margin-bottom: 16px; overflow-x: auto; }
  .box h4 { margin-top: 0; font-weight: 600; }
  .box .form-group, .box .shiny-input-container { width: 100%; max-width: 100%; }
  .columns { display: flex; flex-wrap: wrap; gap: 16px; align-items: flex-start; }
  .columns > .wide { flex: 3 1 480px; min-width: 0; }
  .columns > .narrow { flex: 1 1 260px; min-width: 0; }
  .columns > .half { flex: 1 1 360px; min-width: 0; }

  /* The choice of AI */
  .engine-grid { display: grid; grid-template-columns: repeat(auto-fill, minmax(220px, 1fr));
                 gap: 12px; margin-bottom: 16px; }
  .engine-card { text-align: left; padding: 16px; background: var(--card); color: var(--text);
                 border: 2px solid var(--line); border-radius: 10px; }
  .engine-card:hover { border-color: var(--accent); }
  .engine-card.selected { border-color: var(--accent); background: var(--tint); }
  .engine-card .engine-name { font-size: 17px; font-weight: 600; color: var(--accent-dark); }
  .engine-card .engine-fun { color: var(--muted); font-family: monospace; font-size: 13px; }
  .choice-row { display: flex; flex-wrap: wrap; gap: 10px; margin: 12px 0; }

  .tiles { display: flex; flex-wrap: wrap; gap: 12px; margin-bottom: 16px; }
  .tile { flex: 1 1 180px; background: var(--card); border: 1px solid var(--line);
          border-top: 4px solid var(--accent); border-radius: 10px; padding: 14px 18px; }
  .tile .value { font-size: 28px; font-weight: 600; line-height: 1.2; color: var(--accent-dark); }
  .tile .label-text { color: var(--muted); }

  details { background: var(--card); border: 1px solid var(--line); border-radius: 10px;
            padding: 0 20px; margin-bottom: 12px; }
  summary { cursor: pointer; padding: 14px 0; font-weight: 600; }
  details[open] { padding-bottom: 16px; overflow-x: auto; }
  .box details { border: 0; padding: 0; }
  .box summary { padding: 0 0 12px; font-weight: normal; color: var(--accent-dark); }

  .folder-list { max-height: 320px; overflow-y: auto; border: 1px solid var(--line);
                 border-radius: 6px; background: var(--field); }
  .folder-list button { display: block; width: 100%; padding: 6px 12px; border: 0;
                        background: transparent; text-align: left; }
  .folder-list button:hover, .folder-list button:focus { background: var(--tint); }

  .footer-row { display: flex; justify-content: space-between; align-items: center;
                flex-wrap: wrap; gap: 12px; }
  .hint { color: var(--muted); }
  .muted { color: var(--muted); font-size: 13px; }
  .alert .progress { height: 10px; margin: 8px 0 0; }
"

script <- "
  function goStep(id) {
    Shiny.setInputValue('goto', id, {priority: 'event'});
    window.scrollTo(0, 0);
  }
  // Send a choice (such as the AI) to the server
  function send(id, value) {
    Shiny.setInputValue(id, value, {priority: 'event'});
  }
  // Outputs in a closed section are not drawn. Tell Shiny when one is opened.
  document.addEventListener('toggle', function(e) {
    if (e.target.tagName === 'DETAILS') $(e.target).trigger('shown');
  }, true);
"

box <- function(..., title = NULL) {
  shiny::div(class = "box", if (!is.null(title)) shiny::h4(title), ...)
}

section <- function(title, ...) shiny::tags$details(shiny::tags$summary(title), ...)

tile <- function(value, label) {
  shiny::div(
    class = "tile",
    shiny::div(class = "value", value),
    shiny::div(class = "label-text", label)
  )
}

tiles <- function(...) shiny::div(class = "tiles", ...)

warning_box <- function(text) shiny::div(class = "alert alert-warning", text)

go_button <- function(id, label, class = "btn-primary btn-lg") {
  shiny::tags$button(
    type = "button", class = paste("btn", class), onclick = sprintf("goStep('%s')", id), label
  )
}

# One page per step
step_page <- function(id, help, ...) {
  shiny::tabPanelBody(
    id,
    shiny::h3(class = "step-title", paste0(match(id, names(steps)), ". ", steps[[id]])),
    shiny::p(class = "step-help", help),
    ...
  )
}

# Shown only when the server says so
show_if <- function(flag, ...) shiny::conditionalPanel(paste0("output.", flag), ...)
show_unless <- function(flag, ...) shiny::conditionalPanel(paste0("!output.", flag), ...)

# What to do first, with a button to that step
first_do <- function(text, id) {
  box(shiny::p(text), go_button(id, paste("Go to:", steps[[id]]), "btn-default"))
}

percent <- function(x) ifelse(is.na(x), "-", paste0(round(100 * x), "%"))

# For tables that show the settings of prompts
or_standard <- function(label) ifelse(nzchar(label), label, "default")

# A price in words, or "unknown" when the model has no known price
price_text <- function(price) if (is.na(price)) "unknown" else app$.format_price(price)

# The table from .comparison_table() with names that explain themselves
show_comparison <- function(table) {
  if (is.null(table)) return(NULL)
  out <- data.frame(
    "Prompt" = table$prompt,
    "Model" = table$model,
    "Records" = table$answered,
    "Recall" = percent(table$recall),
    "Specificity" = percent(table$specificity),
    "Agreement" = percent(table$agreement),
    "Missed" = table$missed,
    "Extra" = table$extra,
    check.names = FALSE
  )
  # Repetitions are rare, so they are only shown when used
  if (any(table$reps > 1)) out <- cbind(out[1:2], "Repetitions" = table$reps, out[-(1:2)])
  if (any(nzchar(table$settings))) {
    out <- cbind(out[1:2], "Settings" = or_standard(table$settings), out[-(1:2)])
  }
  if (any(nzchar(table$ai_solving))) {
    out[["AI solving probability"]] <- table$ai_solving
    out[["AI / human1"]] <- table$vs_human1
    out[["AI / human2"]] <- table$vs_human2
  }
  out
}

report_buttons <- function(tab) {
  shiny::p(
    shiny::downloadButton(paste0("report_html_", tab), "Report (HTML)"),
    shiny::downloadButton(paste0("report_docx_", tab), "Report (Word)")
  )
}

#.........................................
# Page ----
#.........................................

ui <- shiny::fluidPage(
  title = "AIscreenR screening",
  shiny::tags$head(
    shiny::tags$style(shiny::HTML(style)),
    shiny::tags$script(shiny::HTML(script))
  ),

  # Always visible: where you are, and what the AI is doing
  shiny::div(
    class = "topbar",
    shiny::div(
      class = "inner",
      shiny::div(
        class = "title-row",
        shiny::h2(class = "app-title", "AIscreenR screening"),
        shiny::uiOutput("project_bar")
      ),
      shiny::uiOutput("stepper"),
      shiny::uiOutput("status")
    )
  ),

  shiny::div(
    class = "page",
    shiny::tabsetPanel(
      id = "tabs", type = "hidden",

      #.........................................
      # 1. Choose AI ----
      #.........................................

      step_page(
        "ai",
        "Pick the AI that will screen your records. Then choose which API key to use.",
        shiny::uiOutput("engine_cards"),
        shiny::uiOutput("key_panel")
      ),

      #.........................................
      # 2. Your records ----
      #.........................................

      step_page(
        "data",
        "Choose where to save your work, and load the records you have already screened yourselves.",
        show_unless(
          "has_project",
          box(
            title = "Your project",
            shiny::div(
              class = "columns",
              shiny::div(
                class = "wide",
                shiny::textInput("project_folder", "Folder", value = start_folder, width = "100%"),
                shiny::actionButton("browse_folder", "Browse...")
              ),
              shiny::div(class = "narrow", shiny::textInput(
                "project_name", "Project name", value = start_name, width = "100%"
              ))
            ),
            shiny::selectInput("saved_project", "Or pick a saved project in this folder", character(0)),
            shiny::uiOutput("location_info"),
            show_if("is_saved", shiny::actionButton("open_project", "Open project", class = "btn-success btn-lg"))
          )
        ),
        show_if("is_new", shiny::uiOutput("file_pickers")),
        shiny::uiOutput("load_summary"),
        show_if(
          "has_project",
          box(
            title = "Decisions of the two reviewers (optional)",
            shiny::p(
              "Needed for solve_or_guess(). A CSV or Excel file with the columns eppi_id,",
              "human1 and human2, where 1 is include and 0 is exclude."
            ),
            shiny::uiOutput("reviewer_picker"),
            shiny::uiOutput("reviewer_info")
          )
        ),
        show_if("has_records", section("Show the records", DT::DTOutput("preview")))
      ),

      #.........................................
      # 3. Test set ----
      #.........................................

      step_page(
        "testset",
        "Pick a small random sample of your records. Every prompt is tested on these same records.",
        show_unless("has_project", first_do("Open or create a project first.", "data")),
        show_if(
          "has_project",
          shiny::div(
            class = "columns",
            shiny::div(class = "narrow", box(
              shiny::selectizeInput(
                "test_size", "Size of the test set (pick or type a number)",
                choices = c(50, 100, 200, 300, 500), selected = 200,
                options = list(create = TRUE, createFilter = "^[1-9][0-9]*$")
              ),
              shiny::numericInput("test_included", "How many of them you included", 50, min = 1, step = 1),
              shiny::checkboxInput("reviewed_only", "Prefer records with both reviewers' decisions", TRUE),
              shiny::actionButton("draw_test", "Pick the test records", class = "btn-primary btn-block")
            )),
            shiny::div(
              class = "wide",
              shiny::uiOutput("test_info"),
              show_if("has_test", section("Show the test set", DT::DTOutput("test_preview"))),
              show_if("has_test_answers", shiny::actionLink("delete_test", "Delete the test results and start over"))
            )
          )
        )
      ),

      #.........................................
      # 4. Try prompts: write, test, compare and choose ----
      #.........................................
      step_page(
        "prompts",
        paste(
          "Write a prompt and press \"Test this prompt\". Improve it and test again as often as you like.",
          "When you are happy with one, press \"Use this prompt\"."
        ),
        show_unless("has_test", first_do("Pick the test records first.", "testset")),
        show_if(
          "has_test",
          shiny::div(
            class = "columns",

            # What you do: write a prompt and test it
            shiny::div(class = "half", box(
              title = "1. Write and test a prompt",
              shiny::textAreaInput(
                "prompt", NULL, width = "100%", rows = 8,
                placeholder = "Describe the review and the criteria a study must meet."
              ),
              shiny::selectizeInput(
                "model", "Model", app$.screening_models("gpt"),
                selected = engines$gpt$default_model
              ),
              shiny::uiOutput("prompt_cost"),
              shiny::actionButton("test_prompt", "Test this prompt", class = "btn-primary btn-lg btn-block"),
              section(
                "Write a prompt from my protocol",
                shiny::p(class = "muted", paste(
                  "The AI reads your protocol (a Word, PDF or text file) and writes a prompt for you.",
                  "Your protocol is sent to the AI company. It takes about a minute and costs a few cents.",
                  "Works with OpenAI (gpt) only for now."
                )),
                shiny::fileInput("protocol_file", NULL, accept = c(".docx", ".pdf", ".txt"), buttonLabel = "Choose protocol"),
                shiny::actionButton("build_from_protocol", "Write the prompt", class = "btn-default btn-block")
              ),
              section(
                "More settings",
                shiny::fileInput("prompt_file", "Load the prompt from a Word file", accept = ".docx"),
                show_if(
                  "engine_reasoning",
                  shiny::selectInput(
                    "reasoning_effort", "Reasoning effort (higher costs more)", c("low", "medium", "high"),
                    selected = app$.screening_defaults$reasoning_effort, selectize = FALSE
                  )
                ),
                shiny::numericInput("reps", "Repetitions per record (1 to 10)", 1, min = 1, max = 10, step = 1),
                shiny::p(class = "muted", paste(
                  "With more than 1, a record is included if any repetition includes it.",
                  "The cost grows with the number."
                )),
                shiny::checkboxInput(
                  "overinclusive", "Let the model answer uncertain (counts as include)",
                  app$.screening_defaults$overinclusive
                ),
                shiny::checkboxInput(
                  "confidence", "Ask how confident the model is (0 to 100)",
                  app$.screening_defaults$confidence
                )
              )
            )),

            # What you see: how the prompt did, and the one choice to make
            shiny::div(class = "half", box(
              title = "2. See how it did",
              show_unless(
                "has_runs",
                shiny::p(class = "hint", "Test a prompt, and you will see how well it agrees with you here.")
              ),
              show_if(
                "has_runs",
                shiny::selectInput("run", "Prompt", character(0)),
                shiny::uiOutput("compare_overview"),
                show_if(
                  "has_results",
                  shiny::actionButton("choose_run", "Use this prompt", class = "btn-success btn-lg btn-block")
                )
              )
            ))
          ),

          # Everything else is out of the way until it is needed
          show_if(
            "has_runs",
            section(
              "All prompts side by side",
              shiny::tableOutput("run_list"),
              show_if("has_unfinished", shiny::actionButton("screen_test", "Retry the unfinished records")),
              show_if(
                "has_results",
                shiny::tableOutput("comparison"),
                shiny::p(class = "muted", paste(
                  "Recall: share of your included studies that the AI also includes.",
                  "Specificity: share of your excluded studies that the AI also excludes.",
                  "Missed: you included, the AI excluded. Extra: the opposite."
                ))
              )
            ),
            show_if(
              "has_results",
              section(
                "Where the AI disagrees with you",
                DT::DTOutput("test_disagreements"),
                shiny::p(shiny::actionButton("get_reasons", "Ask the AI why (costs a little)")),
                shiny::uiOutput("test_report")
              )
            ),
            section(
              "More options",
              shiny::h4("The prompt"),
              shiny::uiOutput("run_detail"),
              shiny::actionButton("delete_run", "Delete this prompt"),
              shiny::h4("Agreement between each pair (kappa)"),
              shiny::uiOutput("kappa_detail"),
              shiny::uiOutput("analysis_box"),
              shiny::h4("Check the chosen prompt on new records"),
              shiny::p(
                "The best prompt tends to look too good on the records it was tuned on.",
                "This screens records that are not in the test set. First press \"Use this prompt\"."
              ),
              shiny::actionButton("run_check", "Screen a fresh sample"),
              shiny::tableOutput("check_table")
            )
          )
        )
      ),

      #.........................................
      # 5. Screen everything and see the results on one page ----
      #.........................................

      step_page(
        "results",
        "Screen every record with the prompt you chose. When it is done, see the results and download them.",
        show_unless("has_chosen", first_do("Choose a prompt first.", "prompts")),
        show_if(
          "has_chosen",
          shiny::uiOutput("full_info"),
          shiny::p(
            shiny::actionButton("start_full", "Screen all records", class = "btn-primary btn-lg"),
            " ",
            show_if("has_full", shiny::actionLink("delete_full", "Delete the full screening"))
          )
        ),
        show_if("has_project", shiny::uiOutput("export_panel")),
        show_if(
          "has_full",
          shiny::uiOutput("results_info"),
          box(
            shiny::tabsetPanel(
              shiny::tabPanel(
                "Compared with your decisions",
                shiny::tableOutput("full_performance"),
                shiny::uiOutput("full_analysis_box")
              ),
              shiny::tabPanel(
                "Disagreements",
                DT::DTOutput("full_disagreements"),
                shiny::p(shiny::actionButton("get_reasons_full", "Ask the AI why (costs a little)")),
                shiny::uiOutput("full_report")
              ),
              shiny::tabPanel("Agreement (kappa)", shiny::uiOutput("full_kappa_detail"))
            )
          )
        )
      )
    )
  ),

  # Always visible: Back and Continue
  shiny::div(class = "bottombar", shiny::div(class = "inner", shiny::uiOutput("footer")))
)

#.........................................
# Server ----
#.........................................

server <- function(input, output, session) {

  # The open project and its file. Both are NULL until one is opened or created.
  opened <- !is.null(start_path) && file.exists(start_path)
  path <- shiny::reactiveVal(if (opened) start_path)
  project <- shiny::reactiveVal(if (opened) app$.load_screening_project(start_path))

  notify <- function(text, type = "error") shiny::showNotification(text, type = type)

  # Change the project file and show the new version. Returns TRUE if it worked.
  change_project <- function(change) {
    res <- tryCatch(app$.update_screening_project(path(), change), error = function(e) e)
    if (inherits(res, "error")) {
      notify(conditionMessage(res))
      return(FALSE)
    }
    project(res)
    TRUE
  }

  ai_running <- shiny::reactiveVal(FALSE)
  ai_message <- shiny::reactiveVal(NULL)
  analysis_running <- shiny::reactiveVal(FALSE)
  analysis_message <- shiny::reactiveVal(NULL)

  # Ask before deleting paid answers
  pending <- shiny::reactiveVal(NULL)
  confirm <- function(text, change) {
    pending(change)
    shiny::showModal(shiny::modalDialog(
      text,
      footer = shiny::tagList(
        shiny::modalButton("Cancel"),
        shiny::actionButton("confirm_delete", "Delete", class = "btn-danger")
      )
    ))
  }
  shiny::observeEvent(input$confirm_delete, {
    change <- pending()
    shiny::req(change, !ai_running())
    change_project(change)
    pending(NULL)
    ai_message(NULL)
    shiny::removeModal()
  })

  #.........................................
  # 1. Choose AI and API key ----
  #.........................................

  # The AI chosen in this window, and where its API key comes from: "env" (the key
  # saved on this computer), "new" (typed in) or "none" (the AI needs no key).
  # Keys are only kept while the window is open and are never saved in the project.
  chosen_engine <- shiny::reactiveVal(NULL)
  key_mode <- shiny::reactiveVal(NULL)

  needs_key <- function(engine) engines[[engine]]$needs_key

  # The key saved on this computer for the chosen AI ("" if there is none)
  env_key <- shiny::reactive({
    shiny::req(chosen_engine())
    app$.engine_env_key(chosen_engine())
  })

  # The API key to use for an AI. For the AI chosen in step 1 it is what was chosen
  # there (and "" if nothing was chosen yet, or if a new key was asked for but not
  # typed). Prompts of any other AI use the key saved on this computer.
  key_for <- function(engine) {
    if (!needs_key(engine)) return("")
    if (identical(chosen_engine(), engine)) {
      return(switch(
        or_default(key_mode(), "unset"),
        new = or_default(input$api_key, ""),
        env = app$.engine_env_key(engine),
        ""
      ))
    }
    app$.engine_env_key(engine)
  }

  ai_ready <- shiny::reactive({
    engine <- chosen_engine()
    if (is.null(engine)) return(FALSE)
    if (!needs_key(engine)) return(TRUE)
    (identical(key_mode(), "env") && nzchar(env_key())) ||
      (identical(key_mode(), "new") && isTRUE(nzchar(trimws(input$api_key))))
  })

  # Only some AIs have a reasoning effort
  has_reasoning <- shiny::reactive(
    !is.null(chosen_engine()) && isTRUE(engines[[chosen_engine()]]$reasoning)
  )
  output$engine_reasoning <- shiny::reactive(has_reasoning())
  shiny::outputOptions(output, "engine_reasoning", suspendWhenHidden = FALSE)

  output$engine_cards <- shiny::renderUI({
    shiny::div(class = "engine-grid", lapply(names(engines), function(id) {
      shiny::tags$button(
        type = "button",
        class = paste("engine-card", if (identical(chosen_engine(), id)) "selected"),
        onclick = sprintf("send('pick_engine', '%s')", id),
        shiny::div(class = "engine-name", engines[[id]]$label),
        shiny::div(class = "engine-fun", paste0(engines[[id]]$fun, "()"))
      )
    }))
  })

  shiny::observeEvent(input$pick_engine, {
    engine <- input$pick_engine
    shiny::req(engine %in% names(engines))
    if (ai_running()) return(notify("Wait until the screening is finished to change the AI."))

    chosen_engine(engine)
    key_mode(
      if (!needs_key(engine)) {
        "none"
      } else if (nzchar(app$.engine_env_key(engine))) {
        NULL # The user chooses
      } else {
        "new"
      }
    )

    # The models of this AI. Ollama has no list: its models are installed on the computer.
    models <- app$.screening_models(engine)
    shiny::updateSelectizeInput(
      session, "model", choices = models, selected = engines[[engine]]$default_model,
      options = list(create = length(models) == 0)
    )
  })

  shiny::observeEvent(input$pick_key_mode, {
    shiny::req(input$pick_key_mode %in% c("env", "new"), chosen_engine())
    key_mode(input$pick_key_mode)
  })

  output$key_panel <- shiny::renderUI({
    engine <- chosen_engine()
    shiny::req(engine)
    info <- engines[[engine]]

    if (!info$needs_key) {
      return(box(
        title = "No API key needed",
        shiny::p(paste0(
          info$label, " runs on your computer. Make sure Ollama is running before you screen."
        ))
      ))
    }

    choice <- function(mode, label) {
      shiny::tags$button(
        type = "button",
        class = paste("btn btn-lg", if (identical(key_mode(), mode)) "btn-primary" else "btn-default"),
        onclick = sprintf("send('pick_key_mode', '%s')", mode),
        label
      )
    }

    saved <- env_key()
    box(
      title = paste("API key for", info$label),
      if (nzchar(saved)) {
        shiny::tagList(
          shiny::p(
            "A key is already saved on this computer (",
            shiny::code(info$env_var), "). Which key do you want to use?"
          ),
          shiny::div(
            class = "choice-row",
            choice("env", paste0("Use the saved key (ends in ", substring(saved, max(1, nchar(saved) - 3)), ")")),
            choice("new", "Type a new key")
          )
        )
      } else {
        shiny::p("No key is saved on this computer (", shiny::code(info$env_var), "). Type your key below.")
      },
      if (identical(key_mode(), "new")) {
        shiny::tagList(
          shiny::passwordInput("api_key", "API key", width = "100%"),
          shiny::p(class = "muted", "The key is only used while this window is open. It is never saved.")
        )
      } else if (identical(key_mode(), "env")) {
        shiny::p(class = "muted", "The saved key is used. It is never copied into the project file.")
      }
    )
  })

  #.........................................
  # Steps ----
  #.........................................

  # What has been done so far
  state <- shiny::reactive({
    p <- project()
    s <- list(
      project = !is.null(p), test = FALSE, test_answers = FALSE, runs = FALSE,
      unfinished = FALSE, results = FALSE, chosen = FALSE, full = FALSE, full_done = FALSE
    )
    if (is.null(p)) return(s)

    s$test <- length(p$test_ids) > 0
    s$test_answers <- any(p$answers$stage %in% c("test", "check"))
    s$runs <- nrow(p$runs) > 0
    left <- vapply(p$runs$run_id, function(id) length(app$.missing_ids(p, "test", id)), integer(1))
    s$unfinished <- s$test && any(left > 0)
    s$results <- s$test && any(p$answers$stage == "test")
    s$chosen <- !is.null(p$chosen)
    s$full <- s$chosen && any(p$answers$stage == "full")
    s$full_done <- s$full && length(app$.missing_ids(p, "full", p$chosen$run_id)) == 0
    s
  })

  done <- shiny::reactive({
    s <- state()
    c(ai = ai_ready(), data = s$project, testset = s$test, prompts = s$chosen, results = FALSE)
  })

  current <- shiny::reactiveVal("ai")

  show_step <- function(id) {
    current(id)
    shiny::updateTabsetPanel(session, "tabs", selected = id)
  }

  # An opened project is shown at the first step that is not done
  show_first_open_step <- function() show_step(shiny::isolate(names(which(!done()))[1]))
  show_first_open_step()

  shiny::observeEvent(input$goto, {
    shiny::req(input$goto %in% names(steps))
    # Old messages belong to the step that is left
    if (!ai_running()) ai_message(NULL)
    if (!analysis_running()) analysis_message(NULL)
    show_step(input$goto)
  })

  output$stepper <- shiny::renderUI({
    shiny::div(class = "stepper", lapply(seq_along(steps), function(i) {
      id <- names(steps)[i]
      shiny::tags$button(
        type = "button",
        class = paste("step", if (done()[[id]]) "done", if (current() == id) "current"),
        onclick = sprintf("goStep('%s')", id),
        shiny::span(class = "number", if (done()[[id]] && current() != id) "\u2713" else i),
        shiny::span(steps[[id]])
      )
    }))
  })

  # Which parts of the pages are shown
  flags <- c("project", "test", "test_answers", "runs", "unfinished", "results", "chosen", "full")
  for (flag in flags) {
    local({
      name <- flag
      output[[paste0("has_", name)]] <- shiny::reactive({
        # No retry button while the AI is still working
        state()[[name]] && !(name == "unfinished" && ai_running())
      })
      shiny::outputOptions(output, paste0("has_", name), suspendWhenHidden = FALSE)
    })
  }

  # The Back and Continue buttons, always visible at the bottom of the window
  footer_hints <- c(
    ai = "Choose an AI and its API key to continue.",
    data = "Open or create a project to continue.",
    testset = "Pick the test records to continue.",
    prompts = "Test a prompt and press \"Use this prompt\" to continue.",
    results = ""
  )
  output$footer <- shiny::renderUI({
    id <- current()
    i <- match(id, names(steps))
    shiny::div(
      class = "footer-row",
      if (i > 1) go_button(names(steps)[i - 1], "\u2190 Back", "btn-default") else shiny::span(),
      if (id == "results") {
        shiny::span()
      } else if (done()[[id]]) {
        go_button(names(steps)[i + 1], paste0("Continue: ", steps[[i + 1]], " \u2192"))
      } else {
        shiny::span(class = "hint", footer_hints[[id]])
      }
    )
  })

  #.........................................
  # 2. Your records ----
  #.........................................

  uploads <- shiny::reactiveVal(list()) # Files that are read, but not yet saved
  problem <- shiny::reactiveVal(NULL)
  closed <- shiny::reactiveVal(0) # Counts closed projects, to empty the file fields

  # The project file that the folder and name fields point to, or why there is none
  location <- shiny::reactive({
    tryCatch(
      app$.project_path(
        or_default(input$project_folder, start_folder), or_default(input$project_name, start_name)
      ),
      error = function(e) e
    )
  })
  location_ok <- function() !inherits(location(), "error")

  output$is_saved <- shiny::reactive(
    is.null(project()) && location_ok() && file.exists(location())
  )
  output$is_new <- shiny::reactive(
    is.null(project()) && location_ok() && !file.exists(location())
  )
  shiny::outputOptions(output, "is_saved", suspendWhenHidden = FALSE)
  shiny::outputOptions(output, "is_new", suspendWhenHidden = FALSE)

  output$location_info <- shiny::renderUI({
    shiny::req(is.null(project()))
    if (!location_ok()) return(warning_box(conditionMessage(location())))
    if (file.exists(location())) {
      shiny::p("A saved project with this name exists: ", shiny::strong(location()))
    } else {
      shiny::p(class = "muted", paste("A new project will be saved as", location()))
    }
  })

  # The browse menu for the project folder
  browsing <- shiny::reactiveVal(start_folder) # The folder shown in the menu

  browse_to <- function(folder) {
    if (dir.exists(folder)) browsing(normalizePath(folder, winslash = "/"))
  }

  shiny::observeEvent(input$browse_folder, {
    # Start in the folder of the field, if there is one
    typed <- app$.clean_folder(or_default(input$project_folder, start_folder))
    browse_to(if (dir.exists(typed)) typed else start_folder)
    shiny::showModal(shiny::modalDialog(
      title = "Choose a folder",
      shiny::uiOutput("browser"),
      footer = shiny::tagList(
        shiny::modalButton("Cancel"),
        shiny::actionButton("browse_use", "Use this folder", class = "btn-primary")
      )
    ))
  })

  output$browser <- shiny::renderUI({
    folder <- browsing()
    # A button that sends its value to the server
    pick <- function(input_id, value, class = NULL) {
      shiny::tags$button(
        type = "button", class = class, `data-value` = value,
        onclick = sprintf(
          "Shiny.setInputValue('%s', this.dataset.value, {priority: 'event'})", input_id
        ),
        value
      )
    }
    inside <- app$.subfolders(folder)
    shiny::tagList(
      shiny::p(shiny::strong(folder)),
      shiny::p(
        shiny::actionButton("browse_up", "↑ Up one level"),
        lapply(app$.drives(), pick, input_id = "browse_drive", class = "btn btn-default")
      ),
      if (length(inside) == 0) {
        shiny::p(class = "muted", "There are no folders in this folder.")
      } else {
        shiny::div(class = "folder-list", lapply(inside, pick, input_id = "browse_into"))
      }
    )
  })

  shiny::observeEvent(input$browse_up, browse_to(dirname(browsing())))
  shiny::observeEvent(input$browse_into, browse_to(file.path(browsing(), input$browse_into)))
  shiny::observeEvent(input$browse_drive, browse_to(input$browse_drive))

  shiny::observeEvent(input$browse_use, {
    shiny::updateTextInput(session, "project_folder", value = browsing())
    shiny::removeModal()
  })

  # List the saved files of the folder
  shiny::observe({
    shiny::req(is.null(project()))
    folder <- trimws(or_default(input$project_folder, start_folder))
    files <- if (dir.exists(folder)) list.files(folder, "\\.rds$", ignore.case = TRUE)
    shiny::updateSelectInput(
      session, "saved_project",
      choices = c("Choose..." = "", stats::setNames(files, files)), selected = ""
    )
  })

  shiny::observeEvent(input$saved_project, {
    shiny::req(nzchar(input$saved_project))
    shiny::updateTextInput(session, "project_name", value = input$saved_project)
  })

  shiny::observeEvent(input$open_project, {
    shiny::req(is.null(project()), location_ok(), file.exists(location()))
    problem(NULL)
    res <- tryCatch(app$.load_screening_project(location()), error = function(e) e)
    if (inherits(res, "error")) {
      problem(conditionMessage(res))
    } else {
      path(location())
      project(res)
      uploads(list())
      show_first_open_step()
    }
  })

  output$project_bar <- shiny::renderUI({
    shiny::req(project())
    shiny::p(
      class = "muted", paste("Project:", path()), " · ",
      shiny::actionLink("close_project", "Open or create another")
    )
  })

  shiny::observeEvent(input$close_project, {
    if (ai_running() || analysis_running()) {
      return(notify("Wait until the screening or analysis is finished."))
    }
    project(NULL)
    path(NULL)
    uploads(list())
    problem(NULL)
    ai_message(NULL)
    analysis_message(NULL)
    pending(NULL)
    waiting <<- NULL
    closed(shiny::isolate(closed()) + 1)
    shiny::updateTextAreaInput(session, "prompt", value = "")
    show_step("data")
  })

  output$file_pickers <- shiny::renderUI({
    closed()
    shiny::div(
      class = "columns",
      shiny::div(class = "half", box(
        title = "Either: RIS files",
        shiny::fileInput("ris_excluded", "Records you excluded", accept = ".ris"),
        shiny::fileInput("ris_included", "Records you included", accept = ".ris"),
        shiny::fileInput("ris_new", "Records nobody has screened (optional)", accept = ".ris")
      )),
      shiny::div(class = "half", box(
        title = "Or: one data file",
        shiny::p(
          "An .rds file with the columns title, abstract and human_code",
          "(1 = included, 0 = excluded, empty = not screened)."
        ),
        shiny::fileInput("data_file", NULL, accept = ".rds")
      ))
    )
  })

  lapply(names(app$.screening_sources), function(source) {
    input_id <- paste0("ris_", source)
    shiny::observeEvent(input[[input_id]], {
      problem(NULL)
      res <- shiny::withProgress(
        message = "Reading file...",
        tryCatch(app$.read_screening_ris(input[[input_id]]$datapath), error = function(e) e)
      )
      # RIS files replace a data file that was chosen before
      files <- Filter(function(f) !isTRUE(f$from_data), uploads())
      if (inherits(res, "error")) {
        files[[source]] <- NULL
        problem(paste0(input[[input_id]]$name, ": ", conditionMessage(res)))
      } else {
        files[[source]] <- c(res, list(name = input[[input_id]]$name))
      }
      uploads(files)
    })
  })

  # One data file replaces any RIS files
  shiny::observeEvent(input$data_file, {
    problem(NULL)
    res <- shiny::withProgress(
      message = "Reading file...",
      tryCatch(app$.read_screening_data(input$data_file$datapath), error = function(e) e)
    )
    if (inherits(res, "error")) {
      uploads(list())
      problem(paste0(input$data_file$name, ": ", conditionMessage(res)))
    } else {
      uploads(lapply(res, function(refs) {
        list(refs = refs, name = input$data_file$name, from_data = TRUE)
      }))
    }
  })

  loaded_records <- shiny::reactive({
    if (!is.null(project())) return(project()$records)
    files <- uploads()
    files <- files[intersect(names(app$.screening_sources), names(files))]
    if (length(files) > 0) app$.screening_records(lapply(files, `[[`, "refs"))
  })

  output$has_records <- shiny::reactive(!is.null(loaded_records()))
  shiny::outputOptions(output, "has_records", suspendWhenHidden = FALSE)

  output$load_summary <- shiny::renderUI({
    r <- loaded_records()

    counts <- if (!is.null(r)) {
      without_abstract <- sum(r$abstract == "")
      duplicated <- app$.duplicated_ids(r)
      shiny::tagList(
        tiles(
          tile(nrow(r), "records"),
          tile(sum(r$source == "included"), "included by you"),
          tile(sum(r$source == "excluded"), "excluded by you"),
          tile(sum(r$source == "new"), "not screened")
        ),
        if (without_abstract > 0) {
          warning_box(paste("Records without an abstract, which the AI will not screen:", without_abstract))
        },
        if (duplicated > 0) warning_box(paste("IDs that appear more than once:", duplicated))
      )
    }

    next_action <- if (!is.null(project())) {
      shiny::p(class = "muted", "Everything is saved automatically in the project file.")
    } else if (all(c("excluded", "included") %in% names(uploads()))) {
      if (location_ok() && !file.exists(location())) {
        shiny::p(shiny::actionButton("create", "Create project", class = "btn-success btn-lg"))
      } else {
        shiny::p(class = "hint", "To create a project with these files, write a new project name above.")
      }
    } else if (!is.null(r)) {
      shiny::p(class = "hint", "Both included and excluded records are needed.")
    }

    shiny::tagList(
      if (!is.null(problem())) shiny::div(class = "alert alert-danger", problem()),
      lapply(unlist(lapply(uploads(), `[[`, "warnings")), warning_box),
      counts,
      next_action
    )
  })

  shiny::observeEvent(input$create, {
    files <- uploads()
    shiny::req(is.null(project()), location_ok(), all(c("excluded", "included") %in% names(files)))
    problem(NULL)

    file <- location()
    res <- tryCatch(
      app$.create_screening_project(
        lapply(files, `[[`, "refs"), vapply(files, `[[`, character(1), "name"), file
      ),
      error = function(e) e
    )
    if (inherits(res, "error")) {
      problem(conditionMessage(res))
    } else {
      path(file)
      project(res)
      uploads(list())
    }
  })

  shiny::observeEvent(input$reviewer_file, {
    if (is.null(project())) return(notify("Create the project first."))
    decisions <- tryCatch(
      app$.read_reviewer_file(input$reviewer_file$datapath, input$reviewer_file$name),
      error = function(e) e
    )
    if (inherits(decisions, "error")) return(notify(conditionMessage(decisions)))
    change_project(function(p) app$.add_reviewer_decisions(p, decisions))
  })

  output$reviewer_picker <- shiny::renderUI({
    closed()
    shiny::fileInput("reviewer_file", NULL, accept = c(".csv", ".xlsx"))
  })

  output$reviewer_info <- shiny::renderUI({
    shiny::req(project())
    shiny::p(shiny::strong(paste(
      "Records with both reviewers' decisions:", sum(app$.has_both_reviewers(project()$records))
    )))
  })

  output$preview <- DT::renderDT({
    shiny::req(loaded_records())
    DT::datatable(
      app$.screening_preview(loaded_records()),
      rownames = FALSE, selection = "none", options = list(pageLength = 10)
    )
  })

  #.........................................
  # 3. Test set ----
  #.........................................

  shiny::observeEvent(input$test_size, {
    size <- suppressWarnings(as.numeric(input$test_size))
    shiny::req(!is.na(size))
    shiny::updateNumericInput(session, "test_included", value = max(1, round(size / 4)))
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$draw_test, {
    if (is.null(project())) return(notify("Load your records first."))
    shiny::req(!ai_running())
    change_project(function(p) {
      app$.set_test_set(p, as.numeric(input$test_size), input$test_included, input$reviewed_only)
    })
  })

  shiny::observeEvent(input$delete_test, {
    shiny::req(project(), !ai_running())
    confirm(
      "Delete all answers for the test set and the fresh sample? Screening them again costs money.",
      app$.delete_test_answers
    )
  })

  output$test_info <- shiny::renderUI({
    p <- project()
    shiny::req(p)
    if (length(p$test_ids) == 0) return(box(shiny::p("No test set yet. Choose the size and click Pick the test records.")))

    test <- p$records[p$test_ids, ]
    included <- sum(test$human == 1)
    shiny::tagList(
      tiles(
        tile(nrow(test), "records in the test set"),
        tile(included, "of them included by you"),
        tile(sum(app$.has_both_reviewers(test)), "with both reviewers' decisions")
      ),
      if (included < 10) warning_box("With fewer than 10 included records, recall is very uncertain.")
    )
  })

  output$test_preview <- DT::renderDT({
    shiny::req(project(), length(project()$test_ids) > 0)
    DT::datatable(
      app$.screening_preview(project()$records[project()$test_ids, ]),
      rownames = FALSE, selection = "none"
    )
  })

  #.........................................
  # AI requests ----
  #.........................................

  # A task is a set of records to screen with one prompt. The tasks are sent in
  # chunks, so the screening can be stopped and answers are saved along the way.
  task <- function(p, stage, run_id, type = "answers") {
    ids <- if (type == "answers") {
      app$.missing_ids(p, stage, run_id)
    } else {
      rows <- app$.disagreements(p, stage, run_id)
      rows$studyid[!nzchar(rows$reason)]
    }
    list(type = type, stage = stage, run_id = run_id, ids = ids)
  }

  task_reps <- function(p, t) if (t$type == "reasons") 1 else app$.get_run(p, t$run_id)$reps

  task_cost <- function(p, t) app$.approximate_cost(p, t$run_id, t$ids, reps = task_reps(p, t))

  # Number of records in a task that still have no answer
  task_left <- function(p, t) {
    done_ids <- if (t$type == "answers") {
      app$.stage_answers(p, t$stage, t$run_id)$studyid
    } else {
      p$reasons$studyid[p$reasons$stage == t$stage & p$reasons$run_id == t$run_id]
    }
    sum(!t$ids %in% done_ids)
  }

  ai_job <- NULL       # The chunk that is running
  ai_queue <- list()   # Tasks with records that are not sent yet
  ai_tasks <- list()   # All tasks of this run
  ai_stop <- FALSE
  ai_keys <- list()    # The API key of each AI used in this run
  waiting <- NULL     # Tasks that wait for the cost to be accepted

  start_next_chunk <- function() {
    t <- ai_queue[[1]]
    ids <- utils::head(t$ids, getOption("AIscreenR.screening_chunk_size", 25))
    ai_queue[[1]]$ids <<- setdiff(t$ids, ids)
    if (length(ai_queue[[1]]$ids) == 0) ai_queue[[1]] <<- NULL

    p <- shiny::isolate(project())
    run <- app$.get_run(p, t$run_id)
    reasons <- t$type == "reasons"
    ai_job <<- list(
      task = t,
      future = app$.start_chunk(
        p$records[ids, c("studyid", "title", "abstract")], run$prompt, run$model,
        task_reps(p, t), t$rpm, reasons, ai_keys[[run$engine]],
        run$reasoning_effort, run$overinclusive, run$confidence, engine = run$engine
      )
    )
  }

  end_ai_run <- function(text) {
    ai_job <<- NULL
    ai_queue <<- list()
    ai_tasks <<- list()
    ai_keys <<- list() # Forget the API keys
    ai_message(text)
    ai_running(FALSE)
    # Also print the total price in the R console
    price <- shiny::isolate(project())$price
    base::message(text, " Total price: ", app$.format_price(price))
  }

  start_screening <- function(tasks, accepted = FALSE) {
    p <- project()
    shiny::req(p, !ai_running())
    ai_message(NULL)

    tasks <- Filter(function(t) length(t$ids) > 0, tasks)
    if (length(tasks) == 0) {
      ai_message("There is nothing new to screen.")
      return()
    }

    # The price of some models (e.g. in Ollama) is not known, and is left out
    cost <- sum(vapply(tasks, function(t) task_cost(p, t), numeric(1)), na.rm = TRUE)
    if (cost > 15 && !accepted) {
      waiting <<- tasks
      shiny::showModal(shiny::modalDialog(
        title = "Accept the cost?",
        paste0("The approximate cost is $", signif(cost, 2), "."),
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton("accept_cost", "Start screening", class = "btn-primary")
        )
      ))
      ai_message(paste0("Waiting for you to accept the cost of about $", signif(cost, 2), "."))
      return()
    }

    # Each prompt is screened with the AI it was written for, so each needs its key
    runs_used <- lapply(tasks, function(t) app$.get_run(p, t$run_id))
    keys <- list()
    for (engine in unique(vapply(runs_used, function(run) run$engine, character(1)))) {
      keys[[engine]] <- key_for(engine)
      if (needs_key(engine) && !nzchar(keys[[engine]])) {
        ai_message(paste0(
          "No API key found for ", engines[[engine]]$label,
          ". Go back to step 1 (Choose AI) and choose or type a key."
        ))
        return()
      }
    }

    # Only OpenAI has a request limit that can be looked up. The other AIs use the default.
    rpm <- list()
    for (i in seq_along(tasks)) {
      run <- runs_used[[i]]
      if (run$engine == "gpt") {
        if (is.null(rpm[[run$model]])) rpm[[run$model]] <- app$.request_rpm(run$model, keys$gpt)
        tasks[[i]]$rpm <- rpm[[run$model]]
      } else {
        tasks[[i]]$rpm <- 10000
      }
    }

    ai_tasks <<- tasks
    ai_queue <<- tasks
    ai_keys <<- keys
    ai_stop <<- FALSE
    started <- tryCatch(start_next_chunk(), error = function(e) e)
    if (inherits(started, "error")) {
      end_ai_run(conditionMessage(started))
    } else {
      ai_running(TRUE)
    }
  }

  shiny::observeEvent(input$accept_cost, {
    shiny::req(waiting)
    tasks <- waiting
    waiting <<- NULL
    shiny::removeModal()
    start_screening(tasks, accepted = TRUE)
  })

  # Check twice a second whether the current chunk is done
  shiny::observe({
    shiny::req(ai_running())
    shiny::invalidateLater(500)

    shiny::isolate({
      if (is.null(ai_job) || !future::resolved(ai_job$future)) return()

      t <- ai_job$task
      result <- app$.chunk_result(ai_job$future)
      saved <- change_project(function(p) {
        p <- if (t$type == "answers") {
          app$.add_answers(p, t$stage, t$run_id, result$answers)
        } else {
          app$.add_reasons(p, t$stage, t$run_id, result$answers)
        }
        app$.add_price(p, result$price)
      })
      n_good <- if (is.null(result$answers)) 0 else nrow(result$answers)

      if (!saved) {
        end_ai_run("The AI answers could not be saved.")
      } else if (n_good == 0) {
        end_ai_run(paste("Stopped, because no record in a chunk got all its answers:", result$error))
      } else if (ai_stop) {
        end_ai_run("Stopped.")
      } else if (length(ai_queue) == 0) {
        left <- sum(vapply(ai_tasks, function(t) task_left(project(), t), numeric(1)))
        end_ai_run(if (left == 0) {
          "AI screening is done."
        } else {
          paste(left, "records got no answer. Start again to retry them.")
        })
      } else {
        started <- tryCatch(start_next_chunk(), error = function(e) e)
        if (inherits(started, "error")) end_ai_run(conditionMessage(started))
      }
    })
  })

  # Progress, messages and price, shown on every step
  output$status <- shiny::renderUI({
    p <- project()
    price <- if (!is.null(p) && p$price > 0) {
      paste("Total price so far:", app$.format_price(p$price))
    }

    if (ai_running()) {
      total <- sum(vapply(ai_tasks, function(t) length(t$ids), numeric(1)))
      left <- sum(vapply(ai_tasks, function(t) task_left(p, t), numeric(1)))
      return(shiny::div(
        class = "alert alert-info",
        shiny::strong(paste0("The AI is screening: ", total - left, " of ", total, " done.")),
        " Keep this window open. ",
        shiny::actionButton("stop", "Stop", class = "btn-sm"),
        shiny::div(class = "progress", shiny::div(
          class = "progress-bar progress-bar-striped active",
          style = paste0("width: ", max(2, round(100 * (total - left) / total)), "%")
        )),
        shiny::div(class = "muted", price)
      ))
    }

    if (!is.null(ai_message())) {
      shiny::div(class = "alert alert-info", ai_message(), shiny::div(class = "muted", price))
    } else if (!is.null(price)) {
      shiny::p(class = "muted", price)
    }
  })

  shiny::observeEvent(input$stop, {
    ai_stop <<- TRUE
    ai_message("Stopping after the current chunk.")
  })

  #.........................................
  # solve_or_guess() ----
  #.........................................

  analysis_job <- NULL
  analysis_input <- NULL

  # `wanted` is a list of stages and prompts
  start_analysis <- function(wanted) {
    p <- project()
    shiny::req(p, !analysis_running())
    analysis_message(NULL)

    data <- list()
    for (w in wanted) {
      decisions <- app$.analysis_data(p, w$stage, w$run_id)
      if (!is.null(decisions) && is.null(app$.analysis_result(p, w$stage, w$run_id))) {
        data[[app$.analysis_key(w$stage, w$run_id)]] <- decisions
      }
    }
    if (length(data) == 0) {
      analysis_message(paste(
        "Nothing new to analyse. It needs AI answers for records with both reviewers' decisions."
      ))
      return()
    }

    job <- tryCatch(
      app$.start_analysis(data, getOption("AIscreenR.screening_B", 200)),
      error = function(e) e
    )
    if (inherits(job, "error")) {
      analysis_message(conditionMessage(job))
    } else {
      analysis_job <<- job
      analysis_input <<- data
      analysis_running(TRUE)
    }
  }

  shiny::observe({
    shiny::req(analysis_running())
    shiny::invalidateLater(500)

    shiny::isolate({
      if (!future::resolved(analysis_job)) return()
      fit <- tryCatch(suppressWarnings(future::value(analysis_job)), error = function(e) e)

      if (inherits(fit, "error")) {
        analysis_message(paste("The analysis failed:", conditionMessage(fit)))
      } else {
        data <- analysis_input
        change_project(function(p) {
          for (key in names(fit)) p$analysis[[key]] <- list(data = data[[key]], summary = fit[[key]])
          p
        })
        failed <- Filter(is.character, fit)
        if (length(failed) > 0) analysis_message(paste("The analysis failed:", failed[[1]]))
      }
      analysis_job <<- NULL
      analysis_running(FALSE)
    })
  })

  # The button for solve_or_guess(), or why it cannot be used
  analysis_ui <- function(button) {
    shiny::req(project())
    if (!any(app$.has_both_reviewers(project()$records))) {
      return(shiny::p(class = "muted", paste(
        "To also use solve_or_guess(), add the two reviewers' decisions in step 2 (Your records)."
      )))
    }
    shiny::tagList(
      if (!is.null(analysis_message())) shiny::div(class = "alert alert-info", analysis_message()),
      if (analysis_running()) {
        shiny::p(shiny::strong("Running solve_or_guess(). This can take a few minutes."))
      } else {
        shiny::actionButton(button, "Add solve_or_guess() results")
      }
    )
  }
  output$analysis_box <- shiny::renderUI(analysis_ui("run_analysis"))
  output$full_analysis_box <- shiny::renderUI(analysis_ui("run_analysis_full"))

  # The agreement between each pair, from a saved analysis
  kappa_ui <- function(p, stage, run_id) {
    summary <- app$.analysis_result(p, stage, run_id)
    if (!is.list(summary)) {
      return(shiny::p("Shown after the solve_or_guess() results are added."))
    }
    kappa <- summary$pairwise_kappa
    shiny::tagList(
      shiny::p(paste("Bootstrap repeats:", summary$B)),
      shiny::tags$ul(lapply(seq_len(nrow(kappa)), function(i) {
        shiny::tags$li(sprintf(
          "%s and %s: %.2f (%d records)",
          kappa$rater_a[i], kappa$rater_b[i], kappa$kappa[i], kappa$n_overlap[i]
        ))
      }))
    )
  }

  #.........................................
  # Disagreements and report ----
  #.........................................

  disagreement_table <- function(rows) {
    # The reason is shown in full and gets the most room. The abstract is shortened.
    shown <- data.frame(
      studyid = rows$studyid,
      title = rows$title,
      you = app$.decision_label(rows$human),
      ai = app$.decision_label(rows$ai),
      reason = ifelse(nzchar(rows$reason), rows$reason, "Press \"Ask the AI why\" to see the reason."),
      abstract = app$.screening_preview(rows, max_chars = 300)$abstract
    )
    if (any(!is.na(rows$confidence))) {
      shown <- cbind(shown[1:4], confidence = round(rows$confidence), shown[5:6])
    }
    DT::datatable(
      shown, rownames = FALSE, selection = "none",
      options = list(
        autoWidth = FALSE, pageLength = 10,
        columnDefs = list(list(width = "45%", targets = match("reason", names(shown)) - 1))
      )
    )
  }

  report_section <- function(rows, tab) {
    if (ai_running()) return(NULL)
    if (nrow(rows) == 0) {
      shiny::p("The AI agrees with you on all records, so there is nothing to report.")
    } else if (!app$.quarto_available()) {
      shiny::p("Install Quarto and the R package quarto to create a report.")
    } else {
      shiny::tagList(
        shiny::p(paste0("Disagreements: ", nrow(rows), ". Creating a report can take half a minute.")),
        report_buttons(tab)
      )
    }
  }

  # `selection` gives the stage and prompt of the report
  report_download <- function(selection, format) {
    shiny::downloadHandler(
      filename = function() {
        paste0(tools::file_path_sans_ext(basename(path())), "_AI_disagreements.", format)
      },
      content = function(file) {
        s <- selection()
        shiny::req(s, !ai_running())
        data <- app$.report_data(app$.load_screening_project(path()), s$stage, s$run_id)
        shiny::req(nrow(data) > 0)
        app$.write_screening_report(data, file, format)
      }
    )
  }

  #.........................................
  # 4. Try prompts ----
  #.........................................

  shiny::observeEvent(input$prompt_file, {
    if (!requireNamespace("readtext", quietly = TRUE)) {
      return(notify("Install the R package readtext to load Word files."))
    }
    text <- tryCatch(readtext::readtext(input$prompt_file$datapath)$text, error = function(e) e)
    if (inherits(text, "error")) return(notify(conditionMessage(text)))
    shiny::updateTextAreaInput(session, "prompt", value = trimws(gsub("\\s*\n\\s*", " ", text)))
  })

  # The AI reads the protocol and writes a prompt, which is put in the prompt field
  shiny::observeEvent(input$build_from_protocol, {
    if (is.null(chosen_engine())) return(notify("Choose the AI first (step 1)."))
    if (!identical(chosen_engine(), "gpt")) {
      return(notify("Writing a prompt from a protocol only works with OpenAI (gpt) for now. Choose it in step 1."))
    }
    if (!ai_ready()) return(notify("Set the API key first (step 1)."))
    if (is.null(input$protocol_file)) return(notify("Choose your protocol file first."))
    shiny::req(!ai_running())

    default <- app$.screening_defaults
    res <- shiny::withProgress(
      message = "Reading your protocol and writing a prompt. This takes about a minute...",
      tryCatch(
        app$build_prompt(
          input$protocol_file$datapath,
          model = or_default(input$model, engines$gpt$default_model),
          reasoning_effort = or_default(input$reasoning_effort, default$reasoning_effort),
          api_key = key_for("gpt"),
          messages = FALSE, progress = FALSE
        ),
        error = function(e) e
      )
    )
    if (inherits(res, "error")) return(notify(conditionMessage(res)))

    shiny::updateTextAreaInput(session, "prompt", value = res$prompt)
    shiny::showModal(shiny::modalDialog(
      title = "Your prompt is ready",
      shiny::p("It is in the prompt box. Read it, change what you want, and then press \"Test this prompt\"."),
      if (length(res$unclear_points) > 0) {
        shiny::tagList(
          shiny::p("The AI found these points unclear in your protocol. You may want to settle them in the prompt:"),
          shiny::tags$ul(lapply(res$unclear_points, shiny::tags$li))
        )
      },
      shiny::p(class = "muted", app$.price_message(res$price_dollar, res$input_tokens, res$output_tokens)),
      easyClose = TRUE,
      footer = shiny::modalButton("Close")
    ))
  })

  # The prompt and the settings in the fields
  prompt_fields <- function() {
    default <- app$.screening_defaults
    engine <- chosen_engine()
    # Only some AIs have a reasoning effort. The others always get the default.
    reasoning <- if (!is.null(engine) && isTRUE(engines[[engine]]$reasoning)) {
      or_default(input$reasoning_effort, default$reasoning_effort)
    } else {
      default$reasoning_effort
    }
    list(
      prompt = input$prompt, model = input$model, reps = input$reps,
      reasoning_effort = reasoning,
      overinclusive = or_default(input$overinclusive, default$overinclusive),
      confidence = or_default(input$confidence, default$confidence),
      engine = engine
    )
  }

  # The prompt in the field, if it has been tried already with the same settings
  same_run <- function(p) do.call(app$.find_run, c(list(p), prompt_fields()))
  add_run <- function(p) do.call(app$.add_run, c(list(p), prompt_fields()))

  # One click saves the prompt and screens the test set with it
  shiny::observeEvent(input$test_prompt, {
    p <- project()
    if (is.null(p) || length(p$test_ids) == 0) return(notify("Pick the test records first (step 3)."))
    if (is.null(chosen_engine())) return(notify("Choose the AI first (step 1)."))
    shiny::req(!ai_running())

    id <- if (isTRUE(nzchar(trimws(input$prompt)))) same_run(p) else integer(0)
    if (length(id) == 0) {
      if (!change_project(add_run)) return()
      id <- max(project()$runs$run_id)
    }
    start_screening(list(task(project(), "test", id)))
  })

  shiny::observeEvent(input$screen_test, {
    p <- project()
    shiny::req(p)
    start_screening(lapply(p$runs$run_id, function(id) task(p, "test", id)))
  })

  output$prompt_cost <- shiny::renderUI({
    p <- project()
    shiny::req(p, length(p$test_ids) > 0)
    if (!isTRUE(nzchar(trimws(input$prompt)))) {
      return(shiny::p(class = "muted", "The approximate cost is shown when you have written a prompt."))
    }
    cost <- tryCatch({
      id <- same_run(p)
      if (length(id) == 0) {
        p <- add_run(p)
        id <- max(p$runs$run_id)
      }
      app$.approximate_cost(p, id, app$.missing_ids(p, "test", id))
    }, error = function(e) NULL)
    shiny::req(!is.null(cost))

    if (is.na(cost)) {
      shiny::p(class = "muted", "The price of this model is not known.")
    } else if (cost == 0) {
      shiny::p("Already tested. See the results on the right.")
    } else {
      shiny::p(shiny::strong(paste0(
        "About ", app$.format_price(cost), " for ", length(p$test_ids), " records."
      )))
    }
  })

  output$run_list <- shiny::renderTable({
    p <- project()
    shiny::req(p, nrow(p$runs) > 0)
    n <- length(p$test_ids)
    table <- data.frame(
      "Prompt" = sprintf("Prompt %d", p$runs$run_id),
      "Model" = p$runs$model,
      "Tested" = vapply(p$runs$run_id, function(id) {
        paste(n - length(app$.missing_ids(p, "test", id)), "of", n)
      }, character(1)),
      "Text" = ifelse(nchar(p$runs$prompt) > 90, paste0(substr(p$runs$prompt, 1, 90), "..."), p$runs$prompt),
      check.names = FALSE
    )
    if (any(p$runs$reps > 1)) table <- cbind(table[1:2], "Repetitions" = p$runs$reps, table[-(1:2)])
    settings <- app$.settings_label(p$runs)
    if (any(nzchar(settings))) {
      table <- cbind(table[1:2], "Settings" = or_standard(settings), table[-(1:2)])
    }
    table
  })

  #.........................................
  # 4. Try prompts: compare and choose ----
  #.........................................

  # Keep the list of prompts in the selector up to date. A new prompt is selected.
  known_runs <- integer(0)
  shiny::observe({
    ids <- if (is.null(project())) integer(0) else project()$runs$run_id
    added <- setdiff(ids, known_runs)
    known_runs <<- ids
    current_run <- shiny::isolate(input$run)
    selected <- if (length(added) > 0) {
      max(added)
    } else if (isTRUE(current_run %in% ids)) {
      current_run
    } else {
      utils::tail(ids, 1)
    }
    shiny::updateSelectInput(
      session, "run",
      choices = stats::setNames(ids, sprintf("Prompt %d", ids)), selected = selected
    )
  })

  # The prompt that is looked at. The newest one if none is selected.
  selected_run <- shiny::reactive({
    p <- project()
    if (is.null(p) || nrow(p$runs) == 0) return(NULL)
    x <- suppressWarnings(as.integer(input$run))
    if (length(x) == 1 && x %in% p$runs$run_id) x else utils::tail(p$runs$run_id, 1)
  })

  shiny::observe({
    id <- selected_run()
    shiny::req(id)
    chosen <- isTRUE(project()$chosen$run_id == id)
    shiny::updateActionButton(
      session, "choose_run",
      label = if (chosen) paste0("\u2713 Prompt ", id, " is chosen") else paste("Use Prompt", id, "for all records")
    )
  })

  # The main numbers in plain words
  performance_tiles <- function(performance) {
    found <- performance$human_in_gpt_in
    included <- found + performance$human_in_gpt_ex
    kept_out <- performance$human_ex_gpt_ex
    excluded <- kept_out + performance$human_ex_gpt_in
    shiny::tagList(
      tiles(
        tile(paste(found, "of", included), paste0("of your included studies found (recall ", percent(performance$recall), ")")),
        tile(paste(kept_out, "of", excluded), paste0("of your excluded studies kept out (specificity ", percent(performance$specificity), ")")),
        tile(performance$human_in_gpt_ex, "missed by the AI"),
        tile(performance$human_ex_gpt_in, "extra includes")
      ),
      if (found + performance$human_ex_gpt_in == 0) {
        warning_box(paste(
          "The AI excluded every record. Check that the prompt is about the same review as your records."
        ))
      } else if (performance$human_in_gpt_ex + kept_out == 0) {
        warning_box(paste(
          "The AI included every record. Check that the prompt says clearly what to exclude."
        ))
      }
    )
  }

  output$compare_overview <- shiny::renderUI({
    id <- selected_run()
    shiny::req(id)
    p <- project()
    performance <- app$.screening_performance(p, "test", id)
    if (is.null(performance)) return(warning_box("This prompt has not been tested yet."))

    left <- length(app$.missing_ids(p, "test", id))
    shiny::tagList(
      if (left > 0) warning_box(paste("Records not tested yet with this prompt:", left)),
      performance_tiles(performance)
    )
  })

  output$comparison <- shiny::renderTable({
    shiny::req(project())
    show_comparison(app$.comparison_table(project(), "test"))
  })

  shiny::observeEvent(input$run_analysis, {
    p <- project()
    shiny::req(p)
    wanted <- lapply(p$runs$run_id, function(id) list(stage = "test", run_id = id))
    if (!is.null(p$chosen)) {
      wanted <- c(wanted, list(c(list(stage = "check"), p$chosen)))
    }
    start_analysis(wanted)
  })

  output$run_detail <- shiny::renderUI({
    id <- selected_run()
    shiny::req(id)
    shiny::div(class = "well", app$.get_run(project(), id)$prompt)
  })

  output$kappa_detail <- shiny::renderUI({
    shiny::req(selected_run())
    kappa_ui(project(), "test", selected_run())
  })

  test_rows <- shiny::reactive({
    shiny::req(selected_run())
    app$.disagreements(project(), "test", selected_run())
  })
  output$test_disagreements <- DT::renderDT(disagreement_table(test_rows()))
  output$test_report <- shiny::renderUI({
    shiny::req(selected_run())
    if (nrow(app$.stage_answers(project(), "test", selected_run())) == 0) return(NULL)
    report_section(test_rows(), "lab")
  })

  shiny::observeEvent(input$get_reasons, {
    id <- selected_run()
    shiny::req(id)
    start_screening(list(task(project(), "test", id, "reasons")))
  })

  shiny::observeEvent(input$delete_run, {
    id <- selected_run()
    shiny::req(id, !ai_running())
    confirm(
      paste0("Delete Prompt ", id, " and its answers?"),
      function(p) app$.delete_run(p, id)
    )
  })

  shiny::observeEvent(input$choose_run, {
    id <- selected_run()
    shiny::req(id, !ai_running())
    if (change_project(function(p) app$.choose_run(p, id))) {
      notify(paste0("Prompt ", id, " is chosen. Press Continue to screen all records."), "message")
    }
  })

  shiny::observeEvent(input$run_check, {
    p <- project()
    if (is.null(p) || is.null(p$chosen)) return(notify("Choose a prompt first (the green button)."))
    shiny::req(!ai_running())
    if (change_project(app$.set_check_set)) {
      start_screening(list(task(project(), "check", p$chosen$run_id)))
    }
  })

  # The chosen prompt on the test set and on the fresh sample
  output$check_table <- shiny::renderTable({
    p <- project()
    shiny::req(p, p$chosen, length(p$check_ids) > 0)
    rows <- lapply(c("test", "check"), function(stage) {
      row <- show_comparison(app$.comparison_table(p, stage, p$chosen$run_id))
      if (!is.null(row)) {
        # Without the solve_or_guess() columns, which the two may not both have
        cbind(" " = if (stage == "test") "Test set" else "Fresh sample", row[!startsWith(names(row), "AI")])
      }
    })
    do.call(rbind, rows)
  })

  lab_selection <- function() {
    if (!is.null(selected_run())) list(stage = "test", run_id = selected_run())
  }
  output$report_html_lab <- report_download(lab_selection, "html")
  output$report_docx_lab <- report_download(lab_selection, "docx")

  #.........................................
  # 5. Screen everything ----
  #.........................................

  output$full_info <- shiny::renderUI({
    p <- project()
    shiny::req(p, p$chosen)

    run <- app$.get_run(p, p$chosen$run_id)
    n <- length(app$.stage_ids(p, "full"))
    missing <- app$.missing_ids(p, "full", run$run_id)
    without_abstract <- sum(!nzchar(p$records$abstract))
    cost <- if (length(missing) == 0) {
      "$0"
    } else {
      price_text(app$.approximate_cost(p, run$run_id, missing))
    }

    shiny::tagList(
      tiles(
        tile(n, "records to screen"),
        tile(n - length(missing), "records screened"),
        tile(cost, "approximate cost left")
      ),
      box(
        title = paste("Chosen: Prompt", run$run_id),
        shiny::p(class = "muted", paste0(
          run$model, if (run$reps > 1) paste0(", ", run$reps, " repetitions"),
          if (nzchar(app$.settings_label(run))) paste0(", ", app$.settings_label(run))
        )),
        shiny::div(class = "well", run$prompt),
        go_button("prompts", "Change prompt", "btn-default btn-sm")
      ),
      if (without_abstract > 0) {
        warning_box(paste("Records without an abstract, which are not screened:", without_abstract))
      }
    )
  })

  shiny::observeEvent(input$start_full, {
    p <- project()
    if (is.null(p) || is.null(p$chosen)) return(notify("Choose a prompt first."))
    start_screening(list(task(p, "full", p$chosen$run_id)))
  })

  shiny::observeEvent(input$delete_full, {
    shiny::req(project(), !ai_running())
    confirm(
      "Delete all answers of the full screening? Screening again costs money.",
      app$.delete_full_answers
    )
  })

  #.........................................
  # 5. Results ----
  #.........................................

  # The full screening, once it has answers
  full <- shiny::reactive({
    p <- project()
    shiny::req(p, p$chosen, nrow(app$.stage_answers(p, "full", p$chosen$run_id)) > 0)
    list(p = p, run_id = p$chosen$run_id)
  })

  output$results_info <- shiny::renderUI({
    f <- full()
    res <- app$.stage_results(f$p, "full", f$run_id)
    new <- is.na(res$human)
    missing <- length(app$.missing_ids(f$p, "full", f$run_id))
    performance <- app$.screening_performance(f$p, "full", f$run_id)

    shiny::tagList(
      if (missing > 0) warning_box(paste("Records still without an AI answer:", missing)),
      tiles(
        tile(paste(sum(res$ai), "of", nrow(res)), "records included by the AI"),
        if (any(new)) tile(paste(sum(res$ai[new]), "of", sum(new)), "of the records you did not screen, included")
      ),
      if (!is.null(performance)) performance_tiles(performance)
    )
  })

  output$export_panel <- shiny::renderUI({
    p <- project()
    shiny::req(p)

    chosen <- p$chosen
    missing <- if (!is.null(chosen)) length(app$.missing_ids(p, "full", chosen$run_id))
    relevant <- length(app$.relevant_ids(p))
    without_abstract <- sum(!nzchar(p$records$abstract))

    box(
      title = "Download",
      if (is.null(chosen)) {
        shiny::p(class = "muted", "The full screening has not been run.")
      } else if (missing > 0) {
        warning_box(paste("The full screening is not complete. Records without an answer:", missing))
      },
      if (relevant > 0) {
        shiny::downloadButton(
          "download_relevant", paste0("RIS: records the AI includes (", relevant, ")"),
          class = "btn-primary"
        )
      },
      shiny::downloadButton("download_xlsx", "Excel: full screening and test set (2 sheets)"),
      if (without_abstract > 0) {
        shiny::downloadButton(
          "download_no_abstract", paste0("RIS: records without an abstract (", without_abstract, ")")
        )
      }
    )
  })

  output$full_performance <- shiny::renderTable({
    f <- full()
    show_comparison(app$.comparison_table(f$p, "full", f$run_id))
  })

  shiny::observeEvent(input$run_analysis_full, {
    f <- full()
    start_analysis(list(list(stage = "full", run_id = f$run_id)))
  })

  output$full_kappa_detail <- shiny::renderUI({
    f <- full()
    kappa_ui(f$p, "full", f$run_id)
  })

  full_rows <- shiny::reactive({
    f <- full()
    app$.disagreements(f$p, "full", f$run_id)
  })
  output$full_disagreements <- DT::renderDT(disagreement_table(full_rows()))
  output$full_report <- shiny::renderUI(report_section(full_rows(), "results"))

  shiny::observeEvent(input$get_reasons_full, {
    f <- full()
    start_screening(list(task(f$p, "full", f$run_id, "reasons")))
  })

  full_selection <- function() {
    chosen <- project()$chosen
    if (!is.null(chosen)) c(list(stage = "full"), chosen)
  }
  output$report_html_results <- report_download(full_selection, "html")
  output$report_docx_results <- report_download(full_selection, "docx")

  export <- function(write, suffix) {
    shiny::downloadHandler(
      filename = function() paste0(tools::file_path_sans_ext(basename(path())), suffix),
      content = function(file) write(app$.load_screening_project(path()), file)
    )
  }
  output$download_xlsx <- export(function(p, file) app$.write_screening_xlsx(p, file), "_screening.xlsx")
  output$download_relevant <- export(function(p, file) {
    ids <- app$.relevant_ids(p)
    shiny::req(length(ids) > 0)
    app$.write_screening_ris(p, file, ids)
  }, "_relevant.ris")
  output$download_no_abstract <- export(function(p, file) {
    ids <- p$records$studyid[!nzchar(p$records$abstract)]
    shiny::req(length(ids) > 0)
    app$.write_screening_ris(p, file, ids)
  }, "_without_abstract.ris")
}

shiny::shinyApp(ui, server)
