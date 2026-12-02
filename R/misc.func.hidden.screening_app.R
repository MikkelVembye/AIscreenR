# Internal functions for the screening app (inst/app/app.R): reading files, the
# project file and the test sets.
#
# The app follows the vignette "Using GPT API Models For Screening": the humans
# screen before the app is used, a prompt is refined on a test set, and then
# everything is screened.
#
# A project is a list saved as an .rds file. The RIS references in `refs` are
# never edited. `records` has one row per reference, and `studyid` is its fixed ID.

.screening_format <- 2L # Version of the project file

.screening_sources <- c(
  excluded = "Excluded by humans",
  included = "Included by humans",
  new = "Not screened by humans"
)

.screening_raters <- c("human1", "human2")

# Columns that can hold the ID of a reference, in order of preference
.screening_id_columns <- c("eppi_id", "record_id", "article_id", "accession_nr", "studyid")

# Read a RIS file. Returns the references and any warnings from reading them.
.read_screening_ris <- function(file) {
  warns <- character(0)
  refs <- withCallingHandlers(
    read_ris_to_dataframe(file),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  if (nrow(refs) == 0) stop("No records found. Is this a RIS file?", call. = FALSE)
  if (all(.screening_text(refs)$title == "")) stop("No titles found in the file.", call. = FALSE)

  list(refs = refs, warnings = warns)
}

# Read an .rds file with one data frame holding all records. It is split by
# `human_code` into the same groups as the RIS files: 0 (excluded), 1 (included)
# and missing (not screened by humans).
.read_screening_data <- function(file) {
  data <- tryCatch(suppressWarnings(readRDS(file)), error = function(e) NULL)
  if (!is.data.frame(data)) stop("The file must be an .rds file with a data frame.", call. = FALSE)

  missing <- setdiff(c("title", "abstract", "human_code"), names(data))
  if (length(missing) > 0) {
    stop("The data lacks the column(s): ", paste(missing, collapse = ", "), call. = FALSE)
  }
  if (all(.screening_text(data)$title == "")) stop("No titles found in the file.", call. = FALSE)

  code <- trimws(as.character(data$human_code))
  code[code %in% c("", "NA")] <- NA
  if (!all(code %in% c("0", "1", NA))) {
    stop("The column human_code may only contain 1 (include), 0 (exclude) or nothing.", call. = FALSE)
  }
  if (!all(c("0", "1") %in% code)) {
    stop("The column human_code needs both included (1) and excluded (0) records.", call. = FALSE)
  }

  data <- as.data.frame(data)
  sources <- list(
    excluded = data[which(code == "0"), , drop = FALSE],
    included = data[which(code == "1"), , drop = FALSE],
    new = data[is.na(code), , drop = FALSE]
  )
  Filter(function(x) nrow(x) > 0, sources)
}

# The ID, title and abstract of each reference, with "" where there is none
.screening_text <- function(refs) {
  text_column <- function(name) {
    if (length(name) == 0 || !name %in% names(refs)) return(rep("", nrow(refs)))
    x <- trimws(as.character(refs[[name]]))
    x[is.na(x) | x == "NA"] <- ""
    x
  }

  data.frame(
    id = text_column(utils::head(intersect(.screening_id_columns, names(refs)), 1)),
    title = text_column("title"),
    abstract = text_column("abstract")
  )
}

# One table with the records of all files. `sources` is a list of references
# named "excluded", "included" and (optionally) "new".
.screening_records <- function(sources) {
  human <- c(excluded = 0L, included = 1L, new = NA_integer_)

  records <- lapply(names(sources), function(source) {
    text <- .screening_text(sources[[source]])
    n <- nrow(text)
    data.frame(
      source = rep(source, n),
      row = seq_len(n), # Row in the file, used by the RIS export
      text,
      human = rep(human[[source]], n), # The final human decision
      human1 = rep(NA_integer_, n),
      human2 = rep(NA_integer_, n)
    )
  })
  records <- do.call(rbind, records)
  cbind(studyid = seq_len(nrow(records)), records)
}

# Records with shortened abstracts for the preview tables
.screening_preview <- function(records, max_chars = 150) {
  out <- records[, intersect(c("studyid", "source", "title", "abstract", "human"), names(records))]
  long <- nchar(out$abstract) > max_chars
  out$abstract[long] <- paste0(substr(out$abstract[long], 1, max_chars), "...")
  if ("source" %in% names(out)) out$source <- unname(.screening_sources[out$source])
  if ("human" %in% names(out)) out$human <- .decision_label(out$human, missing = "")
  out
}

# Number of IDs that are in more than one record
.duplicated_ids <- function(records) {
  ids <- records$id[nzchar(records$id)]
  length(unique(ids[duplicated(ids)]))
}

#.........................................
# Project file ----
#.........................................

# "Copy as path" in Windows puts quotes around the path
.clean_folder <- function(folder) gsub("^\"|\"$", "", trimws(folder))

# The names of the folders inside a folder, for the browse menu. Hidden and
# system folders are left out.
.subfolders <- function(folder) {
  names <- list.dirs(folder, full.names = FALSE, recursive = FALSE)
  sort(names[!grepl("^[.$]", names)])
}

# The drives of a Windows computer. Other systems have no drive letters.
.drives <- function() {
  if (.Platform$OS.type != "windows") return(character(0))
  drives <- paste0(LETTERS, ":/")
  drives[dir.exists(drives)]
}

# The project file for a folder and a project name written in the app
.project_path <- function(folder, name) {
  folder <- .clean_folder(folder)
  name <- trimws(name)

  if (!nzchar(folder) || !dir.exists(folder)) stop("The folder does not exist.", call. = FALSE)
  if (!nzchar(name) || grepl("[<>:\"/\\\\|?*]", name)) {
    stop("Write a project name without slashes and without < > : \" | ? *", call. = FALSE)
  }
  if (!grepl("\\.rds$", name, ignore.case = TRUE)) name <- paste0(name, ".rds")
  file.path(normalizePath(folder, winslash = "/"), name)
}

.create_screening_project <- function(sources, files, path) {
  if (file.exists(path)) stop("A project already exists in \"", path, "\".", call. = FALSE)
  if (!all(c("excluded", "included") %in% names(sources))) {
    stop("A file with excluded records and a file with included records are needed.", call. = FALSE)
  }
  sources <- sources[intersect(names(.screening_sources), names(sources))]

  project <- structure(
    list(
      format = .screening_format,
      refs = sources,
      files = files[names(sources)],
      records = .screening_records(sources),
      created = Sys.time(),
      test_ids = integer(0),  # The test set used to compare prompts
      check_ids = integer(0), # A fresh sample to check the chosen prompt
      runs = data.frame(      # The prompts that are tried
        run_id = integer(0), prompt = character(0), model = character(0), reps = integer(0),
        reasoning_effort = character(0), overinclusive = logical(0), confidence = logical(0),
        engine = character(0)
      ),
      next_run_id = 1L,
      answers = .empty_answers(),
      reasons = data.frame(
        stage = character(0), run_id = integer(0), studyid = integer(0), reason = character(0)
      ),
      chosen = NULL,   # The prompt and cutoff for the full screening
      price = 0,       # Total price (USD) of all requests
      analysis = list() # Saved solve_or_guess() results
    ),
    class = "screening_project"
  )
  .save_screening_project(project, path)
  project
}

# Write to a temporary file first, so a crash cannot leave a half-written project
.save_screening_project <- function(project, path) {
  tmp <- tempfile("screening_", tmpdir = dirname(path), fileext = ".tmp")
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(project, tmp, compress = FALSE)
  if (!file.rename(tmp, path)) stop("Could not save the project to \"", path, "\".", call. = FALSE)
  invisible(path)
}

.load_screening_project <- function(path) {
  project <- tryCatch(suppressWarnings(readRDS(path)), error = function(e) NULL)
  if (!inherits(project, "screening_project")) {
    stop("\"", path, "\" is not a screening project file.", call. = FALSE)
  }
  if (!identical(project$format, .screening_format)) {
    stop("\"", path, "\" was made by an older version of the app. Use a new file name.", call. = FALSE)
  }
  # Prompts saved before these settings could be chosen used the defaults
  for (setting in setdiff(names(.screening_defaults), names(project$runs))) {
    project$runs[[setting]] <- rep(.screening_defaults[[setting]], nrow(project$runs))
  }
  # Prompts saved before other AIs could be chosen used OpenAI
  if (!"engine" %in% names(project$runs)) project$runs$engine <- rep("gpt", nrow(project$runs))
  project$runs$verbosity <- NULL # Could be chosen before, now it is always "low"
  if (!"confidence" %in% names(project$answers)) {
    project$answers$confidence <- rep(NA_real_, nrow(project$answers))
  }
  project
}

# All changes go through here: load the newest file, change it, save it. In this
# way, an old browser tab cannot overwrite newer work.
.update_screening_project <- function(path, change) {
  project <- change(.load_screening_project(path))
  .save_screening_project(project, path)
  project
}

#.........................................
# Decisions of the two reviewers ----
#.........................................

# Read a CSV or Excel file with an ID column and the columns human1 and human2.
# `name` is the file name, which decides how the file is read.
.read_reviewer_file <- function(file, name = file) {
  extension <- tolower(tools::file_ext(name))

  if (extension %in% c("xlsx", "xls")) {
    rlang::check_installed("readxl", reason = "to read Excel files.")
    data <- as.data.frame(readxl::read_excel(file, col_types = "text"))
  } else if (extension == "csv") {
    # Excel uses semicolons in some countries
    header <- readLines(file, n = 1, warn = FALSE)
    data <- utils::read.table(
      file, header = TRUE, sep = if (grepl(";", header)) ";" else ",", quote = "\"",
      colClasses = "character", check.names = FALSE, comment.char = "", fill = TRUE,
      fileEncoding = "UTF-8-BOM"
    )
  } else {
    stop("The file must end in .csv or .xlsx.", call. = FALSE)
  }

  names(data) <- tolower(trimws(names(data)))
  id_column <- utils::head(intersect(c(.screening_id_columns, "id"), names(data)), 1)
  if (length(id_column) == 0 || !all(.screening_raters %in% names(data))) {
    stop("The file needs the columns eppi_id, human1 and human2.", call. = FALSE)
  }

  decision <- function(column) {
    x <- trimws(as.character(data[[column]]))
    x[is.na(x) | x %in% c("", "NA")] <- NA
    if (!all(x %in% c("0", "1", NA))) {
      stop("The column ", column, " may only contain 1 (include), 0 (exclude) or nothing.", call. = FALSE)
    }
    as.integer(x)
  }

  out <- data.frame(
    id = trimws(as.character(data[[id_column]])),
    human1 = decision("human1"),
    human2 = decision("human2")
  )
  out <- out[!is.na(out$id) & nzchar(out$id), ]
  if (anyDuplicated(out$id)) stop("The same ID is in the file more than once.", call. = FALSE)
  out
}

# Replaces any decisions added earlier
.add_reviewer_decisions <- function(project, decisions) {
  rows <- match(project$records$id, decisions$id)
  rows[!nzchar(project$records$id)] <- NA
  if (all(is.na(rows))) stop("None of the IDs in the file are in the RIS files.", call. = FALSE)

  for (rater in .screening_raters) project$records[[rater]] <- decisions[[rater]][rows]
  project
}

# TRUE for the records where both reviewers have a decision
.has_both_reviewers <- function(records) {
  !is.na(records$human1) & !is.na(records$human2)
}

#.........................................
# Test sets ----
#.........................................

# Study IDs of a random sample of records with an abstract and a human decision
.sample_screening_ids <- function(project, n_total, n_included, reviewed_only = FALSE,
                                  exclude = integer(0)) {
  r <- project$records
  pool <- r[nzchar(r$abstract) & !is.na(r$human) & !r$studyid %in% exclude, ]
  if (reviewed_only) pool <- pool[.has_both_reviewers(pool), ]

  included <- pool[pool$human == 1, ]
  excluded <- pool[pool$human == 0, ]
  if (nrow(included) == 0 || nrow(excluded) == 0) {
    stop("There are not both included and excluded records with an abstract to sample from.", call. = FALSE)
  }

  draw <- function(data, n) {
    n <- min(n, nrow(data))
    if (n == 0) integer(0) else sample_references(data, n)$studyid
  }
  sort(c(draw(included, n_included), draw(excluded, n_total - n_included)))
}

.set_test_set <- function(project, n_total, n_included, reviewed_only = FALSE) {
  if (any(project$answers$stage %in% c("test", "check"))) {
    stop("The test set has been screened. Delete the test results to draw a new one.", call. = FALSE)
  }
  whole <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x) && x == round(x)
  if (!whole(n_total) || !whole(n_included) || n_included < 1 || n_included >= n_total) {
    stop("The number of included records must be at least 1 and less than the size of the test set.", call. = FALSE)
  }

  # Only use the reviewer decisions if there are any
  reviewed_only <- isTRUE(reviewed_only) && any(.has_both_reviewers(project$records))
  project$test_ids <- .sample_screening_ids(project, n_total, n_included, reviewed_only)
  project$check_ids <- integer(0)
  project
}

# A sample of records that are not in the test set, with the same mix
.set_check_set <- function(project) {
  if (any(project$answers$stage == "check")) return(project)

  test <- project$records[project$test_ids, ]
  project$check_ids <- .sample_screening_ids(
    project,
    n_total = nrow(test),
    n_included = sum(test$human == 1),
    reviewed_only = all(.has_both_reviewers(test)),
    exclude = project$test_ids
  )
  project
}

.delete_test_answers <- function(project) {
  project$answers <- project$answers[project$answers$stage == "full", ]
  project$reasons <- project$reasons[project$reasons$stage == "full", ]
  project$analysis <- project$analysis[startsWith(as.character(names(project$analysis)), "full ")]
  project$check_ids <- integer(0)
  project
}
