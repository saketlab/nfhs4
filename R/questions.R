.nfhs4_questions_cache <- new.env(parent = emptyenv())

.nfhs4_load_questions <- function() {
  if (is.null(.nfhs4_questions_cache$data)) {
    path <- system.file("extdata", "nfhs4_questions.csv", package = "nfhs4")
    if (!nzchar(path) || !file.exists(path)) {
      cli::cli_abort(c(
        "x" = "Bundled question bank {.file nfhs4_questions.csv} not found.",
        "i" = "Reinstall the package, or rebuild it from source."
      ))
    }
    df <- utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character")
    df$page <- as.integer(df$page)
    df$n_options <- as.integer(df$n_options)
    .nfhs4_questions_cache$data <- tibble::as_tibble(df)
  }
  .nfhs4_questions_cache$data
}


#' Full questionnaire wording for NFHS-4
#'
#' Verbatim survey questions and response options from the NFHS-4 instruments.
#' Stata caps variable labels at 80 characters, so the labels returned by
#' [nfhs4_var_label()] and [nfhs4_search_vars()] are abbreviations of these.
#'
#' One row per question: the `form` it came from, its `question_no`, the full
#' `question_text`, coded `response_options` (`"label=code; ..."`) and the
#' `skip_to` target.
#'
#' @section Mapping to recode variables:
#' Question numbers are **not** a 1:1 key to DHS recode codes (`v106`, `b4`),
#' and no reliable crosswalk exists. Use `search` to find the wording behind a
#' topic, then read it alongside the variable label.
#'
#' @section Source and caveats:
#' Parsed from the IIPS NFHS-4 (2015-16) Household, Woman's, Man's and Biomarker
#' instruments. Every row has `question_text`; `response_options` is populated
#' only where the form codes them (open-ended, numeric and CHECK items have none).
#'
#' @param search Optional keyword, matched case-insensitively against question
#'   text and response options.
#' @param form Optional form to restrict to, e.g. `"household"` or `"woman"`.
#'   See [nfhs4_question_forms()].
#' @param regex Treat `search` as a regular expression instead of a fixed
#'   substring. Default `FALSE`.
#'
#' @return A tibble with columns `questionnaire`, `page`, `question_no`,
#'   `question_text`, `response_options`, `n_options`, `skip_to`.
#' @export
#'
#' @examples
#' # All questions in the woman's questionnaire
#' \donttest{
#' nfhs4_questions(form = "woman")
#'
#' # Find the full wording behind a topic
#' nfhs4_questions("marriage")
#' nfhs4_questions("source of drinking water", form = "household")
#' }
nfhs4_questions <- function(search = NULL, form = NULL, regex = FALSE) {
  q <- .nfhs4_load_questions()

  if (!is.null(form)) {
    forms <- unique(q$questionnaire)
    bad <- setdiff(tolower(form), forms)
    if (length(bad) > 0) {
      cli::cli_abort(c(
        "x" = "Unknown questionnaire form{?s}: {.val {bad}}.",
        "i" = "Available: {.val {forms}}"
      ))
    }
    q <- q[q$questionnaire %in% tolower(form), , drop = FALSE]
  }

  if (!is.null(search) && nzchar(search)) {
    hay <- paste(q$question_text, q$response_options)
    keep <- if (regex) {
      grepl(search, hay, ignore.case = TRUE)
    } else {
      grepl(tolower(search), tolower(hay), fixed = TRUE)
    }
    q <- q[keep, , drop = FALSE]
  }

  tibble::as_tibble(q)
}


#' Questionnaire forms available for NFHS-4
#'
#' @return Character vector of form names in the bundled question bank
#'   (e.g. `"household"`, `"woman"`).
#' @export
#'
#' @examples
#' nfhs4_question_forms()
nfhs4_question_forms <- function() {
  sort(unique(.nfhs4_load_questions()$questionnaire))
}
