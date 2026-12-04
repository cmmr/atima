#______________________________________________________________________________
# The Methods paragraph of a page's result (in a worker).
#
# mieco writes one for each result (`mieco::methods_text()`), from the
# result's history, with its references. A page that draws several results
# (an ordination and a test of the same distances) gets one paragraph: the
# sentences of each, in order, without repeats, and the references of all.
# atima adds what it did that mieco never saw: which samples it kept; and
# it cites itself, in the words of the "How to cite" page (js/pages/cite.js).
#______________________________________________________________________________


#' One Methods paragraph for several mieco results.
#'
#' @param results  mieco results, in the order they are described.
#' @param before   Sentences that go first (atima's own preparation).
#' @param after    Sentences that follow mieco's (how a figure was drawn).
#' @return `list(text, references)`: the paragraph, and the references as
#'         plain text, each once, sorted.
#' @noRd
page_methods <- function (results, before = character(0), after = character(0)) {

  sentences  <- before
  references <- character(0)

  for (x in results) {
    m <- tryCatch(methods_text(x, format = "text"), error = function (e) NULL)
    if (is.null(m)) next
    m          <- unclass(m)
    sentences  <- c(sentences, split_sentences(m[["text"]]))
    references <- c(references, unname(m[names(m) != "text"]))
  }

  sentences <- c(sentences, after)
  sentences <- sentences[!duplicated(sentences)]

  # mieco ends each paragraph with the versions of the software; once, last.
  versions  <- grepl("^Analyses were run with ", sentences)
  sentences <- c(sentences[!versions], utils::tail(sentences[versions], 1))
  sentences <- c(sentences, sprintf(
    "The analyses were run through ATIMA %s (Smith %s), a web interface to mieco.",
    as.character(utils::packageVersion("atima")), format(Sys.Date(), "%Y") ))

  references <- unique(trimws(gsub("[[:space:]]+", " ", c(references, atima_reference()))))

  list(
    text       = paste(sentences, collapse = " "),
    references = references[order(tolower(references), method = "radix")] )
}


#' ATIMA's reference, as the "How to cite" page words it.
#' @noRd
atima_reference <- function () {
  sprintf(
    "Smith DP (%s). ATIMA: Agile Toolkit for Incisive Microbial Analyses. Version %s. https://github.com/cmmr/atima",
    format(Sys.Date(), "%Y"), as.character(utils::packageVersion("atima")) )
}


#' A paragraph's sentences. A full stop followed by a space and a capital
#' letter ends a sentence, unless it ends an abbreviation such as "e.g." or
#' an initial ("J. R.").
#' @noRd
split_sentences <- function (text) {
  text  <- trimws(gsub("[[:space:]]+", " ", text))
  if (!nzchar(text)) return (character(0))
  parts <- strsplit(text, "(?<=[.!?])(?<!\\b[A-Z]\\.)(?<!e\\.g\\.)(?<!i\\.e\\.)(?<!et al\\.) (?=[A-Z])", perl = TRUE)[[1]]
  trimws(parts)
}


#' atima's own sentences about the preparation: the samples it kept, which
#' mieco's history does not show (it starts at the table it was given).
#'
#' @param prep     The preparation used.
#' @param state    The project's state in force.
#' @param n        `list(start, kept, rarefied)`: the number of samples in
#'                 the project, those the preparation kept, and those
#'                 left in the prepared table (after rarefying).
#' @return A character vector of sentences.
#' @noRd
prep_methods <- function (prep, state, n) {

  out <- character(0)

  for (col in names(prep[['samples']]))
    out <- c(out, sprintf(
      "Only samples whose %s was %s were analysed.",
      col, words_or(sprintf("'%s'", prep[['samples']][[col]])) ))

  control <- state[['roles']][['control']]
  if (!is.null(control))
    out <- c(out, sprintf(
      if (identical(prep[['controls']], "keep")) "Control samples were those whose %s was %s." else "Control samples (%s %s) were left out.",
      control[['column']], words_or(sprintf("'%s'", control[['levels']])) ))

  if (n[['kept']] < n[['start']])
    out <- c(out, sprintf("%i of the %i samples were kept.", n[['kept']], n[['start']]))

  lost <- n[['kept']] - (n[['rarefied']] %||% n[['kept']])
  if (lost > 0)
    out <- c(out, sprintf(
      "%i %s fewer than %s reads and %s left out by rarefying.",
      lost, if (lost == 1) "sample had" else "samples had",
      format(as.integer(prep[['depth']][['depth']]), big.mark = ","), if (lost == 1) "was" else "were" ))

  out
}


#' "a", "a or b", "a, b or c".
#' @noRd
words_or <- function (x) {
  if (length(x) <= 1) return (paste(x, collapse = ""))
  paste(paste(utils::head(x, -1), collapse = ", "), "or", utils::tail(x, 1))
}
