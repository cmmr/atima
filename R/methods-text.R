#______________________________________________________________________________
# The Methods paragraph of a page's result (in a worker), and of a Report.
#
# mieco writes one for each result (`mieco::methods_text()`), from the
# result's history, with its references. A page that draws several results
# (an ordination and a test of the same distances) gets one paragraph, in
# four parts, each sentence once:
#
#  1. the preparation, in atima's words, since atima did it (the samples
#     kept, the rank, rarefying) and mieco's history starts at the table it
#     was given;
#  2. the steps, in mieco's words, except where mieco can only name the
#     function: there atima writes the sentence (`R/methods-own.R`);
#  3. how the figure was drawn, when the figure is itself the analysis;
#  4. the software, with R, mieco and ATIMA cited.
#
# The references are kept by key (mieco's, `list_references()`, and `R`,
# `mieco`, `atima`), so that a Report of several results merges them
# (`methods_compose()`). ATIMA is cited in the words of the "How to cite"
# page (js/pages/cite.js).
#______________________________________________________________________________


#' One Methods paragraph for several mieco results.
#'
#' @param results      mieco results, in the order they are described.
#' @param preparation  atima's sentences about the preparation
#'                     (`prep_methods()`).
#' @param figure       Sentences on how a figure was drawn.
#' @return `list(text, references, parts)`: the paragraph, the references
#'         as plain text, each once, sorted, and the parts it was made of
#'         (`methods_parts()`), for a Report.
#' @noRd
page_methods <- function (results, preparation = character(0), figure = character(0)) {
  parts <- methods_parts(results, preparation, figure)
  c(methods_compose(list(parts)), list(parts = parts))
}


#' The parts of a Methods paragraph.
#' @return `list(preparation, steps, figure, refs)`; `refs` is the
#'         references' texts by key.
#' @noRd
methods_parts <- function (results, preparation = character(0), figure = character(0)) {

  steps <- character(0)
  refs  <- character(0)

  for (x in results) {
    m <- tryCatch(methods_text(x, format = "text"), error = function (e) NULL)
    if (is.null(m)) next
    m       <- unclass(m)
    refs    <- c(refs, m[names(m) != "text"])
    entries <- history_entries(attr(x, ".mieco")[['history']])
    used    <- integer(0)

    for (s in split_sentences(m[["text"]])) {
      # The software (once, at the end) and the preparation (atima's).
      if (grepl("^Analyses were run with the R package mieco", s)) next
      if (grepl("\\((count_rollup|rarefy)\\(", s)) next
      own <- own_rewrite(s, entries, used, x)
      if (!is.null(own)) {
        used  <- c(used, own[['entry']])
        s     <- own[['sentence']]
        refs  <- c(refs, own[['refs']])
      }
      steps <- c(steps, s)
    }
  }

  refs <- refs[!duplicated(names(refs))]
  list(
    preparation = unique(preparation),
    steps       = unique(steps),
    figure      = unique(figure),
    refs        = vapply(refs, function (r) trimws(gsub("[[:space:]]+", " ", r)), "") )
}


#' One paragraph from the parts of several results (a page's, or a
#' Report's): the preparation once (what every result shares, then what
#' only some do, said of them), the steps in order, each sentence once, the
#' figures, the software; one list of references.
#'
#' @param parts   A list of `methods_parts()`.
#' @param labels  For a Report: what each result is called, for the
#'                sentences of a preparation not every result shares.
#' @return `list(text, references)`.
#' @noRd
methods_compose <- function (parts, labels = NULL) {

  preps  <- lapply(parts, `[[`, "preparation")
  shared <- if (length(preps) > 0) Reduce(intersect, preps) else character(0)
  prep   <- shared
  for (i in seq_along(preps)) {
    own <- setdiff(preps[[i]], shared)
    if (length(own) == 0) next
    prep <- c(prep, if (is.null(labels)) own else sprintf("For %s, %s", labels[[i]], lower_first(own)))
  }

  sentences <- unique(c(
    prep,
    unlist(lapply(parts, `[[`, "steps")),
    unlist(lapply(parts, `[[`, "figure")),
    software_sentence() ))

  refs <- unlist(lapply(parts, `[[`, "refs"))
  refs <- c(refs[!duplicated(names(refs))], software_references())
  refs <- unique(unname(refs))

  list(
    text       = paste(sentences, collapse = " "),
    references = refs[order(tolower(refs), method = "radix")] )
}


#' "the counts" from "The counts", unless the word is a name.
#' @noRd
lower_first <- function (x) {
  first <- sub("^([^ ]+).*$", "\\1", x)
  low   <- first == paste0(toupper(substr(first, 1, 1)), tolower(substring(first, 2))) & !first %in% c("ATIMA", "R")
  ifelse(low, paste0(tolower(substr(x, 1, 1)), substring(x, 2)), x)
}


#______________________________________________________________________________
# The software and its references.
#______________________________________________________________________________

#' The last sentence: R, mieco and ATIMA, with their versions, cited.
#' @noRd
software_sentence <- function () {
  year <- format(Sys.Date(), "%Y")
  sprintf(
    "Analyses were run in R %s (R Core Team %s) with the package mieco, version %s (Smith %sb), through ATIMA %s (Smith %sa), a web interface to mieco.",
    paste(R.version$major, R.version$minor, sep = "."), r_year(),
    as.character(utils::packageVersion("mieco")), year,
    as.character(utils::packageVersion("atima")), year )
}


#' The references of R, mieco and ATIMA, by key.
#' @noRd
software_references <- function () {
  year <- format(Sys.Date(), "%Y")
  c(
    R     = sprintf("R Core Team (%s). R: A Language and Environment for Statistical Computing. R Foundation for Statistical Computing, Vienna, Austria. https://www.R-project.org/", r_year()),
    mieco = sprintf("Smith DP (%sb). mieco: %s. R package version %s. https://github.com/cmmr/mieco",
                    year, gsub("[[:space:]]+", " ", utils::packageDescription("mieco")[['Title']]), as.character(utils::packageVersion("mieco"))),
    atima = sub(sprintf("(%s)", year), sprintf("(%sa)", year), atima_reference(), fixed = TRUE) )
}


#' The year of R's own citation.
#' @noRd
r_year <- function () {
  year <- tryCatch(utils::citation()[[1]][['year']], error = function (e) NULL)
  if (is.null(year) || !nzchar(year)) format(Sys.Date(), "%Y") else as.character(year)
}


#' ATIMA's reference, as the "How to cite" page words it.
#' @noRd
atima_reference <- function () {
  sprintf(
    "Smith DP (%s). ATIMA: Agile Toolkit for Incisive Microbial Analyses. Version %s. https://github.com/cmmr/atima",
    format(Sys.Date(), "%Y"), as.character(utils::packageVersion("atima")) )
}


#______________________________________________________________________________
# atima's sentences where mieco can only name a function.
#______________________________________________________________________________

#' A history's entries in the order mieco describes them: before each
#' entry, those of its further inputs.
#' @noRd
history_entries <- function (history) {
  out <- list()
  add <- function (steps) {
    for (s in steps) {
      if (!is.list(s) || !is.character(s[['fn']])) next
      add(s[['inputs']])
      if (!any(vapply(out, identical, logical(1), s))) out[[length(out) + 1L]] <<- s
    }
  }
  add(history)
  out
}


#' A sentence of mieco's for a function it can only name, in atima's words.
#'
#' mieco's sentence is `<lead> (<call>)<tail>.`, where the lead is 'The step
#' "<title>" was run' (or 'A further step was run'), and the tail may say
#' which input came from which step (", with counts from rarefy()": for a
#' reader, the sentence itself says what it was given) and the number of
#' permutations (kept).
#'
#' @param entries  The result's history entries (`history_entries()`).
#' @param used     Those already described.
#' @return `NULL`, or `list(sentence, refs, entry)`: the new sentence, the
#'         references it cites by key, and the entry it describes.
#' @noRd
own_rewrite <- function (sentence, entries, used, x) {

  m <- regmatches(sentence, regexec('^(?:The step "[^"]*" was run|A further step was run) \\(([A-Za-z0-9_.]+)\\(', sentence, perl = TRUE))[[1]]
  if (length(m) == 0) return (NULL)
  fn <- m[[2]]

  # The call, to its closing parenthesis (strings and formulas may hold
  # parentheses of their own).
  start <- nchar(m[[1]]) - nchar(fn)           # where `fn(` begins
  end   <- call_end(sentence, start + nchar(fn))
  if (is.na(end)) return (NULL)
  call  <- substr(sentence, start, end)
  tail  <- sub("\\.$", "", substring(sentence, end + 2L))
  tail  <- gsub(", with [A-Za-z_.]+ from [A-Za-z0-9_.]+\\(\\)(?: and [A-Za-z_.]+ from [A-Za-z0-9_.]+\\(\\))*", "", tail, perl = TRUE)

  which <- setdiff(which(vapply(entries, function (e) identical(e[['fn']], fn), logical(1))), used)
  if (length(which) == 0) return (NULL)
  own <- own_sentence(entries[[which[[1]]]], x)
  if (is.null(own)) return (NULL)

  keys <- own[['keys']]
  refs <- if (length(keys) > 0) {
    df <- mieco::list_references(keys)
    stats::setNames(plain_reference(df[['text']]), keys)
  } else character(0)
  cite <- if (length(keys) > 0) paste0("; ", paste(cite_labels(keys), collapse = "; ")) else ""

  list(
    sentence = paste0(own[['lead']], " (", call, cite, ")", tail, "."),
    refs     = refs,
    entry    = which[[1]] )
}


#' Where the call that opens at `open` (the position of its "(") closes:
#' the position of the matching ")", skipping quoted strings; `NA` if it
#' does not close.
#' @noRd
call_end <- function (text, open) {
  chars <- strsplit(text, "")[[1]]
  depth <- 0L
  quote <- ""
  for (i in seq.int(open, length(chars))) {
    ch <- chars[[i]]
    if (nzchar(quote)) { if (ch == quote) quote <- ""; next }
    if (ch %in% c("'", '"')) { quote <- ch; next }
    if (ch == "(") depth <- depth + 1L
    if (ch == ")") { depth <- depth - 1L; if (depth == 0L) return (i) }
  }
  NA_integer_
}


#' References as plain text: Rd's \doi{} and \url{} as addresses, no
#' markdown, as `methods_text(format = "text")` gives them.
#' @noRd
plain_reference <- function (text) {
  text <- gsub("\\\\doi\\{([^}]*)\\}", "https://doi.org/\\1", text)
  text <- gsub("\\\\url\\{([^}]*)\\}", "\\1", text)
  gsub("*", "", text, fixed = TRUE)
}


#' References as cited in the text, as mieco cites them: "Bray & Curtis
#' 1957", "Zhou et al. 2022".
#' @noRd
cite_labels <- function (keys) {
  refs <- mieco::list_references(keys)
  vapply(seq_along(keys), function (i) {
    authors <- refs[['authors']][[i]]
    if (is.na(authors) || is.na(refs[['year']][[i]])) return (keys[[i]])
    parts <- strsplit(authors, "(?<=\\.),\\s+(?:&\\s+)?|,?\\s+&\\s+", perl = TRUE)[[1]]
    et_al <- grepl("^et al", parts)
    names <- trimws(sub(",.*$", "", parts[!et_al]))
    who   <- if (any(et_al) || length(names) > 2) paste(names[[1]], "et al.") else paste(names, collapse = " & ")
    paste(who, refs[['year']][[i]])
  }, character(1))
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


#______________________________________________________________________________
# The preparation.
#______________________________________________________________________________

#' atima's own sentences about the preparation: the samples it kept, the
#' rank, and rarefying, which mieco's history does not show (it starts at
#' the table it was given) or shows unreadably (the group of every
#' feature).
#'
#' @param prep     The preparation used.
#' @param state    The project's state in force.
#' @param n        `list(start, kept, rarefied)`: the number of samples in
#'                 the project, those the preparation kept, and those
#'                 left in the prepared table (after rarefying).
#' @param def      The page's definition, for what it uses instead of the
#'                 shared preparation and why.
#' @param override The parts of the preparation the user chose for this
#'                 page alone, which the sentences say.
#' @param prepared The prepared table's history, for the rarefying call.
#' @return A character vector of sentences.
#' @noRd
prep_methods <- function (prep, state, n, def = NULL, override = NULL, prepared = list()) {

  out <- character(0)

  # The samples.
  kept    <- n[['kept']] < n[['start']]
  count   <- sprintf("%i of the %i samples", n[['kept']], n[['start']])
  control <- state[['roles']][['control']]
  filters <- vapply(names(prep[['samples']]), function (col)
    sprintf("whose %s was %s", col, words_or(sprintf("'%s'", prep[['samples']][[col]]))), character(1))
  only    <- if (length(filters) > 0) sprintf("Only samples %s were analysed", paste(filters, collapse = " and "))
  out_ctl <- if (!is.null(control) && !identical(prep[['controls']], "keep"))
    sprintf("control samples (%s %s) were left out", control[['column']], words_or(sprintf("'%s'", control[['levels']])))

  if (!is.null(only) && !is.null(out_ctl))
    out <- c(out, sprintf("%s, and %s%s.", only, out_ctl, if (kept) paste(", leaving", count) else ""))
  else if (!is.null(only))
    out <- c(out, sprintf("%s (%s).", only, count))
  else if (!is.null(out_ctl))
    out <- c(out, sprintf("%s%s.", lower_first_inv(out_ctl), if (kept) paste(", leaving", count) else ""))
  else if (kept)
    out <- c(out, sprintf("%s were kept.", count))

  if (!is.null(control) && identical(prep[['controls']], "keep"))
    out <- c(out, sprintf("Control samples were those whose %s was %s.",
      control[['column']], words_or(sprintf("'%s'", control[['levels']])) ))

  # The rank.
  if (!is.null(prep[['rank']]))
    out <- c(out, sprintf(
      "The counts of the features were summed by %s, features with none being pooled as '%s' (count_rollup()).",
      prep[['rank']], feature_unclassified ))

  # Rarefying, or why not.
  rarefied <- Filter(function (e) identical(e[['fn']], "rarefy"), prepared)
  shared   <- state[['preparation']][['depth']][['route']]
  if (identical(prep[['depth']][['route']], "rarefy")) {
    lost <- n[['kept']] - (n[['rarefied']] %||% n[['kept']])
    call <- if (length(rarefied) > 0) methods_call("rarefy", rarefied[[1]][['args']]) else sprintf("rarefy(depth = %s)", prep[['depth']][['depth']])
    out  <- c(out, sprintf(
      "Each sample's counts were rarefied to %s reads (%s)%s.",
      format(as.integer(prep[['depth']][['depth']]), big.mark = ","), call,
      if (lost == 1) ", which left out 1 sample with fewer reads"
      else if (lost > 1) sprintf(", which left out %i samples with fewer reads", lost) else "" ))
  } else if (identical(shared, "rarefy") && !is.null(def[['prep']][['depth']]) && is.null(override[['depth']])) {
    out <- c(out, split_sentences(def[['prep']][['why']]))
  } else if (identical(state[['data_type']] %||% "counts", "counts")) {
    out <- c(out, "The counts were not rarefied.")
  } else {
    out <- c(out, sprintf("The %s were used as uploaded.", if (identical(state[['data_type']], "proportions")) "relative abundances" else "abundances"))
  }

  # What the user chose for this analysis alone: what differs from the
  # project's.
  own <- Filter(function (k) !identical(override[[k]], state[['preparation']][[k]]), intersect(c("samples", "rank", "depth"), names(override)))
  if (length(own) > 0)
    out <- c(out, sprintf("This preparation was chosen for this analysis alone (%s).",
      words_and(c(samples = "the samples", rank = "the rank", depth = "the depth")[own])))

  out
}


#' "Control samples" from "control samples".
#' @noRd
lower_first_inv <- function (x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))


#' A call as mieco writes it in a Methods paragraph: `fn(a = 1, b = 'x')`.
#' @noRd
methods_call <- function (fn, args) {
  vals <- vapply(args, function (v) {
    if (is.null(v)) return ("NULL")
    if (is.character(v) && length(v) == 1 && grepl("~", v, fixed = TRUE)) return (v)
    txt <- if (is.character(v)) ifelse(is.na(v), "NA", paste0("'", v, "'")) else vapply(v, function (e) format(e, digits = 7L, trim = TRUE), "")
    if (length(v) != 1) txt <- paste0("c(", paste(txt, collapse = ", "), ")")
    txt
  }, character(1))
  sprintf("%s(%s)", fn, paste(if (length(vals) > 0) paste(names(args), "=", vals), collapse = ", "))
}


#' "a", "a or b", "a, b or c".
#' @noRd
words_or <- function (x) {
  if (length(x) <= 1) return (paste(x, collapse = ""))
  paste(paste(utils::head(x, -1), collapse = ", "), "or", utils::tail(x, 1))
}
