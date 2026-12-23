#______________________________________________________________________________
# The Methods paragraph of a page's result (in a worker), and of a Report.
#
# mieco writes one for each result (`mieco::methods_text()`), from the
# result's history, with its references. A page that draws several results
# (an ordination and a test of the same distances) gets one paragraph, in
# four parts, each sentence once:
#
#  1. the preparation, in atima's words (the samples kept, the rank,
#     rarefying, the filter of the taxa): mieco's history starts at the
#     rarefying, which rbiom does with mieco, and its sentences on it, on
#     summing to a rank and on filtering are replaced by atima's, which say
#     more (the samples left out, the pool of features without a name at the
#     rank); the call of the rarefying is mieco's own
#     (`methods_step_call()`). So are those on how each table of a list was
#     prepared (`without_tables()`);
#  2. the steps, in mieco's words (mieco has a sentence, with references,
#     for every function that returns a result), without the R names of the
#     inputs each step was given ("with counts from rarefy()": the sentences
#     before it say what it was given);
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
    m <- tryCatch(methods_text(without_tables(x), format = "text"), error = function (e) NULL)
    if (is.null(m)) next
    m    <- unclass(m)
    refs <- c(refs, m[names(m) != "text"])

    for (s in split_sentences(m[["text"]])) {
      # The software (once, at the end) and the preparation (atima's).
      if (grepl("^Analyses were run with the R package mieco", s)) next
      if (grepl("\\((count_rollup|rarefy|filter_features)\\(", s)) next
      steps <- c(steps, without_inputs(s))
    }
  }

  refs <- refs[!duplicated(names(refs))]
  list(
    preparation = unique(preparation),
    steps       = unique(steps),
    figure      = unique(figure),
    refs        = vapply(refs, function (r) trimws(gsub("[[:space:]]+", " ", r)), "") )
}


#' A result without the names and histories of the tables it was given as
#' a list (`rpca_joint()`'s): which they are and how each was prepared is
#' atima's to say (`second_methods()`), and they are named by the projects'
#' titles, which can have any commas and full stops. mieco's sentence is
#' then "The tables were ordinated together ...".
#' @noRd
without_tables <- function (x) {
  made <- attr(x, ".mieco", exact = TRUE)
  for (i in seq_along(made[['history']])) {
    s <- made[['history']][[i]]
    if (length(s[['tables']]) == 0) next
    s[['inputs']] <- s[['inputs']][setdiff(names(s[['inputs']]), s[['tables']])]
    s[['tables']] <- NULL
    made[['history']][[i]] <- s
  }
  if (!is.null(made)) attr(x, ".mieco") <- made
  x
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
# mieco's sentences, for a reader of the paragraph.
#______________________________________________________________________________

#' A sentence of mieco's without the R names of the inputs it says a step
#' was given (", with counts from rarefy()", ", with an input from
#' bray()"): the sentences before it say what that input is.
#' @noRd
without_inputs <- function (sentence) {
  gsub(", with (?:`?[A-Za-z_.]+`?|an input) from `?[A-Za-z0-9_.]+\\(\\)`?(?: and (?:`?[A-Za-z_.]+`?|an input) from `?[A-Za-z0-9_.]+\\(\\)`?)*",
       "", sentence, perl = TRUE)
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
#'                 left in the prepared table (after rarefying); with
#'                 `features` and `unfiltered`, the taxa a filter kept and
#'                 was given.
#' @param def      The page's definition, for what it uses instead of the
#'                 shared preparation and why.
#' @param override The parts of the preparation the user chose for this
#'                 page alone, which the sentences say.
#' @param rarefy_call The call of the rarefying, as mieco's Methods text
#'                 writes it (`methods_step_call()`); else it is written
#'                 from the depth and seed.
#' @return A character vector of sentences.
#' @noRd
prep_methods <- function (prep, state, n, def = NULL, override = NULL, rarefy_call = NULL) {

  out <- character(0)

  # The samples.
  kept    <- n[['kept']] < n[['start']]
  count   <- sprintf("%i of the %i samples", n[['kept']], n[['start']])
  control <- state[['roles']][['control']]
  filters <- vapply(names(prep[['samples']]), function (col) prep_condition_words(col, prep[['samples']][[col]]), character(1))
  only    <- if (length(filters) > 0) sprintf("Only samples %s were analysed", paste(filters, collapse = " and "))
  out_ctl <- if (!is.null(control) && !identical(prep[['controls']], "keep"))
    sprintf("negative controls (%s %s) were left out", control[['column']], words_or(sprintf("'%s'", control[['levels']])))

  if (!is.null(only) && !is.null(out_ctl))
    out <- c(out, sprintf("%s, and %s%s.", only, out_ctl, if (kept) paste(", leaving", count) else ""))
  else if (!is.null(only))
    out <- c(out, sprintf("%s (%s).", only, count))
  else if (!is.null(out_ctl))
    out <- c(out, sprintf("%s%s.", lower_first_inv(out_ctl), if (kept) paste(", leaving", count) else ""))
  else if (kept && is.null(prep[['only']]))
    out <- c(out, sprintf("%s were kept.", count))
  if (!is.null(prep[['only']]))
    out <- c(out, sprintf("%s: %s, the %s.", if (is.null(only) && is.null(out_ctl)) sprintf("Only %s were analysed", count) else "Of those, only some were analysed",
      paste(vapply(names(prep[['only']]), function (col) sprintf("those whose %s was %s", col, words_or(sprintf("'%s'", prep[['only']][[col]]))), ""), collapse = " or "),
      words_and(state_role_labels[def[['prep']][['only']]]) ))

  if (!is.null(control) && identical(prep[['controls']], "keep"))
    out <- c(out, sprintf("Negative controls were the samples whose %s was %s.",
      control[['column']], words_or(sprintf("'%s'", control[['levels']])) ))

  # Rarefying, or why not.
  shared   <- state[['preparation']][['depth']][['route']]
  if (identical(prep[['depth']][['route']], "rarefy")) {
    lost <- n[['kept']] - (n[['rarefied']] %||% n[['kept']])
    seed <- as.integer(prep[['depth']][['seed']] %||% 0L)
    call <- rarefy_call %||% methods_call("rarefy", c(list(depth = as.integer(prep[['depth']][['depth']])), if (seed != 0L) list(seed = seed)))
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

  # The rank, after rarefying.
  if (!is.null(prep[['rank']]))
    out <- c(out, sprintf(
      "The counts of the features were summed by %s, features with none being pooled as '%s' (count_rollup()).",
      prep[['rank']], feature_unclassified ))

  # The filter of the taxa, after summing them.
  if (prep_filters(prep))
    out <- c(out, sprintf("Only taxa found %s were kept%s (%s).", prep_filter_text(prep),
      if (!is.null(n[['unfiltered']])) sprintf(", %s of %s", format(n[['features']], big.mark = ","), format(n[['unfiltered']], big.mark = ",")) else "",
      methods_call("filter_features", prep_filter_args(prep)) ))

  # What the user chose for this analysis alone: what differs from the
  # project's.
  project <- prep_unmarked(state[['preparation']])
  own <- Filter(function (k) !identical(override[[k]], project[[k]]) && !(length(override[[k]]) == 0 && length(project[[k]]) == 0),
                intersect(c("samples", "rank", "depth", "filter"), names(override)))
  if (length(own) > 0)
    out <- c(out, sprintf("This preparation was chosen for this analysis alone (%s).",
      words_and(c(samples = "the samples", rank = "the rank", depth = "the depth", filter = "the filter of the taxa")[own])))

  out
}


#' The call of a step of the preparation as mieco's Methods text writes it
#' ("rarefy(depth = 1183)"), from the first of the results whose text has
#' it; `NULL` if none does.
#' @param fn  The step's function (`"rarefy"`).
#' @noRd
methods_step_call <- function (results, fn) {
  for (x in results) {
    m <- tryCatch(unclass(methods_text(x, format = "text")), error = function (e) NULL)
    if (is.null(m)) next
    at <- regexpr(sprintf("\\b%s\\([^()]*\\)", fn), m[["text"]], perl = TRUE)
    if (at > 0) return (regmatches(m[["text"]], at))
  }
  NULL
}


#' "Negative controls" from "negative controls".
#' @noRd
lower_first_inv <- function (x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))


#' A call as mieco writes it in a Methods paragraph: `fn(a = 1, b = 'x')`.
#' @noRd
methods_call <- function (fn, args) {
  value <- function (v) {
    if (is.null(v)) return ("NULL")
    if (is.list(v)) {   # a list of values (the `sets` of `varpart()` and `varpart_hierarchical()`), with their names
      n <- names(v) %||% rep("", length(v))
      return (paste0("list(", paste0(ifelse(nzchar(n), paste0("'", n, "' = "), ""), vapply(v, value, ""), collapse = ", "), ")"))
    }
    if (is.character(v) && length(v) == 1 && grepl("~", v, fixed = TRUE)) return (v)
    txt <- if (is.character(v)) ifelse(is.na(v), "NA", paste0("'", v, "'")) else vapply(v, function (e) format(e, digits = 7L, trim = TRUE), "")
    if (length(v) != 1) txt <- paste0("c(", paste(txt, collapse = ", "), ")")
    txt
  }
  vals <- vapply(args, value, character(1))
  sprintf("%s(%s)", fn, paste(if (length(vals) > 0) paste(names(args), "=", vals), collapse = ", "))
}


#' "a", "a and b", "a, b and c".
#' @noRd
words_and <- function (x) {
  x <- as.character(x)
  if (length(x) <= 1) return (paste(x, collapse = ""))
  paste(paste(utils::head(x, -1), collapse = ", "), "and", utils::tail(x, 1))
}


#' "a", "a or b", "a, b or c".
#' @noRd
words_or <- function (x) {
  if (length(x) <= 1) return (paste(x, collapse = ""))
  paste(paste(utils::head(x, -1), collapse = ", "), "or", utils::tail(x, 1))
}


#______________________________________________________________________________
#' The Methods paragraph in parts, as the app shows it (`js/methods.js`):
#' plain text, the calls it names, and its citations, each with the
#' number of its reference in `refs` (`NA` if none). The parts' texts
#' joined are the paragraph.
#' @param refs  The references, in the order of the list.
#' @return A list of `list(kind = "text"|"code"|"cite", text, ref)`.
#' @noRd
methods_segments <- function (text, refs = character(0)) {

  text  <- paste(as.character(text), collapse = " ")
  chars <- strsplit(text, "")[[1]]
  out   <- list()
  add   <- function (kind, x, ref = NA_integer_) if (nzchar(x)) out[[length(out) + 1L]] <<- list(kind = kind, text = x, ref = ref)

  # Where the parenthesis at `open` closes, quotes skipped; 0 if it does not.
  closing <- function (open) {
    depth <- 0L; quote <- ""
    for (i in seq.int(open, length(chars))) {
      ch <- chars[[i]]
      if (nzchar(quote)) { if (ch == quote) quote <- ""; next }
      if (ch %in% c("'", '"')) quote <- ch
      else if (ch == "(") depth <- depth + 1L
      else if (ch == ")") { depth <- depth - 1L; if (depth == 0L) return (i) }
    }
    0L
  }

  # The citations in a stretch of text between calls.
  said <- function (s) {
    if (!nzchar(s)) return (invisible())
    m <- gregexpr(methods_cite_pattern, s, perl = TRUE)[[1]]
    if (m[[1]] < 0) return (add("text", s))
    starts <- attr(m, "capture.start"); lens <- attr(m, "capture.length")
    at <- 1L
    for (k in seq_along(m)) {
      start <- starts[k, 2]
      names <- substr(s, start, start + lens[k, 2] - 1L)
      year  <- substr(s, starts[k, 3], starts[k, 3] + lens[k, 3] - 1L)
      if (start > at) add("text", substr(s, at, start - 1L))
      first <- strsplit(names, " et al\\.| & | and ")[[1]][[1]]
      add("cite", paste(names, year), which(startsWith(refs, first) & grepl(sprintf("(%s)", year), refs, fixed = TRUE))[1])
      at <- starts[k, 3] + lens[k, 3]
    }
    if (at <= nchar(s)) add("text", substr(s, at, nchar(s)))
  }

  calls <- gregexpr("[A-Za-z_.][A-Za-z0-9_.]*\\(", text, perl = TRUE)[[1]]
  at    <- 1L
  if (calls[[1]] > 0) for (k in seq_along(calls)) {
    start <- calls[[k]]
    open  <- start + attr(calls, "match.length")[[k]] - 1L
    if (start < at) next
    if (start > 1L && grepl("[A-Za-z0-9_.]", chars[[start - 1L]])) next
    if (!grepl("[a-z]", substr(text, start, open))) next
    end <- closing(open)
    if (end == 0L) next
    said(substr(text, at, start - 1L))
    add("code", substr(text, start, end))
    at <- end + 1L
  }
  said(substr(text, at, nchar(text)))
  out
}


#' The Methods paragraph as HTML, for the Report: the calls it names as
#' code, its citations quietly, each a link to its reference
#' (`#ref-<n>`, the list's items' ids), as the app shows it
#' (`js/methods.js`). Everything else is escaped text.
#' @param refs  The references, in the order of the list.
#' @noRd
methods_html <- function (text, refs = character(0)) {
  e <- html_escape
  paste(vapply(methods_segments(text, refs), FUN.VALUE = "", function (p) switch(p[['kind']],
    code = sprintf("<code>%s</code>", e(p[['text']])),
    cite = if (is.na(p[['ref']])) sprintf('<span class="cite">%s</span>', e(p[['text']]))
           else sprintf('<a class="cite" href="#ref-%i">%s</a>', p[['ref']], e(p[['text']])),
    e(p[['text']]) )), collapse = "")
}


#' The Methods paragraph as plain text, with the calls it names in
#' backticks, as Markdown writes code: "(`rarefy(depth = 1183)`)".
#' @noRd
methods_backticked <- function (text) {
  paste(vapply(methods_segments(text), FUN.VALUE = "", function (p)
    if (identical(p[['kind']], "code")) paste0("`", p[['text']], "`") else p[['text']]), collapse = "")
}

# A citation, between "(" or "; " and ")" or ";": capitalised names, maybe
# "et al." or "& <name>", then a year with its letter (`methods_html()`;
# `js/methods.js` has the same).
methods_cite_pattern <- paste0(
  "(\\(|; )((?:[A-Z][A-Za-z\u00C0-\u024F'\u2019-]*)(?: [A-Z][A-Za-z\u00C0-\u024F'\u2019-]*)*",
  "(?: et al\\.)?(?: (?:&|and) [A-Z][A-Za-z\u00C0-\u024F'\u2019-]*)?) ((?:1[5-9]|20)\\d\\d[a-z]?)(?=\\)|;)" )
