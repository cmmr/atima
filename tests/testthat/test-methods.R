# The Methods paragraph (R/methods-text.R): mieco's sentences, and the
# parts a Report merges.


test_that("every function a page calls has a sentence of mieco's own", {

  # mieco names any function it has no sentence for as 'The step "<title>"
  # was run'. Since mieco b7fa1d1 none of the pages' functions is one.
  named <- function (fn) {
    m <- unclass(mieco::methods_text(structure(1, .mieco = list(history = list(list(fn = fn, args = list()))))))
    grepl('^(The step "[^"]*" was run|A further step was run) \\(', m[["text"]])
  }
  fns <- unique(unlist(lapply(built_pages(), function (p) lapply(page_def(p)$chain, `[[`, "fn"))))
  fns <- fns[!grepl("^plot_", fns)]
  wrapper <- function (fn) tryCatch(nrow(mieco::list_methods(fn)) > 0, error = function (e) FALSE)
  fns <- fns[!vapply(fns, wrapper, logical(1))]
  expect_gt(length(fns), 40)
  generic <- fns[vapply(fns, function (fn) tryCatch(named(fn), error = function (e) FALSE), logical(1))]
  expect_identical(generic, character(0))
})


test_that("mieco's sentences are kept, with their references, without the R names of their inputs", {

  x <- structure(1, .mieco = list(history = list(list(fn = "simper", args = list(groups = "Body Site")))))
  m <- page_methods(list(x))
  expect_match(m$text, "^The contribution of each feature to the Bray-Curtis dissimilarity between groups was measured by similarity percentages \\(SIMPER")
  expect_match(m$text, "simper(groups = 'Body Site', p_adjust = 'BH'); Clarke 1993), with 999 permutations.", fixed = TRUE)
  expect_true(any(startsWith(m$references, "Clarke, K. R. (1993).")))
  expect_identical(names(m$parts), c("preparation", "steps", "figure", "refs"))
  expect_true("clarke1993a" %in% names(m$parts$refs))

  # The input a step was given is not named ("with counts from rarefy()").
  y <- structure(1, .mieco = list(history = list(list(fn = "enterotype", args = list(),
    inputs = list(counts = list(list(fn = "rarefy", args = list(depth = 10))))))))
  m <- page_methods(list(y))
  expect_no_match(m$text, "from rarefy|rarefy\\(")
  expect_match(m$text, "Jensen-Shannon distances (enterotype(ch = 'medoids'); Arumugam et al. 2011; Calinski & Harabasz 1974).", fixed = TRUE)
  expect_identical(without_inputs("A (f()), with counts from rarefy() and an input from bray(), with 9 permutations."),
                   "A (f()), with 9 permutations.")
})


test_that("the parts of several results make one paragraph: the preparation once, one list of references", {

  a <- list(preparation = c("Shared.", "Rarefied."), steps = c("Bray.", "Test."), figure = character(0), refs = c(k1 = "Ref one."))
  b <- list(preparation = c("Shared.", "Not rarefied."), steps = c("Bray.", "Other."), figure = "Drawn.", refs = c(k1 = "Ref one.", k2 = "Ref two."))
  m <- methods_compose(list(a, b), labels = c("Ordination", "Test"))
  expect_match(m$text, "^Shared\\. For Ordination, rarefied\\. For Test, not rarefied\\. Bray\\. Test\\. Other\\. Drawn\\. Analyses were run in R ")
  expect_identical(sum(m$references == "Ref one."), 1L)
  expect_true(all(c("Ref one.", "Ref two.") %in% m$references))
  expect_length(m$references, 5L)    # and R, mieco, ATIMA
  expect_identical(lower_first(c("The counts", "R was", "ATIMA did")), c("the counts", "R was", "ATIMA did"))
})


test_that("the Report's Methods shows the calls as code and the citations as links to their references", {

  refs <- c("Bray, J. R., & Curtis, J. T. (1957). An ordination.", "Chao, A. (2014). Rarefaction.", "R Core Team (2026). R.",
            "Smith DP (2026a). ATIMA.", "Smith DP (2026b). mieco.")
  text <- paste("Hill numbers (hill_extrapolation(q = c(0, 1, 2), formula = '~ a (b)'); Chao et al. 2014; Nobody 2001).",
                "Distances (bray(); Bray & Curtis 1957), in R 4.6.2 (R Core Team 2026), mieco (Smith 2026b) and ATIMA (Smith 2026a). <i>")
  html <- methods_html(text, refs)

  expect_match(html, "<code>hill_extrapolation(q = c(0, 1, 2), formula = &#39;~ a (b)&#39;)</code>", fixed = TRUE)
  expect_match(html, "<code>bray()</code>", fixed = TRUE)
  expect_match(html, '<a class="cite" href="#ref-2">Chao et al. 2014</a>', fixed = TRUE)
  expect_match(html, '<a class="cite" href="#ref-1">Bray &amp; Curtis 1957</a>', fixed = TRUE)
  expect_match(html, '<a class="cite" href="#ref-3">R Core Team 2026</a>', fixed = TRUE)
  expect_match(html, '<a class="cite" href="#ref-5">Smith 2026b</a>', fixed = TRUE)
  expect_match(html, '<a class="cite" href="#ref-4">Smith 2026a</a>', fixed = TRUE)
  expect_match(html, '<span class="cite">Nobody 2001</span>', fixed = TRUE)
  # "R 4.6.2" is no citation, and the rest is text, escaped.
  expect_no_match(html, "cite\">R 4", fixed = TRUE)
  expect_match(html, "&lt;i&gt;", fixed = TRUE)
  expect_identical(gsub("<[^>]+>", "", html), html_escape(text))

  # As plain text, the calls in backticks, with no space around them.
  expect_identical(methods_backticked("Rarefied (rarefy(depth = 1183)), measured (shannon(); Shannon 1948)."),
                   "Rarefied (`rarefy(depth = 1183)`), measured (`shannon()`; Shannon 1948).")
  expect_match(methods_plain(list(text = "Measured (shannon(); Shannon 1948).", references = "Shannon (1948). X")),
               "Measured (`shannon()`; Shannon 1948).", fixed = TRUE)
})
