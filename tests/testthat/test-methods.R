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
