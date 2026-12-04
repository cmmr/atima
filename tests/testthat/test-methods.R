# The Methods paragraph (R/methods-text.R, R/methods-own.R): atima's own
# sentences where mieco can only name a function, and the parts a Report
# merges.


test_that("every function a page calls that mieco can only name has a sentence of atima's", {

  named <- function (fn) {
    m <- unclass(mieco::methods_text(structure(1, .mieco = list(history = list(list(fn = fn, args = list()))))))
    grepl('^(The step "[^"]*" was run|A further step was run) \\(', m[["text"]])
  }
  fns <- unique(unlist(lapply(built_pages(), function (p) lapply(page_def(p)$chain, `[[`, "fn"))))
  fns <- fns[!grepl("^plot_", fns)]
  wrapper <- function (fn) tryCatch(nrow(mieco::list_methods(fn)) > 0, error = function (e) FALSE)
  fns <- fns[!vapply(fns, wrapper, logical(1))]
  generic <- fns[vapply(fns, function (fn) tryCatch(named(fn), error = function (e) FALSE), logical(1))]
  expect_gt(length(generic), 40)
  expect_setequal(setdiff(generic, names(own_methods)), character(0))

  # Each makes a sentence with the function's defaults (and the columns it
  # cannot do without), citing references mieco knows.
  given <- list(groups = "G", y = "Y", subjects = "S", states = "T", treatment = "Tr", time = "Ti",
                numerator = c("a", "b"), denominator = "c", sources = ".source")
  for (fn in names(own_methods)) {
    args <- given[intersect(names(given), names(formals(getExportedValue("mieco", fn))))]
    s <- own_sentence(list(fn = fn, args = args))
    expect_true(is.list(s) && is_scalar_character(s$lead) && nzchar(s$lead), info = fn)
    expect_no_match(s$lead, "NULL|character\\(0\\)|^ ", info = fn)
    expect_true(all(s$keys %in% mieco::list_references()$key), info = fn)
  }
})


test_that("a sentence mieco can only name is rewritten, with its references, keeping the call and permutations", {

  x <- structure(1, .mieco = list(history = list(list(fn = "simper", args = list(groups = "Body Site")))))
  m <- page_methods(list(x))
  expect_match(m$text, "^The contribution of each feature to the Bray-Curtis dissimilarity between the groups of Body Site was found by similarity percentages \\(SIMPER\\)")
  expect_match(m$text, "(simper(groups = 'Body Site'); Clarke 1993), with 999 permutations.", fixed = TRUE)
  expect_no_match(m$text, "The step")
  expect_true(any(startsWith(m$references, "Clarke, K. R. (1993).")))
  expect_identical(names(m$parts), c("preparation", "steps", "figure", "refs"))
  expect_true("clarke1993a" %in% names(m$parts$refs))

  # The input a step was given is not named ("with counts from rarefy()").
  y <- structure(1, .mieco = list(history = list(list(fn = "enterotype", args = list(),
    inputs = list(counts = list(list(fn = "rarefy", args = list(depth = 10))))))))
  m <- page_methods(list(y))
  expect_no_match(m$text, "from rarefy|rarefy\\(")
  expect_match(m$text, "Calinski-Harabasz index (enterotype(); Arumugam et al. 2011; Calinski & Harabasz 1974).", fixed = TRUE)
  expect_identical(call_end("f(a = 'x)', b = (1 + 2))", 2L), 24L)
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
