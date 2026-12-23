# What each figure is for and how to read it (`R/plot-descriptions.R`,
# `js/plot-about.js`): every plot of every page has a description, its
# placeholders name controls the page has, and it reads well with and
# without each value.

# `js/plot-about.js` in V8, as `test-frontend.R` loads a script.
about_js <- function () {
  testthat::skip_if_not_installed("V8")
  js  <- V8::v8()
  src <- paste(readLines(system.file("www", "js", "plot-about.js", package = "atima"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  js$eval(gsub("(^|\n)export ", "\\1", src))
  js
}

test_that("every plot of every page has a description, and every description is of a plot", {

  summary <- biom_summary(withCallingHandlers(rbiom::hmp50, warning = function (w) invokeRestart("muffleWarning")))
  state   <- state_effective(list(), summary$detected)

  for (id in built_pages()) {
    def   <- page_def(id)
    # (A plot that only a split result has is described by its split.)
    plots <- Filter(function (p) !isTRUE(p$split_only), plot_schemas(def, wired_defaults(def$wired, state)))
    keys  <- vapply(plots, function (p) paste(p$step, p$type, sep = "/"), "")
    # (One method's own, by "<step>/<type>@<method>", is of a method that can
    # draw it.)
    texts <- names(plot_descriptions[[id]])
    own   <- grepl("@", texts, fixed = TRUE)
    expect_setequal(texts[!own], keys)
    for (key in texts[own]) {
      p <- plots[[match(sub("@.*$", "", key), keys)]]
      expect_true(sub("^.*@", "", key) %in% (unlist(p$methods) %||% vapply(step_choices(def$chain[[p$step]]), `[[`, "", "id")), info = paste(id, key))
    }

    # A placeholder names a control of the plot or of a step of the page
    # (or the preparation's rank); brackets are balanced, not nested.
    names <- unique(c(".rank", unlist(lapply(plots, function (p) vapply(p$params, `[[`, "", "name"))),
      unlist(lapply(names(def$chain), function (s) {
        step <- def$chain[[s]]
        fns  <- unique(c(step$fn, unlist(lapply(step_choices(step), function (ch) c(ch$wrapper, ch$fn)))))
        took <- unlist(lapply(fns[!is.na(fns) & fns %in% names(mieco::mieco_schema())], function (f) vapply(mieco_entry(f)$params, `[[`, "", "name")))
        c(took, paste0(s, ".", took), step_selector(step))
      }))))
    for (key in texts) {
      text <- plot_descriptions[[id]][[key]]
      info <- paste(id, key)
      expect_true(is.character(text) && length(text) == 1 && nchar(text) > 80, info = info)
      expect_false(grepl("[^ -~]", text), info = info)
      used <- regmatches(text, gregexpr("\\{[.A-Za-z_][.A-Za-z0-9_]*\\}", text))[[1]]
      expect_true(all(gsub("[{}]", "", used) %in% names), info = paste(info, paste(used, collapse = " ")))
      expect_identical(gsub("[^][]", "", text), strrep("[]", nchar(gsub("[^[]", "", text))), info = info)
      # Two to five sentences.
      n <- length(gregexpr("[.!?]( |$)", text)[[1]])
      expect_true(n >= 2 && n <= 5, info = paste(info, n))
    }
  }

  # The page schema gives each plot its description.
  schema <- page_schema("ordination", summary, state)
  scatter <- Find(function (p) p$type == "scatter", schema$plots)
  expect_identical(scatter$describe, plot_descriptions$ordination$`ord/scatter`)
})


test_that("a description takes the choices on screen, and leaves out cleanly what has no value", {

  js <- about_js()
  fill <- function (text, values) {
    js$assign("values", values)
    js$get(sprintf("fillDescription(%s, n => values[n] === undefined ? null : values[n])", jsonlite::toJSON(text, auto_unbox = TRUE)))
  }

  text <- plot_descriptions$ordination$`ord/scatter`
  full <- fill(text, list(method = "Principal Coordinates Analysis", metric = "Bray-Curtis Dissimilarity", groups = "Body Site"))
  expect_match(full, "A map of the samples by Principal Coordinates Analysis in which samples close together have similar communities (Bray-Curtis Dissimilarity), colored by Body Site.", fixed = TRUE)
  none <- fill(text, setNames(list(), character(0)))
  expect_match(none, "^A map of the samples in which samples close together have similar communities\\. Each axis")

  # Every description, with every value and with none: no placeholder, no
  # empty bracket, no "undefined", no doubled space or space before a stop.
  for (id in names(plot_descriptions)) for (key in names(plot_descriptions[[id]])) {
    text <- plot_descriptions[[id]][[key]]
    used <- unique(gsub("[{}]", "", regmatches(text, gregexpr("\\{[.A-Za-z_][.A-Za-z0-9_]*\\}", text))[[1]]))
    some <- if (length(used)) as.list(setNames(paste0("<", used, ">"), used)) else setNames(list(), character(0))
    for (out in list(fill(text, some), fill(text, setNames(list(), character(0))), fill(text, lapply(some, function (x) "")))) {
      info <- paste(id, key, out)
      expect_no_match(out, "[{}]|\\[|\\]|undefined|null|\\(\\)|  | [,.;:)]", info = info)
      expect_match(out, "^[A-Z].*\\.$", info = info)
    }
    expect_identical(fill(text, some) == fill(text, setNames(list(), character(0))), length(used) == 0, info = paste(id, key))
  }

  # A list of values reads "a and b"; nothing, false or NaN is no value.
  expect_identical(fill("Colored[ by {groups}].", list(groups = list("Sex", "Age"))), "Colored by Sex and Age.")
  expect_identical(fill("Colored[ by {groups}].", list(groups = list())), "Colored.")
  expect_identical(fill("Colored[ by {groups}].", list(groups = FALSE)), "Colored.")
  expect_identical(fill("Colored[ by {groups}].", list(groups = "undefined")), "Colored.")
})


test_that("how much of the description shows is the user's choice, kept for every page", {

  js <- about_js()
  expect_identical(js$get("ABOUT_KEY"), "plot_about")
  # One line, or all of it; a 0 kept from when it could be folded away to
  # nothing is one line now.
  expect_identical(js$get("[aboutState(null), aboutState(undefined), aboutState(0), aboutState(1), aboutState(2), aboutState(7), aboutState('x')]"), c(1L, 1L, 1L, 1L, 2L, 1L, 1L))

  # The page reads and writes it in the browser's storage (not the page's
  # address), above the figure and under its warnings, on the left of the
  # row the figure's tools end; "more..." and "less" are buttons that say
  # what they do, and "more..." shows only when the line is cut short.
  src <- paste(readLines(system.file("www", "js", "pages", "analysis.js", package = "atima"), warn = FALSE), collapse = "\n")
  expect_match(src, "setPref(ABOUT_KEY, aboutState(n));", fixed = TRUE)
  expect_match(src, "h('div.pane.figure-pane', warnings, figureHead, figureBox)", fixed = TRUE)
  expect_match(src, "figureHead.append(h('div.plot-tools', embed ? null : keepBtn, sizeBtn, downloadSplit));", fixed = TRUE)
  expect_match(src, "'aria-controls': aboutId, 'aria-expanded': 'false',", fixed = TRUE)
  expect_match(src, "'aria-controls': aboutId, 'aria-expanded': 'true',", fixed = TRUE)
  expect_match(src, "onclick: () => setAbout(2) }, 'more\\u2026');", fixed = TRUE)
  expect_match(src, "onclick: () => setAbout(1) }, 'less');", fixed = TRUE)
  expect_match(src, "aboutMore.hidden = aboutText.scrollWidth <= aboutText.clientWidth;", fixed = TRUE)
  expect_no_match(src, "plot-about-btn|plot-about-tools|sr-only', n === 0")
  expect_no_match(src, "ABOUT_KEY[^\n]*buildHash", perl = TRUE)
  # The tools are the figure's: not in the tab bar.
  tabs <- sub("(?s).*function drawTabs\\(plots\\) \\{(.*?)\n  \\}\n.*", "\\1", src, perl = TRUE)
  expect_no_match(tabs, "plot-tools", fixed = TRUE)
  css <- paste(readLines(system.file("www", "css", "app.css", package = "atima"), warn = FALSE), collapse = "\n")
  expect_match(css, ".figure-head { flex: none; display: flex; align-items: flex-start; gap: 12px; min-height: 30px; margin: 0 0 6px; }", fixed = TRUE)
  expect_no_match(css, "plot-about-btn|plot-about-tools")
})
