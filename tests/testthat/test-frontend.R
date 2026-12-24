# The front end has no build step and no test runner of its own, so these
# tests read its files: that everything a page loads is shipped with the
# package, that nothing is fetched from another host, and that the few places
# where HTML is inserted stay few.

www <- function (...) system.file("www", ..., package = "atima")

read_text <- function (path) paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

# Our own files, as paths relative to inst/www. `js/migration.js` is the old
# import code, kept only as the reference for renovation step 8.
own_files <- function (pattern) {
  files <- list.files(www(), pattern = pattern, recursive = TRUE)
  files[!startsWith(files, "assets/") & files != "js/migration.js"]
}

all_matches <- function (text, pattern) unlist(regmatches(text, gregexpr(pattern, text, perl = TRUE)))

# "js/pages" + "../dom.js" -> "js/dom.js"
resolve_import <- function (dir, import) {
  out <- character(0)
  for (part in strsplit(paste0(dir, "/", import), "/", fixed = TRUE)[[1]]) {
    if (part == "..")     out <- out[-length(out)]
    else if (part != ".") out <- c(out, part)
  }
  paste(out, collapse = "/")
}


test_that("the app's page is served with its version numbers and a strict policy", {

  REQ  <- local_test_req()
  resp <- handle_request(fake_request("GET", "/"), test_app(REQ))

  expect_identical(resp$status, 200L)
  expect_match(resp$headers[['Content-Type']], "text/html")
  expect_match(resp$body, as.character(packageVersion("atima")), fixed = TRUE)
  expect_no_match(resp$body, "{{", fixed = TRUE)

  # Nothing from another host, and no script written into the page.
  csp <- resp$headers[['Content-Security-Policy']]
  expect_match(csp, "default-src 'self'", fixed = TRUE)
  expect_match(csp, "script-src 'self'(;|$)")
  expect_no_match(csp, "unsafe")
  expect_no_match(resp$body, "<script(?![^>]*\\bsrc=)", perl = TRUE)
  expect_no_match(resp$body, "\\son[a-z]+\\s*=", perl = TRUE)

  # The same page for a project's address.
  expect_identical(handle_request(fake_request("GET", "/hmp50"), test_app(REQ))$body, resp$body)
})


test_that("a page address with parameters the server does not know still loads", {

  # Found in the browser (step 7): "/hmp50?r=1" answered 400 with a JSON
  # body. Links gather such parameters ("?utm_source=", "?fbclid=").
  REQ <- local_test_req()

  for (path in c("/", "/hmp50")) {
    resp <- handle_request(fake_request("GET", path, query = "?utm_source=mail&r=1"), test_app(REQ))
    expect_identical(resp$status, 200L, info = path)
    expect_match(resp$body, "<title>ATIMA</title>", fixed = TRUE)
  }

  # An address that cannot be a page is told so in HTML, not JSON.
  resp <- handle_request(fake_request("GET", paste0("/", strrep("a", 101))), test_app(REQ))
  expect_identical(resp$status, 400L)
  expect_match(resp$body, "^<!DOCTYPE html>")
})


test_that("every file the page and its scripts refer to is shipped", {

  index <- read_text(www("index.html"))
  refs  <- all_matches(index, '(?:src|href)="\\K/www/[^"]+')
  expect_gt(length(refs), 5)
  for (ref in refs)
    expect_true(file.exists(www(sub("^/www/", "", ref))), info = ref)

  # Paths written in scripts and styles ("/www/img/..."), except those put
  # together at run time.
  for (file in own_files("\\.(js|css)$")) {
    refs <- all_matches(read_text(www(file)), "/www/[A-Za-z0-9_./-]+\\.[a-z0-9]+(?=['\"`)])")
    for (ref in refs)
      expect_true(file.exists(www(sub("^/www/", "", ref))), info = paste(file, ref))
  }

  # The template files the upload buttons point to (test-import.R reads
  # them).
  templates <- unique(unlist(lapply(own_files("\\.js$"), function (file) {
    all_matches(read_text(www(file)), "[a-z-]+-template\\.[a-z]+") })))
  expect_setequal(templates, list.files(www("templates")))
  expect_length(templates, 2)
})


test_that("what can be uploaded is said beside the upload buttons, with the limit", {

  actions <- read_text(www("js", "actions.js"))

  # One text, for the pages that have an upload button.
  help <- sub("(?s).*export function uploadHelp\\(\\) \\{(.*?)\n\\}.*", "\\1", actions, perl = TRUE)
  # rbiom 3.1.0 reads neither QIIME 2 artifacts nor mothur files, and
  # comma-separated tables only in a form spreadsheets do not write.
  for (word in c("BIOM", "QIIME 2 artifacts and mothur files cannot be read yet", "tab-separated", "maxUploadMb()", "Templates"))
    expect_match(help, word, fixed = TRUE)

  for (page in c("pages/projects.js", "upload.js"))
    expect_match(read_text(www("js", page)), "uploadHelp()", fixed = TRUE)

  # The home page only names the files: its button opens the steps, which
  # say the rest.
  home <- read_text(www("js", "pages", "home.js"))
  expect_match(home, "BIOM file or a plain table", fixed = TRUE)
  expect_no_match(home, "uploadHelp", fixed = TRUE)

  # The limit is the server's, and a file over it is not sent.
  expect_match(actions, "store.get('conf').max_upload_mb", fixed = TRUE)
  expect_match(actions, "if (!file || tooLarge(file)) return false;", fixed = TRUE)

  # No page still says that only BIOM files are taken.
  for (file in own_files("\\.(js|css)$"))
    expect_no_match(read_text(www(file)), "Upload a BIOM file|Drop a BIOM file")
})


test_that("every script is a module that main.js reaches, and every import exists", {

  scripts <- own_files("\\.js$")
  reached <- character(0)
  queue   <- "js/main.js"

  while (length(queue) > 0) {
    file  <- queue[[1]]
    queue <- queue[-1]
    if (file %in% reached) next
    reached <- c(reached, file)

    expect_true(file.exists(www(file)), info = file)
    imports <- all_matches(read_text(www(file)), "(?<=from ')[^']+(?=')")
    for (import in imports) {
      expect_match(import, "^\\.{1,2}/", info = paste(file, "imports", import))
      queue <- c(queue, resolve_import(dirname(file), import))
    }
  }

  expect_setequal(reached, scripts)
})


test_that("every script is valid JavaScript", {

  # A script with a syntax error stops the whole app from starting, and
  # nothing else here would notice. V8 checks scripts, not modules, so the
  # import lines go and `export` is dropped from the declarations.
  testthat::skip_if_not_installed("V8")
  js <- V8::v8()

  for (file in own_files("\\.js$")) {
    lines <- readLines(www(file), warn = FALSE, encoding = "UTF-8")
    lines <- lines[!grepl("^import\\s.*\\sfrom\\s+'[^']+';\\s*$", lines)]
    lines <- sub("^export\\s+(default\\s+)?", "", lines)
    code  <- paste(c("async function module_body () {", lines, "}"), collapse = "\n")
    expect_true(js$validate(code), info = file)
  }

  # The check itself can tell a broken script from a sound one.
  expect_false(js$validate("const a = 'it's broken';"))
})


test_that("no page of the app asks another host for anything", {

  # Addresses of other hosts may only appear as links for people to follow.
  links <- c(
    "https://www.bcm.edu/",
    "https://www.bcm.edu/research/centers/metagenomics-and-microbiome-research",
    # The guides (About > Docs; the AI apps page and Home's line on them).
    "https://cmmr.github.io/atima/articles/getting-started.html",
    "https://cmmr.github.io/atima/articles/using-ai-apps.html",
    "https://cmmr.github.io/atima/articles/ai-apps.html",
    "https://github.com/cmmr/atima",
    # Where an error that may be ATIMA's says to report it (js/widgets.js).
    "https://github.com/cmmr/atima/issues",
    # mieco, which works out every result: on the "How to cite" page.
    "https://github.com/cmmr/mieco",
    # On the administrators' Usage page: its documentation, and the credit
    # the licence of DB-IP's lookup files asks for.
    "https://cmmr.github.io/atima/articles/server.html#usage",
    "https://db-ip.com",
    # The name of the SVG namespace (js/charts.js). Nothing is fetched from it.
    "http://www.w3.org/2000/svg" )

  for (file in own_files("\\.(html|js|css)$")) {
    text  <- read_text(www(file))
    hosts <- all_matches(text, "https?://[A-Za-z0-9.-]+\\.[a-z]{2,}[^\\s'\"`)<]*")
    expect_true(all(hosts %in% links), info = paste(file, paste(setdiff(hosts, links), collapse = " ")))
    expect_no_match(text, "(src|href)\\s*[=:]\\s*['\"]//|url\\(\\s*['\"]?//", info = file)
  }

  # The vendored style sheets load their fonts from beside themselves.
  for (file in list.files(www("assets"), pattern = "\\.css$", recursive = TRUE)) {
    text <- read_text(www("assets", file))
    expect_no_match(text, "@import", info = file)
    expect_no_match(text, "url\\(\\s*['\"]?(https?:)?//", info = file)
  }
})


test_that("HTML is inserted in two places only, and nothing is evaluated", {

  inserts <- list()
  for (file in own_files("\\.js$")) {
    text <- read_text(www(file))
    n <- length(all_matches(text, "\\.(innerHTML|outerHTML)\\s*=[^=]"))
    if (n > 0) inserts[[file]] <- n
    expect_no_match(text, "insertAdjacentHTML|document\\.write|\\beval\\(|new Function\\(|setAttribute\\('on", info = file)
  }

  # serverHtml() in dom.js, and the table cells the server has escaped.
  expect_identical(inserts, list("js/dom.js" = 1L, "js/tables.js" = 1L))
})


test_that("the licence of every vendored library is recorded", {

  licences <- read_text(www("assets", "LICENSES.md"))
  for (entry in setdiff(list.files(www("assets")), "LICENSES.md"))
    expect_match(licences, entry, fixed = TRUE, info = entry)
})


test_that("the navigation lists the ten areas and their pages, with short labels", {

  overview <- jsonlite::fromJSON(toJSON(api_schema(list()), auto_unbox = TRUE), simplifyVector = FALSE)

  # The ten areas, in the registry's order, each with its pages: every page
  # is listed, built or not, and its link is "#/page/<id>".
  expect_identical(vapply(overview$areas, `[[`, "", "id"), names(page_areas))
  ids <- unlist(lapply(overview$areas, function (a) vapply(a$pages, `[[`, "", "id")))
  expect_setequal(ids, names(page_registry()))
  built <- unlist(lapply(overview$areas, function (a) Filter(function (p) isTRUE(p$built), a$pages)))
  expect_identical(unname(built[names(built) == "id"]), built_pages())
  expect_true("ordination" %in% built_pages())

  main <- read_text(www("js", "main.js"))
  expect_match(main, "(schema.areas || []).map(area =>", fixed = TRUE)
  expect_match(main, "navLink(`#/page/${page.id}`", fixed = TRUE)
  expect_match(main, "page:     { show: analysis.show", fixed = TRUE)

  # A page's link fits one line of the navigation, 124 pixels: 19
  # characters at most ("Log-ratio signature"); an area's heading, 104
  # pixels in a bolder face, 15 ("Alpha diversity", "Diff. abundance").
  labels <- unlist(lapply(overview$areas, function (a) vapply(a$pages, `[[`, "", "label")))
  expect_true(all(nchar(labels) <= 19L), info = paste(labels[nchar(labels) > 19L], collapse = ", "))
  areas <- vapply(overview$areas, `[[`, "", "label")
  expect_true(all(nchar(areas) <= 15L), info = paste(areas[nchar(areas) > 15L], collapse = ", "))
  expect_identical(anyDuplicated(labels), 0L)

  # The links written in main.js: navLink('#/page', 'Label', ...).
  labels <- all_matches(main, "navLink\\('#/[a-z]{1,20}', '\\K[^']+(?=')")
  expect_gte(length(labels), 5)
  expect_true(all(c("Privacy", "Cite", "Home") %in% labels))
  # Importing from an older atima is in the account's menu, not the sidebar.
  expect_false("Import" %in% labels)
  expect_match(main, "{ label: 'Import older projects', icon: 'file-import', href: '#/legacy' }", fixed = TRUE)
  labels <- c(labels, all_matches(main, "navOutside\\([A-Z_]{1,20}, '\\K[^']+(?=')"))
  expect_true(all(c("Docs", "GitHub") %in% labels))
  # Short, apart from "Guided Analysis", the one link of its own section.
  expect_true("Guided Analysis" %in% labels)
  expect_true(all(nchar(labels) <= 15L), info = paste(labels[nchar(labels) > 15L], collapse = ", "))
  expect_true(all(nchar(setdiff(labels, "Guided Analysis")) <= 12L), info = paste(labels[nchar(labels) > 12L], collapse = ", "))
})


test_that("no page or script writes a style or a script into the page", {

  # The Content-Security-Policy forbids both, so they would silently not apply.
  for (file in own_files("\\.html$")) {
    text <- read_text(www(file))
    expect_no_match(text, "<style|\\sstyle\\s*=", info = file)
    expect_no_match(text, "\\son[a-z]+\\s*=", perl = TRUE, info = file)
  }

  # Scripts set styles through `element.style`, which the policy allows,
  # never by writing a style attribute or a style element.
  for (file in own_files("\\.js$")) {
    text <- read_text(www(file))
    expect_no_match(text, "setAttribute\\(\\s*['\"]style|cssText|createElement\\(\\s*['\"]style|h\\('style", info = file)
    expect_no_match(text, "style=\\\\?['\"]", info = file)
  }
})


# The pure scripts (no page, no imports) run here in V8: `js/schema.js`
# with the real Ordination page schema and project, `js/address.js` and
# `js/render.js`.
local_js <- function (...) {
  testthat::skip_if_not_installed("V8")
  js <- V8::v8()
  for (file in c(...)) {
    src <- read_text(www("js", file))
    expect_no_match(src, "(^|\n)import ", info = file)
    js$eval(gsub("(^|\n)export ", "\\1", src))
  }
  js
}

# The open hmp50 project and its Ordination page, as the browser has them.
local_ordination_js <- function (env = parent.frame()) {
  op <- local_open_project(env)
  js <- local_js("schema.js")
  js$eval(paste0("const biom = ", toJSON(op$BIOM, auto_unbox = TRUE, null = "null", digits = NA), ";"))
  js$eval(paste0("const schema = (", op$post("/api/page/schema", list(page = "ordination"))$body, ").page;"))
  js$eval("const step = name => schema.steps.find(s => s.name === name);")
  list(js = js, op = op)
}


test_that("the page's controls become the request the server checks", {

  x  <- local_ordination_js()
  js <- x$js

  # Nothing set: every step that is on, with its selector's default, and the
  # optional test left off.
  expect_identical(js$get("JSON.stringify(request(schema, {}).steps.test)"), "false")
  expect_identical(js$get("typeof request(schema, {}).steps.dist.metric"), "string")

  # Values the user set go with the step; those without an effect do not.
  js$eval("const r = request(schema, { values: { dist: { metric: 'jaccard' }, test: { groups: 'Body Site' } }, on: { test: true }, plot: { step: 'ord', type: 'scatter' } });")
  expect_identical(js$get("r.steps.dist.metric"), "jaccard")
  expect_identical(js$get("typeof r.steps.test"), "object")
  expect_identical(js$get("r.plot.step"), "ord")

  # The server takes the request as it is.
  resp <- x$op$post("/api/page/run", list(page = "ordination", request = js$get("r", simplifyVector = FALSE)))
  expect_identical(resp$status, 200L, info = resp$body)

  # The selector's choices: mieco's tiers, recommended first, with what to
  # say about each; a metric that needs a tree is offered only with one.
  groups <- js$get("choiceGroups(step('dist').params.find(p => p.name === 'metric'))", simplifyVector = FALSE)
  expect_identical(groups[[1]]$label, "Recommended")
  expect_true(all(vapply(unlist(lapply(groups, `[[`, "choices"), recursive = FALSE), function (ch) is.character(ch$id), logical(1))))

  # The columns a control may name: those not ignored, with their class.
  expect_true("Body Site" %in% js$get("columns(biom, 'categorical').map(c => c.name)"))
  expect_false("Age" %in% js$get("columns(biom, 'categorical').map(c => c.name)"))
})


test_that("settings that no longer suit the page or the project are dropped", {

  js <- local_ordination_js()$js

  js$eval("
    const kept = prune(schema, {
      values: { dist: { metric: 'no-such-metric', nonsense: 1 }, test: { groups: 'No Such Column' } },
      plotValues: { 'ord/scatter': { color_by: 'Body Site', bogus: 2 }, 'nope/none': { a: 1 } },
      plot: { step: 'ord', type: 'no-such-plot' } }, biom);")

  expect_identical(js$get("JSON.stringify(kept.values.dist)"), "{}")
  expect_identical(js$get("JSON.stringify(kept.values.test)"), "{}")
  expect_identical(js$get("Object.keys(kept.plotValues)"), "ord/scatter")
  expect_false(js$get("'bogus' in kept.plotValues['ord/scatter']"))
  expect_true(js$get("kept.plot === null"))

  # A control's conditions: with no effect, it says why.
  expect_identical(js$get("whenText({ when: [{ param: 'method', is: ['nmds', 'pcoa'] }] })"), "Only used when method is nmds or pcoa.")
  expect_true(js$get("holds({ when: [{ param: 'k', not_null: true }] }, () => 3)"))
  expect_false(js$get("holds({ when: [{ param: 'k', is: 'a' }] }, () => 'b')"))
  # mieco's other conditions: not, is_null, and a range.
  expect_identical(js$get("whenText({ when: [{ param: 'by', not: 'coverage' }, { param: 'k', is_null: true }] })"), "Only used when by is not coverage and k is not set.")
  expect_true(js$get("holds({ when: [{ param: 'by', not: 'coverage' }] }, () => 'depth')"))
  expect_false(js$get("holds({ when: [{ param: 'by', not: 'coverage' }] }, () => 'coverage')"))
  expect_true(js$get("holds({ when: [{ param: 'k', is_null: true }] }, () => null)"))
  # Any one of several (beta_div()'s pseudocount: a norm or a metric that
  # takes logs).
  js$eval("var pc = { when: [{ any: [{ param: 'norm', is: ['clr', 'log'] }, { param: 'metric', is: ['aitchison'] }] }] };")
  expect_true(js$get("holds(pc, n => ({ norm: 'none', metric: 'aitchison' })[n])"))
  expect_true(js$get("holds(pc, n => ({ norm: 'clr', metric: 'bray' })[n])"))
  expect_false(js$get("holds(pc, n => ({ norm: 'none', metric: 'bray' })[n])"))
  expect_identical(js$get("whenText(pc)"), "Only used when norm is clr or log or metric is aitchison.")
  expect_false(js$get("holds({ when: [{ param: 'k', max: 2 }] }, () => 3)"))

  # The ranks a feature can be grouped by: those coarser than the
  # preparation's.
  expect_identical(js$get("coarserRanks({ ranks: ['.otu', 'Phylum', 'Family', 'Genus'] })"), c("Phylum", "Family", "Genus"))
  expect_identical(js$get("coarserRanks({ ranks: ['.otu', 'Phylum', 'Family', 'Genus'] }, 'Family')"), "Phylum")
})


test_that("a stored choice that mieco no longer offers is back at its default, judged by the method chosen", {

  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  js <- local_js("schema.js")
  js$eval(paste0("const biom = ", toJSON(op$BIOM, auto_unbox = TRUE, null = "null", digits = NA), ";"))
  js$eval(paste0("const da = (", op$post("/api/page/schema", list(page = "da-test"))$body, ").page;"))

  # A method's own `norm` is judged by that method's choices: the Wilcoxon
  # test offers CLR, DESeq2 does not. Kept from another method, it is
  # dropped when the method changes (the page prunes as settings change).
  expect_identical(js$get("prune(da, { values: { test: { test: 'da_wilcoxon', norm: 'clr' } } }, biom).values.test.norm"), "clr")
  expect_false(js$get("'norm' in prune(da, { values: { test: { test: 'deseq2', norm: 'clr' } } }, biom).values.test"))
  expect_identical(js$get("prune(da, { values: { test: { test: 'deseq2', norm: 'tmm' } } }, biom).values.test.norm"), "tmm")
  analysis <- read_text(www("js", "pages", "analysis.js"))
  expect_match(analysis, "st = S.prune(schema, { ...st, values: { ...st.values, [step]: mine } }", fixed = TRUE)

  # The server does the same with a request that still has it: no need, no
  # error, and the default runs.
  resp <- op$post("/api/page/resolve", list(page = "da-test", request = list(steps = list(test = list(test = "deseq2", norm = "clr")))))
  expect_identical(resp$status, 200L, info = resp$body)
  expect_length(response_json(resp)$needs, 0L)
})


test_that("choices a rule refuses with the other settings are disabled with mieco's reason, and a value they rule out needs changing", {

  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  js <- local_js("schema.js")
  js$eval(paste0("const da = (", op$post("/api/page/schema", list(page = "da-test"))$body, ").page;"))
  sent <- list(page = "da-test", request = list(steps = list(test = list(test = "maaslin2", transform = "log", norm = "clr"))))
  js$eval(paste0("const answer = { ...", op$post("/api/page/resolve", sent)$body, ", fresh: true };"))
  js$eval("const step = withSaid(da.steps[0], saidFor(answer, 'test'));
           const own  = name => step.methods.maaslin2.find(p => p.name === name);")

  # MaAsLin 2's transform and norm: each of the two marks the other's
  # choice, with mieco's reason; the selector's choices keep theirs.
  expect_match(js$get("own('norm').ruled.clr"), "Normalization can't be Centered Log Ratio when Transform is log", fixed = TRUE)
  expect_match(js$get("ruledOut(own('transform'), 'logit')"), "Relative Abundance or None", fixed = TRUE)
  expect_null(js$get("ruledOut(own('norm'), 'tmm')"))
  expect_true(js$get("step.params.find(p => p.name === 'test').choices.some(c => c.id === 'maaslin2')"))
  # With nothing said, no marks are left over.
  expect_false(js$get("'ruled' in withSaid(step, { choices: {} }).methods.maaslin2.find(p => p.name === 'norm')"))

  # The value ruled out stays chosen and is what the page asks to change,
  # naming its control, for the run as for what mieco says.
  expect_identical(js$get("answer.needs.map(n => n.param)"), "norm")
  body <- response_json(op$post("/api/page/run", sent))
  expect_identical(vapply(body$needs, `[[`, "", "param"), "norm")

  # The controls show it: disabled choices in a drop-down and a picker
  # alike, and the chosen value marked with the reason.
  controls <- read_text(www("js", "controls.js"))
  expect_match(controls, "disabled: !!ruled(c), title: ruled(c) ? `Not available: ${ruled(c)}` : null", fixed = TRUE)
  expect_match(controls, "...(ruled(c) ? { disabled: ruled(c) } : {})", fixed = TRUE)
  expect_match(controls, "const refused = S.ruledOut(p, value === UNSET ? S.defaultOf(p) : value);", fixed = TRUE)

  # A need the last run found stays marked while its message is on screen,
  # though mieco's fresh answer for the same settings has none.
  analysis <- read_text(www("js", "pages", "analysis.js"))
  expect_match(analysis, "ans && ans.fresh ? [...(ans.needs || []), ...(ran ? needs : [])] : needs", fixed = TRUE)
})


test_that("the browser reads mieco's conditions as mieco does", {

  # mieco's own cases of its conditions (`inst/schema/conditions.json`,
  # from its evaluator), each of the kinds the browser reads (`holds()`);
  # of those about the data, `ordered` and `constant_within` too, from what
  # mieco says of the data; the others are the server's to judge
  # (`/api/page/resolve`).
  js <- local_js("schema.js")
  js$eval(paste0("const cases = (", read_text(system.file("schema", "conditions.json", package = "mieco")), ").cases;"))
  js$eval("
    const kinds = ['param', 'is', 'not', 'some', 'none', 'above', 'not_null', 'is_null', 'min', 'max', 'exclusive_min', 'exclusive_max', 'ordered', 'constant_within'];
    const ours  = c => c.any ? c.any.every(ours) : Object.keys(c).every(k => kinds.includes(k));
    const mine  = cases.filter(x => ours(x.condition));
    const value = x => n => (x.values && Object.prototype.hasOwnProperty.call(x.values, n) ? x.values[n] : null);
    const wrong = mine.filter(x => holds({ when: [x.condition] }, value(x), x.data) !== x.holds).map(x => x.name);")

  expect_gte(js$get("mine.length"), 30L)
  expect_setequal(js$get("[...new Set(mine.flatMap(x => x.condition.any ? ['any'] : Object.keys(x.condition)))]"),
                  c("param", "is", "not", "some", "none", "above", "not_null", "is_null", "min", "max", "exclusive_min", "exclusive_max", "ordered", "constant_within", "any"))
  expect_identical(js$get("wrong"), list())
  expect_gte(js$get("mine.filter(x => x.condition.ordered).length"), 5L)
  expect_gte(js$get("mine.filter(x => x.condition.constant_within).length"), 8L)

  # In words, where a control has no effect.
  expect_identical(js$get("whenText({ when: [{ param: 'patterns', none: ['tree'] }, { param: 'n_neighbors', above: 'perplexity' }] })"),
                   "Only used when patterns has no tree and n_neighbors is more than perplexity.")
  expect_match(js$get("whenText({ when: [{ param: 'groups', constant_within: 'plots' }] })"), "groups is the same in all the samples of each of plots", fixed = TRUE)

  # The terms a formula tests, as R writes them out, for `constant_within`.
  for (f in c("~ a + b", "y ~ a * b", "~ a*b*c - a:b", "~ (a + b)^2", "~ a/b", "~ (a + b)/c", "~ a %in% b", "~ -1 + a", "~ 1", "~ a + (1 | s)",
              "~ `Body Site` + log(Age + 1):b", "~ s(Age, by = sex, k = 5)", "~ a + a:b + Condition(b)", "~ a:b + b:a", "~ a +", "~ (a")) {
    vars <- tryCatch({
      l <- attr(stats::terms(stats::as.formula(f)), "term.labels")
      vapply(l[!grepl("^Condition", l)], function (x) paste(sort(all.vars(str2lang(x))), collapse = " "), "")
    }, error = function (e) "none")
    mine <- js$get(sprintf("(t => (t ? t.map(x => x.sort().join(' ')) : ['none']))(formulaTerms(%s))", jsonlite::toJSON(f, auto_unbox = TRUE)))
    expect_setequal(tolower(as.character(unlist(mine))), tolower(unname(vars)))
  }
})


test_that("the browser arranges the levels of the column whose order is tested", {

  js <- local_js("schema.js")
  # The column: the groups, else the model's term, else its first variable.
  js$eval("const v = o => n => (o[n] === undefined ? null : o[n]);")
  expect_identical(js$get("orderColumn(v({ groups: 'Dose', formula: '~ Age' }))"), "Dose")
  expect_identical(js$get("orderColumn(v({ term: 'Dose', formula: '~ Age + Dose' }))"), "Dose")
  expect_identical(js$get("orderColumn(v({ formula: '~ `Body Site` + Age' }))"), "Body Site")
  expect_null(js$get("orderColumn(v({}))"))

  # An order kept from another column, or that names other levels, goes; one
  # of this column stays.
  js$eval("
    const biom = { fields: [{ name: 'Dose', class: 'categorical', levels: ['high', 'low', 'none'] }, { name: 'Site', class: 'categorical', levels: ['a', 'b'] }] };
    const test = { name: 'test', selector: 'test',
      params: [{ name: 'test', type: 'choice', default: 'clme', choices: [{ id: 'clme' }, { id: 'kw' }] }, { name: 'groups', type: 'samples', default: 'Dose' }],
      methods: { clme: [{ name: 'level_order', type: 'level_order', of: 'groups' }, { name: 'nodes', type: 'levels', of: 'groups' }], kw: [] } };
    const kept = values => prune({ steps: [test], plots: [] }, { values: { test: values } }, biom).values.test;")
  expect_identical(js$get("kept({ level_order: ['none', 'low', 'high'] })"), list(level_order = c("none", "low", "high")))
  expect_identical(js$get("kept({ test: 'kw', level_order: ['none', 'low', 'high'] })")$level_order, c("none", "low", "high"))
  expect_null(js$get("kept({ groups: 'Site', level_order: ['none', 'low', 'high'] })")$level_order)
  expect_null(js$get("kept({ level_order: ['none', 'low'] })")$level_order)

  # The control: buttons and dragging; an order nobody gave asks to be
  # confirmed, and confirming sends it; several patterns are a list to tick.
  controls <- read_text(www("js", "controls.js"))
  expect_match(controls, "onclick: () => emit([...order]) }, 'confirm it')", fixed = TRUE)
  expect_match(controls, "const unsure = value === UNSET && from === 'sorted';", fixed = TRUE)
  expect_match(controls, "if (p.vary || (p.max_n !== 1 && Array.isArray(S.defaultOf(p)))) return severalChoices(p, value, emit, id);", fixed = TRUE)
  expect_match(controls, "if (p.hint) row.more.append(h('p.hint.control-hint', p.hint));", fixed = TRUE)
  expect_match(controls, "if (choice && choice.note) row.more.append(", fixed = TRUE)

  # What a result says of itself comes first in the line over the figure,
  # which keeps its height (a note of its own would draw every figure twice).
  analysis <- read_text(www("js", "pages", "analysis.js"))
  expect_match(analysis, "fill(aboutText, resultNotes.length ? [h('strong.plot-said'", fixed = TRUE)
  expect_match(analysis, "(pl.describe_by || {})[plotMethod(pl.step)] || pl.describe)", fixed = TRUE)
  expect_identical(js$get("[plotLabel('curve', 'ord'), plotLabel('curve', 'alpha_gam')]"), c("Trajectories", "Curve"))
})


test_that("the buttons that choose a table name the part, not the result they all share", {
  fit <- local_js("table-fit.js")
  fit$eval("const t = (...titles) => titles.map(title => ({ title }));")
  expect_identical(fit$get("tableLabels(t('DCA of X: axes', 'DCA of X: scores'))"), c("Axes", "Scores"))
  expect_identical(fit$get("tableLabels(t('CLME: tests', 'CLME: means', 'Shannon'))"), c("Tests", "Means", "Shannon"))
  expect_identical(fit$get("tableLabels(t('One: a', 'Two'))"), c("One: a", "Two"))
  expect_identical(fit$get("tableLabels(t('One: a', 'One: b', 'Two: a', 'Two: b'))"), c("One: a", "One: b", "Two: a", "Two: b"))
})


test_that("what was chosen automatically is in the controls, and nowhere else", {

  # Which controls are left to atima or mieco: an argument mieco chooses
  # ("auto"), a column from a role atima guessed or fell back on; not one
  # from a role the user set.
  js <- local_js("schema.js")
  expect_true(js$get("isAuto({ name: 'n_folds', auto: 'The smallest class.', default: 'auto' })"))
  expect_true(js$get("isAuto({ name: 'groups', wired: true, wired_from: { from: 'guessed', role: 'group' } })"))
  expect_true(js$get("isAuto({ name: 'groups', wired: true, wired_from: { from: 'fallback', role: 'covariates' } })"))
  expect_false(js$get("isAuto({ name: 'groups', wired: true })"))

  # The controls say "auto" or "auto: <value>", in a drop-down as its
  # choice, in a box as what it holds; a pick is the user's, shown plainly,
  # and a guessed role's column picked is that role's for the project. No
  # notice above the figure, and no button to confirm.
  controls <- read_text(www("js", "controls.js"))
  expect_match(controls, "`auto: ${Array.isArray(v) ? v.join(', ') : v}`", fixed = TRUE)
  expect_match(controls, "emit(v === AUTO ? UNSET", fixed = TRUE)
  analysis <- read_text(www("js", "pages", "analysis.js"))
  # No note under the figure: one that came with each result changed the
  # figure's box, and the box's ResizeObserver had every figure drawn twice.
  expect_match(analysis, "h('div.pane.figure-pane', warnings, figureHead, figureBox)", fixed = TRUE)
  expect_false(grepl("autoNote", analysis, fixed = TRUE))
  expect_false(grepl("auto-note", read_text(www("css", "app.css")), fixed = TRUE))
  expect_match(analysis, "await confirmRole(guess.wired_from.role, value)", fixed = TRUE)
  expect_match(analysis, "autoKey !== JSON.stringify(S.request(", fixed = TRUE)
  expect_no_match(analysis, "Chosen automatically: ", fixed = TRUE)
  expect_no_match(analysis, "Correct'", fixed = TRUE)
})


test_that("the Methods paragraph shows its calls as code and its citations quietly, tied to their references", {

  js <- local_js("methods.js")
  js$assign("text", paste(
    "Hill numbers (hill_extrapolation(q = c(0, 1, 2), n_bootstraps = 50); Chao et al. 2014; Hsieh et al. 2016).",
    "Run in R 4.6.2 (R Core Team 2026) with mieco (Smith 2026b), through ATIMA (Smith 2026a).",
    "Distances (bray(); Bray & Curtis 1957); a model ~ a + f(b), its term a call too; (Nobody 1999)."))
  js$assign("refs", c("Bray, J. R., & Curtis, J. T. (1957). An", "Chao, A. (2014). X", "Hsieh, T. C. (2016). Y",
                      "R Core Team (2026). R", "Smith DP (2026a). ATIMA", "Smith DP (2026b). mieco"))
  js$eval("const parts = methodsParts(text, refs);")

  # Nothing is lost: the parts make the paragraph.
  expect_true(js$get("parts.map(p => p.text).join('') === text"))
  expect_identical(js$get("parts.filter(p => p.kind === 'code').map(p => p.text)"),
                   c("hill_extrapolation(q = c(0, 1, 2), n_bootstraps = 50)", "bray()", "f(b)"))
  cites <- js$get("parts.filter(p => p.kind === 'cite')", simplifyVector = FALSE)
  expect_identical(vapply(cites, `[[`, "", "text"),
                   c("Chao et al. 2014", "Hsieh et al. 2016", "R Core Team 2026", "Smith 2026b", "Smith 2026a", "Bray & Curtis 1957", "Nobody 1999"))
  expect_identical(vapply(cites, function (x) as.integer(x$ref), 1L), c(1L, 2L, 3L, 5L, 4L, 0L, -1L))

  # The block: no lead-in, the Copy button copies plain text; citations are
  # buttons (the page's address is its route, so no "#" links).
  results <- read_text(www("js", "results.js"))
  expect_no_match(results, "A paragraph for the methods section", fixed = TRUE)
  expect_match(results, "const text   = parts0.map(p => (p.kind === 'code' ? `\\`${p.text}\\`` : p.text)).join('');", fixed = TRUE)
  expect_match(results, "const plain  = [text, ...(refs.length ? ['', 'References', ...refs] : [])].join('\\n');", fixed = TRUE)
  expect_match(results, "h('button.cite', { type: 'button', title: refs[p.ref], onclick: () => show(p.ref) }, p.text)", fixed = TRUE)
  expect_match(results, "h('code.methods-call', p.text)", fixed = TRUE)
})


test_that("the Preparation dialog reads and writes its conditions on the samples, and steps the depth from sample to sample", {

  js <- local_js("prep-conditions.js")

  # The filter of the taxa: the server's two numbers, and the dialog's with
  # their units, there and back.
  for (f in c("{detection:0,prevalence:0.1}", "{detection:0.001,prevalence:'all'}", "{detection:5,prevalence:7}", "{detection:0.07,prevalence:0.29}"))
    expect_identical(js$get(sprintf("JSON.stringify(writeFilter(readFilter(%s)))", f)), js$get(sprintf("JSON.stringify(%s)", f)))
  expect_false(js$get("readFilter(null).on"))
  expect_false(js$get("readFilter({ detection: 0, prevalence: 0 }).on"))
  expect_null(js$get("filterProblem({ n: 10, nUnit: '%', a: 0, aUnit: '%' }, { nSamples: 50 })"))
  expect_match(js$get("filterProblem({ n: '', nUnit: '%', a: 0, aUnit: '%' })"), "how many samples")
  expect_match(js$get("filterProblem({ n: 60, nUnit: 'n', a: 0, aUnit: '%' }, { nSamples: 50 })"), "has 50 samples")
  expect_match(js$get("filterProblem({ n: 2, nUnit: 'n', a: 1.5, aUnit: 'n' }, { nSamples: 50 })"), "whole number of reads")
  js$eval("const fields = [
    { name: 'Site', class: 'categorical', levels: ['gut', 'skin', 'oral'] },
    { name: 'Age', class: 'numeric', min: 1, max: 80 } ];")

  # A stored preparation or a bookmark: a list of values keeps them (the
  # old shape); the others are inverted values and ranges. A column the
  # project does not have is left out.
  js$eval("const read = readConditions({ Site: ['gut'], Age: { min: 20, max: 40, invert: true }, Gone: ['x'] }, fields);")
  expect_identical(js$get("JSON.stringify(read)"),
    '[{"col":"Site","kind":"levels","values":["gut"],"invert":false},{"col":"Age","kind":"range","min":20,"max":40,"invert":true}]')
  expect_identical(js$get("JSON.stringify(readConditions({ Site: { values: ['oral'], invert: true } }, fields))"),
    '[{"col":"Site","kind":"levels","values":["oral"],"invert":true}]')
  # Written back in the same shapes; a condition that chooses no sample out
  # (no values, the whole range) is not kept.
  expect_identical(js$get("JSON.stringify(writeConditions(read, fields))"), '{"Site":["gut"],"Age":{"min":20,"max":40,"invert":true}}')
  expect_identical(js$get("JSON.stringify(writeConditions([newCondition(fields[0]), newCondition(fields[1])], fields))"), "{}")
  expect_identical(js$get("JSON.stringify(writeConditions([{ ...newCondition(fields[1]), invert: false, min: 5 }], fields))"), '{"Age":{"min":5,"max":80}}')
  expect_identical(js$get("JSON.stringify(writeConditions([{ col: 'Site', kind: 'levels', values: ['gut'], invert: true }], fields))"),
    '{"Site":{"values":["gut"],"invert":true}}')

  # Up and down go to the next sample's reads, among those selected.
  expect_identical(js$get("stepDepth(1000, [483, 757, 2200, 757], 1)"), 2200L)
  expect_identical(js$get("stepDepth(1000, [483, 757, 2200], -1)"), 757L)
  expect_identical(js$get("stepDepth(2200, [483, 757, 2200], 1)"), 2200L)
  expect_identical(js$get("stepDepth(483, [483, 757, 2200], -1)"), 483L)
  expect_identical(js$get("stepDepth(757, [483, 757, 2200], -1)"), 483L)

  # The dialog: rank, then rarefying, each on a line; what rarefying leaves
  # out right under them; then the conditions, a column picked by search.
  src <- read_text(www("js", "preparation.js"))
  at  <- function (x) regexpr(x, src, fixed = TRUE)[[1]]
  expect_true(at("'Sum to rank'), rank)") < at("h('label', { for: nId }, 'Rarefying')"))
  expect_true(at("h('label', { for: nId }, 'Rarefying')") < at("      dropped,\n"))
  expect_true(at("      dropped,\n") < at("condBox, adder, selectedLine"))
  expect_match(src, "if (!e.inputType && Number.isFinite(v) && Math.abs(v - last) === 1)", fixed = TRUE)
  expect_match(src, "placeholder: 'Choose samples by a column\\u2026'", fixed = TRUE)
  expect_match(src, "removeButton(`Stop choosing samples by ${c.col}`", fixed = TRUE)
  expect_match(src, "h('label.inline.prep-invert'", fixed = TRUE)
  expect_no_match(src, "S.columns(biom, 'categorical').map(col =>", fixed = TRUE)
})


test_that("a page's settings go into the address and come back the same", {

  js <- local_js("address.js")

  js$eval("
    const state = {
      v: { dist: { metric: 'bray' }, test: { groups: 'Body Site' } }, o: { test: true },
      p: { step: 'ord', type: 'scatter' }, q: { 'ord/scatter': { color_by: 'Sex' } },
      r: { depth: { route: 'rarefy', depth: 1000, seed: 3 } } };
    const text = encodeState(state);")

  # Only letters an address may hold after #, and nothing a route splits on.
  expect_match(js$get("text"), "^[A-Za-z0-9_-]+$")
  expect_true(js$get("JSON.stringify(decodeState(text)) === JSON.stringify(state)"))

  # Any text survives: other scripts, quotes, the characters of a path.
  js$eval("const odd = { v: { test: { groups: 'K\\u00f6rpergr\\u00f6\\u00dfe / \\u201cG\\u201d \\u8eab\\u9577 \\ud83d\\ude00', x: ['a/b', 'c?d#e'] } } };")
  expect_true(js$get("JSON.stringify(decodeState(encodeState(odd))) === JSON.stringify(odd)"))
  for (n in 0:7)
    expect_true(js$get(sprintf("decodeState(encodeState({ v: { t: 'x'.repeat(%i) } })).v.t.length === %i", n, n)))

  # Every setting at its default: the address is the page's alone.
  expect_identical(js$get("encodeState({ v: {}, o: {}, p: null, q: {}, r: null })"), "")
  expect_identical(js$get("buildHash('page', 'ordination', encodeState({ v: {} }))"), "#/page/ordination")
  expect_identical(js$get("buildHash('home')"), "#/home")
  expect_identical(js$get("encodeState({ v: { s: 'x'.repeat(STATE_MAX) } })"), "")

  # The address apart and together again.
  js$eval("const back = parseHash(buildHash('page', 'ordination', text));")
  expect_identical(js$get("[back.page, back.arg]"), c("page", "ordination"))
  expect_true(js$get("back.state === text"))
  expect_identical(js$get("JSON.stringify(parseHash(''))"), '{"page":"home","arg":null,"state":null}')
})


test_that("an address that someone cut short or wrote by hand does no harm", {

  js <- local_js("address.js")

  for (text in c("", "!!!", "abc", "eyJhIjp7", "bnVsbA", "WzEsMl0", "MTIz"))
    expect_true(js$get(sprintf("decodeState('%s') === null", text)), info = text)
  expect_true(js$get("decodeState('A'.repeat(STATE_MAX + 1)) === null"))

  # Settings of the wrong shape are dropped one by one; the rest stays.
  js$eval("
    const c = cleanState({
      v: { dist: { metric: 'bray' }, bad: 'x', list: [1] },
      o: { test: true, ord: 'yes' },
      p: { step: 'ord', type: '<img src=x>' },
      q: { 'ord/scatter': { a: 1 }, 'no slash': { b: 2 }, 'ord/rank': 3 },
      r: [1, 2] });")
  expect_identical(js$get("JSON.stringify(c.values)"), '{"dist":{"metric":"bray"}}')
  expect_identical(js$get("JSON.stringify(c.on)"), '{"test":true}')
  expect_true(js$get("c.plot === null"))
  expect_identical(js$get("JSON.stringify(c.plotValues)"), '{"ord/scatter":{"a":1}}')
  expect_true(js$get("c.preparation === null"))

  for (x in c("null", "undefined", "'text'", "[1, 2]"))
    expect_identical(
      js$get(sprintf("JSON.stringify(cleanState(%s))", x)),
      '{"values":{},"on":{},"plot":null,"plotValues":{},"preparation":null,"second":null,"size":null,"split":null}', info = x )
})


test_that("a result that waits is told its place in the queue, and a slow one keeps its first message", {

  js <- local_js("render.js")
  js$eval("const P = (status, seconds) => progress('Ordination', status, seconds);")

  expect_identical(js$get("P(null, 0)"), list(heading = "Calculating: Ordination", hint = "", detail = "0:00"))
  expect_identical(js$get("P({ state: 'running' }, 3)")$heading, "Calculating: Ordination")

  v <- js$get("P({ state: 'queued', place: 3, waiting: 5 }, 2)")
  expect_identical(v$heading, "Waiting: place 3 of 5 in the queue")
  expect_identical(v$hint, "The server is working on other results first.")
  expect_identical(js$get("P({ state: 'queued' }, 2)")$heading, "Calculating: Ordination")
  expect_identical(js$get("P({ state: 'queued', place: 4, waiting: 2 }, 2)")$heading, "Waiting: place 4 of 4 in the queue")

  expect_identical(js$get("P({ state: 'running' }, 600)")[c("heading", "hint")], list(heading = "Calculating: Ordination", hint = ""))

  # A step that can take minutes (`step(slow)`) says so while it runs, not
  # while the result waits in the queue.
  slow <- "This can take minutes on a large table."
  expect_identical(js$get(sprintf("progress('Assembly', { state: 'running' }, 3, '%s')", slow))[c("heading", "hint")],
                   list(heading = "Calculating: Assembly", hint = slow))
  expect_identical(js$get(sprintf("progress('Assembly', null, 0, '%s').hint", slow)), slow)
  expect_identical(js$get(sprintf("progress('Assembly', { state: 'queued', place: 2, waiting: 3 }, 1, '%s').hint", slow)),
                   "The server is working on other results first.")

  # A quiet clock counts up from the request; a queued result shows it with
  # its place, a running one after the cores it uses, once the server says.
  expect_identical(js$get("P({ state: 'queued', place: 2, waiting: 2 }, 65.4).detail"), "1:05")
  expect_identical(js$get("P({ state: 'running', cpus: 8 }, 7).detail"), "8 cores \u00b7 0:07")
  expect_identical(js$get("P({ state: 'running', cpus: 1 }, 600).detail"), "1 core \u00b7 10:00")
  expect_identical(js$get("P({ state: 'running' }, 3).detail"), "0:03")
  expect_identical(js$get("clock(3725)"), "1:02:05")
  src <- read_text(www("js", "pages", "analysis.js"))
  expect_match(src, "ticker = on ? setInterval(refreshStatus, 1000) : null;", fixed = TRUE)
  expect_match(src, "detail.textContent = said.detail;", fixed = TRUE)
})


test_that("the analysis page keeps its settings in the address and asks where a slow result stands", {

  src  <- read_text(www("js", "pages", "analysis.js"))
  main <- read_text(www("js", "main.js"))

  # The address is replaced, not added to: Back leaves the page.
  expect_match(src, "window.history.replaceState(null, '', window.location.pathname + window.location.search + hash)", fixed = TRUE)
  expect_no_match(src, "pushState")
  expect_match(src, "A.cleanState(A.decodeState(settings))", fixed = TRUE)
  expect_match(main, "page.show(main, route.arg, route.state)", fixed = TRUE)
  expect_match(main, "const here = A.buildHash(page, arg);", fixed = TRUE)

  # The question is only asked while a result is on its way, and stops with it.
  expect_match(src, "call('/api/page/status')", fixed = TRUE)
  expect_match(src, "clearInterval(watch);", fixed = TRUE)
  expect_identical(match_route("POST", "/api/page/status")$route$lane, "fast")

  # A plot tab for each plot of the result, then the table, Methods and code.
  expect_match(src, "resp.plots", fixed = TRUE)
  for (tab in c("'Table'", "'Methods'", "'R code'"))
    expect_match(src, tab, fixed = TRUE, info = tab)
})


test_that("the Methods paragraph cites ATIMA in the words of the 'How to cite' page", {

  src <- read_text(www("js", "pages", "cite.js"))
  js  <- regmatches(src, regexpr("reference\\(`Smith DP \\(\\$\\{year\\}\\)\\. ATIMA: [^`]+`", src))
  expect_length(js, 1L)

  wording <- sub("^reference\\(`(.*)`$", "\\1", js)
  wording <- gsub("${year}",        format(Sys.Date(), "%Y"),                     wording, fixed = TRUE)
  wording <- gsub("${atima}",       as.character(utils::packageVersion("atima")), wording, fixed = TRUE)
  wording <- gsub("${SITES.atima}", "https://github.com/cmmr/atima",               wording, fixed = TRUE)
  expect_identical(atima_reference(), wording)
  expect_true(sub("([0-9]{4})", "\\1a", atima_reference()) %in% page_methods(list())$references)
  expect_match(page_methods(list())$text, "ATIMA", fixed = TRUE)

  expect_match(src, 'The "Methods" tab of every analysis page', fixed = TRUE)
})


test_that("a workflow step's settings tell whether the user changed them, whatever the order of their keys", {

  js <- local_js("address.js")
  js$eval("
    const a = cleanState({ v: { dist: { metric: 'bray' }, ord: { method: 'pcoa' } }, o: { test: false }, p: { step: 'ord', type: 'scatter' } });
    const b = cleanState({ p: { type: 'scatter', step: 'ord' }, o: { test: false }, v: { ord: { method: 'pcoa' }, dist: { metric: 'bray' }, bars: {} }, q: {} });
    const c = cleanState({ v: { dist: { metric: 'jaccard' }, ord: { method: 'pcoa' } }, o: { test: false }, p: { step: 'ord', type: 'scatter' } });")
  expect_true(js$get("sameState(a, b)"))
  expect_false(js$get("sameState(a, c)"))
  expect_false(js$get("sameState(a, { ...a, on: { test: true } })"))
  expect_true(js$get("sameState(a, cleanState(storedState(a)))"))
  expect_identical(js$get("JSON.stringify(canonical({ b: [2, { y: 1, x: null }], a: {} }))"), '{"b":[2,{"y":1}]}')
  # As the address keeps them.
  expect_true(js$get("JSON.stringify(cleanState(decodeState(encodeState(storedState(a))))) === JSON.stringify(a)"))
})


test_that("a workflow step's suggested settings, sent as the page sends them, are the request the server resolved", {

  op <- local_open_project()
  started <- response_json(op$post("/api/workflow/start", list(workflow = "compare-groups", answers = list(group = "Body Site"))))
  js <- local_js("schema.js", "address.js")
  js$eval(paste0("const biom = ", toJSON(started$BIOM, auto_unbox = TRUE, null = "null", digits = NA), ";"))

  for (s in started$steps) {
    js$eval(paste0("var schema = (", op$post("/api/page/schema", list(page = s$page))$body, ").page;"))
    js$eval(paste0("var step = ", toJSON(s, auto_unbox = TRUE, null = "null", digits = NA), ";"))
    js$eval("var st = prune(schema, cleanState(step.settings), biom);")
    sent <- js$get("JSON.stringify(canonical(request(schema, st)))")
    want <- js$get("JSON.stringify(canonical(step.request))")
    # The browser sends every step, and the plot with its arguments; the
    # resolved request leaves out a step with nothing set.
    sent <- jsonlite::fromJSON(sent, simplifyVector = FALSE)
    want <- jsonlite::fromJSON(want, simplifyVector = FALSE)
    # An optional step switched on with its defaults: `true` from the
    # server, its default method from the browser.
    for (name in names(want$steps)) {
      if (isTRUE(want$steps[[name]])) expect_true(is.list(sent$steps[[name]]), info = paste(s$page, name))
      else expect_identical(sent$steps[[name]], want$steps[[name]], info = paste(s$page, name))
    }
    expect_identical(sent$preparation, want$preparation, info = s$page)
    if (!is.null(want$plot)) expect_identical(sent$plot[c("step", "type")], want$plot[c("step", "type")], info = s$page)
  }
})


test_that("Guided Analysis is a section of its own above Explore, and its stepper reuses the analysis page", {

  main    <- read_text(www("js", "main.js"))
  guided  <- read_text(www("js", "pages", "guided.js"))
  page    <- read_text(www("js", "pages", "analysis.js"))
  report  <- read_text(www("js", "pages", "report.js"))

  expect_match(main, "guided:   { show: guided.show }", fixed = TRUE)
  # Its own section, under the search box and above Explore, styled as an
  # area's heading, not as a button.
  expect_match(main, "fill(guide, navLink('#/guided', 'Guided Analysis', 'route',", fixed = TRUE)
  expect_match(main, "h('div.nav-heading', h('span', 'Explore')),\n    groups,", fixed = TRUE)
  expect_lt(regexpr("fill(guide,", main, fixed = TRUE), regexpr("div.nav-heading", main, fixed = TRUE))
  css <- read_text(www("css", "app.css"))
  expect_match(css, ".nav-guided > .nav-link { font-weight: 600; }", fixed = TRUE)
  expect_no_match(css, ".nav-heading > .nav-link", fixed = TRUE)
  # A step is never wider than the window, and in a narrow one it scrolls.
  expect_match(css, ".guided { display: grid; grid-template-columns: minmax(0, 1fr);", fixed = TRUE)
  expect_match(css, "#main[data-page=\"guided\"]:has(.guided) { overflow: auto; }\n  .guided { display: block; height: auto; }", fixed = TRUE)

  # One analysis page, embedded: no copy of it in the stepper.
  expect_match(guided, "analysis.show(pageBox, step.page, null, {", fixed = TRUE)
  expect_no_match(guided, "/api/page/run|/api/report/keep")
  for (said in c("'Keep for the report'", "'Kept for the report'", "'Reset to suggested'", " Changed from the suggested settings ",
                 "'Open in Explore'", "'Back'", "'Skip'", "'Next'", "'Finish: open the Report'", "openPart('report')"))
    expect_match(guided, said, fixed = TRUE, info = said)

  # The embedded page says where its runs and kept results came from, and
  # leaves the address alone.
  expect_match(page, "{ workflow: embed.workflow, workflow_step: embed.step }", fixed = TRUE)
  expect_match(page, "image, ...from }", fixed = TRUE)
  expect_match(page, "visit_id: visitId, ...from }", fixed = TRUE)
  expect_match(page, "if (embed) {\n      if (embed.onChange)", fixed = TRUE)

  # Progress goes to the server as text, so that a list of one stays a list.
  expect_match(guided, "settings: JSON.stringify(stored)", fixed = TRUE)

  # Every route the page calls exists.
  for (path in unique(all_matches(paste(guided, report), "call\\('\\K/api/[a-z/]+(?=')")))
    expect_false(is.null(match_route("POST", path)), info = path)
  expect_identical(match_route("POST", "/api/workflow/progress")$route$lane, "fast")

  # The Report names the workflow.
  expect_match(report, "it.workflow_label", fixed = TRUE)
  expect_match(report, "Results kept while following the guided workflow", fixed = TRUE)
})


test_that("a project whose state was never confirmed opens with its roles to check, an imported one too", {

  testthat::skip_if_not_installed("V8")

  actions <- read_text(www("js", "actions.js"))
  confirm <- read_text(www("js", "pages", "confirm.js"))
  upload  <- read_text(www("js", "upload.js"))

  # A project imported from atima 2 has a stored state, its old depth, but
  # nothing confirmed: it is due all the same (R8; it was not before).
  def <- regmatches(actions, regexpr("export function confirmDue\\(biom\\) \\{[^\n]*\\}", actions))
  expect_length(def, 1L)
  ctx <- V8::v8()
  ctx$eval(sub("^export ", "", def))
  expect_true(ctx$get("confirmDue({ stored: {} })"))
  expect_true(ctx$get("confirmDue({ stored: { preparation: { depth: { route: 'rarefy', depth: 1200, seed: 0 } } } })"))
  expect_false(ctx$get("confirmDue({ stored: { confirmed: true, roles: {} } })"))
  expect_false(ctx$get("confirmDue(null)"))

  # Opening a project its user can save shows the settings' Roles tab with
  # the guesses, which closing the window takes; an upload confirms them
  # among its steps.
  expect_match(actions, "if (checkRoles && biom && biom.is_editor && confirmDue(biom)) checkRoles();", fixed = TRUE)
  expect_match(read_text(www("js", "pages", "projects.js")),
    "if (await openProject(nodeId, () => { closePart('projects'); openSettings('roles'); })) closePart('projects');", fixed = TRUE)
  expect_match(confirm, "const fresh    = confirmDue(biom);", fixed = TRUE)
  expect_match(read_text(www("js", "settings.js")), "if (ed && ed.fresh && biom && confirmDue(biom))", fixed = TRUE)
  expect_match(upload, "roles = rolesEditor(biom);", fixed = TRUE)
  # No page of its own any more.
  expect_no_match(actions, "#/confirm", fixed = TRUE)
  # A column's class is set on the Metadata page, not here: the roles send
  # back the classes in force.
  expect_no_match(confirm, "Metadata columns", fixed = TRUE)
  expect_match(confirm, "columns: state.columns || {},", fixed = TRUE)
  expect_no_match(paste(actions, confirm), "Object.keys(biom.stored)", fixed = TRUE)
  expect_false(file.exists(www("js", "pages", "summary.js")))
})


test_that("the sidebar holds the analysis; Home is under About; the project's parts open over the page", {

  main   <- read_text(www("js", "main.js"))
  modals <- read_text(www("js", "modals.js"))

  # Gone from the navigation and from the pages: Projects, the Dataset
  # group (Summary, Metadata, Taxonomy, Roles, Sharing) and the Report.
  for (gone in c("'#/projects'", "'#/summary'", "'#/metadata'", "'#/taxonomy'", "'#/sharing'", "'#/report'", "'#/confirm'", "'Dataset'"))
    expect_no_match(main, gone, fixed = TRUE)
  pages <- sub("(?s).*const pages = \\{(.*?)\n\\};.*", "\\1", main, perl = TRUE)
  keys  <- all_matches(pages, "(?m)^  \\K[a-z]+(?=:)")
  expect_true(all(c("home", "page", "guided", "privacy", "cite") %in% keys))
  expect_length(intersect(keys, c("projects", "summary", "metadata", "taxonomy", "sharing", "report", "confirm")), 0L)

  # Home is the About group's first entry, and the address with no page
  # still shows it.
  about <- sub("(?s).*h\\('span', 'About'\\)(.*?)\\)\\);\n.*", "\\1", main, perl = TRUE)
  expect_match(about, "^[^\n]*\n\\s*navLink\\('#/home', 'Home'", perl = TRUE)
  expect_match(read_text(www("js", "address.js")), "const [, page = 'home',", fixed = TRUE)

  # The bar across the top: Upload, then Projects, in the same style. The
  # project's settings, Report and the Projects open over the page.
  expect_match(main, "button('Upload', () => openUpload(), { icon: 'upload', kind: 'on-dark',", fixed = TRUE)
  expect_match(main, "button('Projects', () => openPart('projects'), { icon: 'folder-open', kind: 'on-dark',", fixed = TRUE)
  expect_lt(regexpr("button('Upload'", main, fixed = TRUE), regexpr("button('Projects'", main, fixed = TRUE))
  expect_no_match(main, "projectButtons", fixed = TRUE)
  expect_no_match(modals, "summary", fixed = TRUE)

  # Each part is its module's own drawing, not a copy of it.
  for (call in c("settings.show(c, opts)", "report.show(c)", "projects.show(c)"))
    expect_match(modals, call, fixed = TRUE, info = call)
  # It follows the project, cleans up after itself, and goes when a link
  # in it leads to another page.
  expect_match(modals, "store.on('biom'", fixed = TRUE)
  expect_match(modals, "if (me.api.destroy) me.api.destroy();", fixed = TRUE)
  expect_match(modals, "window.addEventListener('hashchange', leave);", fixed = TRUE)

  # No page sends the user to a page that is gone.
  for (file in own_files("\\.js$"))
    expect_no_match(read_text(www(file)), "go\\('#/(projects|summary|metadata|taxonomy|sharing|report|confirm)'\\)", info = file)
})


test_that("a window over the page closes by its x, Escape and a click beside it, and scrolls inside", {

  widgets <- read_text(www("js", "widgets.js"))
  css     <- read_text(www("css", "app.css"))

  modal <- sub("(?s).*(export function modal\\(.*?\n\\}\n).*", "\\1", widgets, perl = TRUE)
  expect_match(modal, "h('button.modal-x'", fixed = TRUE)
  expect_match(modal, "x.addEventListener('click', tryClose);", fixed = TRUE)
  expect_match(modal, "el.addEventListener('cancel', e => { if (e.target !== el) return; e.preventDefault(); tryClose(); });", fixed = TRUE)
  expect_match(modal, "if (pressedOutside && outside(e)) tryClose();", fixed = TRUE)
  expect_match(modal, "el.showModal();", fixed = TRUE)
  # Dialogs have the x too, last, so that the keyboard starts where it did.
  expect_match(widgets, "h('h2', title), h('div.dialog-body', body), problem, footer, x);", fixed = TRUE)

  # The body scrolls; the large ones take most of the window, and all of
  # it on a narrow screen.
  expect_match(css, ".modal-body { flex: 1 1 auto; min-height: 0; overflow: auto;", fixed = TRUE)
  expect_match(css, "dialog.modal.large { width: min(1240px, 96vw); height: calc(100dvh - 48px); }", fixed = TRUE)
  expect_match(css, "dialog.modal.large { width: 100vw;", fixed = TRUE)

  # In the Projects, the list and the selected project's card each scroll.
  expect_match(css, ".part-projects .projects > * { max-height: 100%; margin-bottom: 0; }", fixed = TRUE)
  expect_match(css, ".part-projects .details { overflow-y: auto; }", fixed = TRUE)
  # They start on the user's own; on the public ones only for someone with none.
  expect_match(read_text(www("js", "pages", "projects.js")), "  if (nodes('private').length === 0) panes.show('public');", fixed = TRUE)

  # What the page clicks for the user (a file chooser, a download) goes in
  # the dialog on top, since the page behind it is inert.
  expect_match(read_text(www("js", "dom.js")), "topLayer().append(a);", fixed = TRUE)
  expect_match(read_text(www("js", "actions.js")), "topLayer().append(input);", fixed = TRUE)
})


test_that("the upload's steps reuse the app's controls and routes, show refusals on their step, and leave nothing when cancelled", {

  upload <- read_text(www("js", "upload.js"))
  main   <- read_text(www("js", "main.js"))

  # Six steps, in order, with a step indicator and Back, Next and Cancel.
  steps <- all_matches(upload, "\\{ id: '[a-z]+',\\s+label: '\\K[^']+(?=' \\})")
  expect_identical(steps, c("Counts", "More files", "Name", "Values", "Depth and roles", "Finish"))
  expect_match(upload, "h('ol.wizard-steps')", fixed = TRUE)
  for (b in c("button('Cancel'", "button('Back'", "button('Next'"))
    expect_match(upload, b, fixed = TRUE, info = b)
  # The optional files are skipped with one click.
  expect_match(upload, "? 'Skip'", fixed = TRUE)

  # The data type says "auto: <detected>"; the depth is the Preparation
  # dialog's control, the roles the Roles dialog's editor. The depth is
  # suggested, filled in, without "auto" or a seed, under one heading; and
  # continuing with it is the user's choice (`chosen`).
  expect_match(upload, "`auto: ${label(detected).toLowerCase()}`", fixed = TRUE)
  expect_match(upload, "depthControl({ biom, depth: auto ? { route: 'rarefy', depth: Number(auto), seed: 0 } : { route: 'as_is' }, counts: true, suggest: true, samples });", fixed = TRUE)
  # The suggestion leaves out the controls named on the step, and follows
  # them until the user types a depth of their own; it is the server's.
  expect_match(upload, "return c && c.column && (c.levels || []).length ? { [c.column]: { values: c.levels, invert: true } } : {};", fixed = TRUE)
  expect_match(read_text(www("js", "preparation.js")), "if (!suggest || own || !keptNow || route.value !== 'rarefy') return;", fixed = TRUE)
  pc <- local_js("prep-conditions.js")
  for (sums in list(c(5, 100, 2000, 2100, 2500, 40000), c(1183, 1200, 7, 9000), c(0, 0, 3)))
    expect_equal(pc$get(sprintf("suggestedDepth([%s])", paste(sums, collapse = ","))), default_depth(sums), info = paste(sums, collapse = ","))
  expect_null(pc$get("suggestedDepth([0, 0])"))
  expect_identical(lengths(regmatches(upload, gregexpr("'Rarefying'", upload, fixed = TRUE))), 2L)   # the heading, and the Finish step's fact
  expect_no_match(upload, "\"auto\" is the depth", fixed = TRUE)
  expect_no_match(upload, "`auto: ${Number(auto)", fixed = TRUE)
  prep_js <- read_text(www("js", "preparation.js"))
  expect_match(prep_js, "autoN && !suggest ? h('option', { value: 'auto', selected: autoDepth }", fixed = TRUE)
  expect_match(prep_js, "suggest ? null : h('span.prep-seed-box', h('label', { for: seedId }, 'Seed'), seed)", fixed = TRUE)
  expect_match(prep_js, "seed: suggest ? 0 : Math.round(Number(seed.value) || 0), chosen: true }", fixed = TRUE)
  expect_match(read_text(www("js", "preparation.js")), "const dc = depthControl({ biom, depth: prep.depth, autoDepth, counts, notes, samples });", fixed = TRUE)
  expect_match(upload, "roles.rolesSection", fixed = TRUE)

  # Every route the steps call exists, and none of them is new.
  routes <- unique(all_matches(upload, "call\\('\\K/api/[a-z_/]+(?=')"))
  expect_setequal(routes, c("/api/project/upload", "/api/project/upload_component", "/api/project/state",
                            "/api/project/save", "/api/tree/select", "/api/tree/leave"))
  for (path in routes) expect_false(is.null(match_route("POST", path)), info = path)

  # A refusal is shown on its step, in the server's words.
  expect_match(upload, "problem.file = refused(", fixed = TRUE)
  expect_match(upload, "problem.more = refused(", fixed = TRUE)
  expect_match(upload, "const lines = refusalLines(err);", fixed = TRUE)
  # Going back sends nothing again; a file changed or taken away makes the
  # project again.
  expect_match(upload, "if (!force && applied.counts === file) return 'kept';", fixed = TRUE)
  expect_match(upload, "if (PARTS.some(p => applied[p.id] && applied[p.id] !== chosen[p.id])) {", fixed = TRUE)
  expect_match(upload, "if (old && old !== made) await leave(old);", fixed = TRUE)
  # Cancelled: the project that was open opens again, the new one is left.
  expect_match(upload, "await call('/api/tree/select', { node_id: backTo });", fixed = TRUE)
  expect_match(upload, "await leave(node);", fixed = TRUE)
  # Meanwhile the page behind stays with the project that was open.
  expect_match(upload, "store.set('wizard', true);", fixed = TRUE)
  expect_match(main, "store.on('wizard', holdPage);", fixed = TRUE)
  expect_match(main, "if (!biom || held) return;", fixed = TRUE)

  # Upload buttons and a file dropped on the page open the steps.
  for (file in c("js/main.js", "js/pages/home.js", "js/pages/projects.js"))
    expect_match(read_text(www(file)), "openUpload(", fixed = TRUE, info = file)
  expect_match(main, "if (e.dataTransfer.files.length) openUpload(e.dataTransfer.files);", fixed = TRUE)

  # The first step takes one file: several, dropped there or on the page,
  # are refused with what to do instead; a new one replaces the one chosen,
  # which can be taken away.
  expect_match(upload, "const ONE_FILE = 'Choose one file here: the counts. Add the sample metadata, the taxonomy or a tree on the next step.';", fixed = TRUE)
  expect_match(upload, "if (files.length === 1) { choose(files[0]); return; }", fixed = TRUE)
  expect_match(upload, "problem.file = { title: `${files.length} files: one at a time`, lines: [ONE_FILE] };", fixed = TRUE)
  expect_match(upload, "try { opened = wizard(files.length === 1 ? files[0] : null, files.length > 1); }", fixed = TRUE)
  expect_match(upload, "chooseFiles([...e.dataTransfer.files])", fixed = TRUE)
  expect_match(upload, "chosen.counts ? fileLine(chosen.counts, () => { chosen.counts = null; problem.file = null; draw(); })", fixed = TRUE)
  expect_no_match(upload, "dataTransfer.files[0]", fixed = TRUE)
  expect_match(read_text(www("js", "actions.js")), "const input = h('input', { type: 'file', accept, style: { display: 'none' } });", fixed = TRUE)   # no `multiple`

  # The second step says what the project has of each part, and from where
  # (the counts file, or a file added there), sends a file the moment it is
  # chosen or taken away, and its buttons add or replace.
  expect_match(upload, "const s     = partStatus(p.id, biom, fromFile, file ? file.name : null);", fixed = TRUE)
  expect_match(upload, "fromFile = partsPresent(store.get('biom'));", fixed = TRUE)
  expect_match(upload, "async function changeParts() { await sendParts(); draw(); }", fixed = TRUE)
  expect_match(upload, "icon(s.present ? 'circle-check' : 'circle-minus'), ' ', statusLine(s,", fixed = TRUE)
  parts <- local_js("upload-parts.js")
  parts$eval("const full = { n_samples: 50, n_features: 490, tree: true, ranks: ['Kingdom', 'Phylum', 'Class', 'Order', 'Family', 'Genus', '.otu'],
                             fields: [{ name: '.sample' }, { name: 'Age' }, { name: 'Body Site' }] };
              const bare = { n_samples: 50, n_features: 490, tree: false, ranks: ['.otu'], fields: [{ name: '.sample' }] };")
  expect_identical(parts$get("partsPresent(full)"), list(metadata = TRUE, taxonomy = TRUE, tree = TRUE))
  expect_identical(parts$get("partsPresent(bare)"), list(metadata = FALSE, taxonomy = FALSE, tree = FALSE))
  s <- parts$get("partStatus('metadata', full, partsPresent(full))")
  expect_identical(s[c("present", "source", "fact", "need", "action")], list(present = TRUE, source = "file", fact = "50 samples \u00d7 2 columns", need = "", action = "Replace\u2026"))
  expect_identical(parts$get("statusLine(partStatus('taxonomy', full, partsPresent(full)))"), "In your file: 6 ranks: Kingdom to Genus")
  expect_identical(parts$get("statusLine(partStatus('tree', full, partsPresent(bare), 'my.nwk'), '\"my.nwk\"')"), "From \"my.nwk\": a tip for each of the 490 features")
  s <- parts$get("partStatus('tree', bare, partsPresent(bare))")
  expect_identical(s[c("present", "need", "action")], list(present = FALSE, need = "UniFrac and Faith\u2019s PD need one.", action = "Add\u2026"))
  expect_identical(parts$get("statusLine(partStatus('metadata', bare, {}))"), "None yet")
})


test_that("the Summary is gone: the title and description are the settings' Description, Sharing shows the public address", {

  main     <- read_text(www("js", "main.js"))
  settings <- read_text(www("js", "settings.js"))
  sharing  <- read_text(www("js", "pages", "sharing.js"))

  # Editors edit the title and description in the settings; others see them.
  expect_match(settings, "try { await inTurn(() => call('/api/project/details', { title: t })); titleNow = t; titleNote.saved(); }", fixed = TRUE)
  expect_match(settings, "if (!biom.is_editor) {", fixed = TRUE)
  expect_match(read_text(www("js", "pages", "projects.js")), "call('/api/tree/rename'", fixed = TRUE)   # the route stays: Projects renames
  expect_match(main, "document.title = `${biom.title} | ATIMA`;", fixed = TRUE)

  # Sharing: the public address, with or without accounts, signed in or
  # not; Export moved to the save button's menu.
  expect_match(sharing, "return biom.is_public ? h('div.card.share-public',", fixed = TRUE)
  expect_match(sharing, "if (!store.hasAccounts() || !store.hasAccount()) {", fixed = TRUE)
  expect_match(sharing, "publicCard(store.get('biom')),", fixed = TRUE)
  expect_match(sharing, "publicCard(biom),", fixed = TRUE)
  expect_no_match(sharing, "/api/project/export", fixed = TRUE)
  expect_no_match(sharing, "has no accounts, so there is nobody to share with", fixed = TRUE)

  # Publishing under Sharing; a copy under Projects too, the same as Save as.
  expect_match(sharing, "button(biom.is_public ? 'Public settings' : 'Publish', publishProject", fixed = TRUE)
  expect_match(read_text(www("js", "pages", "projects.js")), "button('Save a copy', () => saveCopy(),", fixed = TRUE)
})


test_that("the Metadata, Taxonomy and Tree download their part and take a replacement, asking first when it would take something away", {

  datatable <- read_text(www("js", "pages", "datatable.js"))
  tree      <- read_text(www("js", "pages", "tree.js"))
  actions   <- read_text(www("js", "actions.js"))

  # Tables as tab-separated text, the tree as Newick, from the working copy.
  expect_match(datatable, "metadata: { format: 'TSV', body: { what: 'metadata', format: 'tab' } },", fixed = TRUE)
  expect_match(datatable, "taxonomy: { format: 'TSV', body: { what: 'taxonomy', format: 'tab' } },", fixed = TRUE)
  expect_match(datatable, "tree:     { format: 'Newick', body: { what: 'tree' } } };", fixed = TRUE)
  # "Download (TSV)", at the right of the table's search; the tree's at the
  # right of its layout and tip names, with no lead-in.
  expect_match(datatable, "}, { format: downloads[what].format, title:", fixed = TRUE)
  expect_match(datatable, "{ ...downloads[what].body, source: 'copy' }", fixed = TRUE)
  # A replacement is for the project's editors; a tree is added the same way.
  expect_match(datatable, "biom.is_editor ? button(have ? 'Upload replacement' : 'Add a tree', () => uploadComponent(what)", fixed = TRUE)
  expect_match(datatable, "tools: componentButtons(what, store.get('biom')) });", fixed = TRUE)
  expect_match(tree, "h('div.tree-controls', controls, h('span.table-tools-end', componentButtons('tree', biom)))", fixed = TRUE)
  expect_no_match(tree, "which UniFrac, Faith\\'s PD and the other phylogenetic methods use", fixed = TRUE)

  # Nothing but the buttons and the table: no lead-in text, no "A file to
  # start from"; the table's pages are as long as fits, so the modal never
  # scrolls (it is laid out to give the table the rest of its height).
  for (gone in c("hint:", "file:", "template:", "A file to start from", "unsaved changes"))
    expect_no_match(datatable, gone, fixed = TRUE, info = gone)
  shown <- sub("(?s)^.*export function show\\(container, what\\) \\{(.*?)\n  function addPaletteButtons.*$", "\\1", datatable, perl = TRUE)
  expect_lt(nchar(shown), nchar(datatable))
  expect_no_match(shown, "p.hint", fixed = TRUE)
  expect_match(datatable, "fill(container, h('div.page.datatable-page', h('div.card', { 'aria-label': page.title }, table)));", fixed = TRUE)
  expect_match(datatable, "serverTable({ pageRoute: `/api/${what}/table`, headRoute: `/api/${what}/thead`, onhead, fit: true,", fixed = TRUE)
  tables <- read_text(www("js", "tables.js"))
  expect_match(tables, "const size   = fit ? null : h('select', { 'aria-label': 'Rows per page'", fixed = TRUE)
  expect_match(tables, "const refit = fit ? fitter(holder, table, tbody, state, () => page(), 150) : () => false;", fixed = TRUE)
  expect_match(tables, "new ResizeObserver(wait ? debounce(resized, wait) : resized).observe(holder);", fixed = TRUE)
  css <- read_text(www("css", "app.css"))
  expect_match(css, "dialog.modal.part-settings .modal-body { overflow: hidden; display: flex; flex-direction: column; }", fixed = TRUE)
  expect_match(css, ".settings-pane.settings-metadata, .settings-pane.settings-taxonomy { overflow: hidden; display: flex; flex-direction: column; }", fixed = TRUE)
  expect_match(css, ".table-wrap.fit > .table-scroll { flex: 1 1 auto; min-height: 0; overflow: auto; }", fixed = TRUE)

  # The rows that fit: the space under the header in whole rows, at least
  # three; a page of another length keeps the row it started with.
  fit <- local_js("table-fit.js")
  expect_identical(fit$get("rowsThatFit(629, 65, 30)"), 18L)
  expect_identical(fit$get("rowsThatFit(600, 65, 30)"), 17L)
  expect_identical(fit$get("rowsThatFit(100, 65, 30)"), 3L)          # a very short window: the table's box scrolls
  expect_identical(fit$get("rowsThatFit(100, 65, 30, 1)"), 1L)
  expect_identical(fit$get("rowsThatFit(0, 65, 30)"), 3L)            # not laid out yet
  expect_identical(fit$get("rowsThatFit(629, 0, 0)"), 3L)
  expect_identical(fit$get("pageStart(36, 18)"), 36L)
  expect_identical(fit$get("pageStart(36, 7)"), 35L)                 # row 37 is on the page 36-42
  expect_identical(fit$get("pageStart(49, 25)"), 25L)
  expect_identical(fit$get("pageStart(0, 9)"), 0L)

  # P-values of which some are only below a bound are aligned and sorted as
  # the numbers they are; other text is text.
  expect_true(fit$get("isBounded(['< 0.001', '0.012', null, 1])"))
  expect_false(fit$get("isBounded(['0.012', '1'])"))
  expect_false(fit$get("isBounded(['< 0.001', 'umbrella'])"))
  expect_false(fit$get("isBounded(['< 2 weeks', '0.5'])"))
  expect_identical(fit$get("['0.012', '< 0.001', '0.001', '0'].sort((a, b) => boundedValue(a) - boundedValue(b))"), c("0", "< 0.001", "0.001", "0.012"))
  expect_match(tables, "const x = valueOf(a, c), y = valueOf(b, c);", fixed = TRUE)

  # Read first, nothing changed; asked when samples, features or columns
  # would go; then sent again to replace.
  expect_match(actions, "if (check) form.append('check', 'true');", fixed = TRUE)
  expect_match(actions, "const lost = changeLines(component, seen.changes);", fixed = TRUE)
  expect_match(actions, "{ label: 'Replace', value: true, kind: 'primary' }", fixed = TRUE)

  testthat::skip_if_not_installed("V8")
  def <- sub("(?s).*(export function changeLines\\(.*?\n\\}\n).*", "\\1", actions, perl = TRUE)
  ctx <- V8::v8()
  ctx$eval(sub("^export ", "", def))
  lines <- ctx$get("changeLines('metadata', { n_samples_before: 50, n_samples_after: 38, n_samples_lost: 12, samples_lost: ['HMP01', 'HMP02'],
    n_features_before: 490, n_features_after: 490, n_features_lost: 0, features_lost: [], columns_lost: ['Sex'] })")
  expect_length(lines, 2L)
  expect_match(lines[[1]], '^12 of the project\'s samples are not in this file \\("HMP01", "HMP02", \\.\\.\\.\\): they leave the project, which keeps 38 samples of 50\\.$')
  expect_match(lines[[2]], '^The column "Sex" is not in this file: roles, colors and page settings that use them go back to their defaults\\.$')
  expect_length(ctx$get("changeLines('tree', { n_samples_lost: 0, n_features_lost: 0, columns_lost: [] })"), 0L)
})


test_that("the Tree draws the project's tree in mieco's layouts, and offers a tree to a project without one", {

  tree <- read_text(www("js", "pages", "tree.js"))

  expect_match(tree, "call('/api/project/tree_plot', type ? { type, labels } : { labels })", fixed = TRUE)
  expect_false(is.null(match_route("POST", "/api/project/tree_plot")))
  # The layouts are the server's list, mieco's own; not written here.
  expect_match(tree, "types = r.types || [];", fixed = TRUE)
  expect_no_match(tree, "'circular'|'radial'|'phylogram'")
  expect_match(tree, "spinner('Drawing the tree...')", fixed = TRUE)
  expect_match(tree, "This project has no phylogenetic tree.", fixed = TRUE)
  # A tree added or replaced is drawn at once.
  expect_match(tree, "onBiom: draw,", fixed = TRUE)
})


test_that("the search matches names however they are written, best first, and leads where the entry says", {

  js <- local_js("search-match.js")
  js$eval("
    const at = (page, area) => ({ page, page_label: page, area_label: area });
    const index = prepare([
      { ...at('Ordination', 'Beta diversity'), kind: 'page', label: 'Ordination', id: 'ordination' },
      { ...at('Ordination', 'Beta diversity'), kind: 'method', label: 'Canonical Correspondence Analysis', id: 'cca', step: 'ord', param: 'method', param_label: 'Method', value: 'cca' },
      { ...at('Ordination', 'Beta diversity'), kind: 'metric', label: 'Bray-Curtis Dissimilarity', id: 'bray', step: 'dist', param: 'metric', param_label: 'Metric', value: 'bray' },
      { ...at('Ordination', 'Beta diversity'), kind: 'metric', label: 'Jaccard Distance', id: 'jaccard', step: 'dist', param: 'metric', param_label: 'Metric', value: 'jaccard' },
      { ...at('Compare', 'Alpha diversity'), kind: 'metric', label: 'Shannon Diversity Index', id: 'shannon', step: 'alpha', param: 'metric', param_label: 'Metric', value: 'shannon', multiple: true },
      { ...at('Rarefaction', 'Data check'), kind: 'metric', label: 'Shannon Diversity Index', id: 'shannon', step: 'rarefaction', param: 'metric', param_label: 'Metric', value: 'shannon' },
      { ...at('Ordination', 'Beta diversity'), kind: 'metric', label: 'Jensen-Shannon Distance', id: 'jensen', step: 'dist', param: 'metric', param_label: 'Metric', value: 'jensen' },
      { ...at('Test', 'Differential abundance'), kind: 'method', label: 'Dirichlet-Multinomial t-test', id: 'dirmult_ttest', step: 'test', param: 'test', param_label: 'Test', value: 'dirmult_ttest', about: 'Compare two groups (ALDEx2-style).' },
      { ...at('Test', 'Differential abundance'), kind: 'option', label: 'clr', id: 'clr', step: 'test', param: 'norm', param_label: 'Normalization', value: 'clr', tier: 'more', method: { param: 'test', value: 'da_wilcoxon' } },
      { ...at('Ordination', 'Beta diversity'), kind: 'method', label: 'Permutational Multivariate Analysis of Variance', id: 'permanova', step: 'test', param: 'test', param_label: 'Test', value: 'permanova', on: true },
      { ...at('Shared features', 'Composition'), kind: 'plot', label: 'upset', id: 'upset', also: ['plot_upset'], step: 'shared', step_title: 'Shared', plot: { step: 'shared', type: 'upset', kind: 'shared_features' } }
    ], t => t === 'upset' ? 'UpSet' : t);
    const labels = q => search(index, q).map(e => e.label);
    const pages  = q => search(index, q).map(e => e.page);
  ")

  # Without case, punctuation, underscores or hyphens.
  expect_identical(js$get("normalize('Bray-Curtis_dissimilarity!')"), "bray curtis dissimilarity")
  for (q in c("bray curtis", "Bray-Curtis", "braycurtis", "bray"))
    expect_identical(js$get(sprintf("labels('%s')[0]", q)), "Bray-Curtis Dissimilarity", info = q)
  # By its id, which the name does not show.
  expect_identical(js$get("labels('cca')[0]"), "Canonical Correspondence Analysis")
  # Exact, then the start, then a word's start, then anywhere.
  expect_identical(js$get("labels('shannon')"), c("Shannon Diversity Index", "Shannon Diversity Index", "Jensen-Shannon Distance"))
  # One row for each page a thing is on.
  expect_identical(js$get("pages('shannon').slice(0, 2).sort()"), c("Compare", "Rarefaction"))
  # A letter off finds it too, but after what matches.
  expect_identical(js$get("labels('shanon')[0]"), "Shannon Diversity Index")
  expect_true(js$get("oneOff('shannon', 'shanon') && oneOff('jacard', 'jaccard') && oneOff('braj', 'bray') && !oneOff('bray', 'gray curtis')"))
  # What a method is for is searched last, and the row says so.
  expect_identical(js$get("JSON.stringify(search(index, 'aldex').map(e => [e.label, e.via]))"), '[["Dirichlet-Multinomial t-test","Compare two groups (ALDEx2-style)."]]')
  # A plot by its name and by its function.
  expect_identical(js$get("labels('upset')"), "UpSet")
  expect_identical(js$get("labels('plot_upset')"), "UpSet")
  expect_identical(js$get("search(index, 'zzzz').length"), 0L)
  expect_identical(js$get("search(index, '  ').length"), 0L)

  # Where a result leads, in words and as the page's settings.
  expect_identical(js$get("where(search(index, 'cca')[0])"), "Beta diversity › Ordination › Method")
  expect_identical(js$get("where(search(index, 'upset')[0])"), "Composition › Shared features › Plot")
  expect_identical(js$get("JSON.stringify(destination(search(index, 'cca')[0]))"), '{"v":{"ord":{"method":"cca"}},"o":{},"p":null,"q":{}}')
  expect_identical(js$get("JSON.stringify(destination(index.find(e => e.page === 'Compare')))"), '{"v":{"alpha":{"metric":["shannon"]}},"o":{},"p":null,"q":{}}')
  expect_identical(js$get("JSON.stringify(destination(search(index, 'permanova')[0]))"), '{"v":{"test":{"test":"permanova"}},"o":{"test":true},"p":null,"q":{}}')
  expect_identical(js$get("JSON.stringify(destination(search(index, 'clr')[0]))"), '{"v":{"test":{"test":"da_wilcoxon","norm":"clr"}},"o":{},"p":null,"q":{}}')
  expect_identical(js$get("JSON.stringify(destination(search(index, 'upset')[0]))"), '{"v":{},"o":{},"p":{"step":"shared","type":"upset"},"q":{}}')

  # The match is marked in the name, across its punctuation.
  expect_equal(js$get("highlight('Bray-Curtis Dissimilarity', 'bray curtis')"), c(0, 11))
  expect_equal(js$get("highlight('Jensen-Shannon Distance', 'shan')"), c(7, 11))
  expect_null(js$get("highlight('Canonical Correspondence Analysis', 'cca')"))
})


test_that("the search box is a combobox above the navigation, reached by / or Ctrl+K, and lights up what it opens", {

  search <- read_text(www("js", "search.js"))
  main   <- read_text(www("js", "main.js"))
  index  <- read_text(www("index.html"))

  expect_match(index, '<div id="nav-search"></div>\n    <div id="nav-guided" class="nav-guided"></div>\n    <nav id="nav-links"', fixed = TRUE)
  expect_match(main, "startSearch(document.getElementById('nav-search'), {", fixed = TRUE)
  expect_match(main, "openNav: () => { if (!navIsOpen()) setNav(true); },", fixed = TRUE)

  for (aria in c("role: 'combobox'", "'aria-expanded': 'false'", "'aria-controls': listId", "role: 'listbox'", "role: 'option'", "'aria-activedescendant'"))
    expect_match(search, aria, fixed = TRUE, info = aria)
  for (key in c("e.key === 'ArrowDown' || e.key === 'ArrowUp'", "e.key === 'Enter'", "e.key === 'Escape'",
                "e.key === '/' && !typing", "(e.ctrlKey || e.metaKey) && !e.altKey && e.key.toLowerCase() === 'k'"))
    expect_match(search, key, fixed = TRUE, info = key)
  expect_match(search, "No matches for", fixed = TRUE)
  # The list is as wide as its longest row, between the box's width and 420
  # pixels; the box is in the top left corner, as tall as the top bar.
  expect_match(search, "width: 'max-content',\n      minWidth: `${r.width}px`, maxWidth: `${most}px`,", fixed = TRUE)
  expect_match(read_text(www("css", "app.css")), "#nav-search { flex: none; height: var(--bar-height); display: flex; align-items: center;", fixed = TRUE)
  expect_no_match(index, "nav-logo", fixed = TRUE)
  expect_match(search, "call('/api/search/index')", fixed = TRUE)
  expect_false(is.null(match_route("POST", "/api/search/index")))
  # Through the page's address, as a bookmark; then the control is lit as
  # "Show me" lights it, with "More options" opened around it.
  expect_match(search, "window.location.hash = buildHash('page', e.page, encodeState(state));", fixed = TRUE)
  expect_match(search, "el.classList.add('shown');", fixed = TRUE)
  expect_match(search, "const fold = el.closest('details.more-options');", fixed = TRUE)
})


test_that("stars keep their rules in the browser, and a page opens on its starred plot unless the address names one", {

  js <- local_js("stars-model.js")
  js$eval("let s = empty();")

  # A starred plot stars its page; plots are the page's own.
  js$eval("s = setPlot(s, 'richness', 'curve/curve', true);")
  expect_identical(js$get("JSON.stringify(s)"), '{"pages":["richness"],"plots":["richness|curve/curve"],"choices":[]}')
  expect_true(js$get("plotStarred(s, 'richness', 'curve/curve')"))
  expect_false(js$get("plotStarred(s, 'reads', 'curve/curve')"))
  # Unstarring the plot leaves the page; unstarring the page takes its plots.
  expect_identical(js$get("JSON.stringify(setPlot(s, 'richness', 'curve/curve', false))"), '{"pages":["richness"],"plots":[],"choices":[]}')
  expect_identical(js$get("JSON.stringify(setPage(s, 'richness', false))"), '{"pages":[],"plots":[],"choices":[]}')
  # An area is starred while one of its pages is; unstarring it, all.
  js$eval("s = setPage(setPage(s, 'ternary', true), 'stacked-bars', true);")
  expect_true(js$get("areaStarred(s, ['stacked-bars', 'heat-map'])"))
  expect_false(js$get("areaStarred(s, ['ordination', 'distances'])"))
  expect_identical(js$get("JSON.stringify(unstarPages(s, ['stacked-bars', 'ternary', 'heat-map']))"), '{"pages":["richness"],"plots":["richness|curve/curve"],"choices":[]}')
  expect_identical(js$get("JSON.stringify(fromServer({ pages: ['a', 'a'], plots: [{ page: 'a', plot: 'x/y' }], choices: [{ param: 'metric', choice: 'bray' }] }))"),
    '{"pages":["a"],"plots":["a|x/y"],"choices":["metric|bray"]}')

  # A test, method or metric: by its control's name; a list shows the
  # starred first, under "Starred", the others after, each in its order.
  js$eval("let c = setChoice(empty(), 'metric', 'jaccard', true);")
  expect_true(js$get("choiceStarred(c, 'metric', 'jaccard')"))
  expect_false(js$get("choiceStarred(c, 'method', 'jaccard')"))
  expect_false(js$get("choiceStarred(setChoice(c, 'metric', 'jaccard', false), 'metric', 'jaccard')"))
  js$eval("const opts = [{ value: 'a', group: 'Recommended' }, { value: 'b', group: 'Recommended' }, { value: 'c', group: 'Standard' }, { value: 'd' }];")
  expect_identical(js$get("JSON.stringify(starredFirst(opts, o => o.value === 'c' || o.value === 'd'))"),
    '[{"value":"c","group":"Starred"},{"value":"d","group":"Starred"},{"value":"a","group":"Recommended"},{"value":"b","group":"Recommended"}]')
  expect_identical(js$get("JSON.stringify(starredFirst(opts, o => false))"), js$get("JSON.stringify(opts)"))
  js$eval("const flat = [{ value: 'a' }, { value: 'b' }];")
  expect_identical(js$get("JSON.stringify(starredFirst(flat, o => o.value === 'b'))"), '[{"value":"b","group":"Starred"},{"value":"a","group":"Others"}]')

  # A page's plot tabs: the starred first, each in its own order.
  js$eval("const tabs3 = [{ step: 's', type: 'a' }, { step: 's', type: 'b' }, { step: 's', type: 'c' }];")
  expect_identical(js$get("plotsStarredFirst(setPlot(empty(), 'p', 's/c', true), 'p', tabs3).map(x => x.type).join('')"), "cab")
  expect_identical(js$get("plotsStarredFirst(empty(), 'p', tabs3).map(x => x.type).join('')"), "abc")

  # The plot a page opens on: the one asked for (the address, a choice), else
  # the first starred one it can draw, in tab order, else none.
  js$eval("const plots = [{ step: 'shared', type: 'upset' }, { step: 'shared', type: 'venn' }, { step: 'shared', type: 'bar' }];
           let t = setPlot(setPlot(empty(), 'shared', 'shared/bar', true), 'shared', 'shared/venn', true);")
  expect_identical(js$get("JSON.stringify(openingPlot(t, 'shared', plots))"), '{"step":"shared","type":"venn"}')
  expect_identical(js$get("JSON.stringify(openingPlot(t, 'shared', plots, { step: 'shared', type: 'upset' }))"), '{"step":"shared","type":"upset"}')
  expect_identical(js$get("JSON.stringify(openingPlot(t, 'shared', plots, null, p => p.type !== 'venn'))"), '{"step":"shared","type":"bar"}')
  expect_null(js$get("openingPlot(t, 'other', plots)"))

  # The page: a plot tab's icon is its star, a button of its own beside the
  # tab (stars the plot without choosing the tab), labelled and pressed;
  # no star beside the bookmark and the download; and the starred plot
  # after the address's and the one on screen.
  page <- read_text(www("js", "pages", "analysis.js"))
  expect_match(page, "h('div.plot-tools', embed ? null : keepBtn, sizeBtn, downloadSplit)", fixed = TRUE)
  expect_match(page, "const plotTabs = plotsStarredFirst(store.get('stars') || { pages: [], plots: [] }, id,", fixed = TRUE)
  expect_no_match(page, "starBtn", fixed = TRUE)
  expect_match(page, "starButton(key, label, plotStarred(id, key)),\n        tabButton(key, label, null, () => choosePlot(pl), on, pl.title || null));", fixed = TRUE)
  expect_match(page, "const said = `${on ? 'Unstar' : 'Star'} the ${label} plot`;", fixed = TRUE)
  expect_match(page, "type: 'button', class: on ? 'on' : null, 'aria-pressed': String(on), 'aria-label': said,", fixed = TRUE)
  expect_match(page, "onclick: e => { e.stopPropagation(); togglePlot(id, key); } },\n      icon('chart-simple'), icon('star'));", fixed = TRUE)
  expect_match(page, "if (available(st.plot)) return st.plot;\n    if (available(shown)) return shown;\n    const starred = openingPlot(", fixed = TRUE)
  expect_match(page, "if (starred) return starred;\n    const last = embed ? null : lastPlot(id);\n    return available(last) ? last : null;", fixed = TRUE)
  # Every star's tooltip says the same.
  expect_match(read_text(www("js", "stars.js")), "export const STAR_TIP = 'Remember for later';", fixed = TRUE)
  expect_match(page, "      title: STAR_TIP,", fixed = TRUE)
  expect_match(read_text(www("js", "widgets.js")), "h('button.picker-star', { type: 'button', tabindex: -1, title: 'Remember for later',", fixed = TRUE)
  expect_identical(lengths(regmatches(read_text(www("js", "main.js")), gregexpr("b.title = STAR_TIP;", read_text(www("js", "main.js")), fixed = TRUE))), 2L)

  # The navigation: a star button beside each built page's link, one in each
  # area's heading that only unstars; neither follows the link nor folds the area.
  main <- read_text(www("js", "main.js"))
  expect_match(main, "h('button.nav-star', { type: 'button', dataset: { page: page.id, label: page.label }, onclick: noToggle(() => togglePage(page.id)) }", fixed = TRUE)
  expect_match(main, "onclick: noToggle(() => unstarArea(area.id, area.pages.map(p => p.id)))", fixed = TRUE)
  expect_match(main, "const noToggle = fn => e => { e.preventDefault(); e.stopPropagation(); fn(); };", fixed = TRUE)
  expect_match(main, "b.setAttribute('aria-pressed', String(on));", fixed = TRUE)
  expect_match(main, "b.hidden = !areaStarred(pages);", fixed = TRUE)
  expect_match(main, "await loadStars();", fixed = TRUE)
  css <- read_text(www("css", "app.css"))
  expect_match(css, ".nav-row:hover > .nav-star, .nav-row:focus-within > .nav-star, .nav-row:has(> .nav-link.active) > .nav-star { visibility: visible; }", fixed = TRUE)
  # The tab's icon: the chart, an outlined star while the pointer is on the
  # tab or the keyboard on the icon, and on the open tab without a pointer;
  # filled once starred.
  expect_match(css, ".plot-tab:hover > .tab-star:not(.on) > .fa-star, .tab-star:focus-visible:not(.on) > .fa-star { display: inline; }", fixed = TRUE)
  expect_match(css, ".tab-star.on > .fa-star { display: inline; color: #c98a00; -webkit-text-stroke: 0; }", fixed = TRUE)
  expect_match(css, "@media (hover: none) {\n  .plot-tab.active > .tab-star:not(.on) > .fa-chart-simple { display: none; }", fixed = TRUE)
  # The navigation never scrolls sideways; an area's label has its name as
  # its tooltip.
  expect_match(css, "#nav-links { flex: 1; overflow-y: auto; overflow-x: hidden;", fixed = TRUE)
  expect_match(main, "h('summary', icon(area.icon || 'chart-simple'), h('span', { title: area.label }, area.label),", fixed = TRUE)

  # Shown at once, and put back if the server refuses.
  stars <- read_text(www("js", "stars.js"))
  expect_match(stars, "catch (err) { store.set('stars', before); showError(err); }", fixed = TRUE)
  for (path in unique(all_matches(stars, "call\\('\\K/api/[a-z/]+(?=')")))
    expect_false(is.null(match_route("POST", path)), info = path)
})


test_that("the control role is called \"Negative controls\" wherever it is named to the user", {

  roles <- read_text(www("js", "roles.js"))
  expect_match(roles, "{ id: 'control',    kind: 'levels', label: 'Negative controls', hint: 'Blanks, left out', help: 'Blanks processed alongside the samples", fixed = TRUE)
  expect_match(roles, "Not mock communities, and not a study\\u2019s control group.", fixed = TRUE)
  expect_no_match(roles, "label: 'Controls'", fixed = TRUE)

  # A page's needs name roles as the Roles screen does.
  main <- read_text(www("js", "main.js"))
  expect_match(main, "const named = ids => ids.map(String).map(r => ((ROLES.find(x => x.id === r) || {}).label || r)", fixed = TRUE)
  expect_match(main, "return `Needs the ${named(any).join(' or ')} role: set one under Settings \\u203a Roles.`;", fixed = TRUE)

  for (file in c("js/preparation.js", "js/upload.js"))
    expect_match(read_text(www(file)), "negative controls", ignore.case = TRUE, info = file)
  expect_identical(state_role_labels[["control"]], "negative controls")
  low <- jsonlite::fromJSON(system.file("workflows", "low-biomass.json", package = "atima"))
  expect_identical(low$title, "Check low-biomass samples against negative controls")
})


test_that("the Table tab shows one table at a time, as long as fits, with its CSV in the top row; the figure downloads at once", {

  page   <- read_text(www("js", "pages", "analysis.js"))
  tables <- read_text(www("js", "tables.js"))

  # One table at a time: its title, or a choice of them (buttons, a list
  # when there are more than four), then its CSV and the search, in the top
  # row; pages as long as fit; the pane never scrolls.
  expect_match(page, "table:   h('div.pane.table-pane', tableBody),", fixed = TRUE)
  expect_match(page, "if (tables.length === 1) return h('h3.table-title', { title: tables[0].title }, tables[0].title);", fixed = TRUE)
  expect_match(page, "if (tables.length > 4)\n        return h('select.table-choice'", fixed = TRUE)
  expect_match(page, "return h('div.table-switch', { role: 'group', 'aria-label': 'Table' }", fixed = TRUE)
  expect_match(page, "const csv = downloadButton(() => downloadPart('table', at + 1), { format: 'CSV',", fixed = TRUE)
  expect_match(page, "localTable(tableRows(t), { fit: true, lead: switcher(), tools: csv, total:", fixed = TRUE)
  expect_match(page, "fill(tableBody, h('p.empty', 'This result has no table.'))", fixed = TRUE)
  expect_match(tables, "h('div.table-tools', lead, filter, tools ? h('span.table-tools-end', tools) : null), holder, h('div.table-foot', status, prev, next));", fixed = TRUE)
  expect_match(tables, "const refit = fit ? fitter(holder, table, tbody, state, () => draw()) : () => false;", fixed = TRUE)
  expect_no_match(tables, "downloadText", fixed = TRUE)                     # no CSV of the rows on screen
  # Paged to fit when the tab is shown and when a table is drawn: a hidden
  # pane has no height.
  expect_match(page, "function showTab(key) { tab = key; drawTabs(lastPlots); if (key === 'table') refitTable(); }", fixed = TRUE)
  expect_match(page, "if (wrap && wrap.refit && !panes.table.hidden) wrap.refit();", fixed = TRUE)
  expect_match(tables, "root.refit = () => { if (refit()) draw(); };", fixed = TRUE)
  expect_match(tables, "in all: the CSV has every row)", fixed = TRUE)
  css <- read_text(www("css", "app.css"))
  expect_match(css, ".table-pane { display: flex; flex-direction: column; overflow: hidden; }", fixed = TRUE)

  # The table shown: the one chosen last on the page, else the plotted
  # step's, else the first.
  fit <- local_js("table-fit.js")
  fit$eval("const ts = [{ step: 'assoc', title: 'A' }, { step: 'robust', title: 'R' }, { step: 'cohesion', title: 'C' }];")
  expect_identical(fit$get("chooseTable(ts, 'cohesion|C', 'robust')"), 2L)
  expect_identical(fit$get("chooseTable(ts, 'gone|X', 'robust')"), 1L)
  expect_identical(fit$get("chooseTable(ts, null, 'other')"), 0L)
  expect_identical(fit$get("chooseTable([], null, null)"), -1L)
  expect_identical(fit$get("tableKey(ts[1])"), "robust|R")

  # The figure downloads at once, at the size on screen, in the format
  # chosen last by the arrow beside it (no dialog), kept in the browser.
  expect_match(page, "const FORMATS = ['png', 'svg', 'pdf', 'tiff'];", fixed = TRUE)
  expect_match(page, "const said = `Download (${f.toUpperCase()}${RASTER.includes(f) ? `, ${downloadDpi()} dpi` : ''})`;", fixed = TRUE)
  expect_match(page, "return { ...img, ratio: RASTER.includes(fmt) ? downloadDpi() / 96 : 1 };", fixed = TRUE)
  for (gone in c("Download the figure',", "openDownloads", "SIZES", "download-dialog", "download-choice"))
    expect_no_match(paste(page, css), gone, fixed = TRUE, info = gone)
  expect_match(read_text(www("js", "widgets.js")), "role: choice ? 'menuitemradio' : 'menuitem'", fixed = TRUE)
  expect_match(page, "{ format: 'svg', label: 'svg' }, { format: 'pdf', label: 'pdf' } ];", fixed = TRUE)
  # What left it is in its tab: the Methods and the R code are copied there.
  results <- read_text(www("js", "results.js"))
  expect_match(results, "copyButton(() => copyText(plain, 'Methods copied.')", fixed = TRUE)
  expect_match(results, "h('div.code-head', copyButton(() => copyText(text, 'Code copied.')", fixed = TRUE)
})


test_that("the project's title and cog open its settings, a window of tabs; the save button saves, its menu saves as, exports and reports", {

  main     <- read_text(www("js", "main.js"))
  modals   <- read_text(www("js", "modals.js"))
  settings <- read_text(www("js", "settings.js"))
  save     <- read_text(www("js", "save.js"))
  css      <- read_text(www("css", "app.css"))

  # The header: one line. The title and a cog are one button, framed on
  # hover or keyboard focus, named for what it opens; then the save button.
  expect_match(main, "h('button.project-settings', { type: 'button', title: `${biom.title}: project settings`, 'aria-label': `Project settings: ${biom.title}`,", fixed = TRUE)
  expect_match(main, "onclick: () => openSettings() }, h('span.project-title', biom.title), icon('gear', 'project-cog')),", fixed = TRUE)
  expect_match(main, "saveControl(biom, buildTopbar)", fixed = TRUE)
  for (gone in c("projectButtons", "project-parts", "project-part", "showDetails", "'unsaved'", "project-title-edit"))
    expect_no_match(paste(main, modals, css), gone, fixed = TRUE, info = gone)
  expect_match(css, ".project-settings:hover, .project-settings:focus-visible { border-color:", fixed = TRUE)
  expect_match(css, ".project-cog { flex: none; font-size: 13px; opacity: .5; }", fixed = TRUE)
  expect_false(file.exists(www("js", "pages", "summary.js")))

  # The settings: seven tabs in this order, each drawn once, from the module
  # that drew its window before.
  tabs <- all_matches(settings, "\\{ id: '\\K[a-z]+(?=',\\s+label: )")
  expect_identical(tabs, c("description", "counts", "metadata", "taxonomy", "tree", "roles", "sharing"))
  for (call in c("descriptionTab(pane)", "countsTab(pane)", "datatable.show(pane, id)", "tree.show(pane)", "rolesTab(pane)", "sharing.show(pane)"))
    expect_match(settings, call, fixed = TRUE, info = call)
  expect_match(settings, "if (!built[id]) {", fixed = TRUE)
  expect_match(modals, "settings: { title: 'Project settings', show: (c, opts) => settings.show(c, opts) },", fixed = TRUE)
  expect_match(modals, "export function openSettings(tab = 'description') { openPart('settings', { tab }); }", fixed = TRUE)
  expect_match(modals, "if (open.id === id) { if (opts.tab && open.api.showTab) open.api.showTab(opts.tab); return; }", fixed = TRUE)
  # Without accounts, Sharing is there only for a public project's address.
  expect_match(settings, "return store.hasAccounts() || !!(biom && biom.is_public);", fixed = TRUE)
  # Every tab applies a change at once: no Save buttons, nothing to ask on
  # closing; the old dialogs are gone.
  expect_no_match(modals, "leaveUnsaved", fixed = TRUE)
  expect_no_match(settings, "button('Save'", fixed = TRUE)
  expect_match(settings, "await saveState(state => ({ ...state, confirmed: true, roles: ed.stateFor(true).roles }));", fixed = TRUE)
  expect_no_match(read_text(www("js", "pages", "confirm.js")), "export async function openRoles", fixed = TRUE)
  expect_match(css, "dialog.modal.part-settings .modal-body { overflow: hidden; display: flex; flex-direction: column; }", fixed = TRUE)
  # Whatever opened Roles before opens the settings on that tab.
  for (file in c("pages/analysis.js", "pages/guided.js"))
    expect_match(read_text(www("js", file)), "() => openSettings('roles')", fixed = TRUE, info = file)
  for (file in own_files("\\.js$"))
    expect_no_match(read_text(www(file)), "openRoles|under Roles, beneath|Roles page", info = file)

  # Save: the working copy becomes the saved project for an editor, a copy
  # for anyone else; disabled with nothing to save, enabled with something,
  # highlighted when the user is a signed-in editor; a tick for a moment
  # once saved. The menu is always there.
  expect_match(save, "const done = biom.is_editor ? await saveProject() : await saveCopy();", fixed = TRUE)
  expect_match(save, "disabled: !unsaved || ticked,", fixed = TRUE)
  expect_match(save, "const urgent  = unsaved && biom.is_editor && store.hasAccount();", fixed = TRUE)
  expect_match(save, "type: 'button', class: urgent ? 'unsaved' : null,", fixed = TRUE)
  expect_match(save, "icon(ticked ? 'check' : 'floppy-disk')", fixed = TRUE)
  expect_match(read_text(www("js", "actions.js")), "call('/api/project/save',\n    { title: title ?? biom.title, description: description ?? (biom.description || '') })", fixed = TRUE)
  expect_match(read_text(www("js", "actions.js")), "call('/api/project/save_as', { title: title.value.trim(), description: desc.html() })", fixed = TRUE)
  # Its menu (a keyboard menu: `menu()` in widgets.js).
  items <- all_matches(save, "\\{ label: '\\K[A-Za-z ]+(?=\\\\u2026')")
  expect_identical(items, c("Save as", "Export", "Report"))
  expect_match(save, "onclick: () => openPart('report') }", fixed = TRUE)

  # Export: every file the server makes, of the working copy, those it can
  # (`schema.exports`); one a project lacks a part for, disabled with why.
  whats <- unique(all_matches(save, "what: '\\K[a-z0-9]+(?=')"))
  expect_setequal(whats, export_whats)
  expect_match(save, "const args = { what: it.what, source: 'copy', ...(it.format ? { format: it.format } : {}) };", fixed = TRUE)
  expect_match(save, "const can    = new Set(((store.get('schema') || {}).exports || []).map(String));", fixed = TRUE)
  for (why in c("'This project has no sample metadata.'", "'This project has no taxonomy.'", "'This project has no phylogenetic tree.'"))
    expect_match(save, why, fixed = TRUE, info = why)
  expect_match(save, "h('input', { type: 'radio', name, value: it.id, checked: it.id === chosen, disabled: !!why,", fixed = TRUE)
})


test_that("Guided Analysis ends where an analysis page's tabs end, and the tabs stay on one line", {

  css      <- read_text(www("css", "app.css"))
  analysis <- read_text(www("js", "pages", "analysis.js"))

  # A row of its own, outside the links that scroll, as high as the tabs
  # (--tabs-h, its rule included), as the search box is as high as the bar.
  expect_match(css, "#nav-guided { flex: none; box-sizing: border-box; height: var(--tabs-h);", fixed = TRUE)
  expect_match(css, "border-bottom: 1px solid rgb(255 255 255 / 12%); }", fixed = TRUE)
  expect_match(css, ".analysis .tabs { box-sizing: border-box; min-height: var(--tabs-h); }", fixed = TRUE)
  expect_match(css, "#nav-search { flex: none; height: var(--bar-height);", fixed = TRUE)
  # One line: the tabs not chosen keep only their icons when they do not
  # fit, their names their labels and tooltips.
  expect_match(css, ".analysis .tabs { flex-wrap: nowrap; align-items: flex-end; }", fixed = TRUE)
  expect_match(css, ".tabs.compact button[role=\"tab\"][aria-selected=\"false\"] > span { display: none; }", fixed = TRUE)
  expect_match(analysis, "if (tabBar.scrollWidth > tabBar.clientWidth + 1) tabBar.classList.add('compact');", fixed = TRUE)
  expect_match(analysis, "new ResizeObserver(() => fitTabs()).observe(tabBar);", fixed = TRUE)
  expect_match(analysis, "'aria-label': label, title: title || label, onclick }", fixed = TRUE)
})


test_that("the recent bar has pages, and starred plots in place of their pages; a page opens on its plot last viewed", {

  js <- local_js("recent-model.js")
  js$eval("let l = [];")
  tabs <- function () js$get("l.map(x => x.id + (x.plot ? ':' + x.plot : '')).join(' ')")

  # Pages, in the order first opened.
  js$eval("l = visit(l, 'a', 1); l = visit(l, 'b', 2); l = visit(l, 'a', 3);")
  expect_identical(tabs(), "a b")
  # An unstarred plot counts for its page; a starred one takes its page's place.
  js$eval("l = visit(l, 'a', 4, 's/x', 'X', false);")
  expect_identical(tabs(), "a b")
  js$eval("l = visit(l, 'a', 5, 's/y', 'Y', true);")
  expect_identical(tabs(), "a:s/y b")
  # More than one starred plot of a page; its page gets no tab, even when
  # an unstarred plot of it or the page itself is seen.
  js$eval("l = visit(l, 'a', 6, 's/z', 'Z', true); l = visit(l, 'a', 7); l = visit(l, 'a', 8, 's/x', 'X', false);")
  expect_identical(tabs(), "a:s/y b a:s/z")
  # A plot unstarred: its tab goes; the last one gone, the page's comes back.
  expect_identical(js$get("reconcile(l, (id, p) => p !== 's/y').map(x => x.id + (x.plot ? ':' + x.plot : '')).join(' ')"), "b a:s/z")
  expect_identical(js$get("reconcile(l, () => false).map(x => x.id + (x.plot ? ':' + x.plot : '')).join(' ')"), "a b")
  # Taken off the bar, and at most so many.
  expect_identical(js$get("remove(l, 'a', 's/z').length"), 2L)
  expect_identical(js$get("trim(l, 2).map(x => x.id + (x.plot ? ':' + x.plot : '')).join(' ')"), "a:s/y a:s/z")
  expect_identical(js$get("clean([{ id: 'a', seen: 1 }, { id: 3, seen: 1 }, null, { id: 'b', plot: 's/t', seen: 2 }]).length"), 2L)
  # The plot a page opens on.
  expect_identical(js$get("JSON.stringify(lastPlotOf({ a: 'ord/scatter' }, 'a'))"), '{"step":"ord","type":"scatter"}')
  expect_null(js$get("lastPlotOf({ a: 'nonsense' }, 'a')"))
  expect_null(js$get("lastPlotOf(null, 'a')"))

  recent <- read_text(www("js", "recent.js"))
  expect_match(recent, "setPref(PLOT_KEY, { ...(getPref(PLOT_KEY, {}) || {}), [id]: plot });", fixed = TRUE)
  expect_match(recent, "save(R.visit(tabs(), id, Date.now(), plot, label, plotStarred(id, plot)));", fixed = TRUE)
  expect_match(recent, "if (t.id === current) { e.preventDefault(); choose(t.plot); return; }", fixed = TRUE)
  expect_match(recent, "const offStars = store.on('stars', draw);", fixed = TRUE)
  expect_match(recent, "t.plot ? [icon('star', 'recent-star'), ' '] : null", fixed = TRUE)
  page <- read_text(www("js", "pages", "analysis.js"))
  expect_match(page, "viewedPlot(id, `${shown.step}/${shown.type}`,", fixed = TRUE)
  expect_match(page, "if (embed || !shown || !schema) return;", fixed = TRUE)
})


test_that("tests, methods and metrics are starred in their lists, and the starred come first", {

  widgets  <- read_text(www("js", "widgets.js"))
  controls <- read_text(www("js", "controls.js"))
  css      <- read_text(www("css", "app.css"))

  # A star in the corner of a test's, method's or metric's row: it neither
  # chooses the option nor closes the list; the starred come first from the
  # next opening.
  expect_match(widgets, "onmousedown: e => { e.preventDefault(); e.stopPropagation(); },", fixed = TRUE)
  expect_match(widgets, "onclick: e => { e.preventDefault(); e.stopPropagation(); star.toggle(o.value); mark(); } }, icon('star'));", fixed = TRUE)
  expect_match(widgets, "const reorder = () => { ordered = star ? starredFirst(options, o => starrable(o) && star.on(o.value)) : options; };", fixed = TRUE)
  expect_match(controls, "const starsOf = p => ({ on: v => choiceStarred(p.name, v), toggle: v => toggleChoice(p.name, v) });", fixed = TRUE)
  expect_identical(lengths(regmatches(controls, gregexpr("star: starsOf(p)", controls, fixed = TRUE))), 2L)
  expect_match(css, ".picker-star { position: absolute; top: 3px; right: 4px;", fixed = TRUE)
})


test_that("a compressed plot tab shows its name on hover; more room for the cog; no heading over the controls", {

  page <- read_text(www("js", "pages", "analysis.js"))
  css  <- read_text(www("css", "app.css"))

  # A compressed plot tab shows its name over its neighbours while the
  # pointer is on it, letting the pointer through: nothing moves.
  expect_match(css, ".tabs.compact .plot-tab:hover > button[role=\"tab\"][aria-selected=\"false\"] > span { display: flex; align-items: center; position: absolute;", fixed = TRUE)
  expect_match(css, "pointer-events: none;", fixed = TRUE)
  # More room between the title and the cog.
  expect_match(css, ".project-settings { display: flex; align-items: center; gap: 11px;", fixed = TRUE)

  # No heading over the controls; "back to the defaults" ends the preparation's line.
  expect_no_match(paste(page, css), "plot-controls-head", fixed = TRUE)
  expect_match(page, "fill(prepBox, prepLine(", fixed = TRUE)
  expect_match(page, "facts: prepSaid.facts }), resetBtn);", fixed = TRUE)
})


test_that("Download and Copy look and read the same everywhere, at the right of their content's tools", {

  css <- read_text(www("css", "app.css"))

  # One Download and one Copy button (js/dom.js): "Download (FORMAT)" and
  # "Copy", small, with their icons; no other is made.
  dom <- read_text(www("js", "dom.js"))
  expect_match(dom, "return button(format ? `Download (${format})` : 'Download', onclick, { icon: 'download', kind: 'small file-action', title });", fixed = TRUE)
  expect_match(dom, "return button('Copy', onclick, { icon: 'copy', kind: 'small file-action', title });", fixed = TRUE)
  for (file in setdiff(own_files("\\.js$"), "js/dom.js")) {
    text <- read_text(www(file))
    expect_no_match(text, "button\\('(Copy|CSV|Download[^']*)'", info = file)
    expect_no_match(text, "button\\('', \\(\\) => copyText", info = file)
  }
  for (file in c("pages/analysis.js", "pages/datatable.js", "pages/usage.js", "pages/report.js"))
    expect_match(read_text(www("js", file)), "downloadButton(", fixed = TRUE, info = file)
  for (file in c("results.js", "pages/sharing.js", "pages/apps.js", "pages/cite.js", "pages/usage.js"))
    expect_match(read_text(www("js", file)), "copyButton(", fixed = TRUE, info = file)
  expect_match(css, ".table-tools-end { margin-left: auto;", fixed = TRUE)
  expect_match(css, ".code-head { display: flex; justify-content: flex-end; margin-bottom: 4px; }", fixed = TRUE)
})


test_that("a switch is a checkbox, off with the server's reason where it cannot be on; a plot only a switch makes is not asked for without it", {

  controls <- read_text(www("js", "controls.js"))
  page     <- read_text(www("js", "pages", "analysis.js"))

  expect_match(controls, "checked: p.off ? false : value === UNSET ? def === true : value === true, disabled: !!p.off,", fixed = TRUE)
  expect_match(controls, "why, p.off].filter(Boolean).join(' ');", fixed = TRUE)
  expect_match(page, "return !p.switch || switchOn(pl.step, p.switch);", fixed = TRUE)
  expect_match(page, "if (!p || p.off) return false;", fixed = TRUE)
  expect_match(page, "return v === undefined ? p.default === true : v === true;", fixed = TRUE)
})


test_that("a column chosen on a page for a role is offered as the default in a small box by the label, not a dialog", {

  roles    <- read_text(www("js", "roles.js"))
  page     <- read_text(www("js", "pages", "analysis.js"))
  settings <- read_text(www("js", "settings.js"))
  css      <- read_text(www("css", "app.css"))

  # No dialog: a box that waits for nothing, takes no focus, goes by itself.
  expect_no_match(roles, "dialog(", fixed = TRUE)
  expect_match(roles, "if (!(await offerDefault(anchor, said))) return false;", fixed = TRUE)
  expect_match(roles, "timer = setTimeout(() => done(false), SECONDS * 1000);", fixed = TRUE)
  expect_match(roles, "const SECONDS = 5;", fixed = TRUE)
  # The pointer or the keyboard on it keeps it; Escape inside is its "x".
  expect_match(roles, "el.addEventListener('mouseenter', hold);", fixed = TRUE)
  expect_match(roles, "el.addEventListener('focusin', hold);", fixed = TRUE)
  expect_match(roles, "if (e.key === 'Escape') { e.preventDefault(); e.stopPropagation(); done(false); }", fixed = TRUE)
  expect_no_match(roles, "\\.focus\\(\\)")
  # "Make default", the "x"; "Never" and "Always" once for all.
  expect_match(roles, "'Make default'", fixed = TRUE)
  expect_match(roles, "onclick: () => { setRoleChoice('never'); done(false); } }, 'Never');", fixed = TRUE)
  expect_match(roles, "onclick: () => { setRoleChoice('always'); done(true); } }, 'Always');", fixed = TRUE)
  expect_match(roles, "if (choice === 'never') return false;", fixed = TRUE)
  # One at a time, gone with the page; it points at the control's label.
  expect_match(roles, "export function offerDefault(anchor, said) {\n  closeOffer();", fixed = TRUE)
  expect_match(page, "const label = () => (gone ? null : [...aside.querySelectorAll(`.control[data-param=\"${CSS.escape(name)}\"] .control-label`)]", fixed = TRUE)
  expect_match(page, "seq++;\n      closeOffer();", fixed = TRUE)
  # Over the page, to the left of the label; the second row on hover or focus, always without a pointer.
  expect_match(css, ".role-offer { position: fixed;", fixed = TRUE)
  expect_match(css, ".role-offer:hover .role-offer-second, .role-offer:focus-within .role-offer-second { display: flex; }", fixed = TRUE)
  expect_match(css, "@media (hover: none) { .role-offer-second { display: flex; } }", fixed = TRUE)
  expect_match(css, "animation: role-offer-count 5s linear forwards;", fixed = TRUE)
  # The choice once for all is changed back in Settings > Roles.
  expect_match(settings, "h('select', { id: askId, onchange: e => { setRoleChoice(e.target.value); askNote.saved(); } },", fixed = TRUE)

  # "ask" by default: a preference of the person's (js/prefs.js).
  ctx <- V8::v8()
  ctx$eval("let kept = null; const getPref = (k, d) => kept ?? d; const setPref = (k, v) => { kept = v; };")
  for (f in c("roleChoice", "setRoleChoice")) {
    def <- regmatches(roles, regexpr(sprintf("(?s)export function %s\\(.*?\\n\\}", f), roles, perl = TRUE))
    ctx$eval(sub("^export ", "", def))
  }
  expect_identical(ctx$get("roleChoice()"), "ask")
  ctx$eval("kept = 'nonsense';"); expect_identical(ctx$get("roleChoice()"), "ask")
  ctx$eval("setRoleChoice('always');"); expect_identical(ctx$get("roleChoice()"), "always")
  ctx$eval("setRoleChoice('ask');");    expect_identical(ctx$get("kept"), NULL)
})


test_that("a colour gradient is chosen from a list of strips, Default first, Sequential then Diverging", {

  controls <- read_text(www("js", "controls.js"))
  widgets  <- read_text(www("js", "widgets.js"))
  expect_match(controls, "if (p.from === 'gradients') return gradientPicker(p, value, emit, id);", fixed = TRUE)
  expect_match(controls, "const opts = [{ value: null, label: 'Default',", fixed = TRUE)
  expect_match(controls, "gradient: (c.colors || []).length ? `linear-gradient(to right, ${c.colors.join(', ')})` : null }))];", fixed = TRUE)
  expect_match(controls, "const named = { sequential: 'Sequential', diverging: 'Diverging' };", fixed = TRUE)
  expect_match(widgets, "o.gradient ? h('span.picker-gradient', { style: { background: o.gradient }, 'aria-hidden': 'true' }) : null,", fixed = TRUE)
  expect_match(read_text(www("css", "app.css")), ".picker-gradient { flex: none; width: 64px; height: 12px;", fixed = TRUE)
})


test_that("a method found by another of its names says so in its row", {
  search <- read_text(www("js", "search.js"))
  expect_match(search, "e.alias ? h('span.search-alias', marked(e.alias, q), ' \\u2192 ') : null", fixed = TRUE)
  expect_match(read_text(www("js", "search-match.js")), "return best > 0 && own === 0 ? which : null;", fixed = TRUE)
})


test_that("a plot's size set by hand: dragged from its corner, by a ratio, or in the Size dialog; every plot's until fitted again", {

  js <- local_js("plot-size.js")
  # The corner and its opposite move together: the plot stays in the middle.
  expect_identical(js$get("JSON.stringify(dragSize({ w: 800, h: 600 }, -100, -50, { w: 800, h: 600 }))"), '{"w":600,"h":500}')
  # Never larger than the box, nor smaller than the least.
  expect_identical(js$get("JSON.stringify(dragSize({ w: 800, h: 600 }, 100, 100, { w: 800, h: 600 }))"), '{"w":800,"h":600}')
  expect_identical(js$get("JSON.stringify(dragSize({ w: 800, h: 600 }, -1000, -1000, { w: 800, h: 600 }))"), '{"w":200,"h":200}')
  # Locked: the ratio holds.
  expect_identical(js$get("JSON.stringify(dragSize({ w: 800, h: 400 }, -100, 0, { w: 800, h: 600 }, true))"), '{"w":600,"h":300}')
  # A ratio: the largest that fits.
  expect_identical(js$get("JSON.stringify(ratioSize(1, 1, { w: 800, h: 600 }))"), '{"w":600,"h":600}')
  expect_identical(js$get("JSON.stringify(ratioSize(16, 9, { w: 800, h: 600 }))"), '{"w":800,"h":450}')
  # Units at 96 to the inch; DPI is the zoom of the text.
  expect_equal(js$get("toUnit(960, 'in')"), 10)
  expect_identical(js$get("fromUnit(2.54, 'cm')"), 96L)
  # A journal's width keeps the ratio; the text in points follows only the scale.
  expect_identical(js$get("JSON.stringify(journalSize(89, { w: 600, h: 300 }))"), '{"w":336,"h":168}')
  expect_identical(js$get("JSON.stringify(textPoints(0.6))"), '{"axis":7.2,"small":5.8}')
  expect_identical(js$get("JSON.stringify(cleanSize({ w: 2000.4, h: 1200, z: 1.5 }))"), '{"w":2000,"h":1200,"z":1.5}')
  expect_null(js$get("cleanSize({ w: 100, h: 1200 })"))
  expect_null(js$get("cleanSize({ w: 1000, h: 1200, z: 9 })"))

  page <- read_text(www("js", "pages", "analysis.js"))
  # Every plot's, kept in this browser; a bookmark's own wins; Fit clears it.
  expect_match(page, "function manualSize() { return st.size || Z.readSize(getPref(Z.SIZE_KEY)); }", fixed = TRUE)
  expect_match(page, "h('label', { for: sId }, 'Text scale'), h('div.size-scale', sIn, pts)),", fixed = TRUE)
  expect_match(page, "if (st.size && Z.sameSize(st.size, Z.readSize(getPref(Z.SIZE_KEY)))) st = { ...st, size: null };", fixed = TRUE)
  expect_match(page, "r: st.preparation, s: manualSize() }));", fixed = TRUE)
  expect_match(page, "if (m) return { format: fmt, width: m.w, height: m.h, ratio, zoom: m.z };", fixed = TRUE)
  expect_match(page, "onclick: () => applySize(null) }, 'Fit'));", fixed = TRUE)
  # One run on release; the image on screen scaled while dragging.
  expect_match(page, "grip.addEventListener('pointerup', release);", fixed = TRUE)
  expect_match(page, "if (!same) run(); else showResult0();", fixed = TRUE)
  # The Size button, between the bookmark and the download.
  expect_match(page, "figureHead.append(h('div.plot-tools', embed ? null : keepBtn, sizeBtn, downloadSplit));", fixed = TRUE)
  expect_match(page, "const sizeBtn = iconButton('ruler-combined', 'Size', () => openSizer());", fixed = TRUE)
  css <- read_text(www("css", "app.css"))
  expect_match(css, ".figure-box.manual { align-items: safe center; justify-content: safe center; }", fixed = TRUE)
  expect_match(css, ".size-bar { position: absolute; z-index: 5; transform: translateX(-50%);", fixed = TRUE)
  # An address keeps a size of its own.
  addr <- local_js("address.js")
  expect_identical(addr$get("JSON.stringify(cleanState({ s: { w: 640, h: 480, z: 1.5 } }).size)"), '{"w":640,"h":480,"z":1.5}')
  expect_null(addr$get("cleanState({ s: { w: 40, h: 480 } }).size"))
})


test_that("every dialog has one layout: the way out at the lower left, the actions at the right, the main one last", {
  widgets <- read_text(www("js", "widgets.js"))
  expect_match(widgets, "const dismiss  = shown.filter(b => (b.value === null || b.value === false) && !b.validate);", fixed = TRUE)
  expect_match(widgets, "const footer = h('div.dialog-buttons', h('div.dialog-buttons-start', dismissEls), h('div.dialog-buttons-end', actionEls));", fixed = TRUE)
  # The focus is never on a button that destroys something.
  expect_match(widgets, "(field || (main && !danger ? main : dismissEls[0] || main))?.focus();", fixed = TRUE)
  expect_match(read_text(www("css", "app.css")), ".dialog-buttons { display: flex; align-items: center; justify-content: space-between;", fixed = TRUE)
  # No "OK": verbs that say what happens; one name for a page's own choice.
  for (f in list.files(www("js"), pattern = "\\.js$", recursive = TRUE, full.names = TRUE)) {
    expect_no_match(read_text(f), "'OK'", fixed = TRUE, info = f)
    expect_no_match(read_text(f), "'This page only'", fixed = TRUE, info = f)
  }
})


test_that("preferences are the account's, kept here too: a change is sent once after a moment, and what only this browser has is given once", {
  src <- read_text(www("js", "prefs.js"))
  ctx <- V8::v8()
  ctx$eval(paste(
    "let stored = {}; const window = { localStorage: { getItem: k => stored[k] ?? null, setItem: (k, v) => { stored[k] = v; } } };",
    "const sent = []; const call = async (path, body) => { sent.push(body); return {}; };",
    "let pending = null; const setTimeout = f => { pending = f; return 1; }; const clearTimeout = () => { pending = null; };",
    "const tick = () => { const f = pending; pending = null; if (f) f(); };",
    "const subs = []; const state = { prefs: null };",
    "const store = { get: k => state[k], on: (k, f) => subs.push(f), set: (k, v) => { state[k] = v; subs.forEach(f => f(v)); } };",
    sep = "\n"))
  ctx$eval(gsub("(^|\n)import [^\n]*", "", gsub("(^|\n)export ", "\\1", src)))
  # Before the session: this browser's, else the default.
  expect_identical(ctx$get("getPref('ask_roles', 'ask')"), "ask")
  ctx$eval("setPref('ask_roles', 'never'); setPref('ask_roles', 'always');")
  ctx$eval("tick();")
  expect_identical(ctx$get("JSON.stringify(sent)"), '[{"key":"ask_roles","value":"always"}]')
  # The session brings the account's: they win; what only this browser has goes to the account once.
  ctx$eval("sent.length = 0; store.set('prefs', { download: { format: 'svg', dpi: 300 } });")
  ctx$eval("tick();")
  expect_identical(ctx$get("getPref('download').format"), "svg")
  expect_identical(ctx$get("JSON.stringify(sent)"), '[{"key":"ask_roles","value":"always"}]')
  expect_identical(ctx$get("JSON.parse(stored['atima.prefs']).download.format"), "svg")
})


test_that("the Preparation dialog offers atima's rank as auto, and the state goes back without it", {
  prep <- read_text(www("js", "preparation.js"))
  expect_match(prep, "autoR ? h('option', { value: '', selected: autoRank }, `auto: ${autoAs}`) : null,", fixed = TRUE)
  expect_match(prep, "h('option', { value: autoR ? '.otu' : '', selected: !autoRank && !prep.rank }, 'Features as uploaded'),", fixed = TRUE)
  expect_match(prep, "return { samples: samples(), ...(kept ? { rank: kept } : {}), ...(d ? { depth: d } : {}), ...(f ? { filter: f } : {}) };", fixed = TRUE)
  # A page with the rank fixed (diversity, Rarefaction): no rank row at all,
  # the project's own rank kept on "All pages".
  expect_match(prep, "const rank   = rankFixed ? null", fixed = TRUE)
  expect_match(prep, "rank ? h('div.prep-row', h('label', { for: rankId }, 'Sum to rank'), rank) : null,", fixed = TRUE)
  expect_no_match(prep, "disabled: true, title: rankWhy", fixed = TRUE)
  expect_no_match(prep, "rankWhy", fixed = TRUE)
  expect_match(prep, "const kept = rankFixed ? (((biom.stored || {}).preparation || {}).rank || '') : rank.value;", fixed = TRUE)
  ctx <- V8::v8()
  ctx$eval(gsub("(^|\n)export ", "\\1", sub("(?s)^.*?(export function stateToSend)", "\\1", read_text(www("js", "store.js")), perl = TRUE)))
  ctx$eval("const state = {}; const structuredClone = x => JSON.parse(JSON.stringify(x));")
  expect_identical(ctx$get("JSON.stringify(stateToSend({ state: { preparation: { rank: 'Genus', samples: {} } }, stored: {} }).preparation)"), '{"samples":{}}')
  expect_identical(ctx$get("stateToSend({ state: { preparation: { rank: 'Family' } }, stored: { preparation: { rank: 'Family' } } }).preparation.rank"), "Family")
  for (f in c("autosave.js", "preparation.js", "roles.js"))
    expect_match(read_text(www("js", f)), "stateToSend(", fixed = TRUE, info = f)
})


test_that("the account's initials are the first name's, then the last name's", {
  js <- local_js("initials.js")
  of <- function (name) js$call("initials", name)

  expect_identical(of("Daniel Smith"),         "DS")
  expect_identical(of("daniel patrick smith"), "DS")
  expect_identical(of("Daniel Smith, PhD"),    "DS")
  expect_identical(of("Daniel"),               "D")
  for (none in c("''", "' '", "null")) expect_identical(js$get(paste0("initials(", none, ")")), "?", info = none)
})


test_that("the sign-in forms say what the server asks for, and lead nowhere but to this site", {

  forms  <- read_text(www("js", "account.js"))
  signin <- read_text(www("js", "pages", "signin.js"))
  main   <- read_text(www("js", "main.js"))

  expect_match(forms, sprintf("export const PASSWORD_MIN = %i;", password_min), fixed = TRUE)

  # Every route of `R/accounts.R` the forms call exists.
  account <- read_text(www("js", "pages", "account.js"))
  called  <- unique(all_matches(paste(forms, signin, account), "/api/account/[a-z_]+"))
  expect_true(all(called %in% vapply(route_table(), function (r) r$path, "")))
  expect_true(all(paste0("/api/account/", c("sign_in", "register", "forgot", "link", "verify", "verify_email", "reset", "update", "password", "email", "details")) %in% called))

  # The pages that links in emails and AI apps open.
  for (page in c("signin", "verify", "reset", "account"))
    expect_match(main, sprintf("\\n  %s: +\\{ show:", page))

  # An address can be written by anyone: what follows #/signin/ only names a
  # request, and the way on is this server's own approval page.
  expect_match(signin, "const known = /^[A-Za-z0-9]{43}$/.test(request || '');", fixed = TRUE)
  expect_match(signin, "window.location.assign(known ? `/oauth/authorize?request=${request}` : '/')", fixed = TRUE)
  expect_length(all_matches(paste(forms, signin), "location\\.assign|location\\.href|location\\.replace"), 1L)
})


test_that("the home page presents one feature at a time, and needs no animation for it", {

  home <- read_text(www("js", "pages", "home.js"))
  css  <- read_text(www("css", "app.css"))
  anim <- read_text(www("js", "scroll-in.js"))

  # Every picture is shipped, with its narrow drawing when it has one, and
  # every picture that is shipped is used.
  used  <- all_matches(home, "image: '\\K[a-z]+(?=')")
  small <- all_matches(home, "image: '\\K[a-z]+(?=', size: \\[[0-9, ]+\\], small:)")
  expect_gte(length(used), 5L)
  expect_setequal(dir(www("img", "home")), paste0(c(used, paste0(small, "-small"), "cmmr-bcm"), ".png"))
  # They are small files.
  expect_lt(sum(file.size(www("img", "home", dir(www("img", "home"))))), 700e3)

  # The size each is said to have is half its pixels: drawn for screens
  # with two pixels to each of the page's, so that its text is as large as
  # when atima drew it.
  png_size <- function (name) {
    b <- as.integer(readBin(www("img", "home", paste0(name, ".png")), "raw", 24L))
    c(sum(b[17:20] * 256^(3:0)), sum(b[21:24] * 256^(3:0)))
  }
  for (name in used) {
    said <- as.numeric(strsplit(sub(sprintf("(?s).*image: '%s', size: \\[([0-9, ]+)\\].*", name), "\\1", home, perl = TRUE), ", ")[[1]])
    expect_equal(said[[1]] / said[[2]], png_size(name)[[1]] / png_size(name)[[2]], tolerance = 0.01, info = name)
  }

  # Every link to a page with a method chosen names a page, a step, its
  # selector and a method that the page offers.
  summary <- biom_summary(rbiom::hmp50)
  state   <- state_effective(state_parse(NULL), summary[['detected']])
  links   <- all_matches(home, "at\\('[a-z-]+'(, '[a-z0-9_]+', '[a-z]+', '[a-z0-9_]+')?")
  expect_gte(length(links), 15L)
  for (link in links) {
    says   <- gsub("'", "", strsplit(sub("^at\\(", "", link), ", ")[[1]])
    schema <- page_schema(says[[1]], summary, state)
    if (length(says) == 1) next
    steps  <- schema[['steps']]
    step   <- Find(function (x) identical(as.character(x[['name']]), says[[2]]), steps)
    expect_identical(as.character(step[['selector']]), says[[3]], info = link)
    param  <- Find(function (x) identical(as.character(x[['name']]), says[[3]]), step[['params']])
    expect_true(says[[4]] %in% vapply(param[['choices']], function (x) as.character(x[['id']]), ""), info = link)
  }

  # The pane scrolls, not the window, and a section never stays hidden: not
  # without the observer, for less motion, in print, when it does not
  # answer, or when the keyboard gets there first.
  expect_match(home, "const stop = scrollIn([...features, ...after]", fixed = TRUE)
  expect_match(home, "destroy() { down(); stop(); }", fixed = TRUE)
  expect_match(anim, "!('IntersectionObserver' in window) || window.matchMedia('(prefers-reduced-motion: reduce)').matches", fixed = TRUE)
  expect_match(anim, "timer = setTimeout(check, PATIENCE);", fixed = TRUE)
  expect_match(anim, "el.addEventListener('focusin'", fixed = TRUE)
  hiding <- sub("(?s).*@media screen and \\(prefers-reduced-motion: no-preference\\) \\{\n(.*?)\n\\}.*", "\\1", css, perl = TRUE)
  expect_match(hiding, ".scroll-in:not(.shown) > * { opacity: 0;", fixed = TRUE)
  expect_identical(length(all_matches(css, "\\.scroll-in:not")), length(all_matches(hiding, "\\.scroll-in:not")))

  # The stage: one feature at a time, in place, as the page scrolls. The
  # browser scrolls it: nothing takes the wheel, a finger or the keys.
  stage <- read_text(www("js", "stage.js"))
  expect_match(home, "startStage(stage, container, dots, shown.map(f => f.area), h)", fixed = TRUE)
  expect_no_match(stage, "addEventListener\\('(wheel|touch|key)|preventDefault")
  expect_match(stage, "root.addEventListener('scroll', onScroll, { passive: true });", fixed = TRUE)
  # Only where it fits, for someone who did not ask for less motion, with
  # the observers it needs; on paper, never.
  expect_match(stage, "let is = !still.matches && root.clientWidth >= MIN_WIDTH;", fixed = TRUE)
  expect_match(stage, "is = sections.every(s => s.offsetHeight <= high() - ROOM)", fixed = TRUE)
  expect_match(stage, "if (!('ResizeObserver' in window)) return () => {};", fixed = TRUE)
  staged <- sub("(?s).*\\n@media screen \\{\\n(  \\.staged > \\.stage-part \\{.*?)\\n\\}.*", "\\1", css, perl = TRUE)
  expect_match(staged, ".staged .stage-place { position: sticky;", fixed = TRUE)
  expect_identical(length(all_matches(css, "\\.staged[ .>]")), length(all_matches(staged, "\\.staged[ .>]")))

  # Which feature is shown: by where the stage is, and after a jump (the
  # browser's search brings what it found to the middle), the one that
  # came in on the side the page went.
  js <- local_js("stage.js")
  shown <- function (y, jump = 0) js$get(sprintf("shownAt(%s, 6, %s)", y, jump))
  expect_identical(vapply(c(-1, 0, 1, 1.05, 1.95, 9), shown, 0L), c(0L, 0L, 0L, 1L, 2L, 5L))
  for (i in 0:5) {
    expect_identical(shown(js$get(sprintf("placeOf(%i)", i))), i)
    for (d in c(-0.2, 0, 0.2)) {
      expect_identical(shown(i * 0.9 + d, 1), i)              # down to it
      expect_identical(shown((i + 1) * 0.9 + 0.3 + d, -1), i) # up to it
    }
  }
  # Page Down (7/8 of the window) never skips one.
  expect_true(all(diff(vapply((1:6) * 0.875, shown, 0L)) %in% 0:1))
})


test_that("a number that may also be a word has the words beside its box, and a slow step says so in its box and while it runs", {

  # `assoc_network()`'s threshold: a number, or "rmt" (named by the server's
  # `word_labels`), the box shown only while a number is chosen.
  controls <- read_text(www("js", "controls.js"))
  expect_match(controls, "if (p.max_n === 1 && wordsOf(p).length) return numberOrWord(p, value, emit, id, env);", fixed = TRUE)
  expect_match(controls, "const labels = p.word_labels || {};", fixed = TRUE)
  expect_match(controls, "if (isWord) return select;", fixed = TRUE)
  # Columns of which none means something other than none (`step(columns)`).
  expect_match(controls, "placeholder: p.none || 'None'", fixed = TRUE)

  analysis <- read_text(www("js", "pages", "analysis.js"))
  expect_match(analysis, "on && step.slow ? h('p.hint.step-slow', icon('clock'), ' ', step.slow) : null", fixed = TRUE)
  expect_match(analysis, "R.progress(schema.title || schema.label, status, (Date.now() - since) / 1000, slowNote())", fixed = TRUE)
})


test_that("a control left empty says which columns it takes, and the split which levels will have no result", {

  js <- local_js("schema.js")
  js$eval("const takes = { columns: ['Age', 'Arm', 'Subject'], left_out: [{ name: 'Kind', why: 'one value' }] };")
  expect_identical(js$get("takesText(takes)"), "Uses Age, Arm and Subject. Left out: Kind (one value).")
  # The last run of these settings knows every sample.
  expect_identical(js$get("takesText(takes, [{ name: 'Subject', why: 'names' }])"), "Uses Age and Arm. Left out: Subject (names); Kind (one value).")
  expect_identical(js$get("takesText(takes, [{ name: 'Arm', why: 'one value, in 1 of 5 levels' }])"),
                   "Uses Age, Arm and Subject. Left out: Arm (one value, in 1 of 5 levels); Kind (one value).")
  expect_identical(js$get("takesText({ columns: [], left_out: [] })"), "No column can be used.")
  expect_null(js$get("takesText(null)"))
  many <- js$get("takesText({ columns: Array.from({ length: 30 }, (_, i) => `c${i}`), left_out: Array.from({ length: 9 }, (_, i) => ({ name: `d${i}`, why: 'names' })) })")
  expect_match(many, "c10 and 19 more. Left out: d0, d1, d2, d3 and 5 more (names).", fixed = TRUE)
  # It comes with the control, of the settings it was said of.
  js$eval("const st1 = { name: 'fit', params: [{ name: 'formula', type: 'columns' }] }; const say = fresh => ({ params: { formula: { active: true, takes } }, fresh });")
  expect_length(js$get("stepControls(st1, {}, say(true))[0].p.takes.columns"), 3L)
  expect_true(js$get("stepControls(st1, {}, say(false))[0].p.takes === undefined"))

  js$eval("const notes = [{ boxes: ['Distance test'], main: true, levels: [{ name: 'Tongue', why: 'It has one sample, and at least 3 are needed.' }, { name: 'Skin', why: 'It has one sample, and at least 3 are needed.' }] }];")
  expect_identical(js$get("splitNotes(notes)"), "Will have no result: Tongue, Skin (it has one sample, and at least 3 are needed).")
  # What the run has said is not said again; what only another step cannot do, is.
  expect_length(js$get("splitNotes(notes, ['Tongue', 'Skin'])"), 0L)
  expect_length(js$get("splitNotes(notes, [], true)"), 0L)
  expect_match(js$get("splitNotes([{ ...notes[0], main: false }], ['Skin'], true)"), "^No Distance test result: Tongue \\(")
  expect_length(js$get("splitNotes(undefined)"), 0L)
})


test_that("choices in the result are offered wherever mieco says they are, and plain words by atima's names", {

  controls <- read_text(www("js", "controls.js"))
  expect_match(controls, "(p.choices_in || p.choices_not || p.choices_attr) && env.choices", fixed = TRUE)
  # Features too: those of the result, else those of the page's rank.
  features <- sub("(?s).*\n  features\\(p, env(.*?)\n  \\},\n.*", "\\1", controls, perl = TRUE)
  expect_match(features, "const listed = fromResult(p, env, value, emit, id);", fixed = TRUE)
  expect_match(controls, "const wordFor = (p, v) => (p.word_labels || {})[v] || String(v);", fixed = TRUE)
  expect_match(controls, "autoText(p, env) : wordFor(p, c)", fixed = TRUE)
})


test_that("a model of no columns is a choice beside the columns, and a setting that costs minutes says so while it does", {

  controls <- read_text(www("js", "controls.js"))
  # corncob's variability model (`step(columns = list(constant))`): choosing
  # none lets go of the columns, and a column of it.
  # So is a model given as a formula (by an app, or in an address).
  expect_match(controls, "const none1 = [typed, p.constant].filter(Boolean);", fixed = TRUE)
  expect_match(controls, "if (model !== undefined) return emit(model);", fixed = TRUE)
  expect_match(controls, "const of = v.filter(x => !none1.some(n => n.value === x));", fixed = TRUE)
  expect_match(controls, "const slow = active ? S.slowValue(p, value === UNSET ? S.defaultOf(p) : value) : null;", fixed = TRUE)

  # A cost is said of a value above the default (`control_fn_slow`).
  js <- local_js("schema.js")
  expect_identical(js$get("slowValue({ default: 0, slow: 'Slow.' }, 200)"), "Slow.")
  expect_null(js$get("slowValue({ default: 0, slow: 'Slow.' }, 0)"))
  expect_null(js$get("slowValue({ default: 0 }, 200)"))
  # A yes/no (`rademu()`'s score tests): while it is on.
  expect_identical(js$get("slowValue({ default: true, slow: 'Slow.' }, true)"), "Slow.")
  expect_null(js$get("slowValue({ default: true, slow: 'Slow.' }, false)"))

  # A plot's choice that differs from method to method: each method's own,
  # and another's value neither shown nor sent.
  js$eval("const both = { params: [{ name: 'model', type: 'choice', choices: ['abundance', 'prevalence', 'variability'], choices_by: { maaslin3: ['abundance', 'prevalence'], corncob: ['abundance', 'variability'] } }, { name: 'labels', type: 'integer' }] };")
  expect_identical(js$get("plotControls(both, {}, 'corncob')[0].p.choices"), c("abundance", "variability"))
  expect_identical(js$get("plotValuesOf(both, { model: 'variability', labels: 3 }, 'corncob')"), list(model = "variability", labels = 3L))
  expect_identical(js$get("plotValuesOf(both, { model: 'variability', labels: 3 }, 'maaslin3')"), list(labels = 3L))
  analysis <- read_text(www("js", "pages", "analysis.js"))
  expect_match(analysis, "S.slowValue(c.p, S.valueOf(c.p, values))", fixed = TRUE)
  # And so does the message of a run stopped at the time limit.
  expect_match(analysis, "change: err.status === 504 ? [splitNote(), slowNote()]", fixed = TRUE)
})
