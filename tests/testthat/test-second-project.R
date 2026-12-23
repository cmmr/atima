# Pages that borrow the table of a second project, matched by sample name
# (R/second-project.R): who may, which samples match, what is kept, and that
# the R code makes the same results from the two files.

gone <- "The second project is not available to you"


test_that("the pages say which steps take a second project, and whether they need one", {

  takes <- Filter(Negate(is.null), lapply(page_registry(), page_second))
  expect_identical(takes, list(
    `joint-ordination` = list(steps = "joint", required = TRUE),
    procrustes         = list(steps = "dist2", required = TRUE),
    variables          = list(steps = c("cross", "blocks", "coin"), required = FALSE) ))
  expect_identical(vapply(names(takes), function (p) page_def(p)$area, "", USE.NAMES = FALSE), c("beta", "beta", "associations"))

  # Only arguments of the function, as a table or as a pair of them.
  expect_error(step("rpca_joint", second = list(nope = "pair")))
  expect_error(step("rpca_joint", second = list(counts = "both")))

  # With one, a step has no columns to choose in its place; without, no
  # second table. Everything else of the page is as it was.
  def <- page_def("variables")
  expect_length(second_def(def, TRUE)$chain$cross$columns, 0L)
  expect_identical(second_def(def, TRUE)$chain$cross$hide, "y")
  expect_length(second_def(def, FALSE)$chain$cross$second, 0L)
  expect_identical(second_def(def, FALSE)$chain$cross$columns, def$chain$cross$columns)
  expect_identical(second_def(page_def("alpha"), TRUE), page_def("alpha"))
  expect_true(second_alone(page_def("procrustes")$chain$dist2))
  expect_false(second_alone(def$chain$cross))
  expect_false(second_alone(page_def("joint-ordination")$chain$joint))

  # A request's shape. What it names is not looked at here.
  expect_null(check_second(def, NULL))
  expect_identical(check_second(def, list(project = 12)), list(project = 12L))
  expect_error(check_second(page_def("alpha"), list(project = 12)), "no use for")
  for (bad in list(12, list(12), list(project = 1.5), list(project = 0), list(project = TRUE), list(project = "../x"), list(project = 1, more = 2), list(project = c(1, 2))))
    expect_error(check_second(def, bad), "second project")
})


test_that("Joint ordination: both tables in one ordination, and R code that reads both files", {

  s <- local_second()
  second_go(s, s$ada, s$gut)

  schema <- response_json(s$ada$post("/api/page/schema", list(page = "joint-ordination")))$page
  expect_null(schema$unmet)
  expect_identical(schema$second[c("steps", "required")], list(steps = list("joint"), required = TRUE))
  expect_match(schema$second$help, "letter for letter")
  params <- vapply(schema$steps[[1]]$params, `[[`, "", "name")
  expect_setequal(params, c("n_axes", "max_iters", "n_test_samples", "test_samples", "norm", "min_sample_count", "min_feature_count", "min_feature_frequency", "distances"))
  expect_no_match(paste(vapply(schema$steps[[1]]$params, `[[`, "", "tip"), collapse = " "), "NULL|TRUE|rpca\\(|dist object")
  expect_identical(vapply(schema$plots, `[[`, "", "type"), c("scatter", "rank", "curve"))
  expect_true(all(vapply(schema$plots, function (p) nzchar(p$describe), logical(1))))
  # mieco fits no arrows to a joint ordination, nor to a Procrustes fit, so
  # neither offers them; contours of a column it does.
  for (page in c("joint-ordination", "procrustes")) {
    offered <- vapply(response_json(s$ada$post("/api/page/schema", list(page = page)))$page$plots[[1]]$params, `[[`, "", "name")
    expect_true(all(c("groups", "contours") %in% offered), info = page)
    expect_false(any(c("arrows_rank", "arrows_norm", "biplot", "links") %in% offered), info = page)
    # The arrows to the other table's ordination, of a Procrustes fit alone.
    expect_identical("target" %in% offered, page == "procrustes", info = page)
  }

  # None chosen: what to choose, in the second project's box; no job, no visit.
  body <- second_run(s$ada, "joint-ordination")
  expect_identical(body$needs[[1]][c("step", "param", "box")], list(step = ".second", param = "project", box = "Second project"))
  expect_match(body$needs[[1]]$message, "^Choose the second project")
  expect_length(response_json(s$ada$post("/api/visits"))$visits, 0L)

  body <- second_run(s$ada, "joint-ordination", s$mets, list(steps = list(joint = list(distances = TRUE))))
  expect_null(body$needs)
  expect_identical(sub("^.*: ", "", vapply(body$tables, `[[`, "", "title")), c("scores", "axes", "loadings", "cv error", "distances"))
  expect_identical(body$tables[[1]]$n_rows, 47L)
  expect_match(body$code, "rpca_joint(list(`Ada's gut study` = biom, `Secret metabolites` = other)", fixed = TRUE)
  expect_match(body$code, "shared <- intersect(biom$samples, other$samples)", fixed = TRUE)
  expect_identical(lengths(regmatches(body$code, gregexpr("read_biom(", body$code, fixed = TRUE))), 2L)
  expect_match(body$methods$text, "the first is that of the project 'Ada's gut study', the second that of the project 'Secret metabolites'.", fixed = TRUE)
  expect_match(body$methods$text, "For the second table, the abundances were used as uploaded.", fixed = TRUE)
  expect_match(body$methods$text, "the 47 in both tables were used (of 49 in the first and 51 in the second)", fixed = TRUE)
  expect_true(any(grepl("^Cordazzo Vargas", body$methods$references)))
  expect_second_code(s, "joint-ordination", body)

  # Every way of drawing it.
  for (type in c("scatter", "rank", "curve")) {
    drawn <- second_run(s$ada, "joint-ordination", s$mets, list(plot = list(step = "joint", type = type)))
    expect_identical(drawn$plot$type, type)
    expect_match(drawn$code, sprintf("plot_%s(joint", type), fixed = TRUE)
  }

  # The test samples named by a column; then their number has no effect.
  split <- second_run(s$ada, "joint-ordination", s$mets, list(steps = list(joint = list(test_samples = "Split"))))
  expect_match(split$code, "test_samples = \"Split\"", fixed = TRUE)
  expect_second_code(s, "joint-ordination", split)
  resolved <- response_json(s$ada$post("/api/page/resolve", list(page = "joint-ordination", request = list(steps = list(joint = list(test_samples = "Split")), second = list(project = s$mets)))))
  expect_false(resolved$steps$joint$params$n_test_samples$active)
  expect_length(resolved$needs, 0L)

  # What mieco finds wrong only with the samples matched is a need too.
  many <- second_run(s$ada, "joint-ordination", s$mets, list(steps = list(joint = list(n_test_samples = 47))))
  expect_identical(many$needs[[1]][c("step", "param")], list(step = "joint", param = "n_test_samples"))
})


test_that("features of one name in both tables are told apart, in the result and in the code", {

  s <- local_second(mets = second_biom_file(names = c(rbiom::hmp50$otus[1:3], sprintf("M%02d", 4:20))))
  second_go(s, s$ada, s$gut)

  body  <- second_run(s$ada, "joint-ordination", s$mets)
  names <- r5_rows(body$tables[[3]])[[1]]
  # mieco adds each table's name, its project's title (`shared_names`).
  both  <- rbiom::hmp50$otus[1:3]
  expect_true(all(paste0(both, ":Secret metabolites") %in% names))
  expect_true(any(paste0(both, ":Ada's gut study") %in% names))
  expect_false(any(both %in% names))
  expect_identical(anyDuplicated(names), 0L)
  expect_match(body$code, "shared_names = \"suffix\"", fixed = TRUE)
  expect_second_code(s, "joint-ordination", body)
})


test_that("the Methods say how each table was prepared once, whatever the projects are called", {

  s <- local_second(mets_state = '{"confirmed":true,"preparation":{"filter":{"detection":2,"prevalence":0.5}}}')
  db_update(s$DB, "projects", s$mets, "TSec25", title = "Dr. A. Vol. 2. Metabolites")
  second_go(s, s$ada, s$gut)
  said <- function (page) second_run(s$ada, page, s$mets, list(preparation = list(rank = "Genus", filter = list(detection = 1, prevalence = 0.1))))$methods$text
  n    <- function (text, what) lengths(regmatches(text, gregexpr(what, text, fixed = TRUE)))

  # mieco's own sentences on it (each table's history) are not repeated.
  text <- said("joint-ordination")
  expect_identical(c(n(text, "rarefy("), n(text, "filter_features(")), c(1L, 2L))
  expect_match(text, "The tables \"Ada's gut study\" and \"Dr. A. Vol. 2. Metabolites\" were ordinated together by joint robust Aitchison PCA", fixed = TRUE)
  expect_no_match(text, "for the table", fixed = TRUE)
  expect_length(grep("Vol. 2.", split_sentences(text), fixed = TRUE), 2L)   # atima's sentence of the two projects, and mieco's
  text <- said("variables")
  expect_identical(c(n(text, "rarefy("), n(text, "count_rollup("), n(text, "filter_features(")), c(1L, 1L, 2L))
})


test_that("Taxa and variables takes a second project's table in place of the metadata", {

  s <- local_second()
  second_go(s, s$ada, s$gut)

  # The columns chosen before are not used, and not in the way.
  req  <- list(steps = list(cross = list(y = list("Age")), blocks = list(alpha = 0.25), coin = list(permutations = 99)))
  body <- second_run(s$ada, "variables", s$mets, req)
  expect_null(body$needs)
  expect_match(body$code, "cross_assoc(genera, data = biom, y = other)", fixed = TRUE)
  expect_match(body$code, "halla(genera, alpha = 0.25, data = biom, y = other)", fixed = TRUE)
  expect_match(body$code, "y_method = \"pca_scaled\"", fixed = TRUE)
  expect_no_match(body$code, "Age", fixed = TRUE)
  expect_true("M01" %in% r5_rows(body$tables[[1]])[["y"]])
  # The metabolites made to follow genera are found with them.
  members <- r5_rows(Find(function (t) grepl("members", t$title), body$tables))
  expect_true(any(as.matrix(members) %in% sprintf("M%02d", 1:5)))
  expect_second_code(s, "variables", body)

  # The metadata as before, without one.
  plain <- second_run(s$ada, "variables", NULL, list(steps = list(cross = list(y = list("Age")))))
  expect_null(plain$second)
  expect_no_match(plain$code, "other", fixed = TRUE)
  expect_match(second_run(s$ada, "variables")$needs[[1]]$message, "under 'Variables' in the Correlations box", fixed = TRUE)

  # What mieco says of the settings, with and without.
  resolve <- function (req) response_json(s$ada$post("/api/page/resolve", list(page = "variables", request = req)))
  expect_length(resolve(list(second = list(project = s$mets)))$needs, 0L)
  expect_identical(resolve(list())$needs[[1]]$param, "y")
})


test_that("Procrustes: the second project's ordination fitted to this one's, and its test", {

  s <- local_second()
  second_go(s, s$ada, s$gut)

  body <- second_run(s$ada, "procrustes", s$mets, list(steps = list(dist2 = list(metric = "euclidean"), test = list(permutations = 99))))
  expect_match(body$code, "dist2 <- euclidean(other", fixed = TRUE)
  expect_match(body$code, "fit   <- procrustes(dist2, target = dist)", fixed = TRUE)
  expect_match(body$code, "test  <- procrustes_test(dist2, permutations = 99, target = dist)", fixed = TRUE)
  expect_identical(vapply(body$tables, `[[`, "", "step"), c("fit", "test"))
  expect_second_code(s, "procrustes", body)
  for (type in c("scatter", "null"))
    expect_identical(second_run(s$ada, "procrustes", s$mets, list(plot = list(step = "test", type = type)))$plot, list(step = "test", type = type))

  # The test's scatter plot is an ordination's: colored by the groups, with
  # hulls, and without the arrows if the user says so.
  drawn <- second_run(s$ada, "procrustes", s$mets, list(plot = list(step = "test", type = "scatter", args = list(target = FALSE, hulls = TRUE))))
  for (said in c("groups = \"Body Site\"", "target = FALSE", "hulls = TRUE", "data = biom")) expect_match(drawn$code, said, fixed = TRUE)

  # The two tables' distances are two results, though the settings are the
  # same: with one key for both, the fit would be perfect.
  same <- second_run(s$ada, "procrustes", s$mets)
  expect_lt(r5_rows(same$tables[[2]])$statistic, 0.99)

  # UniFrac of a table with no tree: a need of that table's box.
  tree <- second_run(s$ada, "procrustes", s$mets, list(steps = list(dist2 = list(metric = "unweighted_unifrac"))))
  expect_identical(tree$needs[[1]]$box, "Distances: second project")
})


test_that("each table is prepared by its own project's settings", {

  # A second table of counts, some of whose samples are left out by its own
  # preparation, summed to a rank of its own and filtered.
  s <- local_second()
  second_go(s, s$ada, s$gut)
  set <- function (project, state) db_update(s$DB, "projects", project, "TSec5", state = state)
  hmp <- db_query(s$DB, "SELECT bf_id FROM projects WHERE project_id = ?", "TSec6", list(s$hmp50))
  db_update(s$DB, "projects", s$mets, "TSec7", bf_id = hmp)

  # Nobody chose a depth: not rarefied, though its own pages are. The rank
  # atima chose is used.
  body <- second_run(s$ada, "variables", s$mets)
  expect_match(tail(unlist(body$second$facts), 1), "'Secret metabolites': Genus (auto)", fixed = TRUE)
  expect_match(tail(unlist(body$second$facts), 1), "counts as is", fixed = TRUE)
  expect_match(body$code, "other_genera <- count_rollup(other, \"Genus\")", fixed = TRUE)
  expect_identical(lengths(regmatches(body$code, gregexpr("rarefy", body$code))), 1L)
  expect_match(body$methods$text, "For the second table, the counts were not rarefied.", fixed = TRUE)
  expect_second_code(s, "variables", body)

  # A depth somebody chose, a rank, a filter and a choice of samples.
  set(s$mets, '{"confirmed":true,"data_type":"counts","preparation":{"samples":{"Sex":["Female"]},"rank":"Phylum","depth":{"route":"rarefy","depth":1000,"seed":3,"chosen":true},"filter":{"detection":0,"prevalence":0.2}}}')
  body <- second_run(s$ada, "variables", s$mets)
  for (line in c("other <- rbiom::subset_samples(other, keep = list(Sex = \"Female\"))", "other <- rbiom::rarefy(other, depth = 1000, seed = 3)",
                 "other_phyla <- count_rollup(other, \"Phylum\")", "other_phyla <- filter_features(other_phyla, prevalence = 0.2)"))
    expect_match(body$code, line, fixed = TRUE)
  expect_match(paste(unlist(body$second$facts), collapse = "\n"), "but its preparation leaves them out", fixed = TRUE)
  # The first project's own are as they were.
  expect_match(body$code, "biom <- rbiom::rarefy(biom, depth = 1183)", fixed = TRUE)
  expect_second_code(s, "variables", body)

  # Both filtered, both of the features as uploaded, on a page about them.
  set(s$mets, '{"confirmed":true,"preparation":{"rank":".otu","filter":{"detection":0,"prevalence":0.1}}}')
  body <- second_run(s$ada, "procrustes", s$mets, list(preparation = list(filter = list(prevalence = 0.05)), steps = list(dist2 = list(metric = "unweighted_unifrac"))))
  expect_match(body$code, "other <- rbiom::subset_taxa(other, .otu %in% other_keep)", fixed = TRUE)
  expect_match(body$code, "biom <- rbiom::subset_taxa(biom, .otu %in% keep)", fixed = TRUE)
  expect_second_code(s, "procrustes", body)

  # Settings of the second project that leave it nothing: said of that project.
  set(s$mets, '{"confirmed":true,"preparation":{"filter":{"detection":100000,"prevalence":"all"}}}')
  body <- second_run(s$ada, "variables", s$mets)
  expect_identical(body$needs[[1]]$step, ".second")
  expect_match(body$needs[[1]]$message, "The table of 'Secret metabolites' cannot be prepared by its own settings: The filter keeps no taxa.", fixed = TRUE)

  # Unsaved changes in someone's tab on the second project are not used.
  set(s$mets, "{}")
  other <- test_browser(s$app, s$ada$session$auth_token)
  second_go(s, other, s$mets)
  expect_identical(other$post("/api/project/state", list(state = list(confirmed = TRUE, preparation = list(rank = "Phylum"))))$status, 200L)
  expect_match(second_run(s$ada, "variables", s$mets)$code, "count_rollup(other, \"Genus\")", fixed = TRUE)
})


test_that("samples match by their exact names; too few is said where the figure would be", {

  s <- local_second()
  second_go(s, s$ada, s$gut)

  facts <- unlist(second_run(s$ada, "joint-ordination", s$mets)$second$facts)
  expect_identical(facts[1:3], c(
    "47 samples match by name",
    "2 only in this project, left out: HMP01, HMP02",
    "4 only in 'Secret metabolites', left out: HMP36, X01, X02, X03 (1 is in this project too, but its preparation leaves it out)" ))

  # None: another study altogether.
  body <- second_run(s$ada, "joint-ordination", s$gems)
  expect_identical(body$needs[[1]][c("step", "param")], list(step = ".second", param = "project"))
  expect_match(body$needs[[1]]$message, "^No sample of this project is also in '")
  expect_match(body$needs[[1]]$message, "HMP01, HMP02, HMP03, HMP04, HMP05 and 44 more", fixed = TRUE)
  expect_match(body$needs[[1]]$message, "Choose another project, or upload its table again", fixed = TRUE)

  # Capital letters and spaces count, and the message says they are why.
  lower <- stored_project(s$REQ, second_biom_file(rename = tolower), "Lower case", grants = stats::setNames(list("view"), s$ada_id))
  body  <- second_run(s$ada, "joint-ordination", lower)
  expect_match(body$needs[[1]]$message, "47 more would match if capital letters and spaces were ignored", fixed = TRUE)
  some  <- stored_project(s$REQ, second_biom_file(rename = function (x) ifelse(x %in% c("HMP05", "HMP06"), sub("HMP", "HMP ", x), x)), "Spaces", grants = stats::setNames(list("view"), s$ada_id))
  body  <- second_run(s$ada, "joint-ordination", some)
  expect_identical(body$second$n_shared, 45L)
  expect_true("2 more would match if capital letters and spaces were ignored: make the names the same in both projects" %in% unlist(body$second$facts))

  # Two of them match: still too few.
  two  <- stored_project(s$REQ, second_biom_file(rename = function (x) ifelse(x %in% c("HMP05", "HMP06"), x, paste0("Z", x))), "Two", grants = stats::setNames(list("view"), s$ada_id))
  body <- second_run(s$ada, "joint-ordination", two)
  expect_match(body$needs[[1]]$message, "Only 2 samples of this project are also in 'Two', and at least 3 are needed", fixed = TRUE)

  # One name twice in a file is refused when it is uploaded, so a project
  # never has it, and a name matches one sample.
  dup <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c("#OTU ID\tS1\tS1\tS2", "a\t1\t2\t3", "b\t3\t4\t5"), dup)
  form <- multipart_body(list(biom_file = list(filename = "dup.tsv", value = read_file_raw(dup))))
  resp <- handle_request(fake_request("POST", "/api/project/upload", form$body, s$ada$session, content_type = form$content_type), s$app)
  expect_identical(resp$status, 400L)
  expect_match(resp$body, "Duplicated", ignore.case = TRUE)
})


test_that("only someone who can open the second project can borrow it, asked every time", {

  s <- local_second()
  hmp <- s$hmp50
  for (b in list(s$ada, s$bob, s$guest)) second_go(s, b, hmp)
  try_one <- function (b, project, page = "joint-ordination") {
    resp <- b$post("/api/page/run", list(page = page, request = list(second = list(project = project))))
    expect_identical(resp$status, 200L)
    resp
  }
  refused <- function (resp) {
    body <- response_json(resp)
    expect_named(body, c("needs", "preparation", "preparation_short"))
    expect_match(body$needs[[1]]$message, gone, fixed = TRUE)
    expect_no_match(resp$body, "Secret|metabolites|M01", ignore.case = TRUE)
    resp$body
  }

  # The owner can; somebody it is not shared with and a guest cannot, and
  # are told the same of it as of a project that does not exist.
  expect_null(response_json(try_one(s$ada, s$mets))$needs)
  nobody <- refused(try_one(s$bob, 999999L))
  expect_identical(refused(try_one(s$bob, s$mets)), nobody)
  expect_identical(refused(try_one(s$guest, s$mets)), nobody)
  # Its private key opens nothing here either; nor is it echoed.
  key <- db_query(s$DB, "SELECT access_key FROM projects WHERE project_id = ?", "TSec8", list(s$mets))
  expect_identical(refused(try_one(s$bob, key)), nobody)
  expect_null(db_query(s$DB, "SELECT permission_id FROM permissions WHERE user_id = ? AND project_id = ?", "TSec9", list(s$bob_id, s$mets)))

  # The same for a download, the settings' check and keeping the result.
  args <- list(page = "joint-ordination", request = list(second = list(project = s$mets)))
  refused(s$bob$post("/api/page/download", c(args, what = "zip")))
  resolved <- response_json(s$bob$post("/api/page/resolve", args))
  expect_match(resolved$needs[[1]]$message, gone, fixed = TRUE)
  expect_identical(s$bob$post("/api/report/keep", args)$status, 400L)

  # Shared: he can. Not any more: he cannot, though the result is cached
  # and was his a moment ago.
  update_permissions(s$DB, s$bob_id, s$mets, "view", s$ada_id)
  expect_null(response_json(try_one(s$bob, s$mets))$needs)
  update_permissions(s$DB, s$bob_id, s$mets, "none")
  expect_identical(refused(try_one(s$bob, s$mets)), nobody)

  # Public: anyone can, a guest too; and not when it is made private again.
  expect_match(response_json(try_one(s$guest, s$gems))$needs[[1]]$message, "No sample of this project", fixed = TRUE)
  db_update(s$DB, "projects", s$mets, "TSec10", public_key = "mets2")
  body <- response_json(try_one(s$guest, s$mets))
  expect_null(body$needs)
  # The R code reads it by its public key; its private key is not shown.
  expect_match(body$code, "/mets2/full.hdf5", fixed = TRUE)
  expect_no_match(body$code, key, fixed = TRUE)
  db_query(s$DB, "UPDATE projects SET public_key = NULL WHERE project_id = ?", "TSec11", list(s$mets))
  expect_identical(refused(try_one(s$guest, s$mets)), nobody)

  # Deleted: gone for its owner as well.
  db_query(s$DB, "UPDATE projects SET deleted_utc = CURRENT_TIMESTAMP WHERE project_id = ?", "TSec12", list(s$mets))
  expect_identical(refused(try_one(s$ada, s$mets)), nobody)

  # Itself is no second project.
  expect_match(response_json(try_one(s$ada, hmp))$needs[[1]]$message, "The second project is this project", fixed = TRUE)
})


test_that("access that ends while the job runs gives nothing out", {

  s <- local_second()
  second_go(s, s$bob, s$hmp50)
  update_permissions(s$DB, s$bob_id, s$mets, "view", s$ada_id)
  args <- list(page = "joint-ordination", request = list(second = list(project = s$mets)))
  second_run(s$bob, "joint-ordination", s$mets)
  s$bob$post("/api/report/keep", args)

  # The job's own function runs, and then Ada takes the access back.
  revoking <- function (fn) { force(fn); function (...) { out <- fn(...); db_query(s$DB, "DELETE FROM permissions WHERE user_id = ? AND project_id = ?", "TSec23", list(s$bob_id, s$mets)); out } }
  again    <- function () update_permissions(s$DB, s$bob_id, s$mets, "view", s$ada_id)
  local_mocked_bindings(
    work_page          = revoking(work_page),
    work_page_download = revoking(work_page_download),
    work_report        = revoking(work_report) )

  resp <- s$bob$post("/api/page/run", args)
  expect_match(response_json(resp)$needs[[1]]$message, gone, fixed = TRUE)
  expect_no_match(resp$body, "Secret|M01")
  again()
  resp <- s$bob$post("/api/report/view")
  expect_identical(resp$status, 403L)
  # Nor does a job that fails say why, in words that could name what is in
  # the table.
  local_mocked_bindings(work_page = function (...) { revoking(function (...) NULL)(); stop_user("Feature 'M01' of Secret metabolites is odd.") },
                        work_page_download = function (...) { revoking(function (...) NULL)(); stop_user("Feature 'M01' of Secret metabolites is odd.") })
  for (path in c("/api/page/run", "/api/page/download")) {
    again()
    resp <- s$bob$post(path, c(args, if (path == "/api/page/download") list(what = "tables")))
    expect_identical(resp$status, 403L, info = path)
    expect_no_match(resp$body, "Secret|M01", info = path)
  }
  again()
  resp <- s$bob$post("/api/report/view")
  expect_identical(resp$status, 403L)
  expect_match(resp$body, "ended while it was being made", fixed = TRUE)
  expect_no_match(resp$body, "Secret|M01")
})


test_that("a kept result is shown only to a reader who can open the second project too", {

  s <- local_second()
  second_go(s, s$ada, s$gut)
  update_permissions(s$DB, s$bob_id, s$gut, "view", s$ada_id)

  # Ada keeps two results, one of which borrows; and one run fails.
  args <- list(page = "joint-ordination", request = list(second = list(project = s$mets)))
  run  <- second_run(s$ada, "joint-ordination", s$mets)
  kept <- response_json(s$ada$post("/api/report/keep", c(args, visit_id = run$visit_id)))
  expect_identical(second_run(s$ada, "joint-ordination", s$mets)$kept, kept$item_id)
  # Another second project is another result.
  other <- stored_project(s$REQ, second_biom_file(names = sprintf("N%02d", 1:9)), "Another", grants = stats::setNames(list("edit"), s$ada_id))
  expect_null(second_run(s$ada, "joint-ordination", other)$kept)
  s$ada$post("/api/report/keep", list(page = "distances", request = json_empty()))
  local({
    local_mocked_bindings(prepare_pair = function (...) stop_user("Feature 'M01' of Secret metabolites is odd."))
    expect_identical(s$ada$post("/api/page/run", list(page = "procrustes", request = list(second = list(project = s$mets))))$status, 400L)
  })
  expect_identical(s$ada$post("/api/project/save", list(title = "Ada's gut study", description = ""))$status, 200L)

  # Nothing that is stored with the project names the second one but its number.
  key <- db_query(s$DB, "SELECT access_key FROM projects WHERE project_id = ?", "TSec13", list(s$mets))
  for (table in c("page_visits", "report_items")) {
    rows <- db_query(s$DB, sprintf("SELECT * FROM %s", table), "TSec14", simplify = FALSE)
    said <- paste(unlist(lapply(rows, as.character)), collapse = " ")
    expect_no_match(said, paste0("Secret|M01|", key))
  }

  # Ada's Report has both, and its script makes both.
  view <- response_json(s$ada$post("/api/report/view"))
  expect_null(view$items[[1]]$error)
  expect_match(view$methods$text, "Secret metabolites", fixed = TRUE)
  env <- second_eval(s, view$code)
  expect_true(all(c("joint", "dist") %in% names(env)))
  zip <- response_json(s$ada$post("/api/report/download", list(format = "zip")))
  expect_match(zip$filename, "zip$")

  # Bob, who can see the project, sees that there is a result he cannot have,
  # and nothing of what is in it.
  second_go(s, s$bob, s$gut)
  for (path in c("/api/report/list", "/api/report/view", "/api/visits")) {
    resp <- s$bob$post(path)
    expect_identical(resp$status, 200L, info = path)
    expect_no_match(resp$body, paste0("Secret|M01|", key), info = path)
  }
  view <- response_json(s$bob$post("/api/report/view"))
  expect_match(view$items[[1]]$error, "a second project that is not available to you", fixed = TRUE)
  expect_null(view$items[[1]]$image_url)
  expect_null(view$items[[2]]$error)
  expect_match(view$code, "# 1. Joint ordination: could not be made again (it uses the table of a second project", fixed = TRUE)
  # The other result's code still stands on its own.
  expect_true(startsWith(view$code, "library(mieco)"))
  expect_true("dist" %in% names(second_eval(s, view$code)))
  list <- response_json(s$bob$post("/api/report/list"))
  expect_match(list$items[[1]]$data_changed, "not available to you", fixed = TRUE)
  expect_match(list$items[[1]]$summary, "^With the table of a second project; ")
  html <- response_json(s$bob$post("/api/report/download", list(format = "html")))
  file <- file.path(s$REQ$CONFIG$temp_dir, sub("^/tmp/", "", html$download_url))
  expect_no_match(paste(readLines(file, warn = FALSE), collapse = "\n"), "Secret|M01")

  # A copy he saves of the project has the reference and no more.
  expect_identical(s$bob$post("/api/project/save_as", list(title = "Bob's copy", description = ""))$status, 200L)
  expect_match(response_json(s$bob$post("/api/report/view"))$items[[1]]$error, "not available to you", fixed = TRUE)

  # Once Ada shares the second project with him, he has the result.
  update_permissions(s$DB, s$bob_id, s$mets, "view", s$ada_id)
  expect_null(response_json(s$bob$post("/api/report/view"))$items[[1]]$error)
})


test_that("a change of either project makes the result again", {

  s <- local_second()
  second_go(s, s$ada, s$gut)
  run  <- function () second_run(s$ada, "joint-ordination", s$mets)
  rows <- function (b) r5_rows(b$tables[[1]])
  one  <- run()
  s$ada$post("/api/report/keep", list(page = "joint-ordination", request = list(second = list(project = s$mets))))
  noted <- function () response_json(s$ada$post("/api/report/list"))$items[[1]]$data_changed
  expect_null(noted())

  # Nothing changed: the cached steps are used.
  local({
    local_mocked_bindings(prepare_rows = function (...) stop("prepared again"))
    expect_identical(rows(run()), rows(one))
  })

  # The second project's settings.
  db_update(s$DB, "projects", s$mets, "TSec15", state = '{"confirmed":true,"preparation":{"filter":{"detection":2,"prevalence":0.9}}}')
  two <- run()
  expect_false(isTRUE(all.equal(rows(two), rows(one))))
  expect_match(noted(), "Made again from the two projects' current data", fixed = TRUE)
  expect_match(response_json(s$ada$post("/api/report/view"))$items[[1]]$data_changed, "the two projects' current data", fixed = TRUE)

  # Its file.
  db_update(s$DB, "projects", s$mets, "TSec16", state = "{}")
  expect_identical(rows(run()), rows(one))
  expect_null(noted())
  ctx   <- worker_ctx(s$REQ$CONFIG)
  fresh <- work_import(ctx, second_biom_file(names = sprintf("N%02d", 1:20)), "n.biom")
  db_update(s$DB, "projects", s$mets, "TSec17", bf_id = register_biom_file(s$DB, fresh$file))
  three <- run()
  expect_true("N01" %in% r5_rows(three$tables[[3]])[[1]])
  expect_match(noted(), "two projects", fixed = TRUE)

  # Its title, which names the table.
  db_update(s$DB, "projects", s$mets, "TSec18", title = "Renamed")
  expect_match(run()$code, "Renamed = other", fixed = TRUE)

  # And this project's.
  expect_identical(s$ada$post("/api/project/state", list(state = list(confirmed = TRUE, preparation = list(depth = list(route = "as_is")))))$status, 200L)
  expect_false(isTRUE(all.equal(rows(run()), rows(three))))
})


test_that("the checks are the same when the server does not know the project's summary yet", {

  s <- local_second()
  second_go(s, s$bob, s$hmp50)
  forget <- function () rm(list = ls(s$REQ$MEMO), envir = s$REQ$MEMO)
  forget()
  expect_match(second_run(s$bob, "joint-ordination", s$mets)$needs[[1]]$message, gone, fixed = TRUE)
  forget()
  expect_match(second_run(s$bob, "joint-ordination")$needs[[1]]$message, "^Choose the second project")
  update_permissions(s$DB, s$bob_id, s$mets, "view", s$ada_id)
  forget()
  body <- second_run(s$bob, "joint-ordination", s$mets)
  expect_identical(body$second$n_shared, 47L)
  expect_match(response_json(s$bob$post("/api/visits"))$visits[[1]]$summary, "^With the table of a second project")

  # A job that names a second project and was given none is not run.
  ctx  <- worker_ctx(s$REQ$CONFIG)
  file <- file.path(s$REQ$CONFIG$data_dir, "files", basename(second_file(s, "http://localhost:8080/hmp50/full.hdf5")))
  out  <- work_page(ctx, file, withr::local_tempdir(), "joint-ordination", list(second = list(project = s$mets)), list(), list(), checked = FALSE)
  expect_match(out$needs[[1]]$message, gone, fixed = TRUE)
})


test_that("the tools take a second project by its key, with the same checks", {

  mcp   <- local_mcp()
  owner <- local_owner(mcp$DB)
  mine  <- stored_project(mcp$REQ, second_biom_file(), "Metabolites", grants = stats::setNames(list("edit"), owner))
  not   <- stored_project(mcp$REQ, second_biom_file(names = sprintf("N%02d", 1:20)), "Hidden table")
  key   <- function (id) db_query(mcp$DB, "SELECT access_key FROM projects WHERE project_id = ?", "TSec19", list(id))
  run   <- function (page, second = NULL, ...) mcp$call("run_page", list(project = "hmp50", page = page, request = c(list(...), if (!is.null(second)) list(second = list(project = second)))))

  # What a page takes, and how to say it.
  page <- mcp$call("describe_page", list(project = "hmp50", page = "variables"))$structuredContent$page
  expect_identical(page$second$steps, list("cross", "blocks", "coin"))
  expect_false(page$second$required)
  expect_null(mcp$call("describe_page", list(project = "hmp50", page = "alpha"))$structuredContent$page$second)
  request <- mcp_tool_table()$run_page$args$request$json
  expect_true("second" %in% names(request$properties))
  expect_match(request$description, "whose saved table is analysed with this one's", fixed = TRUE)

  out <- run("joint-ordination", key(mine))$structuredContent
  expect_identical(out$second[c("project", "title", "n_shared")], list(project = key(mine), title = "Metabolites", n_shared = 47L))
  expect_match(out$code, "rpca_joint(list(", fixed = TRUE)

  # One the caller cannot open, and one that does not exist: the same words.
  hidden <- run("joint-ordination", key(not))
  expect_match(hidden$structuredContent$needs[[1]]$message, gone, fixed = TRUE)
  expect_no_match(to_json(hidden), paste0("Hidden table|N01|", key(not)))
  expect_identical(hidden$structuredContent$needs, run("joint-ordination", "NoSuchProjectKey1234")$structuredContent$needs)
  expect_match(run("joint-ordination")$structuredContent$needs[[1]]$message, "^Choose the second project")
  # So is a download, and it cannot be kept.
  args <- list(project = "hmp50", page = "joint-ordination", request = list(second = list(project = key(not))))
  expect_match(mcp$call("download_page", c(args, what = "tables"))$structuredContent$needs[[1]]$message, gone, fixed = TRUE)
  expect_true(mcp$call("keep_result", args)$isError)

  # What is kept has the project's number, not its key.
  args$request$second$project <- key(mine)
  expect_false(isTRUE(mcp$call("keep_result", args)$isError))
  row <- db_query(mcp$DB, "SELECT request FROM report_items", "TSec20")
  expect_identical(jsonlite::fromJSON(row)$second$project, mine)
  expect_no_match(row, key(mine), fixed = TRUE)
  expect_match(mcp$call("download_report", list(project = "hmp50", format = "html"))$structuredContent$download_url, "html$")
})


test_that("an app that has not signed in can borrow public projects only", {

  s    <- local_second()
  key  <- db_query(s$DB, "SELECT access_key FROM projects WHERE project_id = ?", "TSec21", list(s$mets))
  call <- function (second) {
    resp <- handle_request(mcp_as(NULL, "tools/call", list(name = "run_page", arguments = list(
      project = "hmp50", page = "joint-ordination", request = list(second = list(project = second))))), s$app)
    if (promises::is.promise(resp)) resp <- await(resp)$value
    response_json(resp)$result$structuredContent
  }
  expect_match(call(key)$needs[[1]]$message, gone, fixed = TRUE)
  expect_match(call("gems")$needs[[1]]$message, "No sample of this project", fixed = TRUE)
  db_update(s$DB, "projects", s$mets, "TSec22", public_key = "mets2")
  out <- call("mets2")
  expect_null(out$needs)
  expect_identical(out$second$project, "mets2")
})


test_that("the browser sends the second project by its number, and no columns in its place", {

  skip_if_not_installed("V8")
  js <- V8::v8()
  for (file in c("schema.js", "address.js"))
    js$eval(gsub("(^|\n)export ", "\\1", paste(readLines(system.file("www", "js", file, package = "atima"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")))

  s <- local_second()
  second_go(s, s$ada, s$gut)
  schema_js <- function (name, page) js$eval(sprintf("const %s = (%s).page;", name, s$ada$post("/api/page/schema", list(page = page))$body))
  schema_js("vars", "variables")
  schema_js("joint", "joint-ordination")
  schema_js("alpha", "alpha")

  js$eval("const values = { cross: { y: ['Age'], method: 'pearson' }, coin: { y: ['BMI'] } };")
  js$eval(sprintf("const one = request(vars, { values, on: { coin: true }, second: { project: %i } });", s$mets))
  expect_identical(js$get("one.second.project"), s$mets)
  expect_identical(js$get("JSON.stringify(one.steps.cross)"), '{"method":"pearson"}')
  expect_identical(js$get("JSON.stringify(one.steps.coin)"), "{}")
  # The server takes it as it is.
  resp <- s$ada$post("/api/page/run", list(page = "variables", request = js$get("one", simplifyVector = FALSE)))
  expect_identical(response_json(resp)$second$n_shared, 47L)
  # Without one, the columns; and a page that takes none sends none.
  expect_identical(js$get("JSON.stringify(request(vars, { values }).steps.cross.y)"), '["Age"]')
  expect_identical(js$get("typeof request(vars, { values }).second"), "undefined")
  expect_identical(js$get("typeof request(alpha, { second: { project: 3 } }).second"), "undefined")
  expect_null(js$get("prune(alpha, { second: { project: 3 } }, {}).second"))
  expect_true(js$get("borrows(joint, {}) && !borrows(vars, {}) && !borrows(alpha, { second: { project: 3 } })"))

  # The projects to choose from: each once, the user's own first, not the
  # open one, by either of its places in the tree.
  data <- s$ada$open()
  js$eval(paste0("const tree = ", to_json(data$tree), ";"))
  second_go(s, s$ada, s$gut)
  listed <- js$get(sprintf("otherProjects(tree, %s).map(p => p.title)", jsonlite::toJSON(
    paste0("P", db_query(s$DB, "SELECT permission_id FROM permissions WHERE user_id = ? AND project_id = ?", "TSec24", list(s$ada_id, s$gut))), auto_unbox = TRUE)))
  expect_identical(listed[[1]], "Secret metabolites")
  expect_length(listed, 3L)
  expect_false("Ada's gut study" %in% listed)

  # The address keeps its number, and drops what is none.
  expect_identical(js$get("JSON.stringify(cleanState(decodeState(encodeState({ b: 12 }))).second)"), '{"project":12}')
  for (bad in c("'x'", "-1", "1.5", "{}", "null")) expect_null(js$get(sprintf("cleanState({ b: %s }).second", bad)))
  expect_identical(js$get("JSON.stringify(storedState(cleanState({ b: 12 })))"), '{"v":{},"o":{},"p":null,"q":{},"r":null,"b":12}')
  expect_identical(js$get("JSON.stringify(storedState(cleanState({})))"), '{"v":{},"o":{},"p":null,"q":{},"r":null}')
})
