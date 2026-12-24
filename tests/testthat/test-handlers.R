# The compute handlers end to end, with real example data: the main-process
# part, the worker function and the finish step. Jobs run in the test
# process here; test-async.R runs the same routes through worker processes.
# The analysis pages have tests of their own (test-page-run.R).

# The draft's stored file, and that file as atima reads it, from the file
# and not the cache.
draft_file <- function (s) db_query(s$DB, "SELECT drafts.bf_id FROM sessions JOIN drafts USING (draft_id) WHERE session_key = ?", "T1", list(s$session$session_key))
read_stored <- function (path) {
  biom <- withCallingHandlers(rbiom::as_rbiom(path), warning = function (w) {
    if (grepl("native encoding|translated to UTF-8", conditionMessage(w))) invokeRestart("muffleWarning") })
  read_levels(biom, path)
}
levels_of <- function (BIOM, name) unlist(Filter(function (f) f$name == name, BIOM$fields)[[1]]$levels)
colors_of <- function (BIOM, name) unlist(Filter(function (f) f$name == name, BIOM$fields)[[1]]$colors)
hdf5_magic <- as.raw(c(0x89, 0x48, 0x44, 0x46))


test_that("the main process never loads a BIOM file, or calls rbiom or mieco to compute", {

  # Every rbiom function atima imports, and every mieco function but the
  # two that describe and check arguments, is used only by code that runs
  # in a worker. Replace them all in the main-process code path and serve
  # requests: nothing may reach them outside worker_run().
  s <- local_open_project()

  in_worker <- FALSE
  real_run  <- worker_run
  real_call <- mieco_call
  forbidden <- function (pkg, name) function (...) {
    if (!in_worker) stop("the main process called ", pkg, "::", name, "()")
    get(name, envir = asNamespace(pkg))(...)
  }

  local_mocked_bindings(
    worker_run   = function (...) { in_worker <<- TRUE; on.exit(in_worker <<- FALSE); real_run(...) },
    as_rbiom     = forbidden("rbiom", "as_rbiom"),
    write_biom   = forbidden("rbiom", "write_biom"),
    write_xlsx   = forbidden("rbiom", "write_xlsx"),
    write_tree   = forbidden("rbiom", "write_tree"),
    write_mothur = forbidden("rbiom", "write_mothur"),
    write_qiime2 = forbidden("rbiom", "write_qiime2"),
    mieco_call   = function (fn, ...) { if (!in_worker) stop("the main process called mieco::", fn, "()"); real_call(fn, ...) },
    methods_text = forbidden("mieco", "methods_text") )

  expect_identical(s$post("/api/project/state", list(state = list(confirmed = TRUE, preparation = list(rank = "Phylum"))))$status, 200L)
  expect_identical(s$post("/api/page/schema", list(page = "ordination"))$status, 200L)
  expect_identical(s$post("/api/page/run", list(page = "ordination", request = list(steps = list(dist = list(metric = "jaccard")))))$status, 200L)
  expect_identical(s$post("/api/project/export", list(what = "metadata"))$status, 200L)
  expect_identical(s$post("/api/metadata/table")$status, 200L)
  expect_identical(handle_request(fake_request("GET", "/hmp50/full.json"), s$app)$status, 200L)
})


test_that("a project summary is computed once and then served from memory", {

  s <- local_open_project()

  expect_identical(s$BIOM$detected$depth, 1183L)
  expect_true(s$BIOM$tree)
  expect_identical(field_names(s$BIOM), c(".sample", "Age", "BMI", "Body Site", "Sex"))
  expect_identical(s$BIOM$fields[[5]][1:3], list(name = "Sex", class = "categorical", levels = list("Female", "Male")))
  expect_identical(s$BIOM$fields[[2]][1:4], list(name = "Age", class = "numeric", min = 21L, max = 40L))
  # The samples of each level, and those without a value, which mieco's
  # rules on a column read (`check_data()`).
  expect_identical(sum(unlist(s$BIOM$fields[[5]]$n)), s$BIOM$n_samples)
  expect_identical(c(s$BIOM$fields[[5]]$n_missing, s$BIOM$fields[[2]]$n_missing), c(0L, 0L))
  expect_gt(s$BIOM$fields[[2]]$n_distinct, 1L)
  # The fields that are the same in all the samples of each value: none here,
  # and nothing is said of a field without repeated values.
  expect_identical(s$BIOM$fields[[5]]$constant, list())
  expect_null(s$BIOM$fields[[1]]$constant)
  expect_identical(unlist(s$BIOM$ranks), c(".otu", "Kingdom", "Phylum", "Class", "Order", "Family", "Genus"))
  expect_true("Firmicutes" %in% unlist(s$BIOM$taxa$Phylum))

  # Lists that do not depend on the project are in the schema, not here.
  expect_false(any(grepl("_options$", names(s$BIOM))))

  # A second session on the same project needs no worker at all.
  local_mocked_bindings(worker_run = function (...) stop("a worker was used"))
  resp <- handle_request(fake_request("POST", "/api/session/init", list()), s$app)
  expect_identical(resp$status, 200L)
  expect_identical(response_json(resp)$BIOM$detected$depth, 1183L)
})


test_that("a page run's image settings are checked before a worker is used", {

  s <- local_open_project()
  local_mocked_bindings(worker_run = function (...) stop("a worker was used"))

  bad <- list(
    list(format = "exe"),
    list(width = 5),
    list(height = 1e6),
    list(ratio = 0),
    list(dpi = "high") )
  for (image in bad) {
    resp <- s$post("/api/page/run", list(page = "ordination", request = list(), image = image))
    expect_identical(resp$status, 400L, info = names(image))
    expect_match(response_json(resp)$error$message, "^Argument 'image' ", info = names(image))
  }
  expect_identical(s$post("/api/page/run", list(page = "no_such_page"))$status, 400L)
  # A page that is listed but not built (every page is built now, so one
  # is added to the registry for this).
  reg <- page_registry()
  local_mocked_bindings(page_registry = function () c(reg, list(unbuilt = page("data", "Not built", fns = "rarefy"))))
  expect_identical(s$post("/api/page/run", list(page = setdiff(names(page_registry()), built_pages())[[1]]))$status, 400L)   # listed, not built
})


test_that("the Methods paragraph says what atima did, what mieco did, and cites both", {

  s <- local_open_project()

  resp <- s$post("/api/page/run", list(page = "ordination", request = list(
    steps       = list(test = list(groups = "Body Site")),
    preparation = list(samples = list(`Body Site` = list("Saliva", "Stool"))) )))
  expect_identical(resp$status, 200L)
  methods <- response_json(resp)$methods
  text    <- methods$text

  # The samples kept and rarefying, which mieco never saw (and the page
  # chose for itself); then mieco's own sentences; the software, cited,
  # last.
  expect_match(text, paste0(
    "^Only samples whose Body Site was 'Saliva' or 'Stool' were analysed \\(20 of the 50 samples\\)\\. ",
    "Each sample's counts were rarefied to 1,183 reads \\(rarefy\\(depth = 1183\\)\\), which left out 1 sample with fewer reads\\. ",
    "This preparation was chosen for this analysis alone \\(the samples\\)\\. Dissimilarities" ))
  expect_match(text, "Bray-Curtis", fixed = TRUE)
  expect_match(text, "Permutational Multivariate Analysis of Variance", fixed = TRUE)
  expect_match(text, sprintf("Analyses were run in R %s \\(R Core Team [0-9]{4}\\) with the package mieco, version %s \\(Smith [0-9]{4}b\\), through ATIMA %s \\(Smith [0-9]{4}a\\), a web interface to mieco\\.$",
    gsub(".", "\\.", paste(R.version$major, R.version$minor, sep = "."), fixed = TRUE), utils::packageVersion("mieco"), utils::packageVersion("atima")))

  # Nothing of the stored file: not its name, not a path on the server.
  expect_no_match(text, "\\.biom|\\.h5|hdf5|[\\\\]|/[a-z]")

  # The references, in order, with ATIMA's as the "How to cite" page has it.
  refs <- unlist(methods$references)
  expect_identical(refs, refs[order(tolower(refs), method = "radix")])
  expect_true(any(startsWith(refs, "Anderson, M. J. (2001).")))
  expect_true(any(startsWith(refs, "Bray, J. R., & Curtis, J. T. (1957).")))
  expect_true(any(startsWith(refs, "R Core Team (")))
  expect_true(any(grepl("^Smith DP \\([0-9]{4}b\\)\\. mieco: ", refs)))
  expect_true(sub("([0-9]{4})", "\\1a", atima_reference()) %in% refs)

  # On all the samples, nothing is said about keeping some.
  text <- response_json(s$post("/api/page/run", list(page = "ordination", request = list())))$methods$text
  expect_no_match(text, "Only samples|were kept|leaving")
  expect_match(text, "^Each sample's counts were rarefied to 1,183 reads")
})


test_that("atima's own sentences name the samples kept, and a result without text stops nothing", {

  state <- list(roles = list())
  expect_identical(prep_methods(list(samples = list(Sex = "Male")), state, list(start = 50, kept = 25, rarefied = 25)),
    c("Only samples whose Sex was 'Male' were analysed (25 of the 50 samples).", "The counts were not rarefied."))
  expect_identical(prep_methods(list(depth = list(route = "rarefy", depth = 1500)), state, list(start = 50, kept = 50, rarefied = 47)),
    "Each sample's counts were rarefied to 1,500 reads (rarefy(depth = 1500)), which left out 3 samples with fewer reads.")
  # Rarefied, then summed to a rank: the rarefying's call as mieco's text
  # writes it (`methods_step_call()`), else from the depth and the seed.
  expect_identical(prep_methods(list(rank = "Genus", depth = list(route = "rarefy", depth = 1500, seed = 2)), state, list(start = 50, kept = 50, rarefied = 50),
                                rarefy_call = "rarefy(depth = 1500, seed = 2)"),
    c("Each sample's counts were rarefied to 1,500 reads (rarefy(depth = 1500, seed = 2)).",
      "The counts of the features were summed by Genus, features with none being pooled as 'Unassigned' (count_rollup())."))
  expect_identical(prep_methods(list(depth = list(route = "rarefy", depth = 1500, seed = 2)), state, list(start = 50, kept = 50, rarefied = 50)),
    "Each sample's counts were rarefied to 1,500 reads (rarefy(depth = 1500, seed = 2)).")
  biom <- rbiom::rarefy(rbiom::hmp50, depth = 1000, seed = 2)
  expect_identical(methods_step_call(list(mieco::bray(biom)), "rarefy"), "rarefy(depth = 1000, seed = 2)")
  expect_null(methods_step_call(list(mieco::bray(rbiom::hmp50)), "rarefy"))
  state$roles$control <- list(column = "Type", levels = c("blank", "water"))
  expect_identical(prep_methods(list(), state, list(start = 10, kept = 8, rarefied = 8)),
    c("Negative controls (Type 'blank' or 'water') were left out, leaving 8 of the 10 samples.", "The counts were not rarefied."))
  expect_identical(prep_methods(list(samples = list(Sex = c("F", "M"))), state, list(start = 10, kept = 6, rarefied = 6))[[1]],
    "Only samples whose Sex was 'F' or 'M' were analysed, and negative controls (Type 'blank' or 'water') were left out, leaving 6 of the 10 samples.")
  # A page that uses the counts before rarefying says why, where the
  # project rarefies.
  state$preparation <- list(depth = list(route = "rarefy", depth = 1000))
  expect_identical(prep_methods(list(depth = list(route = "as_is")), list(roles = list(), preparation = state$preparation), list(start = 10, kept = 10, rarefied = 10), def = page_def("da-test")),
    "Differential abundance models sequencing depth itself, so it uses the counts before rarefying.")
  expect_identical(words_or(c("a", "b", "c")), "a, b or c")
  expect_identical(words_or("a"), "a")

  # Sentences are split where they end, not after an abbreviation.
  expect_identical(split_sentences("As in Smith et al. 2001. Then e.g. this. A. B. Jones said so."),
    c("As in Smith et al. 2001.", "Then e.g. this.", "A. B. Jones said so."))
  # A name in quotes is not cut; a lone quotation mark changes nothing.
  expect_identical(split_sentences('The tables "Dr. A. Vol. 2. Gut" and "Two. Three" were used. Then more. It is 5" long. The end.'),
    c('The tables "Dr. A. Vol. 2. Gut" and "Two. Three" were used.', "Then more.", 'It is 5" long.', "The end."))

  # Something mieco has no text for gives none, without an error; repeats go.
  m <- page_methods(list(list(a = 1), NULL), preparation = c("One.", "One."))
  expect_match(m$text, "^One\\. Analyses were run in R ")
  expect_length(m$references, 3L)
})


test_that("exports are written once, atomically, under names that say what is inside", {

  s <- local_open_project()

  bf <- db_query(s$DB, "SELECT bf_id FROM projects WHERE public_key = 'hmp50'", "T1")

  url <- function (...) {
    resp <- s$post("/api/project/export", list(...))
    expect_identical(resp$status, 200L)
    response_json(resp)$download_url
  }
  local_path <- function (url) file.path(s$REQ$CONFIG$temp_dir, sub("^/tmp/", "", url))
  base       <- paste0("/tmp/", s$session$session_key, "/")

  expect_identical(url(what = "metadata"),             sprintf("%s%i/metadata_%i.csv", base, bf, bf))
  expect_identical(url(what = "taxonomy"),             sprintf("%s%i/taxonomy_%i.csv", base, bf, bf))
  expect_identical(url(what = "tree"),                 sprintf("%s%i/tree_%i.tre", base, bf, bf))
  expect_identical(url(what = "biom", format = "tab"), sprintf("%s%i/biom_tab_%i.tab", base, bf, bf))

  # The analyses' exports went with the rbiom engine.
  for (gone in c("alpha", "beta", "taxa", "original"))
    expect_identical(s$post("/api/project/export", list(what = gone))$status, 400L, info = gone)

  md <- utils::read.csv(local_path(url(what = "metadata")), check.names = FALSE)
  expect_identical(colnames(md), c(".sample", "Age", "BMI", "Body Site", "Sex"))
  expect_identical(nrow(md), 50L)

  # No temporary files are left among the exports.
  expect_length(list.files(s$temp, pattern = "\\.tmp$", recursive = TRUE), 0)

  # Asking twice reuses the file without a worker.
  local_mocked_bindings(worker_run = function (...) stop("a worker was used"))
  expect_identical(url(what = "metadata"), sprintf("%s%i/metadata_%i.csv", base, bf, bf))
})


test_that("the metadata and taxonomy tables come from a worker", {

  s <- local_open_project()

  page <- response_json(s$post("/api/metadata/table", list(draw = 3, start = 10, length = 5)))
  expect_identical(page$draw, 3L)
  expect_identical(page$recordsTotal, 50L)
  expect_length(page$data, 5)
  expect_identical(page$data[[1]][[1]], "HMP11")

  page <- response_json(s$post("/api/metadata/table", list(search = list(value = "saliva", regex = FALSE))))
  expect_identical(page$recordsFiltered, 10L)

  expect_identical(s$post("/api/metadata/table", list(order = list(list(column = 99, dir = "asc"))))$status, 400L)

  page <- response_json(s$post("/api/taxonomy/table", list(length = 3)))
  expect_identical(page$recordsTotal, 490L)

  expect_match(response_json(s$post("/api/metadata/thead"))$html, "^<thead><tr><th>.sample</th><th class='num'>Age</th>")
  expect_match(response_json(s$post("/api/taxonomy/thead"))$html, "<th> Genus </th></tr></thead>$")

  # The field lists the old controls asked for one at a time are part of
  # the project summary now, and their routes are gone.
  for (gone in c("fields", "levels", "minmax"))
    expect_identical(s$post(paste0("/api/metadata/", gone), list(field = "Sex"))$status, 404L)
})


test_that("changing a column's class and uploading a component change only the draft", {

  s <- local_open_project()

  # Age (column 2) from numeric to categorical.
  resp <- s$post("/api/metadata/change_class", list(col_num = 2))
  expect_identical(resp$status, 200L)
  body <- response_json(resp)
  expect_identical(body$BIOM$fields[[2]][c("name", "class")], list(name = "Age", class = "categorical"))
  expect_identical(body$BIOM$detected$depth, 1183L)
  expect_false(body$BIOM$is_saved)
  expect_identical(s$post("/api/metadata/change_class", list(col_num = 99))$status, 400L)

  # Replace the metadata with a file that has a new column.
  md <- rbiom::hmp50$metadata
  md$Batch <- rep(c("A", "B"), 25)
  csv <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(md, csv, row.names = FALSE)

  form <- multipart_body(list(component = "metadata", component_file = list(filename = "md.csv", value = read_file_raw(csv))))
  resp <- handle_request(fake_request("POST", "/api/project/upload_component", form$body, s$session, content_type = form$content_type), s$app)
  expect_identical(resp$status, 200L)
  body <- response_json(resp)
  expect_true("Batch" %in% field_names(body$BIOM))
  expect_identical(body$BIOM$detected$depth, 1183L)

  # A file that is not a tree is refused with the reason, without naming
  # server paths (more in test-import.R).
  form <- multipart_body(list(component = "tree", component_file = list(filename = "x.tre", value = charToRaw("not a tree ((("))))
  resp <- suppressWarnings(handle_request(fake_request("POST", "/api/project/upload_component", form$body, s$session, content_type = form$content_type), s$app))
  expect_identical(resp$status, 400L)
  expect_match(response_json(resp)$error$message, "^That file could not be used as the project's tree\\.\n.*Newick")
  expect_match(response_json(resp)$error$message, "\nThe tree was not changed\\.$")
  expect_no_server_path(resp$body)

  # The saved project is untouched; no upload was left behind.
  hmp50 <- db_query(s$DB, "SELECT meta_colnames FROM projects WHERE public_key = 'hmp50'", "T1")
  expect_no_match(hmp50, "Batch")
  expect_length(list.files(s$temp, pattern = "^upload_"), 0)
})


test_that("an upload becomes a project, and saving copies the draft into it", {

  s <- local_open_project()

  upload <- withr::local_tempfile(fileext = ".biom")
  rbiom::write_biom(rbiom::hmp50[1:30], upload)
  bytes  <- read_file_raw(upload)

  form <- multipart_body(list(biom_file = list(filename = "my study.biom", value = bytes)))
  resp <- handle_request(fake_request("POST", "/api/project/upload", form$body, s$session, content_type = form$content_type), s$app)
  expect_identical(resp$status, 200L)

  body <- response_json(resp)
  expect_identical(body$BIOM$title, "my study")
  expect_true(body$BIOM$is_editor)
  expect_true(body$BIOM$is_saved)
  expect_match(body$tree_node$id, "^P[0-9]+$")
  expect_identical(body$BIOM$node_id, body$tree_node$id)
  expect_length(body$BIOM$stored, 0L)                 # the confirmation screen is due

  # One file is stored: HDF5, under its SHA-256. The uploaded bytes are not kept.
  project <- db_query(s$DB, "SELECT * FROM projects WHERE title = 'my study'", "T1")
  stored  <- db_query(s$DB, "SELECT file, hash FROM biom_files WHERE biom_file_id = ?", "T2", list(project$bf_id))
  path    <- file.path(s$REQ$CONFIG$data_dir, "files", stored$file)
  expect_identical(file_sha256(path), stored$hash)
  expect_identical(readBin(path, "raw", 4), hdf5_magic)
  expect_identical(project$n_samples, 30L)
  expect_identical(project$state, "{}")
  expect_true(is.na(project$public_key))
  expect_match(project$access_key, "^[a-z0-9]{12}$")
  expect_length(list.files(s$temp, pattern = "^upload_"), 0)

  # Something that is not a BIOM file leaves nothing behind in the database.
  form <- multipart_body(list(biom_file = list(filename = "junk.biom", value = charToRaw("this is not a biom file"))))
  resp <- handle_request(fake_request("POST", "/api/project/upload", form$body, s$session, content_type = form$content_type), s$app)
  expect_identical(resp$status, 400L)
  expect_match(response_json(resp)$error$message, "^This file could not be imported\\.\n")
  expect_identical(db_query(s$DB, "SELECT COUNT(*) FROM projects", "T3"), 3L)
  expect_length(list.files(s$temp, pattern = "^upload_"), 0)

  # Confirm the roles on the draft, then save: the project takes the state.
  state <- list(confirmed = TRUE, roles = list(group = list("Sex")), preparation = list(depth = list(route = "rarefy", depth = 1200)))
  expect_identical(s$post("/api/project/state", list(state = state))$status, 200L)
  resp <- s$post("/api/project/save", list(title = "My study, saved", description = "<p>About</p>"))
  expect_identical(resp$status, 200L)
  body <- response_json(resp)
  expect_identical(
    body$BIOM[c("title", "description", "access_key", "is_saved")],
    list(title = "My study, saved", description = "<p>About</p>", access_key = project$access_key, is_saved = TRUE) )
  expect_identical(body$BIOM$state$preparation$depth$depth, 1200L)
  expect_identical(jsonlite::fromJSON(db_query(s$DB, "SELECT state FROM projects WHERE project_id = ?", "T5", list(project$project_id)))$roles$group, "Sex")

  # The title and description change in the working copy first (Settings >
  # Description): the project keeps its own until Save, and an export
  # takes the copy's.
  resp <- s$post("/api/project/details", list(title = "Renamed, not saved"))
  expect_identical(resp$status, 200L)
  body <- response_json(resp)
  expect_identical(body$BIOM[c("title", "description", "is_saved")], list(title = "Renamed, not saved", description = "<p>About</p>", is_saved = FALSE))
  expect_identical(db_query(s$DB, "SELECT title FROM projects WHERE project_id = ?", "T5a", list(project$project_id)), "My study, saved")
  expect_identical(s$post("/api/project/details", list(title = "ab"))$status, 400L)
  # Back to the project's own: saved again.
  expect_true(response_json(s$post("/api/project/details", list(title = "My study, saved")))$BIOM$is_saved)
  s$post("/api/project/details", list(description = "<p>New</p>"))
  body <- response_json(s$post("/api/project/save", list(title = "My study, saved", description = "<p>New</p>")))
  expect_true(body$BIOM$is_saved)
  expect_identical(db_query(s$DB, "SELECT description FROM projects WHERE project_id = ?", "T5b", list(project$project_id)), "<p>New</p>")
  left <- db_query(s$DB, "SELECT COUNT(*) FROM drafts WHERE project_id = ? AND (title IS NOT NULL OR description IS NOT NULL)", "T5c", list(project$project_id))
  expect_identical(left, 0L)

  # Nobody chooses a private key: a request that tries is refused.
  resp <- s$post("/api/project/save", list(title = "My study", access_key = "easy", description = ""))
  expect_identical(resp$status, 400L)

  # A copy is a new private project with a random key of its own.
  resp <- s$post("/api/project/save_as", list(title = "A copy", description = ""))
  expect_identical(resp$status, 200L)
  body <- response_json(resp)
  expect_identical(body$BIOM$title, "A copy")
  expect_match(body$BIOM$access_key, "^[a-z0-9]{12}$")
  expect_false(identical(body$BIOM$access_key, project$access_key))
  expect_false(body$BIOM$is_public)
  expect_identical(body$BIOM$state$roles$group, list("Sex"))
  expect_identical(db_query(s$DB, "SELECT COUNT(*) FROM projects", "T4"), 4L)

  # Found in the browser (step 7): the copy's creation date was stored as a
  # number, and from then on its owner's project tree, and with it every
  # page load, failed. The date is text, and it is the copy's own.
  dates <- DBI::dbGetQuery(s$DB, "SELECT typeof(created_utc) AS type, created_utc FROM projects ORDER BY project_id")
  expect_identical(unique(dates$type), "text")
  expect_match(dates$created_utc, "^[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2}$")

  # A copy of the copy, then a new tab: the tree lists all three.
  expect_identical(s$post("/api/project/save_as", list(title = "A second copy", description = ""))$status, 200L)
  resp <- handle_request(fake_request("POST", "/api/session/init", list(), session = s$session), s$app)
  expect_identical(resp$status, 200L)
  expect_setequal(
    vapply(response_json(resp)$tree$private, function (node) node$text, ""),
    c("My study, saved", "A copy", "A second copy") )
})


test_that("the upload steps make a project with the routes they use; cancelled, the old one opens again and the new one goes", {

  # The steps in the browser (js/upload.js): the counts make the project
  # and open it; the other files go into its working copy; "Create
  # project" stores the choices and saves it under its name. Cancelling
  # opens the project that was open and leaves the new one, which nobody
  # then has, so the cleanup erases it.
  s      <- local_open_project()
  before <- s$BIOM$node_id

  counts <- withr::local_tempfile(fileext = ".tsv")
  rbiom::write_counts(rbiom::hmp50, counts)
  md     <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(rbiom::hmp50$metadata, md, row.names = FALSE)
  component <- function (what, file, name) {
    form <- multipart_body(list(component = what, component_file = list(filename = name, value = read_file_raw(file))))
    handle_request(fake_request("POST", "/api/project/upload_component", form$body, s$session, content_type = form$content_type), s$app)
  }

  # 1. The counts: a project, open, named after the file, nothing confirmed.
  made <- response_json(s$upload(counts, "gut study.tsv"))
  expect_identical(made$BIOM$title, "gut study")
  expect_length(made$BIOM$stored, 0L)
  expect_identical(made$BIOM$detected$data_type, "counts")
  expect_false(is.null(made$BIOM$detected$depth))
  expect_length(made$BIOM$fields, 1L)                       # .sample only

  # 2. The metadata, into the working copy; the roles are guessed from it.
  resp <- component("metadata", md, "gut study metadata.csv")
  expect_identical(resp$status, 200L)
  body <- response_json(resp)
  expect_setequal(field_names(body$BIOM), c(".sample", "Age", "BMI", "Body Site", "Sex"))
  expect_false(body$BIOM$is_saved)

  # 3 to 6. The choices are stored and the project saved under its name.
  state <- list(confirmed = TRUE, data_type = "counts", roles = list(group = list("Body Site")),
                columns = list(), preparation = list(depth = list(route = "rarefy", depth = 1000L, seed = 0L)))
  expect_identical(s$post("/api/project/state", list(state = state))$status, 200L)
  resp <- s$post("/api/project/save", list(title = "Gut study", description = ""))
  expect_identical(resp$status, 200L)
  body <- response_json(resp)
  expect_true(body$BIOM$is_saved)
  expect_identical(body$BIOM$title, "Gut study")
  saved <- db_query(s$DB, "SELECT * FROM projects WHERE title = 'Gut study'", "T1")
  expect_identical(jsonlite::fromJSON(saved$state)$roles$group, "Body Site")
  expect_match(saved$meta_colnames, "Body Site", fixed = TRUE)

  # Another upload, cancelled: back to the project that was open, and the
  # new one leaves the user's projects.
  made <- response_json(s$upload(counts, "never mind.tsv"))
  n    <- db_query(s$DB, "SELECT COUNT(*) FROM projects", "T2")
  back <- s$post("/api/tree/select", list(node_id = before))
  expect_identical(back$status, 200L)
  expect_identical(response_json(back)$BIOM$node_id, before)
  expect_identical(s$post("/api/tree/leave", list(node_id = made$BIOM$node_id))$status, 200L)
  left <- db_query(s$DB, "SELECT project_id FROM projects WHERE title = 'never mind'", "T3")
  expect_identical(db_query(s$DB, "SELECT COUNT(*) FROM permissions WHERE project_id = ?", "T4", list(left)), 0L)

  # The cleanup erases it at once; the saved one stays.
  removed <- cleanup_run(s$DB, s$REQ$CONFIG)
  expect_identical(removed$projects, 1L)
  expect_identical(db_query(s$DB, "SELECT COUNT(*) FROM projects", "T5"), n - 1L)
  expect_identical(db_query(s$DB, "SELECT COUNT(*) FROM projects WHERE title = 'Gut study'", "T6"), 1L)
})


test_that("the order of a field's levels is set on the draft and kept with the file", {

  s <- local_open_project()

  alphabet <- c("Anterior nares", "Buccal mucosa", "Mid vagina", "Saliva", "Stool")
  wanted   <- c("Stool", "Saliva", "Anterior nares", "Buccal mucosa", "Mid vagina")
  expect_identical(levels_of(s$BIOM, "Body Site"), alphabet)

  # Values left out follow the ones given, in their old order.
  resp <- s$post("/api/metadata/level_order", list(field = "Body Site", levels = list("Stool", "Saliva")))
  expect_identical(resp$status, 200L)
  body <- response_json(resp)
  expect_identical(levels_of(body$BIOM, "Body Site"), wanted)
  expect_false(body$BIOM$is_saved)

  # The draft's file is HDF5 and has the order (atima's own attribute:
  # rbiom 3.1.0 does not keep it).
  path <- biom_path(s$REQ, draft_file(s))
  expect_identical(readBin(path, "raw", 4), hdf5_magic)
  expect_identical(levels(read_stored(path)$metadata$`Body Site`), wanted)

  # The R code beside a result downloads HDF5, which keeps the order.
  resp <- handle_request(fake_request("GET", paste0("/unsaved/", s$session$session_key, "/full.hdf5")), s$app)
  expect_identical(resp$status, 200L)
  download <- withr::local_tempfile(fileext = ".hdf5")
  writeBin(resp$body, download)
  expect_identical(levels(read_stored(download)$metadata$`Body Site`), wanted)

  # Saved as a copy: still in order. The summary is computed again from
  # the file, with atima's cache emptied.
  body <- response_json(s$post("/api/project/save_as", list(title = "Ordered copy", description = "")))
  expect_identical(levels_of(body$BIOM, "Body Site"), wanted)
  unlink(file.path(s$REQ$CONFIG$data_dir, "cache"), recursive = TRUE)
  copy <- db_query(s$DB, "SELECT bf_id FROM projects WHERE title = 'Ordered copy'", "T2")
  data <- work_summary(worker_ctx(s$REQ$CONFIG), biom_path(s$REQ, copy))$data
  expect_identical(levels_of(data, "Body Site"), wanted)

  # Refused: a numeric field, a value the field does not have, the order it
  # has already, a field that does not exist.
  refused <- function (args, message) {
    resp <- s$post("/api/metadata/level_order", args)
    expect_identical(resp$status, 400L)
    expect_match(response_json(resp)$error$message, message)
  }
  refused(list(field = "Age", levels = list("21")), "is numeric")
  refused(list(field = "Body Site", levels = list("Stool", "Gut")), "has no value 'Gut'")
  refused(list(field = "Body Site", levels = as.list(wanted)), "in this order already")
  refused(list(field = "Nope", levels = list("a")), "no metadata field called 'Nope'")
  refused(list(field = ".sample", levels = list("HMP01")), "no metadata field called")

  # A field of numbers made categorical has its values in the order of
  # the numbers, not of the alphabet.
  body <- response_json(s$post("/api/metadata/change_class", list(col_num = 2)))
  ages <- levels_of(body$BIOM, "Age")
  expect_identical(ages, as.character(sort(as.numeric(ages))))
  expect_identical(levels(as_categories(c(10, 2, 2.5, NA, 1, 10))), c("1", "2", "2.5", "10"))
})


test_that("the groups of a field get colors, kept with the project", {

  s   <- local_open_project()
  ctx <- worker_ctx(s$REQ$CONFIG)

  expect_null(colors_of(s$BIOM, "Sex"))

  resp <- s$post("/api/metadata/colors", list(field = "Sex", colors = list(Male = "steelblue", Female = "#d95f02")))
  expect_identical(resp$status, 200L)
  body <- response_json(resp)
  expect_identical(colors_of(body$BIOM, "Sex"), c(Female = "#D95F02", Male = "#4682B4"))
  expect_false(body$BIOM$is_saved)
  expect_identical(read_colors(biom_path(s$REQ, draft_file(s)))$Sex, c(Female = "#D95F02", Male = "#4682B4"))

  # Groups left out keep their colors; another order of the levels keeps
  # each group's color; so do a change of class and saving a copy.
  body <- response_json(s$post("/api/metadata/colors", list(field = "Sex", colors = list(Male = "black"))))
  expect_identical(colors_of(body$BIOM, "Sex"), c(Female = "#D95F02", Male = "#000000"))
  body <- response_json(s$post("/api/metadata/level_order", list(field = "Sex", levels = list("Male"))))
  expect_identical(colors_of(body$BIOM, "Sex"), c(Male = "#000000", Female = "#D95F02"))
  body <- response_json(s$post("/api/metadata/change_class", list(col_num = 3)))
  expect_identical(colors_of(body$BIOM, "Sex"), c(Male = "#000000", Female = "#D95F02"))
  body <- response_json(s$post("/api/project/save_as", list(title = "Colored copy", description = "")))
  expect_identical(colors_of(body$BIOM, "Sex"), c(Male = "#000000", Female = "#D95F02"))
  unlink(file.path(s$REQ$CONFIG$data_dir, "cache"), recursive = TRUE)
  copy <- db_query(s$DB, "SELECT bf_id FROM projects WHERE title = 'Colored copy'", "T2")
  data <- work_summary(ctx, biom_path(s$REQ, copy))$data
  expect_identical(colors_of(data, "Sex"), c(Male = "#000000", Female = "#D95F02"))

  # An HDF5 download has them, and a new project uploaded from it.
  resp <- handle_request(fake_request("GET", paste0("/unsaved/", s$session$session_key, "/full.hdf5")), s$app)
  download <- withr::local_tempfile(fileext = ".hdf5")
  writeBin(resp$body, download)
  expect_identical(read_colors(download)$Sex[c("Male", "Female")], c(Male = "#000000", Female = "#D95F02"))
  imported <- work_import(ctx, download)
  expect_identical(colors_of(imported$data, "Sex"), c(Male = "#000000", Female = "#D95F02"))

  # Reset: none of their own.
  body <- response_json(s$post("/api/metadata/colors", list(field = "Sex", reset = TRUE)))
  expect_null(colors_of(body$BIOM, "Sex"))

  refused <- function (args, message) {
    resp <- s$post("/api/metadata/colors", args)
    expect_identical(resp$status, 400L)
    expect_match(response_json(resp)$error$message, message)
  }
  refused(list(field = "Sex", reset = TRUE), "no colors of their own to remove")
  refused(list(field = "Sex"), "Give a color for at least one group")
  refused(list(field = "Sex", colors = list(Male = "nope")), "neither a hex code")
  refused(list(field = "Sex", colors = list(Other = "red")), "has no value 'Other'")
  refused(list(field = "Age", colors = list(`30` = "red")), "is numeric")
  refused(list(field = "Nope", colors = list(a = "red")), "no metadata field called 'Nope'")
})


test_that("a project stored as JSON by atima 5 still opens, and is stored as HDF5 when it changes", {

  s    <- local_open_project()
  ctx  <- worker_ctx(s$REQ$CONFIG)
  hmp  <- db_query(s$DB, "SELECT project_id, bf_id FROM projects WHERE public_key = 'hmp50'", "T1")

  # The project's file rewritten as atima 5 wrote it.
  tfile <- withr::local_tempfile(fileext = ".json.bz2")
  rbiom::write_biom(read_stored(biom_path(s$REQ, hmp$bf_id)), tfile, format = "json")
  json  <- register_biom_file(s$DB, store_file(ctx$files_dir, tfile))
  DBI::dbExecute(s$DB, "UPDATE projects SET bf_id = ? WHERE project_id = ?", list(json, hmp$project_id))
  DBI::dbExecute(s$DB, "UPDATE drafts SET bf_id = ? WHERE project_id = ?", list(json, hmp$project_id))
  expect_identical(rawToChar(readBin(biom_path(s$REQ, json), "raw", 3)), "BZh")

  # It opens, its tables and pages work, and it downloads.
  resp <- handle_request(fake_request("POST", "/api/session/init", list(), session = s$session), s$app)
  expect_identical(response_json(resp)$BIOM$detected$depth, 1183L)
  expect_identical(s$post("/api/metadata/table")$status, 200L)
  expect_identical(s$post("/api/page/run", list(page = "ordination", request = list()))$status, 200L)
  expect_identical(handle_request(fake_request("GET", "/hmp50/full.hdf5"), s$app)$status, 200L)

  # A change writes HDF5, and the order of levels is kept from then on.
  resp <- s$post("/api/metadata/level_order", list(field = "Sex", levels = list("Male")))
  expect_identical(resp$status, 200L)
  path <- biom_path(s$REQ, draft_file(s))
  expect_identical(readBin(path, "raw", 4), hdf5_magic)
  expect_identical(levels(read_stored(path)$metadata$Sex), c("Male", "Female"))
})


test_that("a download is written by a worker and its temporary file removed", {

  s <- local_open_project()

  resp <- handle_request(fake_request("GET", "/hmp50/full.json.gz"), s$app)
  expect_identical(resp$status, 200L)
  expect_identical(resp$body[1:2], as.raw(c(0x1f, 0x8b)))

  expect_length(list.files(file.path(s$REQ$CONFIG$temp_dir, "downloads")), 0)
})


test_that("a project's title comes from the uploaded file's name", {

  # Found in the browser (step 7): "fractions.tsv" kept its ".tsv".
  expect_identical(upload_title("gut study.biom"), "gut study")
  expect_identical(upload_title("data/gut study.biom.gz"), "gut study")
  expect_identical(upload_title("/home/me/counts.TSV"), "counts")
  expect_identical(upload_title("table.json.bz2"), "table")
  expect_identical(upload_title("v1.2 final"), "v1.2 final")
  expect_identical(upload_title("feature-table.qza"), "feature-table")
  expect_identical(upload_title("stability.opti_mcc.shared"), "stability.opti_mcc")
  expect_identical(nchar(upload_title(paste0(strrep("a", 150), ".biom"))), 100L)
})


test_that("the metadata, taxonomy and tree download as they upload, and a replacement says first what it takes away", {

  s <- local_open_project()
  component <- function (what, bytes, name, check = FALSE) {
    form <- multipart_body(c(list(component = what, component_file = list(filename = name, value = bytes)),
                             if (check) list(check = "true")))
    suppressWarnings(handle_request(fake_request("POST", "/api/project/upload_component", form$body, s$session, content_type = form$content_type), s$app))
  }
  exported <- function (...) {
    resp <- s$post("/api/project/export", list(...))
    expect_identical(resp$status, 200L)
    url  <- response_json(resp)$download_url
    file.path(s$REQ$CONFIG$temp_dir, sub("^/tmp/", "", url))
  }
  hmp_hash <- db_query(s$DB, "SELECT bf_id FROM projects WHERE public_key = 'hmp50'", "T0")

  # Tab-separated tables and a Newick tree, from the working copy.
  md <- exported(what = "metadata", format = "tab", source = "copy")
  expect_match(md, "\\.tsv$")
  expect_identical(strsplit(readLines(md, n = 1), "\t")[[1]], c(".sample", "Age", "BMI", "Body Site", "Sex"))
  tx <- exported(what = "taxonomy", format = "tab", source = "copy")
  expect_match(readLines(tx, n = 1), "^\\.otu\tKingdom\tPhylum")
  tr <- exported(what = "tree", source = "copy")
  expect_match(readLines(tr, warn = FALSE)[[1]], "^\\(")
  # The CSV that AI apps and older pages ask for is still there.
  expect_match(exported(what = "metadata"), "\\.csv$")

  # Each, uploaded unchanged, changes nothing: no sample, feature or column goes.
  for (part in list(list("metadata", md), list("taxonomy", tx), list("tree", tr))) {
    resp <- component(part[[1]], read_file_raw(part[[2]]), basename(part[[2]]), check = TRUE)
    expect_identical(resp$status, 200L, info = part[[1]])
    changes <- response_json(resp)$changes
    expect_identical(c(changes$n_samples_lost, changes$n_features_lost, length(changes$columns_lost)), c(0L, 0L, 0L), info = part[[1]])
    expect_true(response_json(resp)$had)
  }

  # Colors for Sex, and a role on it, before the metadata loses that column.
  expect_identical(s$post("/api/metadata/colors", list(field = "Sex", colors = list(Female = "#ff0000", Male = "#0000ff")))$status, 200L)
  expect_identical(s$post("/api/project/state", list(state = list(confirmed = TRUE, roles = list(group = list("Sex")))))$status, 200L)

  # A metadata file with 38 of the 50 samples and without Sex.
  meta <- read.delim(md, check.names = FALSE)
  part <- meta[1:38, c(".sample", "Age", "Body Site")]
  file <- withr::local_tempfile(fileext = ".tsv")
  utils::write.table(part, file, sep = "\t", quote = FALSE, row.names = FALSE)

  resp <- component("metadata", read_file_raw(file), "part.tsv", check = TRUE)
  expect_identical(resp$status, 200L)
  changes <- response_json(resp)$changes
  expect_identical(changes$n_samples_lost, 12L)
  expect_identical(changes$n_samples_after, 38L)
  expect_identical(changes$samples_lost, as.list(head(meta$.sample[39:50], 10)))
  expect_identical(changes$columns_lost, list("BMI", "Sex"))

  # Replaced: the samples and the column go, the role on it and its colors too.
  resp <- component("metadata", read_file_raw(file), "part.tsv")
  expect_identical(resp$status, 200L)
  body <- response_json(resp)
  expect_identical(body$BIOM$n_samples, 38L)
  expect_setequal(field_names(body$BIOM), c(".sample", "Age", "Body Site"))
  expect_null(body$BIOM$state$roles$group)
  bf   <- db_query(s$DB, "SELECT bf_id FROM sessions JOIN drafts USING (draft_id)", "T1")
  path <- biom_path(s$REQ, bf)
  expect_false("Sex" %in% names(read_colors(path)))
  # A new file, so nothing made from the old one is taken for it.
  expect_false(identical(bf, hmp_hash))

  # Export (the Sharing modal) gives the working copy, unsaved changes and
  # all: 38 samples without Sex; the saved project still has 50 with it.
  for (format in c("json", "hdf5", "tab")) {
    got <- withCallingHandlers(rbiom::read_biom(exported(what = "biom", format = format, source = "copy")),
                               warning = function (w) invokeRestart("muffleWarning"))
    expect_identical(got$n_samples, 38L, info = format)
    if (format != "tab") expect_false("Sex" %in% got$fields, info = format)
  }
  saved <- withCallingHandlers(rbiom::read_biom(exported(what = "biom", format = "json")), warning = function (w) invokeRestart("muffleWarning"))
  expect_identical(saved$n_samples, 50L)

  # A file that is not a table is refused in the import's words, and
  # changes nothing; nor does a tree that does not fit the features.
  resp <- component("taxonomy", charToRaw("\001\002\003"), "junk.bin", check = TRUE)
  expect_identical(resp$status, 400L)
  expect_match(response_json(resp)$error$message, "^That file could not be used as the project's taxonomy\\.\n")
  resp <- component("tree", charToRaw("((a:1,b:2):1,c:3);"), "small.tre", check = TRUE)
  expect_identical(resp$status, 400L)
  expect_match(response_json(resp)$error$message, "^That file could not be used as the project's tree\\.\n")
  expect_identical(db_query(s$DB, "SELECT bf_id FROM sessions JOIN drafts USING (draft_id)", "T2"), bf)

  # Without a session, nothing can be read or replaced.
  form <- multipart_body(list(component = "metadata", component_file = list(filename = "part.tsv", value = read_file_raw(file))))
  resp <- handle_request(fake_request("POST", "/api/project/upload_component", form$body, list(), content_type = form$content_type), s$app)
  expect_identical(resp$status, 401L)
  expect_identical(handle_request(fake_request("POST", "/api/project/export", list(what = "tree")), s$app)$status, 401L)
})


test_that("the tree is drawn in mieco's layouts, and a project without one says so", {

  s <- local_open_project()

  types <- tree_types()
  expect_true(all(c("phylogram", "circular", "unrooted") %in% types$choices))
  # The Tree opens on the circular layout, atima's choice while mieco
  # offers it; else mieco's default.
  expect_identical(types$default, "circular")
  local_mocked_bindings(tree_type_default = "spiral")
  expect_identical(tree_types()$default, as.character(Filter(function (p) identical(p$name, "type"), mieco::mieco_schema("plot_tree")$params)[[1]]$default))
  local_mocked_bindings(tree_type_default = "circular")

  resp <- s$post("/api/project/tree_plot", list())
  expect_identical(resp$status, 200L)
  body <- response_json(resp)
  expect_identical(body$type, "circular")
  expect_identical(unlist(body$types), types$choices)
  expect_identical(body$n_tips, 490L)
  png <- file.path(s$REQ$CONFIG$temp_dir, sub("^/tmp/", "", body$image_url))
  expect_identical(readBin(png, "raw", 4), as.raw(c(0x89, 0x50, 0x4E, 0x47)))

  # Another layout; the same again is kept.
  body <- response_json(s$post("/api/project/tree_plot", list(type = "circular", labels = "none")))
  expect_identical(body$type, "circular")
  expect_match(body$image_url, "tree_circular_none\\.png$")
  expect_identical(response_json(s$post("/api/project/tree_plot", list(type = "circular", labels = "none")))$n_tips, 490L)

  expect_identical(s$post("/api/project/tree_plot", list(type = "spiral"))$status, 400L)
  expect_identical(s$post("/api/project/tree_plot", list(labels = "some"))$status, 400L)

  # A project without a tree.
  upload <- withr::local_tempfile(fileext = ".tsv")
  rbiom::write_counts(rbiom::hmp50, upload)
  expect_identical(s$upload(upload, "bare.tsv")$status, 200L)
  resp <- s$post("/api/project/tree_plot", list())
  expect_identical(resp$status, 400L)
  expect_match(response_json(resp)$error$message, "no phylogenetic tree")
})
