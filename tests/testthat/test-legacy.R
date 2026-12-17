# Importing projects from an older atima: the atima 2 adapter, the
# converter, the three routes, the limit on wrong passwords, and that the
# old password stays out of everything that is kept.

legacy_file <- local_legacy_file()

ada_login   <- function (app) list(source = app$source, email = "ada@example.org",   password = legacy_password("ada"))
grace_login <- function (app) list(source = app$source, email = "grace@example.org", password = legacy_password("grace"))

n_rows <- function (DB, table) DBI::dbGetQuery(DB, sprintf("SELECT COUNT(*) FROM %s", table))[[1]]

# The stored dataset of a project, read back as atima reads it.
project_biom <- function (REQ, project_id) {
  sql  <- "SELECT file FROM biom_files WHERE biom_file_id = (SELECT bf_id FROM projects WHERE project_id = ?)"
  file <- DBI::dbGetQuery(REQ$DB, sql, params = list(project_id))[[1]]
  read_stored_biom(file.path(REQ$CONFIG$data_dir, "files", file))
}

by_id <- function (projects) stats::setNames(projects, vapply(projects, function (p) p$id, character(1)))

# The state of each project in a status reply, named by old project id.
states <- function (status) vapply(by_id(status$projects), function (p) p$state, character(1))


# The converter ---------------------------------------------------------------

test_that("legacy_convert copies what an import needs and nothing else", {

  con <- legacy_open(legacy_file)
  withr::defer(DBI::dbDisconnect(con))

  expect_setequal(DBI::dbListTables(con), c("meta", "users", "projects", "permissions", "objects"))

  meta <- DBI::dbGetQuery(con, "SELECT * FROM meta")
  meta <- stats::setNames(meta$value, meta$key)
  expect_identical(meta[['format']], "atima2")
  expect_match(meta[['source_id']], "^[a-z0-9]{20}$")

  # Accounts with an email address, lower-cased, whether or not they have a
  # project; with what their account here will need.
  users <- DBI::dbGetQuery(con, "SELECT * FROM users ORDER BY user_id")
  expect_identical(users$email, c("ada@example.org", "grace@example.org", "dot@example.org", "new@example.org"))
  expect_identical(users$full_name, c("ada Example", "grace Example", "dot Example", "new Example"))
  expect_identical(unique(users$affiliation), "Analytical Engines")
  expect_setequal(names(users), c("user_id", "email", "full_name", "affiliation", "hashed_password", "user_key_salt", "private_key"))

  # Not the deleted project (15), and not the public one (14), which only
  # an account without an email address could edit.
  expect_identical(DBI::dbGetQuery(con, "SELECT project_id FROM projects ORDER BY 1")[[1]], c(11L, 12L, 13L, 16L, 17L))

  perms <- DBI::dbGetQuery(con, "SELECT user_id, project_id, is_editor FROM permissions ORDER BY project_id, user_id")
  expect_identical(perms$project_id, c(11L, 11L, 12L, 13L, 16L, 17L))
  expect_identical(perms$is_editor,  c(1L, 0L, 1L, 1L, 1L, 1L))

  # Only the objects an import uses, still encrypted.
  objects <- DBI::dbGetQuery(con, "SELECT DISTINCT object_name FROM objects")[[1]]
  expect_true(all(objects %in% atima2_objects))
  expect_false("OTU Counts" %in% objects)

  everything <- paste(unlist(lapply(DBI::dbListTables(con), function (t) unlist(DBI::dbGetQuery(con, sprintf("SELECT * FROM %s", t))))), collapse = " ")
  expect_no_match(everything, "Gut study|must not be copied")
})


test_that("legacy_convert refuses an existing file and a database that is not atima 2's", {

  other <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  withr::defer(DBI::dbDisconnect(other))

  expect_error(legacy_convert(other, legacy_file), "already exists")
  DBI::dbExecute(other, "CREATE TABLE things (id INTEGER)")

  file <- withr::local_tempfile(fileext = ".sqlite")
  expect_error(legacy_convert(other, file), "not an atima 2 database")
  expect_false(file.exists(file))
})


test_that("converting an installation again gives the same source id", {

  con     <- local_atima2_db()
  convert <- function () {
    file <- withr::local_tempfile(fileext = ".sqlite", .local_envir = parent.frame())
    suppressMessages(legacy_convert(con, file))
    file
  }

  first <- convert()
  id    <- legacy_meta(first)[['source_id']]

  # What changes on a site in use: a password, an address, a new project,
  # a deleted one.
  DBI::dbExecute(con, "UPDATE `Users` SET `Hashed Password` = 'x', `User Key Salt` = 'y', `Private Key` = 'z', `Email Address` = 'ada@new.example' WHERE `UserID` = 101")
  DBI::dbExecute(con, "INSERT INTO `Projects` (`ProjectID`, `Encryption IV`, `Key Check`, `Created`) VALUES (99, '', '', '2026-12-01 00:00:00')")
  DBI::dbExecute(con, "INSERT INTO `Permissions` (`UserID`, `ProjectID`, `Editor`, `Encryption Key`) VALUES (102, 99, 1, 'k')")
  DBI::dbExecute(con, "UPDATE `Projects` SET `Deleted` = '2026-12-02 00:00:00' WHERE `ProjectID` = 11")

  second <- convert()
  expect_identical(legacy_meta(second)[['source_id']], id)

  db <- legacy_open(second)
  withr::defer(DBI::dbDisconnect(db))
  expect_true(99 %in% DBI::dbGetQuery(db, "SELECT project_id FROM projects")[[1]])

  # Two conversions of one installation cannot both be registered.
  expect_error(legacy_register(c(One = first, Two = second)), "same installation")

  # Another installation has a key pair of its own for user 1.
  expect_false(identical(legacy_meta(legacy_file)[['source_id']], id))

  # Without that account there is nothing to make the id from.
  DBI::dbExecute(con, "DELETE FROM `Users` WHERE `UserID` = 1")
  file <- withr::local_tempfile(fileext = ".sqlite")
  expect_error(legacy_convert(con, file), "user 1")
  expect_false(file.exists(file))
})


test_that("legacy_convert finds tables whatever the case of their names", {

  con <- local_atima2_db()
  for (table in c("Users", "Projects", "Objects", "Permissions"))
    DBI::dbExecute(con, sprintf("ALTER TABLE `%s` RENAME TO `%s_x`", table, tolower(table)))
  for (table in c("users", "projects", "objects", "permissions"))
    DBI::dbExecute(con, sprintf("ALTER TABLE `%s_x` RENAME TO `%s`", table, table))

  file <- withr::local_tempfile(fileext = ".sqlite")
  said <- paste(capture_messages(legacy_convert(con, file)), collapse = "")
  expect_match(said, "4 accounts, 5 projects")
})


# The setting -----------------------------------------------------------------

test_that("the legacy setting is read from a vector or from one string", {

  expect_identical(legacy_setting(NULL), character(0))
  expect_identical(legacy_setting(c("ATIMA 2" = "a.sqlite")), c("ATIMA 2" = "a.sqlite"))
  expect_identical(
    legacy_setting("ATIMA 2 = C:/data/a.sqlite ; Lab server=/srv/b.sqlite"),
    c("ATIMA 2" = "C:/data/a.sqlite", "Lab server" = "/srv/b.sqlite") )

  expect_error(legacy_setting("a.sqlite"), "label")
  expect_error(legacy_setting(c("a.sqlite", "b.sqlite")), "label")
  expect_error(legacy_setting(c(A = "a.sqlite", A = "b.sqlite")), "label")
  expect_error(legacy_setting(42), "character")
})


test_that("legacy files are checked when the server starts", {

  sources <- legacy_register(c("Old ATIMA" = legacy_file))
  expect_length(sources, 1)
  expect_identical(sources[[1]]$label, "Old ATIMA")
  expect_identical(sources[[1]]$format, "atima2")
  expect_identical(names(sources), sources[[1]]$id)

  expect_error(legacy_register(c(Gone = file.path(tempdir(), "no-such-file.sqlite"))), "does not exist")
  expect_error(legacy_register(c(One = legacy_file, Two = legacy_file)), "same installation")

  not_one <- withr::local_tempfile(fileext = ".sqlite")
  writeLines("not a database", not_one)
  expect_error(legacy_register(c(Bad = not_one)), "legacy_convert")

  local_mocked_bindings(has_package = function (pkg) FALSE)
  expect_error(legacy_register(c("Old ATIMA" = legacy_file)), "needs the 'bcrypt' package")
})


# The atima 2 adapter ---------------------------------------------------------

test_that("an atima 2 user key is found however the old server decoded it", {

  # A hash whose last 31 characters are all in base64's alphabet, and one
  # with a '.' early on, for which the old decoder returned nothing.
  plain  <- paste0("$2a$04$", strrep("a", 22), "ABCDEFGHIJKLMNOPQRSTUVWXYZabcde")
  dotted <- paste0("$2a$04$", strrep("a", 22), "ABCD.FGHIJKLMNOPQRSTUVWXYZabcde")

  keys <- atima2_user_keys(plain)
  expect_identical(keys[[1]], openssl::sha256(openssl::base64_decode("ABCDEFGHIJKLMNOPQRSTUVWXYZab")))
  expect_true(any(vapply(keys, identical, logical(1), openssl::sha256(raw(0)))))

  keys <- atima2_user_keys(dotted)
  expect_true(any(vapply(keys, identical, logical(1), openssl::sha256(raw(0)))))
  expect_true(any(vapply(keys, identical, logical(1), openssl::sha256(openssl::base64_decode("ABCD")))))

  expect_null(atima2_base64("ABC"))
  expect_null(atima2_base64("AB.D"))
  expect_identical(atima2_base64("QUJD"), charToRaw("ABC"))
})


test_that("the adapter verifies passwords and lists an account's projects", {

  con <- legacy_open(legacy_file)
  withr::defer(DBI::dbDisconnect(con))

  expect_null(atima2_verify(con, "ada@example.org", "not her password"))
  expect_null(atima2_verify(con, "ada@example.org", legacy_password("grace")))
  expect_null(atima2_verify(con, "nobody@example.org", legacy_password("ada")))

  ada <- atima2_verify(con, "ada@example.org", legacy_password("ada"))
  expect_identical(ada$user_id, 101L)

  projects <- atima2_projects(con, ada)
  expect_identical(vapply(projects, function (p) p$id, ""),    c("11", "12", "17"))
  expect_identical(vapply(projects, function (p) p$title, ""), c("Gut study", "Fractions", "Broken"))
  expect_true(all(vapply(projects, function (p) p$is_editor, NA)))

  grace <- atima2_projects(con, atima2_verify(con, "grace@example.org", legacy_password("grace")))
  grace <- by_id(grace)
  expect_setequal(names(grace), c("11", "13"))
  expect_false(grace[['11']]$is_editor)
  expect_true(grace[['13']]$is_editor)

  # The account whose user key is the SHA-256 of nothing.
  dot <- atima2_verify(con, "dot@example.org", legacy_password("dot"))
  expect_identical(vapply(atima2_projects(con, dot), function (p) p$title, ""), "Dot's")
})


test_that("a project is rebuilt with the metadata, taxonomy and tree atima 2 kept", {

  con <- legacy_open(legacy_file)
  withr::defer(DBI::dbDisconnect(con))

  ada      <- atima2_verify(con, "ada@example.org", legacy_password("ada"))
  projects <- by_id(atima2_projects(con, ada))
  dir      <- withr::local_tempdir()

  fetched <- atima2_fetch(con, projects[['11']], dir)

  expect_s3_class(fetched$biom, "rbiom")
  expect_identical(fetched$biom$n_samples, 50L)
  expect_identical(fetched$depth, 1200)
  expect_true(file.exists(fetched$file))

  # Every sample is kept, also the two that atima 2 had no metadata for.
  rebuilt <- as.data.frame(fetched$biom$metadata)
  expect_setequal(rebuilt$.sample, rbiom::hmp50$samples)
  expect_identical(sum(is.na(rebuilt$Edited)), 2L)

  # The column added after upload, and the dates as text.
  expect_true(all(c("Edited", "Collected", "Age", "Body Site") %in% fetched$biom$fields))
  expect_false("Sex" %in% fetched$biom$fields)
  expect_false(is.null(fetched$biom$tree))
  expect_identical(fetched$biom$ranks, rbiom::hmp50$ranks)

  # A file stored as text, and a tree placeholder (`NA`).
  fractions <- atima2_fetch(con, projects[['12']], dir)
  expect_identical(fractions$biom$n_samples, 50L)
  expect_null(fractions$depth)

  err <- expect_error(atima2_fetch(con, projects[['17']], dir), class = "atima_http_error")
  expect_match(conditionMessage(err), "damaged")

  # A wrong stored checksum is no obstacle: real databases have them on
  # objects that decrypt and read correctly.
  grace <- by_id(atima2_projects(con, atima2_verify(con, "grace@example.org", legacy_password("grace"))))
  expect_identical(atima2_fetch(con, grace[['13']], dir)$biom$n_samples, 50L)
})


# The routes ------------------------------------------------------------------

test_that("the import routes are for people with an account", {

  app   <- local_legacy_app(legacy_file)
  guest <- app$sign_in("Guest", is_guest = TRUE)

  for (path in c("/api/legacy/sources", "/api/legacy/offer", "/api/legacy/list", "/api/legacy/start", "/api/legacy/status", "/api/legacy/cancel")) {
    args <- switch(path, "/api/legacy/list" = ada_login(app), "/api/legacy/start" = c(ada_login(app), list(projects = list("11"))), list())
    resp <- guest$post(path, args)
    expect_identical(resp$status, 403L, info = path)
  }

  expect_identical(n_rows(app$DB, "attempts"), 0L)

  user <- app$sign_in("Ada New")
  DBI::dbExecute(app$DB, "UPDATE users SET email = NULL WHERE user_id = ?", params = list(user$user_id))
  expect_identical(response_json(user$post("/api/legacy/sources")), list(sources = list(list(id = app$source, label = "Old ATIMA"))))

  # The account's own address, to start the form with.
  DBI::dbExecute(app$DB, "UPDATE users SET email = 'ada.new@example.org' WHERE user_id = ?", params = list(user$user_id))
  expect_identical(response_json(user$post("/api/legacy/sources"))$email, "ada.new@example.org")

  resp <- user$post("/api/legacy/list", list(source = "nosuchsource", email = "ada@example.org", password = "x"))
  expect_identical(resp$status, 404L)
})


test_that("the session data says whether there is anything to import from", {

  skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")

  s    <- local_open_project()
  conf <- function () response_json(s$post("/api/session/init"))$CONF

  expect_false(conf()$legacy)
  s$REQ$CONFIG$legacy <- legacy_register(c("Old ATIMA" = legacy_file))
  s$app$config        <- s$REQ$CONFIG
  expect_true(response_json(handle_request(fake_request("POST", "/api/session/init", list()), s$app))$CONF$legacy)
})


test_that("the right password lists the old projects and the wrong one does not", {

  app  <- local_legacy_app(legacy_file)
  user <- app$sign_in("Ada New")

  resp <- user$post("/api/legacy/list", list(source = app$source, email = "ada@example.org", password = "wrong"))
  body <- response_json(resp)
  expect_identical(resp$status, 400L)
  expect_identical(body$error$code, "wrong_credentials")
  expect_match(body$error$message, "do not match an account in Old ATIMA")
  expect_match(body$error$message, "4 more times")

  # An address nobody registered is answered in the same words.
  resp <- user$post("/api/legacy/list", list(source = app$source, email = "nobody@example.org", password = "wrong"))
  expect_match(response_json(resp)$error$message, "do not match an account in Old ATIMA")

  # Upper case and spaces around the address do not matter.
  resp <- user$post("/api/legacy/list", list(source = app$source, email = "  ADA@example.org ", password = legacy_password("ada")))
  expect_identical(resp$status, 200L)

  projects <- by_id(response_json(resp)$projects)
  expect_identical(names(projects), c("11", "12", "17"))
  expect_identical(projects[['11']], list(id = "11", title = "Gut study", created = "2021-03-04", level = "editor", status = "new"))
})


test_that("a project is imported once, readable by rbiom, with its old level and date", {

  skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")

  app  <- local_legacy_app(legacy_file)
  ada  <- app$sign_in("Ada New")
  before <- n_rows(app$DB, "projects")

  # Starting returns at once, with everything still to do.
  resp <- ada$post("/api/legacy/start", c(ada_login(app), list(projects = list("11"))))
  body <- response_json(resp)

  expect_identical(resp$status, 200L)
  expect_true(body$active)
  expect_identical(body$source, "Old ATIMA")
  expect_identical(body$projects, list(list(id = "11", title = "Gut study", state = "queued", message = NULL)))
  expect_identical(n_rows(app$DB, "projects"), before)

  # A second batch cannot be started on top of it.
  expect_identical(ada$post("/api/legacy/start", c(ada_login(app), list(projects = list("12"))))$status, 409L)

  body <- ada$wait()

  expect_false(body$active)
  expect_identical(states(body), c(`11` = "imported"))
  expect_identical(n_rows(app$DB, "projects"), before + 1L)

  # Asked for, the status carries the project tree, with the new project in it.
  expect_true("Gut study" %in% vapply(body$tree$private, function (node) node$text, ""))
  expect_null(response_json(ada$post("/api/legacy/status"))$tree)

  record <- DBI::dbGetQuery(app$DB, "SELECT * FROM legacy_imports")
  expect_identical(record$source, app$source)
  expect_identical(record$old_project, "11")
  expect_identical(record$user_id, as.integer(ada$user_id))

  project <- DBI::dbGetQuery(app$DB, "SELECT * FROM projects WHERE project_id = ?", params = list(record$project_id))
  expect_identical(project$title, "Gut study")
  expect_identical(project$created_utc, "2021-03-04 05:06:07")
  expect_identical(project$n_samples, 50L)
  expect_match(project$access_key, "^[a-z0-9]{12}$")
  expect_identical(DBI::dbGetQuery(app$DB, "SELECT is_editor FROM permissions WHERE project_id = ?", params = list(record$project_id))[[1]], 1L)

  biom <- project_biom(app$REQ, record$project_id)
  expect_identical(biom$n_samples, 50L)
  expect_true("Edited" %in% biom$fields)
  expect_false(is.null(biom$tree))

  # The depth atima 2 had the project at: the preparation's, until the
  # user confirms the project's state.
  state <- jsonlite::fromJSON(project$state)
  expect_identical(state$preparation$depth, list(route = "rarefy", depth = 1200L, seed = 0L))
  expect_null(state$confirmed)

  # Opened, it has a detected data type, guessed roles and the old depth
  # as its preparation's, with nothing confirmed, so the browser opens it
  # on the confirmation screen with those guesses (`confirmDue()` in
  # js/actions.js, `fresh` in js/pages/confirm.js).
  # (The test app fakes the summary; this part needs the real one.)
  local_mocked_bindings(with_biom_data = function (REQ, then) {
    file <- biom_path(REQ, REQ[['SESSION']][['bf_id']])
    then(session_biom(REQ, work_summary(worker_ctx(REQ[['CONFIG']]), file)[['data']]))
  })
  perm   <- DBI::dbGetQuery(app$DB, "SELECT permission_id FROM permissions WHERE project_id = ? AND user_id = ?",
                            params = list(record$project_id, ada$user_id))[[1]]
  opened <- response_json(ada$post("/api/tree/select", list(node_id = paste0("P", perm))))$BIOM
  expect_identical(opened$detected$data_type, "counts")
  expect_identical(unlist(opened$detected$roles$group), "Body Site")
  expect_identical(opened$state$data_type, "counts")
  expect_identical(opened$state$preparation$depth, list(route = "rarefy", depth = 1200L, seed = 0L))
  expect_false(opened$state$confirmed)
  expect_null(opened$stored$confirmed)
  expect_true(opened$is_editor)
  expect_match(opened$preparation, "rarefied to 1,200$")

  # Again: no second project.
  expect_identical(states(ada$import(ada_login(app), "11")), c(`11` = "have"))
  expect_identical(n_rows(app$DB, "projects"), before + 1L)
  expect_identical(n_rows(app$DB, "legacy_imports"), 1L)

  listed <- by_id(response_json(ada$post("/api/legacy/list", ada_login(app)))$projects)
  expect_identical(listed[['11']]$status, "have")
  expect_identical(listed[['12']]$status, "new")

  # Projects that are not hers, or do not exist, are not started at all.
  resp <- ada$post("/api/legacy/start", c(ada_login(app), list(projects = list("13", "999"))))
  expect_identical(resp$status, 404L)
  expect_identical(n_rows(app$DB, "attempts"), 0L)
})


test_that("a batch imports several projects, each with its own outcome", {

  skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")

  app <- local_legacy_app(legacy_file)
  ada <- app$sign_in("Ada New")

  # Hers are 11, 12 (values that are not whole numbers) and 17 (damaged);
  # 13 is someone else's and is left out.
  body <- ada$import(ada_login(app), c("11", "12", "13", "17"))

  # Values that are not whole numbers are kept as they are, as for an
  # upload, and the project says what they were detected to be.
  expect_identical(states(body), c(`11` = "imported", `12` = "imported", `17` = "failed"))

  problems <- by_id(body$projects)
  expect_match(problems[['17']]$message, "damaged")
  expect_null(problems[['11']]$message)
  expect_null(problems[['12']]$message)

  expect_identical(n_rows(app$DB, "legacy_imports"), 2L)
  expect_identical(n_rows(app$DB, "attempts"), 0L)

  twelve <- DBI::dbGetQuery(app$DB, "SELECT project_id FROM legacy_imports WHERE old_project = '12'")[[1]]
  biom   <- project_biom(app$REQ, twelve)
  expect_false(all(as.matrix(biom$counts) == round(as.matrix(biom$counts))))
  expect_true(detect_data_type(t(as.matrix(biom$counts))) %in% c("proportions", "abundances"))
})


test_that("the password is forgotten when a batch ends, and a batch can be cancelled", {

  skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")

  app <- local_legacy_app(legacy_file)
  ada <- app$sign_in("Ada New")

  expect_identical(response_json(ada$post("/api/legacy/status")), list(active = FALSE, projects = list()))

  ada$post("/api/legacy/start", c(ada_login(app), list(projects = list("11", "12", "17"))))

  batch <- legacy_batch(app$REQ$LEGACY, ada$user_id)
  expect_s3_class(batch$password, "atima_secret")

  # Cancelled before anything ran: nothing is imported.
  body <- response_json(ada$post("/api/legacy/cancel"))
  expect_false(body$active)
  expect_identical(states(body), c(`11` = "cancelled", `12` = "cancelled", `17` = "cancelled"))
  expect_null(batch$password)

  ada$wait()
  expect_identical(n_rows(app$DB, "legacy_imports"), 0L)

  # One that runs to its end forgets the password too.
  ada$import(ada_login(app), "11")
  expect_null(legacy_batch(app$REQ$LEGACY, ada$user_id)$password)

  # Someone else's batch is their own.
  grace <- app$sign_in("Grace New")
  expect_identical(response_json(grace$post("/api/legacy/status"))$projects, list())
})


test_that("someone else who could open the old project is added to the same one", {

  skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")

  app   <- local_legacy_app(legacy_file)
  ada   <- app$sign_in("Ada New")
  grace <- app$sign_in("Grace New")

  ada$import(ada_login(app), "11")
  project_id <- DBI::dbGetQuery(app$DB, "SELECT project_id FROM legacy_imports")[[1]]
  before     <- n_rows(app$DB, "projects")

  listed <- by_id(response_json(grace$post("/api/legacy/list", grace_login(app)))$projects)
  expect_identical(listed[['11']]$status, "shared")
  expect_identical(listed[['11']]$level, "viewer")

  expect_identical(states(grace$import(grace_login(app), "11")), c(`11` = "added"))
  expect_identical(n_rows(app$DB, "projects"), before)

  perms <- DBI::dbGetQuery(app$DB, "SELECT user_id, is_editor FROM permissions WHERE project_id = ? ORDER BY user_id", params = list(project_id))
  expect_identical(perms$user_id,   as.integer(c(ada$user_id, grace$user_id)))
  expect_identical(perms$is_editor, c(1L, 0L))
})


test_that("a viewer who imports first can only view, and the editor gets it back as editor", {

  skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")

  app   <- local_legacy_app(legacy_file)
  ada   <- app$sign_in("Ada New")
  grace <- app$sign_in("Grace New")

  expect_identical(states(grace$import(grace_login(app), "11")), c(`11` = "imported"))

  project <- DBI::dbGetQuery(app$DB, "SELECT project_id, editors FROM projects WHERE project_id = (SELECT project_id FROM legacy_imports)")
  editor  <- function (user) DBI::dbGetQuery(
    app$DB, "SELECT is_editor FROM permissions WHERE user_id = ? AND project_id = ?", params = list(user$user_id, project$project_id) )[[1]]

  expect_identical(project$editors, "[]")
  expect_identical(editor(grace), 0L)

  expect_identical(states(ada$import(ada_login(app), "11")), c(`11` = "added"))
  expect_identical(editor(ada), 1L)
  expect_identical(n_rows(app$DB, "legacy_imports"), 1L)
})


test_that("a project that cannot be imported is logged under an id, and the batch goes on", {

  skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")

  app  <- local_legacy_app(legacy_file)
  logs <- local_log()
  ada  <- app$sign_in("Ada New")

  # The first project's job breaks in a way nobody planned for.
  calls <- 0L
  real  <- import_biom
  local_mocked_bindings(import_biom = function (...) {
    calls <<- calls + 1L
    if (calls == 1L) stop("something unforeseen")
    real(...)
  })

  body <- ada$import(ada_login(app), c("11", "13"))

  # 13 is not hers; 11 failed.
  expect_identical(states(body), c(`11` = "failed"))
  expect_match(body$projects[[1]]$message, "Error id: [A-Za-z0-9]{8}")
  expect_no_match(body$projects[[1]]$message, "unforeseen")

  failures <- Filter(function (e) e$event == "legacy_import_failed", logs())
  expect_length(failures, 1)
  expect_match(body$projects[[1]]$message, failures[[1]]$id, fixed = TRUE)

  # Nothing was half made, and it works the next time.
  expect_identical(n_rows(app$DB, "legacy_imports"), 0L)
  expect_identical(states(ada$import(ada_login(app), "11")), c(`11` = "imported"))
})


# Offered at sign-in ----------------------------------------------------------

# Note a sign-in of `user` with `email`, as `api_sign_in()` does.
note_sign_in <- function (app, user, email = "ada@example.org") {
  token <- auth_token_find(app$DB, user$session$auth_token)
  legacy_offer_note(app$REQ, token$auth_token_id, user$user_id, email)
}

# A server with sign-in, one public project to land on, and the legacy file.
local_signin_app <- function (env = parent.frame()) {
  local_fake_biom(env)
  REQ <- local_test_req(env)
  add_test_project(REQ$DB, is_public = TRUE)
  REQ$CONFIG$legacy <- legacy_register(c("Old ATIMA" = legacy_file))
  list(REQ = REQ, DB = REQ$DB, app = test_app(REQ))
}

offer_of <- function (user, args = list()) {
  resp <- user$post("/api/legacy/offer", args)
  expect_identical(resp$status, 200L)
  response_json(resp)
}


test_that("someone with a password of their own is offered their old projects, once", {

  s       <- local_signin_app()
  log     <- local_log()
  browser <- test_browser(s$app)
  add_test_account(s$DB, "Ada Lovelace", "ada@example.org")

  # ada had projects 11, 12 and 17 there (15 was deleted, 14 was public).
  resp <- browser$sign_in("ada@example.org")
  expect_identical(response_json(resp), list(signed_in = TRUE, created = FALSE, importing = 0L))
  expect_true(browser$conf()$legacy_offer)

  # No address can be asked about: the route takes none.
  expect_identical(browser$post("/api/legacy/offer", list(email = "grace@example.org"))$status, 400L)

  body <- response_json(browser$post("/api/legacy/offer"))
  expect_identical(body$email, "ada@example.org")
  expect_identical(body$sources, list(list(id = names(s$REQ$CONFIG$legacy), label = "Old ATIMA", count = 3L)))

  # Once per sign-in: asked again, or in another tab, there is nothing.
  expect_identical(response_json(browser$post("/api/legacy/offer"))$sources, list())
  expect_false(test_browser(s$app, browser$session$auth_token)$data$CONF$legacy_offer)

  # Nothing was counted against the wrong-password limit; a wrong password
  # given in the dialog counts as before.
  expect_identical(n_rows(s$DB, "attempts"), 0L)
  wrong <- browser$post("/api/legacy/list", list(source = names(s$REQ$CONFIG$legacy), email = "ada@example.org", password = "a guess"))
  expect_identical(wrong$status, 400L)
  expect_identical(n_rows(s$DB, "attempts"), 2L)

  # The address is not written to the log.
  expect_true(length(log()) > 0)
  expect_false(any(grepl("ada@example.org", readLines(getOption("atima.log")), ignore.case = TRUE)))

  # Signing in again offers it again.
  again <- test_browser(s$app)
  again$sign_in("ada@example.org")
  expect_true(again$conf()$legacy_offer)
  expect_length(response_json(again$post("/api/legacy/offer"))$sources, 1L)

  # No legacy source: nothing is noted.
  s$REQ$CONFIG$legacy <- list()
  s$app$config        <- s$REQ$CONFIG
  browser <- test_browser(s$app)
  browser$sign_in("ada@example.org")
  expect_false(browser$conf()$legacy_offer)
})


# Signing in with an old account ----------------------------------------------

# Let a user's background import run to its end; returns {old id: state}.
import_done <- function (s, browser, seconds = 120) {
  user_id  <- browser$conf()$user_id
  deadline <- Sys.time() + seconds
  while (legacy_active(legacy_batch(s$REQ$LEGACY, user_id))) {
    later::run_now(timeoutSecs = 0.05)
    if (Sys.time() > deadline) stop("The import did not finish.")
  }
  later::run_now()
  states(response_json(browser$post("/api/legacy/status")))
}

test_that("an atima 2 account signs in here, and its projects come over by themselves", {

  skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")

  s       <- local_signin_app()
  log     <- local_log()
  browser <- test_browser(s$app)
  guest   <- browser$data$CONF$user_id
  mine    <- add_test_project(s$DB, guest, "Uploaded as a guest")$project_id

  # A wrong password makes nothing, and is answered as for no account.
  wrong  <- browser$sign_in("ada@example.org", "a guess")
  nobody <- browser$sign_in("nobody@example.org", "a guess")
  expect_identical(wrong$status, 400L)
  expect_identical(response_json(wrong)$error$message, response_json(nobody)$error$message)
  expect_identical(n_rows(s$DB, "users"), 1L)

  resp <- browser$sign_in(" Ada@Example.org", legacy_password("ada"))
  expect_identical(resp$status, 200L)
  expect_identical(response_json(resp), list(signed_in = TRUE, created = TRUE, importing = 3L))

  # The account has what it had there, and the old password works on.
  conf <- browser$conf()
  expect_false(conf$is_guest)
  expect_identical(conf$full_name, "ada Example")
  details <- response_json(browser$post("/api/account/details"))
  expect_identical(details, list(full_name = "ada Example", affiliation = "Analytical Engines", email = "ada@example.org", has_password = TRUE))
  stored <- db_query(s$DB, "SELECT password FROM users WHERE user_id = ?", "T1", list(conf$user_id))
  expect_true(password_matches(legacy_password("ada"), stored))

  # What the guest had is hers.
  expect_identical(project_access(s$DB, mine, conf$user_id), "editor")

  # Two projects arrive; the third is damaged.
  expect_identical(import_done(s, browser), c(`11` = "imported", `12` = "imported", `17` = "failed"))
  titles <- db_query(s$DB, "SELECT title FROM projects JOIN permissions USING (project_id) WHERE user_id = ? ORDER BY title", "T2", list(conf$user_id))
  expect_identical(titles, c("Fractions", "Gut study", "Uploaded as a guest"))

  # Nothing is left to do, nor to offer, at the next sign-in: not even what
  # she deleted here since, or what could not be read.
  db_query(s$DB, "UPDATE projects SET deleted_utc = CURRENT_TIMESTAMP WHERE title = 'Fractions'", "T3")
  again <- test_browser(s$app)
  expect_identical(response_json(again$sign_in("ada@example.org", legacy_password("ada"))), list(signed_in = TRUE, created = FALSE, importing = 0L))
  expect_false(again$conf()$legacy_active %||% FALSE)
  expect_identical(response_json(again$post("/api/legacy/offer"))$sources, list())
  expect_identical(n_rows(s$DB, "legacy_imports"), 2L)

  # Sharing carries over: grace could view project 11.
  grace <- test_browser(s$app)
  expect_identical(response_json(grace$sign_in("grace@example.org", legacy_password("grace")))$importing, 2L)
  expect_identical(import_done(s, grace), c(`13` = "imported", `11` = "added"))

  # Neither password nor address is in the log, and nothing is counted but
  # the two wrong guesses.
  text <- paste(readLines(getOption("atima.log")), collapse = "\n")
  for (word in c(legacy_password("ada"), legacy_password("grace"), "ada@example.org"))
    expect_no_match(text, word, fixed = TRUE)
  expect_identical(n_rows(s$DB, "attempts"), 6L)
})


test_that("an import that a restart cut short goes on at the next sign-in", {

  skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")

  s       <- local_signin_app()
  browser <- test_browser(s$app)
  expect_identical(response_json(browser$sign_in("ada@example.org", legacy_password("ada")))$importing, 3L)

  # The restart: whatever was running is forgotten.
  while (!later::loop_empty() && n_rows(s$DB, "legacy_imports") == 0) later::run_now(0.05)
  batch <- legacy_batch(s$REQ$LEGACY, browser$conf()$user_id)
  for (id in names(batch$items)) if (batch$items[[id]]$state == "queued") batch$items[[id]]$state <- "lost"
  while (!later::loop_empty()) later::run_now(0.05)
  rm(list = ls(s$REQ$LEGACY), envir = s$REQ$LEGACY)
  done <- n_rows(s$DB, "legacy_imports")
  expect_lt(done, 2L)

  again <- test_browser(s$app)
  expect_identical(response_json(again$sign_in("ada@example.org", legacy_password("ada"))), list(signed_in = TRUE, created = FALSE, importing = 3L - done))
  import_done(s, again)
  expect_identical(n_rows(s$DB, "legacy_imports"), 2L)
})


test_that("cancelled projects do not come back at the next sign-in", {

  s       <- local_signin_app()
  browser <- test_browser(s$app)
  browser$sign_in("ada@example.org", legacy_password("ada"))
  expect_identical(states(response_json(browser$post("/api/legacy/cancel"))), c(`11` = "cancelled", `12` = "cancelled", `17` = "cancelled"))

  again <- test_browser(s$app)
  expect_identical(response_json(again$sign_in("ada@example.org", legacy_password("ada")))$importing, 0L)
})


test_that("an old account without projects, and one whose projects cannot be unlocked, sign in too", {

  s <- local_signin_app()

  fresh <- test_browser(s$app)
  expect_identical(response_json(fresh$sign_in("new@example.org", legacy_password("new"))), list(signed_in = TRUE, created = TRUE, importing = 0L))
  expect_identical(fresh$conf()$full_name, "new Example")

  # The private key does not open: the account comes over, its projects not.
  broken <- withr::local_tempfile(fileext = ".sqlite")
  file.copy(legacy_file, broken)
  con <- DBI::dbConnect(RSQLite::SQLite(), broken)
  DBI::dbExecute(con, "UPDATE users SET private_key = (SELECT private_key FROM users WHERE email = 'ada@example.org') WHERE email = 'grace@example.org'")
  # ...and a file from an earlier legacy_convert(), without names.
  DBI::dbExecute(con, "ALTER TABLE users DROP COLUMN full_name")
  DBI::dbExecute(con, "ALTER TABLE users DROP COLUMN affiliation")
  DBI::dbDisconnect(con)
  s$REQ$CONFIG$legacy <- legacy_register(c("Old ATIMA" = broken))
  s$app$config        <- s$REQ$CONFIG

  grace <- test_browser(s$app)
  expect_identical(response_json(grace$sign_in("grace@example.org", legacy_password("grace"))), list(signed_in = TRUE, created = TRUE, importing = 0L))
  expect_identical(grace$conf()$full_name, "grace")
})


test_that("registering or resetting the password says what becomes of an old account", {

  s       <- local_signin_app()
  box     <- local_mailbox()
  browser <- test_browser(s$app)

  browser$post("/api/account/register", list(email = "ada@example.org", full_name = "Ada L", affiliation = "Elsewhere", password = test_password))
  expect_match(box$last()$text, "also has an account in Old ATIMA")

  # The old password is forgotten: a new one, with the old name.
  browser$post("/api/account/forgot", list(email = "ada@example.org"))
  expect_match(box$last()$text, "You have an account in Old ATIMA")
  link <- box$link()
  expect_identical(link$page, "reset")
  resp <- browser$post("/api/account/reset", list(token = link$token, password = test_password))
  expect_identical(response_json(resp), list(signed_in = TRUE, created = TRUE, importing = 0L))
  expect_identical(browser$conf()$full_name, "ada Example")

  # Her projects are locked with the old one, which is asked for.
  expect_identical(response_json(browser$post("/api/legacy/offer"))$sources[[1]]$count, 3L)
})


test_that("the offer counts only projects the person does not have here yet", {

  app <- local_legacy_app(legacy_file)
  ada <- app$sign_in("Ada New")
  src <- app$REQ$CONFIG$legacy[[1]]

  # An address with no account there, or one that cannot be read.
  note_sign_in(app, ada, "nobody@example.org")
  expect_identical(offer_of(ada)$sources, list())
  expect_null(legacy_lookup(list(path = tempfile(), format = "atima2"), "owned", "ada@example.org"))

  # Project 11 imported by ada, 12 imported by someone else and shared with
  # her: only 17 is left.
  have <- function (old, owner) {
    project <- add_test_project(app$DB, owner, title = paste("Imported", old))
    db_insert(app$DB, "legacy_imports", "T", source = src$id, old_project = old, project_id = project$project_id, user_id = owner)
    project$project_id
  }
  have("11", ada$user_id)
  other  <- app$sign_in("Someone Else")
  shared <- have("12", other$user_id)

  note_sign_in(app, ada)
  expect_identical(offer_of(ada)$sources[[1]]$count, 2L)

  update_permissions(app$DB, ada$user_id, shared, "view")
  note_sign_in(app, ada)
  expect_identical(offer_of(ada)$sources[[1]]$count, 1L)

  have("17", ada$user_id)
  note_sign_in(app, ada)
  expect_identical(offer_of(ada), list(sources = list()))
})


test_that("no offer after \"Don't ask again\", or while an import runs", {

  app <- local_legacy_app(legacy_file)
  ada <- app$sign_in("Ada New")

  # Someone else's note is not this session's.
  grace <- app$sign_in("Grace New")
  note_sign_in(app, grace, "grace@example.org")
  expect_identical(offer_of(ada)$sources, list())
  expect_identical(offer_of(grace)$sources[[1]]$count, 2L)

  # An import of hers is running.
  batch <- new.env()
  batch$items <- list(`11` = list(id = "11", title = "Gut study", state = "queued"))
  app$REQ$LEGACY[[as.character(ada$user_id)]] <- batch
  note_sign_in(app, ada)
  expect_identical(offer_of(ada)$sources, list())
  rm(list = as.character(ada$user_id), envir = app$REQ$LEGACY)

  # "Don't ask again" is the account's preference, and nothing else is.
  expect_identical(ada$post("/api/prefs/set", list(key = "legacy_offer", value = "sometimes"))$status, 400L)
  expect_identical(ada$post("/api/prefs/set", list(key = "legacy_offer", value = "never"))$status, 200L)
  note_sign_in(app, ada)
  expect_identical(offer_of(ada)$sources, list())

  # Taken back, the next sign-in offers it again.
  ada$post("/api/prefs/set", list(key = "legacy_offer", value = NULL))
  note_sign_in(app, ada)
  expect_identical(offer_of(ada)$sources[[1]]$count, 3L)
})


# The limit on wrong passwords ------------------------------------------------

test_that("five wrong passwords lock the person out for a while", {

  app  <- local_legacy_app(legacy_file)
  ada  <- app$sign_in("Ada New")
  wrong <- list(source = app$source, email = "ada@example.org", password = "a guess")

  for (i in 1:5) expect_identical(ada$post("/api/legacy/list", wrong)$status, 400L)

  expect_match(response_json(ada$post("/api/legacy/list", wrong))$error$message, "Too many wrong passwords")

  # Even the right password, and a different old account, must wait.
  resp <- ada$post("/api/legacy/list", ada_login(app))
  expect_identical(resp$status, 429L)
  expect_match(response_json(resp)$error$message, "wait 1[45] minutes")
  expect_identical(ada$post("/api/legacy/list", grace_login(app))$status, 429L)
  expect_identical(ada$post("/api/legacy/start", c(ada_login(app), list(projects = list("11"))))$status, 429L)

  # Refused requests are not counted on top.
  expect_identical(n_rows(app$DB, "attempts"), 10L)

  # The old account is locked for everyone, whoever asks.
  other <- app$sign_in("Someone Else")
  expect_identical(other$post("/api/legacy/list", ada_login(app))$status, 429L)
  expect_identical(other$post("/api/legacy/list", grace_login(app))$status, 200L)

  # Fifteen minutes later.
  DBI::dbExecute(app$DB, "UPDATE attempts SET attempt_utc = datetime('now', '-16 minutes')")
  expect_identical(ada$post("/api/legacy/list", ada_login(app))$status, 200L)
})


test_that("a right password is not counted, and old counts are forgotten", {

  app <- local_legacy_app(legacy_file)
  ada <- app$sign_in("Ada New")

  for (i in 1:4)
    ada$post("/api/legacy/list", list(source = app$source, email = "ada@example.org", password = "a guess"))

  expect_identical(n_rows(app$DB, "attempts"), 8L)

  for (i in 1:3) expect_identical(ada$post("/api/legacy/list", ada_login(app))$status, 200L)
  expect_identical(n_rows(app$DB, "attempts"), 8L)

  # No email address is kept, only a hash of it.
  subjects <- DBI::dbGetQuery(app$DB, "SELECT DISTINCT subject FROM attempts")[[1]]
  expect_true(all(grepl("^(user:[0-9]+|account:[0-9a-f]{64})$", subjects)))

  DBI::dbExecute(app$DB, "UPDATE attempts SET attempt_utc = datetime('now', '-2 days')")
  ada$post("/api/legacy/list", ada_login(app))
  expect_identical(n_rows(app$DB, "attempts"), 0L)
})


# Secrets ---------------------------------------------------------------------

test_that("a secret does not print, deparse or convert to text", {

  s <- secret("hunter2-old-password")

  expect_identical(reveal(s), "hunter2-old-password")
  expect_no_match(paste(capture.output(print(s)), collapse = " "), "hunter2")
  expect_no_match(paste(deparse(s), collapse = " "), "hunter2")
  expect_no_match(paste(deparse(list(password = s)), collapse = " "), "hunter2")
  expect_no_match(paste(format_calls(list(as.call(list(as.name("f"), password = s)))), collapse = " "), "hunter2")
  expect_error(reveal("hunter2-old-password"))

  spec <- arg_secret(min = 1L, max = 20L)
  expect_s3_class(spec$check("abc"), "atima_secret")
  expect_identical(reveal(spec$check("  spaces kept  ")), "  spaces kept  ")
  expect_error(spec$check(""), "at least")
  err <- expect_error(spec$check(strrep("x", 21)), "at most")
  expect_no_match(conditionMessage(err), "xxxx")
})


test_that("nothing secret reaches the log, the database or a file", {

  skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")

  app  <- local_legacy_app(legacy_file)
  logs <- local_log()
  ada  <- app$sign_in("Ada New")

  ada$post("/api/legacy/list",   list(source = app$source, email = "ada@example.org", password = "a-wrong-guess-77"))
  ada$post("/api/legacy/list",   ada_login(app))
  ada$import(ada_login(app), c("11", "17"))

  # A failure inside the adapter: the account's private key is unreadable.
  broken <- withr::local_tempfile(fileext = ".sqlite")
  file.copy(legacy_file, broken)
  con <- DBI::dbConnect(RSQLite::SQLite(), broken)
  DBI::dbExecute(con, "UPDATE users SET private_key = 'bm90IGEga2V5' WHERE email = 'grace@example.org'")
  DBI::dbExecute(con, "UPDATE meta SET value = 'brokensource' WHERE key = 'source_id'")
  DBI::dbDisconnect(con)

  app$REQ$CONFIG$legacy <- c(app$REQ$CONFIG$legacy, legacy_register(c(Broken = broken)))

  # A 500 logs the call stack, which here starts in this test: keep the
  # values out of the call itself, as they are in a real request.
  args <- list(source = "brokensource", email = "grace@example.org", password = legacy_password("grace"))
  resp <- ada$post("/api/legacy/list", args)
  expect_identical(resp$status, 500L)
  expect_match(response_json(resp)$error$message, "could not be read")

  secrets <- c(legacy_password("ada"), legacy_password("grace"), "a-wrong-guess-77", "ada@example.org", "grace@example.org")
  absent  <- function (text, where) {
    for (s in secrets) expect_false(grepl(s, text, fixed = TRUE), info = paste(s, "in", where))
  }

  entries <- logs()
  expect_gt(length(entries), 5)
  expect_true(any(vapply(entries, function (e) identical(e$event, "legacy_import"), NA)))
  absent(paste(vapply(entries, function (e) as.character(jsonlite::toJSON(e, auto_unbox = TRUE)), ""), collapse = "\n"), "the log")

  for (table in DBI::dbListTables(app$DB))
    absent(paste(unlist(DBI::dbGetQuery(app$DB, sprintf("SELECT * FROM %s", table))), collapse = "\n"), paste("table", table))

  # Every file the server keeps or left behind, the database's among them.
  files <- list.files(c(app$REQ$CONFIG$data_dir, app$REQ$CONFIG$temp_dir), recursive = TRUE, full.names = TRUE)
  expect_true(any(grepl("sqlite.db", files, fixed = TRUE)))

  for (file in files) {
    bytes <- readBin(file, "raw", file.size(file))
    for (s in secrets)
      expect_length(grepRaw(charToRaw(s), bytes, fixed = TRUE), 0)
  }
})


# Through real worker processes -----------------------------------------------

test_that("a batch runs in a worker process", {

  skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")

  pool <- local_test_pool(workers = 1L, time_limit = 60)
  app  <- local_legacy_app(legacy_file, pool = pool)
  ada  <- app$sign_in("Ada New")

  resp <- ada$post("/api/legacy/list", list(source = app$source, email = "ada@example.org", password = "wrong"))
  expect_identical(resp$status, 400L)

  expect_identical(states(ada$import(ada_login(app), "11")), c(`11` = "imported"))
  expect_identical(project_biom(app$REQ, DBI::dbGetQuery(app$DB, "SELECT project_id FROM legacy_imports")[[1]])$n_samples, 50L)
})
