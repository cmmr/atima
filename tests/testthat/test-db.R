# The database layer: connection settings, schema migrations, transactions
# and the query helpers.


# A data directory holding a database exactly as atima 5.0.x left it.
local_legacy_data_dir <- function (env = parent.frame()) {

  data_dir <- withr::local_tempdir(pattern = "atima_legacy_", .local_envir = env)

  old <- DBI::dbConnect(RSQLite::SQLite(), file.path(data_dir, "sqlite.db"))
  for (sql in sql_statements(test_path("fixtures", "atima-5.0.sql")))
    DBI::dbExecute(old, sql)
  DBI::dbDisconnect(old)

  data_dir
}

latest_version <- function () max(db_migrations()$version)


# Connection ------------------------------------------------------------------

test_that("db_open sets the connection up for a long-lived server", {

  REQ <- local_test_req()
  DB  <- REQ$DB

  expect_identical(DBI::dbGetQuery(DB, "PRAGMA journal_mode")[[1]], "wal")
  expect_identical(as.integer(DBI::dbGetQuery(DB, "PRAGMA foreign_keys")[[1]]), 1L)
  expect_identical(as.integer(DBI::dbGetQuery(DB, "PRAGMA busy_timeout")[[1]]), 5000L)
})


# Fresh install ---------------------------------------------------------------

test_that("a new database gets the latest schema and no placeholder rows", {

  REQ <- local_test_req()
  DB  <- REQ$DB

  expect_identical(db_version(DB), latest_version())

  expect_setequal(
    DBI::dbListTables(DB),
    c("account_tokens", "app_changes", "app_grants", "app_tokens", "app_uploads",
      "auth_tokens", "biom_files", "bundled_projects", "collections", "drafts", "errors", "guest_starts", "last_access",
      "attempts", "mcp_sessions", "legacy_imports", "legacy_seen", "page_visits", "permissions", "projects", "report_items", "sessions", "star_choices", "stars", "user_prefs", "users", "workflow_runs",
      "usage_arrivals", "usage_daily", "usage_daily_actions", "usage_daily_arrivals", "usage_events",
      "usage_hours", "usage_people", "usage_person_days", "usage_requests", "usage_visitors") )

  for (table in DBI::dbListTables(DB))
    expect_identical(
      DBI::dbGetQuery(DB, sprintf("SELECT COUNT(*) FROM %s", table))[[1]], 0L, info = table )

  expect_true(db_is_empty(DB))

  # No backup is made of a database that held nothing.
  expect_length(list.files(REQ$CONFIG$data_dir, pattern = "\\.bak$"), 0)
})


test_that("the schema has the public-project columns, delete rules and indexes", {

  REQ    <- local_test_req()
  schema <- db_schema_summary(REQ$DB)

  expect_true(all(c("public_key", "public_collection_id") %in% schema$projects$columns$name))

  # An account is an email address and a password; nothing is left of 5.0's
  # second password, nor of sign-in through a provider.
  expect_true(all(c("email", "password", "is_local") %in% schema$users$columns$name))
  expect_false(any(c("alt_password", "n_attempts", "locked_utc", "issuer", "sub") %in% schema$users$columns$name))
  expect_true("expires_utc" %in% schema$auth_tokens$columns$name)

  unique_index <- function (table, columns) {
    idx <- schema[[table]]$indexes
    any(idx$columns == columns & idx$unique == 1)
  }
  expect_true(unique_index("users", "email"))
  expect_true(unique_index("projects", "access_key"))
  expect_true(unique_index("projects", "public_key"))
  expect_true(unique_index("account_tokens", "token_sha"))

  rule <- function (table, from) {
    fk <- schema[[table]]$foreign_keys
    fk$on_delete[fk$from == from]
  }

  # Every foreign key says what happens when its target is deleted.
  for (table in names(schema))
    expect_false(any(schema[[table]]$foreign_keys$on_delete == "NO ACTION"), info = table)

  expect_identical(rule("permissions", "user_id"),         "CASCADE")
  expect_identical(rule("permissions", "project_id"),      "CASCADE")
  expect_identical(rule("permissions", "collection_id"),   "SET NULL")
  expect_identical(rule("permissions", "grantor_user_id"), "SET NULL")
  expect_identical(rule("drafts",      "project_id"),      "CASCADE")
  expect_identical(rule("projects",    "bf_id"),           "RESTRICT")
  expect_identical(rule("drafts",      "bf_id"),           "RESTRICT")
  expect_identical(rule("sessions",    "user_id"),         "SET NULL")
  expect_identical(rule("sessions",    "draft_id"),        "SET NULL")
  expect_identical(rule("collections", "user_id"),         "CASCADE")

  # Every foreign key column is the first column of some index.
  for (table in names(schema)) {
    indexed <- sub(",.*$", "", schema[[table]]$indexes$columns)
    for (column in schema[[table]]$foreign_keys$from)
      if (column != "bf_id")
        expect_true(column %in% indexed, info = paste(table, column))
  }
})


test_that("foreign keys are enforced and deletes cascade", {

  REQ   <- local_test_req()
  DB    <- REQ$DB
  ada   <- add_test_user(DB, "Ada Lovelace")
  coll  <- create_collection(DB, ada, NULL, "My studies")
  proj  <- add_test_project(DB, ada, collection_id = coll)
  sess  <- add_test_session(DB, ada, proj$project_id)

  count <- function (table) DBI::dbGetQuery(DB, sprintf("SELECT COUNT(*) FROM %s", table))[[1]]

  # Rows cannot point at things that do not exist.
  expect_error(
    db_insert(DB, "permissions", "Test1", user_id = 999L, project_id = proj$project_id),
    class = "atima_db_error" )

  # A BIOM file in use cannot be deleted.
  expect_error(db_query(DB, "DELETE FROM biom_files", "Test2"), class = "atima_db_error")

  # Deleting a collection keeps the project, at the top level.
  db_query(DB, "DELETE FROM collections WHERE collection_id = ?", "Test3", list(coll))
  expect_true(is.na(db_query(DB, "SELECT collection_id FROM permissions", "Test4")))

  # Deleting the user removes what was theirs; the session row survives
  # without a user, and the project itself is left for the cleanup job.
  db_query(DB, "DELETE FROM users WHERE user_id = ?", "Test5", list(ada))
  expect_identical(count("permissions"), 0L)
  expect_identical(count("auth_tokens"), 0L)
  expect_identical(count("projects"),    1L)
  session <- db_query(DB, "SELECT user_id, auth_token_id, draft_id FROM sessions", "Test6")
  expect_true(is.na(session$user_id))
  expect_true(is.na(session$auth_token_id))
  expect_false(is.na(session$draft_id))

  # Deleting the project removes its drafts.
  db_query(DB, "DELETE FROM projects", "Test7")
  expect_identical(count("drafts"), 0L)
  expect_true(is.na(db_query(DB, "SELECT draft_id FROM sessions", "Test8")))
})


# Upgrade from 5.0.x ----------------------------------------------------------

test_that("a 5.0.x database is upgraded in place", {

  data_dir <- local_legacy_data_dir()
  DB       <- db_open(data_dir)
  withr::defer(db_close(DB))

  q <- function (sql) DBI::dbGetQuery(DB, sql)

  expect_identical(db_version(DB), latest_version())
  expect_identical(nrow(q("PRAGMA foreign_key_check")), 0L)
  expect_false(any(startsWith(DBI::dbListTables(DB), "migration_")))

  # Placeholder rows are gone; real rows are kept.
  expect_identical(q("SELECT user_id FROM users ORDER BY user_id")[[1]], 1001:1003)
  expect_identical(q("SELECT biom_file_id FROM biom_files ORDER BY 1")[[1]], 1:3)
  expect_identical(q("SELECT project_id FROM projects ORDER BY 1")[[1]], 10001:10003)
  expect_identical(q("SELECT email FROM users WHERE user_id = 1001")[[1]], "ada@example.org")
  expect_identical(q("SELECT n_views FROM projects WHERE project_id = 10001")[[1]], 12L)

  # "User 0" permissions made a project public, with its place in the tree.
  # A public project now goes by its old address as its public key, and has
  # a new random private key. A private project with a long key keeps it.
  projects <- q("SELECT project_id, access_key, public_key, public_collection_id FROM projects ORDER BY 1")
  expect_identical(projects$public_key, c("hmp50", NA, "toplevel"))
  expect_identical(projects$public_collection_id, c(4L, NA, NA))
  expect_identical(projects$access_key[[2]], "Xk3pQ9wLm2Za")
  expect_match(projects$access_key[c(1, 3)], "^[a-z0-9]{12}$")
  expect_identical(anyDuplicated(projects$access_key), 0L)

  # Accounts keep their rows, but have no password to sign in with yet.
  users <- q("SELECT user_id, password, is_guest, is_admin FROM users ORDER BY 1")
  expect_identical(users$is_guest, c(0L, 0L, 1L))
  expect_identical(users$is_admin, c(1L, 0L, 0L))
  expect_true(all(is.na(users$password)))

  # The cookie of a password account stops working; a guest's now expires.
  tokens <- q("SELECT auth_token_id, user_id, expires_utc FROM auth_tokens")
  expect_identical(tokens$user_id, 1003L)
  expect_gt(as.numeric(as.POSIXct(tokens$expires_utc, tz = "UTC")), as.numeric(Sys.time()) + 29 * 86400)

  # "User 0" collections became public collections.
  collections <- q("SELECT collection_id, user_id, parent_collection_id FROM collections ORDER BY 1")
  expect_identical(collections$user_id, c(NA, 1001L, 1002L, NA))
  expect_identical(collections$parent_collection_id, c(NA, NA, NA, 1L))

  # Real grants are kept; user 0's and the one for a missing user are not.
  # Dangling optional references are cleared.
  permissions <- q("SELECT * FROM permissions ORDER BY permission_id")
  expect_identical(permissions$permission_id,   c(2L, 3L, 5L, 7L))
  expect_identical(permissions$user_id,         c(1001L, 1002L, 1001L, 1003L))
  expect_identical(permissions$collection_id,   c(2L, 3L, NA, NA))
  expect_identical(permissions$is_editor,       c(1L, 0L, 1L, 0L))
  expect_identical(permissions$grantor_user_id, c(NA, 1001L, NA, NA))

  expect_identical(q("SELECT draft_id FROM drafts ORDER BY 1")[[1]], 1:2)

  sessions <- q("SELECT * FROM sessions ORDER BY session_id")
  expect_identical(sessions$session_key,   c("1abcdefgh", "2abcdefgh"))
  expect_identical(sessions$user_id,       c(1001L, 1003L))
  expect_identical(sessions$auth_token_id, c(NA_integer_, NA_integer_))
  expect_false(is.na(sessions$logout_utc[[1]]))
  expect_identical(sessions$draft_id,      c(2L, NA))

  last_access <- q("SELECT * FROM last_access")
  expect_identical(last_access$user_id,    1001L)
  expect_identical(last_access$is_starred, 1L)
  expect_identical(last_access$viewed_utc, "2025-03-01 10:00:00")

  # The permission rules give the same answers as before the upgrade.
  expect_identical(project_access(DB, 10001L, 1003L), "viewer")   # public
  expect_identical(project_access(DB, 10001L, 1002L), "viewer")   # public
  expect_identical(project_access(DB, 10001L, 1001L), "editor")   # public + admin
  expect_identical(project_access(DB, 10002L, 1001L), "editor")
  expect_identical(project_access(DB, 10002L, 1002L), "viewer")
  expect_identical(project_access(DB, 10002L, 1003L), "none")
  expect_identical(project_access(DB, 10002L, NULL),  "none")
})


test_that("the upgrade from version 3 drops old passwords and replaces guessable private keys", {

  data_dir <- withr::local_tempdir(pattern = "atima_v3_")
  DB       <- DBI::dbConnect(RSQLite::SQLite(), file.path(data_dir, "sqlite.db"))
  withr::defer(DBI::dbDisconnect(DB))

  # A version 3 database, as step 4 left it, with what version 4 changes.
  db_migrate(DB, data_dir, db_migrations()[1:3, ])
  expect_identical(db_version(DB), 3L)

  run <- function (sql) DBI::dbExecute(DB, sql)
  q   <- function (sql) DBI::dbGetQuery(DB, sql)

  run("INSERT INTO users (user_id, full_name, email, password, alt_password, n_attempts, is_guest) VALUES (1, 'Ada Lovelace', 'ada@example.org', 'a-stored-password-hash', 'a-reset-password-hash', 2, 0)")
  run("INSERT INTO users (user_id, full_name, email, is_guest) VALUES (2, 'Ada Lovelace', 'ada+2@example.org', 0)")
  run("INSERT INTO users (user_id, full_name) VALUES (3, 'Guest 3')")
  run("INSERT INTO biom_files (biom_file_id, file, hash) VALUES (1, 'a.biom', 'a')")

  keys <- c(short = "abcd", eleven = "elevenchars", long = "Xk3pQ9wLm2Za", custom = "my-long-custom-key", public = "hmp50")
  for (i in seq_along(keys))
    run(sprintf(
      "INSERT INTO projects (project_id, title, orig_bf_id, full_bf_id, rare_bf_id, access_key, is_public) VALUES (%i, 'P', 1, 1, 1, '%s', %i)",
      i, keys[[i]], names(keys)[[i]] == "public" ))

  run("INSERT INTO permissions (user_id, project_id) VALUES (1, 1)")
  run("INSERT INTO auth_tokens (auth_token_id, auth_token_sha, user_id) VALUES (1, 'sha-user', 1)")
  run("INSERT INTO auth_tokens (auth_token_id, auth_token_sha, user_id) VALUES (2, 'sha-guest', 3)")

  db_migrate(DB, data_dir)
  expect_identical(db_version(DB), latest_version())

  # Every row is still there; the old passwords are not, anywhere.
  users <- q("SELECT * FROM users ORDER BY user_id")
  expect_identical(users$full_name, c("Ada Lovelace", "Ada Lovelace", "Guest 3"))
  expect_identical(users$email, c("ada@example.org", "ada+2@example.org", NA))
  expect_true(all(is.na(users$password)))
  expect_false(any(grepl("alt_password|attempts|locked", names(users))))
  expect_identical(q("SELECT user_id FROM permissions")[[1]], 1L)

  # The hashes are kept in the backup, for claiming the account later.
  backup <- list.files(data_dir, pattern = "^sqlite\\.db\\.v3\\..*\\.bak$", full.names = TRUE)
  expect_length(backup, 1)
  old <- DBI::dbConnect(RSQLite::SQLite(), backup)
  withr::defer(DBI::dbDisconnect(old))
  expect_identical(DBI::dbGetQuery(old, "SELECT password FROM users WHERE user_id = 1")[[1]], "a-stored-password-hash")

  # An email address is one account's.
  expect_error(run("UPDATE users SET email = 'ada@example.org' WHERE user_id = 2"), "UNIQUE")

  # Private keys shorter than twelve characters were replaced; longer ones,
  # which old links may use, were kept. The public project's address is now
  # its public key, and it has a private key like everyone else.
  projects <- q("SELECT access_key, public_key FROM projects ORDER BY project_id")
  expect_identical(projects$public_key, c(NA, NA, NA, NA, "hmp50"))
  expect_identical(projects$access_key[3:4], c("Xk3pQ9wLm2Za", "my-long-custom-key"))
  expect_match(projects$access_key[c(1, 2, 5)], "^[a-z0-9]{12}$")
  expect_false(any(projects$access_key %in% keys[c("short", "eleven", "public")]))
  expect_identical(anyDuplicated(projects$access_key), 0L)

  # Only the guest is still signed in.
  expect_identical(q("SELECT user_id FROM auth_tokens")[[1]], 3L)
})


test_that("an upgraded database has the same schema as a new one", {

  fresh    <- local_test_req()
  upgraded <- db_open(local_legacy_data_dir())
  withr::defer(db_close(upgraded))

  expect_identical(db_schema_summary(upgraded), db_schema_summary(fresh$DB))
})


test_that("the old database is backed up before it is upgraded", {

  data_dir <- local_legacy_data_dir()
  db_close(db_open(data_dir))

  backup <- list.files(data_dir, pattern = "^sqlite\\.db\\.v0\\..*\\.bak$", full.names = TRUE)
  expect_length(backup, 1)

  # The backup is the database as it was, unclaimed atima 2 data included.
  old <- DBI::dbConnect(RSQLite::SQLite(), backup)
  withr::defer(DBI::dbDisconnect(old))

  expect_identical(as.integer(DBI::dbGetQuery(old, "PRAGMA user_version")[[1]]), 0L)
  expect_identical(DBI::dbGetQuery(old, "SELECT COUNT(*) FROM migration_objects")[[1]], 1L)
  expect_identical(DBI::dbGetQuery(old, "SELECT COUNT(*) FROM users WHERE user_id = 0")[[1]], 1L)

  # Opening an up-to-date database changes nothing and makes no new backup.
  DB <- db_open(data_dir)
  withr::defer(db_close(DB))
  expect_identical(db_version(DB), latest_version())
  expect_length(list.files(data_dir, pattern = "\\.bak$"), 1)
})


test_that("the upgrade to version 20 gives every email address one account", {

  data_dir <- withr::local_tempdir()
  DB <- DBI::dbConnect(RSQLite::SQLite(), file.path(data_dir, "sqlite.db"))
  withr::defer(DBI::dbDisconnect(DB))
  run <- function (sql) DBI::dbExecute(DB, sql)
  q   <- function (sql) DBI::dbGetQuery(DB, sql)

  db_migrate(DB, data_dir, db_migrations()[1:19, ])

  user <- function (id, name, email, issuer, sub, guest = 0, seen = "2026-01-01 00:00:00") DBI::dbExecute(
    DB, "INSERT INTO users (user_id, full_name, email, issuer, sub, is_guest, is_admin, seen_utc) VALUES (?, ?, ?, ?, ?, ?, 0, ?)",
    params = list(id, name, email, issuer, sub, guest, seen) )

  user(1, "Local user",    NA,                  "local",               "owner")
  user(2, "Ada (Globus)",  "ada@example.org",   "https://issuer.test", "a", seen = "2026-03-01 00:00:00")
  user(3, "Ada (ORCID)",   "Ada@Example.org ",  "https://other.test",  "b", seen = "2026-02-01 00:00:00")
  user(4, "From 5.0",      "grace@example.org", NA, NA)
  user(5, "Guest 5",       "grace@example.org", NA, NA, guest = 1)

  run("INSERT INTO biom_files (biom_file_id, file, hash) VALUES (1, 'a.biom', 'x')")
  for (id in 1:3) run(sprintf("INSERT INTO projects (project_id, title, bf_id, access_key) VALUES (%i, 'P%i', 1, 'key-number-%i')", id, id, id))
  run("INSERT INTO collections (collection_id, user_id, jstree_text) VALUES (1, 3, 'Hers')")
  grant <- function (user, project, editor) run(sprintf("INSERT INTO permissions (user_id, project_id, is_editor) VALUES (%i, %i, %i)", user, project, editor))
  grant(2, 1, 1); grant(2, 2, 0); grant(3, 2, 1); grant(3, 3, 0)
  run("INSERT INTO legacy_attempts (subject) VALUES ('user:2')")
  run("INSERT INTO legacy_imports (source, old_project, project_id, user_id) VALUES ('src', '11', 1, 2)")

  db_migrate(DB, data_dir)

  users <- q("SELECT user_id, email, password, is_local FROM users ORDER BY user_id")
  expect_identical(users$user_id,  1:5)
  expect_identical(users$email,    c(NA, "ada@example.org", NA, "grace@example.org", NA))
  expect_identical(users$password, c(NA, "!", "!", NA, NA))
  expect_identical(users$is_local, c(1L, 0L, 0L, 0L, 0L))

  # Ada's two accounts' projects are with the one that has her address, at
  # the higher level of the two.
  expect_identical(
    q("SELECT project_id, is_editor FROM permissions WHERE user_id = 2 ORDER BY 1"),
    data.frame(project_id = 1:3, is_editor = c(1L, 1L, 0L)) )
  expect_identical(q("SELECT user_id FROM collections")[[1]], 2L)

  expect_identical(q("SELECT subject FROM attempts")[[1]], "user:2")
  expect_identical(q("SELECT user_id, source, old_project FROM legacy_seen"), data.frame(user_id = 2L, source = "src", old_project = "11"))
  expect_false("same_email" %in% DBI::dbListTables(DB))
})


test_that("a failed migration leaves the database as it was", {

  data_dir <- local_legacy_data_dir()
  scripts  <- withr::local_tempdir()

  file.copy(db_migrations()$file[[1]], scripts)
  writeLines(
    c("DROP TABLE migration_objects;", "DELETE FROM users;", "INSERT INTO no_such_table VALUES (1);"),
    file.path(scripts, "002_broken.sql") )

  DB <- DBI::dbConnect(RSQLite::SQLite(), file.path(data_dir, "sqlite.db"))
  withr::defer(DBI::dbDisconnect(DB))

  expect_error(
    db_migrate(DB, data_dir, db_migrations(scripts)),
    "002_broken.sql failed and was rolled back" )

  expect_identical(db_version(DB), 1L)
  expect_true("migration_objects" %in% DBI::dbListTables(DB))
  expect_identical(DBI::dbGetQuery(DB, "SELECT COUNT(*) FROM users")[[1]], 5L)
})


test_that("a migration that would break a foreign key is refused", {

  data_dir <- local_legacy_data_dir()
  scripts  <- withr::local_tempdir()

  file.copy(db_migrations()$file[[1]], scripts)
  writeLines("DELETE FROM users WHERE user_id = 1001;", file.path(scripts, "002_orphans.sql"))

  DB <- DBI::dbConnect(RSQLite::SQLite(), file.path(data_dir, "sqlite.db"))
  withr::defer(DBI::dbDisconnect(DB))

  expect_error(db_migrate(DB, data_dir, db_migrations(scripts)), "break a foreign key")
  expect_identical(DBI::dbGetQuery(DB, "SELECT COUNT(*) FROM users WHERE user_id = 1001")[[1]], 1L)
})


test_that("a database from a newer atima is refused", {

  data_dir <- withr::local_tempdir()
  DB <- DBI::dbConnect(RSQLite::SQLite(), file.path(data_dir, "sqlite.db"))
  DBI::dbExecute(DB, sprintf("PRAGMA user_version = %i", latest_version() + 1L))
  DBI::dbDisconnect(DB)

  expect_error(db_open(data_dir), "Install a newer atima")
})


test_that("migration scripts are numbered without gaps", {

  expect_identical(db_migrations()$version, seq_len(nrow(db_migrations())))

  scripts <- withr::local_tempdir()
  expect_error(db_migrations(scripts), "No migration scripts")

  writeLines("SELECT 1;", file.path(scripts, "001_one.sql"))
  writeLines("SELECT 1;", file.path(scripts, "003_three.sql"))
  expect_error(db_migrations(scripts), "no gaps")
})


test_that("sql_statements splits a script and drops comments", {

  script <- withr::local_tempfile(fileext = ".sql")
  writeLines(con = script, c(
    "-- a comment; with a semicolon",
    "CREATE TABLE t (",
    "  x INTEGER",
    ");   ",
    "",
    "  -- indented comment",
    "INSERT INTO t VALUES (1);",
    "INSERT INTO t",
    "  VALUES (2)" ))

  expect_identical(
    sql_statements(script),
    c("CREATE TABLE t (\n  x INTEGER\n)",
      "INSERT INTO t VALUES (1)",
      "INSERT INTO t\n  VALUES (2)") )
})


# Transactions ----------------------------------------------------------------

test_that("db_transaction commits when the code finishes", {

  REQ <- local_test_req()
  DB  <- REQ$DB

  value <- db_transaction(DB, {
    add_test_user(DB, "Ada Lovelace")
    add_test_user(DB, "Charles Babbage")
    "done"
  })

  expect_identical(value, "done")
  expect_identical(db_query(DB, "SELECT COUNT(*) FROM users", "Test1"), 2L)

  # The transaction is over: a second connection can see the rows.
  other <- DBI::dbConnect(RSQLite::SQLite(), file.path(REQ$CONFIG$data_dir, "sqlite.db"))
  withr::defer(DBI::dbDisconnect(other))
  expect_identical(DBI::dbGetQuery(other, "SELECT COUNT(*) FROM users")[[1]], 2L)
})


test_that("db_transaction rolls everything back on an error", {

  REQ <- local_test_req()
  DB  <- REQ$DB
  add_test_user(DB, "Already here")

  expect_error(
    db_transaction(DB, {
      add_test_user(DB, "Ada Lovelace")
      db_query(DB, "UPDATE users SET full_name = 'Changed'", "Test1")
      stop("something went wrong")
    }),
    "something went wrong" )

  expect_identical(db_query(DB, "SELECT full_name FROM users", "Test2"), "Already here")

  # The connection is usable afterwards, and not stuck in a transaction.
  expect_no_error(db_transaction(DB, add_test_user(DB, "Charles Babbage")))
  expect_identical(db_query(DB, "SELECT COUNT(*) FROM users", "Test3"), 2L)
})


test_that("db_transaction rolls back when a statement itself fails", {

  REQ <- local_test_req()
  DB  <- REQ$DB

  expect_error(
    db_transaction(DB, {
      user <- add_test_user(DB, "Ada Lovelace")
      db_insert(DB, "permissions", "Test1", user_id = user, project_id = 12345L)
    }),
    class = "atima_db_error" )

  expect_null(db_query(DB, "SELECT user_id FROM users", "Test2"))
})


test_that("nested transactions roll back independently", {

  REQ <- local_test_req()
  DB  <- REQ$DB
  names_in_db <- function () sort(db_query(DB, "SELECT full_name FROM users", "Test1", simplify = FALSE)[[1]])

  # An inner failure that is handled undoes only the inner changes.
  db_transaction(DB, {
    add_test_user(DB, "Outer")
    try(silent = TRUE, db_transaction(DB, {
      add_test_user(DB, "Inner")
      stop("inner failure")
    }))
    add_test_user(DB, "Outer again")
  })
  expect_identical(names_in_db(), c("Outer", "Outer again"))

  # An outer failure undoes inner transactions that had finished.
  expect_error(
    db_transaction(DB, {
      db_transaction(DB, add_test_user(DB, "Inner, finished"))
      stop("outer failure")
    }),
    "outer failure" )
  expect_identical(names_in_db(), c("Outer", "Outer again"))
})


# Queries ---------------------------------------------------------------------

test_that("db_query only runs allowed SQL verbs", {

  DB <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(DB), add = TRUE)
  DBI::dbExecute(DB, "CREATE TABLE t (x INTEGER)")

  for (sql in c(
      "DROP TABLE t", "ALTER TABLE t ADD COLUMN y", "PRAGMA writable_schema = 1",
      "ATTACH DATABASE ':memory:' AS other", "CREATE TABLE u (x)", "VACUUM",
      "REPLACE INTO t VALUES (1)", "WITH a AS (SELECT 1) SELECT * FROM a",
      "BEGIN", "COMMIT", "ROLLBACK", "SAVEPOINT s" )) {
    err <- expect_error(db_query(DB, sql, "Test1"), class = "atima_db_error", info = sql)
    expect_match(err$detail, "Invalid SQL verb", info = sql)
  }

  expect_identical(DBI::dbListTables(DB), "t")

  expect_identical(db_query(DB, "INSERT INTO t VALUES (?)", "Test2", list(1L)), 1L)
  expect_no_error(db_query(DB, "  insert into t values (?)", "Test3", list(2L)))
  expect_identical(db_query(DB, "UPDATE t SET x = 3", "Test4"), 2L)
  expect_identical(db_query(DB, "SELECT x FROM t", "Test5"), c(3L, 3L))
  expect_identical(db_query(DB, "DELETE FROM t", "Test6"), 2L)
  expect_null(db_query(DB, "SELECT x FROM t", "Test7"))
})


test_that("a failed query does not put SQL or parameters in its message", {

  REQ <- local_test_req()
  DB  <- REQ$DB

  err <- expect_error(
    db_query(DB, "SELECT secret_column FROM users WHERE email = ?", "Leak1", list("ada@example.org")),
    class = "atima_db_error" )

  expect_identical(conditionMessage(err), "Database error (Leak1).")
  expect_no_match(conditionMessage(err), "secret_column|users|ada@example.org")

  # The details travel with the condition, for the server log.
  expect_identical(err$err_code, "Leak1")
  expect_match(err$sql, "SELECT secret_column FROM users")
  expect_identical(err$params, list("ada@example.org"))
  expect_match(err$detail, "secret_column")
})


test_that("db_query simplifies results and enforces req1", {

  REQ <- local_test_req()
  DB  <- REQ$DB
  ada <- add_test_user(DB, "Ada Lovelace")
  add_test_user(DB, "Guest 2", is_guest = TRUE)

  expect_identical(db_query(DB, "SELECT full_name FROM users WHERE user_id = ?", "T1", list(ada)), "Ada Lovelace")
  expect_identical(
    db_query(DB, "SELECT full_name, is_guest FROM users WHERE user_id = ?", "T2", list(ada)),
    list(full_name = "Ada Lovelace", is_guest = FALSE) )
  expect_s3_class(db_query(DB, "SELECT full_name, is_guest FROM users", "T3"), "data.frame")
  expect_s3_class(db_query(DB, "SELECT full_name FROM users WHERE user_id = ?", "T4", list(ada), simplify = FALSE), "data.frame")

  expect_error(db_query(DB, "SELECT * FROM users", "T5", req1 = TRUE), class = "atima_db_error")
  expect_error(db_query(DB, "SELECT * FROM users WHERE user_id = 0", "T6", req1 = TRUE), class = "atima_db_error")
  expect_no_error(db_query(DB, "SELECT * FROM users WHERE user_id = ?", "T7", list(ada), req1 = TRUE))
})


test_that("db_update changes one existing row", {

  REQ <- local_test_req()
  DB  <- REQ$DB
  ada <- add_test_user(DB, "Ada Lovelace")

  db_update(DB, "users", ada, "T1", affiliation = "Analytical Engines", email = NULL)
  expect_identical(
    db_query(DB, "SELECT affiliation, email FROM users WHERE user_id = ?", "T2", list(ada)),
    list(affiliation = "Analytical Engines", email = NA_character_) )

  err <- expect_error(db_update(DB, "users", 999L, "T3", full_name = "Nobody"), class = "atima_http_error")
  expect_identical(err$status, 400L)
})


# First run -------------------------------------------------------------------

test_that("a new database is seeded with public example projects", {

  skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")

  REQ <- local_test_req()
  DB  <- REQ$DB

  db_seed(DB, REQ$CONFIG, files = demo_projects())

  projects <- db_query(DB, "SELECT access_key, public_key, n_samples FROM projects ORDER BY project_id", "T1")
  expect_identical(projects$public_key, c("hmp50", "gems"))
  expect_match(projects$access_key, "^[a-z0-9]{12}$")
  expect_true(all(projects$n_samples > 0))

  # Public projects belong to nobody.
  expect_null(db_query(DB, "SELECT user_id FROM users", "T2"))
  expect_null(db_query(DB, "SELECT user_id FROM permissions", "T3"))
  expect_false(db_is_empty(DB))

  files <- db_query(DB, "SELECT file FROM biom_files", "T4")
  expect_true(all(file.exists(file.path(REQ$CONFIG$data_dir, "files", files))))
})


test_that("every bundled project file has a valid public key, a title and a description", {

  files <- bundled_projects()
  keys  <- rownames(files)
  expect_identical(keys[[1]], "hmp50")
  expect_false(anyDuplicated(keys) > 0)

  # A source checkout has them all, each in the list a server downloads
  # them by (inst/projects/index.tsv); the package on CRAN has hmp50 alone.
  index_file <- system.file("projects", "index.tsv", package = "atima")
  skip_if(length(keys) == 1L && !nzchar(index_file), "only hmp50 is in the built package")
  expect_true(all(c("gems", "zoo-elephants", "saline-lakes", "macs-hiv", "panama-soil-16s") %in% keys))
  index <- read.delim(index_file, colClasses = "character")
  root  <- system.file("projects", package = "atima")
  expect_setequal(index$path, list.files(root, pattern = "\\.biom$", recursive = TRUE))
  expect_identical(unname(tools::md5sum(file.path(root, index$path))), index$md5)
  expect_lt(max(file.size(files$file)), 5 * 1024^2)
  expect_true(all(grepl(public_key_pattern, keys, perl = TRUE)))
  expect_false(any(keys %in% reserved_keys))
  expect_identical(files["panama-soil-its", "folder"], "Soil")
  expect_identical(files["gems", "folder"], "Human/Gut")
  expect_identical(files["hmp50", "folder"], "")

  # A folder's name is a public collection's: 3 to 100 characters each. And
  # a portable file name for R CMD check: no spaces.
  for (name in unlist(strsplit(setdiff(files$folder, ""), "/", fixed = TRUE))) {
    expect_true(nchar(trimws(name)) >= 3 && nchar(name) <= 100, label = name)
    expect_match(name, "^[-A-Za-z0-9._]+$", label = name)
  }

  for (key in keys) {
    biom <- withCallingHandlers(rbiom::read_biom(files[key, "file"]), warning = function (w) invokeRestart("muffleWarning"))
    expect_true(nchar(biom$id) >= 3 && nchar(biom$id) <= 100, label = key)
    expect_true(nzchar(biom$comment), label = key)
    expect_null(hdf5_problem(biom), label = key)
  }
})


test_that("a bundled project is loaded once, under its file's name", {

  skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")

  REQ <- local_test_req()
  DB  <- REQ$DB
  dir <- withr::local_tempdir()

  # Two files, and one that cannot be read.
  biom <- rbiom::hmp50[1:6]$clone()
  biom$comment <- "**Bold** and a [link](https://example.org)."
  rbiom::write_biom(biom, file.path(dir, "demo-one.biom"), format = "hdf5")
  biom$id <- "The second demo"
  rbiom::write_biom(biom, file.path(dir, "demo-two.biom"), format = "hdf5")
  writeLines("not a BIOM file", file.path(dir, "broken.biom"))

  expect_identical(db_seed(DB, REQ$CONFIG, files = bundled_projects(dir)), c("demo-one", "demo-two"))

  projects <- db_query(DB, "SELECT title, description, public_key FROM projects ORDER BY public_key", "T1")
  expect_identical(projects$public_key, c("demo-one", "demo-two"))
  expect_identical(projects$title, c(rbiom::hmp50$id, "The second demo"))
  expect_identical(projects$description[[1]], paste0(
    '<p><strong>Bold</strong> and a <a href="https://example.org" rel="noopener noreferrer nofollow">link</a>.</p>' ))
  expect_false(key_project(DB, "demo-one")$private)

  # Started again: nothing new. Once deleted and erased, a project stays
  # gone; the file that failed is tried again.
  expect_identical(db_seed(DB, REQ$CONFIG, files = bundled_projects(dir)), character(0))
  DBI::dbExecute(DB, "DELETE FROM projects WHERE public_key = 'demo-one'")
  expect_identical(db_seed(DB, REQ$CONFIG, files = bundled_projects(dir)), character(0))
  expect_setequal(db_query(DB, "SELECT public_key FROM bundled_projects", "T3"), c("demo-one", "demo-two"))

  # A key some project already has is left alone, and so is one that cannot
  # be a public key.
  file.copy(file.path(dir, "demo-one.biom"), file.path(dir, "taken.biom"))
  file.copy(file.path(dir, "demo-one.biom"), file.path(dir, "Bad_Key.biom"))
  db_update(DB, "projects", db_query(DB, "SELECT project_id FROM projects WHERE public_key = 'demo-two'", "T4"), "T5", public_key = "taken")
  expect_identical(db_seed(DB, REQ$CONFIG, files = bundled_projects(dir)), character(0))

  # The top-level files are at the top of the public tree.
  expect_true(all(is.na(db_query(DB, "SELECT public_collection_id FROM projects", "T6"))))
  expect_null(db_query(DB, "SELECT collection_id FROM collections", "T7"))
})


test_that("a folder of bundled projects is a public collection, made once", {

  skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")

  REQ <- local_test_req()
  DB  <- REQ$DB
  dir <- withr::local_tempdir()

  biom <- rbiom::hmp50[1:6]$clone()
  dir.create(file.path(dir, "Demo_Studies", "Inner_Folder"), recursive = TRUE)
  rbiom::write_biom(biom, file.path(dir, "demo-top.biom"), format = "hdf5")
  rbiom::write_biom(biom, file.path(dir, "Demo_Studies", "demo-in.biom"), format = "hdf5")
  rbiom::write_biom(biom, file.path(dir, "Demo_Studies", "Inner_Folder", "demo-deep.biom"), format = "hdf5")

  files <- bundled_projects(dir)
  expect_identical(files[c("demo-deep", "demo-in", "demo-top"), "folder"], c("Demo_Studies/Inner_Folder", "Demo_Studies", ""))
  expect_setequal(db_seed(DB, REQ$CONFIG, files = files), c("demo-deep", "demo-in", "demo-top"))

  # Collections that belong to nobody: the public tree. Underscores are
  # spaces.
  coll <- db_query(DB, "SELECT * FROM collections ORDER BY collection_id", "T1", simplify = FALSE)
  expect_identical(coll$jstree_text, c("Demo Studies", "Inner Folder"))
  expect_true(all(is.na(coll$user_id)))
  expect_identical(coll$parent_collection_id, c(NA, coll$collection_id[[1]]))

  where <- function (key) db_query(DB, "SELECT public_collection_id FROM projects WHERE public_key = ?", "T2", list(key))
  expect_identical(where("demo-in"),   coll$collection_id[[1]])
  expect_identical(where("demo-deep"), coll$collection_id[[2]])
  expect_true(is.na(where("demo-top")))

  # The key is the file's name alone. A new file in the folder joins the
  # same collection; none is made twice.
  rbiom::write_biom(biom, file.path(dir, "Demo_Studies", "demo-later.biom"), format = "hdf5")
  expect_identical(db_seed(DB, REQ$CONFIG, files = bundled_projects(dir)), "demo-later")
  expect_identical(where("demo-later"), coll$collection_id[[1]])
  expect_identical(db_query(DB, "SELECT COUNT(*) FROM collections", "T3"), 2L)

  # The public tree shows them.
  tree <- tree_data(as.environment(list(DB = DB, SESSION = list(user_id = NULL))))$public
  ids  <- vapply(tree, function (n) as.character(n$id), character(1))
  expect_true(all(c(paste0("C", coll$collection_id)) %in% ids))
})


test_that("the public projects of a repository are downloaded once, and checked", {

  skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")

  REQ  <- local_test_req()
  DB   <- REQ$DB
  repo <- withr::local_tempdir()
  url  <- paste0("file:///", sub("^/", "", normalizePath(repo, winslash = "/")))

  biom <- rbiom::hmp50[1:6]$clone()
  dir.create(file.path(repo, "Demo_Studies", "Inner"), recursive = TRUE)
  rel <- c("demo-top.biom", "Demo_Studies/demo-in.biom", "Demo_Studies/Inner/demo-deep.biom", "demo-had.biom", "demo-bad.biom")
  for (path in rel) rbiom::write_biom(biom, file.path(repo, path), format = "hdf5")

  index <- data.frame(path = rel, bytes = file.size(file.path(repo, rel)), md5 = unname(tools::md5sum(file.path(repo, rel))))
  index$md5[[5]] <- strrep("0", 32)                        # not the file that is there
  index <- rbind(index,
    data.frame(path = "demo-gone.biom",        bytes = 1, md5 = strrep("a", 32)),    # not there at all
    data.frame(path = "../demo-out.biom",      bytes = 1, md5 = index$md5[[1]]),     # outside the directory
    data.frame(path = "Demo_Studies/Bad Key.biom", bytes = 1, md5 = index$md5[[1]]) )
  write.table(index, file.path(repo, "index.tsv"), sep = "\t", quote = FALSE, row.names = FALSE)

  dir <- file.path(withr::local_tempdir(), "downloads")
  expect_message(files <- remote_projects("demo-had", dir, url), "Could not download 2 of 5")

  expect_setequal(rownames(files), c("demo-top", "demo-in", "demo-deep"))
  expect_identical(files[c("demo-deep", "demo-in", "demo-top"), "folder"], c("Demo_Studies/Inner", "Demo_Studies", ""))
  expect_identical(sort(list.files(dir, recursive = TRUE)), sort(rel[1:3]))

  expect_setequal(db_seed(DB, REQ$CONFIG, files = files), c("demo-top", "demo-in", "demo-deep"))
  expect_identical(db_query(DB, "SELECT jstree_text FROM collections ORDER BY collection_id", "T1"), c("Demo Studies", "Inner"))

  # The next start downloads only what it has not had.
  had  <- db_query(DB, "SELECT public_key FROM bundled_projects", "T2")
  dir2 <- file.path(withr::local_tempdir(), "downloads")
  expect_message(files <- remote_projects(c(had, "demo-had"), dir2, url), "Could not download 2 of 2")
  expect_identical(nrow(files), 0L)

  # No list: no projects, and no error.
  expect_message(files <- remote_projects(character(0), dir2, paste0(url, "/nowhere")), "Could not read the list")
  expect_identical(nrow(files), 0L)
})


test_that("a database seeded before bundled_projects existed keeps hmp50 and gems gone if they were deleted", {

  data_dir <- withr::local_tempdir()
  DB <- DBI::dbConnect(RSQLite::SQLite(), file.path(data_dir, "sqlite.db"))
  withr::defer(DBI::dbDisconnect(DB))

  migrations <- db_migrations()
  db_migrate(DB, data_dir, migrations[migrations$version < 21L, ])
  add_test_project(DB, is_public = TRUE)
  db_migrate(DB, data_dir, migrations)

  expect_setequal(db_query(DB, "SELECT public_key FROM bundled_projects", "T1"), c("hmp50", "gems"))
})


test_that("a time is stored as text, and a row read from the database can be written back", {

  # Found in the browser (step 7): db_query() returns `*_utc` columns as
  # times, and a time bound to a statement was stored as a number.
  REQ <- local_test_req()
  DB  <- REQ$DB

  user <- add_test_user(DB, "Ada")
  when <- as.POSIXct("2026-01-02 03:04:05", tz = "UTC")
  db_query(DB, "UPDATE users SET seen_utc = ? WHERE user_id = ?", "T1", list(when, user))

  stored <- DBI::dbGetQuery(DB, "SELECT typeof(seen_utc) AS type, seen_utc FROM users")
  expect_identical(stored$type, "text")
  expect_identical(stored$seen_utc, "2026-01-02 03:04:05")

  # Read it, write what was read, read it again.
  row <- db_query(DB, "SELECT * FROM users WHERE user_id = ?", "T2", list(user))
  expect_s3_class(row$seen_utc, "POSIXct")
  db_update(DB, "users", user, "T3", seen_utc = row$seen_utc)
  expect_identical(db_query(DB, "SELECT seen_utc FROM users WHERE user_id = ?", "T4", list(user)), when)
})


test_that("the upgrade to version 5 repairs creation dates that were stored as numbers", {

  data_dir <- withr::local_tempdir(pattern = "atima_v4_")
  DB       <- DBI::dbConnect(RSQLite::SQLite(), file.path(data_dir, "sqlite.db"))
  withr::defer(DBI::dbDisconnect(DB))

  db_migrate(DB, data_dir, db_migrations()[1:4, ])
  expect_identical(db_version(DB), 4L)

  run <- function (sql) DBI::dbExecute(DB, sql)
  run("INSERT INTO biom_files (biom_file_id, file, hash) VALUES (1, 'a.biom', 'a')")
  run("INSERT INTO projects (project_id, title, orig_bf_id, full_bf_id, rare_bf_id, access_key, created_utc) VALUES (1, 'Original', 1, 1, 1, 'aaaaaaaaaaaa', '2026-11-12 22:22:19')")
  run("INSERT INTO projects (project_id, title, orig_bf_id, full_bf_id, rare_bf_id, access_key, created_utc) VALUES (2, 'Copy', 1, 1, 1, 'bbbbbbbbbbbb', 1794520213)")

  db_migrate(DB, data_dir)
  expect_identical(db_version(DB), latest_version())

  dates <- DBI::dbGetQuery(DB, "SELECT typeof(created_utc) AS type, created_utc FROM projects ORDER BY project_id")
  expect_identical(dates$type, c("text", "text"))
  expect_identical(dates$created_utc, c("2026-11-12 22:22:19", "2026-11-12 21:50:13"))

  # The query that failed reads them now.
  expect_s3_class(db_query(DB, "SELECT created_utc FROM projects", "T1"), "POSIXct")
})


test_that("the upgrade to version 9 keeps each project's counts as uploaded, with an empty state", {

  data_dir <- withr::local_tempdir(pattern = "atima_v8_")
  DB       <- DBI::dbConnect(RSQLite::SQLite(), file.path(data_dir, "sqlite.db"))
  withr::defer(DBI::dbDisconnect(DB))

  db_migrate(DB, data_dir, db_migrations()[1:8, ])
  expect_identical(db_version(DB), 8L)

  run <- function (sql) DBI::dbExecute(DB, sql)
  run("INSERT INTO biom_files (biom_file_id, file, hash) VALUES (1, 'orig.biom', 'a'), (2, 'full.biom', 'b'), (3, 'rare.biom', 'c')")
  run("INSERT INTO projects (project_id, title, orig_bf_id, full_bf_id, rare_bf_id, access_key) VALUES (1, 'Study', 1, 2, 3, 'aaaaaaaaaaaa')")
  run("INSERT INTO drafts (draft_id, project_id, full_bf_id, rare_bf_id) VALUES (1, 1, 2, 3)")

  db_migrate(DB, data_dir)
  expect_identical(db_version(DB), latest_version())

  expect_identical(DBI::dbGetQuery(DB, "SELECT bf_id, state FROM projects"), data.frame(bf_id = 2L, state = "{}"))
  expect_identical(DBI::dbGetQuery(DB, "SELECT bf_id, state FROM drafts"), data.frame(bf_id = 2L, state = "{}"))
  expect_false(any(c("orig_bf_id", "full_bf_id", "rare_bf_id", "median_depth") %in% DBI::dbListFields(DB, "projects")))

  # The files only the old columns named are now unused, for the cleanup to remove.
  expect_identical(cleanup_biom_files(DB), 2L)
})
