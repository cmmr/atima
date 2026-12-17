#______________________________________________________________________________
#' Save an atima 2 database for importing
#'
#' Copies the accounts and projects of an atima 2 database (MariaDB or
#' MySQL) into one SQLite file, to be named in the `legacy` setting of
#' [run()]. People then sign in with the email address and password they had
#' in atima 2, and their account and projects come over. The old database is
#' only read.
#'
#' The file holds, for every account with an email address: the email
#' address, the name and affiliation, the bcrypt hash of the password, and
#' the account's encrypted private key; and for every project that was not
#' deleted: who could open
#' it, and its BIOM file, metadata, taxonomy, tree, name and rarefaction
#' depth, each still encrypted exactly as atima 2 stored it. Nothing is
#' decrypted, so the file is as sensitive as the old database and no more:
#' a project in it can only be read with the password of someone who had
#' access to it. Sessions, sign-in tokens and cached results are left out.
#' People who could only view a public project of the old site are not
#' listed for it, since everyone had every public project.
#'
#' @section Converting again:
#' While the old site is still in use, its database can be converted again
#' to pick up new accounts and projects and changed passwords. Write to a
#' new file, put it in the place of the old one, and restart the server.
#' Every conversion of the same atima 2 installation carries the same id,
#' so projects that were already imported are recognised and not imported
#' twice. They are not changed either: what was edited on the old site
#' after a project was imported does not come over.
#'
#' @param con   A DBI connection to the atima 2 database, for example from
#'              `DBI::dbConnect(RMariaDB::MariaDB(), ...)`. An account that
#'              may only `SELECT` is enough.
#' @param file  The SQLite file to write. It must not exist yet.
#'
#' @return `file`, invisibly. The numbers of accounts, projects and objects
#'         copied are reported as messages.
#' @export
#' @examples
#' \dontrun{
#' con <- DBI::dbConnect(
#'   RMariaDB::MariaDB(),
#'   dbname = "atima", host = "localhost",
#'   user = "readonly", password = Sys.getenv("ATIMA2_DB_PASSWORD") )
#'
#' atima::legacy_convert(con, "atima2.sqlite")
#' DBI::dbDisconnect(con)
#'
#' atima::run(auth = "accounts", legacy = c("ATIMA 2" = "atima2.sqlite"))
#' }
legacy_convert <- function (con, file) {

  stopifnot(is(con, "DBIConnection"), is_scalar_character(file))

  if (file.exists(file))
    stop("'", file, "' already exists. Choose another name, or delete it first.")

  # MySQL table names may be case sensitive, and installations differ.
  tables <- dbListTables(con)
  table  <- function (name) {
    found <- tables[tolower(tables) == name]
    if (length(found) != 1) stop("This is not an atima 2 database: it has no '", name, "' table.")
    as.character(DBI::dbQuoteIdentifier(con, found))
  }

  t_users       <- table("users")
  t_projects    <- table("projects")
  t_permissions <- table("permissions")
  t_objects     <- table("objects")

  # Ids are BIGINT, which some drivers return as 64-bit integers or text.
  id   <- function (x) as.numeric(as.character(x))
  time <- function (x) if (inherits(x, "POSIXt")) format(x, "%Y-%m-%d %H:%M:%S", tz = "UTC") else as.character(x)

  source_id <- legacy_source_id(con, t_users)

  message("Reading accounts")

  users <- dbGetQuery(con, paste(
    "SELECT `UserID`, `Email Address`, `Full Name`, `Affiliation`, `Hashed Password`, `User Key Salt`, `Private Key`",
    "FROM", t_users,
    "WHERE `Email Address` IS NOT NULL AND `Hashed Password` IS NOT NULL AND `User Key Salt` IS NOT NULL" ))

  users <- data.frame(
    stringsAsFactors = FALSE,
    user_id         = id(users[[1]]),
    email           = tolower(trimws(users[[2]])),
    full_name       = as.character(users[[3]]),
    affiliation     = as.character(users[[4]]),
    hashed_password = users[[5]],
    user_key_salt   = users[[6]],
    private_key     = users[[7]] )

  users <- users[nzchar(users[['email']]) & !duplicated(users[['email']]), , drop = FALSE]

  message("Reading projects")

  projects <- dbGetQuery(con, paste(
    "SELECT `ProjectID`, `Created` FROM", t_projects, "WHERE `Deleted` IS NULL" ))

  projects <- data.frame(
    stringsAsFactors = FALSE,
    project_id = id(projects[[1]]),
    created    = time(projects[[2]]) )

  perms <- dbGetQuery(con, paste(
    "SELECT `UserID`, `ProjectID`, `Editor`, `Encryption Key` FROM", t_permissions ))

  perms <- data.frame(
    stringsAsFactors = FALSE,
    user_id        = id(perms[[1]]),
    project_id     = id(perms[[2]]),
    is_editor      = as.integer(as.logical(as.numeric(perms[[3]]))),
    encryption_key = perms[[4]] )

  # atima 2's stand-in for "everyone" was user 1: a project that user 1
  # could open was public, and every account was given a copy of its key.
  public <- perms[['project_id']][perms[['user_id']] == 1]

  perms <- perms[
    perms[['user_id']]    %in% users[['user_id']] &
    perms[['project_id']] %in% projects[['project_id']] &
    (perms[['is_editor']] == 1L | !perms[['project_id']] %in% public), , drop = FALSE]

  # Every account is kept, also one without projects: its owner can still
  # sign in with it.
  projects <- projects[projects[['project_id']] %in% perms[['project_id']], , drop = FALSE]

  out <- dbConnect(SQLite(), dbname = file)
  ok  <- FALSE

  on.exit(add = TRUE, expr = {
    dbDisconnect(out)
    if (!ok) unlink(file)
  })

  for (sql in c(
    "CREATE TABLE meta (key TEXT PRIMARY KEY, value TEXT NOT NULL)",
    "CREATE TABLE users (
       user_id INTEGER PRIMARY KEY, email TEXT NOT NULL UNIQUE, full_name TEXT NULL, affiliation TEXT NULL,
       hashed_password TEXT NOT NULL,
       user_key_salt TEXT NOT NULL, private_key TEXT NOT NULL)",
    "CREATE TABLE projects (project_id INTEGER PRIMARY KEY, created TEXT NULL)",
    "CREATE TABLE permissions (
       user_id INTEGER NOT NULL, project_id INTEGER NOT NULL, is_editor INTEGER NOT NULL,
       encryption_key TEXT NOT NULL, PRIMARY KEY (user_id, project_id))",
    "CREATE TABLE objects (
       project_id INTEGER NOT NULL, object_name TEXT NOT NULL, md5sum TEXT NOT NULL,
       base64 TEXT NOT NULL, PRIMARY KEY (project_id, object_name))" ))
    dbExecute(out, sql)

  dbExecute(out, "BEGIN")

  insert <- function (table, rows) {
    if (nrow(rows) == 0) return (invisible(NULL))
    sql <- sprintf(
      "INSERT OR REPLACE INTO %s (%s) VALUES (%s)",
      table, paste(names(rows), collapse = ", "), paste(rep("?", ncol(rows)), collapse = ", ") )
    dbExecute(out, sql, params = unname(as.list(rows)))
  }

  insert("users",       users)
  insert("projects",    projects)
  insert("permissions", perms)

  message("Copying the objects of ", nrow(projects), " project", if (nrow(projects) != 1) "s")

  names_sql <- paste0("'", atima2_objects, "'", collapse = ", ")

  # One project at a time: an object can be many megabytes.
  for (project_id in projects[['project_id']]) {

    objects <- dbGetQuery(con, sprintf(
      "SELECT `Object Name`, `md5sum`, `Base64` FROM %s WHERE `ProjectID` = %.0f AND `Object Name` IN (%s) ORDER BY `ObjectID`",
      t_objects, project_id, names_sql ))

    if (nrow(objects) == 0) next

    # A name stored twice keeps its latest copy.
    insert("objects", data.frame(
      stringsAsFactors = FALSE,
      project_id  = project_id,
      object_name = objects[[1]],
      md5sum      = objects[[2]],
      base64      = objects[[3]] ))
  }

  n_objects <- dbGetQuery(out, "SELECT COUNT(*) FROM objects")[[1]]

  insert("meta", data.frame(
    stringsAsFactors = FALSE,
    key   = c("format", "source_id", "converted_utc"),
    value = c("atima2", source_id, format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC")) ))

  dbExecute(out, "COMMIT")
  ok <- TRUE

  message(
    "Wrote ", file, ": ", nrow(users), " account", if (nrow(users) != 1) "s", ", ",
    nrow(projects), " project", if (nrow(projects) != 1) "s", ", ", n_objects, " objects." )

  invisible(file)
}


#______________________________________________________________________________
#' The id of an atima 2 installation: the same each time its database is
#' converted, and different for every installation.
#'
#' `legacy_imports` knows an imported project by this id and the project's
#' old number, so a later conversion must give the same one. It is a hash of
#' the public key of user 1, atima 2's stand-in for "everyone". atima 2 made
#' that key pair when it created the database, and never changed an
#' account's public key afterwards (a new password only encrypts the
#' private key again); the keys of all public projects depend on it.
#'
#' @param con    The connection to the atima 2 database.
#' @param users  The quoted name of its users table.
#' @return 20 lower-case letters and digits.
#' @noRd
legacy_source_id <- function (con, users) {

  key <- dbGetQuery(con, paste("SELECT `Public Key` FROM", users, "WHERE `UserID` = 1"))[[1]]

  if (!is_scalar_character(key) || is.na(key) || !nzchar(key))
    stop("This is not a complete atima 2 database: user 1 (\"Guest\") is missing or has no public key.")

  substr(as.character(sha256(paste("atima2", key))), 1, 20)
}
