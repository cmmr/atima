# atima

**Agile Toolkit for Incisive Microbiome Analyses**

<!-- badges: start -->
[![R-CMD-check](https://github.com/cmmr/atima/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/cmmr/atima/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

ATIMA is a web application for microbiome analysis, built on the
[mieco](https://github.com/cmmr/mieco) R package. You open a project in
your browser (your own counts, or an example) and run analysis pages:
data checks, composition, alpha and beta diversity, differential
abundance, longitudinal and association analyses, prediction, ecology
and power. Each page gives a figure, its tables, a Methods paragraph with
references and the R code that reproduces it. Guided workflows walk
through a research question one page at a time, and the results worth
keeping go into a Report that downloads as HTML, Word or a zip.

![The Ordination page of the hmp50 example: the sidebar of analysis sections, the figure with its Table, Methods and R code tabs, and the page's controls](man/figures/ordination.png)

> This is a development version of atima. It has not been released yet,
> and details may still change.

Documentation: <https://cmmr.github.io/atima/>


## Using ATIMA

For people who use ATIMA in a browser, on a site someone else runs:

- [Getting started](https://cmmr.github.io/atima/articles/getting-started.html):
  signing in, the demo, uploading your data, finding your way around
- [Running an analysis](https://cmmr.github.io/atima/articles/analysis.html):
  the controls, the preparation, the tabs, stars and keeping results
- [What each analysis section is for](https://cmmr.github.io/atima/articles/analysis-sections.html)
- [Figures and results](https://cmmr.github.io/atima/articles/figures.html):
  sizes, downloads, colours, tables, the Report and exports
- [Projects and sharing](https://cmmr.github.io/atima/articles/projects.html)
- [Bringing projects from the earlier ATIMA](https://cmmr.github.io/atima/articles/older-projects.html)
- [Using ATIMA from an AI app](https://cmmr.github.io/atima/articles/using-ai-apps.html)


## Installing and running atima

atima is an R package: one function, `atima::run()`, serves the whole
application, on your own computer or as a shared server with sign-in.
Projects are stored in an SQLite database on the machine running it.

- [Using atima on your own computer](https://cmmr.github.io/atima/articles/local-install.html)
- [Running a shared server](https://cmmr.github.io/atima/articles/server.html)
- [Accounts and sign-in](https://cmmr.github.io/atima/articles/sign-in.html)
- [Importing from an older atima](https://cmmr.github.io/atima/articles/legacy-import.html)
- [Connecting an AI app](https://cmmr.github.io/atima/articles/ai-apps.html)
- [Where your data goes (local use)](https://cmmr.github.io/atima/articles/data-handling.html)


### Security

On a shared server, what people type is never run as R code: a model is
checked against a list of what it may have before anything reads it. The
worker processes that run the analyses are not a sandbox, though; what is and
is not enforced, and what an administrator can add, is under
[Security](https://cmmr.github.io/atima/articles/server.html#security) in the
guide to running a server. To report a vulnerability, please write to the
maintainer (see `DESCRIPTION`) rather than opening a public issue.


### Installation

atima needs R 4.3 or later and the packages mieco, rbiom 4 and h5lite 2.2.0.2.
CRAN does not have these versions yet, so they are installed from GitHub with
atima (pak reads the `Remotes:` field of atima's `DESCRIPTION`). They are
compiled, which takes a few minutes and, on Windows,
[Rtools](https://cran.r-project.org/bin/windows/Rtools/):

```r
# install.packages("pak")
pak::pak("cmmr/atima")
```

[Pandoc](https://pandoc.org/installing.html) must also be installed; it is
used to convert project descriptions and to make the Report as a Word
document. RStudio ships with a copy.


### Usage

The server is one function:

```r
atima::run()
```

This starts the server on <http://127.0.0.1:8080>, opens it in a browser when
R is interactive, and blocks the R session until it is interrupted. On first
start it creates the data directory and loads the public project that
comes with atima, the Human Microbiome Project example `hmp50`, at
<http://127.0.0.1:8080/hmp50>. `atima::run(public_projects = TRUE)` also
downloads a collection of published amplicon and shotgun studies from
[atima's GitHub repository](https://github.com/cmmr/atima/tree/main/inst/projects),
each at its key, as in <http://127.0.0.1:8080/zoo-elephants>.

A project starts from an upload, in six steps: the counts, the other
files, a name, what the values are (atima detects whole-number counts,
proportions or other abundances), the rarefying depth, and the roles of
the metadata columns: the sample groups, the subject each sample came
from, time, batch, negative controls and so on, which atima guesses and
the user confirms. Every page takes its defaults from them. See
[Getting started](https://cmmr.github.io/atima/articles/getting-started.html).

Guided Analysis asks a few questions about the study and then walks
through the pages that answer it, one step at a time, each with a short
text on how to read its result:

![The questions of the "Compare groups of samples" workflow](man/figures/guided-questions.png)


### What you can upload

A project starts from one file of counts. The rest can be in that file or
be added afterwards, one part at a time. The
[rbiom](https://cran.r-project.org/package=rbiom) package reads the files
and tells them apart by their content, so the file's name does not matter, and a file
compressed with gzip or bzip2 is read as it is, unless it is HDF5: unpack
that first.

| Part | Files |
|------|-------|
| A new project (counts) | A BIOM file, version 1.0 (JSON) or 2.1 (HDF5), with whatever metadata, taxonomy and tree it holds. A table as tab- or comma-separated text: taxa in rows, samples in columns, and optionally a `taxonomy` column of lineages (`Bacteria; Firmicutes; ...`). |
| Sample metadata | A table as CSV or tab-separated text (or an Excel workbook), with the sample names in the first column. QIIME 2's metadata files are such tables. |
| Taxonomy | A table with the taxon names in the first column, and a column for each rank or one column of lineages. |
| Phylogenetic tree | A Newick file. It needs a tip for every taxon of the project; other tips are left out. |

QIIME 2 artifacts (`.qza`) and mothur `.shared` files are not read: they
are recognised and refused with the command that exports them as a BIOM
file or a table (`qiime tools export`, mothur's `make.biom`).

Samples that new metadata does not list, and taxa that a new taxonomy does
not list, leave the project; atima says which. Values that are not whole
numbers are kept as they are, as relative or other abundances, and the
methods that need counts are not offered for them. A file that cannot be read is refused with
the reason: sample names that do not match, tree tips that do not match,
decimal commas, an Excel workbook where text is needed. A BIOM file whose tree does not match its counts becomes a
project without a tree.

The largest file accepted is 50 MB unless `max_upload_mb` says otherwise.
The app has two small files to start from, counts and metadata, beside its
upload button.


### Configuration

Each setting can be given as an argument to `run()`, as an environment
variable, or as an R option. They are looked up in that order, and the
default is used if none is set.

| Argument | Env. variable | Default | Purpose |
|----------|---------------|---------|---------|
| `port` | `ATIMA_PORT` | `8080` | Port to listen on. |
| `host` | `ATIMA_HOST` | `"127.0.0.1"` | Address to listen on. The default accepts connections from this computer only; `"0.0.0.0"` needs `auth = "accounts"`. |
| `auth` | `ATIMA_AUTH` | `"none"` | Who may use the server: `"none"` for one person on their own computer, `"accounts"` for a shared server where people sign in. |
| `public_url` | `ATIMA_PUBLIC_URL` | `http://localhost:<port>` on this computer, otherwise required | With `auth = "accounts"`: the address people type to reach the server, such as `https://atima.example.org`. |
| `smtp_server` | `ATIMA_SMTP_SERVER` | none, required unless `public_url` is a localhost address | With `auth = "accounts"`: the mail server that sends the links people need to confirm their address or to choose a new password. |
| `smtp_port` | `ATIMA_SMTP_PORT` | `587` | The mail server's port. |
| `smtp_username`, `smtp_password` | `ATIMA_SMTP_USERNAME`, `ATIMA_SMTP_PASSWORD` | none | What the mail server asks for, if it does. Set the password in the environment, not in a script. |
| `smtp_fromaddr` | `ATIMA_SMTP_FROMADDR` | none, required with `smtp_server` | The address the messages come from. |
| `smtp_replyto` | `ATIMA_SMTP_REPLYTO` | none | The address that replies go to, if not to `smtp_fromaddr`. |
| `smtp_ssl` | `ATIMA_SMTP_SSL` | `TRUE` | Encrypt the connection to the mail server. |
| `admins` | `ATIMA_ADMINS` | none | The email addresses of the administrators, separated by commas. |
| `forwarded_proto_header` | `ATIMA_FORWARDED_PROTO_HEADER` | none | A header in which your reverse proxy says whether the visitor used HTTPS. Not needed when `public_url` starts with `https://`. |
| `client_ip_header` | `ATIMA_CLIENT_IP_HEADER` | none | A header in which your reverse proxy states the visitor's network address, such as `X-Real-IP`. Without it, every visitor behind a proxy has the proxy's address. |
| `signin_days` | `ATIMA_SIGNIN_DAYS` | `30` | How long a sign-in lasts, in days. |
| `operator` | `ATIMA_OPERATOR` | none | With `auth = "accounts"`: who runs the server, shown on the app's "Privacy and terms" page. |
| `contact` | `ATIMA_CONTACT` | none | With `auth = "accounts"`: an email address or `https://` page for reaching whoever runs the server. |
| `data_dir` | `ATIMA_DATA_DIR` | `tools::R_user_dir("atima", "data")` | Database, stored BIOM files and cache. |
| `temp_dir` | `ATIMA_TEMP_DIR` | a new directory under `tempdir()` | Temporary files, figures and exports. Must be outside `data_dir`; old files here are deleted. |
| `cpus` | `ATIMA_CPUS` | every CPU core | The most CPU cores the server may use: the process that answers requests and the worker processes that run jobs (analyses, uploads, exports) together. |
| `time_limit` | `ATIMA_TIME_LIMIT` | none with `auth = "none"`, `60` with `auth = "accounts"` | Longest a job may run, in seconds. |
| `jobs_per_user` | `ATIMA_JOBS_PER_USER` | `16` | With `auth = "accounts"`: the most jobs one person or guest may have waiting or running at once. |
| `cache_size_mb` | `ATIMA_CACHE_SIZE_MB` | `100` | Upper limit for the cache of computed results, in MB. |
| `max_upload_mb` | `ATIMA_MAX_UPLOAD_MB` | `50` | Largest upload accepted, in MB. |
| `session_hours` | `ATIMA_SESSION_HOURS` | `24` | A browser tab not heard from for this long loses its session, unsaved changes and temporary files. |
| `guest_days` | `ATIMA_GUEST_DAYS` | `30` | A guest who has not visited for this long is forgotten, with the projects only they could open. An AI app's session is kept as long after its last use. |
| `guests_per_hour` | `ATIMA_GUESTS_PER_HOUR` | `100` | With `auth = "accounts"`: the most guests that browsers and AI apps from one address may start in an hour. Raise it where many people share one address. |
| `trash_days` | `ATIMA_TRASH_DAYS` | `30` | A deleted project is kept this long, and can be restored by its editors, before it is erased. |
| `mcp_writes` | `ATIMA_MCP_WRITES` | `TRUE` | May AI apps change data (upload, edit, copy, share, publish, delete)? `FALSE` offers them reading and analysing only. |
| `app_days` | `ATIMA_APP_DAYS` | `30` | With `auth = "accounts"`: a connected AI app stays connected until it has not been used for this long. |
| `app_changes_per_hour` | `ATIMA_APP_CHANGES_PER_HOUR` | `60` | The most changes one connected AI app may make in an hour. |
| `usage` | `ATIMA_USAGE` | `TRUE` | With `auth = "accounts"`: record how the server is used, for the administrators' "Usage" page; see "Usage of a shared server". A local install never records anything. |
| `usage_months` | `ATIMA_USAGE_MONTHS` | `25` | How long the record of single actions and visits is kept, in months. The daily counts made from it are kept. |
| `geo_db` | `ATIMA_GEO_DB` | none | Files (`.mmdb`, separated by `;`) in which a visitor's country and network owner are looked up for the Usage page. |
| `legacy` | `ATIMA_LEGACY` | none | Older installations to import from; see "Importing from an older atima". |
| `open` | `ATIMA_OPEN` | `interactive()` | Open a browser once the server is up. |

The R option for a setting is `atima.<argument>`, for example
`options(atima.port = 8081)`.

The R session that calls `run()` answers requests and owns the database.
Everything that reads a BIOM file or runs an analysis runs in the worker
processes, so the server keeps answering while an analysis runs. One of
the `cpus` cores is kept for the process that answers requests, and there
is a worker process for each of the others (but no more than one for
every 2 GB of memory), so with `cpus = 8` up to seven jobs run at the
same time. An analysis page's run is told it may use the cores that
are free when it starts, and they are reserved for it until it ends;
every other job has one core. A job that runs past `time_limit` is stopped; a local install has
no time limit unless you set one, so an analysis that a shared server stops
can be run to its end on your own computer. When the server is
interrupted it cancels running jobs, stops the workers and closes the
database.

#### Who can use it

By default (`auth = "none"`) atima is for one person on their own computer.
There are no accounts, the server only listens on `127.0.0.1`, and it
refuses to start on an address that other computers can reach.

For a shared server, use `auth = "accounts"`. People then register with an
email address, a name, an institution and a password, and confirm the
address with a link that atima sends them. The same way they choose a new
password when they forget theirs. For that atima needs a mail server:

```sh
export ATIMA_SMTP_SERVER="smtp.example.org"
export ATIMA_SMTP_FROMADDR="atima@example.org"
```

```r
atima::run(
  host       = "0.0.0.0",
  auth       = "accounts",
  public_url = "https://atima.example.org" )
```

Put a reverse proxy in front for HTTPS. Visitors who have not signed in can
explore public projects and upload their own data, which is kept for
`guest_days` and becomes theirs when they sign in.

[Accounts and sign-in](https://cmmr.github.io/atima/articles/sign-in.html) has the mail settings, what is stored
and how passwords are protected, and [Running a shared server](https://cmmr.github.io/atima/articles/server.html) covers HTTPS,
containers and backups. See `?atima::run` for every setting.

#### Usage of a shared server

A server with sign-in keeps count of how it is used, so that whoever runs
it can say how many researchers it serves and can tell when it is outgrown.
Its administrators find a page, "Usage", under "About": active users per
day, week and month, new and returning users, the countries and
institutions they come from and the sites that link to the server, which
analyses are run, in the browser and through AI apps, and how long jobs
wait for a worker. Every chart's numbers download as CSV, and the page
writes a summary of a chosen period for a report.

What is recorded is counts, not content: for each action the time, the
number that stands for the user, the kind of action, which analysis page
it was, how it ended and how long it took. No network address, name,
email address, project or setting is recorded, no cookie is set for it, and
nothing is sent anywhere. The country and the owner of a visitor's network
are looked up in files on the server itself, which you supply with
`geo_db`; [DB-IP's free Lite databases](https://db-ip.com/db/lite.php)
(Creative Commons Attribution 4.0) work. The app's "Privacy and terms" page
tells the people who use the server all of this. `usage = FALSE` switches
it off.

A local install (`auth = "none"`) records nothing and reports nothing to
anyone, so people who run atima on their own computer are not in any
count.

#### Importing from an older atima

atima 2 (the Shiny application with a MariaDB or MySQL database) encrypted
every project with keys that only its users' passwords unlock. Its data can
therefore not be moved by an administrator alone. Instead, the administrator
saves the old database to a file with `atima::legacy_convert()` and
names the file in the `legacy` setting. People then sign in to the new
server with the email address and password they had on the old one: the
first time, that makes their account and imports their projects in the
background. Someone who signs in another way finds "Import older projects"
in the account's menu. A person who has forgotten their old password can
set a new one, but their old projects stay locked: nobody, including the
administrator, can decrypt them without it.

```r
# `con` is a DBI connection to the old database.
atima::legacy_convert(con, "atima2.sqlite")

atima::run(
  auth   = "accounts",
  legacy = c("ATIMA 2 (2019 to 2026)" = "/srv/atima/atima2.sqlite") )
```

The file is as sensitive as the old database. See
[Importing from an older atima](https://cmmr.github.io/atima/articles/legacy-import.html) for the steps, what
comes over, and what to watch for.


### Using atima from an AI app

atima is also a
[Model Context Protocol](https://modelcontextprotocol.io) (MCP) server, so
an AI app that speaks MCP can explore your projects, run the analysis
pages and guided workflows and keep results for the Report when you ask
it to, and, if you allow it, upload files and change, copy, share,
publish and delete projects. The endpoint is the
server's address followed by `/mcp`; `run()` prints it when it starts.
With [Claude Code](https://claude.com/claude-code), for example:

```sh
claude mcp add --transport http atima http://127.0.0.1:8080/mcp
```

Then ask in plain words: "List my atima projects", "Is body site
associated with community composition in hmp50?". The app is told to go
about it in order: `describe_project`, `describe_page`, `run_page`, and
`keep_result` for a result worth keeping. What to know:

- A local atima (`auth = "none"`) lets in any app on the computer that is
  given the address, as you. On a shared server (`auth = "accounts"`) each
  person signs in and approves an app, and chooses whether it may only
  read or may also change things; an app that has not signed in is a
  guest, with the public projects.
- Like a browser tab, the app works on its own working copy of a
  project: the results it keeps are its own until it saves them, and
  saving keeps what others saved meanwhile.
- The app is given the tools that read and compute and those that
  change its working copy and, unless `mcp_writes` is `FALSE`, tools that
  save it and that change data. Sharing, publishing
  and deleting act only when the app confirms them; a deleted project can
  be restored for `trash_days`; every change an app makes is listed on
  the "Connected apps" page; and one app can make
  `app_changes_per_hour` changes an hour.
- **Your data goes where the app sends it.** What a tool returns
  (metadata values, tables, figures) is handed to the AI app, and
  most apps send it on to their provider's servers. If the data must stay
  where it is, use an app that runs its model locally, or do not connect
  one.
- atima speaks revision 2026-07-28 of the MCP specification, and also
  answers apps that only know the revisions of 2025.

See [Connecting an AI app](https://cmmr.github.io/atima/articles/ai-apps.html) for the tools, limits and
troubleshooting, and [Where your data goes](https://cmmr.github.io/atima/articles/data-handling.html) for what
a local atima stores and sends.


## Development

```r
devtools::load_all()
devtools::test()
devtools::check()
```

`NAMESPACE` and `man/` are generated by roxygen2; run `devtools::document()`
after changing roxygen comments. Internal functions are tagged `@noRd`.


## License

MIT. See [LICENSE.md](LICENSE.md).
