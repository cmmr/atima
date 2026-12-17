# Load and shutdown tests

Scripts for testing an atima server under load. They are kept in the
repository so that the tests can be run again, on other hardware and after
changes; they are not part of the R package. Use them on a test server
only: they make guests, try made-up passwords, and fill the queue on
purpose.

| File | What it is |
|---|---|
| `loadtest.R` | The load generator. One R process (packages curl and jsonlite) that plays many clients at once and times every request. |
| `run-series.sh` | Runs the load test against the container stack on this machine at several numbers of CPU cores. |
| `compose.loadtest.yaml`, `loadtest.env` | The load generator as a service of the test stack, and that stack's settings (plain HTTP, no rate limits). |
| `compose.local.yaml` | A server without accounts in a container, with the load generator beside it. |
| `shutdown-stress.sh`, `shutdown-once.R` | Stops a busy worker pool many times, looking for a stop that never returns. |
| `stop-under-load.sh` | Stops a whole busy server container many times. |
| `proxy-check.sh`, `compose.proxy.yaml`, `proxy.env`, `proxy/nginx.conf` | Runs the stack behind a stand-in for an institution's proxy that adds to `X-Forwarded-For`, and checks that a made-up address in that header is not believed. |
| `results/` | Results of the runs reported below. |


## What the load test does

**Browsing.** Each simulated person loads the page (the HTML page, the
static files it names, `POST /api/session/init` and `POST /api/schema`;
all but the first at once, as a browser does), confirms the roles atima
guessed for the project's columns (`POST /api/project/state`, as the
confirmation screen does; they go into the session's working copy), then
repeats: do one thing, think for a while (exponentially distributed, 5
seconds on average). Half the people work on the `hmp50` example (50
samples, 490 OTUs), half on `gems` (1,006 samples, 767 OTUs). What they
do:

| Action | Share | Requests |
|---|---|---|
| Run an analysis page | 70% | `/api/page/schema` the first time a page is opened, then `/api/page/run`, with `/api/page/status` every two seconds while it waits or runs |
| Keep the last result for the Report | 8% | `/api/report/keep`, then `/api/report/list` |
| Look at the Report | 3% | `/api/report/view` |
| Download the last result's tables | 4% | `/api/page/download` |
| A page of the metadata or taxonomy table | 7% | `/api/metadata/table`, `/api/taxonomy/table` |
| Start the guided workflow "Compare groups" | 8% | `/api/workflow/list`, `/api/workflow/questions`, `/api/workflow/start`; the person's next actions are its steps, each `/api/workflow/progress` and a page run with the settings the workflow worked out |

The pages, as a share of the runs: Ordination and Compare (alpha
diversity) 15% each, Stacked bars 12%, Distances and Group tests 10% each,
Heat map 8%, Differential abundance 7%, Reads, Core and Explains 6% each,
Richness 5%. A run starts from the page's defaults with its main choice
(the metric, the method or the test) picked at random among the
recommended ones. Group tests and Ordination, which run PERMANOVA with
999 permutations, use a rarefaction with a new random seed every time, so
they are always computed; the other pages repeat with a few variations,
as real ones do, and atima's cache of steps may answer them. A run that
answers with a setting it still needs (a randomly chosen method can need
a column the defaults do not give) is counted with status 298.

**A flood.** Half-way through, one more person starts 40 downloads of a
page's tables at once (`/api/page/download`, the Ordination page with one
of four distance metrics). Downloads do not replace each other as a tab's
runs do, so this is what the per-account limit (16 by default, on a
server with accounts) is for: the first 16 are queued and the rest are
answered 429.

**A probe.** Throughout, one client calls `POST /api/session/heartbeat`
twice a second. That request needs no worker; its response time shows
whether the main process keeps answering while the workers are busy.

**Signing in.** Afterwards ten people try to sign in at the same moment,
while the probe runs five times a second. None of them has an account: an
unknown address costs the server what a wrong password does, one bcrypt
hash in a worker, so no accounts have to be made first. (The results below
are from when atima signed people in through a provider; that part was
then measured with a stand-in for one that took 2 seconds to answer.)

**AI apps.** The apps do not sign in: on a server with accounts they are
callers who have not signed in, as a browser is before it signs in, and
their jobs count against their one address together
(`ATIMA_JOBS_PER_USER`). Two apps each call the `run_page` tool six times at once, wait for all
six answers, and repeat five times, each call a page that needs no roles
(Stacked bars, Ordination, Heat map or Richness) on `hmp50` with its
default settings. Every answer carries the figure as a PNG in base64.
They speak revision 2026-07-28, which has no MCP sessions: running a page
keeps nothing, so it needs no session and makes no guest. (An app of the
2025 revisions would first open a session with `initialize`; that adds
one request per app and changes nothing in what is measured.)

For every request the generator records the time from sending to the last
byte of the answer and, for requests that used a worker, what the server
reports in its `Server-Timing` header: how long the job waited for a free
worker (`queue`) and how long it ran (`job`). The summary gives the
median, 90th, 95th and 99th percentile and the maximum of each, for
requests that succeeded; other answers are counted by status.


## Running it

Build the images once (`docker compose build` in `deploy/`), then from the
repository root:

```sh
sh loadtest/run-series.sh "1 2 4" "10 30"
```

This tries `ATIMA_CPUS` of 1, 2 and 4 with 10 and with 30 people, three
minutes each, and takes about 40 minutes. (One of the cores is the web
server's, so 4 cores are three jobs at a time.) Each run writes
`results/<time>-<label>.json` (the settings and the summary table) and
`results/<time>-<label>.requests.csv.gz` (one row per request).

To run one test by hand against the test stack:

```sh
cd deploy
stack="docker compose -p atima-loadtest --env-file ../loadtest/loadtest.env -f compose.yaml -f ../loadtest/compose.loadtest.yaml"
ATIMA_CPUS=3 $stack up -d
$stack run --rm loadtest --users 20 --minutes 3 --label my-test
$stack down --volumes
```

`loadtest.R` can also be pointed at any test server with `--base`; its
header lists the options. Against a server behind Caddy with the default
rate limits it will be turned away with status 429, because every
simulated person comes from one address: raise the `ATIMA_LIMIT_...`
settings for the test, as `loadtest.env` does.


The results below the next section were measured with atima 5, whose
people asked for rbiom's plots (`/api/plot`) and whose AI apps called
`make_plot`; "Results with the analysis pages" at the end is the first run of the
version described above.


## Results, November 2026

These runs were made before atima counted CPU cores (see "Results after
the change to measured cores" below). The server then had two settings,
a number of worker processes and a number of cores for each; they are
what "workers" and `ATIMA_MAX_CPUS` mean in this section.

**Hardware and software.** One desktop computer: Intel Core i5-9600K
(6 cores at 3.7 GHz, no hyper-threading), 64 GB of memory, Windows 11.
Docker Desktop 29.9 on WSL2, given 6 CPUs and 31 GB. The atima image
(R 4.6.2, rbiom 4.0.0, mirai 2.7.4, httpuv 1.6.17), Caddy 2.11.9, the mock
provider and the load generator all ran on that machine, so the server
competed with the generator for the six cores. Each job was given one core
(`ATIMA_MAX_CPUS=1`); time limit 60 seconds; queue of ten jobs per worker;
at most 16 jobs per account. Every run started from a new, empty server
and lasted three minutes of browsing. 11,467 requests in all.

Regenerate the tables with `Rscript loadtest/summarise.R loadtest/results`.

### People browsing

Times in seconds. "Jobs" are the plots and table pages asked for; "busy"
are those answered 503 because the queue was full. "Response" is what the
person waits, "wait" the part of it spent waiting for a free worker.

| Workers | People | Seconds between actions | Jobs | Done | Busy (503) | Response: median | 95th pct. | Wait: median | 95th pct. | Page load: median | 95th pct. | Probe: 99th pct. |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| 1 | 10 | 5  |  73 |  73 |   0 |  7.5 | 65.4 |  5.0 | 64.7 | 0.11 | 0.28 | 0.07 |
| 2 | 10 | 5  | 132 | 132 |   0 |  1.3 | 33.3 |  0.3 | 27.7 | 0.12 | 0.23 | 0.07 |
| 4 | 10 | 5  | 174 | 174 |   0 |  1.1 | 37.1 |  0.0 | 11.8 | 0.11 | 0.18 | 0.12 |
| 1 | 30 | 20 | 200 |  70 | 130 | 14.2 | 69.7 | 11.2 | 66.8 | 0.13 | 0.27 | 0.06 |
| 2 | 30 | 20 | 161 | 136 |  25 | 24.0 | 69.2 | 16.7 | 67.0 | 0.17 | 0.30 | 0.07 |
| 4 | 30 | 20 | 196 | 196 |   0 |  5.2 | 39.2 |  3.0 | 30.5 | 0.18 | 0.29 | 0.10 |
| 1 | 30 | 5  | 599 |  52 | 547 | 42.9 | 68.8 | 41.8 | 66.8 | 0.14 | 0.39 | 0.10 |
| 2 | 30 | 5  | 434 | 152 | 282 | 11.3 | 69.8 |  8.8 | 66.4 | 0.16 | 0.35 | 0.16 |
| 4 | 30 | 5  | 204 | 204 |   0 | 18.9 | 52.2 | 15.5 | 36.9 | 0.21 | 0.31 | 0.15 |

(A person who is answered 503 at once acts again sooner than one who
waits, which is why the overloaded runs count more jobs.)

How long each kind of job ran once it had a worker, over all runs:

| Job | Number | Median | 95th pct. | Longest |
|---|---|---|---|---|
| Table page (metadata, taxonomy) | 174 | 0.01 | 0.04 | 0.06 |
| `adiv_boxplot`  | 133 | 0.47 | 1.14 | 1.51 |
| `adiv_corrplot` |  53 | 0.38 | 1.60 | 2.44 |
| `taxa_forest`   |  49 | 0.69 | 1.65 | 2.00 |
| `taxa_stacked`  |  89 | 0.80 | 1.54 | 2.26 |
| `taxa_heatmap`  |  53 | 0.99 | 4.33 | 6.14 |
| `rare_corrplot` |  22 | 1.06 | 1.67 | 1.95 |
| `taxa_boxplot`  |  68 | 1.76 | 3.83 | 5.28 |
| `bdiv_boxplot`  |  49 | 0.83 | 39.7 | 41.1 |
| `bdiv_ord_plot` |  97 | 1.18 | 43.9 | 48.3 |

What the numbers say:

- **The main process stays responsive whatever the workers are doing.**
  In every run, including those where most jobs were turned away, a whole
  page load took 0.4 seconds or less at the 95th percentile, and the probe
  that needs no worker was answered within 0.3 seconds at worst. All 6,108
  requests for pages, static files, the schema and new sessions succeeded.
- **Capacity is the workers, and one kind of job sets it.** Almost every
  job takes one or two seconds. The exception is a permutation test on a
  large project: PERMANOVA with 999 permutations on the 1,006-sample
  example took 31 to 36 seconds (median; 48 at most) on one core, against
  under a second on the 50-sample example. In this test one action in
  ten was such a job, which is deliberately many. While one runs, its
  worker serves nobody else, so with one or two workers a few of them
  make everyone wait: hence waits of half a minute and more at the 95th
  percentile even where the median wait is under a second.
- **One worker is not enough for a shared server.** Ten people were
  served, but half of their requests waited five seconds or more.
- **Four workers** served 30 people acting every 20 seconds, and 30
  acting every 5 seconds, without turning anyone away; the median wait
  was 3 and 15 seconds. Two workers turned away 25 of 161 jobs in the
  first case.
- **No job reached the 60-second time limit**, but the large permutation
  tests come within 12 seconds of it on this hardware. A project a few
  times larger than 1,000 samples would pass it with the default
  settings.

### One account starting 40 jobs at once

The 40 exports arrived while the others browsed. With two workers and a
short queue ahead, 16 were accepted and 24 were answered 429, as the
per-account limit intends. In the other runs the outcome was decided
elsewhere: where the queue was already full of other people's jobs, most
of the 40 were answered 503 like everyone else's (39 or 40 with one
worker, 26 to 34 with two or four under 30 people); with four workers and 30 people acting every 20 seconds, 25 were
accepted and 15 answered 429; and with four workers and ten people the
exports, which take 0.03 seconds each, finished faster than they arrived,
so 38 were served and 2 refused. The limit is on jobs waiting or running
at one moment, not on how many an account may start in a minute.

### Signing in while the provider is slow

Ten people signed in at the same moment through a provider that took 2
seconds to answer each token request. In all nine runs every sign-in
succeeded; the callback took 2.3 seconds (median) and 4.3 at most, and the
probe was answered within 0.26 seconds throughout. Before this was
measured, atima asked the provider from its main process, which would
have stopped the whole server for those 2 seconds, ten times over; it now
asks in the background.

### AI apps

Two apps, each calling `make_plot` six times at once, five times over
(60 calls per run, against a server without accounts, where the
per-account limit does not apply). All 180 calls succeeded. Each answer
was 59 kB, the figure included.

| Workers | Response: median | 95th pct. |
|---|---|---|
| 1 | 8.8 | 12.3 |
| 2 | 4.2 |  7.5 |
| 4 | 2.2 |  5.6 |

### Stopping

`shutdown-stress.sh` (a busy worker pool, stopped in a new R process each
round): 300 rounds with R 4.6.2 and 300 with R 4.5.3. None hung or failed.

`stop-under-load.sh` (a whole server container, stopped while six
simulated people and two AI apps kept its one or two workers busy): in the
first 30 rounds, 29 stops were clean and one was not. That server went on
answering requests after the stop signal until Docker killed it 30
seconds later. The signal had arrived while R was running a request's
callback, where an interrupt ends the callback and nothing else. atima
now notes an interrupt that arrives there and stops when the callback
returns (`R/shutdown.R`). With that change, 60 rounds of 60 were clean,
in 1 to 6 seconds.

The browsing runs above were made before that change. One run was
repeated after it (`...-after-fix` in `results/`: two workers, ten people)
and gave the same page-load and probe times; its job times differ from
the first run's only as two runs of a random mix do.


## Results after the change to measured cores, 15 November 2026

(Since 1 December 2026 atima no longer measures what a job uses: the
cores a job is given are reserved for it until it ends. The runs below
were made with the measuring version and have not been repeated. Expect
fewer jobs side by side while a beta diversity job holds its cores.)

atima now has one setting, `cpus`: the cores the whole server may use.
One is kept for the process that answers requests, there is a worker for
each of the others, and what counts as in use is what the server
measures each worker to be using (`R/jobs.R`). The same test was run
before and after that change, on the same day and the same machine as
above, both times with the settings left at their defaults. Before, the
defaults on six cores were 3 workers of 2 cores each; after, `cpus = 6`,
which is 5 workers. Both images had rbiom at commit f51c971. The mix of
plots is the one in the table at the top: of the plots, 26% compute
distances (`bdiv_ord_plot`, `bdiv_boxplot`) and may be given more than
one core; on the 1,006-sample project those are also the permutation
tests that run for half a minute.

Files: `results/*-step15-*`. Times in seconds.

| Run | People | Jobs | Done | Busy (503) | Time limit (504) | Response: median | 95th pct. | Wait: median | 95th pct. | Page load: 95th pct. | Probe: 99th pct. |
|---|---|---|---|---|---|---|---|---|---|---|---|
| Before | 10 | 103 | 103 |  0 |  0 |  5.0 | 41.1 |  2.7 | 24.3 | 0.25 | 0.17 |
| After  | 10 | 153 | 153 |  0 |  0 |  1.3 | 41.7 |  0.0 |  4.5 | 0.21 | 0.17 |
| Before | 30 | 182 | 151 | 31 |  0 | 36.8 | 67.2 | 32.4 | 60.4 | 0.50 | 0.27 |
| After  | 30 | 198 | 188 |  0 | 10 | 12.9 | 55.8 | 11.1 | 54.6 | 0.60 | 0.79 |
| After, one BLAS thread | 30 | 207 | 207 | 0 | 0 | 14.4 | 52.2 | 12.2 | 39.5 | 0.37 | 0.19 |

AI apps (two apps, six `make_plot` calls at once, five rounds, a server
without accounts): median response 2.5 s before, 1.5 s after; 95th
percentile 6.6 s and 6.2 s. All 60 calls succeeded both times.

What the numbers say:

- **Ten people no longer wait.** Half of their jobs started at once, and
  19 in 20 within 4.5 seconds, where before one in twenty waited 24
  seconds behind somebody's permutation test. They got half as many jobs
  again done in the same three minutes.
- **Thirty people clicking every five seconds are still more than six
  cores can serve**, but nobody was turned away, where 31 jobs were
  before, and the median wait fell from 32 to 11 seconds.
- **Five long jobs side by side are slower than three.** In the run
  after the change, ten permutation tests were stopped at the 60-second
  limit; none was before. Each ran slower because five of them now run
  at the same time on a machine that also runs the load generator, and
  because of the next point.
- **The linear algebra library's threads matter.** In the container, R
  uses OpenBLAS, which starts a thread for every core whatever `cpus` a
  job was given; rbiom does not limit it. For the last row the server
  was started with `OPENBLAS_NUM_THREADS=1` and `OMP_NUM_THREADS=1` in
  its environment and nothing else changed: every job finished, none
  reached the time limit, and the probe was answered as fast as before
  the change. (Measured on its own: one ordination of 1,006 samples
  takes 3.8 seconds and 16 seconds of processor time with OpenBLAS's
  threads, 1.1 seconds with one.)

How rbiom's functions respond to more cores, timed one at a time on the
same machine under Windows (R 4.6.1, rbiom at f51c971, which has six
cores, so 8 and 16 threads share them), in seconds:

| Call | Samples | 1 core | 2 | 4 | 8 | 16 |
|---|---|---|---|---|---|---|
| Weighted UniFrac distances | 980 | 0.95 | 0.50 | 0.28 | 0.22 | 0.28 |
| Weighted UniFrac distances | 3,920 | 16.0 | 8.7 | 5.6 | 3.9 | 4.0 |
| Bray-Curtis distances | 1,005 | 0.07 | 0.03 | 0.01 | 0.02 | 0.02 |
| Bray-Curtis distances | 4,020 | 1.20 | 0.62 | 0.34 | 0.26 | 0.31 |
| `bdiv_ord_plot`, no statistics | 1,005 | 2.2 | 2.2 | 2.1 | 2.4 | 2.2 |
| `bdiv_ord_plot`, no statistics | 4,020 | 85 | 87 | 89 | 99 | 93 |
| `bdiv_ord_plot`, PERMANOVA | 1,005 | 34.5 | 34.1 | 33.1 | 33.0 | 33.2 |
| `bdiv_boxplot`, permutation test | 1,005 | 27.6 | 25.9 | 25.6 | 26.2 | 31.1 |
| `bdiv_heatmap` | 4,020 | 47.5 | 42.5 | 42.3 | 41.9 | 43.5 |
| `bdiv_clusters` | 4,020 | 6.9 | 6.1 | 6.1 | 5.9 | 6.2 |
| `adiv_boxplot` with statistics | 4,020 | 0.88 | 0.89 | 0.87 | 0.89 | 0.90 |
| `rarefy` | 4,020 | 0.12 | 0.06 | 0.04 | 0.04 | 0.03 |
| `rare_multiplot` | 4,020 | 3.1 | 2.6 | 2.4 | 2.3 | 2.4 |
| `write_xlsx` | 4,020 | 35.6 | 33.3 | 33.2 | 34.0 | 34.0 |

With 50 samples every call took under 1.2 seconds at any number of
cores. Only the distances gain, and they are a small part of most jobs:
the permutation test and the ordination itself run on one core. That is
why atima gives more than one core only to the functions that compute
distances, and counts what a job is measured to use, not what it was
given.


## Results on an eight-core server, 1 December 2026

The first runs on a server instead of a desktop, and the first with the
version that reserves the cores a job is given (see the note at the top of
the section above). Files: `results/20261201T*`.

**Hardware and software.** A virtual machine with 8 cores of an Intel Xeon
E5-2670 v2 (2.5 GHz, a processor from 2013) and 188 GB of memory, Ubuntu
20.04 (kernel 5.4), Docker Engine 28.1. The atima image was built with
R 4.5 on Ubuntu 24.04 (the R 4.6 image does not build on a kernel this
old), with rbiom 4.0.0 at commit 14bd807, which runs the linear algebra
library on one thread inside any call that is given fewer cores than the
machine has. `ATIMA_CPUS` was 8: one core for the web server's process
and seven workers. The server, Caddy, the mock sign-in provider and the
load generator ran on that machine, and so did a second, idle atima
server. Time limit 60 seconds; three minutes of browsing per run; each
run on a new, empty server. "One BLAS thread" means the server was
started with `OPENBLAS_NUM_THREADS=1` and `OMP_NUM_THREADS=1`
(`BLAS1=1`). Times in seconds.

| Run | People | Jobs | Done | Busy (503) | Time limit (504) | Response: median | 95th pct. | Wait: median | 95th pct. | Page load: 95th pct. | Probe: 99th pct. |
|---|---|---|---|---|---|---|---|---|---|---|---|
| Defaults        |  30 | 192 | 170 |   0 | 22 | 13.5 | 62.2 | 12.1 | 60.2 | 0.79 | 0.42 |
| One BLAS thread |  30 | 238 | 222 |   0 | 16 |  9.3 | 40.1 |  7.6 | 38.5 | 0.75 | 0.26 |
| Defaults        | 100 | 764 | 235 | 508 | 21 | 54.9 | 81.6 | 53.1 | 79.6 | 6.40 | 3.29 |
| One BLAS thread | 100 | 791 | 263 | 503 | 25 | 57.4 | 90.9 | 55.1 | 89.8 | 6.72 | 3.35 |

AI apps (two apps, six `make_plot` calls at once, five rounds, a server
without accounts): all 60 calls succeeded in both settings; median
response 3.8 s, 95th percentile 11.4 and 11.6 s.

What the numbers say:

- **The permutation tests on 1,006 samples did not finish within 60
  seconds on this processor, in any run.** Every job stopped at the time
  limit was a `bdiv_ord_plot` or `bdiv_boxplot` with 999 permutations on
  the larger example, and none of those succeeded; the same plots on 50
  samples ran for about 2 seconds. On the desktop above they took 30 to
  46 seconds. Each one holds a worker for the whole minute before it is
  stopped, which is most of what the other jobs waited for.
- **Thirty people clicking every five seconds are more than these eight
  cores serve promptly.** Nobody was turned away, but half the jobs
  waited 12 seconds or more.
- **One BLAS thread still helps at 30 people**, although rbiom now limits
  the library in the calls that are given cores: 30% more jobs done, the
  median wait down from 12 to 8 seconds, the 95th percentile from 60 to
  39. The functions that take no `cpus` are not limited by rbiom. (One
  look at `top` during the run with the defaults showed seven workers
  at one core each.)
- **A hundred such people fill the queue**: two thirds of their jobs were
  answered 503, and it made no difference how the library was set. The
  page still loaded, in 6.4 seconds for 19 of 20, and the probe's 99th
  percentile was 3.3 seconds, so the web server's process was slowed too.
- Ten sign-ins at once through a provider that waits 2 seconds: 4.9
  seconds at the median in every run, the probe answered within 0.7.
- In both 100-person runs one probe request was answered 500, 2 seconds
  after the flood of 40 exports met the full queue. Not explained: the
  same run on the desktop above did not show it, and the server's log
  was not kept. `run-series.sh` now saves the server's error lines
  beside each run's results.


## Results with the analysis pages, 4 December 2026

One run at modest scale, to check the test against the new routes and to
have numbers to compare later runs with. Files:
`results/20261204T075614Z-r8-local-10.*`.

**Hardware and software.** A virtual machine with 4 cores of an Intel
Xeon at 2.1 GHz and 15 GB of memory, Linux. atima (development version,
step R8 of the revamp) with mieco 0.1.0 and rbiom 3.1.0 from CRAN, R 4.6.2,
started with `atima::run(auth = "none", cpus = 4)` outside a container:
three workers, no time limit, no per-account limit (a server without
accounts). The load generator ran on the same machine, so it competed
with the three workers for the cores. Ten people browsing for three
minutes, the flood of 40 downloads, and two AI apps with five rounds of
six `run_page` calls. 1,365 requests.

Times in seconds.

| Requests | Number | Done | Other | Response: median | 95th pct. | Wait: median | 95th pct. |
|---|---|---|---|---|---|---|---|
| Page runs | 231 | 225 | 4 needed a setting (298), 2 busy (503) | 0.43 | 3.2 | 0.00 | 1.0 |
| Steps of a guided workflow (within the runs) | 92 | | | | | | |
| The whole page load | 10 | 10 | | 1.2 | 6.0 | | |
| Page schema (`/api/page/schema`) | 93 | 93 | | 0.13 | 0.46 | | |
| Run status (`/api/page/status`) | 43 | 43 | | 0.08 | 0.38 | | |
| Report keep, list, view | 14, 14, 3 | all | | 0.08, 0.07, 0.54 | 0.26, 0.27, 0.59 | | |
| Workflow list, questions, start, progress | 19, 19, 19, 92 | all | | 0.08, 0.07, 0.16, 0.04 | 0.16, 0.11, 0.40, 0.12 | | |
| Flood of 40 downloads at once | 40 | 30 | 10 busy (503) | 2.3 | 2.5 | 1.7 | 1.9 |
| AI apps, `run_page` | 60 | 60 | | 0.65 | 1.7 | 0.14 | 1.2 |
| Probe (`/api/session/heartbeat`) | 284 | 284 | | 0.04 | 0.25 (99th: 0.53, longest 0.78) | | |

What the numbers say:

- **Most runs are short.** Half the page runs took 0.43 seconds from
  request to answer and ran 0.12 seconds on a worker; 19 in 20 ran within
  1.1 seconds. The longest, 15 seconds, were runs on the 1,006-sample
  example that waited behind others. Group tests and Ordination, which
  ran PERMANOVA on a new rarefaction every time, were not slower than the
  rest at the median.
- **The page load is slow only on a fresh server.** The first visitor of
  each example waits for a worker to read the project (the summary that
  is then kept in memory): 95th percentile 6 seconds, median 1.2.
- **The flood filled the queue.** Of 40 downloads at once, 30 were queued
  and 10 answered 503, and two people's runs in that moment were answered
  503 as well. A server with accounts would have stopped the flood at 16
  (`jobs_per_user`).
- **Four runs answered with a setting they still needed** (298): a
  randomly chosen method (on Heat map and Explains) that needs a column
  the defaults did not give. That is the answer a person sees as "Choose
  ..." on the page, not an error.
- **AI apps**: every call succeeded; each answer, the figure included,
  was 47 kB at the median.

**A stall found and fixed.** The first runs of the new test showed the
probe waiting up to 49 seconds. A run of the Distances page on the
1,006-sample example returned its distance matrix as a table of a
million cells, and the main process, which turns every answer into JSON,
spent 50 seconds on it and answered nobody else meanwhile. A result
table now sends the browser at most 5,000 cells (at most 5,000 rows, as
before), which takes the main process a quarter of a second at most; the
download still has every row (`table_max_cells` in `R/worker-page.R`).
With a limit of 20,000 cells the probe's longest wait was 1.4 seconds;
with 5,000 it was 0.78.

