#!/bin/sh
# The whole load test, at several numbers of CPU cores, against the
# container stack on this machine. Run on the Docker host, from the
# repository root, after building the images (`docker compose build` in
# deploy/):
#
#   sh loadtest/run-series.sh "1 2 4" "10 30"
#
# The first argument is the values of ATIMA_CPUS to try (the cores atima's
# jobs may use, and so the jobs that run at once), the second the numbers
# of simulated people. For each pair a new, empty server is started (shared
# mode, behind Caddy, with the mock sign-in provider answering after
# MOCK_DELAY seconds, default 2), the test runs, and the server and its data
# are removed. Then, for each number of cores, a server without accounts is
# started for the AI-app part. Results go to loadtest/results/.
#
# THINK is the mean number of seconds between one person's actions (default
# 5, which is someone clicking without pause; 20 is closer to someone who
# looks at each figure). AGENTS=0 leaves out the AI-app part.
# BLAS1=1 gives the servers one linear algebra thread.


cpus_list="${1:-1 2 4}"
users_list="${2:-10 30}"
minutes="${MINUTES:-3}"
think="${THINK:-5}"
note="${NOTE:-}"

export MOCK_DELAY="${MOCK_DELAY:-2}"
export MSYS_NO_PATHCONV=1

# BLAS1=1 starts the servers with one linear algebra thread (compose.blas1.yaml).
blas=""; tag=""
[ "${BLAS1:-0}" = "1" ] && { blas="-f loadtest/compose.blas1.yaml"; tag="-blas1"; }

shared="docker compose -p atima-loadtest --env-file loadtest/loadtest.env -f deploy/compose.yaml -f loadtest/compose.mock.yaml -f loadtest/compose.loadtest.yaml $blas"
local="docker compose -f loadtest/compose.local.yaml $blas"

for cpus in $cpus_list; do
  export ATIMA_CPUS="$cpus"

  for users in $users_list; do
    echo "=== shared server, $cpus cores, $users people ==="
    { $shared up -d --wait atima caddy && $shared up -d mock-issuer; } >/dev/null 2>&1 || { echo "the stack did not start"; exit 1; }
    $shared run --rm -T loadtest --users "$users" --minutes "$minutes" --think "$think" --flood 40 --signins 10 \
      --label "shared-c$cpus-u$users-think$think$tag" --note "$note; cpus=$cpus mock_delay=$MOCK_DELAY" 2>&1 | grep -v "Container"
    $shared logs atima 2>/dev/null | grep -c '"event":"job_timeout"' | sed 's/^/jobs stopped at the time limit: /'
    # The server's own account of anything that went wrong, kept with the results.
    $shared logs --no-log-prefix atima 2>/dev/null | grep -E '"level":"error"|"status":500'       > "loadtest/results/$(date -u +%Y%m%dT%H%M%SZ)-shared-c$cpus-u$users-think$think$tag.errors.jsonl"
    $shared down --volumes >/dev/null 2>&1
  done

  [ "${AGENTS:-1}" = "0" ] && continue

  echo "=== local server (AI apps), $cpus cores ==="
  $local up -d --wait atima >/dev/null 2>&1 || { echo "the local server did not start"; exit 1; }
  $local run --rm -T loadtest --users 0 --minutes 0 --agents 2 --calls 6 --rounds 5 \
    --label "local-c$cpus-agents$tag" --note "$note; cpus=$cpus" 2>&1 | grep -v "Container"
  $local down --volumes >/dev/null 2>&1
done
