#!/bin/sh
# Checks that the stack takes the visitor's address and protocol from a
# trusted proxy in front of it, and from nobody else.
#
#   sh loadtest/proxy-check.sh
#
# Starts the stack behind nginx playing an institution's proxy that appends
# to X-Forwarded-For (compose.proxy.yaml, proxy.env), sends requests that
# carry a made-up X-Forwarded-For from a client at a known address, and
# reads the address each new session was stored with. Then removes the
# stack and its data. Build the images first (`docker compose build` in
# deploy/). Settings in the shell's environment win over proxy.env, e.g.
# ATIMA_TLS=internal.

set -eu
cd "$(dirname "$0")/../deploy"

stack="docker compose -p atima-proxycheck --env-file ../loadtest/proxy.env -f compose.yaml -f ../loadtest/compose.proxy.yaml"
client=172.31.250.20
fake=203.0.113.9
failed=0

trap '$stack down --volumes >/dev/null 2>&1' EXIT
# (Older versions of Compose refuse to wait for a service whose health check
# is switched off, so only the two with one are waited for.)
$stack up -d --wait atima caddy >/dev/null 2>&1
$stack up -d >/dev/null 2>&1

# The address the newest session was stored with.
stored () {
  $stack exec -T atima Rscript -e 'con <- DBI::dbConnect(RSQLite::SQLite(), "/var/lib/atima/sqlite.db", flags = RSQLite::SQLITE_RO); cat(DBI::dbGetQuery(con, "SELECT ip_address FROM sessions ORDER BY session_id DESC LIMIT 1")[[1]])'
}

check () {  # what, expected, got
  if [ "$2" = "$3" ]; then echo "ok:   $1"; else echo "FAIL: $1: expected $2, got $3"; failed=1; fi
}

init='-sS -o /dev/null -D - -X POST -H Content-Type:application/json --data {}'

# 1. Through the trusted proxy, with a made-up X-Forwarded-For.
headers=$($stack exec -T client curl $init -H "X-Forwarded-For: $fake" http://corp-proxy/api/session/init)
check "address, through the proxy" "$client" "$(stored)"
if printf '%s\n' "$headers" | grep -i '^set-cookie:' | grep -qi '; *secure'; then secure=yes; else secure=no; fi
check "cookie marked Secure, through the proxy" yes "$secure"

# 2. Straight to Caddy, past the proxy: what the visitor sends is not believed.
$stack exec -T client curl -k --connect-to atima.internal:443:caddy:443 $init -H "X-Forwarded-For: $fake" https://atima.internal/api/session/init >/dev/null
check "address, straight to Caddy" "$client" "$(stored)"

exit $failed
