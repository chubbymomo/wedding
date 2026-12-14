#!/bin/sh
# Rate limits, against a FRESH test instance (it adds 20 replies and
# locks 127.0.0.1 out of the guest list for 15 minutes):
#   BASE=http://127.0.0.1:18112 PASSWORD=... tests/e2e-limits.sh
set -u
BASE=${BASE:?} PASSWORD=${PASSWORD:?}
token() { curl -s "$BASE/" | grep -o 'name="token" value="[0-9a-f]*"' | grep -o '[0-9a-f]\{32\}'; }
post() { curl -s -o /dev/null -w '%{http_code}' -X POST "$BASE/rsvp" -d "token=$(token)" -d "name=Guest $1" -d wedding=yes -d reception=yes -d party=1; }
i=1; while [ $i -le 20 ]; do c=$(post $i); [ "$c" = 303 ] || { echo "FAIL reply $i got $c"; exit 1; }; i=$((i + 1)); done
c=$(post 21); [ "$c" = 429 ] && echo "ok   21st reply from one address in an hour -> 429" || { echo "FAIL reply limit: $c"; exit 1; }
i=1; while [ $i -le 10 ]; do curl -s -o /dev/null -u wedding:wrong "$BASE/guests"; i=$((i + 1)); done
c=$(curl -s -o /dev/null -w '%{http_code}' -u "wedding:$PASSWORD" "$BASE/guests")
[ "$c" = 429 ] && echo "ok   after 10 wrong passwords even the right one waits (429)" || { echo "FAIL login limit: $c"; exit 1; }
