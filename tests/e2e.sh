#!/bin/sh
# End-to-end checks through nginx.  Writes test replies, so run it only
# against a test instance:
#   BASE=http://127.0.0.1:18112 PASSWORD=... DB=/path/rsvp.db tests/e2e.sh
# Needs curl and sqlite3.  Exits non-zero on the first failure.
set -u
BASE=${BASE:?} PASSWORD=${PASSWORD:?} DB=${DB:?}
ORIGIN=${ORIGIN:-https://wedding.thewilley.family}
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
pass=0
ok()   { pass=$((pass + 1)); echo "ok   $1"; }
fail() { echo "FAIL $1"; [ -n "${2-}" ] && echo "     $2"; exit 1; }
code() { curl -s -o "$tmp/body" -D "$tmp/headers" -w '%{http_code}' "$@"; }
header() { grep -i "^$1:" "$tmp/headers" | head -1 | cut -d' ' -f2- | tr -d '\r'; }
token() { curl -s "$BASE/" | grep -o 'name="token" value="[0-9a-f]*"' | grep -o '[0-9a-f]\{32\}'; }
rows()  { sqlite3 "$DB" "$1"; }

t=$(token); [ ${#t} -eq 32 ] && ok "form carries a fresh token" || fail "token" "$t"

c=$(code -X POST "$BASE/rsvp" --data-urlencode "token=$t" --data-urlencode "name=Jane Q. Guest" \
      -d wedding=yes -d reception=yes -d party=3 --data-urlencode "others=Tom Guest
Little Guest" --data-urlencode "contact=jane@example.test" --data-urlencode "note=Can't wait!")
[ "$c" = 303 ] && [ "$(header location)" = /thank-you ] && ok "reply saved, 303 to thank-you" || fail "save" "$c $(header location)"

c=$(code -X POST "$BASE/rsvp" -d "token=$t" --data-urlencode "name=Jane Q. Guest" -d wedding=yes -d reception=yes -d party=3 \
      --data-urlencode "others=Tom Guest
Little Guest" --data-urlencode "contact=jane@example.test" --data-urlencode "note=Can't wait!")
[ "$c" = 303 ] && [ "$(rows 'select count(*), max(version) from reply')" = "1|1" ] && ok "double submit doesn't duplicate" || fail "double" "$(rows 'select count(*), max(version) from reply')"

c=$(code -X POST "$BASE/rsvp" -d "token=$t" --data-urlencode "name=Jane Q. Guest" -d wedding=yes -d reception=no -d party=3)
[ "$c" = 303 ] && [ "$(rows 'select count(*), version, reception from reply')" = "1|2|0" ] && ok "going back and changing an answer edits the reply" || fail "edit" "$(rows 'select count(*), version, reception from reply')"

t2=$(token)
c=$(code -X POST "$BASE/rsvp" -d "token=$t2" -d wedding=no -d reception=no -d party=1 -d name=Regretful)
[ "$c" = 303 ] && [ "$(header location)" = "/thank-you?regrets=1" ] && ok "declining both -> regrets page" || fail "regrets" "$c $(header location)"
c=$(code "$BASE/thank-you?regrets=1"); grep -q "You will be missed" "$tmp/body" && ok "regrets page wording" || fail "regrets page"

c=$(code -X POST "$BASE/rsvp" -d "token=$(token)" -d name= -d party=2 --data-urlencode "note=<b>kept</b>")
[ "$c" = 400 ] && grep -q "Please tell us your name." "$tmp/body" && grep -q "Please let us know about the reception." "$tmp/body" \
  && grep -q '&lt;b&gt;kept&lt;/b&gt;</textarea>' "$tmp/body" && ok "missing answers shown, typed text kept and escaped" || fail "validation" "$c"

c=$(code -X POST "$BASE/rsvp" -d "token=$(token)" -d name=Bot -d wedding=yes -d reception=yes -d party=1 -d nickname=spam)
[ "$c" = 400 ] && grep -q "Please check your reply" "$tmp/body" && [ "$(rows "select count(*) from reply where name='Bot'")" = 0 ] && ok "hidden-field bot reply asked to resend, not saved" || fail "honeypot" "$c"

c=$(code -X POST "$BASE/rsvp" -d "token=nothex" -d name=X -d wedding=yes -d reception=yes -d party=1)
[ "$c" = 400 ] && ok "malformed token refused" || fail "token check" "$c"

c=$(code -X POST "$BASE/rsvp" --data-binary 'name=%FF%FE&wedding=yes')
[ "$c" = 400 ] && ok "invalid UTF-8 refused" || fail "utf8" "$c"

head -c 40000 /dev/zero | tr '\0' a > "$tmp/big"
c=$(code -X POST "$BASE/rsvp" --data-binary "@$tmp/big")
[ "$c" = 413 ] && ok "oversized body stopped by nginx" || fail "size limit" "$c"

c=$(curl -s -I -o /dev/null -w '%{http_code}' "$BASE/"); [ "$c" = 200 ] && ok "HEAD /" || fail "HEAD" "$c"
c=$(code "$BASE/"); [ "$(header x-robots-tag)" = "noindex, nofollow" ] && header content-security-policy | grep -q "default-src 'none'" \
  && ok "noindex and CSP headers" || fail "headers"

c=$(code "$BASE/guests"); [ "$c" = 401 ] && header www-authenticate | grep -qi basic && ok "guest list needs a login" || fail "401" "$c"
c=$(code -u "wedding:wrong" "$BASE/guests"); [ "$c" = 401 ] && ok "wrong password refused" || fail "wrong pw" "$c"
c=$(code -u "nobody:$PASSWORD" "$BASE/guests"); [ "$c" = 401 ] && ok "wrong user refused" || fail "wrong user" "$c"

t3=$(token)
c=$(code -X POST "$BASE/rsvp" -d "token=$t3" --data-urlencode 'name=<script>alert(1)</script>' -d wedding=yes -d reception=yes -d party=1 --data-urlencode 'contact==1+2')
c=$(code -u "wedding:$PASSWORD" "$BASE/guests")
[ "$c" = 200 ] && grep -q "Jane Q. Guest" "$tmp/body" && grep -q '&lt;script&gt;alert(1)&lt;/script&gt;' "$tmp/body" && ! grep -q '<script>' "$tmp/body" \
  && ok "guest list shows replies, guest text escaped" || fail "guest list" "$c"
grep -q '<strong>4</strong> at the wedding, <strong>1</strong> at the reception' "$tmp/body" && ok "totals (3 + 1 at wedding, 1 at reception)" || fail "totals" "$(grep -o 'class="totals".\{0,160\}' "$tmp/body")"

csrf=$(grep -o 'name="csrf" value="[0-9a-f]*"' "$tmp/body" | head -1 | grep -o '[0-9a-f]\{64\}')
id=$(rows "select id from reply where name like '<script>%'")
c=$(code -u "wedding:$PASSWORD" -X POST "$BASE/guests/remove" -d "id=$id" -d "csrf=$csrf")
[ "$c" = 403 ] && ok "remove refused without same-site Origin" || fail "origin check" "$c"
c=$(code -u "wedding:$PASSWORD" -H "Origin: $ORIGIN" -X POST "$BASE/guests/remove" -d "id=$id" -d "csrf=bad")
[ "$c" = 403 ] && ok "remove refused with wrong form key" || fail "csrf check" "$c"
c=$(code -u "wedding:$PASSWORD" -H "Origin: $ORIGIN" -X POST "$BASE/guests/remove" -d "id=$id" -d "csrf=$csrf")
[ "$c" = 303 ] && [ "$(rows "select removed from reply where id=$id")" = 1 ] && ok "remove works from the guest list" || fail "remove" "$c"

c=$(code -u "wedding:$PASSWORD" "$BASE/guests.csv")
[ "$c" = 200 ] && header content-disposition | grep -q 'wedding-rsvps.csv' && head -c 3 "$tmp/body" | od -An -tx1 | grep -q 'ef bb bf' \
  && grep -q "\"'=1+2\"" "$tmp/body" && ok "CSV download (BOM, formula guard)" || fail "csv" "$c"

# The ceremony-only invitation.
c=$(code "$BASE/ceremony"); [ "$c" = 200 ] && ! grep -q 'Reception to follow\|name="reception"' "$tmp/body" && grep -q 'for family and close friends' "$tmp/body" && ok "ceremony-only invitation explains the reception, doesn't invite to it" || fail "ceremony page" "$c"
c=$(code -X POST "$BASE/ceremony/rsvp" -d "token=$(token)" -d name=Cerys -d wedding=yes -d party=2)
[ "$c" = 303 ] && [ "$(header location)" = /ceremony/thank-you ] && [ "$(rows "select reception, ceremony_only from reply where name='Cerys'")" = "0|1" ] \
  && ok "ceremony-only reply saved" || fail "ceremony reply" "$c $(header location)"
c=$(code "$BASE/ceremony/thank-you"); [ "$c" = 200 ] && ! grep -qi reception "$tmp/body" && ok "its thank-you page doesn't mention the reception" || fail "ceremony thank-you" "$c"
c=$(code -X POST "$BASE/ceremony/rsvp" -d "token=$(token)" -d name= -d party=2)
[ "$c" = 400 ] && ! grep -q 'name="reception"' "$tmp/body" && grep -q 'action="/ceremony/rsvp#reply"' "$tmp/body" && ok "its form with errors doesn't ask about the reception" || fail "ceremony validation" "$c"
c=$(code -u "wedding:$PASSWORD" "$BASE/guests"); grep -q '<td>not invited</td>' "$tmp/body" && ok "guest list shows not invited" || fail "ceremony guest list" "$c"

c=$(code "$BASE/no-such-page"); [ "$c" = 404 ] && ok "404 page" || fail "404" "$c"

echo "$pass checks passed (rate limits: run tests/e2e-limits.sh separately)"
