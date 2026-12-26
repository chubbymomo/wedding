# wedding.thewilley.family

Digital invitation and RSVP form for Elizabeth Steelman and Samuel Willey's
wedding (Saturday, February 27, 2027). It matches the printed card. Deployed
by `modules/momo/services/wedding.scm`, which has the operating notes: paths,
first-run steps and the setup tool.

## Layout

- `wedding/` contains the Guile app:
  - `server.scm`: routes, rate limits, guest-list login
  - `pages.scm`: page markup, with wording copied from the card
  - `form.scm`: reading and checking replies
  - `store.scm`: SQLite storage
  - `notify.scm`: alert emails, batched and retried
  - `auth.scm`: login check and rate limiter
  - `config.scm`: settings file
  - `html.scm`: escaping HTML writer
- `static/` is served by nginx:
  - `style.css`
  - `border.svg`, `crest.svg`: traced from photos of the card
  - `fonts/`: Monsieur La Doulaise (the card's script) and EB Garamond, both
    SIL OFL, cut down to Latin. License texts are alongside.
  - `preview.png`: the image shown when the link is shared, made from
    `tools/preview.html`.
- `tests/`:
  - `unit.scm`
  - `e2e.sh`: end-to-end checks through nginx; test instances only
  - `e2e-limits.sh`: rate limits; fresh test instance only

## Behaviour worth knowing

- There are two invitations. `/` asks guests to the wedding and the
  reception. `/ceremony` is for guests asked to the wedding only: it says
  the reception is for family and close friends, doesn't ask about it, and
  none of its pages link to `/`.  The guest list and emails show those
  guests' reception answer as "not invited".
- Anyone with the link can reply. Each form has a random token, so sending the
  same form twice, or going Back and changing an answer, edits that reply
  instead of adding another.
- New and changed replies are emailed to `NOTIFY_TO` within about a minute.
  Several replies arriving close together go out as one email, at most once
  every 5 minutes per recipient. Nothing is marked sent until the mail server
  accepts it.
- `/guests` lists every reply with totals, flags replies with the same name,
  and can remove or restore one (removed replies don't count). `/guests.csv`
  downloads the list.
- Limits: 20 replies per hour per address and 300 per hour in total. After
  10 wrong guest-list passwords, an address must wait 15 minutes.

## Running the tests

    cd sources/wedding
    guix shell guile guile-sqlite3 guile-gcrypt -- guile -L . tests/unit.scm
