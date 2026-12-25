;;; (wedding store) -- replies in SQLite.
;;;
;;; Every form carries a random token.  Sending the same form twice (a
;;; double click, or going Back and changing an answer) updates that one
;;; reply instead of adding another; a changed reply gets a new version
;;; and is e-mailed again.
;;;
;;; `delivery' records which version of which reply has been mailed to
;;; whom, so each recipient is caught up independently and nothing is
;;; lost while the mail server is unreachable.

(define-module (wedding store)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (sqlite3)
  #:use-module (wedding form)
  #:export (open-store
            close-store
            store-ok?

            save-reply!
            <entry>
            entry?
            entry-id entry-version entry-created entry-updated
            entry-reply entry-removed?
            all-entries
            entry-count-since
            set-removed!

            entries-pending-for
            mark-delivered!))

(define %schema "
CREATE TABLE IF NOT EXISTS reply (
  id        INTEGER PRIMARY KEY,
  token     TEXT    NOT NULL UNIQUE,
  version   INTEGER NOT NULL DEFAULT 1,
  created   INTEGER NOT NULL,          -- seconds since the epoch
  updated   INTEGER NOT NULL,
  name      TEXT    NOT NULL,
  wedding   INTEGER NOT NULL,          -- 1 = attending
  reception INTEGER NOT NULL,
  party     INTEGER NOT NULL,
  others    TEXT    NOT NULL,
  contact   TEXT    NOT NULL,
  note      TEXT    NOT NULL,
  removed   INTEGER NOT NULL DEFAULT 0, -- hidden from totals by the couple
  ceremony_only INTEGER NOT NULL DEFAULT 0 -- 1 = not asked to the reception
);
CREATE TABLE IF NOT EXISTS delivery (
  reply     INTEGER NOT NULL REFERENCES reply(id),
  version   INTEGER NOT NULL,
  recipient TEXT    NOT NULL,
  sent      INTEGER NOT NULL,
  PRIMARY KEY (reply, version, recipient)
);")

(define (open-store file)
  (let ((db (sqlite-open file (logior SQLITE_OPEN_READWRITE
                                      SQLITE_OPEN_CREATE))))
    (for-each (lambda (pragma) (query db pragma))
              '("PRAGMA busy_timeout = 5000"
                "PRAGMA journal_mode = WAL"
                "PRAGMA foreign_keys = ON"))
    (sqlite-exec db %schema)
    (add-ceremony-only-column! db)
    db))

;; For a database made before there was a ceremony-only invitation.
(define (add-ceremony-only-column! db)
  (unless (member '#("ceremony_only")
                  (query db "SELECT name FROM pragma_table_info('reply')"))
    (query db "ALTER TABLE reply
               ADD COLUMN ceremony_only INTEGER NOT NULL DEFAULT 0")))

(define (close-store db)
  (sqlite-close db))

;; SQL with `?' placeholders -> list of row vectors.
(define (query db sql . arguments)
  (let ((statement (sqlite-prepare db sql)))
    (dynamic-wind
      (const #t)
      (lambda ()
        (apply sqlite-bind-arguments statement arguments)
        (sqlite-fold-right cons '() statement))
      (lambda ()
        (sqlite-finalize statement)))))

(define (with-transaction db thunk)
  (query db "BEGIN IMMEDIATE")
  (catch #t
    (lambda ()
      (let ((result (thunk)))
        (query db "COMMIT")
        result))
    (lambda args
      (false-if-exception (query db "ROLLBACK"))
      (apply throw args))))

(define (store-ok? db)
  (false-if-exception
   (equal? (query db "SELECT 1") '(#(1)))))

(define (bool->int b) (if b 1 0))

(define (reply-values reply)
  (list (reply-name reply)
        (bool->int (reply-wedding? reply))
        (bool->int (reply-reception? reply))
        (reply-party reply)
        (reply-others reply)
        (reply-contact reply)
        (reply-note reply)
        (bool->int (reply-ceremony-only? reply))))

;; Save REPLY under TOKEN.  Returns 'new, 'changed or 'unchanged.
(define* (save-reply! db token reply #:key (now (current-time)))
  (with-transaction db
    (lambda ()
      (match (query db "SELECT name, wedding, reception, party, others,
                               contact, note, ceremony_only
                        FROM reply WHERE token = ?" token)
        (()
         (apply query db
                "INSERT INTO reply (token, created, updated, name, wedding,
                                    reception, party, others, contact, note,
                                    ceremony_only)
                 VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
                token now now (reply-values reply))
         'new)
        ((#(old ...))
         (if (equal? old (reply-values reply))
             'unchanged
             (begin
               (apply query db
                      "UPDATE reply SET name = ?, wedding = ?, reception = ?,
                              party = ?, others = ?, contact = ?, note = ?,
                              ceremony_only = ?,
                              version = version + 1, updated = ?, removed = 0
                       WHERE token = ?"
                      (append (reply-values reply) (list now token)))
               'changed)))))))

(define-record-type <entry>
  (make-entry id version created updated reply removed?)
  entry?
  (id       entry-id)
  (version  entry-version)
  (created  entry-created)
  (updated  entry-updated)
  (reply    entry-reply)
  (removed? entry-removed?))

(define %entry-columns
  "r.id, r.version, r.created, r.updated, r.name, r.wedding, r.reception,
   r.party, r.others, r.contact, r.note, r.ceremony_only, r.removed")

(define (row->entry row)
  (match row
    (#(id version created updated name wedding reception party others
       contact note ceremony-only removed)
     (make-entry id version created updated
                 (make-reply name (= wedding 1) (= reception 1) party
                             others contact note (= ceremony-only 1))
                 (= removed 1)))))

;; Newest first.
(define (all-entries db)
  (map row->entry
       (query db (string-append "SELECT " %entry-columns
                                " FROM reply r ORDER BY r.updated DESC, r.id DESC"))))

(define (entry-count-since db since)
  (match (query db "SELECT count(*) FROM reply WHERE updated >= ?" since)
    ((#(n)) n)))

(define (set-removed! db id removed?)
  (query db "UPDATE reply SET removed = ? WHERE id = ?"
         (bool->int removed?) id))

;; Replies RECIPIENT hasn't been sent in their current version, oldest
;; first.  Removed replies are never mailed.
(define (entries-pending-for db recipient)
  (map row->entry
       (query db (string-append
                  "SELECT " %entry-columns " FROM reply r
                   WHERE r.removed = 0 AND NOT EXISTS
                     (SELECT 1 FROM delivery d
                      WHERE d.reply = r.id AND d.version = r.version
                        AND d.recipient = ?)
                   ORDER BY r.updated, r.id")
              recipient)))

(define* (mark-delivered! db recipient entries #:key (now (current-time)))
  (with-transaction db
    (lambda ()
      (for-each (lambda (entry)
                  (query db "INSERT OR IGNORE INTO delivery
                             (reply, version, recipient, sent)
                             VALUES (?, ?, ?, ?)"
                         (entry-id entry) (entry-version entry)
                         recipient now))
                entries))))
