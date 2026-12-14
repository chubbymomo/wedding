;;; Unit tests.  From the source directory:
;;;   guix shell guile guile-sqlite3 guile-gcrypt -- guile -L . tests/unit.scm

(use-modules (srfi srfi-1)
             (srfi srfi-11)
             (srfi srfi-64)
             (rnrs bytevectors)
             (ice-9 regex)
             (gcrypt base64)
             (wedding auth)
             (wedding config)
             (wedding form)
             (wedding html)
             (wedding notify)
             (wedding pages)
             (wedding store))

(test-runner-current (test-runner-simple))
(test-begin "wedding")

;;; HTML

(test-equal "text and attributes are escaped"
  "<!doctype html>\n<p title=\"&quot;&gt;&lt;x\">&lt;script&gt;a&amp;b&#39;</p>"
  (html->string '(p (@ (title "\"><x")) "<script>a&b'")))

(test-equal "void elements, boolean and dropped attributes, skipped nodes"
  "<!doctype html>\n<div><input required><br>x</div>"
  (html->string '(div (input (@ (required #t) (checked #f))) (br) #f () "x")))

;;; Form parsing and checking

(test-equal "urlencoded body"
  '(("name" . "Ana María O'Neil") ("note" . "a+b=c\r\nd") ("empty" . ""))
  (parse-form-body
   (string->utf8 "name=Ana+Mar%C3%ADa+O%27Neil&note=a%2Bb%3Dc%0D%0Ad&empty=")))

(test-equal "bad percent-encoding is rejected" #f
  (parse-form-body (string->utf8 "name=%ZZ%C3")))

(test-equal "clean-text: controls, bidi, spaces, length"
  "a b c"
  (clean-text "  a\tb‮  c\x07  "))

(test-equal "clean-text keeps line breaks when asked"
  "one\ntwo"
  (clean-text "one \r\n two" #:multi-line? #t))

(define (form . pairs) pairs)

(let-values (((reply errors)
              (form->reply (form '("name" . " Jane  Doe ") '("wedding" . "yes")
                                 '("reception" . "no") '("party" . "3")
                                 '("others" . "Tom\nKid") '("contact" . "")
                                 '("note" . "")))))
  (test-assert "valid reply" (reply? reply))
  (test-equal "name tidied" "Jane Doe" (reply-name reply))
  (test-equal "party kept" 3 (reply-party reply))
  (test-assert "attending wedding only"
    (and (reply-wedding? reply) (not (reply-reception? reply)))))

(let-values (((reply errors)
              (form->reply (form '("name" . "Jo") '("wedding" . "no")
                                 '("reception" . "no") '("party" . "4")
                                 '("others" . "someone")))))
  (test-equal "declining both: party 0, others dropped"
    '(0 . "") (cons (reply-party reply) (reply-others reply))))

(let-values (((reply errors) (form->reply (form '("name" . "  ") '("party" . "99")))))
  (test-equal "missing answers are reported"
    '("name" "wedding" "reception")
    (map car errors))
  (test-assert "no reply" (not reply)))

(let-values (((reply errors)
              (form->reply (form '("name" . "A") '("wedding" . "yes")
                                 '("reception" . "yes") '("party" . "99")))))
  (test-equal "party too large" '("party") (map car errors)))

;;; Store

(define db-file (string-append (or (getenv "TMPDIR") "/tmp")
                               "/wedding-test-" (number->string (getpid)) ".db"))
(define db (open-store db-file))

(define (reply* name wedding reception party)
  (make-reply name wedding reception party "" "" ""))

(test-equal "new reply" 'new
  (save-reply! db "t1" (reply* "Jane" #t #t 2) #:now 100))
(test-equal "same form again changes nothing" 'unchanged
  (save-reply! db "t1" (reply* "Jane" #t #t 2) #:now 101))
(test-equal "pending for a recipient" '("Jane")
  (map (lambda (e) (reply-name (entry-reply e)))
       (entries-pending-for db "a@example.org")))
(mark-delivered! db "a@example.org" (entries-pending-for db "a@example.org"))
(test-equal "nothing pending once sent" '()
  (entries-pending-for db "a@example.org"))
(test-equal "other recipients are separate" 1
  (length (entries-pending-for db "b@example.org")))
(test-equal "edited reply" 'changed
  (save-reply! db "t1" (reply* "Jane" #t #f 2) #:now 200))
(test-equal "an edit is sent again, as version 2" '(2)
  (map entry-version (entries-pending-for db "a@example.org")))
(save-reply! db "t2" (reply* "Spam" #t #t 9) #:now 300)
(set-removed! db (entry-id (first (all-entries db))) #t)
(test-equal "removed replies aren't mailed" '("Jane")
  (map (lambda (e) (reply-name (entry-reply e)))
       (entries-pending-for db "a@example.org")))
(test-equal "totals skip removed replies"
  '((wedding . 2) (reception . 0) (replies . 1) (declined . 0))
  (totals (all-entries db)))
(test-equal "count since" 1 (entry-count-since db 250))
(close-store db)
(for-each (lambda (suffix) (false-if-exception (delete-file (string-append db-file suffix))))
          '("" "-wal" "-shm"))

;;; Mail

(let* ((message (compose-message "rsvp@example.org" "x@example.org"
                                 "New wedding RSVP" "Ünïcode\nline two"))
       (body (cadr (string-split (regexp-substitute/global
                                  #f "\r\n\r\n" message 'pre "\x00" 'post)
                                 #\nul))))
  (test-assert "headers use CRLF and base64"
    (and (string-contains message "Content-Transfer-Encoding: base64\r\n")
         (string-contains message "To: <x@example.org>\r\n")))
  (test-equal "body decodes to the text"
    "Ünïcode\r\nline two"
    (utf8->string
     (base64-decode (string-delete (char-set #\return #\newline) body)))))

(test-error "line breaks can't reach headers" #t
  (compose-message "rsvp@example.org" "x@example.org\r\nBcc: y@example.org"
                   "s" "t"))

;;; CSV

(let ((csv (guests-csv
            (list ((@@ (wedding store) row->entry)
                   (vector 1 1 0 0 "=HYPERLINK(\"x\")" 1 0 2 "" "+1 555" "say \"hi\"" 0))))))
  (test-assert "formula cells are neutralized"
    (string-contains csv "\"'=HYPERLINK(\"\"x\"\")\""))
  (test-assert "quotes doubled" (string-contains csv "\"say \"\"hi\"\"\"")))

;;; Config and limits

(let ((file (string-append (or (getenv "TMPDIR") "/tmp") "/wedding-conf-"
                           (number->string (getpid)))))
  (call-with-output-file file
    (lambda (port)
      (display "# comment\nNOTIFY_TO = a@x.org, b@y.org ,\nMAIL_FROM='r@x.org'\nSMTP_URL=smtps://h:465\n" port)))
  (let ((config (read-config file)))
    (test-equal "list values" '("a@x.org" "b@y.org") (config-list config "NOTIFY_TO"))
    (test-equal "quotes removed" "r@x.org" (config-ref config "MAIL_FROM"))
    (test-assert "mail configured" (mail-configured? config)))
  (delete-file file))

(let ((l (make-limiter 2 60)))
  (limiter-count! l "ip" 1000)
  (limiter-count! l "ip" 1001)
  (test-assert "limit reached" (not (limiter-allow? l "ip" 1002)))
  (test-assert "other keys unaffected" (limiter-allow? l "other" 1002))
  (test-assert "window slides" (limiter-allow? l "ip" 1062)))

(define failures (test-runner-fail-count (test-runner-current)))
(test-end "wedding")
(exit (zero? failures))
