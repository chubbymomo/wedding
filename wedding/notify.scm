;;; (wedding notify) -- e-mail the couple about new and changed replies.
;;;
;;; A thread checks once a minute.  For each recipient it gathers every
;;; reply they haven't had (in its current version) and sends them in one
;;; message, at most once every %min-gap seconds, so a burst of replies
;;; (or of junk) becomes one e-mail, not hundreds.  Each recipient is
;;; separate: one bouncing address doesn't hold up the others, and
;;; nothing is marked sent until the server has accepted it.
;;;
;;; Mail goes through curl over SMTPS.  The password and addresses reach
;;; curl on its stdin (--config -), never on its command line, where any
;;; local user could read them with `ps'.

(define-module (wedding notify)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 threads)
  #:use-module (rnrs bytevectors)
  #:use-module (srfi srfi-1)
  #:use-module (gcrypt base64)
  #:use-module (gcrypt random)
  #:use-module (wedding config)
  #:use-module (wedding form)
  #:use-module (wedding store)
  #:export (totals
            describe-entry
            reception-answer
            notification-text
            compose-message
            send-message
            start-notifier))

(define %poll-interval 60)
(define %min-gap 300)                     ;per recipient
(define %max-backoff 3600)

;;; Text.

(define (yes/no b) (if b "yes" "no"))

(define (reception-answer reply)
  (if (reply-ceremony-only? reply)
      "not invited"
      (yes/no (reply-reception? reply))))

;; ENTRIES -> alist: wedding, reception (people), replies, declined.
(define (totals entries)
  (let ((live (remove entry-removed? entries)))
    (define (people pred)
      (fold (lambda (e sum)
              (let ((r (entry-reply e)))
                (if (pred r) (+ sum (reply-party r)) sum)))
            0 live))
    `((wedding   . ,(people reply-wedding?))
      (reception . ,(people reply-reception?))
      (replies   . ,(length live))
      (declined  . ,(count (lambda (e)
                             (let ((r (entry-reply e)))
                               (not (or (reply-wedding? r)
                                        (reply-reception? r)))))
                           live)))))

(define (local-time-string seconds)
  (strftime "%a %b %-d, %-I:%M %p" (localtime seconds)))

(define (indent text)
  (string-join (string-split text #\newline) "\n    "))

(define (describe-entry entry)
  (let ((r (entry-reply entry)))
    (string-append
     (reply-name r) "\n"
     (format #f "  Wedding: ~a   Reception: ~a~a~%"
             (yes/no (reply-wedding? r)) (reception-answer r)
             (if (> (reply-party r) 0)
                 (format #f "   Party of ~a" (reply-party r))
                 ""))
     (if (string-null? (reply-others r)) ""
         (string-append "  With: " (indent (reply-others r)) "\n"))
     (if (string-null? (reply-contact r)) ""
         (string-append "  Contact: " (reply-contact r) "\n"))
     (if (string-null? (reply-note r)) ""
         (string-append "  Note: " (indent (reply-note r)) "\n"))
     (if (> (entry-version entry) 1)
         (format #f "  (changed; first replied ~a)~%"
                 (local-time-string (entry-created entry)))
         (format #f "  (~a)~%" (local-time-string (entry-updated entry)))))))

(define (notification-text pending all base-url)
  (let ((t (totals all)))
    (string-append
     (if (= 1 (length pending))
         "A wedding RSVP has come in:\n\n"
         (format #f "~a wedding RSVPs have come in:\n\n" (length pending)))
     (string-join (map describe-entry pending) "\n")
     "\n"
     (format #f "Totals so far: ~a at the wedding, ~a at the reception~%\
(~a ~a, ~a not coming).~%~%"
             (assq-ref t 'wedding) (assq-ref t 'reception)
             (assq-ref t 'replies)
             (if (= 1 (assq-ref t 'replies)) "reply" "replies")
             (assq-ref t 'declined))
     "Full guest list: " base-url "/guests\n")))

;;; The message.

(define (random-hex n)
  (string-concatenate
   (map (lambda (b) (format #f "~2,'0x" b))
        (bytevector->u8-list (gen-random-bv n)))))

(define (wrap-base64 str width)
  (let loop ((i 0) (lines '()))
    (if (>= i (string-length str))
        (string-join (reverse lines) "\r\n")
        (loop (+ i width)
              (cons (substring str i (min (string-length str) (+ i width)))
                    lines)))))

(define (header-safe? str)
  (not (string-any (lambda (c) (memv c '(#\return #\newline))) str)))

;; Only fixed text and configured addresses go into headers; guest input
;; only ever appears in the base64 body.
(define (compose-message from to subject text)
  (unless (every header-safe? (list from to subject))
    (error "line break in a mail header"))
  (let ((domain (match (string-index from #\@)
                  (#f "localhost")
                  (i (substring from (+ i 1))))))
    (string-append
     "From: Wedding RSVPs <" from ">\r\n"
     "To: <" to ">\r\n"
     "Subject: " subject "\r\n"
     "Date: " (strftime "%a, %d %b %Y %H:%M:%S %z" (localtime (current-time)))
     "\r\n"
     "Message-ID: <" (random-hex 12) "@" domain ">\r\n"
     "Auto-Submitted: auto-generated\r\n"
     "MIME-Version: 1.0\r\n"
     "Content-Type: text/plain; charset=utf-8\r\n"
     "Content-Transfer-Encoding: base64\r\n"
     "\r\n"
     (wrap-base64 (base64-encode
                   (string->utf8
                    (string-join (string-split text #\newline) "\r\n")))
                  76)
     "\r\n")))

;;; Sending.

(define (curl-string str)
  (unless (header-safe? str)
    (error "line break in a curl setting"))
  (string-append
   "\""
   (string-concatenate
    (map (lambda (c)
           (case c
             ((#\\) "\\\\")
             ((#\") "\\\"")
             (else (string c))))
         (string->list str)))
   "\""))

(define (send-message config recipient message)
  "Hand MESSAGE to the SMTP server for RECIPIENT; #t when accepted."
  (let* ((port (mkstemp "/tmp/wedding-mail-XXXXXX"))
         (file (port-filename port)))
    (dynamic-wind
      (const #t)
      (lambda ()
        (put-string-utf8 port message)
        (close-port port)
        (let ((curl (open-pipe* OPEN_WRITE "curl" "--config" "-")))
          (format curl "url = ~a~%" (curl-string (config-ref config "SMTP_URL")))
          (when (config-ref config "SMTP_USER")
            (format curl "user = ~a~%"
                    (curl-string (string-append
                                  (config-ref config "SMTP_USER") ":"
                                  (config-ref config "SMTP_PASSWORD" "")))))
          (format curl "mail-from = ~a~%"
                  (curl-string (config-ref config "MAIL_FROM")))
          (format curl "mail-rcpt = ~a~%" (curl-string recipient))
          (format curl "upload-file = ~a~%" (curl-string file))
          ;; smtps:// is always TLS; plain smtp:// must upgrade with
          ;; STARTTLS, except to this machine (used by the tests).
          (unless (local-url? (config-ref config "SMTP_URL"))
            (display "ssl-reqd\n" curl))
          (display "silent\nshow-error\nmax-time = 90\n" curl)
          (eqv? 0 (status:exit-val (close-pipe curl)))))
      (lambda ()
        (false-if-exception (delete-file file))))))

(define (local-url? url)
  (or (string-prefix? "smtp://127.0.0.1" url)
      (string-prefix? "smtp://localhost" url)))

(define (put-string-utf8 port str)
  (set-port-encoding! port "UTF-8")
  (display str port))

(define (log fmt . args)
  (apply format (current-error-port) (string-append "notify: " fmt "~%") args))

;;; The loop.

(define (start-notifier database-file config base-url)
  "Start the mail thread, unless mail isn't configured."
  (if (not (mail-configured? config))
      (log "no mail settings; RSVP e-mails are off")
      (let ((recipients (config-list config "NOTIFY_TO")))
        (log "sending RSVP e-mails to ~a ~a" (length recipients)
             (if (= 1 (length recipients)) "address" "addresses"))
        (call-with-new-thread
         (lambda ()
           (let ((db (open-store database-file))
                 ;; recipient -> (next-allowed-time . backoff)
                 (state (make-hash-table)))
             (let loop ()
               (catch #t
                 (lambda ()
                   (for-each
                    (lambda (recipient index)
                      (match (hash-ref state recipient '(0 . 0))
                        ((next . backoff)
                         (when (>= (current-time) next)
                           (let ((pending (entries-pending-for db recipient)))
                             (unless (null? pending)
                               (let* ((subject
                                       (if (= 1 (length pending))
                                           "New wedding RSVP"
                                           (format #f "~a new wedding RSVPs"
                                                   (length pending))))
                                      (text (notification-text
                                             pending (all-entries db) base-url))
                                      (message (compose-message
                                                (config-ref config "MAIL_FROM")
                                                recipient subject text)))
                                 (if (send-message config recipient message)
                                     (begin
                                       (mark-delivered! db recipient pending)
                                       (log "sent ~a repl~:@p to recipient ~a"
                                            (length pending) index)
                                       (hash-set! state recipient
                                                  (cons (+ (current-time)
                                                           %min-gap)
                                                        0)))
                                     (let ((backoff (min %max-backoff
                                                         (max 120 (* 2 backoff)))))
                                       (log "sending to recipient ~a failed; \
retrying in ~a s" index backoff)
                                       (hash-set! state recipient
                                                  (cons (+ (current-time) backoff)
                                                        backoff)))))))))))
                    recipients
                    (iota (length recipients) 1)))
                 (lambda (key . _)
                   ;; Only the key: arguments may contain addresses.
                   (log "error (~a); trying again later" key)))
               (sleep %poll-interval)
               (loop))))))))
