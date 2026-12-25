;;; (wedding server) -- the web app behind nginx.
;;;
;;;   GET  /                  invitation + RSVP form
;;;   POST /rsvp              save a reply, then 303 -> /thank-you
;;;   GET  /thank-you
;;;   GET  /ceremony          the same three for guests who aren't asked to
;;;   POST /ceremony/rsvp     the reception, which these never mention
;;;   GET  /ceremony/thank-you
;;;   GET  /guests            the couple's list (login)
;;;   GET  /guests.csv
;;;   POST /guests/remove, /guests/restore
;;;   GET  /health            "ok" when the database answers
;;;
;;; nginx serves /static/ itself and is the only client: the app listens
;;; on loopback, and trusts X-Real-IP (set by nginx) for rate limits.
;;; Guile's web server handles one request at a time; nginx buffers
;;; whole requests, so a slow client can't hold it up.

(define-module (wedding server)
  #:use-module (ice-9 getopt-long)
  #:use-module (ice-9 match)
  #:use-module (rnrs bytevectors)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-11)
  #:use-module (gcrypt base16)
  #:use-module (gcrypt hash)
  #:use-module (gcrypt random)
  #:use-module (web request)
  #:use-module (web response)
  #:use-module (web server)
  #:use-module (web uri)
  #:use-module (wedding auth)
  #:use-module (wedding config)
  #:use-module (wedding form)
  #:use-module (wedding html)
  #:use-module (wedding notify)
  #:use-module (wedding pages)
  #:use-module (wedding store)
  #:export (make-handler
            main))

;; Replies per address per hour, and in total per hour.  Generous: a
;; family on one phone network shares an address.
(define %replies-per-address 20)
(define %replies-per-hour 300)
(define %logins-per-address 10)           ;failed logins per 15 minutes

(define (log fmt . args)
  (apply format (current-error-port) (string-append fmt "~%") args))

(define (new-token)
  (bytevector->base16-string (gen-random-bv 16)))

(define* (html-response document #:key (code 200) (headers '()))
  (values (build-response
           #:code code
           #:headers `((content-type . (text/html (charset . "utf-8")))
                       (cache-control . (no-store))
                       ,@headers))
          (html->string document)))

(define (redirect location)
  (values (build-response #:code 303
                          #:headers `((location . ,(string->uri-reference location))
                                      (cache-control . (no-store))))
          ""))

(define (text-response code text)
  (values (build-response #:code code
                          #:headers '((content-type . (text/plain (charset . "utf-8")))
                                      (cache-control . (no-store))))
          text))

(define (client-address request)
  (or (assq-ref (request-headers request) 'x-real-ip) "unknown"))

(define (query-ref request key)
  (let ((query (uri-query (request-uri request))))
    (and query
         (assoc-ref (or (parse-form-body query) '()) key))))

(define* (make-handler #:key database-file config static base-url)
  (let ((db (open-store database-file))
        (per-address (make-limiter %replies-per-address 3600))
        (overall (make-limiter %replies-per-hour 3600))
        (logins (make-limiter %logins-per-address 900))
        ;; Fixed per password: lets the guest-list buttons prove they came
        ;; from the guest-list page.
        (csrf (bytevector->base16-string
               (sha256 (string->utf8
                        (string-append "csrf:"
                                       (config-ref config "GUESTS_PASSWORD_HASH"
                                                   (new-token))))))))

    (define (page . args)
      (apply html-response args))

    (define* (invitation #:key (form '()) (errors '()) notice (code 200)
                         ceremony-only?)
      (page (invitation-page #:static static #:base-url base-url
                             #:token (let ((t (form-ref form "token")))
                                       (if (string-null? t) (new-token) t))
                             #:form form #:errors errors #:notice notice
                             #:ceremony-only? ceremony-only?)
            #:code code))

    (define* (message code title text #:key ceremony-only?)
      (page (message-page #:static static #:base-url base-url
                          #:title title #:text text
                          #:ceremony-only? ceremony-only?)
            #:code code))

    (define (thank-you request ceremony-only?)
      (page (thank-you-page #:static static #:base-url base-url
                            #:coming? (not (query-ref request "regrets"))
                            #:ceremony-only? ceremony-only?)))

    (define (rsvp request body ceremony-only?)
      (let ((form (parse-form-body body))
            (address (client-address request)))
        (cond
         ((not form)
          (message 400 "Something went wrong"
                   "Your reply couldn't be read. Please go back and try again."
                   #:ceremony-only? ceremony-only?))
         ((not (string-null? (form-ref form "nickname")))
          ;; Show the form again rather than dropping the reply silently,
          ;; in case a browser auto-filled the hidden field.
          (invitation #:form (alist-delete "nickname" form)
                      #:ceremony-only? ceremony-only?
                      #:notice "Please check your reply and send it again."
                      #:code 400))
         ((not (and (limiter-allow? per-address address)
                    (limiter-allow? overall 'all)))
          (message 429 "Please call us"
                   "We have received many replies at once. Please try again \
later, or call (727) 503-6431."
                   #:ceremony-only? ceremony-only?))
         (else
          (let-values (((reply errors) (form->reply form
                                                 #:ceremony-only? ceremony-only?)))
            (if (not reply)
                (invitation #:form form #:errors errors #:code 400
                            #:ceremony-only? ceremony-only?)
                (let ((token (form-ref form "token")))
                  (if (not (and (= 32 (string-length token))
                                (string-every (char-set-union char-set:digit
                                                              (string->char-set "abcdef"))
                                              token)))
                      (invitation #:form (alist-delete "token" form)
                                  #:ceremony-only? ceremony-only?
                                  #:notice "Please check your reply and send it again."
                                  #:code 400)
                      (let ((result (save-reply! db token reply)))
                        (limiter-count! per-address address)
                        (limiter-count! overall 'all)
                        (log "reply ~a" result)
                        (redirect
                         (string-append
                          (if ceremony-only? "/ceremony" "")
                          (if (or (reply-wedding? reply)
                                  (reply-reception? reply))
                              "/thank-you"
                              "/thank-you?regrets=1"))))))))))))

    (define (require-login request thunk)
      (let ((address (client-address request)))
        (if (not (limiter-allow? logins address))
            (text-response 429 "Too many attempts; try again in 15 minutes.\n")
            (match (check-login request config)
              ('ok (thunk))
              ('closed (text-response 403 "The guest list isn't set up yet.\n"))
              (result
               (when (eq? result 'wrong) (limiter-count! logins address))
               (values (build-response
                        #:code 401
                        #:headers '((www-authenticate . ((basic (realm . "Wedding guest list"))))
                                    (content-type . (text/plain (charset . "utf-8")))
                                    (cache-control . (no-store))))
                       "Login required.\n"))))))

    (define (same-origin? request)
      (equal? (assq-ref (request-headers request) 'origin) base-url))

    (define (change-entry request body removed?)
      (require-login request
        (lambda ()
          (let* ((form (or (parse-form-body body) '()))
                 (id (string->number (form-ref form "id"))))
            (if (not (and (same-origin? request)
                          (string=? (form-ref form "csrf") csrf)
                          (exact-integer? id)))
                (text-response 403 "Refused.\n")
                (begin
                  (set-removed! db id removed?)
                  (redirect "/guests")))))))

    (lambda (request body)
      (let* ((method (request-method request))
             (path (uri-path (request-uri request)))
             (ceremony-only? (string-prefix-ci? "/ceremony" path)))
        (catch #t
          (lambda ()
            (match (cons (if (eq? method 'HEAD) 'GET method) path)
              (('GET . "/") (invitation))
              (('POST . "/rsvp") (rsvp request body #f))
              (('GET . "/rsvp") (redirect "/#reply"))
              (('GET . "/thank-you") (thank-you request #f))
              (('GET . (or "/ceremony" "/ceremony/"))
               (invitation #:ceremony-only? #t))
              (('POST . "/ceremony/rsvp") (rsvp request body #t))
              (('GET . "/ceremony/rsvp") (redirect "/ceremony#reply"))
              (('GET . "/ceremony/thank-you") (thank-you request #t))
              (('GET . "/guests")
               (require-login request
                 (lambda ()
                   (page (guests-page (all-entries db) #:static static
                                      #:base-url base-url #:csrf csrf)))))
              (('GET . "/guests.csv")
               (require-login request
                 (lambda ()
                   (values (build-response
                            #:headers '((content-type . (text/csv (charset . "utf-8")))
                                        (content-disposition
                                         . (attachment (filename . "wedding-rsvps.csv")))
                                        (cache-control . (no-store))))
                           (guests-csv (all-entries db))))))
              (('POST . "/guests/remove") (change-entry request body #t))
              (('POST . "/guests/restore") (change-entry request body #f))
              (('GET . "/health")
               (if (store-ok? db)
                   (text-response 200 "ok\n")
                   (text-response 503 "database unavailable\n")))
              (_ (message 404 "Not found" "There is nothing at this address."
                          #:ceremony-only? ceremony-only?))))
          (lambda (key . args)
            ;; Never print ARGS: they can hold form contents.
            (log "error handling ~a ~a: ~a" method path key)
            (message 500 "Something went wrong"
                     "Please try again, or call (727) 503-6431."
                     #:ceremony-only? ceremony-only?)))))))

(define %options
  '((port (value #t))
    (address (value #t))
    (database (value #t))
    (config (value #t))
    (static-version (value #t))
    (base-url (value #t))))

(define (main args)
  (let* ((options (getopt-long args %options))
         (option (lambda (name default) (option-ref options name default)))
         (database (option 'database "rsvp.db"))
         (config (read-config (option 'config #f)))
         (base-url (option 'base-url "https://wedding.thewilley.family"))
         (address (option 'address "127.0.0.1"))
         (port (string->number (option 'port "8113"))))
    (setlocale LC_ALL "")
    (setvbuf (current-error-port) 'line)
    ;; A client or curl going away mid-write must not kill the server.
    (sigaction SIGPIPE SIG_IGN)
    (close-store (open-store database))   ;create the schema up front
    (start-notifier database config base-url)
    (log "wedding: listening on ~a:~a" address port)
    (run-server (make-handler #:database-file database
                              #:config config
                              #:static (option 'static-version "dev")
                              #:base-url base-url)
                'http
                (list #:host address #:port port))))
