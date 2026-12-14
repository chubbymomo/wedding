;;; (wedding config) -- the private settings file.
;;;
;;; KEY=VALUE lines; `#' starts a comment; surrounding quotes are dropped.
;;; It is never in the store (it holds a mail password and e-mail
;;; addresses).  Keys, all optional:
;;;
;;;   NOTIFY_TO            comma-separated addresses told about new replies
;;;   MAIL_FROM            sender address (must be allowed for SMTP_USER)
;;;   SMTP_URL             e.g. smtps://mail.thewilley.family:465
;;;   SMTP_USER, SMTP_PASSWORD
;;;   GUESTS_USER          login name for /guests (default "wedding")
;;;   GUESTS_PASSWORD_HASH crypt(3) SHA-512 hash, "$6$..."
;;;
;;; Without the mail keys no e-mail is sent; without the hash /guests is
;;; closed.

(define-module (wedding config)
  #:use-module (ice-9 rdelim)
  #:use-module (srfi srfi-1)
  #:export (read-config
            config-ref
            config-list
            mail-configured?))

(define (unquote-value value)
  (let ((n (string-length value)))
    (if (and (>= n 2)
             (memv (string-ref value 0) '(#\" #\'))
             (char=? (string-ref value 0) (string-ref value (- n 1))))
        (substring value 1 (- n 1))
        value)))

(define (read-config file)
  (if (and file (file-exists? file))
      (call-with-input-file file
        (lambda (port)
          (let loop ((line (read-line port)) (result '()))
            (if (eof-object? line)
                (reverse result)
                (let ((line (string-trim-both line)))
                  (loop (read-line port)
                        (cond ((or (string-null? line)
                                   (string-prefix? "#" line))
                               result)
                              ((string-index line #\=)
                               => (lambda (i)
                                    (acons (string-trim-both
                                            (substring line 0 i))
                                           (unquote-value
                                            (string-trim-both
                                             (substring line (+ i 1))))
                                           result)))
                              (else result))))))))
      '()))

(define* (config-ref config key #:optional default)
  (let ((value (assoc-ref config key)))
    (if (and value (not (string-null? value))) value default)))

;; Comma-separated value -> list of non-empty, trimmed strings.
(define (config-list config key)
  (remove string-null?
          (map string-trim-both
               (string-split (config-ref config key "") #\,))))

(define (mail-configured? config)
  (and (config-ref config "SMTP_URL")
       (config-ref config "MAIL_FROM")
       (pair? (config-list config "NOTIFY_TO"))))
