;;; (wedding auth) -- the login for the couple's guest list, and limits.
;;;
;;; HTTP Basic auth against a crypt(3) SHA-512 hash from the settings
;;; file.  It is only offered over HTTPS (nginx sends plain-HTTP requests
;;; for /guests to HTTPS), and failed attempts are limited per address.

(define-module (wedding auth)
  #:use-module (ice-9 match)
  #:use-module (rnrs bytevectors)
  #:use-module (gcrypt base64)
  #:use-module (web request)
  #:use-module (wedding config)
  #:export (check-login
            make-limiter
            limiter-allow?
            limiter-count!))

;; 'ok, 'missing (no credentials sent), 'wrong, or 'closed (no hash set).
(define (check-login request config)
  (let ((hash (config-ref config "GUESTS_PASSWORD_HASH"))
        (user (config-ref config "GUESTS_USER" "wedding")))
    (if (not (and hash (string-prefix? "$6$" hash)))
        'closed
        (match (request-authorization request)
          (('basic . encoded)
           (match (false-if-exception
                   (utf8->string (base64-decode encoded)))
             ((? string? decoded)
              (match (string-index decoded #\:)
                (#f 'wrong)
                (i (let ((given-user (substring decoded 0 i))
                         (password (substring decoded (+ i 1))))
                     (if (and (string=? given-user user)
                              (equal? (false-if-exception (crypt password hash))
                                      hash))
                         'ok
                         'wrong)))))
             (_ 'wrong)))
          (#f 'missing)
          (_ 'wrong)))))

;;; Sliding-window counters: at most LIMIT events per WINDOW seconds per
;;; key.  Memory is bounded: old keys are dropped as the table grows.

(define (make-limiter limit window)
  (vector limit window (make-hash-table)))

(define (recent limiter key now)
  (match limiter
    (#(limit window table)
     (filter (lambda (t) (> t (- now window)))
             (hash-ref table key '())))))

(define* (limiter-allow? limiter key #:optional (now (current-time)))
  (match limiter
    (#(limit window table)
     (< (length (recent limiter key now)) limit))))

(define* (limiter-count! limiter key #:optional (now (current-time)))
  (match limiter
    (#(limit window table)
     (when (> (hash-count (const #t) table) 5000)
       (for-each (lambda (k) (hash-remove! table k))
                 (hash-fold (lambda (k times stale)
                              (if (null? (recent limiter k now))
                                  (cons k stale)
                                  stale))
                            '() table)))
     (hash-set! table key (cons now (recent limiter key now))))))
