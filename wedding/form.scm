;;; (wedding form) -- reading and checking the RSVP form.

(define-module (wedding form)
  #:use-module (ice-9 match)
  #:use-module (rnrs bytevectors)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (web uri)
  #:export (parse-form-body
            form-ref
            clean-text

            <reply>
            make-reply
            reply?
            reply-name reply-wedding? reply-reception? reply-party
            reply-others reply-contact reply-note reply-ceremony-only?

            %max-party
            form->reply))

;;; Parsing.

;; application/x-www-form-urlencoded body -> alist, or #f when it isn't
;; valid UTF-8 / percent-encoding.  `+' means space.
(define (parse-form-body body)
  (catch #t
    (lambda ()
      (let ((text (cond ((bytevector? body) (utf8->string body))
                        ((string? body) body)
                        (else ""))))
        (filter-map
         (lambda (pair)
           (and (not (string-null? pair))
                (match (string-index pair #\=)
                  (#f (cons (uri-decode pair) ""))
                  (i  (cons (uri-decode (substring pair 0 i))
                            (uri-decode (substring pair (+ i 1))))))))
         (string-split text #\&))))
    (lambda _ #f)))

(define (form-ref form name)
  (or (assoc-ref form name) ""))

;; Drop control characters (and, unless MULTI-LINE?, line breaks), turn
;; runs of spaces into one, trim, and cap the length.
(define* (clean-text str #:key multi-line? (max-length 500))
  (define (keep? c)
    (or (and multi-line? (char=? c #\newline))
        (not (or (char-set-contains? char-set:iso-control c)
                 ;; bidi overrides and other invisible format characters,
                 ;; which could make the guest list misleading
                 (memv (char->integer c)
                       '(#x200B #x200E #x200F #x202A #x202B #x202C #x202D
                         #x202E #x2066 #x2067 #x2068 #x2069 #xFEFF))))))
  (let* ((str (string-map (lambda (c)
                            (if (and (not multi-line?)
                                     (memv c '(#\newline #\return #\tab)))
                                #\space
                                c))
                          str))
         (str (string-filter keep? str))
         (lines (map (lambda (line)
                       (string-join (remove string-null?
                                            (string-split line #\space))
                                    " "))
                     (string-split str #\newline)))
         (str (string-trim-both (string-join lines "\n"))))
    (if (> (string-length str) max-length)
        (string-take str max-length)
        str)))

;;; The reply.

(define-record-type <reply>
  (make-reply name wedding? reception? party others contact note
              ceremony-only?)
  reply?
  (name       reply-name)                ;string
  (wedding?   reply-wedding?)            ;boolean
  (reception? reply-reception?)          ;boolean
  (party      reply-party)               ;0 when not coming at all
  (others     reply-others)              ;other guests' names
  (contact    reply-contact)             ;email or phone, optional
  (note       reply-note)                ;message, optional
  (ceremony-only? reply-ceremony-only?)) ;boolean: not asked to the reception

(define %max-party 12)

(define (yes/no value)
  (cond ((string=? value "yes") 'yes)
        ((string=? value "no") 'no)
        (else #f)))

;; FORM (an alist) -> (values reply '()) or (values #f errors), where
;; ERRORS is an alist of field name -> message for the guest.  A
;; CEREMONY-ONLY? form has no reception question, and any answer to it is
;; ignored.
(define* (form->reply form #:key ceremony-only?)
  (let* ((name      (clean-text (form-ref form "name") #:max-length 120))
         (wedding   (yes/no (form-ref form "wedding")))
         (reception (and (not ceremony-only?)
                         (yes/no (form-ref form "reception"))))
         (party     (string->number (string-trim-both (form-ref form "party"))))
         (others    (clean-text (form-ref form "others")
                                #:multi-line? #t #:max-length 600))
         (contact   (clean-text (form-ref form "contact") #:max-length 200))
         (note      (clean-text (form-ref form "note")
                                #:multi-line? #t #:max-length 1500))
         (coming?   (or (eq? wedding 'yes) (eq? reception 'yes)))
         (errors
          (filter
           identity
           (list
            (and (string-null? name)
                 '("name" . "Please tell us your name."))
            (and (not wedding)
                 '("wedding" . "Please let us know about the wedding."))
            (and (not reception) (not ceremony-only?)
                 '("reception" . "Please let us know about the reception."))
            (and coming?
                 (not (and (exact-integer? party)
                           (<= 1 party %max-party)))
                 '("party" . "Please tell us how many are coming."))))))
    (if (null? errors)
        (values (make-reply name
                            (eq? wedding 'yes)
                            (eq? reception 'yes)
                            (if coming? party 0)
                            (if coming? others "")
                            contact
                            note
                            ceremony-only?)
                '())
        (values #f errors))))
