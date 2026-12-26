;;; (wedding pages) -- the invitation, thank-you page and guest list.
;;;
;;; Wording is copied from the printed invitation, in sentence case (the
;;; card itself is set all in lowercase).
;;;
;;; There are two invitations: the full one at / and, for guests asked to
;;; the wedding but not the reception, one under /ceremony.  It says who
;;; the reception is for and doesn't ask about it.  Pages made with
;;; CEREMONY-ONLY? never link to /.

(define-module (wedding pages)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-11)
  #:use-module (wedding form)
  #:use-module (wedding notify)
  #:use-module (wedding store)
  #:export (invitation-page
            thank-you-page
            guests-page
            message-page
            guests-csv))

(define %title "Elizabeth Steelman & Samuel Willey")
(define %description
  "You are invited to the wedding of Elizabeth Steelman and Samuel Willey, \
Saturday, February 27th, 2027, at 3 o'clock in the afternoon.")
(define %map-url
  "https://www.google.com/maps/search/?api=1&query=Holy+Trinity+Greek+Orthodox+Church+13555+Hillcrest+Rd+Dallas+TX+75240")
(define %phone "(727) 503-6431")
(define %phone-link "tel:+17275036431")

;; Address of PATH, such as "/rsvp", for one of the two invitations.
(define (invitation-path ceremony-only? path)
  (cond ((not ceremony-only?) path)
        ((string=? path "/") "/ceremony")
        ((string-prefix? "/#" path)
         (string-append "/ceremony" (substring path 1)))
        (else (string-append "/ceremony" path))))

(define* (layout #:key title body (class "") static base-url (preview? #f)
                 (path "/"))
  (define (asset file) (string-append "/static/" file "?v=" static))
  `(html (@ (lang "en"))
     (head
      (meta (@ (charset "utf-8")))
      (meta (@ (name "viewport") (content "width=device-width, initial-scale=1")))
      (title ,title)
      (meta (@ (name "description") (content ,%description)))
      (meta (@ (name "robots") (content "noindex, nofollow")))
      (meta (@ (name "theme-color") (content "#f4ebe1")))
      ,@(if preview?
            `((meta (@ (property "og:type") (content "website")))
              (meta (@ (property "og:title") (content ,%title)))
              (meta (@ (property "og:description") (content ,%description)))
              (meta (@ (property "og:url") (content ,(string-append base-url path))))
              (meta (@ (property "og:image")
                       (content ,(string-append base-url "/static/preview.png"))))
              (meta (@ (property "og:image:width") (content "1200")))
              (meta (@ (property "og:image:height") (content "630")))
              (meta (@ (property "og:image:alt")
                       (content "The wedding invitation's floral border and the couple's names")))
              (meta (@ (name "twitter:card") (content "summary_large_image"))))
            '())
      (link (@ (rel "icon") (href ,(asset "crest.svg")) (type "image/svg+xml")))
      (link (@ (rel "preload") (href ,(asset "fonts/monsieur-la-doulaise.woff2"))
               (as "font") (type "font/woff2") (crossorigin "anonymous")))
      (link (@ (rel "stylesheet") (href ,(asset "style.css")))))
     (body (@ (class ,class))
       ,body)))

(define (crest static)
  `(div (@ (class "crest"))
     (img (@ (src ,(string-append "/static/crest.svg?v=" static))
             (alt "") (width "330") (height "360")))
     (span (@ (class "initials") (aria-hidden "true"))
       (span (@ (class "initial-e")) "E")
       (span (@ (class "initial-s")) "S"))))

(define (front-card static ceremony-only?)
  `(article (@ (class "card front") (aria-label "Wedding invitation"))
     (img (@ (class "frame") (src ,(string-append "/static/border.svg?v=" static))
             (alt "") (width "566") (height "812")))
     (div (@ (class "inside"))
       (p (@ (class "invited")) "You are invited to the wedding of")
       (h1 (@ (class "names"))
         (span (@ (class "name")) "Elizabeth Steelman")
         (span (@ (class "and")) (span (@ (class "visually-hidden")) " ") "and"
               (span (@ (class "visually-hidden")) " "))
         (span (@ (class "name")) "Samuel Willey"))
       (p (@ (class "date")) "Saturday, February 27th")
       (p (@ (class "line year")) "Two thousand twenty-seven")
       (p (@ (class "line time")) "At 3 o'clock in the afternoon")
       (p (@ (class "church")) "Holy Trinity Greek Orthodox" (br) "Church")
       (p (@ (class "line address"))
         (a (@ (href ,%map-url) (rel "noopener") (target "_blank"))
           "13555 Hillcrest Rd, Dallas, TX 75240"
           (span (@ (class "visually-hidden")) " (map)")))
       ,(and (not ceremony-only?)
             '(p (@ (class "follow")) "Reception to follow")))))

;;; The form.

(define (field-error errors name)
  (and=> (assoc-ref errors name)
         (lambda (message)
           `(p (@ (class "field-error") (id ,(string-append name "-error")))
               ,message))))

(define (invalid errors name)
  (if (assoc-ref errors name) "true" #f))

(define (described-by errors name . others)
  (let ((ids (append (if (assoc-ref errors name)
                         (list (string-append name "-error"))
                         '())
                     others)))
    (if (null? ids) #f (string-join ids " "))))

(define (choice errors form name legend)
  (let ((value (form-ref form name)))
    `(fieldset (@ (class "choice")
                  (aria-invalid ,(invalid errors name))
                  (aria-describedby ,(described-by errors name)))
       (legend ,legend)
       ,(field-error errors name)
       (div (@ (class "options"))
         (label (input (@ (type "radio") (name ,name) (value "yes") (required #t)
                          (checked ,(string=? value "yes"))))
                (span "Joyfully accept"))
         (label (input (@ (type "radio") (name ,name) (value "no")
                          (checked ,(string=? value "no"))))
                (span "Regretfully decline"))))))

(define* (text-field errors form name label
                     #:key (type "text") required? hint autocomplete
                     (maxlength 200))
  `(div (@ (class "field"))
     (label (@ (for ,name)) ,label
            ,(and (not required?) '(span (@ (class "optional")) " (optional)")))
     ,(and hint `(p (@ (class "hint") (id ,(string-append name "-hint"))) ,hint))
     ,(field-error errors name)
     (input (@ (id ,name) (name ,name) (type ,type)
               (value ,(form-ref form name))
               (maxlength ,maxlength)
               (required ,(and required? #t))
               (autocomplete ,autocomplete)
               (aria-invalid ,(invalid errors name))
               (aria-describedby ,(apply described-by errors name
                                         (if hint
                                             (list (string-append name "-hint"))
                                             '())))))))

(define* (text-area errors form name label #:key hint (maxlength 600))
  `(div (@ (class "field"))
     (label (@ (for ,name)) ,label (span (@ (class "optional")) " (optional)"))
     ,(and hint `(p (@ (class "hint") (id ,(string-append name "-hint"))) ,hint))
     ,(field-error errors name)
     (textarea (@ (id ,name) (name ,name) (rows "3") (maxlength ,maxlength)
                  (aria-describedby ,(and hint (string-append name "-hint"))))
               ,(form-ref form name))))

(define (party-field errors form ceremony-only?)
  (let ((value (form-ref form "party")))
    `(div (@ (class "field"))
       (label (@ (for "party")) "How many will attend, including you")
       (p (@ (class "hint") (id "party-hint"))
          ,(if ceremony-only?
               "If you are declining, leave this as it is"
               "If you are declining both, leave this as it is"))
       ,(field-error errors "party")
       (select (@ (id "party") (name "party")
                  (aria-invalid ,(invalid errors "party"))
                  (aria-describedby ,(described-by errors "party" "party-hint")))
         ,@(map (lambda (n)
                  (let ((n (number->string n)))
                    `(option (@ (value ,n)
                                (selected ,(or (string=? value n)
                                               (and (string-null? value)
                                                    (string=? n "1")))))
                             ,n)))
                (iota %max-party 1))))))

(define (rsvp-form token form errors notice ceremony-only?)
  `(form (@ (class "rsvp") (method "post")
            (action ,(invitation-path ceremony-only? "/rsvp#reply"))
            (novalidate #t))
     ,(and notice `(p (@ (class "notice") (role "alert")) ,notice))
     ,(and (pair? errors)
           `(div (@ (class "error-summary") (role "alert") (tabindex "-1"))
              (p "Please check the following:")
              (ul ,@(map (match-lambda
                           ((name . message)
                            `(li (a (@ (href ,(string-append "#" name))) ,message))))
                         errors))))
     (input (@ (type "hidden") (name "token") (value ,token)))
     ,(text-field errors form "name" "Your name"
                  #:required? #t #:autocomplete "name" #:maxlength 120)
     ,(choice errors form "wedding" "The wedding")
     ,(and (not ceremony-only?)
           (choice errors form "reception" "The reception"))
     ,(party-field errors form ceremony-only?)
     ,(text-area errors form "others" "Names of the others in your party")
     ,(text-field errors form "contact" "Email or phone"
                  #:hint "In case we need to reach you" #:autocomplete "email")
     ,(text-area errors form "note" "A note for the couple" #:maxlength 1500)
     ;; Left empty by people; bots fill in every field.
     (div (@ (class "trap") (aria-hidden "true"))
       (label (@ (for "nickname")) "Leave this empty")
       (input (@ (id "nickname") (name "nickname") (type "text") (value "")
                 (tabindex "-1") (autocomplete "off"))))
     (button (@ (type "submit")) "Send reply")))

(define* (invitation-page #:key static base-url token (form '()) (errors '())
                          notice ceremony-only?)
  (layout
   #:title %title
   #:static static
   #:base-url base-url
   #:preview? #t
   #:path (invitation-path ceremony-only? "/")
   #:body
   `(main
     ,(front-card static ceremony-only?)
     (section (@ (class "card reply") (id "reply") (aria-labelledby "reply-heading"))
      (div (@ (class "sheet"))
       ,(crest static)
       (h2 (@ (id "reply-heading") (class "visually-hidden")) "Reply")
       (p (@ (class "kindly"))
          ,(if ceremony-only?
               "Kindly RSVP for the wedding. Our reception will be a small \
gathering for family and close friends, so we hope to celebrate with you at \
the church."
               "Kindly RSVP for both the wedding and the reception. \
If you will not be attending the reception, please indicate this \
in your response. (The reception will be at a separate venue.)"))
       (p (@ (class "phone"))
          "RSVP: " (a (@ (href ,%phone-link)) ,%phone))
       (p (@ (class "divider")) (span "Or reply here"))
       ,(rsvp-form token form errors notice ceremony-only?))))))

(define* (thank-you-page #:key static base-url coming? ceremony-only?)
  (layout
   #:title (string-append "Thank you — " %title)
   #:static static
   #:base-url base-url
   #:body
   `(main
     (section (@ (class "card reply thanks"))
      (div (@ (class "sheet"))
       ,(crest static)
       (h1 (@ (class "script")) "Thank you")
       (p (@ (class "kindly"))
          ,(cond ((not coming?)
                  "Your reply has been received. You will be missed.")
                 (ceremony-only?
                  "Your reply has been received. We look forward to seeing you at the church.")
                 (else
                  "Your reply has been received. We look forward to celebrating with you.")))
       (p (@ (class "kindly"))
          "If your plans change, call " (a (@ (href ,%phone-link)) ,%phone)
          " or " (a (@ (href ,(invitation-path ceremony-only? "/#reply")))
                  "reply again") "."))))))

(define* (message-page #:key static base-url title text (status-line #f)
                       ceremony-only?)
  (layout
   #:title title
   #:static static
   #:base-url base-url
   #:body
   `(main
     (section (@ (class "card reply thanks"))
      (div (@ (class "sheet"))
       ,(crest static)
       (h1 (@ (class "script")) ,title)
       (p (@ (class "kindly")) ,text)
       (p (@ (class "kindly"))
          (a (@ (href ,(invitation-path ceremony-only? "/")))
             "Back to the invitation")))))))

;;; The couple's guest list.

(define (date-string seconds)
  (strftime "%b %-d, %-I:%M %p" (localtime seconds)))

(define (normalized-name entry)
  (string-downcase
   (string-join (remove string-null?
                        (string-split (reply-name (entry-reply entry)) #\space))
                " ")))

(define (yes-no b) (if b "yes" "no"))

(define* (guests-page entries #:key static base-url csrf)
  (let* ((t (totals entries))
         (names (map normalized-name (remove entry-removed? entries)))
         (duplicate? (lambda (e)
                       (and (not (entry-removed? e))
                            (> (count (cut-string= (normalized-name e)) names) 1)))))
    (layout
     #:title "Guest list"
     #:static static
     #:base-url base-url
     #:class "admin"
     #:body
     `(main
       (h1 "Replies")
       (p (@ (class "totals"))
          (strong ,(assq-ref t 'wedding)) " at the wedding, "
          (strong ,(assq-ref t 'reception)) " at the reception. "
          ,(plural (assq-ref t 'replies) "reply" "replies")
          ,(format #f ", ~a not coming." (assq-ref t 'declined)))
       (p (a (@ (href "/guests.csv")) "Download as a spreadsheet (CSV)")
          " · Newest first. Removed replies don't count toward totals and "
          "aren't e-mailed.")
       ,(if (null? entries)
            '(p "No replies yet.")
            `(div (@ (class "table-wrap"))
               (table
                (thead
                 (tr (th "Name") (th "Wedding") (th "Reception") (th "Party")
                     (th "With") (th "Contact") (th "Note") (th "Received") (th "")))
                (tbody
                 ,@(map
                    (lambda (e)
                      (let ((r (entry-reply e)))
                        `(tr (@ (class ,(if (entry-removed? e) "removed" "")))
                           (td ,(reply-name r)
                               ,(and (duplicate? e)
                                     '(span (@ (class "flag")) " same name as another reply")))
                           (td ,(yes-no (reply-wedding? r)))
                           (td ,(reception-answer r))
                           (td ,(reply-party r))
                           (td (@ (class "pre")) ,(reply-others r))
                           (td ,(reply-contact r))
                           (td (@ (class "pre")) ,(reply-note r))
                           (td ,(date-string (entry-updated e))
                               ,(and (> (entry-version e) 1) " (changed)"))
                           (td
                            (form (@ (method "post")
                                     (action ,(if (entry-removed? e)
                                                  "/guests/restore"
                                                  "/guests/remove")))
                              (input (@ (type "hidden") (name "id")
                                        (value ,(entry-id e))))
                              (input (@ (type "hidden") (name "csrf")
                                        (value ,csrf)))
                              (button (@ (type "submit") (class "small"))
                                      ,(if (entry-removed? e) "Restore" "Remove")))))))
                    entries)))))))))

(define (plural n one many)
  (format #f "~a ~a" n (if (= n 1) one many)))

(define (cut-string= a) (lambda (b) (string=? a b)))

;;; CSV for spreadsheets.  Cells that a spreadsheet would treat as a
;;; formula get a leading apostrophe.

(define (csv-cell value)
  (let* ((str (cond ((string? value) value)
                    ((number? value) (number->string value))
                    (else "")))
         (str (if (and (not (string-null? str))
                       (memv (string-ref str 0) '(#\= #\+ #\- #\@ #\tab #\return)))
                  (string-append "'" str)
                  str)))
    (string-append "\""
                   (string-join (string-split str #\") "\"\"")
                   "\"")))

(define (guests-csv entries)
  (string-append
   "\uFEFF"                               ;so Excel reads UTF-8
   (string-join
    (map (lambda (row) (string-join (map csv-cell row) ","))
         (cons '("Name" "Wedding" "Reception" "Party" "With" "Contact" "Note"
                 "Received" "Changed" "Removed")
               (map (lambda (e)
                      (let ((r (entry-reply e)))
                        (list (reply-name r)
                              (yes-no (reply-wedding? r))
                              (reception-answer r)
                              (reply-party r)
                              (reply-others r)
                              (reply-contact r)
                              (reply-note r)
                              (strftime "%Y-%m-%d %H:%M" (localtime (entry-updated e)))
                              (if (> (entry-version e) 1) "yes" "no")
                              (if (entry-removed? e) "yes" "no"))))
                    entries)))
    "\r\n")
   "\r\n"))
