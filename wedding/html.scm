;;; (wedding html) -- SXML to HTML5.
;;;
;;; Guile's (sxml simple) writes XML, which HTML5 parsers misread
;;; (<textarea/>, <script/>).  This writes HTML5: void elements have no
;;; end tag, every other element gets one, and all text and attribute
;;; values are escaped.  There is no way to emit unescaped markup, so
;;; guest input can never become HTML.
;;;
;;;   (p (@ (class "x") (hidden #t)) "text" ...)
;;;   attribute value #t = boolean attribute, #f = left out.
;;;   #f, '() and *unspecified* nodes are skipped (handy with `and').

(define-module (wedding html)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-11)
  #:export (html->string))

(define %void-elements
  '(area base br col embed hr img input link meta source track wbr))

(define (write-escaped str port)
  (string-for-each
   (lambda (c)
     (case c
       ((#\&) (display "&amp;" port))
       ((#\<) (display "&lt;" port))
       ((#\>) (display "&gt;" port))
       ((#\") (display "&quot;" port))
       ((#\') (display "&#39;" port))
       (else (write-char c port))))
   str))

(define (->text x)
  (cond ((string? x) x)
        ((number? x) (number->string x))
        ((symbol? x) (symbol->string x))
        (else (error "not text:" x))))

(define (write-attributes attributes port)
  (for-each
   (match-lambda
     ((name #f) #t)
     ((name #t) (format port " ~a" name))
     ((name value)
      (format port " ~a=\"" name)
      (write-escaped (->text value) port)
      (display "\"" port)))
   attributes))

(define (write-node node port)
  (match node
    ((? string?) (write-escaped node port))
    ((? number?) (display node port))
    ((or #f () (? unspecified?)) #t)
    (((? symbol? tag) . rest)
     (let-values (((attributes children)
                   (match rest
                     ((('@ attributes ...) children ...)
                      (values attributes children))
                     (_ (values '() rest)))))
       (format port "<~a" tag)
       (write-attributes attributes port)
       (display ">" port)
       (unless (memq tag %void-elements)
         (for-each (lambda (child) (write-node child port)) children)
         (format port "</~a>" tag))))
    ((nodes ...)                          ;a list of sibling nodes
     (for-each (lambda (child) (write-node child port)) nodes))))

(define (html->string document)
  (call-with-output-string
    (lambda (port)
      (display "<!doctype html>\n" port)
      (write-node document port))))
