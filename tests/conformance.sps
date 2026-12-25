;; Runs the W3C XML Conformance Test Suite, given its xmlconf folder. Each
;; document is read from a bytevector and from a port that gives a few bytes
;; at a time, which must agree.
(import (chezscheme) (xml read))

(define root (car (command-line-arguments)))

(define catalogs
  '(("xmltest/xmltest.xml" "xmltest/")
    ("japanese/japanese.xml" "japanese/")
    ("sun/sun-valid.xml" "sun/")
    ("sun/sun-invalid.xml" "sun/")
    ("sun/sun-not-wf.xml" "sun/")
    ("sun/sun-error.xml" "sun/")
    ("oasis/oasis.xml" "oasis/")
    ("ibm/ibm_oasis_invalid.xml" "ibm/")
    ("ibm/ibm_oasis_not-wf.xml" "ibm/")
    ("ibm/ibm_oasis_valid.xml" "ibm/")
    ("ibm/xml-1.1/ibm_invalid.xml" "ibm/xml-1.1/")
    ("ibm/xml-1.1/ibm_not-wf.xml" "ibm/xml-1.1/")
    ("ibm/xml-1.1/ibm_valid.xml" "ibm/xml-1.1/")
    ("eduni/errata-2e/errata2e.xml" "eduni/errata-2e/")
    ("eduni/xml-1.1/xml11.xml" "eduni/xml-1.1/")
    ("eduni/namespaces/1.0/rmt-ns10.xml" "eduni/namespaces/1.0/")
    ("eduni/namespaces/1.1/rmt-ns11.xml" "eduni/namespaces/1.1/")
    ("eduni/errata-3e/errata3e.xml" "eduni/errata-3e/")
    ("eduni/errata-4e/errata4e.xml" "eduni/errata-4e/")
    ("eduni/namespaces/errata-1e/errata1e.xml" "eduni/namespaces/errata-1e/")
    ("eduni/misc/ht-bh.xml" "eduni/misc/")))

;; The tests this reader does not pass, each for a reason that follows from
;; what it is: it reads nothing outside the document, takes UTF-8 and UTF-16
;; only, and always applies namespaces.
(define skips
  (apply append
    (map (lambda (group) (map (lambda (id) (cons id (car group))) (cdr group)))
      (call-with-input-file "tests/conformance-skips.sexp" read))))

(define (file-bytes path)
  (call-with-port (open-file-input-port path)
    (lambda (port)
      (let ([b (get-bytevector-all port)])
        (if (eof-object? b) (bytevector) b)))))

(define (trickle-port bytes)
  (let ([at 0] [step 0])
    (make-custom-binary-input-port "trickle"
      (lambda (out start count)
        (set! step (mod (+ step 1) 7))
        (let ([n (min (+ step 1) count (- (bytevector-length bytes) at))])
          (bytevector-copy! bytes at out start n)
          (set! at (+ at n))
          n))
      #f #f #f)))

;; A catalog is a document or a fragment of one.
(define (read-catalog path)
  (let* ([text (utf8->string (file-bytes path))]
         [body (if (and (> (string-length text) 5) (string=? (substring text 0 5) "<?xml"))
                   (let loop ([i 5])
                     (if (char=? (string-ref text i) #\>)
                         (substring text (+ i 1) (string-length text))
                         (loop (+ i 1))))
                   text)])
    (xml-document-root (read-xml (string->utf8 (string-append "<catalog>" body "</catalog>"))))))

(define (tests-in element base)
  (let ([base (let ([own (find (lambda (a) (and (equal? (xml-attribute-prefix a) "xml")
                                                (string=? (xml-attribute-name a) "base")))
                           (xml-tag-attributes element))])
                (if own (string-append base (xml-attribute-value own)) base))])
    (if (string=? (xml-tag-name element) "TEST")
        (list (cons base element))
        (apply append
          (map (lambda (child) (if (xml-element? child) (tests-in child base) '()))
            (xml-element-children element))))))

;; James Clark's canonical XML, the form of the suite's expected outputs.
(define (canonical document)
  (let-values ([(port take) (open-string-output-port)])
    (define (escape s)
      (string-for-each
        (lambda (c)
          (put-string port
            (case c
              [(#\&) "&amp;"] [(#\<) "&lt;"] [(#\>) "&gt;"] [(#\") "&quot;"]
              [(#\tab) "&#9;"] [(#\newline) "&#10;"] [(#\return) "&#13;"]
              [else (string c)])))
        s))
    (define (qualified prefix name)
      (if prefix (string-append prefix ":" name) name))
    (define (node x)
      (cond
        [(string? x) (escape x)]
        [(xml-processing-instruction? x)
         (put-string port "<?")
         (put-string port (xml-processing-instruction-target x))
         (put-string port " ")
         (put-string port (xml-processing-instruction-data x))
         (put-string port "?>")]
        [(xml-element? x)
         (let ([name (qualified (xml-tag-prefix x) (xml-tag-name x))]
               [attributes
                (list-sort (lambda (a b) (string<? (car a) (car b)))
                  (append
                    (map (lambda (d)
                           (cons (if (car d) (string-append "xmlns:" (car d)) "xmlns")
                             (or (cdr d) "")))
                      (xml-tag-namespace-declarations x))
                    (map (lambda (a)
                           (cons (qualified (xml-attribute-prefix a) (xml-attribute-name a))
                             (xml-attribute-value a)))
                      (xml-tag-attributes x))))])
           (put-string port "<")
           (put-string port name)
           (for-each
             (lambda (a)
               (put-string port " ")
               (put-string port (car a))
               (put-string port "=\"")
               (escape (cdr a))
               (put-string port "\""))
             attributes)
           (put-string port ">")
           (for-each node (xml-element-children x))
           (put-string port "</")
           (put-string port name)
           (put-string port ">"))]
        [(xml-doctype? x) (for-each node (xml-doctype-processing-instructions x))]
        [else (void)]))
    (for-each node (xml-document-children document))
    (take)))

;; The second canonical form declares notations, which this reader does not
;; report.
(define (without-doctype s)
  (define (at? i t)
    (and (<= (+ i (string-length t)) (string-length s))
         (string=? (substring s i (+ i (string-length t))) t)))
  (define (find t from)
    (let loop ([i from])
      (cond [(>= i (string-length s)) #f] [(at? i t) i] [else (loop (+ i 1))])))
  (let ([open (find "<!DOCTYPE" 0)])
    (if open
        (string-append (substring s 0 open)
          (substring s (+ (find "]>\n" open) 3) (string-length s)))
        s)))

(define (expected-output path)
  (let* ([bytes (file-bytes path)]
         [s (utf8->string bytes)])
    (without-doctype
      (if (and (> (string-length s) 0) (char=? (string-ref s 0) #\xfeff))
          (substring s 1 (string-length s))
          s))))

;; (accepted canonical) or (refused message offset); any other condition is
;; a failure of the reader and escapes as (crashed message).
(define (outcome input)
  (guard (c [(xml-error? c) (list 'refused (condition-message c) (xml-error-offset c))]
            [#t (list 'crashed
                  (call-with-string-output-port (lambda (p) (display-condition c p))))])
    (list 'accepted (canonical (read-xml input)))))

(define (attribute test name)
  (xml-attribute-ref test name))

;; Why a test is outside what an XML 1.0 fifth edition processor with
;; namespaces does, or #f.
(define (out-of-scope test path)
  (let ([recommendation (or (attribute test "RECOMMENDATION") "")]
        [edition (attribute test "EDITION")])
    (cond
      [(or (member recommendation '("XML1.1" "NS1.1"))
           (equal? (attribute test "VERSION") "1.1"))
       "XML 1.1"]
      [(and edition (not (memv #\5 (string->list edition)))) "not the fifth edition"]
      [(equal? (attribute test "NAMESPACE") "no") "not namespace well-formed"]
      [else #f])))

(define counts (make-hashtable string-hash string=?))
(define (count! key) (hashtable-update! counts key (lambda (n) (+ n 1)) 0))

(define failures '())
(define skipped '())

(define (run base test)
  (let* ([id (attribute test "ID")]
         [type (attribute test "TYPE")]
         [path (string-append root "/" base (attribute test "URI"))]
         [scope (out-of-scope test path)])
    (cond
      [scope (count! (string-append "out of scope: " scope))]
      [else
       (let* ([bytes (file-bytes path)]
              [result (outcome bytes)]
              [trickled (outcome (trickle-port bytes))]
              [output (attribute test "OUTPUT")]
              [problem
               (cond
                 [(eq? (car result) 'crashed) (cadr result)]
                 [(not (equal? result trickled))
                  (format "a port gives ~s, a bytevector ~s" trickled result)]
                 [(string=? type "error") #f]
                 [(string=? type "not-wf")
                  (and (eq? (car result) 'accepted) "accepted a document that is not well-formed")]
                 [(eq? (car result) 'refused)
                  (format "refused a well-formed document at ~a: ~a" (caddr result) (cadr result))]
                 [(and output
                       (let ([expected (expected-output (string-append root "/" base output))])
                         (and (not (string=? expected (cadr result))) expected)))
                  => (lambda (expected)
                       (format "output ~s, expected ~s" (cadr result) expected))]
                 [else #f])])
         (cond
           [(assoc id skips)
            (if problem
                (set! skipped (cons id skipped))
                (set! failures (cons (cons id "passes, but is on the skip list") failures)))]
           [problem (set! failures (cons (cons id (string-append path ": " problem)) failures))]
           [else (count! (string-append "passed: " type))]))])))

(for-each
  (lambda (catalog)
    (for-each (lambda (entry) (run (car entry) (cdr entry)))
      (tests-in (read-catalog (string-append root "/" (car catalog))) (cadr catalog))))
  catalogs)

(vector-for-each
  (lambda (key) (printf "~a: ~a\n" key (hashtable-ref counts key 0)))
  (vector-sort string<? (hashtable-keys counts)))
(printf "skipped: ~a\n" (length skipped))
(for-each
  (lambda (skip)
    (unless (member (car skip) skipped)
      (set! failures (cons (cons (car skip) "is on the skip list, but did not run") failures))))
  skips)
(printf "failed: ~a\n" (length failures))
(for-each (lambda (f) (printf "  ~a ~a\n" (car f) (cdr f))) (reverse failures))
(exit (if (null? failures) 0 1))
