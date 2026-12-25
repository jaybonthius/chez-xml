;; Writes what the reader gives for each case file named in the list file, in
;; the form tests/differential.py compares with Expat's.
(import (chezscheme) (xml read))

(define (field port s)
  (put-char port #\tab)
  (if s
      (string-for-each
        (lambda (c)
          (if (and (char<=? #\space c #\~) (not (char=? c #\\)))
              (put-char port c)
              (begin
                (put-char port #\\)
                (put-string port (number->string (char->integer c) 16))
                (put-char port #\;))))
        s)
      (put-char port #\-)))

(define (line port kind . fields)
  (put-string port kind)
  (for-each (lambda (s) (field port s)) fields)
  (newline port))

(define (name-line port kind tag)
  (line port kind (xml-tag-namespace tag) (xml-tag-name tag) (xml-tag-prefix tag)))

(define (events input port)
  (let ([r (make-xml-reader input)])
    (let loop ()
      (let-values ([(event value) (xml-next r)])
        (case event
          [(start-element)
           (for-each (lambda (d) (line port "N" (car d) (cdr d)))
             (xml-tag-namespace-declarations value))
           (name-line port "S" value)
           (for-each
             (lambda (a)
               (line port "A" (xml-attribute-namespace a) (xml-attribute-name a)
                 (xml-attribute-prefix a) (xml-attribute-value a)))
             (xml-tag-attributes value))]
          [(end-element) (name-line port "E" value)]
          [(text) (line port "T" value)]
          [(comment) (line port "C" (xml-comment-data value))]
          [(processing-instruction)
           (line port "P" (xml-processing-instruction-target value)
             (xml-processing-instruction-data value))]
          [(doctype)
           (line port "D" (xml-doctype-name value) (xml-doctype-system-id value)
             (xml-doctype-public-id value))
           (for-each
             (lambda (pi)
               (line port "P" (xml-processing-instruction-target pi)
                 (xml-processing-instruction-data pi)))
             (xml-doctype-processing-instructions value))])
        (unless (eq? event 'end-document) (loop))))))

(define (file-bytes path)
  (call-with-port (open-file-input-port path)
    (lambda (port)
      (let ([b (get-bytevector-all port)])
        (if (eof-object? b) (bytevector) b)))))

(for-each
  (lambda (path)
    (call-with-output-file (string-append path ".events")
      (lambda (port)
        (guard (c [(xml-error? c)
                   (line port "ERR" (number->string (xml-error-offset c)) (condition-message c))])
          (events (file-bytes path) port)))
      'replace))
  (call-with-input-file (car (command-line-arguments))
    (lambda (port)
      (let loop ([paths '()])
        (let ([path (get-line port)])
          (if (eof-object? path) (reverse paths) (loop (cons path paths))))))))
