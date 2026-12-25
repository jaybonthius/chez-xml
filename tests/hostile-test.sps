(import (chezscheme) (test) (xml read))

(define (repeat n s)
  (call-with-string-output-port
    (lambda (port) (do ([k 0 (fx+ k 1)]) ((fx= k n)) (put-string port s)))))

(define (numbered n f)
  (call-with-string-output-port
    (lambda (port) (do ([k 0 (fx+ k 1)]) ((fx= k n)) (put-string port (f k))))))

;; CPU time outside the collector, whose share grows with the heap and would
;; hide whether the reader's own work is linear; the fastest of three runs.
(define (best-seconds thunk)
  (define (seconds time) (+ (time-second time) (/ (time-nanosecond time) 1e9)))
  (let loop ([k 0] [best #f])
    (if (fx= k 3)
        best
        (begin
          (collect (collect-maximum-generation))
          (let ([before (statistics)])
            (thunk)
            (let* ([used (sstats-difference (statistics) before)]
                   [t (- (seconds (sstats-cpu used)) (seconds (sstats-gc-cpu used)))])
              (loop (fx+ k 1) (if best (min best t) t))))))))

(define (trickle-port input step)
  (let ([at 0])
    (make-custom-binary-input-port "trickle"
      (lambda (out start count)
        (let ([n (min step count (- (bytevector-length input) at))])
          (bytevector-copy! input at out start n)
          (set! at (+ at n))
          n))
      #f #f #f)))

(define (read-or-refuse input)
  (guard (c [(xml-error? c) c]) (read-xml input)))

;; Input eight times as large takes less than three times eight times as
;; long, from a bytevector and from a port: time linear in the size passes
;; with room for noise, while quadratic time takes about 64 times as long.
(define (check-linear name make-input n)
  (define (measure source)
    (let* ([small (string->utf8 (make-input n))]
           [large (string->utf8 (make-input (* 8 n)))]
           [small-seconds (best-seconds (lambda () (read-or-refuse (source small))))]
           [large-seconds (best-seconds (lambda () (read-or-refuse (source large))))]
           [ratio (/ large-seconds (max small-seconds 1e-4))])
      (unless (< ratio 24)
        (printf "~a: ~a bytes in ~,4f s, ~a bytes in ~,4f s\n"
          name (bytevector-length small) small-seconds (bytevector-length large) large-seconds))
      (check (< ratio 24))))
  (measure (lambda (bytes) bytes))
  (measure open-bytevector-input-port)
  ;; A port that gives a little at a time makes the reader frame each
  ;; construct in many steps.
  (measure (lambda (bytes) (trickle-port bytes 97))))

(define (accepted name text)
  (let ([result (read-or-refuse (string->utf8 text))])
    (unless (xml-document? result)
      (printf "~a: ~a\n" name (condition-message result)))
    (check (xml-document? result))))

(define (message text)
  (let ([result (read-or-refuse (string->utf8 text))])
    (if (xml-document? result) 'accepted (condition-message result))))

(define too-much "entity expansion or attribute defaults add too much text")

(test "deep nesting"
  (let ([deep (lambda (n) (string-append (repeat n "<a>") (repeat n "</a>")))])
    (accepted "nesting" (deep 1000000))
    (check-linear "nesting" deep 20000)
    (check-linear "nesting, left open" (lambda (n) (repeat n "<a>")) 20000)
    (check-linear "nesting with a namespace at every level"
      (lambda (n) (numbered n (lambda (k) (format "<p~a:a xmlns:p~a='u'>" k k)))) 3000)
    (check-linear "prefixed names under deep nesting"
      (lambda (n)
        (string-append "<a xmlns:p='u'>" (repeat n "<b xmlns='v'>") (repeat n "<p:c/>")
          (repeat n "</b>") "</a>"))
      3000)))

(define (document-of attributes) (string-append "<a" attributes "/>"))

;; Chez's string-hash reads the first and last five characters of a string
;; longer than 16 and then every (length / 16)th from the sixth: for 40
;; characters, the odd indexes. These names differ only at even indexes
;; between 6 and 34.
(define (colliding-name k)
  (let ([name (make-string 40 #\a)])
    (let loop ([k k] [index 6])
      (unless (fx= k 0)
        (string-set! name index (integer->char (+ (char->integer #\a) (mod k 26))))
        (loop (div k 26) (fx+ index 2))))
    name))

(test "many attributes on one element"
  (check-linear "attributes"
    (lambda (n) (document-of (numbered n (lambda (k) (format " a~a='v'" k))))) 4000)
  (check-linear "colliding names"
    (lambda (n) (document-of (numbered n (lambda (k) (format " ~a='v'" (colliding-name k))))))
    4000)
  (check-linear "colliding element names"
    (lambda (n)
      (string-append "<a>" (numbered n (lambda (k) (format "<~a/>" (colliding-name k)))) "</a>"))
    4000)
  (check-linear "one attribute repeated"
    (lambda (n) (document-of (repeat n " a='v'"))) 4000)
  (check-linear "namespace declarations"
    (lambda (n) (document-of (numbered n (lambda (k) (format " xmlns:p~a='u'" k))))) 4000)
  (check-linear "attributes with many prefixes for one name"
    (lambda (n)
      (document-of
        (string-append (numbered n (lambda (k) (format " xmlns:p~a='urn:~a~a'" k (repeat 40 "x") k)))
          (numbered n (lambda (k) (format " p~a:a='v'" k))))))
    2000))

(test "long runs in each construct"
  (for-each
    (lambda (name make)
      (check-linear name make 40000))
    '("references" "CDATA sections" "comments in text" "']' in text" "'>' in text" "'-' in a comment"
      "'?' in a processing instruction" "']' in CDATA" "quotes in a tag" "']' in the DTD"
      "line ends" "an attribute value of references")
    (list
      (lambda (n) (string-append "<a>" (repeat n "&amp;x") "</a>"))
      (lambda (n) (string-append "<a>" (repeat n "<![CDATA[x]]>") "</a>"))
      (lambda (n) (string-append "<a>" (repeat n "x<!---->") "</a>"))
      (lambda (n) (string-append "<a>" (repeat n "] ]") "</a>"))
      (lambda (n) (string-append "<a>" (repeat n ">>>>") "</a>"))
      (lambda (n) (string-append "<a><!--" (repeat n " - - ") "--></a>"))
      (lambda (n) (string-append "<a><?p " (repeat n "? > ") "?></a>"))
      (lambda (n) (string-append "<a><![CDATA[" (repeat n "]] >") "]]></a>"))
      (lambda (n) (string-append "<a b=\"" (repeat n "'>") "\"/>"))
      (lambda (n) (string-append "<!DOCTYPE a [<!--" (repeat n "]>") "-->]><a/>"))
      (lambda (n) (string-append "<a>" (repeat n "x\r\n") "</a>"))
      (lambda (n) (string-append "<a b='" (repeat n "&#9;\t") "'/>")))))

(test "large DTDs"
  (check-linear "entity declarations"
    (lambda (n)
      (string-append "<!DOCTYPE a ["
        (numbered n (lambda (k) (format "<!ENTITY e~a 'x'>" k))) "]><a>&e1;</a>"))
    4000)
  (check-linear "a chain of entities"
    (lambda (n)
      (string-append "<!DOCTYPE a ["
        (numbered n (lambda (k) (format "<!ENTITY e~a '&e~a;'>" k (+ k 1))))
        (format "<!ENTITY e~a 'x'>" n) "]><a>&e0;</a>"))
    4000)
  (check-linear "attribute declarations, all specified"
    (lambda (n)
      (string-append "<!DOCTYPE a [<!ATTLIST a"
        (numbered n (lambda (k) (format " x~a CDATA 'd'" k))) ">]><a"
        (numbered n (lambda (k) (format " x~a='v'" k))) "/>"))
    2000)
  (check-linear "parameter entity references"
    (lambda (n)
      (string-append "<!DOCTYPE a [<!ENTITY % p '<!---->'>" (repeat n "%p;") "]><a/>"))
    4000)
  (check-linear "a deep content model"
    (lambda (n) (string-append "<!DOCTYPE a [<!ELEMENT a " (repeat n "(") "b" (repeat n ")") ">]><a/>"))
    20000))

(define (bomb levels reference)
  (string-append "<!DOCTYPE a [<!ENTITY e0 'lololololol'>"
    (numbered levels
      (lambda (k)
        (format "<!ENTITY e~a '~a'>" (+ k 1) (repeat 10 (format "&e~a;" k)))))
    "]>" (reference (format "&e~a;" levels))))

(test "expansion attacks are refused"
  (check-equal? too-much (message (bomb 9 (lambda (r) (string-append "<a>" r "</a>")))))
  (check-equal? too-much (message (bomb 9 (lambda (r) (string-append "<a k='" r "'/>")))))
  (check-equal? too-much
    (message
      (string-append "<!DOCTYPE a [<!ENTITY e '" (repeat 100000 "x") "'>]><a>"
        (repeat 100000 "&e;") "</a>")))
  (check-equal? too-much
    (message
      (string-append "<!DOCTYPE a [<!ENTITY e0 ''>"
        (numbered 9 (lambda (k)
                      (format "<!ENTITY e~a '~a'>" (+ k 1) (repeat 10 (format "&e~a;" k)))))
        "]><a>&e9;</a>")))
  ;; Parameter entities.
  (check-equal? too-much
    (message
      (string-append "<!DOCTYPE a [<!ENTITY % p0 '<!--" (repeat 1000 "x") "-->'>"
        (numbered 6 (lambda (k)
                      (format "<!ENTITY % p~a '~a'>" (+ k 1) (repeat 10 (format "&#37;p~a;" k)))))
        "%p6;]><a/>")))
  ;; Attribute defaults multiply declarations by elements.
  (check-equal? too-much
    (message
      (string-append "<!DOCTYPE a [<!ATTLIST b"
        (numbered 2000 (lambda (k) (format " x~a CDATA 'd'" k))) ">]><a>" (repeat 2000 "<b/>")
        "</a>")))
  (check-equal? too-much
    (message
      (string-append "<!DOCTYPE a [<!ATTLIST b x CDATA '" (repeat 100000 "d") "'>]><a>"
        (repeat 2000 "<b/>") "</a>"))))

(test "expansion within the bound is read"
  (accepted "many references"
    (string-append "<!DOCTYPE a [<!ENTITY e 'abcdefgh'>]><a>" (repeat 100000 "&e;") "</a>"))
  (accepted "one large entity, used a few times"
    (string-append "<!DOCTYPE a [<!ENTITY e '" (repeat 100000 "x") "'>]><a>" (repeat 20 "&e;")
      "</a>")))

(define sample
  (string->utf8
    (string-append
      "<?xml version='1.0' encoding='UTF-8'?>\r\n"
      "<!DOCTYPE a PUBLIC 'p' 's' [<!ELEMENT a (b|c)*><!ENTITY % q \"<!ENTITY d 'D'>\">%q;"
      "<!ENTITY e '<b k=\"&d;\">é&#38;#60;</b>'><!ATTLIST a n NMTOKENS ' x  y '><?pi in?>]>\n"
      "<!-- c --><a xmlns='u' xmlns:p='v' p:x=\"1&lt;2\">t<![CDATA[<&]]>&e;<?p d?><p:c/>"
      "\r\n𐀀€</a >\n<?end?>")))

(define (outcome input)
  (guard (c [(xml-error? c) (xml-error-offset c)])
    (read-xml input)
    'accepted))

(test "every prefix of a document but two is refused at an offset within it"
  (define size (bytevector-length sample))
  (define accepted
    (let loop ([n 0] [accepted '()])
      (if (= n size)
          (reverse accepted)
          (let ([prefix (make-bytevector n)])
            (bytevector-copy! sample 0 prefix 0 n)
            (let ([whole (outcome prefix)])
              (check (or (eq? whole 'accepted) (<= 0 whole n)))
              (check-equal? whole (outcome (trickle-port prefix 3)))
              (loop (+ n 1) (if (eq? whole 'accepted) (cons n accepted) accepted)))))))
  (check-equal? 'accepted (outcome sample))
  ;; Before and after the line feed that precedes the last processing
  ;; instruction, the document is whole.
  (check-equal? (list (- size 8) (- size 7)) accepted))

;; Any bytes give a document or the one condition, the same from a port.
(define (simplify x)
  (cond
    [(string? x) x]
    [(xml-element? x)
     (list (xml-tag-name x) (xml-tag-namespace x)
       (map xml-attribute-value (xml-tag-attributes x))
       (map simplify (xml-element-children x)))]
    [(xml-comment? x) (xml-comment-data x)]
    [(xml-processing-instruction? x) (xml-processing-instruction-data x)]
    [(xml-doctype? x) (xml-doctype-name x)]))

(define (result input)
  (guard (c [(xml-error? c) (list (xml-error-offset c) (condition-message c))])
    (map simplify (xml-document-children (read-xml input)))))

(define pieces
  (map string->utf8
    '("<" ">" "&" ";" "'" "\"" "=" " " "/" "!" "?" "-" "[" "]" "%" "#" "(" ")" "|" ":" "x" "&e;" "&d;"
      "<!--" "-->" "<![CDATA[" "]]>" "<!ENTITY " "<!DOCTYPE " "%q;" "<?" "?>" "</" "/>" "xmlns"
      "xmlns:p=''" "&#0;" "\r" "\n" "é")))

(define (mutate bytes)
  (let* ([n (bytevector-length bytes)]
         [at (random n)]
         [drop (min (random 4) (- n at))]
         [insert (case (random 3)
                   [(0) (list-ref pieces (random (length pieces)))]
                   [(1) (bytevector (random 256))]
                   [else (bytevector)])])
    (let-values ([(port take) (open-bytevector-output-port)])
      (put-bytevector port bytes 0 at)
      (put-bytevector port insert)
      (put-bytevector port bytes (+ at drop) (- n at drop))
      (take))))

(test "mutated documents give a tree or the condition, the same from a port"
  (random-seed 1)
  (do ([k 0 (+ k 1)])
      ((= k 20000))
    (let ([input (do ([m (+ 1 (random 3)) (- m 1)]
                      [b sample (mutate b)])
                     ((= m 0) b))])
      (let ([whole (result input)]
            [trickled (result (trickle-port input (+ 1 (random 9))))])
        (unless (equal? whole trickled)
          (printf "differ on ~s\n" (utf8->string input)))
        (check-equal? whole trickled)))))

(test "random bytes, and random UTF-16, give the condition"
  (random-seed 2)
  (do ([k 0 (+ k 1)])
      ((= k 5000))
    (let ([b (make-bytevector (random 40))])
      (do ([i 0 (+ i 1)]) ((= i (bytevector-length b)))
        (bytevector-u8-set! b i (random 256)))
      (for-each
        (lambda (start)
          (let-values ([(port take) (open-bytevector-output-port)])
            (put-bytevector port start)
            (put-bytevector port b)
            (let ([input (take)])
              (check-equal? (result input) (result (trickle-port input 1))))))
        (list (bytevector) (bytevector #xff #xfe) (bytevector #xfe #xff 0 60 0 97 0 62)
          (string->utf8 "<a>") (string->utf8 "<!DOCTYPE a ["))))))

(define (memory-per-byte input)
  (collect (collect-maximum-generation))
  (let* ([before (bytes-allocated)]
         [tree (read-xml input)])
    (collect (collect-maximum-generation))
    (let ([after (bytes-allocated)])
      (keep-live tree)
      (/ (- after before) (bytevector-length input)))))

(test "a tree takes memory in proportion to the document"
  (for-each
    (lambda (text)
      (check (< (memory-per-byte (string->utf8 text)) 64)))
    (list
      (string-append "<a>" (repeat 100000 "<b/>") "</a>")
      (string-append "<a>" (repeat 100000 "<b k=''/>x") "</a>")
      (string-append (repeat 100000 "<a>") (repeat 100000 "</a>"))
      (string-append "<a>" (repeat 1000000 "x") "</a>"))))

(define (long-uris n)
  (string-append "<a xmlns:p='" (repeat n "u") "1' xmlns:q='" (repeat n "u") "2'>"
    (repeat (quotient n 8) "<b p:k='' q:k=''/>") "</a>"))

(define (entity-chain n)
  (string-append "<!DOCTYPE a ["
    (numbered n (lambda (k) (format "<!ENTITY e~a '&e~a;'>" k (+ k 1))))
    (format "<!ENTITY e~a ''>" n) "]><a><!--" (repeat (* 100 n) "x") "-->" (repeat 50 "&e0;")
    "</a>"))

(test "a name resolved many times costs no more for a long namespace name"
  (check-linear "long namespace names" long-uris 20000))

(test "a deep chain of entities used past the allowance"
  (check-linear "entity chain" entity-chain 2000))
