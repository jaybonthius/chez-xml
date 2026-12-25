#!chezscheme
(library (xml)
  (export
    make-xml-reader xml-reader? xml-next xml-read-element read-xml
    &xml xml-error? xml-error-offset
    xml-tag? xml-tag-namespace xml-tag-name xml-tag-prefix xml-tag-attributes
    xml-tag-namespace-declarations
    xml-element? xml-element-children
    xml-attribute? xml-attribute-namespace xml-attribute-name xml-attribute-prefix
    xml-attribute-value xml-attribute-ref
    xml-comment? xml-comment-data
    xml-processing-instruction? xml-processing-instruction-target
    xml-processing-instruction-data
    xml-doctype? xml-doctype-name xml-doctype-public-id xml-doctype-system-id
    xml-doctype-processing-instructions
    xml-document? xml-document-children xml-document-root)
  (import (chezscheme) (xml chars) (xml input) (xml map) (xml nodes) (xml scan) (xml dtd))

  (define xml-namespace
    (string->immutable-string "http://www.w3.org/XML/1998/namespace"))
  (define xmlns-namespace "http://www.w3.org/2000/xmlns/")

  ;; Framing
  ;;
  ;; A port gives the document in pieces, and the grammar reads a construct
  ;; from one buffer, so each construct is read in whole before it is parsed.
  ;; Only the delimiter that ends it is looked for here; a malformed one
  ;; still reaches the parser.

  (define (byte-at r k)
    (let ([i (fx+ (reader-pos r) k)])
      (if (fx< i (reader-end r))
          (bytevector-u8-ref (reader-buf r) i)
          -1)))

  (define (frame-tag! r)
    (let loop ([k 1] [quote 0])
      (let ([b (byte-at r k)])
        (cond
          [(fx= b -1)
           (when (can-more? r)
             (more! r)
             (loop k quote))]
          [(fx= b (char->integer #\<))]
          [(fx= b quote) (loop (fx+ k 1) 0)]
          [(fx> quote 0) (loop (fx+ k 1) quote)]
          [(fx= b (char->integer #\>))]
          [(or (fx= b (char->integer #\")) (fx= b (char->integer #\'))) (loop (fx+ k 1) b)]
          [else (loop (fx+ k 1) 0)]))))

  (define (frame-doctype! r)
    (define (here? k s)
      (let loop ([i 0])
        (or (fx= i (string-length s))
            (and (fx= (byte-at r (fx+ k i)) (char->integer (string-ref s i)))
                 (loop (fx+ i 1))))))
    ;; close is the delimiter of the literal, comment or processing
    ;; instruction that k is in.
    (let loop ([k 9] [close #f] [subset? #f])
      (cond
        [(and (fx>= (fx+ (reader-pos r) k 4) (reader-end r)) (can-more? r))
         (more! r)
         (loop k close subset?)]
        [(fx= (byte-at r k) -1)]
        [close
         (if (here? k close)
             (loop (fx+ k (string-length close)) #f subset?)
             (loop (fx+ k 1) close subset?))]
        [(and subset? (here? k "<!--")) (loop (fx+ k 4) "-->" subset?)]
        [(and subset? (here? k "<?")) (loop (fx+ k 2) "?>" subset?)]
        [(here? k "\"") (loop (fx+ k 1) "\"" subset?)]
        [(here? k "'") (loop (fx+ k 1) "'" subset?)]
        [(here? k "[") (loop (fx+ k 1) #f #t)]
        [(here? k "]") (loop (fx+ k 1) #f #f)]
        [(and (not subset?) (here? k ">"))]
        [else (loop (fx+ k 1) #f subset?)])))

  ;; At '<'.
  (define (frame-markup! r)
    (when (can-more? r)
      (ensure! r 9)
      (cond
        [(looking-at? r "<!--") (find-literal! r 4 "-->")]
        [(looking-at? r "<![CDATA[") (find-literal! r 9 "]]>")]
        [(looking-at? r "<!DOCTYPE") (frame-doctype! r)]
        [(looking-at? r "<?") (find-literal! r 2 "?>")]
        [else (frame-tag! r)])))

  ;; The XML declaration

  (define (read-equals! r)
    (skip-space! r)
    (expect! r "=")
    (skip-space! r))

  (define (version-number? s)
    (let ([n (string-length s)])
      (and (fx> n 2) (string=? (substring s 0 2) "1.")
           (let loop ([i 2])
             (or (fx= i n)
                 (and (char<=? #\0 (string-ref s i) #\9) (loop (fx+ i 1))))))))

  (define (encoding-name? s)
    (define (letter? c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z)))
    (let ([n (string-length s)])
      (and (fx> n 0) (letter? (string-ref s 0))
           (let loop ([i 1])
             (or (fx= i n)
                 (let ([c (string-ref s i)])
                   (and (or (letter? c) (char<=? #\0 c #\9) (memv c '(#\. #\_ #\-)))
                        (loop (fx+ i 1)))))))))

  (define (check-encoding r declared)
    (let* ([source (reader-source r)]
           [actual (source-encoding source)]
           [name (string-downcase declared)])
      (unless (if (eq? actual 'utf-8)
                  (string=? name "utf-8")
                  (or (string=? name (symbol->string actual))
                      (and (string=? name "utf-16") (source-bom? source))))
        (if (member name '("utf-8" "utf-16" "utf-16le" "utf-16be"))
            (fail r "the declared encoding is not the one the document is in" declared)
            (fail r "unsupported encoding: this reader takes UTF-8 and UTF-16" declared)))))

  ;; A value in the declaration holds no '<' or '>', so a quote left open ends
  ;; at one, without taking in the document.
  (define (read-declaration-value! r)
    (let ([quote (peek r)])
      (unless (or (fx= quote (char->integer #\")) (fx= quote (char->integer #\')))
        (fail r "a quoted string is expected here"))
      (let loop ([k 1])
        (let ([b (byte-at r k)])
          (cond
            [(fx= b quote)
             (let* ([start (fx+ (reader-pos r) 1)]
                    [end (fx+ (reader-pos r) k)]
                    [value (utf8-slice->string (reader-buf r) start end #f)])
               (reader-pos-set! r (fx+ end 1))
               value)]
            [(or (fx= b -1) (fx= b (char->integer #\<)) (fx= b (char->integer #\>)))
             (fail r "malformed XML declaration")]
            [else (loop (fx+ k 1))])))))

  (define (read-xml-declaration! r)
    (expect! r "<?xml")
    (require-space! r)
    (expect! r "version")
    (read-equals! r)
    (let ([version (read-declaration-value! r)])
      (unless (version-number? version)
        (fail r "unsupported XML version" version)))
    (let* ([spaced? (skip-space! r)]
           [encoding (and spaced? (looking-at? r "encoding")
                          (begin
                            (expect! r "encoding")
                            (read-equals! r)
                            (read-declaration-value! r)))]
           [spaced? (if encoding (skip-space! r) spaced?)])
      (cond
        [encoding
         (unless (encoding-name? encoding) (fail r "malformed encoding name" encoding))
         (check-encoding r encoding)]
        [else (check-undeclared-encoding r)])
      (when (and spaced? (looking-at? r "standalone"))
        (expect! r "standalone")
        (read-equals! r)
        (let ([value (read-declaration-value! r)])
          (cond
            [(string=? value "yes") (reader-standalone?-set! r #t)]
            [(string=? value "no")]
            [else (fail r "standalone must be yes or no" value)])
          (skip-space! r))))
    (expect! r "?>"))

  (define (check-undeclared-encoding r)
    (let ([source (reader-source r)])
      (unless (or (eq? (source-encoding source) 'utf-8) (source-bom? source))
        (fail r "a UTF-16 document with no byte order mark must declare UTF-16LE or UTF-16BE"))))

  (define (read-start! r)
    (ensure! r 6)
    (if (and (looking-at? r "<?xml") (space-byte? (byte-at r 5)))
        (begin
          (frame-markup! r)
          (read-xml-declaration! r))
        (check-undeclared-encoding r))
    (reader-phase-set! r 'prolog))

  ;; Tags

  (define-record-type open-element
    (sealed #t)
    (fields name tag env))

  ;; Sorting, not hashing: names chosen to collide must not make this
  ;; quadratic.
  (define (check-unique r items same? before? message describe)
    (define (duplicate item) (fail r message (describe item)))
    (when (and (pair? items) (pair? (cdr items)))
      (if (let short? ([l items] [n 0])
            (or (null? l) (and (fx< n 8) (short? (cdr l) (fx+ n 1)))))
          (let outer ([l items])
            (unless (null? l)
              (let inner ([m (cdr l)])
                (cond
                  [(null? m) (outer (cdr l))]
                  [(same? (car l) (car m)) (duplicate (car l))]
                  [else (inner (cdr m))]))))
          (let loop ([l (list-sort before? items)])
            (unless (null? (cdr l))
              (if (same? (car l) (cadr l))
                  (duplicate (car l))
                  (loop (cdr l))))))))

  ;; The attributes as written: a list of pairs of name and value.
  (define (read-attributes! r)
    (define (undeclared name)
      (fail r "a reference to an entity that is not declared in the DTD" (name-string name)))
    (let loop ([attributes '()])
      (let* ([spaced? (skip-space! r)]
             [b (peek r)])
        (cond
          [(fx= b (char->integer #\>))
           (reader-pos-set! r (fx+ (reader-pos r) 1))
           (values (reverse! attributes) #f)]
          [(fx= b (char->integer #\/))
           (reader-pos-set! r (fx+ (reader-pos r) 1))
           (expect! r ">")
           (values (reverse! attributes) #t)]
          [else
           (unless spaced? (fail r "white space is required here"))
           (let ([name (read-name! r)])
             (read-equals! r)
             (let ([value (read-att-value! r undeclared)])
               (loop (cons (cons name value) attributes))))]))))

  ;; Namespaces in XML 1.0 section 3: the namespace that declaring value for
  ;; prefix, #f for the default, binds; #f when it undeclares the default.
  (define (declaration r prefix value)
    (cond
      [(equal? prefix "xmlns") (fail r "the prefix xmlns cannot be declared")]
      [(equal? prefix "xml")
       (unless (string=? value xml-namespace)
         (fail r "the prefix xml has a fixed namespace"))]
      [(or (string=? value xml-namespace) (string=? value xmlns-namespace))
       (fail r "a reserved namespace cannot be bound" value)]
      [(and prefix (string=? value ""))
       (fail r "a prefix cannot be undeclared" prefix)])
    (and (not (string=? value "")) value))

  (define (namespace-of r env prefix)
    (or (map-ref env prefix)
        (fail r "undeclared namespace prefix" prefix)))

  ;; The pair of uri and its number. Equal namespace names share one pair, so
  ;; that telling them apart never reads them again, however long they are.
  (define (namespace r uri)
    (or (map-ref (reader-namespaces r) uri)
        (let ([entry (cons (string->immutable-string uri) (reader-namespace-count r))])
          (reader-namespace-count-set! r (fx+ (reader-namespace-count r) 1))
          (reader-namespaces-set! r (map-set (reader-namespaces r) uri entry))
          entry)))

  ;; The attributes with a prefix, as pairs of record and namespace number,
  ;; hold no two of the same expanded name.
  (define (check-expanded-names r prefixed)
    (define (name a) (xml-attribute-name (car a)))
    (check-unique r prefixed
      (lambda (a b) (and (fx= (cdr a) (cdr b)) (string=? (name a) (name b))))
      (lambda (a b)
        (or (fx< (cdr a) (cdr b))
            (and (fx= (cdr a) (cdr b)) (string<? (name a) (name b)))))
      "two attributes have the same namespace and name"
      name))

  ;; Splits the attributes into namespace declarations and the rest, and
  ;; resolves names in the scope the declarations make. Returns the tag and
  ;; that scope, a map from prefix, "" for the default, to namespace.
  (define (resolve r element attributes)
    (let split ([rest attributes] [declarations '()] [others '()] [env (reader-env r)])
      (if (pair? rest)
          (let* ([name (car (car rest))]
                 [value (cdr (car rest))]
                 [prefix (name-prefix name)]
                 [local (name-local name)])
            (unless local
              (fail r "not a qualified name" (name-string name)))
            (cond
              [(if prefix (string=? prefix "xmlns") (string=? local "xmlns"))
               (let* ([declared (and prefix local)]
                      [uri (declaration r declared value)]
                      [entry (and uri (namespace r uri))])
                 (split (cdr rest)
                   (cons (cons declared (and entry (car entry))) declarations)
                   others
                   (map-set env (or declared "") entry)))]
              [else (split (cdr rest) declarations (cons (car rest) others) env)]))
          (let ([prefix (name-prefix element)]
                [local (name-local element)])
            (unless local
              (fail r "not a qualified name" (name-string element)))
            (when (equal? prefix "xmlns")
              (fail r "an element cannot have the prefix xmlns"))
            (let ([entry (if prefix (namespace-of r env prefix) (map-ref env ""))])
              (let build ([others others] [out '()] [prefixed '()])
                (if (null? others)
                    (begin
                      (check-expanded-names r prefixed)
                      (values
                        (make-xml-tag (and entry (car entry)) local prefix out
                          (reverse! declarations))
                        env))
                    (let* ([name (car (car others))]
                           [prefix (name-prefix name)]
                           [entry (and prefix (namespace-of r env prefix))]
                           [attribute
                            (make-xml-attribute (and entry (car entry)) (name-local name) prefix
                              (cdr (car others)))])
                      (build (cdr others) (cons attribute out)
                        (if entry (cons (cons attribute (cdr entry)) prefixed) prefixed))))))))))

  (define (read-start-tag! r)
    (reader-pos-set! r (fx+ (reader-pos r) 1))
    (let ([name (read-name! r)])
      (let-values ([(written empty?) (read-attributes! r)])
        (check-unique r written
          (lambda (a b) (string=? (name-string (car a)) (name-string (car b))))
          (lambda (a b) (string<? (name-string (car a)) (name-string (car b))))
          "an attribute is given twice"
          (lambda (a) (name-string (car a))))
        (reader-elements-set! r (fx+ (reader-elements r) 1))
        (let-values ([(tag env)
                      (resolve r name (apply-declarations r (name-string name) written))])
          (reader-stack-set! r (cons (make-open-element name tag (reader-env r)) (reader-stack r)))
          (reader-env-set! r env)
          (reader-depth-set! r (fx+ (reader-depth r) 1))
          (reader-root?-set! r #t)
          (reader-phase-set! r 'content)
          (reader-pending-set! r empty?)
          (reader-last-set! r tag)
          (values 'start-element tag)))))

  (define (end-element! r)
    (let ([element (car (reader-stack r))])
      (reader-stack-set! r (cdr (reader-stack r)))
      (reader-env-set! r (open-element-env element))
      (reader-depth-set! r (fx- (reader-depth r) 1))
      (reader-pending-set! r #f)
      (when (fx= (reader-depth r) 0)
        (reader-phase-set! r 'epilog))
      (values 'end-element (open-element-tag element))))

  (define (read-end-tag! r)
    (let ([start (reader-pos r)])
      (reader-pos-set! r (fx+ start 2))
      (let* ([open (open-element-name (car (reader-stack r)))]
             [name (read-end-name! r open)])
        (skip-space! r)
        (expect! r ">")
        (when (and (pair? (reader-frames r)) (fx<= (reader-depth r) (frame-entity-depth r)))
          (at r start "an element ends in an entity it did not start in"))
        (unless (or (eq? name open) (string=? (name-string open) (name-string name)))
          (at r start "the end tag does not match the start tag" (name-string name)
            (name-string open))))
      (end-element! r)))

  ;; Events

  (define (read-comment-event! r)
    (values 'comment (make-xml-comment (read-comment! r))))

  (define (read-pi-event! r)
    (let-values ([(target data) (read-pi! r)])
      (values 'processing-instruction (make-xml-processing-instruction target data))))

  ;; Before and after the root element.
  (define (read-outside! r)
    (skip-space! r)
    (cond
      [(fx< (reader-pos r) (reader-end r))
       (unless (fx= (byte-at r 0) (char->integer #\<))
         (fail r "text is not allowed outside the root element"))
       (frame-markup! r)
       (cond
         [(looking-at? r "<!--") (read-comment-event! r)]
         [(looking-at? r "<?") (read-pi-event! r)]
         [(looking-at? r "<!DOCTYPE")
          (when (or (reader-doctype? r) (reader-root? r))
            (fail r "a document type declaration is not allowed here"))
          (reader-doctype?-set! r #t)
          (values 'doctype (read-doctype! r))]
         [else
          (let ([b (byte-at r 1)])
            (when (or (fx= b (char->integer #\!)) (fx= b (char->integer #\/)))
              (fail r "this markup is not allowed outside the root element")))
          (when (reader-root? r)
            (fail r "a document has one root element"))
          (read-start-tag! r)])]
      [(can-more? r)
       (more! r)
       (read-outside! r)]
      [(source-problem (reader-source r)) => (lambda (problem) (fail r problem))]
      [(not (reader-root? r)) (fail r "the document has no element")]
      [else
       (reader-phase-set! r 'done)
       (values 'end-document #!eof)]))

  (define (read-entity-reference! r)
    (let ([start (reader-pos r)])
      (let ([x (read-reference! r)])
        (if (char? x)
            (acc-char! r x)
            (let ([e (find-entity r x)]
                  [name (name-string x)])
              (cond
                [(not e) (at r start "a reference to an entity that is not declared in the DTD" name)]
                [(entity-unparsed? e) (at r start "a reference to an unparsed entity" name)]
                [(entity-external? e)
                 (at r start "a reference to an external entity, which is never read" name)]
                [else (push-entity! r e start)]))))))

  ;; Text and the references in it end at a '<', which is looked for once.
  (define (frame-text! r)
    (when (and (can-more? r) (fx>= (reader-pos r) (reader-framed r)))
      (let ([i (find-literal! r 0 "<")])
        (reader-framed-set! r (or i (reader-end r))))))

  ;; The bytes from pos up to the next '<' or '&', which are part of a text.
  ;; Returns the text when this is all of it, else adds them to the
  ;; accumulator and returns #f.
  (define (read-run! r)
    (let ([buf (reader-buf r)] [start (reader-pos r)] [end (reader-end r)])
      (let loop ([i start])
        (let ([b (if (fx< i end) (bytevector-u8-ref buf i) -1)])
          (cond
            [(or (fx= b (char->integer #\<)) (fx= b (char->integer #\&)) (fx= b -1))
             (reader-pos-set! r i)
             (if (and (fx= b (char->integer #\<)) (fx= (acc-length r) 0)
                      (fx< (fx+ i 1) end)
                      (not (fx= (bytevector-u8-ref buf (fx+ i 1)) (char->integer #\!))))
                 (utf8-slice->string buf start i (null? (reader-frames r)))
                 (begin (acc-slice! r start i) #f))]
            [(and (fx= b (char->integer #\>)) (fx>= (fx- i start) 2)
                  (fx= (bytevector-u8-ref buf (fx- i 1)) (char->integer #\]))
                  (fx= (bytevector-u8-ref buf (fx- i 2)) (char->integer #\])))
             (at r (fx- i 2) "']]>' is not allowed in text")]
            [else (loop (fx+ i 1))])))))

  (define (read-cdata! r)
    (let ([end (find-literal! r 9 "]]>")])
      (unless end
        (reader-pos-set! r (reader-end r))
        (peek r))
      (acc-slice! r (fx+ (reader-pos r) 9) end)
      (reader-pos-set! r (fx+ end 3))))

  ;; Inside the root element. Text, references and CDATA sections that
  ;; follow each other are one text event.
  (define (read-inside! r)
    (cond
      [(fx= (reader-pos r) (reader-end r))
       (cond
         [(pair? (reader-frames r))
          (unless (fx= (reader-depth r) (frame-entity-depth r))
            (fail r "an element does not end in the entity it starts in"))
          (pop-entity! r)
          (read-inside! r)]
         [(can-more? r)
          (more! r)
          (read-inside! r)]
         [else (peek r)])]
      [else
       (let ([b (byte-at r 0)])
         (cond
           [(fx= b (char->integer #\<))
            (frame-markup! r)
            (let* ([next (byte-at r 1)]
                   [bang? (fx= next (char->integer #\!))])
              (cond
                [(and bang? (looking-at? r "<![CDATA["))
                 (read-cdata! r)
                 (read-inside! r)]
                [(fx> (acc-length r) 0) (values 'text (acc-take! r))]
                [(fx= next (char->integer #\/)) (read-end-tag! r)]
                [(fx= next (char->integer #\?)) (read-pi-event! r)]
                [(not bang?) (read-start-tag! r)]
                [(looking-at? r "<!--") (read-comment-event! r)]
                [else (fail r "this markup is not allowed in an element")]))]
           [(fx= b (char->integer #\&))
            (frame-text! r)
            (read-entity-reference! r)
            (read-inside! r)]
           [else
            (frame-text! r)
            (let ([text (read-run! r)])
              (if text
                  (values 'text text)
                  (read-inside! r)))]))]))

  (define (next! r)
    (reader-last-set! r #f)
    (cond
      [(reader-pending r) (end-element! r)]
      [else
       (case (reader-phase r)
         [(content) (read-inside! r)]
         [(prolog epilog) (read-outside! r)]
         [(start) (read-start! r) (read-outside! r)]
         [else (values 'end-document #!eof)])]))

  ;; The public interface

  (define (open-reader who input)
    (unless (or (bytevector? input)
                (and (port? input) (input-port? input) (binary-port? input)))
      (assertion-violationf who "~s is not a bytevector or a binary input port" input))
    (let-values ([(source start) (open-source input)])
      (unless source
        (raise (condition (make-xml-error 0) (make-who-condition who)
                 (make-message-condition start) (make-irritants-condition '()))))
      (let ([xml (cons xml-namespace 0)])
        (make-reader who source start (map-set #f "xml" xml) (map-set #f xml-namespace xml)))))

  ;; A reader that raised is left between two states, so it refuses to go
  ;; on: it raises the same condition again.
  (define (enter! r who)
    (when (reader-busy? r)
      (cond
        [(reader-failure r) => raise]
        [else (assertion-violationf who "the reader was left by an earlier error")]))
    (reader-busy?-set! r #t)
    (reader-who-set! r who))

  (define (leave! r)
    (reader-busy?-set! r #f))

  (define (make-xml-reader input)
    (open-reader 'make-xml-reader input))

  (define (xml-reader? x)
    (reader? x))

  (define (xml-next r)
    (unless (reader? r)
      (assertion-violationf 'xml-next "~s is not an XML reader" r))
    (enter! r 'xml-next)
    (let-values ([(event value) (next! r)])
      (leave! r)
      (values event value)))

  ;; The element of tag, whose start has just been read, with its content.
  (define (build-element r tag)
    (let loop ([children '()])
      (let-values ([(event value) (next! r)])
        (case event
          [(start-element) (loop (cons (build-element r value) children))]
          [(end-element)
           (make-xml-element (xml-tag-namespace tag) (xml-tag-name tag) (xml-tag-prefix tag)
             (xml-tag-attributes tag) (xml-tag-namespace-declarations tag) (reverse! children))]
          [else (loop (cons value children))]))))

  (define (xml-read-element r)
    (unless (reader? r)
      (assertion-violationf 'xml-read-element "~s is not an XML reader" r))
    (enter! r 'xml-read-element)
    (let ([tag (reader-last r)])
      (unless tag
        (leave! r)
        (assertion-violationf 'xml-read-element "the reader is not just after a start tag"))
      (let ([element (build-element r tag)])
        (leave! r)
        element)))

  (define (read-xml input)
    (let ([r (open-reader 'read-xml input)])
      (let loop ([children '()])
        (let-values ([(event value) (next! r)])
          (case event
            [(end-document) (make-xml-document (reverse! children))]
            [(start-element) (loop (cons (build-element r value) children))]
            [else (loop (cons value children))]))))))
