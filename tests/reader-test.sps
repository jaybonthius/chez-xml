(import (chezscheme) (test) (xml read))

(define (bytes . parts)
  (let-values ([(port take) (open-bytevector-output-port)])
    (for-each
      (lambda (part)
        (put-bytevector port
          (cond
            [(string? part) (string->utf8 part)]
            [(bytevector? part) part]
            [else (bytevector part)])))
      parts)
    (take)))

(define (utf16 order string)
  (string->utf16 string (if (eq? order 'big) (endianness big) (endianness little))))

(define bom-be (bytevector #xfe #xff))
(define bom-le (bytevector #xff #xfe))
(define bom-8 (bytevector #xef #xbb #xbf))

;; A port that gives at most step bytes at a time.
(define (trickle-port input step)
  (let ([at 0])
    (make-custom-binary-input-port "trickle"
      (lambda (out start count)
        (let ([n (min step count (- (bytevector-length input) at))])
          (bytevector-copy! input at out start n)
          (set! at (+ at n))
          n))
      #f #f #f)))

(define (qualified prefix name)
  (if prefix (string-append prefix ":" name) name))

(define (tag-data t)
  (list (qualified (xml-tag-prefix t) (xml-tag-name t))
    (xml-tag-namespace t)
    (map (lambda (a)
           (list (qualified (xml-attribute-prefix a) (xml-attribute-name a))
             (xml-attribute-namespace a) (xml-attribute-value a)))
      (xml-tag-attributes t))
    (xml-tag-namespace-declarations t)))

(define (simplify x)
  (cond
    [(string? x) x]
    [(xml-element? x)
     (cons (qualified (xml-tag-prefix x) (xml-tag-name x))
       (append (map (lambda (a)
                      (list (qualified (xml-attribute-prefix a) (xml-attribute-name a))
                        (xml-attribute-value a)))
                 (xml-tag-attributes x))
         (map simplify (xml-element-children x))))]
    [(xml-comment? x) (list 'comment (xml-comment-data x))]
    [(xml-processing-instruction? x)
     (list 'pi (xml-processing-instruction-target x) (xml-processing-instruction-data x))]
    [(xml-doctype? x)
     (list* 'doctype (xml-doctype-name x) (xml-doctype-public-id x) (xml-doctype-system-id x)
       (map simplify (xml-doctype-processing-instructions x)))]))

(define (read-datum input)
  (map simplify (xml-document-children (read-xml (if (string? input) (bytes input) input)))))

(define (root-datum input)
  (simplify (xml-document-root (read-xml (if (string? input) (bytes input) input)))))

(define (events input)
  (let ([r (make-xml-reader (if (string? input) (bytes input) input))])
    (let loop ([out '()])
      (let-values ([(event value) (xml-next r)])
        (case event
          [(end-document) (reverse out)]
          [(start-element) (loop (cons (list 'start (xml-tag-name value)) out))]
          [(end-element) (loop (cons (list 'end (xml-tag-name value)) out))]
          [(text) (loop (cons value out))]
          [else (loop (cons (simplify value) out))])))))

;; (offset message) of the condition reading input raises.
(define (refusal input)
  (guard (c [(xml-error? c) (list (xml-error-offset c) (condition-message c))])
    (read-xml (if (string? input) (bytes input) input))
    'accepted))

(define (refused? input)
  (pair? (refusal input)))

(define (offset-of input)
  (let ([r (refusal input)])
    (if (pair? r) (car r) r)))

(define (dtd subset body)
  (string-append "<!DOCTYPE a [" subset "]>" body))

(test "input is a bytevector or a binary input port"
  (check-equal? '(("a" "x")) (read-datum "<a>x</a>"))
  (check-equal? '(("a" "x")) (read-datum (open-bytevector-input-port (bytes "<a>x</a>"))))
  (check-raises assertion-violation? (read-xml "<a/>"))
  (check-raises assertion-violation? (read-xml (open-string-input-port "<a/>")))
  (check-raises assertion-violation? (make-xml-reader 1)))

(test "a port gives what the bytevector does, however it splits the input"
  (let ([inputs
         (list
           (bytes "<?xml version='1.0'?>\r\n<!DOCTYPE a [<!-- ]> --><?p ]>?><!ENTITY e \"<b q='>'>]</b>\">]>"
             "<a xmlns:p='urn:p' p:x='1>2' y=\"&e2;\">t&#65;&amp;<![CDATA[]]]]>u&e;\r\n<!-- c --><?q d?></a >\n")
           (bytes "<a k='v'>héllo 𐀀 wörld<b/>tail</a>")
           (bytes bom-le (utf16 'little "<?xml version='1.0' encoding='UTF-16'?><a>𐀀é</a>"))
           (bytes "<a><b></a>")
           (bytes "<a>&nope;</a>")
           (bytes "<a b='1' ")
           (bytes "<a>\xff;</a>")
           (bytes "<?xml version='1.0?><a/>")
           (bytes "<!DOCTYPE a [<!ENTITY e 'x>]><a/>"))])
    (for-each
      (lambda (input)
        (define (outcome source)
          (guard (c [(xml-error? c) (list 'refused (xml-error-offset c) (condition-message c))])
            (read-datum source)))
        (let ([whole (outcome input)])
          (for-each
            (lambda (step)
              (check-equal? whole (outcome (trickle-port input step))))
            '(1 2 3 5 8 13 64))))
      inputs)))

(test "a construct longer than the reader's buffer"
  (let* ([long (make-string 300000 #\x)]
         [input (bytes "<a k='" long "'><!--" long "--><![CDATA[" long "]]>" long "<b/></a>")]
         [root (xml-document-root (read-xml (open-bytevector-input-port input)))])
    (check-equal? long (xml-attribute-ref root "k"))
    (check-equal? long (xml-comment-data (car (xml-element-children root))))
    (check-equal? (string-append long long) (cadr (xml-element-children root)))))

;; Encodings (4.3.3 and appendix F)

(test "UTF-8 with and without a byte order mark"
  (check-equal? '(("a" "é€𐀀")) (read-datum "<a>é€𐀀</a>"))
  (check-equal? '(("a")) (read-datum (bytes bom-8 "<a/>")))
  (check-equal? '(("a")) (read-datum (bytes bom-8 "<?xml version='1.0' encoding='utf-8'?><a/>")))
  (check-equal? '(("a")) (read-datum "<?xml version='1.0' encoding='Utf-8'?><a/>")))

(test "UTF-16 in either byte order"
  (for-each
    (lambda (order mark name)
      (check-equal? '(("a" "é€𐀀")) (read-datum (bytes mark (utf16 order "<a>é€𐀀</a>"))))
      (for-each
        (lambda (declared)
          (check-equal? '(("a"))
            (read-datum
              (bytes mark
                (utf16 order
                  (string-append "<?xml version='1.0' encoding='" declared "'?><a/>"))))))
        (list "UTF-16" "utf-16" name))
      ;; Without a mark only the name that says the byte order will do.
      (check-equal? '(("a"))
        (read-datum (utf16 order (string-append "<?xml version='1.0' encoding='" name "'?><a/>"))))
      (check (refused? (utf16 order "<?xml version='1.0' encoding='UTF-16'?><a/>")))
      (check (refused? (utf16 order "<?xml version='1.0'?><a/>")))
      (check (refused? (utf16 order "<?pi?><a/>")))
      (check (refused? (bytes mark (utf16 order "<?xml version='1.0' encoding='UTF-8'?><a/>")))))
    (list 'big 'little)
    (list bom-be bom-le)
    (list "UTF-16BE" "UTF-16LE")))

(test "an encoding other than UTF-8 and UTF-16 is refused by name"
  (for-each
    (lambda (name)
      (let ([c (guard (c [(xml-error? c) c])
                 (read-xml (bytes "<?xml version='1.0' encoding='" name "'?><a>x</a>")))])
        (check-equal? "unsupported encoding: this reader takes UTF-8 and UTF-16"
          (condition-message c))
        (check-equal? (list name) (condition-irritants c))))
    '("ISO-8859-1" "US-ASCII" "windows-1252" "Shift_JIS" "UTF-32"))
  (check-equal? "the declared encoding is not the one the document is in"
    (cadr (refusal "<?xml version='1.0' encoding='UTF-16'?><a/>")))
  (check (refused? (bytevector 0 0 #xfe #xff 0 0 0 #x3c)))
  (check (refused? (bytevector #xff #xfe 0 0 #x3c 0 0 0)))
  (check (refused? (bytevector #x4c #x6f #xa7 #x94))))

(test "bytes that are not the encoding's, and characters XML forbids, are refused"
  (for-each
    (lambda (bad)
      (check-equal? 3 (offset-of (bytes "<a>" (apply bytevector bad) "</a>"))))
    '((#x80) (#xc0 #xaf) (#xc1 #x81) (#xe0 #x80 #xaf) (#xed #xa0 #x80) (#xf0 #x80 #x80 #xaf)
      (#xf4 #x90 #x80 #x80) (#xf5 #x80 #x80 #x80) (#xff) (#x00) (#x01) (#x0b) (#x1f)
      (#xef #xbf #xbe) (#xef #xbf #xbf)))
  (check-equal? '(("a" "\x7f;\x85;\x9f;\xfffd;")) (read-datum "<a>\x7f;\x85;\x9f;\xfffd;</a>"))
  (check-equal? "the document ends inside a character"
    (cadr (refusal (bytes "<a>" #xc3))))
  ;; A lone surrogate, a surrogate pair cut short, an odd last byte.
  (check-equal? 8 (offset-of (bytes bom-le (utf16 'little "<a>") #x00 #xdc (utf16 'little "</a>"))))
  (check-equal? 8 (offset-of (bytes bom-le (utf16 'little "<a>") #x00 #xd8 (utf16 'little "</a>"))))
  (check (refused? (bytes bom-be (utf16 'big "<a/>") 0)))
  (check (refused? (bytes bom-be (utf16 'big "<a>") 0 0 (utf16 'big "</a>")))))

(test "the first error in the document is the one reported"
  (check-equal? 4 (offset-of (bytes "<a><1/>" #xff "</a>")))
  (check-equal? 3 (offset-of (bytes "<a>" #xff "<1/></a>"))))

(test "offsets count bytes of the input"
  (check-equal? 11 (offset-of "<a>éé€<1/></a>"))
  (check-equal? (+ 3 5) (offset-of (bytes bom-8 "<a>\n<1/></a>")))
  (check-equal? (+ 2 (* 2 7)) (offset-of (bytes bom-le (utf16 'little "<a>𐀀é<1/></a>"))))
  (check-equal? (* 2 45) (offset-of (utf16 'big "<?xml version='1.0' encoding='UTF-16BE'?><a><1/></a>"))))

(test "an error in an entity's replacement text is at the reference"
  (check-equal? (string-length (dtd "<!ENTITY e '<b>'>" "<a>"))
    (offset-of (dtd "<!ENTITY e '<b>'>" "<a>&e;</a>")))
  (check-equal? (string-length (dtd "<!ENTITY e '&f;'><!ENTITY f '<'>" "<a k='"))
    (offset-of (dtd "<!ENTITY e '&f;'><!ENTITY f '<'>" "<a k='&e;'/>"))))

;; Line ends (2.11) and attribute values (3.3.3)

(test "carriage returns in the document become line feeds"
  (check-equal? '((comment "\nx\n") (pi "p" "y\n\n") ("a" "\n1\n2\n3\n\n"))
    (read-datum "<!--\r\nx\r--><?p y\r\n\r?><a>\r\n1\r2<![CDATA[\r\n3\r\r]]></a>")))

(test "a character reference keeps a carriage return"
  (check-equal? '("a" "\r\n") (root-datum "<a>&#13;&#10;</a>"))
  (check-equal? '("a" "\r") (root-datum (dtd "<!ENTITY e '&#13;'>" "<a>&e;</a>")))
  (check-equal? '("a" "x\ny") (root-datum (dtd "<!ENTITY e 'x\r\ny'>" "<a>&e;</a>"))))

(test "white space in an attribute value becomes spaces"
  (check-equal? '("a" ("k" "1 2 3 4 5")) (root-datum "<a k='1\t2\n3\r4\r\n5'/>"))
  (check-equal? '("a" ("k" "\t\n\r")) (root-datum "<a k='&#9;&#10;&#13;'/>"))
  ;; From replacement text each white space character becomes a space, a
  ;; carriage return and line feed two.
  (check-equal? '("a" ("k" "x  y"))
    (root-datum (dtd "<!ENTITY e '&#13;&#10;'>" "<a k='x&e;y'/>")))
  (check-equal? '("a" ("k" "\"'")) (root-datum (dtd "<!ENTITY e '\"&#39;'>" "<a k=\"&e;\"/>"))))

(test "a value of a type other than CDATA loses extra spaces"
  (for-each
    (lambda (type)
      (check-equal? '("a" ("k" "x y"))
        (root-datum (dtd (string-append "<!ATTLIST a k " type " #IMPLIED>") "<a k='  x \n  y  '/>"))))
    '("ID" "IDREF" "IDREFS" "ENTITY" "ENTITIES" "NMTOKEN" "NMTOKENS" "NOTATION (n)" "(x|y)"))
  (check-equal? '("a" ("k" "  x   y  "))
    (root-datum (dtd "<!ATTLIST a k CDATA #IMPLIED>" "<a k='  x \n y  '/>")))
  ;; Only spaces go: a tab from a character reference stays.
  (check-equal? '("a" ("k" "\tx"))
    (root-datum (dtd "<!ATTLIST a k NMTOKEN #IMPLIED>" "<a k=' &#9;x '/>"))))

(test "attribute defaults are added and normalized by type"
  (check-equal? '("a" ("z" "given") ("k" "p q") ("c" " d ") ("f" "v"))
    (root-datum
      (dtd (string-append "<!ENTITY e ' q '><!ATTLIST a k NMTOKENS ' p &e; ' c CDATA ' d '"
             " z CDATA 'unused' f CDATA #FIXED 'v' r CDATA #REQUIRED i CDATA #IMPLIED>")
        "<a z='given'/>")))
  (check-equal? '("a" ("k" "first"))
    (root-datum (dtd "<!ATTLIST a k CDATA 'first'><!ATTLIST a k CDATA 'second'>" "<a/>")))
  (check-equal? '("a" ("b" ("k" "1")) ("b" ("k" "2")) ("b" ("k" "1")))
    (root-datum (dtd "<!ATTLIST b k CDATA '1'>" "<a><b/><b k='2'/><b></b></a>"))))

(test "names, namespace names and defaults, which elements share, are immutable"
  (let* ([root (xml-document-root
                 (read-xml (bytes (dtd "<!ATTLIST b k CDATA 'v'>" "<a xmlns='u'><b/><b/></a>"))))]
         [b (car (xml-element-children root))]
         [default (car (xml-tag-attributes b))])
    ;; string-set! raises on these only where Chez keeps its safety checks.
    (for-each
      (lambda (s) (check (immutable-string? s)))
      (list (xml-tag-name b) (xml-tag-namespace b) (xml-attribute-name default)
        (xml-attribute-value default)))))

(test "defaults declare namespaces"
  (let ([root (xml-document-root
                (read-xml (bytes (dtd "<!ATTLIST a xmlns CDATA 'urn:d' xmlns:p CDATA #FIXED 'urn:p'>"
                                   "<a p:k='1'><p:b/></a>"))))])
    (check-equal? "urn:d" (xml-tag-namespace root))
    (check-equal? "1" (xml-attribute-ref root "urn:p" "k"))
    (check-equal? "urn:p" (xml-tag-namespace (car (xml-element-children root))))))

;; Text, CDATA, comments and processing instructions

(test "text, references and CDATA sections are one text"
  (check-equal? '((start "a") "x<&>A<]]>&amp;y" (end "a"))
    (events "<a>x&lt;&amp;&gt;&#x41;<![CDATA[<]]]]><![CDATA[>&amp;]]>y</a>"))
  (check-equal? '((start "a") (end "a")) (events "<a><![CDATA[]]></a>"))
  (check-equal? '((start "a") "x" (comment "c") "y" (pi "p" "") "z" (end "a"))
    (events "<a>x<!--c-->y<?p?>z</a>"))
  (check-equal? '((start "a") "]]>]]" (end "a")) (events "<a>]]&gt;]<![CDATA[]]]></a>"))
  (check (refused? "<a>]]></a>"))
  (check (refused? "<a>x]]>y</a>"))
  (check-equal? '("a" "]]") (root-datum "<a>]]</a>")))

(test "comments"
  (check-equal? '((comment " - ") (comment "") ("a")) (read-datum "<!-- - --><!----><a/>"))
  (check (refused? "<a><!-- -- --></a>"))
  (check (refused? "<a><!-- ---></a>"))
  (check (refused? "<a><!--></a>"))
  (check (refused? "<a/><!--")))

(test "processing instructions"
  (check-equal? '((pi "p" "a ?&gt; b &e;") ("a")) (read-datum "<?p a ?&gt; b &e;?><a/>")))

(test "a processing instruction's data ends at the first ?>"
  (check-equal? '((pi "xml-stylesheet" "href='s'") (pi "p" "? ") ("a"))
    (read-datum "<?xml-stylesheet href='s'?><?p ? ?><a/>"))
  (check (refused? "<?p<a/>"))
  (check (refused? "<a><?xml version='1.0'?></a>"))
  (check (refused? "<a/><?XmL?>"))
  (check (refused? "<?p:q?><a/>")))

(test "the XML declaration"
  (check-equal? '(("a")) (read-datum "<?xml version='1.0'?><a/>"))
  (check-equal? '(("a")) (read-datum "<?xml version=\"1.9\" encoding='UTF-8' standalone='no' ?><a/>"))
  (check-equal? '(("a")) (read-datum "<?xml  version = '1.0'  standalone = 'yes'?><a/>"))
  (for-each
    (lambda (bad) (check (refused? bad)))
    '(" <?xml version='1.0'?><a/>" "<?xml?><a/>" "<?xml encoding='UTF-8'?><a/>"
      "<?xml version='2.0'?><a/>" "<?xml version='1.'?><a/>" "<?xml version='1.0'encoding='UTF-8'?><a/>"
      "<?xml version='1.0' standalone='yes' encoding='UTF-8'?><a/>"
      "<?xml version='1.0' standalone='maybe'?><a/>" "<?xml version='1.0' encoding='-x'?><a/>"
      "<?xml version='1.0\"?><a/>" "<?xml version='1.0'><a/>" "<?XML version='1.0'?><a/>")))

(test "a document is one element with only comments, processing instructions and space around it"
  (check-equal? '(("a")) (read-datum " \r\n<a/> \t\n"))
  (for-each
    (lambda (bad) (check (refused? bad)))
    '("" " " "<!--c-->" "<a/><b/>" "x<a/>" "<a/>x" "&#32;<a/>" "<![CDATA[]]><a/>" "</a>" "<a>"
      "<a></b>" "<a></a></a>" "<a><b></a></b>" "<a/><!DOCTYPE a>" "<!DOCTYPE a><!DOCTYPE a><a/>"
      "<a><!DOCTYPE a></a>" "<" "<a" "<a/" "< a/>" "<a></ a>" "<1/>" "<-a/>" "<a><!x></a>")))

(test "names are those of the fifth edition"
  (check-equal? '(("é.-·9_")) (read-datum "<é.-·9_/>"))
  (check-equal? '(("\x10000;")) (read-datum "<\x10000;/>"))
  (check (refused? "<·a/>"))
  (check (refused? "<a×/>")))

(test "start and end tags"
  (check-equal? '("a" ("x" "1") ("y" "2")) (root-datum "<a x = '1'\n y=\"2\" ></a >"))
  (for-each
    (lambda (bad) (check (refused? bad)))
    '("<a x='1'y='2'/>" "<a x/>" "<a x=1/>" "<a x='<'/>" "<a x='&'/>" "<a x='1' x='2'/>"
      "<a></a x='1'>" "<a x='1' / >")))

;; References and entities (4)

(test "character references"
  (check-equal? '("a" "A\x10ffff;\t") (root-datum "<a>&#65;&#x10FFFF;&#x0009;</a>"))
  (for-each
    (lambda (bad) (check (refused? (string-append "<a>" bad "</a>"))))
    '("&#0;" "&#8;" "&#xD800;" "&#xFFFE;" "&#x110000;" "&#99999999999999999999;" "&#;" "&#x;"
      "&#X41;" "&#65" "&#-1;")))

(test "internal entities hold text and whole elements"
  (check-equal? '((start "a") "x1" (start "b") "2" (end "b") "3y" (end "a"))
    (cdr (events (dtd "<!ENTITY e '1<b>&f;</b>3'><!ENTITY f '2'>" "<a>x&e;y</a>"))))
  (check-equal? '("a" "<") (root-datum (dtd "<!ENTITY e '&#38;#60;'>" "<a>&e;</a>")))
  (check-equal? '("a" ("b")) (root-datum (dtd "<!ENTITY e '&#60;b/>'>" "<a>&e;</a>")))
  (check-equal? '("a" "1") (root-datum (dtd "<!ENTITY e '1'><!ENTITY e '2'>" "<a>&e;</a>")))
  (check-equal? '("a" "<&>'\"")
    (root-datum (dtd "<!ENTITY lt 'no'><!ENTITY amp 'no'>" "<a>&lt;&amp;&gt;&apos;&quot;</a>"))))

(test "entities that are not well formed"
  (for-each
    (lambda (subset body) (check (refused? (dtd subset body))))
    '("" "<!ENTITY e '<b>'>" "<!ENTITY e '</a>'>" "<!ENTITY e '&e;'>"
      "<!ENTITY e '&f;'><!ENTITY f '&e;'>" "<!ENTITY e '<'>" "<!ENTITY e '&#38;'>"
      "<!ENTITY e SYSTEM 'e.xml'>" "<!ENTITY e SYSTEM 'e' NDATA n>" "<!ENTITY % p '1'>"
      "<!ENTITY e '&nope'>" "<!ENTITY e '%p;'>" "<!ENTITY e:f 'x'>" "<!ENTITY e 'x'>")
    '("<a>&nope;</a>" "<a>&e;</b></a>" "<a>&e;" "<a>&e;</a>"
      "<a>&e;</a>" "<a>&e;</a>" "<a>&e;</a>"
      "<a>&e;</a>" "<a>&e;</a>" "<a>&p;</a>"
      "<a/>" "<a/>" "<a/>" "<a k='&nope;'/>"))
  (check (refused? (dtd "<!ENTITY e SYSTEM 'e'>" "<a k='&e;'/>")))
  (check (refused? (dtd "<!ENTITY e '&#60;'>" "<a k='&e;'/>")))
  (check (refused? (dtd "<!ATTLIST a k CDATA '&e;'><!ENTITY e 'x'>" "<a/>"))))

(test "nothing outside the document is read"
  (check-equal? '((doctype "a" "-//x//y z//EN" "http://invalid.invalid/a.dtd") ("a"))
    (read-datum "<!DOCTYPE a PUBLIC ' -//x//y\r\n  z//EN ' 'http://invalid.invalid/a.dtd'><a/>"))
  (check-equal? '((doctype "a" #f "/etc/passwd") ("a"))
    (read-datum "<!DOCTYPE a SYSTEM '/etc/passwd'><a/>"))
  ;; An entity that only the external DTD can declare is refused, not dropped.
  (check (refused? "<!DOCTYPE a SYSTEM 'a.dtd'><a>&nbsp;</a>"))
  (check (refused? "<!DOCTYPE a SYSTEM 'a.dtd'><a k='&nbsp;'/>")))

(test "the message tells an unread declaration from a missing one"
  (define (message text)
    (let ([r (refusal text)])
      (if (pair? r) (cadr r) r)))
  (define unread "a reference to an entity whose declaration was not read")
  (define undeclared "a reference to an entity that is not declared in the DTD")
  (define after-unread "<!ENTITY % p SYSTEM 'p'>%p;<!ENTITY f 'late'>")
  (check-equal? unread (message (dtd after-unread "<a>&f;</a>")))
  (check-equal? unread (message (dtd after-unread "<a k='&f;'/>")))
  (check-equal? unread (message (dtd "%nowhere;<!ENTITY f 'late'>" "<a>&f;</a>")))
  (check-equal? unread (message "<!DOCTYPE a PUBLIC 'x' 'a.dtd'><a>&nbsp;</a>"))
  (check-equal? unread (message "<!DOCTYPE a SYSTEM 'a.dtd'><a k='&nbsp;'/>"))
  (check-equal? undeclared (message "<a>&nbsp;</a>"))
  (check-equal? undeclared (message (dtd "<!ENTITY % p ''>%p;" "<a>&nbsp;</a>")))
  ;; A standalone document may not leave a declaration outside.
  (check-equal? undeclared
    (message "<?xml version='1.0' standalone='yes'?><!DOCTYPE a SYSTEM 'a.dtd'><a>&nbsp;</a>"))
  (check-equal? "a default value refers to an entity whose declaration was not read"
    (message "<!DOCTYPE a SYSTEM 'a.dtd' [<!ATTLIST a k CDATA '&e;'>]><a/>"))
  (check-equal? "a default value refers to an entity that is not declared before it"
    (message (dtd "<!ENTITY % p ''>%p;<!ATTLIST a k CDATA '&e;'><!ENTITY e 'x'>" "<a/>"))))

(test "parameter entities of the internal subset are read"
  (check-equal? '("a" "x")
    (root-datum (dtd "<!ENTITY % p \"<!ENTITY e 'x'>\"> %p;" "<a>&e;</a>")))
  (check-equal? '("a" ("k" "v"))
    (root-datum
      (dtd "<!ENTITY % p \"<![INCLUDE[<!ATTLIST a k CDATA 'v'>]]><![IGNORE[<![x]]> <]]>\"> %p;" "<a/>")))
  (check (refused? (dtd "<!ENTITY % p \"<!ENTITY e \"> %p; 'x'>" "<a/>")))
  (check (refused? (dtd "<!ENTITY % p '&#37;p;'> %p;" "<a/>")))
  (check (refused? (dtd "<![INCLUDE[]]>" "<a/>")))
  (check (refused? (dtd "<!ENTITY % p ''><!ELEMENT a %p;>" "<a/>"))))

(test "declarations after a parameter entity that is not read are not used"
  (define subset
    "<!ENTITY e 'early'><!ENTITY % p SYSTEM 'p'> %p; <!ENTITY f 'late'><!ATTLIST a k CDATA 'v'>")
  (check-equal? '("a" "early") (root-datum (dtd subset "<a>&e;</a>")))
  (check (refused? (dtd subset "<a>&f;</a>")))
  (check-equal? '("a" ("k" "v") "late")
    (root-datum
      (string-append "<?xml version='1.0' standalone='yes'?>" (dtd subset "<a>&f;</a>")))))

(test "a standalone document cannot rely on an entity from a parameter entity"
  (define subset "<!ENTITY % p \"<!ENTITY e 'x'>\"> %p;")
  (check-equal? '("a" "x") (root-datum (dtd subset "<a>&e;</a>")))
  (check (refused? (string-append "<?xml version='1.0' standalone='yes'?>" (dtd subset "<a>&e;</a>")))))

(test "the DTD is checked"
  (check-equal? '("a" ("x" "1"))
    (root-datum
      (dtd (string-append
             "<!ELEMENT a (b, (c | d)*, e?)+><!ELEMENT b EMPTY><!ELEMENT c ANY>"
             "<!ELEMENT d (#PCDATA)><!ELEMENT e (#PCDATA|a|b)*><!ELEMENT f (#PCDATA)*>"
             "<!NOTATION n SYSTEM 's'><!NOTATION m PUBLIC 'p'><!NOTATION o PUBLIC 'p' 's'>"
             "<!ATTLIST a x (1|2) '1' y NOTATION (n|m) #IMPLIED><!ATTLIST a><!-- c -->")
        "<a/>")))
  (for-each
    (lambda (bad) (check (refused? (dtd bad "<a/>"))))
    '("<!ELEMENT a>" "<!ELEMENT a (b|c,d)>" "<!ELEMENT a (#PCDATA|b)>" "<!ELEMENT a ()>"
      "<!ELEMENT a (b)??>" "<!ELEMENT a (#PCDATA)+>" "<!ATTLIST a k>" "<!ATTLIST a k CDATA>"
      "<!ATTLIST a k FOO #IMPLIED>" "<!ATTLIST a k CDATA #FIXED>" "<!ATTLIST a k CDATA'v'>"
      "<!ENTITY e>" "<!ENTITY %e 'x'>" "<!ENTITY e PUBLIC 'p'>" "<!NOTATION n>"
      "<!ENTITY e PUBLIC '{' 's'>" "<!WRONG>" "text" "<a/>" "<!ELEMENT a:b:c ANY>")))

(test "a processing instruction in the DTD is kept with the doctype"
  (check-equal? '((doctype "a" #f #f (pi "p" "1") (pi "q" "")) ("a"))
    (read-datum (dtd "<?p 1?><!-- no --><?q?>" "<a/>"))))

;; Namespaces

(define (tags input)
  (let ([r (make-xml-reader (bytes input))])
    (let loop ([out '()])
      (let-values ([(event value) (xml-next r)])
        (case event
          [(end-document) (reverse out)]
          [(start-element) (loop (cons (tag-data value) out))]
          [else (loop out)])))))

(test "names are resolved in the namespaces in scope"
  (check-equal?
    '(("a" "urn:d" (("k" #f "1") ("p:k" "urn:p" "2")) ((#f . "urn:d") ("p" . "urn:p")))
      ("p:b" "urn:p" () ())
      ("b" "urn:inner" () ((#f . "urn:inner") ("p" . "urn:q")))
      ("p:c" "urn:q" () ())
      ("c" #f () ((#f . #f)))
      ("p:d" "urn:p" () ()))
    (tags (string-append "<a xmlns='urn:d' k='1' p:k='2' xmlns:p='urn:p'><p:b/>"
            "<b xmlns='urn:inner' xmlns:p='urn:q'><p:c/></b><c xmlns=''/><p:d/></a>")))
  (check-equal? '(("a" #f (("xml:lang" "http://www.w3.org/XML/1998/namespace" "en")) ()))
    (tags "<a xml:lang='en'/>"))
  (check-equal? '(("xml:a" "http://www.w3.org/XML/1998/namespace" ()
                   (("xml" . "http://www.w3.org/XML/1998/namespace"))))
    (tags "<xml:a xmlns:xml='http://www.w3.org/XML/1998/namespace'/>")))

(test "namespace errors"
  (for-each
    (lambda (bad) (check (refused? bad)))
    '("<p:a/>" "<a p:k='1'/>" "<a xmlns:p=''/>" "<xmlns:a/>" "<a xmlns:xmlns='urn:x'/>"
      "<a xmlns:xml='urn:x'/>" "<a xmlns:p='http://www.w3.org/XML/1998/namespace'/>"
      "<a xmlns='http://www.w3.org/XML/1998/namespace'/>"
      "<a xmlns:p='http://www.w3.org/2000/xmlns/'/>" "<a xmlns='http://www.w3.org/2000/xmlns/'/>"
      "<a:b:c/>" "<:a/>" "<a:/>" "<a:1/>" "<a b:c:d='1'/>"
      "<a xmlns:p='u' xmlns:q='u' p:k='1' q:k='2'/>" "<a xmlns:p='u' xmlns:p='v'/>"
      "<a xmlns:p='u'><b xmlns:q='v'/><q:c/></a>" "<!DOCTYPE a [<!ENTITY a:b 'x'>]><a/>"
      "<?a:b c?><a/>"))
  (check (not (refused? "<a xmlns='u' xmlns:p='u' k='1' p:k='2'/>"))))

(test "many attributes are checked for duplicates as few are"
  (let ([many (apply string-append
                (map (lambda (i) (format " a~a='1' p:a~a='1'" i i)) (iota 20)))])
    (check (not (refused? (string-append "<a xmlns:p='u' xmlns:q='v'" many "/>"))))
    (check (refused? (string-append "<a xmlns:p='u'" many " a7='2'/>")))
    (check (refused? (string-append "<a xmlns:p='u' xmlns:q='u'" many " q:a7='2'/>")))))

;; The pull reader and the tree

(test "events"
  (check-equal?
    '((pi "p" "") (doctype "a" #f #f) (comment "c") (start "a") (start "b") (end "b") "t" (end "a")
      (comment "d"))
    (events "<?xml version='1.0'?><?p?><!DOCTYPE a> <!--c--> <a><b/>t</a> <!--d--> "))
  (let ([r (make-xml-reader (bytes "<a><b/></a>"))])
    (define (next) (let-values ([(event value) (xml-next r)]) (cons event value)))
    (let* ([a (next)] [b (next)] [b-end (next)] [a-end (next)])
      (check (eq? (cdr a) (cdr a-end)))
      (check (eq? (cdr b) (cdr b-end)))
      (check-equal? (cons 'end-document (eof-object)) (next))
      (check-equal? (cons 'end-document (eof-object)) (next)))))

(test "xml-read-element reads the element just started"
  (let ([r (make-xml-reader (bytes "<a><b k='1'>x<c/></b><b/>y</a>"))])
    (define (next) (let-values ([(event value) (xml-next r)]) event))
    (check-raises assertion-violation? (xml-read-element r))
    (check-equal? 'start-element (next))
    (check-equal? 'start-element (next))
    (let ([b (xml-read-element r)])
      (check-equal? '("b" ("k" "1") "x" ("c")) (simplify b))
      (check-equal? "1" (xml-attribute-ref b "k")))
    (check-raises assertion-violation? (xml-read-element r))
    (check-equal? 'start-element (next))
    (check-equal? '("b") (simplify (xml-read-element r)))
    (check-equal? 'text (next))
    (check-equal? 'end-element (next))
    (check-equal? 'end-document (next))))

(test "a reader that raised raises again"
  (let ([r (make-xml-reader (bytes "<a></b>"))])
    (xml-next r)
    (let* ([first (guard (c [#t c]) (xml-next r))]
           [second (guard (c [#t c]) (xml-next r))])
      (check (xml-error? first))
      (check (eq? first second))
      (check-equal? 'xml-next (condition-who first))
      (check (error? first)))))

(test "the condition names the procedure"
  (define (who thunk) (guard (c [(xml-error? c) (condition-who c)]) (thunk)))
  (check-equal? 'read-xml (who (lambda () (read-xml (bytes "<a>")))))
  (check-equal? 'make-xml-reader (who (lambda () (make-xml-reader (bytevector #x4c #x6f #xa7 #x94))))))

(test "the tree"
  (let ([document (read-xml (bytes "<!--c--><a xmlns='u' k='v'><b/></a><?p?>"))])
    (check (xml-document? document))
    (check-equal? 3 (length (xml-document-children document)))
    (let ([root (xml-document-root document)])
      (check (xml-element? root))
      (check (xml-tag? root))
      (check-equal? "v" (xml-attribute-ref root "k"))
      (check-equal? "v" (xml-attribute-ref root #f "k"))
      (check (not (xml-attribute-ref root "u" "k")))
      (check (not (xml-attribute-ref root "xmlns")))))
  (check-raises assertion-violation? (xml-document-root 1))
  (check-raises assertion-violation? (xml-attribute-ref 1 "k"))
  (check-raises assertion-violation? (xml-next 1)))
