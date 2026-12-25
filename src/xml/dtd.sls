#!chezscheme
;; The document type declaration, read as a processor that does not validate
;; and never fetches anything must read it: the whole internal subset is
;; checked, and its entity and attribute-list declarations are kept.
(library (xml dtd)
  (export read-doctype! apply-declarations read-qname!)
  (import (chezscheme) (xml chars) (xml map) (xml nodes) (xml scan))

  (define-record-type attribute-definition
    (sealed #t)
    (fields name cdata?
      ;; The default as a string, #f for none, or unusable when it needs an
      ;; entity that was not read.
      default
      ;; The number of the last element that specified the attribute.
      (mutable seen)))

  (define-record-type attribute-list
    (sealed #t)
    (fields (mutable definitions) (mutable defaults-reversed) (mutable defaults))
    (protocol (lambda (new) (lambda () (new #f '() #f)))))

  (define (read-qname! r)
    (let ([name (read-name! r)])
      (unless (name-local name)
        (fail r "not a qualified name" (name-string name)))
      name))

  (define (byte? r c)
    (fx= (peek r) (char->integer c)))

  (define (accept! r c)
    (and (byte? r c)
         (begin (reader-pos-set! r (fx+ (reader-pos r) 1)) #t)))

  ;; Attribute values of types other than CDATA lose leading and trailing
  ;; spaces and have runs of spaces made one (section 3.3.3).
  (define (tokenize value)
    (let ([n (string-length value)])
      (let-values ([(port take) (open-string-output-port)])
        (let loop ([i 0] [space? #f] [any? #f])
          (cond
            [(fx= i n) (take)]
            [(char=? (string-ref value i) #\space) (loop (fx+ i 1) any? any?)]
            [else
             (when space? (put-char port #\space))
             (put-char port (string-ref value i))
             (loop (fx+ i 1) #f #t)])))))

  ;; The attributes of one start tag, pairs of name and value in order, with
  ;; the types of the element's attribute list applied and its defaults added.
  (define (apply-declarations r element attributes)
    (let ([list (map-ref (reader-attlists r) element)])
      (if (not list)
          attributes
          (let ([number (reader-elements r)])
            (for-each
              (lambda (attribute)
                (let ([d (map-ref (attribute-list-definitions list) (name-string (car attribute)))])
                  (when d
                    (attribute-definition-seen-set! d number)
                    (unless (attribute-definition-cdata? d)
                      (set-cdr! attribute (tokenize (cdr attribute)))))))
              attributes)
            (let ([defaults (or (attribute-list-defaults list)
                                (let ([defaults (reverse (attribute-list-defaults-reversed list))])
                                  (attribute-list-defaults-set! list defaults)
                                  defaults))])
              (let loop ([defaults defaults] [added '()])
                (cond
                  [(null? defaults)
                   (if (null? added) attributes (append attributes (reverse added)))]
                  [(eqv? (attribute-definition-seen (car defaults)) number)
                   (loop (cdr defaults) added)]
                  [else
                   (let ([name (attribute-definition-name (car defaults))]
                         [value (attribute-definition-default (car defaults))])
                     (unless (string? value)
                       (fail r "a default value refers to an entity that was not read"
                         (name-string name)))
                     (charge! r (fx+ (string-length value) (string-length (name-string name)) 16))
                     (loop (cdr defaults) (cons (cons name value) added)))])))))))

  (define (read-public-id! r)
    (let ([s (read-quoted! r)])
      (let-values ([(port take) (open-string-output-port)])
        (let loop ([i 0] [space? #f] [any? #f])
          (if (fx= i (string-length s))
              (take)
              (let ([c (string-ref s i)])
                (cond
                  [(memv c '(#\space #\return #\newline)) (loop (fx+ i 1) any? any?)]
                  [else
                   (unless (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9)
                               (memv c '(#\- #\' #\( #\) #\+ #\, #\. #\/ #\: #\= #\? #\; #\! #\*
                                         #\# #\@ #\$ #\_ #\%)))
                     (fail r "a character not allowed in a public identifier" c))
                   (when space? (put-char port #\space))
                   (put-char port c)
                   (loop (fx+ i 1) #f #t)])))))))

  ;; Returns the public and system identifiers. A notation may give a public
  ;; identifier alone.
  (define (read-external-id! r notation?)
    (cond
      [(looking-at? r "SYSTEM")
       (expect! r "SYSTEM")
       (require-space! r)
       (values #f (read-quoted! r))]
      [else
       (expect! r "PUBLIC")
       (require-space! r)
       (let* ([public (read-public-id! r)]
              [spaced? (skip-space! r)])
         (cond
           [(or (byte? r #\") (byte? r #\'))
            (unless spaced? (fail r "white space is required here"))
            (values public (read-quoted! r))]
           [notation? (values public #f)]
           [else (fail r "a system identifier is required here")]))]))

  (define (read-content-model! r)
    (define (read-repetition!)
      (or (accept! r #\?) (accept! r #\*) (accept! r #\+)))
    (define (read-particle!)
      (if (accept! r #\()
          (begin (skip-space! r) (read-group!))
          (read-qname! r))
      (read-repetition!))
    ;; After '(' and any white space.
    (define (read-group!)
      (read-particle!)
      (let loop ([separator #f])
        (skip-space! r)
        (unless (accept! r #\))
          (let ([c (peek r)])
            (unless (if separator
                        (fx= c separator)
                        (or (fx= c (char->integer #\|)) (fx= c (char->integer #\,))))
              (fail r "malformed content model"))
            (reader-pos-set! r (fx+ (reader-pos r) 1))
            (skip-space! r)
            (read-particle!)
            (loop c)))))
    (define (read-mixed!)
      (expect! r "#PCDATA")
      (let loop ([names? #f])
        (skip-space! r)
        (cond
          [(accept! r #\|)
           (skip-space! r)
           (read-qname! r)
           (loop #t)]
          [else
           (expect! r ")")
           (unless (accept! r #\*)
             (when names? (fail r "mixed content with names must end with ')*'")))])))
    (expect! r "(")
    (skip-space! r)
    (if (byte? r #\#)
        (read-mixed!)
        (begin (read-group!) (read-repetition!))))

  (define (read-element-declaration! r)
    (expect! r "<!ELEMENT")
    (require-space! r)
    (read-qname! r)
    (require-space! r)
    (cond
      [(looking-at? r "EMPTY") (expect! r "EMPTY")]
      [(looking-at? r "ANY") (expect! r "ANY")]
      [else (read-content-model! r)])
    (skip-space! r)
    (expect! r ">"))

  ;; A name token of an enumerated attribute type.
  (define (read-name-token! r)
    (let loop ([any? #f])
      (let* ([b (peek r)]
             [width (utf8-width b)])
        (if (name-code? (utf8-code (reader-buf r) (reader-pos r)))
            (begin (reader-pos-set! r (fx+ (reader-pos r) width)) (loop #t))
            (unless any? (fail r "expected a name token"))))))

  (define (read-enumeration! r read-item!)
    (expect! r "(")
    (let loop ()
      (skip-space! r)
      (read-item! r)
      (skip-space! r)
      (if (accept! r #\|)
          (loop)
          (expect! r ")"))))

  ;; Returns whether the type is CDATA.
  (define (read-attribute-type! r)
    (if (byte? r #\()
        (begin (read-enumeration! r read-name-token!) #f)
        (let ([type (name-string (read-name! r))])
          (cond
            [(string=? type "CDATA") #t]
            [(member type '("ID" "IDREF" "IDREFS" "ENTITY" "ENTITIES" "NMTOKEN" "NMTOKENS")) #f]
            [(string=? type "NOTATION")
             (require-space! r)
             (read-enumeration! r read-ncname!)
             #f]
            [else (fail r "unknown attribute type" type)]))))

  ;; dependent? tells whether an entity the value needs may be in a part of
  ;; the DTD that was not read.
  (define (read-default! r cdata? dependent?)
    (cond
      [(looking-at? r "#REQUIRED") (expect! r "#REQUIRED") #f]
      [(looking-at? r "#IMPLIED") (expect! r "#IMPLIED") #f]
      [else
       (when (looking-at? r "#FIXED")
         (expect! r "#FIXED")
         (require-space! r))
       (let* ([unusable? #f]
              [value (read-att-value! r
                       (lambda (name)
                         (unless dependent?
                           (fail r "a reference to an entity that is not declared"
                             (name-string name)))
                         (set! unusable? #t)))])
         (cond
           [unusable? 'unusable]
           [cdata? value]
           [else (tokenize value)]))]))

  (define (read-attlist-declaration! r keep? dependent?)
    (expect! r "<!ATTLIST")
    (require-space! r)
    (let ([element (name-string (read-qname! r))])
      (let loop ()
        (let ([spaced? (skip-space! r)])
          (unless (accept! r #\>)
            (unless spaced? (fail r "white space is required here"))
            (let ([name (read-qname! r)])
              (require-space! r)
              (let ([cdata? (read-attribute-type! r)])
                (require-space! r)
                (let ([default (read-default! r cdata? dependent?)])
                  (when keep?
                    (let ([list (or (map-ref (reader-attlists r) element)
                                    (let ([list (make-attribute-list)])
                                      (reader-attlists-set! r
                                        (map-set (reader-attlists r) element list))
                                      list))])
                      ;; The first declaration of an attribute binds.
                      (unless (map-ref (attribute-list-definitions list) (name-string name))
                        (let ([d (make-attribute-definition name cdata? default 0)])
                          (attribute-list-definitions-set! list
                            (map-set (attribute-list-definitions list) (name-string name) d))
                          (when default
                            (attribute-list-defaults-reversed-set! list
                              (cons d (attribute-list-defaults-reversed list)))))))))))
            (loop))))))

  ;; The literal of an internal entity: character references are replaced,
  ;; entity references stay as they are (section 4.5).
  (define (read-entity-value! r)
    (let ([quote (peek r)])
      (reader-pos-set! r (fx+ (reader-pos r) 1))
      (acc-reset! r)
      (let loop ()
        (let ([b (peek r)])
          (cond
            [(fx= b quote)
             (reader-pos-set! r (fx+ (reader-pos r) 1))
             (string->utf8 (acc-take! r))]
            [(fx= b (char->integer #\%))
             (fail r "a parameter-entity reference inside a declaration of the internal subset")]
            [(fx= b (char->integer #\&))
             (let ([start (reader-pos r)]
                   [end (reader-end r)])
               (if (and (fx< (fx+ start 1) end)
                        (fx= (bytevector-u8-ref (reader-buf r) (fx+ start 1)) (char->integer #\#)))
                   (acc-char! r (read-reference! r))
                   (begin
                     (reader-pos-set! r (fx+ start 1))
                     (read-ncname! r)
                     (unless (byte? r #\;) (fail r "a reference lacks its ';'"))
                     (reader-pos-set! r (fx+ (reader-pos r) 1))
                     (acc-slice! r start (reader-pos r))))
               (loop))]
            [else
             ;; Up to the next character that needs a look.
             (let ([buf (reader-buf r)] [start (reader-pos r)] [end (reader-end r)])
               (let run ([i start])
                 (if (and (fx< i end)
                          (let ([b (bytevector-u8-ref buf i)])
                            (not (or (fx= b quote) (fx= b (char->integer #\%))
                                     (fx= b (char->integer #\&))))))
                     (run (fx+ i 1))
                     (begin
                       (acc-slice! r start i)
                       (reader-pos-set! r i)))))
             (loop)])))))

  (define (predefined? name)
    (member name '("lt" "gt" "amp" "apos" "quot")))

  (define (read-entity-declaration! r keep? parameters)
    (expect! r "<!ENTITY")
    (require-space! r)
    (let* ([parameter? (and (accept! r #\%) (begin (require-space! r) #t))]
           [name (name-string (read-ncname! r))])
      (require-space! r)
      (let-values ([(value unparsed? external?)
                    (cond
                      [(or (byte? r #\") (byte? r #\'))
                       (let ([value (read-entity-value! r)])
                         (skip-space! r)
                         (values value #f #f))]
                      [else
                       (read-external-id! r #f)
                       (let ([spaced? (skip-space! r)])
                         (cond
                           [(looking-at? r "NDATA")
                            (when parameter? (fail r "a parameter entity cannot be unparsed"))
                            (unless spaced? (fail r "white space is required here"))
                            (expect! r "NDATA")
                            (require-space! r)
                            (read-ncname! r)
                            (skip-space! r)
                            (values #f #t #t)]
                           [else (values #f #f #t)]))])])
        (expect! r ">")
        ;; The first declaration of an entity binds, and the five
        ;; predefined entities keep their meaning.
        (let ([e (make-entity name value unparsed? external? (pair? (reader-frames r)) #f)])
          (cond
            [(not keep?) parameters]
            [parameter?
             (if (map-ref parameters name) parameters (map-set parameters name e))]
            [else
             (unless (or (predefined? name) (map-ref (reader-entities r) name))
               (reader-entities-set! r (map-set (reader-entities r) name e)))
             parameters])))))

  (define (read-notation-declaration! r)
    (expect! r "<!NOTATION")
    (require-space! r)
    (read-ncname! r)
    (require-space! r)
    (read-external-id! r #t)
    (skip-space! r)
    (expect! r ">"))

  ;; The body of an IGNORE section, in which only nested sections count.
  (define (skip-ignored! r)
    (let loop ([depth 1])
      (unless (fx= depth 0)
        (cond
          [(looking-at? r "]]>") (expect! r "]]>") (loop (fx- depth 1))]
          [(looking-at? r "<![") (expect! r "<![") (loop (fx+ depth 1))]
          [else
           (peek r)
           (reader-pos-set! r (fx+ (reader-pos r) 1))
           (loop depth)]))))

  ;; Returns the processing instructions in the subset, which the application
  ;; is to be given.
  (define (read-internal-subset! r external-subset?)
    (let loop ([parameters #f]
               ;; Conditional sections open in this frame, then in the frames
               ;; around it.
               [open '(0)]
               [referenced? #f]
               ;; Declarations after a parameter entity that was not read are
               ;; checked but not kept.
               [keep? #t]
               [instructions '()])
      (skip-space! r)
      (cond
        [(and (fx= (reader-pos r) (reader-end r)) (pair? (reader-frames r)))
         (unless (fx= (car open) 0)
           (fail r "a conditional section does not end in its entity"))
         (pop-entity! r)
         (loop parameters (cdr open) referenced? keep? instructions)]
        [(and (byte? r #\]) (null? (reader-frames r)))
         (reader-pos-set! r (fx+ (reader-pos r) 1))
         (reverse! instructions)]
        [(and (fx> (car open) 0) (looking-at? r "]]>"))
         (expect! r "]]>")
         (loop parameters (cons (fx- (car open) 1) (cdr open)) referenced? keep? instructions)]
        [(byte? r #\%)
         (let* ([start (reader-pos r)]
                [name (begin
                        (reader-pos-set! r (fx+ start 1))
                        (name-string (read-ncname! r)))])
           (unless (byte? r #\;) (fail r "a reference lacks its ';'"))
           (reader-pos-set! r (fx+ (reader-pos r) 1))
           (let ([e (map-ref parameters name)])
             (cond
               [(and e (not (entity-external? e)))
                (push-entity! r e start)
                (loop parameters (cons 0 open) #t keep? instructions)]
               [else
                (loop parameters open #t (and keep? (reader-standalone? r)) instructions)])))]
        [(looking-at? r "<!--")
         (read-comment! r)
         (loop parameters open referenced? keep? instructions)]
        [(looking-at? r "<?")
         (let-values ([(target data) (read-pi! r)])
           (loop parameters open referenced? keep?
             (cons (make-xml-processing-instruction target data) instructions)))]
        [(and (pair? (reader-frames r)) (looking-at? r "<!["))
         (expect! r "<![")
         (skip-space! r)
         (cond
           [(looking-at? r "INCLUDE")
            (expect! r "INCLUDE")
            (skip-space! r)
            (expect! r "[")
            (loop parameters (cons (fx+ (car open) 1) (cdr open)) referenced? keep? instructions)]
           [else
            (expect! r "IGNORE")
            (skip-space! r)
            (expect! r "[")
            (skip-ignored! r)
            (loop parameters open referenced? keep? instructions)])]
        [(looking-at? r "<!ELEMENT")
         (read-element-declaration! r)
         (loop parameters open referenced? keep? instructions)]
        [(looking-at? r "<!ATTLIST")
         (read-attlist-declaration! r keep?
           (and (or external-subset? referenced?) (not (reader-standalone? r))))
         (loop parameters open referenced? keep? instructions)]
        [(looking-at? r "<!ENTITY")
         (let ([parameters (read-entity-declaration! r keep? parameters)])
           (loop parameters open referenced? keep? instructions))]
        [(looking-at? r "<!NOTATION")
         (read-notation-declaration! r)
         (loop parameters open referenced? keep? instructions)]
        [else
         (peek r)
         (fail r "expected a declaration")])))

  ;; At "<!DOCTYPE".
  (define (read-doctype! r)
    (expect! r "<!DOCTYPE")
    (require-space! r)
    (let ([name (name-string (read-qname! r))])
      (let-values ([(public system)
                    (let ([spaced? (skip-space! r)])
                      (if (and spaced? (or (looking-at? r "SYSTEM") (looking-at? r "PUBLIC")))
                          (let-values ([(public system) (read-external-id! r #f)])
                            (skip-space! r)
                            (values public system))
                          (values #f #f)))])
        (let ([instructions
               (cond
                 [(accept! r #\[)
                  (let ([instructions (read-internal-subset! r (and system #t))])
                    (skip-space! r)
                    instructions)]
                 [else '()])])
          (expect! r ">")
          (make-xml-doctype name public system instructions))))))
