#!chezscheme
;; The reader's state and the grammar that content and the DTD share.
(library (xml scan)
  (export
    make-reader reader? reader-source reader-who reader-who-set! reader-buf reader-pos reader-pos-set!
    reader-end reader-end-set! reader-framed reader-framed-set! reader-frames
    reader-attlists reader-attlists-set!
    reader-env reader-env-set! reader-namespaces reader-namespaces-set! reader-namespace-count
    reader-namespace-count-set! reader-stack reader-stack-set! reader-depth reader-depth-set!
    reader-phase reader-phase-set! reader-pending reader-pending-set!
    reader-root? reader-root?-set! reader-doctype? reader-doctype?-set!
    reader-elements reader-elements-set!
    reader-busy? reader-busy?-set! reader-failure reader-last reader-last-set!
    reader-entities reader-entities-set! reader-standalone? reader-standalone?-set!
    fail at more! can-more? ensure! peek looking-at? expect! skip-space! require-space!
    find-literal!
    entity make-entity entity-name entity-value entity-unparsed? entity-external? entity-in-pe?
    push-entity! pop-entity! frame-entity-depth charge!
    name? name-string name-prefix name-local read-name! read-ncname! intern-name
    read-end-name! read-reference! acc-reset! acc-length acc-char! acc-slice! acc-take!
    find-entity read-att-value! read-quoted! read-comment! read-pi!)
  (import (chezscheme) (xml chars) (xml input) (xml map) (xml nodes))

  ;; Entity expansions and attribute defaults may add this much text, plus
  ;; ten times what has been read, before the document is refused.
  (define expansion-allowance (* 8 1024 1024))

  (define-record-type name
    (sealed #t)
    (fields bytes string
      ;; local is #f when the name is not a qualified name of Namespaces in XML.
      prefix local))

  (define-record-type entity
    (sealed #t)
    (fields name
      ;; The replacement text as UTF-8, or #f for an external entity.
      value
      unparsed? external? in-pe? (mutable open?)))

  ;; The buffer, position and end that an entity's replacement text covers
  ;; for, and the element depth the reference was made at.
  (define-record-type frame
    (sealed #t)
    (fields buf pos end entity depth))

  (define name-slots 1024)
  (define name-chain 4)

  (define-record-type reader
    (sealed #t)
    (opaque #t)
    (fields
      source
      (mutable who)
      (mutable buf)
      (mutable pos)
      (mutable end)
      ;; In the document's own bytes, a '<' is known to be at or after pos up
      ;; to here, so text need not be searched for it again.
      (mutable framed)
      (mutable frames)
      names
      (mutable acc)
      (mutable acc-length)
      (mutable expanded)
      ;; Declarations from the DTD.
      (mutable entities)
      (mutable attlists)
      (mutable standalone?)
      ;; Where the outermost entity reference being read starts.
      (mutable referenced-at)
      ;; Parsing state.
      (mutable env)
      ;; Every namespace name declared so far, each held once.
      (mutable namespaces)
      (mutable namespace-count)
      (mutable stack)
      (mutable depth)
      (mutable phase)
      (mutable pending)
      (mutable root?)
      (mutable doctype?)
      (mutable elements)
      ;; The tag of the start event just returned, or #f.
      (mutable last)
      (mutable busy?)
      (mutable failure))
    (protocol
      (lambda (new)
        (lambda (who source start env namespaces)
          (new source who (source-buffer source) start (source-end source) 0 '()
            (make-vector name-slots '()) (make-string 256) 0 0 #f #f #f 0
            env namespaces 1 '() 0 'start #f #f #f 0 #f #f #f)))))

  ;; The position in the document's own buffer; inside an entity, of the
  ;; reference that led there.
  (define (document-position r)
    (if (null? (reader-frames r))
        (reader-pos r)
        (reader-referenced-at r)))

  (define (fail r message . irritants)
    (let ([c (condition
               (make-xml-error (source-offset (reader-source r) (document-position r)))
               (make-who-condition (reader-who r))
               (make-message-condition message)
               (make-irritants-condition irritants))])
      (reader-failure-set! r c)
      (raise c)))

  ;; fail with the position moved to i first.
  (define (at r i message . irritants)
    (when (null? (reader-frames r))
      (reader-pos-set! r i))
    (apply fail r message irritants))

  (define (can-more? r)
    (and (null? (reader-frames r)) (not (source-eof? (reader-source r)))))

  ;; Reads more of the document, which moves what is from pos on to the front
  ;; of the buffer. Returns how far it moved.
  (define (more! r)
    (let ([source (reader-source r)]
          [moved (reader-pos r)])
      (source-more! source moved)
      (reader-buf-set! r (source-buffer source))
      (reader-pos-set! r 0)
      (reader-end-set! r (source-end source))
      (reader-framed-set! r (fxmax 0 (fx- (reader-framed r) moved)))
      moved))

  ;; Makes at least n bytes from pos available, unless the input ends first.
  (define (ensure! r n)
    (let loop ()
      (when (and (fx< (fx- (reader-end r) (reader-pos r)) n) (can-more? r))
        (more! r)
        (loop))))

  ;; Reads the rest first, so that the offset does not depend on how much of
  ;; the document had arrived.
  (define (truncated r)
    (let loop ()
      (when (can-more? r)
        (reader-pos-set! r (reader-end r))
        (more! r)
        (loop)))
    (reader-pos-set! r (reader-end r))
    (cond
      [(pair? (reader-frames r)) (fail r "an entity's replacement text ends inside markup")]
      [(source-problem (reader-source r)) => (lambda (problem) (fail r problem))]
      [else (fail r "the document ends inside markup")]))

  ;; The byte at pos; end of input inside a construct is an error.
  (define (peek r)
    (let ([pos (reader-pos r)])
      (if (fx< pos (reader-end r))
          (bytevector-u8-ref (reader-buf r) pos)
          (truncated r))))

  (define (advance! r n)
    (reader-pos-set! r (fx+ (reader-pos r) n)))

  ;; Whether the bytes from pos are the ASCII string s.
  (define (looking-at? r s)
    (let ([buf (reader-buf r)] [pos (reader-pos r)] [n (string-length s)])
      (and (fx<= (fx+ pos n) (reader-end r))
           (let loop ([i 0])
             (or (fx= i n)
                 (and (fx= (bytevector-u8-ref buf (fx+ pos i)) (char->integer (string-ref s i)))
                      (loop (fx+ i 1))))))))

  ;; Whether the buffer ends part way through s. A buffer that only ends near
  ;; a mismatch may hold less of the document than another reading of it.
  (define (cut-short? r s)
    (let ([buf (reader-buf r)] [pos (reader-pos r)] [end (reader-end r)])
      (let loop ([i 0])
        (let ([j (fx+ pos i)])
          (cond
            [(fx= i (string-length s)) #f]
            [(fx= j end) #t]
            [else (and (fx= (bytevector-u8-ref buf j) (char->integer (string-ref s i)))
                       (loop (fx+ i 1)))])))))

  (define (expect! r s)
    (cond
      [(looking-at? r s) (advance! r (string-length s))]
      [(cut-short? r s) (truncated r)]
      [else (fail r "expected" s)]))

  (define (skip-space! r)
    (let ([buf (reader-buf r)] [end (reader-end r)] [start (reader-pos r)])
      (let loop ([i start])
        (if (and (fx< i end) (space-byte? (bytevector-u8-ref buf i)))
            (loop (fx+ i 1))
            (begin
              (reader-pos-set! r i)
              (fx> i start))))))

  (define (require-space! r)
    (unless (skip-space! r)
      (peek r)
      (fail r "white space is required here")))

  ;; Where the ASCII string s next occurs at or after pos + from, reading more
  ;; of the document until it does or the input ends; #f when it does not.
  (define (find-literal! r from s)
    (let ([n (string-length s)]
          [first (char->integer (string-ref s 0))])
      (let search ([k from])
        (let ([buf (reader-buf r)] [pos (reader-pos r)] [end (reader-end r)])
          (let loop ([i (fx+ pos k)])
            (cond
              [(fx> (fx+ i n) end)
               (and (can-more? r)
                    (let ([k (fxmax from (fx- i pos))])
                      (more! r)
                      (search k)))]
              [(and (fx= (bytevector-u8-ref buf i) first)
                    (let rest ([j 1])
                      (or (fx= j n)
                          (and (fx= (bytevector-u8-ref buf (fx+ i j))
                                    (char->integer (string-ref s j)))
                               (rest (fx+ j 1))))))
               i]
              [else (loop (fx+ i 1))]))))))

  ;; Entities

  (define (charge! r n)
    (let ([total (+ (reader-expanded r) n)])
      (reader-expanded-set! r total)
      (when (and (> total expansion-allowance)
                 (> total (+ expansion-allowance
                             (* 10 (source-consumed (reader-source r) (document-position r))))))
        (fail r "entity expansion or attribute defaults add too much text"))))

  ;; Reads the replacement text of e, whose reference starts at reference,
  ;; until pop-entity!.
  (define (push-entity! r e reference)
    (when (entity-open? e)
      (fail r "an entity refers to itself" (entity-name e)))
    (let ([value (entity-value e)])
      (charge! r (fx+ (bytevector-length value) 16))
      (entity-open?-set! e #t)
      (when (null? (reader-frames r))
        (reader-referenced-at-set! r reference))
      (reader-frames-set! r
        (cons (make-frame (reader-buf r) (reader-pos r) (reader-end r) e (reader-depth r))
          (reader-frames r)))
      (reader-buf-set! r value)
      (reader-pos-set! r 0)
      (reader-end-set! r (bytevector-length value))))

  (define (frame-entity-depth r)
    (frame-depth (car (reader-frames r))))

  (define (pop-entity! r)
    (let ([f (car (reader-frames r))])
      (entity-open?-set! (frame-entity f) #f)
      (reader-frames-set! r (cdr (reader-frames r)))
      (reader-buf-set! r (frame-buf f))
      (reader-pos-set! r (frame-pos f))
      (reader-end-set! r (frame-end f))))

  ;; Names

  (define (same-bytes? bytes buf s e)
    (and (fx= (bytevector-length bytes) (fx- e s))
         (let loop ([i 0])
           (or (fx= i (bytevector-length bytes))
               (and (fx= (bytevector-u8-ref bytes i) (bytevector-u8-ref buf (fx+ s i)))
                    (loop (fx+ i 1)))))))

  (define (make-name-of buf s e)
    (let* ([bytes (let ([b (make-bytevector (fx- e s))])
                    (bytevector-copy! buf s b 0 (fx- e s))
                    b)]
           [string (string->immutable-string (utf8-slice->string buf s e #f))]
           [n (string-length string)]
           [colon (let loop ([i 0])
                    (cond [(fx= i n) #f] [(char=? (string-ref string i) #\:) i] [else (loop (fx+ i 1))]))])
      (cond
        [(not colon) (make-name bytes string #f string)]
        [(and (fx> colon 0) (fx< (fx+ colon 1) n)
              (let ([c (char->integer (string-ref string (fx+ colon 1)))])
                (and (name-start-code? c) (not (fx= c (char->integer #\:)))))
              (let loop ([i (fx+ colon 1)])
                (or (fx= i n)
                    (and (not (char=? (string-ref string i) #\:)) (loop (fx+ i 1))))))
         (make-name bytes string
           (string->immutable-string (substring string 0 colon))
           (string->immutable-string (substring string (fx+ colon 1) n)))]
        [else (make-name bytes string #f #f)])))

  ;; Names repeat, so each is made once and shared. A slot holds a few names;
  ;; one that does not fit pushes another out, so a document that fills a
  ;; slot with collisions costs only allocation.
  (define (intern-name r buf s e)
    (let* ([hash (fxand
                   (fx+ (fx* (fx- e s) 961)
                        (fx* (bytevector-u8-ref buf s) 31)
                        (fx* (bytevector-u8-ref buf (fx- e 1)) 7)
                        (bytevector-u8-ref buf (fxsra (fx+ s e) 1)))
                   (fx- name-slots 1))]
           [names (reader-names r)]
           [chain (vector-ref names hash)])
      (or (let loop ([c chain])
            (cond
              [(null? c) #f]
              [(same-bytes? (name-bytes (car c)) buf s e) (car c)]
              [else (loop (cdr c))]))
          (let ([name (make-name-of buf s e)])
            (vector-set! names hash
              (cons name
                (if (fx< (length chain) name-chain) chain (list-head chain (fx- name-chain 1)))))
            name))))

  ;; The name of an end tag, which is nearly always expected's: that is
  ;; checked first, and costs neither a lookup nor a comparison of strings.
  (define (read-end-name! r expected)
    (let* ([buf (reader-buf r)]
           [s (reader-pos r)]
           [bytes (name-bytes expected)]
           [e (fx+ s (bytevector-length bytes))])
      (if (and (fx< e (reader-end r))
               (let ([b (bytevector-u8-ref buf e)])
                 (or (fx= b (char->integer #\>)) (space-byte? b)))
               (same-bytes? bytes buf s e))
          (begin (reader-pos-set! r e) expected)
          (read-name! r))))

  (define (read-name! r)
    (let* ([buf (reader-buf r)]
           [s (reader-pos r)]
           [e (name-end buf s (reader-end r))])
      (when (fx= e s)
        (peek r)
        (fail r "expected a name"))
      (reader-pos-set! r e)
      (intern-name r buf s e)))

  ;; A name of an entity, a notation or a processing instruction target,
  ;; which Namespaces in XML keeps free of colons.
  (define (read-ncname! r)
    (let ([name (read-name! r)])
      (unless (eq? (name-local name) (name-string name))
        (fail r "a colon is not allowed in this name" (name-string name)))
      name))

  ;; References

  (define (digit b base)
    (cond
      [(fx<= #x30 b #x39) (fx- b #x30)]
      [(fx= base 10) #f]
      [(fx<= #x61 b #x66) (fx- b 87)]
      [(fx<= #x41 b #x46) (fx- b 55)]
      [else #f]))

  ;; At '&'. Returns the character of a character reference or of one of the
  ;; five predefined entities, or the name of any other entity.
  (define (read-reference! r)
    (let ([start (reader-pos r)])
      (advance! r 1)
      (if (fx= (peek r) (char->integer #\#))
          (let* ([base (begin
                         (advance! r 1)
                         (if (fx= (peek r) (char->integer #\x))
                             (begin (advance! r 1) 16)
                             10))])
            (let loop ([value 0] [digits 0])
              (let* ([b (peek r)]
                     [d (digit b base)])
                (cond
                  [d
                   (advance! r 1)
                   ;; A value past the last character stays past it.
                   (loop (fxmin (fx+ (fx* value base) d) #x110000) (fx+ digits 1))]
                  [(and (fx= b (char->integer #\;)) (fx> digits 0))
                   (unless (xml-code? value)
                     (at r start "a character reference to a character XML does not allow"))
                   (advance! r 1)
                   (integer->char value)]
                  [else (fail r "malformed character reference")]))))
          (let ([name (read-name! r)])
            (unless (fx= (peek r) (char->integer #\;))
              (fail r "a reference lacks its ';'"))
            (advance! r 1)
            (unless (eq? (name-local name) (name-string name))
              (at r start "a colon is not allowed in this name" (name-string name)))
            (case (name-string name)
              [("lt") #\<]
              [("gt") #\>]
              [("amp") #\&]
              [("apos") #\']
              [("quot") #\"]
              [else name])))))

  ;; The accumulator, for text that is not one slice of the input.

  (define (acc-reset! r) (reader-acc-length-set! r 0))

  (define (acc-length r) (reader-acc-length r))

  (define (acc-room! r n)
    (let ([acc (reader-acc r)]
          [used (reader-acc-length r)])
      (when (fx> (fx+ used n) (string-length acc))
        (let ([new (make-string (fxmax (fx+ used n) (fx* 2 (string-length acc))))])
          (string-copy! acc 0 new 0 used)
          (reader-acc-set! r new)))))

  (define (acc-char! r c)
    (acc-room! r 1)
    (string-set! (reader-acc r) (reader-acc-length r) c)
    (reader-acc-length-set! r (fx+ (reader-acc-length r) 1)))

  ;; Appends the characters of the buffer from s to e; line ends are
  ;; normalized in the document's own bytes, not in replacement text.
  (define (acc-slice! r s e)
    (let ([buf (reader-buf r)]
          [normalize? (null? (reader-frames r))])
      (acc-room! r (fx- e s))
      (let ([acc (reader-acc r)])
        (let loop ([i s] [k (reader-acc-length r)])
          (if (fx< i e)
              (let ([b (bytevector-u8-ref buf i)])
                (cond
                  [(and normalize? (fx= b #x0d))
                   (if (and (fx< (fx+ i 1) e) (fx= (bytevector-u8-ref buf (fx+ i 1)) #x0a))
                       (loop (fx+ i 1) k)
                       (begin (string-set! acc k #\newline) (loop (fx+ i 1) (fx+ k 1))))]
                  [(fx< b #x80)
                   (string-set! acc k (integer->char b))
                   (loop (fx+ i 1) (fx+ k 1))]
                  [else
                   (string-set! acc k (integer->char (utf8-code buf i)))
                   (loop (fx+ i (utf8-width b)) (fx+ k 1))]))
              (reader-acc-length-set! r k))))))

  (define (acc-take! r)
    (let ([s (substring (reader-acc r) 0 (reader-acc-length r))])
      (reader-acc-length-set! r 0)
      s))

  ;; Attribute values, comments, processing instructions and literals

  ;; The declaration of a general entity, or #f. A standalone document may
  ;; not rely on one from a parameter entity.
  (define (find-entity r name)
    (let ([e (map-ref (reader-entities r) (name-string name))])
      (and e (not (and (reader-standalone? r) (entity-in-pe? e))) e)))

  ;; At the opening quote of an attribute value; the value normalized as
  ;; XML 1.0 section 3.3.3 says for type CDATA. undeclared is called with the
  ;; name of an entity no declaration is known for.
  (define (read-att-value! r undeclared)
    (let ([quote (peek r)])
      (unless (or (fx= quote (char->integer #\")) (fx= quote (char->integer #\')))
        (fail r "an attribute value must be quoted"))
      (advance! r 1)
      (let ([buf (reader-buf r)] [start (reader-pos r)] [end (reader-end r)])
        (let scan ([i start])
          (let ([b (if (fx< i end) (bytevector-u8-ref buf i) -1)])
            (cond
              [(fx= b quote)
               (reader-pos-set! r (fx+ i 1))
               (utf8-slice->string buf start i #f)]
              [(or (fx= b -1) (fx= b (char->integer #\&)) (fx= b (char->integer #\<))
                   (fx= b #x0a) (fx= b #x0d) (fx= b #x09))
               (acc-reset! r)
               (acc-slice! r start i)
               (reader-pos-set! r i)
               (read-att-value-slowly! r quote undeclared)]
              [else (scan (fx+ i 1))]))))))

  (define (read-att-value-slowly! r quote undeclared)
    (let ([outer (reader-frames r)])
      (let loop ()
        (cond
          [(and (fx= (reader-pos r) (reader-end r)) (not (eq? (reader-frames r) outer)))
           (pop-entity! r)
           (loop)]
          [else
           (let ([b (peek r)])
             (cond
               [(and (fx= b quote) (eq? (reader-frames r) outer))
                (advance! r 1)
                (acc-take! r)]
               [(fx= b (char->integer #\&))
                (let* ([start (reader-pos r)]
                       [x (read-reference! r)])
                  (if (char? x)
                      (acc-char! r x)
                      (let ([e (find-entity r x)])
                        (cond
                          [(not e) (undeclared x)]
                          [(entity-external? e)
                           (fail r "an attribute value refers to an external entity" (name-string x))]
                          [else (push-entity! r e start)]))))
                (loop)]
               [(fx= b (char->integer #\<))
                (fail r "'<' is not allowed in an attribute value")]
               [(space-byte? b)
                (unless (and (fx= b #x0d) (null? (reader-frames r))
                             (fx< (fx+ (reader-pos r) 1) (reader-end r))
                             (fx= (bytevector-u8-ref (reader-buf r) (fx+ (reader-pos r) 1)) #x0a))
                  (acc-char! r #\space))
                (advance! r 1)
                (loop)]
               [else
                (let ([s (reader-pos r)]
                      [width (utf8-width b)])
                  (acc-slice! r s (fx+ s width))
                  (advance! r width)
                  (loop))]))]))))

  ;; A quoted literal with no references: a system or public identifier or a
  ;; value in the XML declaration.
  (define (read-quoted! r)
    (let ([quote (peek r)])
      (unless (or (fx= quote (char->integer #\")) (fx= quote (char->integer #\')))
        (fail r "a quoted string is expected here"))
      (advance! r 1)
      (let ([buf (reader-buf r)] [start (reader-pos r)] [end (reader-end r)])
        (let loop ([i start])
          (cond
            [(fx= i end) (truncated r)]
            [(fx= (bytevector-u8-ref buf i) quote)
             (reader-pos-set! r (fx+ i 1))
             (utf8-slice->string buf start i (null? (reader-frames r)))]
            [else (loop (fx+ i 1))])))))

  ;; At "<!--".
  (define (read-comment! r)
    (advance! r 4)
    (let ([buf (reader-buf r)] [start (reader-pos r)] [end (reader-end r)])
      (let loop ([i start])
        (cond
          [(fx>= (fx+ i 2) end) (truncated r)]
          [(and (fx= (bytevector-u8-ref buf i) (char->integer #\-))
                (fx= (bytevector-u8-ref buf (fx+ i 1)) (char->integer #\-)))
           (unless (fx= (bytevector-u8-ref buf (fx+ i 2)) (char->integer #\>))
             (at r i "'--' is not allowed in a comment"))
           (reader-pos-set! r (fx+ i 3))
           (utf8-slice->string buf start i (null? (reader-frames r)))]
          [else (loop (fx+ i 1))]))))

  ;; At "<?". Returns the target and the data.
  (define (read-pi! r)
    (let ([start (reader-pos r)])
      (advance! r 2)
      (let ([target (name-string (read-ncname! r))])
        (when (string-ci=? target "xml")
          (at r start "the XML declaration is only allowed at the start"))
        (unless (looking-at? r "?>")
          (require-space! r))
        (let ([buf (reader-buf r)] [data (reader-pos r)] [end (reader-end r)])
          (let loop ([i data])
            (cond
              [(fx>= (fx+ i 1) end) (truncated r)]
              [(and (fx= (bytevector-u8-ref buf i) (char->integer #\?))
                    (fx= (bytevector-u8-ref buf (fx+ i 1)) (char->integer #\>)))
               (reader-pos-set! r (fx+ i 2))
               (values target (utf8-slice->string buf data i (null? (reader-frames r))))]
              [else (loop (fx+ i 1))])))))))
