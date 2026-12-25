#!chezscheme
;; The document's bytes as UTF-8 that is already checked, so that the parser
;; meets neither a bad sequence nor a character XML forbids. A bad byte ends
;; the checked part and is reported only when the parser gets there, after
;; anything wrong before it.
(library (xml input)
  (export open-source source-buffer source-end source-eof? source-problem source-encoding
    source-bom? source-more! source-offset source-consumed)
  (import (chezscheme) (xml chars))

  (define chunk-size 65536)

  (define-record-type source
    (sealed #t)
    (fields
      port
      encoding
      bom?
      (mutable buf source-buffer source-buffer-set!)
      ;; Bytes in buf; those from end to filled are a sequence not yet whole.
      (mutable filled)
      (mutable end)
      (mutable eof?)
      (mutable problem)
      ;; Bytes of buf dropped from its front, and the UTF-16 code units they
      ;; came from.
      (mutable discarded)
      (mutable units)
      ;; UTF-16 input not yet transcoded.
      raw
      (mutable raw-filled)))

  (define (disallowed status)
    (if (eq? status 'invalid)
        "invalid byte sequence for the document's encoding"
        "a character XML does not allow"))

  (define (check-utf8! s)
    (let-values ([(end status) (scan-utf8 (source-buffer s) (source-end s) (source-filled s))])
      (source-end-set! s end)
      (when (memq status '(invalid disallowed))
        (source-problem-set! s (disallowed status))
        (source-eof?-set! s #t))))

  ;; Appends the UTF-8 of the whole characters in raw to buf.
  (define (transcode! s)
    (let ([raw (source-raw s)]
          [buf (source-buffer s)]
          [filled (source-raw-filled s)]
          [order (if (eq? (source-encoding s) 'utf-16be) (endianness big) (endianness little))])
      (define (unit i) (bytevector-u16-ref raw i order))
      (define (finish i out status)
        (bytevector-copy! raw i raw 0 (fx- filled i))
        (source-raw-filled-set! s (fx- filled i))
        (source-filled-set! s out)
        (source-end-set! s out)
        (when status
          (source-problem-set! s (disallowed status))
          (source-eof?-set! s #t)))
      (define (put out k b) (bytevector-u8-set! buf (fx+ out k) b))
      (define (tail c shift) (fxior #x80 (fxand (fxsra c shift) #x3f)))
      (let loop ([i 0] [out (source-filled s)])
        (if (fx> (fx+ i 2) filled)
            (finish i out #f)
            (let ([u (unit i)])
              (cond
                [(fx< u #x80)
                 (cond
                   [(xml-code? u) (put out 0 u) (loop (fx+ i 2) (fx+ out 1))]
                   [else (finish i out 'disallowed)])]
                [(fx< u #x800)
                 (put out 0 (fxior #xC0 (fxsra u 6)))
                 (put out 1 (tail u 0))
                 (loop (fx+ i 2) (fx+ out 2))]
                [(fx<= #xD800 u #xDBFF)
                 (if (fx> (fx+ i 4) filled)
                     (finish i out #f)
                     (let ([low (unit (fx+ i 2))])
                       (if (fx<= #xDC00 low #xDFFF)
                           (let ([c (fx+ #x10000 (fxsll (fx- u #xD800) 10) (fx- low #xDC00))])
                             (put out 0 (fxior #xF0 (fxsra c 18)))
                             (put out 1 (tail c 12))
                             (put out 2 (tail c 6))
                             (put out 3 (tail c 0))
                             (loop (fx+ i 4) (fx+ out 4)))
                           (finish i out 'invalid))))]
                [(fx<= #xDC00 u #xDFFF) (finish i out 'invalid)]
                [(not (xml-code? u)) (finish i out 'disallowed)]
                [else
                 (put out 0 (fxior #xE0 (fxsra u 12)))
                 (put out 1 (tail u 6))
                 (put out 2 (tail u 0))
                 (loop (fx+ i 2) (fx+ out 3))]))))))

  (define (grow buf used wanted)
    (if (fx<= wanted (bytevector-length buf))
        buf
        (let ([new (make-bytevector (fxmax wanted (fx* 2 (bytevector-length buf))))])
          (bytevector-copy! buf 0 new 0 used)
          new)))

  ;; The bytes of buf that start with a whole UTF-16 code unit before i.
  (define (utf16-units buf i)
    (do ([k 0 (fx+ k 1)]
         [n 0 (let ([b (bytevector-u8-ref buf k)])
                (cond [(fx= (fxand b #xC0) #x80) n] [(fx>= b #xF0) (fx+ n 2)] [else (fx+ n 1)]))])
        ((fx= k i) n)))

  ;; The byte offset in the input of position i of the buffer.
  (define (source-offset s i)
    (if (eq? (source-encoding s) 'utf-8)
        (fx+ (source-discarded s) i)
        (fx+ (if (source-bom? s) 2 0)
             (fx* 2 (fx+ (source-units s) (utf16-units (source-buffer s) i))))))

  ;; As source-offset for UTF-8 input; for UTF-16, roughly, without a scan.
  (define (source-consumed s i)
    (fx+ (source-discarded s) i))

  ;; Reads once from the port, first dropping the bytes before keep, which
  ;; moves what remains to the front of the buffer.
  (define (source-more! s keep)
    (when (fx> keep 0)
      (unless (eq? (source-encoding s) 'utf-8)
        (source-units-set! s (fx+ (source-units s) (utf16-units (source-buffer s) keep))))
      (let ([buf (source-buffer s)])
        (bytevector-copy! buf keep buf 0 (fx- (source-filled s) keep)))
      (source-discarded-set! s (fx+ (source-discarded s) keep))
      (source-filled-set! s (fx- (source-filled s) keep))
      (source-end-set! s (fx- (source-end s) keep)))
    (unless (source-eof? s)
      (let ([port (source-port s)])
        (if (eq? (source-encoding s) 'utf-8)
            (let ([filled (source-filled s)])
              (source-buffer-set! s
                (grow (source-buffer s) filled (fx+ filled (fxquotient chunk-size 2))))
              (let ([n (get-bytevector-some! port (source-buffer s) filled
                         (fx- (bytevector-length (source-buffer s)) filled))])
                (cond
                  [(eof-object? n)
                   (source-eof?-set! s #t)
                   (when (fx< (source-end s) filled)
                     (source-problem-set! s "the document ends inside a character"))]
                  [else
                   (source-filled-set! s (fx+ filled n))
                   (check-utf8! s)])))
            (let* ([raw (source-raw s)]
                   [held (source-raw-filled s)]
                   [n (get-bytevector-some! port raw held (fx- (bytevector-length raw) held))])
              (cond
                [(eof-object? n)
                 (source-eof?-set! s #t)
                 (when (fx> held 0)
                   (source-problem-set! s "the document ends inside a character"))]
                [else
                 (source-raw-filled-set! s (fx+ held n))
                 (source-buffer-set! s
                   (grow (source-buffer s) (source-filled s)
                     (fx+ (source-filled s) (fx* 2 (source-raw-filled s)))))
                 (transcode! s)]))))))

  ;; The encoding and the length of the byte order mark, from the first four
  ;; bytes (XML 1.0 appendix F). Encodings other than UTF-8 and UTF-16 that
  ;; can be told this way give a string that says so.
  (define (detect buf n)
    (define (starts? . bytes)
      (let loop ([bytes bytes] [i 0])
        (or (null? bytes)
            (and (fx< i n) (fx= (bytevector-u8-ref buf i) (car bytes))
                 (loop (cdr bytes) (fx+ i 1))))))
    (cond
      [(or (starts? #x00 #x00 #xFE #xFF) (starts? #xFF #xFE #x00 #x00)
           (starts? #x00 #x00 #x00 #x3C) (starts? #x3C #x00 #x00 #x00))
       (values "UTF-32 is not supported; this reader takes UTF-8 and UTF-16" 0)]
      [(starts? #x4C #x6F #xA7 #x94)
       (values "EBCDIC is not supported; this reader takes UTF-8 and UTF-16" 0)]
      [(starts? #xEF #xBB #xBF) (values 'utf-8 3)]
      [(starts? #xFE #xFF) (values 'utf-16be 2)]
      [(starts? #xFF #xFE) (values 'utf-16le 2)]
      [(starts? #x00 #x3C #x00 #x3F) (values 'utf-16be 0)]
      [(starts? #x3C #x00 #x3F #x00) (values 'utf-16le 0)]
      [else (values 'utf-8 0)]))

  (define (read-at-least port buf wanted)
    (let loop ([filled 0])
      (if (fx>= filled wanted)
          (values filled #f)
          (let ([n (get-bytevector-some! port buf filled (fx- (bytevector-length buf) filled))])
            (if (eof-object? n)
                (values filled #t)
                (loop (fx+ filled n)))))))

  ;; input is a bytevector or a binary input port. Returns the source and the
  ;; position of the first character, or #f and why the input is refused.
  (define (open-source input)
    (define (utf-8 port buf filled eof? start)
      (let ([s (make-source port 'utf-8 (fx> start 0) buf filled start eof? #f 0 0 #f 0)])
        (check-utf8! s)
        (when (and eof? (fx< (source-end s) filled) (not (source-problem s)))
          (source-problem-set! s "the document ends inside a character"))
        (values s start)))
    (define (utf-16 port encoding start buf filled eof?)
      (let* ([held (fx- filled start)]
             [raw (make-bytevector (fxmax chunk-size held))]
             [s (make-source port encoding (fx> start 0) (make-bytevector (fx+ 16 (fx* 2 held)))
                  0 0 #f #f 0 0 raw held)])
        (bytevector-copy! buf start raw 0 held)
        (transcode! s)
        (when (and eof? (not (source-problem s)))
          (source-eof?-set! s #t)
          (when (fx> (source-raw-filled s) 0)
            (source-problem-set! s "the document ends inside a character")))
        (values s 0)))
    (define (start port buf filled eof?)
      (let-values ([(encoding mark) (detect buf filled)])
        (cond
          [(string? encoding) (values #f encoding)]
          [(eq? encoding 'utf-8) (utf-8 port buf filled eof? mark)]
          [else (utf-16 port encoding mark buf filled eof?)])))
    (if (bytevector? input)
        (start #f input (bytevector-length input) #t)
        (let ([buf (make-bytevector chunk-size)])
          (let-values ([(filled eof?) (read-at-least input buf 4)])
            (start input buf filled eof?))))))
