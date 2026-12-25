#!chezscheme
(library (xml chars)
  (export space-byte? name-start-code? name-code? xml-code? utf8-code utf8-width
    scan-utf8 utf8-slice->string name-end)
  (import (chezscheme))

  (define (space-byte? b)
    (or (fx= b #x20) (fx= b #x0a) (fx= b #x09) (fx= b #x0d)))

  ;; XML 1.0 fifth edition, productions [4] and [4a].
  (define (name-start-code? c)
    (if (fx< c #x80)
        (or (fx<= #x61 c #x7a) (fx<= #x41 c #x5a) (fx= c #x5f) (fx= c #x3a))
        (or (fx<= #xC0 c #xD6) (fx<= #xD8 c #xF6) (fx<= #xF8 c #x2FF) (fx<= #x370 c #x37D)
            (fx<= #x37F c #x1FFF) (fx<= #x200C c #x200D) (fx<= #x2070 c #x218F)
            (fx<= #x2C00 c #x2FEF) (fx<= #x3001 c #xD7FF) (fx<= #xF900 c #xFDCF)
            (fx<= #xFDF0 c #xFFFD) (fx<= #x10000 c #xEFFFF))))

  (define (name-code? c)
    (or (name-start-code? c)
        (fx<= #x30 c #x39) (fx= c #x2d) (fx= c #x2e) (fx= c #xB7)
        (fx<= #x300 c #x36F) (fx<= #x203F c #x2040)))

  ;; Production [2].
  (define (xml-code? c)
    (or (fx<= #x20 c #xD7FF) (fx= c #x09) (fx= c #x0a) (fx= c #x0d)
        (fx<= #xE000 c #xFFFD) (fx<= #x10000 c #x10FFFF)))

  (define (utf8-width b)
    (cond [(fx< b #x80) 1] [(fx< b #xE0) 2] [(fx< b #xF0) 3] [else 4]))

  ;; The character at i of bytes that scan-utf8 has accepted.
  (define (utf8-code buf i)
    (let ([b (bytevector-u8-ref buf i)])
      (define (tail k) (fxand (bytevector-u8-ref buf (fx+ i k)) #x3f))
      (cond
        [(fx< b #x80) b]
        [(fx< b #xE0) (fxior (fxsll (fxand b #x1f) 6) (tail 1))]
        [(fx< b #xF0) (fxior (fxsll (fxand b #x0f) 12) (fxsll (tail 1) 6) (tail 2))]
        [else (fxior (fxsll (fxand b #x07) 18) (fxsll (tail 1) 12) (fxsll (tail 2) 6) (tail 3))])))

  ;; Checks that the bytes from start to end are UTF-8 for characters XML
  ;; allows. Returns where the check stopped and why: #f at end,
  ;; incomplete before a sequence that end cuts short, invalid or
  ;; disallowed at the first bad sequence.
  (define (scan-utf8 buf start end)
    (let loop ([i start])
      (cond
        [(fx>= i end) (values i #f)]
        ;; Four bytes of printable ASCII at once: no byte has its high bit
        ;; set, and subtracting #x20 from each borrows into the high bit of
        ;; the lowest byte that is below it.
        [(and (fx= (fxand i 3) 0) (fx<= (fx+ i 4) end)
              (let ([w (bytevector-u32-native-ref buf i)])
                (and (fx= (fxand w #x80808080) 0)
                     (fx= (fxand (fx- w #x20202020) #x80808080) 0))))
         (loop (fx+ i 4))]
        [else
         (let ([b (bytevector-u8-ref buf i)])
           (cond
             [(fx< b #x80)
              (if (or (fx>= b #x20) (fx= b #x0a) (fx= b #x0d) (fx= b #x09))
                  (loop (fx+ i 1))
                  (values i 'disallowed))]
             [(or (fx< b #xC2) (fx> b #xF4)) (values i 'invalid)]
             [else
              (let ([width (utf8-width b)])
                (let tail ([k 1])
                  (cond
                    [(fx= k width)
                     (let ([c (utf8-code buf i)])
                       (cond
                         [(or (and (fx= width 3) (fx< c #x800)) (fx<= #xD800 c #xDFFF)
                              (and (fx= width 4) (not (fx<= #x10000 c #x10FFFF))))
                          (values i 'invalid)]
                         [(or (fx= c #xFFFE) (fx= c #xFFFF)) (values i 'disallowed)]
                         [else (loop (fx+ i width))]))]
                    [(fx= (fx+ i k) end) (values i 'incomplete)]
                    [(fx= (fxand (bytevector-u8-ref buf (fx+ i k)) #xC0) #x80) (tail (fx+ k 1))]
                    [else (values i 'invalid)])))]))])))

  ;; The string of the accepted bytes from s to e. With normalize?, a
  ;; carriage return, alone or before a line feed, becomes a line feed.
  (define (utf8-slice->string buf s e normalize?)
    (let count ([i s] [n 0] [plain? #t])
      (if (fx< i e)
          (let ([b (bytevector-u8-ref buf i)])
            (cond
              [(fx< b #x80)
               (cond
                 [(and normalize? (fx= b #x0d))
                  (count (fx+ i 1)
                    (if (and (fx< (fx+ i 1) e) (fx= (bytevector-u8-ref buf (fx+ i 1)) #x0a))
                        n
                        (fx+ n 1))
                    #f)]
                 [else (count (fx+ i 1) (fx+ n 1) plain?)])]
              [else (count (fx+ i 1) (if (fx= (fxand b #xC0) #x80) n (fx+ n 1)) #f)]))
          (let ([out (make-string n)])
            (if plain?
                (do ([i s (fx+ i 1)] [k 0 (fx+ k 1)])
                    ((fx= i e) out)
                  (string-set! out k (integer->char (bytevector-u8-ref buf i))))
                (let fill ([i s] [k 0])
                  (if (fx< i e)
                      (let ([b (bytevector-u8-ref buf i)])
                        (cond
                          [(and normalize? (fx= b #x0d))
                           (if (and (fx< (fx+ i 1) e)
                                    (fx= (bytevector-u8-ref buf (fx+ i 1)) #x0a))
                               (fill (fx+ i 1) k)
                               (begin (string-set! out k #\newline) (fill (fx+ i 1) (fx+ k 1))))]
                          [else
                           (string-set! out k (integer->char (utf8-code buf i)))
                           (fill (fx+ i (utf8-width b)) (fx+ k 1))]))
                      out)))))))

  ;; 2 for an ASCII byte that can start a name, 1 for one that can only
  ;; continue it, 0 for any other.
  (define ascii-names
    (let ([table (make-bytevector 128 0)])
      (do ([c 0 (fx+ c 1)]) ((fx= c 128) table)
        (bytevector-u8-set! table c
          (cond [(name-start-code? c) 2] [(name-code? c) 1] [else 0])))))

  ;; Where the name that starts at i ends; i when none starts there.
  (define (name-end buf i end)
    (let loop ([j i])
      (if (fx< j end)
          (let ([b (bytevector-u8-ref buf j)])
            (cond
              [(fx< b #x80)
               (if (fx> (bytevector-u8-ref ascii-names b) (if (fx= j i) 1 0))
                   (loop (fx+ j 1))
                   j)]
              [else
               (let ([c (utf8-code buf j)])
                 (if (if (fx= j i) (name-start-code? c) (name-code? c))
                     (loop (fx+ j (utf8-width b)))
                     j))]))
          j))))
