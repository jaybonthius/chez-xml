(define arguments (command-line-arguments))
(define level (string->number (car arguments)))
(define mode (cadr arguments))
(define files (cddr arguments))
(define object-root (format "build/bench/o~a" level))

(define (ensure-directory d)
  (unless (or (string=? d "") (file-directory? d))
    (ensure-directory (path-parent d))
    (mkdir d)))

(ensure-directory (string-append object-root "/src"))
(optimize-level level)
(library-directories (list (cons "src" (string-append object-root "/src"))))
(compile-imported-libraries #t)
(compile-file-message #f)

(import (xml read))

(define (file-bytes path)
  (call-with-port (open-file-input-port path) get-bytevector-all))

(define (now-ms)
  (let ([t (current-time 'time-monotonic)])
    (+ (* 1000.0 (time-second t)) (/ (time-nanosecond t) 1e6))))

(define (allocated)
  (+ (bytes-allocated) (bytes-deallocated)))

(define (median xs)
  (let ([sorted (list-sort < xs)] [n (length xs)])
    (if (odd? n)
        (list-ref sorted (quotient n 2))
        (/ (+ (list-ref sorted (- (quotient n 2) 1)) (list-ref sorted (quotient n 2))) 2))))

(define (events input)
  (let ([r (make-xml-reader input)])
    (let loop ([n 0])
      (let-values ([(event value) (xml-next r)])
        (if (eq? event 'end-document)
            n
            (loop (+ n 1)))))))

;; Prints the median of the timed runs in ms and of the bytes allocated.
(define (time-runs thunk)
  (collect (collect-maximum-generation))
  (do ([k 0 (+ k 1)]) ((= k 3)) (thunk))
  (collect (collect-maximum-generation))
  (let loop ([times '()] [allocations '()] [total 0.0])
    (if (and (>= (length times) 10) (>= total 1000.0))
        (values (median times) (median allocations))
        (let* ([a0 (allocated)]
               [t0 (now-ms)])
          (thunk)
          (let ([t (- (now-ms) t0)]
                [a (- (allocated) a0)])
            (loop (cons t times) (cons a allocations) (+ total t)))))))

(for-each
  (lambda (path)
    (let* ([bytes (file-bytes path)]
           [thunk
            (cond
              [(string=? mode "tree") (lambda () (read-xml bytes))]
              [(string=? mode "events") (lambda () (events bytes))]
              [(string=? mode "port")
               (lambda () (call-with-port (open-file-input-port path) events))]
              [else (errorf 'measure "unknown mode ~a" mode)])])
      (let-values ([(ms allocated) (time-runs thunk)])
        (printf "~a ~a ~a\n" (bytevector-length bytes) ms allocated))))
  files)
