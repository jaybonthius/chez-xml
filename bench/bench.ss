(define arguments (command-line-arguments))
(define scheme (car arguments))
(define files (cdr arguments))

(define (lines-of command)
  (let-values ([(to-stdin from-stdout from-stderr pid)
                (open-process-ports command (buffer-mode block) (native-transcoder))])
    (close-port to-stdin)
    (let loop ([lines '()])
      (let ([line (get-line from-stdout)])
        (if (eof-object? line)
            (let ([errors (get-string-all from-stderr)])
              (unless (eof-object? errors) (display errors (current-error-port)))
              (reverse lines))
            (loop (cons line lines)))))))

(define quoted (format "~{ '~a'~}" files))

(define (numbers line)
  (let ([port (open-input-string line)])
    (let loop ([out '()])
      (let ([x (read port)])
        (if (eof-object? x) (reverse out) (loop (cons x out)))))))

;; Each level runs in a process of its own, as optimize-level applies to the
;; libraries a process compiles.
(define (measure level mode)
  (map numbers (lines-of (format "~a -q --script bench/measure.ss ~a ~a~a" scheme level mode quoted))))

(define (ms x) (format "~,2f" x))

(define results
  (map (lambda (mode) (cons (measure 2 mode) (measure 3 mode))) '("tree" "events" "port")))

(define reference (map numbers (lines-of (format "python3 bench/expat.py~a" quoted))))

(printf "| file | KB | read | o2 ms | o2 MB/s | o2 alloc MB | o3 ms |\n|---|--:|---|--:|--:|--:|--:|\n")
(do ([i 0 (+ i 1)]) ((= i (length files)))
  (for-each
    (lambda (name result)
      (let ([a (list-ref (car result) i)] [b (list-ref (cdr result) i)])
        (printf "| ~a | ~a | ~a | ~a | ~a | ~,1f | ~a |\n" (path-last (list-ref files i))
          (quotient (car a) 1000) name (ms (cadr a)) (exact (round (/ (car a) (cadr a) 1000.0)))
          (/ (caddr a) 1e6) (ms (cadr b)))))
    '("tree" "events" "events from a port")
    results))

(printf "\n| file | Expat, no handlers ms | Expat, empty handlers ms | ElementTree ms |\n|---|--:|--:|--:|\n")
(for-each
  (lambda (file row)
    (printf "| ~a |~{ ~a |~}\n" (path-last file) (map ms row)))
  files reference)
