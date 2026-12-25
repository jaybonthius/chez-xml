#!chezscheme
;; A persistent AVL map with string keys. The keys come from the document,
;; and Chez's string hashes read only a few characters of a long string, so a
;; hashtable keyed by them can be filled with collisions.
(library (xml map)
  (export map-ref map-set)
  (import (chezscheme))

  (define-record-type node
    (sealed #t)
    (fields key value left right height))

  (define (height m) (if m (node-height m) 0))

  (define (join key value left right)
    (make-node key value left right (fx+ 1 (fxmax (height left) (height right)))))

  (define (balance key value left right)
    (let ([hl (height left)] [hr (height right)])
      (cond
        [(fx> hl (fx+ hr 1))
         (let ([ll (node-left left)] [lr (node-right left)])
           (if (fx>= (height ll) (height lr))
               (join (node-key left) (node-value left) ll (join key value lr right))
               (join (node-key lr) (node-value lr)
                 (join (node-key left) (node-value left) ll (node-left lr))
                 (join key value (node-right lr) right))))]
        [(fx> hr (fx+ hl 1))
         (let ([rl (node-left right)] [rr (node-right right)])
           (if (fx>= (height rr) (height rl))
               (join (node-key right) (node-value right) (join key value left rl) rr)
               (join (node-key rl) (node-value rl)
                 (join key value left (node-left rl))
                 (join (node-key right) (node-value right) (node-right rl) rr))))]
        [else (join key value left right)])))

  ;; The empty map is #f.
  (define (map-ref m key)
    (cond
      [(not m) #f]
      [(string<? key (node-key m)) (map-ref (node-left m) key)]
      [(string<? (node-key m) key) (map-ref (node-right m) key)]
      [else (node-value m)]))

  (define (map-set m key value)
    (cond
      [(not m) (make-node key value #f #f 1)]
      [(string<? key (node-key m))
       (balance (node-key m) (node-value m) (map-set (node-left m) key value) (node-right m))]
      [(string<? (node-key m) key)
       (balance (node-key m) (node-value m) (node-left m) (map-set (node-right m) key value))]
      [else (make-node key value (node-left m) (node-right m) (node-height m))])))
