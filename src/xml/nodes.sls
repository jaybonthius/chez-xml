#!chezscheme
(library (xml nodes)
  (export
    &xml make-xml-error xml-error? xml-error-offset
    make-xml-tag xml-tag? xml-tag-namespace xml-tag-name xml-tag-prefix xml-tag-attributes
    xml-tag-namespace-declarations
    make-xml-element xml-element? xml-element-children
    make-xml-attribute xml-attribute? xml-attribute-namespace xml-attribute-name
    xml-attribute-prefix xml-attribute-value
    make-xml-comment xml-comment? xml-comment-data
    make-xml-processing-instruction xml-processing-instruction?
    xml-processing-instruction-target xml-processing-instruction-data
    make-xml-doctype xml-doctype? xml-doctype-name xml-doctype-public-id xml-doctype-system-id
    xml-doctype-processing-instructions
    make-xml-document xml-document? xml-document-children xml-document-root
    xml-attribute-ref)
  (import (chezscheme))

  (define-condition-type &xml &error make-xml-error xml-error?
    (offset xml-error-offset))

  (define-record-type xml-tag
    (fields namespace name prefix attributes namespace-declarations))

  (define-record-type xml-element
    (parent xml-tag)
    (sealed #t)
    (fields children))

  (define-record-type xml-attribute
    (sealed #t)
    (fields namespace name prefix value))

  (define-record-type xml-comment
    (sealed #t)
    (fields data))

  (define-record-type xml-processing-instruction
    (sealed #t)
    (fields target data))

  (define-record-type xml-doctype
    (sealed #t)
    (fields name public-id system-id processing-instructions))

  (define-record-type xml-document
    (sealed #t)
    (fields children))

  (define (xml-document-root document)
    (unless (xml-document? document)
      (assertion-violationf 'xml-document-root "~s is not an XML document" document))
    (find xml-element? (xml-document-children document)))

  (define xml-attribute-ref
    (case-lambda
      [(tag name) (xml-attribute-ref tag #f name)]
      [(tag namespace name)
       (unless (xml-tag? tag)
         (assertion-violationf 'xml-attribute-ref "~s is not a tag or an element" tag))
       (unless (or (not namespace) (string? namespace))
         (assertion-violationf 'xml-attribute-ref "~s is not a namespace string or #f" namespace))
       (unless (string? name)
         (assertion-violationf 'xml-attribute-ref "~s is not a string" name))
       (let loop ([attributes (xml-tag-attributes tag)])
         (cond
           [(null? attributes) #f]
           [(let ([a (car attributes)])
              (and (string=? name (xml-attribute-name a))
                   (equal? namespace (xml-attribute-namespace a))))
            (xml-attribute-value (car attributes))]
           [else (loop (cdr attributes))]))])))
