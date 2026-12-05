#lang racket/base
;;; property-reader-test.rkt — a property read by the reader a Property node keeps
;;; (representation.rkt `node-property-reader`: the element's reading resolved once for the last class
;;; it read) is the property `node-property` reads (`read-property`, the reference).
;;;
;;; Over every record of the vendored test patients — FHIR (the eCQM and QI-Core cases) and QDM
;;; (cqm-models patients: declared element keys, a type prefix, profiles by a present element) —
;;; walked to four levels through every element of each node's class, one reader per element name
;;; shared by every node (so its cache meets classes in turn), and over copies of each record with
;;; one element changed to every shape `wrap` reads specially: null, an empty list, a list of two,
;;; a list in a list, a string, a number, a boolean, an object naming its own class.

(require rackunit racket/list json
         (only-in cql/model/modelinfo find-model model-class class-info-elements class-info-base)
         (only-in cql/representation record->node node-property node-property-reader)
         (only-in cql/value model-node? model-node-model model-node-type model-node-data)
         (only-in cql/cqm cqm-patient-records))

(define (json-files dir)
  (for*/list ([f (in-directory dir)] #:when (regexp-match? #rx"[.]json$" f)
              [j (in-value (with-handlers ([exn:fail? (lambda (_) #f)]) (call-with-input-file f read-json)))]
              #:when (hash? j))
    j))
(define (bundle-records j)
  (if (equal? (hash-ref j 'resourceType #f) "Bundle")
      (for/list ([e (in-list (hash-ref j 'entry '()))] #:when (hash? (hash-ref e 'resource #f))) (hash-ref e 'resource))
      (list j)))

;; element-names : model class -> (listof string)   the class's elements and its bases'
(define (element-names m type)
  (let loop ([t type] [acc '()])
    (define ci (and t (model-class m t)))
    (if ci (loop (class-info-base ci) (append acc (hash-keys (class-info-elements ci)))) (remove-duplicates acc))))

;; outcome : thunk -> (list 'value v) | (list 'error message)
(define (outcome th)
  (with-handlers ([exn:fail? (lambda (e) (list 'error (exn-message e)))]) (list 'value (th))))

(define readers (make-hash))     ; element name -> the one reader all nodes share
(define (reader name) (hash-ref! readers name (lambda () (node-property-reader name))))
(define compared 0)
(define differ '())

;; walk! : CqlValue depth -> void   compare every element of a node, then walk into what it read
(define (walk! v depth)
  (cond
    [(list? v) (for ([x (in-list v)]) (walk! x depth))]
    [(and (model-node? v) (> depth 0))
     (for ([name (in-list (element-names (model-node-model v) (model-node-type v)))])
       (define fast (outcome (lambda () ((reader name) v))))
       (define ref (outcome (lambda () (node-property v name))))
       (set! compared (add1 compared))
       (unless (equal? fast ref) (set! differ (cons (list (model-node-type v) name fast ref) differ)))
       (when (eq? (car ref) 'value) (walk! (cadr ref) (sub1 depth))))]
    [else (void)]))

;; mutants : model record -> (listof record)   the record with one of its keys changed
(define (mutants r)
  (for*/list ([k (in-list (hash-keys r))] #:unless (memq k '(resourceType _type))
              [v (in-list (list 'null '() (list (hash-ref r k) (hash-ref r k)) (list (list (hash-ref r k)))
                                "text" 7 #t (hasheq 'resourceType "Basic" 'id "b" '_type "QDM::Diagnosis")))])
    (hash-set r k v)))

(define (check-model! m records label)
  (for ([r (in-list records)])
    (walk! (record->node m r) 4)
    (for ([x (in-list (mutants r))]) (walk! (record->node m x) 2)))
  (printf "property reader, ~a: ~a records, ~a property reads compared\n" label (length records) compared))

(define fhir (find-model "FHIR" "4.0.1"))
(define fhir-records
  (append* (map bundle-records (append (json-files (collection-file-path "tests/vendor/ecqm" "cql"))
                                       (json-files (collection-file-path "tests/vendor/qicore-2024/tests" "cql"))))))
(define qdm (find-model "QDM" "5.5"))
(define qdm-records
  (append* (for/list ([j (in-list (json-files (collection-file-path "tests/vendor/qdm/patients" "cql")))])
             (with-handlers ([exn:fail? (lambda (_) '())]) (cqm-patient-records j)))))

(test-case "the reader a Property node keeps reads what read-property reads"
  (check-true (> (length fhir-records) 1000))
  (check-true (> (length qdm-records) 100))
  (check-model! fhir fhir-records "FHIR")
  (check-model! qdm qdm-records "QDM")
  (for ([d (in-list (take differ (min 5 (length differ))))]) (printf "  differs: ~s\n" d))
  (check-equal? (length differ) 0))
