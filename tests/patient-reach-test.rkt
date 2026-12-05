#lang racket/base
;;; patient-reach-test.rkt — a record's patients read from its JSON (representation.rkt's
;;; json-path-reader, run.rkt's patient-reach) are the patients the generic navigation reads.
;;;
;;; Over every record of the vendored test patients (the eCQM and QI-Core cases), and over copies of
;;; each with one relationship element changed to every shape the generic reading treats specially:
;;; null, an empty list, a list where one value is declared, a list in a list, a bare string, a
;;; number, an object naming its own class, a reference with no Patient in it.
(require rackunit racket/list racket/file json
         (only-in cql/model/modelinfo find-model model-relationships)
         (only-in cql/representation record-type-name)
         (submod cql/run reach))

(define m (find-model "FHIR" "4.0.1"))
(define fast (patient-reach m))
(define generic (patient-reach m #:read-json? #f))

(define records
  (for*/list ([dir (in-list (list (collection-file-path "tests/vendor/ecqm" "cql")
                                  (collection-file-path "tests/vendor/qicore-2024/tests" "cql")))]
              [f (in-directory dir)]
              #:when (regexp-match? #rx"[.]json$" f)
              [j (in-value (with-handlers ([exn:fail? (lambda (_) #f)]) (call-with-input-file f read-json)))]
              #:when (hash? j)
              [r (in-list (if (equal? (hash-ref j 'resourceType #f) "Bundle")
                              (for/list ([e (in-list (hash-ref j 'entry '()))]) (hash-ref e 'resource (hash)))
                              (list j)))]
              #:when (and (hash? r) (string? (hash-ref r 'resourceType #f))))
    r))

;; mutants : record -> (listof record)   the record with one relationship element changed
(define (mutants r)
  (define type (record-type-name m r))
  (define paths (if type (model-relationships m type "Patient") '()))
  (for*/list ([p (in-list paths)]
              #:unless (regexp-match? #rx"[.]" p)
              [v (in-list (list 'null '() (list (hasheq 'reference "Patient/x") (hasheq 'reference "Patient/y"))
                                (list (list (hasheq 'reference "Patient/x"))) "Patient/x" 7
                                (hasheq 'resourceType "Patient" 'id "x" 'reference "Patient/x")
                                (hasheq 'reference "Group/g") (hasheq 'display "no reference")))])
    (hash-set r (string->symbol p) v)))

(define all (append records (append-map mutants records)))
(test-case "every record's reach read from its JSON is the generic reading's"
  (check-true (> (length records) 1000) "the vendored records were found")
  (for ([r (in-list all)])
    (check-equal? (fast r) (generic r) (format "~a" (hash-ref r 'id #f)))))
(printf "patient reach: ~a records and ~a mutants, read both ways\n" (length records) (- (length all) (length records)))
