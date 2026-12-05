#lang racket/base

;;; code-index-test.rkt — a code-filtered retrieve answered from the class's records grouped by code
;;; (interp.rkt `code-groups`, `current-code-index?`) is the retrieve that filters every record.
;;;
;;; Over the eCQM corpus (every definition of each measure's library over each of its 76 test
;;; patients) and the QI-Core corpus (190 MADiE cases' populations), evaluated with the index and
;;; without it: the same outcome everywhere, value or error. No corpus patient has a retrieve whose
;;; records fall in two code groups, so a constructed patient does: records of several codes
;;; interleaved, two codings on one record, none on another, a value set and a concept of two codes.

(require rackunit racket/runtime-path
         (only-in cql/interp current-code-index?)
         (only-in cql/parser/parse parse-cql)
         (only-in cql/run evaluate-library)
         (only-in fhir/result/result ok-value)
         "measure-harness.rkt"
         "qicore-measure-harness.rkt")

(define-runtime-path ecqm "vendor/ecqm")
(define-runtime-path qicore "vendor/qicore-2024")

(define (both thunk)
  (values (parameterize ([current-code-index? #t]) (thunk))
          (parameterize ([current-code-index? #f]) (thunk))))

(test-case "eCQM definitions: the same with and without the index"
  (define-values (indexed filtered) (both (lambda () (measure-corpus-definitions ecqm))))
  (check-equal? (length indexed) 76)
  (for ([i (in-list indexed)] [f (in-list filtered)])
    (check-equal? (car i) (car f))
    (check-equal? (cdr i) (cdr f) (format "~a" (car i))))
  (printf "code index: ~a eCQM definitions the same both ways\n"
          (for/sum ([i (in-list indexed)]) (hash-count (cdr i)))))

(test-case "QI-Core cases: the same populations with and without the index"
  (define-values (indexed filtered) (both (lambda () (run-qicore-measures qicore))))
  (check-equal? (length indexed) 190)
  (for ([i (in-list indexed)] [f (in-list filtered)])
    (check-equal? (list (qicore-case-actual i) (qicore-case-error i))
                  (list (qicore-case-actual f) (qicore-case-error f))
                  (format "~a ~a" (qicore-case-measure i) (qicore-case-name i))))
  (printf "code index: ~a QI-Core cases the same both ways\n" (length indexed)))

;; ---- a patient whose retrieves match several code groups -------------------------------------
(define head (string-append "library T version '1'\nusing FHIR version '4.0.1'\ninclude FHIRHelpers version '4.0.1'\n"
                            "codesystem \"L\": 'http://loinc.org'\n"
                            "valueset \"Labs\": 'http://example.org/ValueSet/labs'\n"
                            "code \"A\": '1' from \"L\"\ncode \"B\": '2' from \"L\"\n"
                            "concept \"AB\": { \"A\", \"B\" }\ncontext Patient\n"
                            "define \"By concept\": [Observation: \"AB\"]\n"
                            "define \"By value set\": [Observation: \"Labs\"]\n"
                            "define \"By code\": [Observation: code ~ \"B\"]\n"))
(define (obs id . codes)
  (hasheq 'resourceType "Observation" 'id id 'status "final" 'subject (hasheq 'reference "Patient/p")
          'code (hasheq 'coding (for/list ([c (in-list codes)]) (hasheq 'system "http://loinc.org" 'code c)))))
(define records
  (list (hasheq 'resourceType "Patient" 'id "p")
        (obs "o1" "1") (obs "o2" "2") (obs "o3" "3") (obs "o4" "1") (obs "o5" "3" "2") (obs "o6")
        (hasheq 'resourceType "Observation" 'id "o7" 'subject (hasheq 'reference "Patient/p") 'code (hasheq 'text "no coding"))
        (obs "o8" "2")))
(define labs (hasheq 'resourceType "ValueSet" 'url "http://example.org/ValueSet/labs"
                     'expansion (hasheq 'contains (list (hasheq 'system "http://loinc.org" 'code "2")
                                                        (hasheq 'system "http://loinc.org" 'code "3")))))
(define (ids-of answers)
  (for/hash ([(k v) (in-hash answers)])
    (values k (for/list ([r (in-list v)]) (hash-ref (model-node-data r) 'id)))))
(require (only-in cql/value model-node-data))
(test-case "a constructed patient: several code groups, in the records' order"
  (define (run) (ids-of (evaluate-library (ok-value (parse-cql head)) records #:valuesets (list labs))))
  (define-values (indexed filtered) (both run))
  (check-equal? indexed filtered)
  (check-equal? (hash-ref indexed "By concept") '("o1" "o2" "o4" "o5" "o8"))
  (check-equal? (hash-ref indexed "By value set") '("o2" "o3" "o5" "o8"))
  (check-equal? (hash-ref indexed "By code") '("o2" "o5" "o8")))
