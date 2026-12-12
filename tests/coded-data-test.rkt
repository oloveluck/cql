#lang racket/base

;;; coded-data-test.rkt — a retrieve answered by asking the data for the records that hold its codes
;;; (interp.rkt `coded-data`, `asked-by-code`: a store's search index) is the retrieve that reads the
;;; class's records and filters them.
;;;
;;; The corpora's data is read as CodedData three ways (`current-data-reading`), each a lawful
;;; answer to "the records with one of these codes at the property, and possibly others":
;;;   narrow   the records whose JSON holds one of the codes as a string anywhere (what an index
;;;            by code answers, without the system);
;;;   whole    every record of the class;
;;;   declined never answered (#f): the class is read.
;;; Over the eCQM corpus (every definition of each measure's library over its 76 patients) and the
;;; QI-Core corpus (190 cases' populations) each gives what plain data gives, value or error. A
;;; constructed patient holds what the corpora do not: records of several codes interleaved (the
;;; answer keeps the records' order), a coding with no system, a record with no coding, a retrieve
;;; of the class with no codes after one with (the class is then read, and later retrieves filter
;;; it).

(require rackunit racket/runtime-path racket/list
         (only-in cql/interp coded-data current-data-reading)
         (only-in cql/parser/parse parse-cql)
         (only-in cql/run load-runtime-library rlib-value bundled-library resources->data valuesets->terminology)
         (only-in cql/value model-node-data)
         (only-in fhir/result/result ok-value)
         "measure-harness.rkt"
         "qicore-measure-harness.rkt")

(define-runtime-path ecqm "vendor/ecqm")
(define-runtime-path qicore "vendor/qicore-2024")

;; holds-code? : jsexpr (listof String) -> boolean   one of the codes is a string somewhere in it
(define (holds-code? j codes)
  (cond [(string? j) (and (member j codes) #t)]
        [(hash? j) (for/or ([v (in-hash-values j)]) (holds-code? v codes))]
        [(list? j) (for/or ([v (in-list j)]) (holds-code? v codes))]
        [else #f]))

(define asked (box 0))        ; how many retrieves were answered by code
;; reading : 'narrow|'whole|'declined -> (Data -> Data)
(define ((reading how) data)
  (define (all type m) (if (procedure-arity-includes? data 2) (data type m) (data type)))
  (coded-data data
              (lambda (type property codes m)
                (case how
                  [(declined) #f]
                  [else (set-box! asked (add1 (unbox asked)))
                        (define records (all type m))
                        (if (eq? how 'whole) records (filter (lambda (r) (holds-code? r codes)) records))]))))

(define (read-as how thunk) (parameterize ([current-data-reading (and how (reading how))]) (thunk)))

(test-case "eCQM definitions: asked by code as read whole"
  (define plain (read-as #f (lambda () (measure-corpus-definitions ecqm))))
  (check-equal? (length plain) 76)
  (for ([how '(narrow whole declined)])
    (set-box! asked 0)
    (define coded (read-as how (lambda () (measure-corpus-definitions ecqm))))
    (for ([p (in-list plain)] [c (in-list coded)])
      (check-equal? (car c) (car p))
      (check-equal? (cdr c) (cdr p) (format "~a, ~a" (car p) how)))
    (unless (eq? how 'declined) (check-true (> (unbox asked) 500) (format "~a retrieves asked by code" (unbox asked))))
    (printf "coded data (~a): ~a eCQM definitions the same as read whole; ~a retrieves answered by code\n"
            how (for/sum ([p (in-list plain)]) (hash-count (cdr p))) (unbox asked))))

(test-case "QI-Core cases: the same populations asked by code"
  (define plain (read-as #f (lambda () (run-qicore-measures qicore))))
  (check-equal? (length plain) 190)
  (for ([how '(narrow whole)])
    (define coded (read-as how (lambda () (run-qicore-measures qicore))))
    (for ([p (in-list plain)] [c (in-list coded)])
      (check-equal? (list (qicore-case-actual c) (qicore-case-error c))
                    (list (qicore-case-actual p) (qicore-case-error p))
                    (format "~a ~a, ~a" (qicore-case-measure p) (qicore-case-name p) how)))
    (printf "coded data (~a): ~a QI-Core cases the same as read whole\n" how (length plain))))

;; ---- a constructed patient -------------------------------------------------------------------
(define head (string-append "library T version '1'\nusing FHIR version '4.0.1'\ninclude FHIRHelpers version '4.0.1'\n"
                            "codesystem \"L\": 'http://loinc.org'\n"
                            "valueset \"Labs\": 'http://example.org/ValueSet/labs'\n"
                            "valueset \"Missing\": 'http://example.org/ValueSet/missing'\n"
                            "code \"A\": '1' from \"L\"\ncode \"B\": '2' from \"L\"\n"
                            "concept \"AB\": { \"A\", \"B\" }\ncontext Patient\n"
                            "define \"By concept\": [Observation: \"AB\"]\n"
                            "define \"By value set\": [Observation: \"Labs\"]\n"
                            "define \"By code\": [Observation: code ~ \"B\"]\n"
                            "define \"First B\": First([Observation: \"B\"])\n"
                            "define \"Every\": [Observation]\n"
                            "define \"After every\": [Observation: \"A\"]\n"
                            "define \"Unavailable\": [Observation: \"Missing\"]\n"))
(define (obs id . codes)
  (hasheq 'resourceType "Observation" 'id id 'status "final" 'subject (hasheq 'reference "Patient/p")
          'code (hasheq 'coding (for/list ([c (in-list codes)]) (hasheq 'system "http://loinc.org" 'code c)))))
(define records
  (list (hasheq 'resourceType "Patient" 'id "p")
        (obs "o1" "1") (obs "o2" "2") (obs "o3" "3") (obs "o4" "1") (obs "o5" "3" "2") (obs "o6")
        (hasheq 'resourceType "Observation" 'id "o7" 'subject (hasheq 'reference "Patient/p") 'code (hasheq 'text "no coding"))
        ;; a coding with no system holds the code in any system; one of another system does not
        (hasheq 'resourceType "Observation" 'id "o8" 'subject (hasheq 'reference "Patient/p")
                'code (hasheq 'coding (list (hasheq 'code "2"))))
        (hasheq 'resourceType "Observation" 'id "o9" 'subject (hasheq 'reference "Patient/p")
                'code (hasheq 'coding (list (hasheq 'system "http://example.org/other" 'code "2"))))))
(define labs (hasheq 'resourceType "ValueSet" 'url "http://example.org/ValueSet/labs"
                     'expansion (hasheq 'contains (list (hasheq 'system "http://loinc.org" 'code "2")
                                                        (hasheq 'system "http://loinc.org" 'code "3")))))
(define library (ok-value (parse-cql head)))
;; answers : -> (hash name -> ids | error message)   the definitions of ONE evaluation, in this
;; order (so the class is read whole between two retrieves by code); one of them fails
(define (answers)
  (define rl (load-runtime-library library #:resolver bundled-library #:data (resources->data records)
                                   #:valuesets (valuesets->terminology (list labs))))
  (for/hash ([name '("By concept" "By value set" "By code" "First B" "Every" "After every" "Unavailable")])
    (values name
            (with-handlers ([(lambda (e) #t) (lambda (e) (if (exn? e) (exn-message e) (format "~a" e)))])
              (define v (rlib-value rl name))
              (cond [(list? v) (for/list ([r (in-list v)]) (hash-ref (model-node-data r) 'id))]
                    [else (hash-ref (model-node-data v) 'id)])))))

(test-case "a constructed patient: the records' order, a coding with no system, the class read after"
  (define plain (read-as #f answers))
  (check-equal? (hash-ref plain "By concept") '("o1" "o2" "o4" "o5" "o8"))
  (check-equal? (hash-ref plain "By code") '("o2" "o5" "o8"))
  (check-equal? (hash-ref plain "First B") "o2")
  (check-true (string? (hash-ref plain "Unavailable")))          ; a value set that is not available is an error
  (for ([how '(narrow whole declined)])
    (check-equal? (read-as how answers) plain (format "~a" how))))
