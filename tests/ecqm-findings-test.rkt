#lang racket/base

;;; ecqm-findings-test.rkt — what holding measure evaluation to the published eCQM test cases found
;;; in the ENGINE and the TRANSLATOR (fhir-examples' ecosystem/ecqm-cases.rkt: 3,509 cases of 71
;;; measures; 2,906 the same as first measured). Each case here fails without its fix.
;;;   - a query's `return` is distinct unless it says `all` (ELM's ReturnClause; CQL's `return`)
;;;   - a query whose sources are all single values answers one value
;;;   - a retrieve by a profile keeps the records that hold what the profile FIXES (QI-Core's
;;;     request and its request not to do: model/profile-pins.rkt)
;;;   - a property of a value typed as a CHOICE of classes is read through the classes' mapping
;;;   - a mapped element of a LIST is each item's (QI-Core's Timing.event)
;;;   - Avg and Median of Quantities are Quantities (they raised "not numeric": CPG's metrics)
;;;   - an arithmetic operator between two choices reads each as the reference translator does
;;; The algebra's own cases are in its modules (interp/interval.rkt: a precision on overlaps, meets,
;;; starts, ends; the bounds of an interval closed at nothing; interp/compare.rkt: a calendar word
;;; as a unit, the de-duplication by key).

(require rackunit racket/runtime-path racket/file racket/list
         (only-in cql/parser/parse parse-cql)
         cql/run
         (only-in cql/interp current-elm-evaluator)
         (only-in cql/value cql-null?)
         (only-in fhir/result/result ok-value))

(define-runtime-path libdir "vendor/qicore-2024/elm-corpus/ecqm-content-qicore-2024")
(define (res n _v) (let ([f (build-path libdir (format "~a.cql" n))]) (and (file-exists? f) (ok-value (parse-cql (file->string f))))))
(define (lib text) (ok-value (parse-cql text)))
(define (run text [resources (list (hasheq 'resourceType "Patient" 'id "p"))])
  (load-runtime-library (lib text) #:resolver res #:data (resources->data resources) #:valuesets (valuesets->terminology '())))

;; ---- queries -----------------------------------------------------------------------------------------
(define queries
  (string-append
   "library Q\n"
   "define Plain: ({1, 1, 2}) X\n"                                  ; no return: the source's items
   "define Returned: ({1, 1, 2}) X return X\n"
   "define ReturnedAll: ({1, 1, 2}) X return all X\n"
   "define Pairs: from ({1, 2}) X, ({1, 2}) Y return X\n"           ; four rows, two values
   "define PairsAll: from ({1, 2}) X, ({1, 2}) Y return all X\n"
   "define Tuples: from ({1, 2}) X, ({1, 2}) Y let Z: X + Y where Z > 0 return Tuple { a: X } sort by a\n"
   "define Singles: from (1) X, (2) Y return X + Y\n"               ; every source one value: one value
   "define SinglesWhere: from (1) X, (2) Y where X > Y return X\n"
   "define OneList: from (1) X, ({2, 3}) Y return X + Y\n"))

(for ([evaluator (in-list '(tiered tree compiled ir))])
  (test-case (format "a query's results (~a)" evaluator)
    (parameterize ([current-elm-evaluator evaluator])
      (define rl (run queries))
      (check-equal? (rlib-value rl "Plain") '(1 1 2))
      (check-equal? (rlib-value rl "Returned") '(1 2))
      (check-equal? (rlib-value rl "ReturnedAll") '(1 1 2))
      (check-equal? (rlib-value rl "Pairs") '(1 2))
      (check-equal? (rlib-value rl "PairsAll") '(1 1 2 2))
      (check-equal? (length (rlib-value rl "Tuples")) 2)
      (check-equal? (rlib-value rl "Singles") 3)
      (check-true (cql-null? (rlib-value rl "SinglesWhere")))
      (check-equal? (rlib-value rl "OneList") '(3 4)))))

;; ---- aggregates of quantities ---------------------------------------------------------------------------
(test-case "Avg and Median of Quantities are Quantities"
  (define rl (run (string-append "library A
"
                                 "define Mean: Avg({1 'kg', 3 'kg', null}) = 2 'kg'
"
                                 "define MiddleOdd: Median({3 'kg', 1 'kg', 2 'kg'}) = 2 'kg'
"
                                 "define MiddleEven: Median({4 'kg', 1 'kg', 2 'kg', 3 'kg'}) = 2.5 'kg'
"
                                 "define Numbers: Avg({1.0, 2.0}) = 1.5 and Median({1.0, 2.0, 9.0}) = 2.0
"
                                 "define Nothing: Avg(List<Quantity>{})
")))
  (for ([name (in-list '("Mean" "MiddleOdd" "MiddleEven" "Numbers"))]) (check-equal? (rlib-value rl name) #t name))
  (check-true (cql-null? (rlib-value rl "Nothing"))))

;; ---- two choices under an arithmetic operator -----------------------------------------------------------
;; `A.value - B.value`, each an Observation's value: the reference translator reads each as the
;; operator's first overload both can be cast to (Integer), so quantities give null; said as a
;; warning by the translator. The cast says which is meant.
(test-case "an arithmetic operator between two choices"
  (define (weight id value) (hash-set (hasheq 'resourceType "Observation" 'id id 'status "final" 'subject (hasheq 'reference "Patient/p")
                                              'code (hasheq 'text "w"))
                                      (car value) (cdr value)))
  (define text (string-append "library C
using FHIR version '4.0.1'
include FHIRHelpers version '4.0.1'
context Patient
"
                              "define First: First([Observation] O sort by id.value)
"
                              "define Last: Last([Observation] O sort by id.value)
"
                              "define Bare: Last.value - First.value
"
                              "define Cast: (Last.value as Quantity) - (First.value as Quantity) = 2 'kg'
"))
  (define (kg n) (cons 'valueQuantity (hasheq 'value n 'unit "kg" 'system "http://unitsofmeasure.org" 'code "kg")))
  (define patient (hasheq 'resourceType "Patient" 'id "p"))
  (define quantities (run text (list patient (weight "a" (kg 70)) (weight "b" (kg 72)))))
  (check-true (cql-null? (rlib-value quantities "Bare")))
  (check-equal? (rlib-value quantities "Cast") #t)
  (define integers (run text (list patient (weight "a" (cons 'valueInteger 70)) (weight "b" (cons 'valueInteger 72)))))
  (check-equal? (rlib-value integers "Bare") 2))

;; ---- a profile's fixed values, a choice of classes, a list's mapped element ------------------------------
(define (request id [more (hasheq)])
  (for/fold ([h (hasheq 'resourceType "MedicationRequest" 'id id 'status "active" 'intent "order"
                        'subject (hasheq 'reference "Patient/p")
                        'medicationCodeableConcept (hasheq 'coding (list (hasheq 'system "http://example.org/m" 'code "m1"))))])
            ([(k v) (in-hash more)])
    (hash-set h k v)))
(define records
  (list (hasheq 'resourceType "Patient" 'id "p")
        (request "asked")
        (request "asked-false" (hasheq 'doNotPerform #f))
        (request "not-asked" (hasheq 'doNotPerform #t 'status "completed"))
        (request "not-asked-active" (hasheq 'doNotPerform #t))       ; the profile fixes `completed`: neither
        (hasheq 'resourceType "ServiceRequest" 'id "s" 'status "active" 'intent "order" 'authoredOn "2025-02-01T08:00:00Z"
                'subject (hasheq 'reference "Patient/p")
                'code (hasheq 'coding (list (hasheq 'system "http://example.org/c" 'code "c1"))))
        (hasheq 'resourceType "Procedure" 'id "pr" 'status "completed" 'performedDateTime "2025-02-02T08:00:00Z"
                'subject (hasheq 'reference "Patient/p")
                'code (hasheq 'coding (list (hasheq 'system "http://example.org/c" 'code "c1"))))
        (request "timed"
                 (hasheq 'dosageInstruction
                         (list (hasheq 'timing (hasheq 'event (list "2025-03-01T08:00:00Z" "2025-03-02T08:00:00Z"))))))))

(define (qicore version)
  (string-append
   "library P version '1'\nusing QICore version '" version "'\ninclude FHIRHelpers version '4.4.000'\ncontext Patient\n"
   "define Asked: [MedicationRequest] M return M.id\n"
   "define NotAsked: [MedicationNotRequested] M return M.id\n"
   "define Statuses: ([ServiceRequest] union [Procedure]) X return X.status\n"
   "define Active: ([ServiceRequest] union [Procedure]) X where X.status in { 'active', 'completed' } return X.id\n"
   "define Events: flatten ([MedicationRequest] M where M.id = 'timed' return M.dosageInstruction.timing.event)\n"))

(test-case "QI-Core 4.1.1: a retrieve keeps what its profile fixes"
  (define rl (run (qicore "4.1.1") records))
  ;; qicore-medicationrequest fixes doNotPerform to false (absent is no claim to the contrary)
  (check-equal? (sort (rlib-value rl "Asked") string<?) '("asked" "asked-false" "timed"))
  ;; qicore-mednotrequested fixes doNotPerform to true and status to completed
  (check-equal? (rlib-value rl "NotAsked") '("not-asked"))
  ;; a property both classes of a choice have, each mapped the same way, is read through the mapping
  (check-equal? (sort (rlib-value rl "Statuses") string<?) '("active" "completed"))
  (check-equal? (sort (rlib-value rl "Active") string<?) '("pr" "s"))
  ;; a list's mapped element is each item's
  (check-equal? (length (flatten (rlib-value rl "Events"))) 2))
