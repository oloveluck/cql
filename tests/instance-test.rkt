#lang racket/base

;;; instance-test.rkt — an instance of a model's class written in a library (`FHIR.Coding { … }`).
;;; Found from Python: `[Observation: code ~ ToConcept(Coding { system: 'http://loinc.org', code:
;;; '4548-4' })]` answered no observation for a patient who has one, without a word. Two things:
;;; a property of such an instance read as null (so FHIRHelpers made a Concept of no code from a
;;; well-written `FHIR.Coding { system: FHIR.uri { value: … } }` too), and a System value given
;;; for an element that is a class of the model was taken as it stood (the reference translator
;;; refuses it: a model's conversions go from its types to System's, not back).

(require rackunit racket/string
         (only-in fhir/result/result ok? ok-value err? err-error)
         (only-in "../parser/parse.rkt" parse-cql)
         (only-in "../compile.rkt" compile-library)
         (only-in "../error.rkt" cql-error-message)
         (only-in "../run.rkt" evaluate-library)
         (only-in "../value.rkt" render))

(define head "library T version '1'\nusing FHIR version '4.0.1'\ninclude FHIRHelpers version '4.0.1'\ncontext Patient\n")
(define ann (hasheq 'resourceType "Patient" 'id "ann"))
(define a1c (hasheq 'resourceType "Observation" 'id "a1" 'status "final" 'subject (hasheq 'reference "Patient/ann")
                    'code (hasheq 'coding (list (hasheq 'system "http://loinc.org" 'code "4548-4")))))
(define (answers body) (evaluate-library (ok-value (parse-cql (string-append head body))) (list ann a1c)))

;; an instance's elements are read, through every step of a path
(define written "FHIR.Coding { system: FHIR.uri { value: 'http://loinc.org' }, code: FHIR.code { value: '4548-4' } }")
(let ([r (answers (string-append "define \"System\": (" written ").system.value\n"
                                 "define \"Concept\": ToConcept(" written ")\n"
                                 "define \"Found\": [Observation: code ~ ToConcept(" written ")]\n"
                                 "define \"Written\": " written "\n"))])
  (check-equal? (hash-ref r "System") "http://loinc.org")
  (check-equal? (render (hash-ref r "Concept")) "Concept{Code '4548-4' from http://loinc.org}")
  (check-equal? (length (hash-ref r "Found")) 1)
  ;; and it prints as it is written, not as a Racket struct
  (check-equal? (render (hash-ref r "Written")) "Coding{code: code{value: 4548-4}, system: uri{value: http://loinc.org}}"))

;; a System value where the element is a class of the model: a translation error that says what to write
(let ([c (compile-library (ok-value (parse-cql (string-append head "define \"C\": Coding { system: 'http://loinc.org', code: '4548-4' }\n"))))])
  (check-true (err? c))
  (check-regexp-match #rx"Coding[.]system is a uri, but the value given is a String: write system: uri { value: … }"
                      (cql-error-message (err-error c))))
;; System classes take System values, as ever
(check-equal? (render (hash-ref (answers "define \"C\": Code { system: 'http://loinc.org', code: '4548-4' }\n") "C"))
              "Code '4548-4' from http://loinc.org")
;; and a retrieve filtered by one, which is the shorter way to ask for a code (the guide says so)
(check-equal? (length (hash-ref (answers "define \"Found\": [Observation: code ~ Code { system: 'http://loinc.org', code: '4548-4' }]\n") "Found")) 1)
