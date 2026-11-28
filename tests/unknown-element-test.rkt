#lang racket/base

;;; unknown-element-test.rkt — an element its class does not have is a translation error at the
;;; element, with the nearest name. Found from Python: `Patient.gendr`, `O.statu` and
;;; `Patient.name.famly` translated, and answered null (or nothing) for every patient — the one
;;; language of the family in which a misspelt element said nothing. The reference translator
;;; refuses it ("Member gendr not found for type Patient"); the 172 published libraries of the
;;; corpora hold none (their floors are where they were).

(require rackunit
         (only-in cql/support support)
         (only-in fhir/lang/support lang-support-diagnose)
         (only-in fhir/diagnostic diagnostic-message diagnostic-loc loc-line loc-column))

(define head "library T version '1'\nusing FHIR version '4.0.1'\ninclude FHIRHelpers version '4.0.1'\ncontext Patient\n")
;; problems : body -> (listof (list message line column))   as an editor shows them: each at the name
(define (problems body)
  (for/list ([d (in-list ((lang-support-diagnose support) (string-append head body) "T.cql"))])
    (list (diagnostic-message d) (loc-line (diagnostic-loc d)) (loc-column (diagnostic-loc d)))))

(check-equal? (problems "define \"A\": Patient.gendr\n")
              '(("in define \"A\": Patient has no element 'gendr' (did you mean `gender`?)" 5 21)))
;; through a query's alias, and through a list (a path's later step)
(check-equal? (problems "define \"B\": [Observation] O where O.statu = 'final'\n")
              '(("in define \"B\": Observation has no element 'statu' (did you mean `status`?)" 5 37)))
(check-equal? (problems "define \"C\": Patient.name.famly\n")
              '(("in define \"C\": HumanName has no element 'famly' (did you mean `family`?)" 5 26)))
;; what is there is read: an element of the class, one of a base class, a primitive's value, a
;; choice element, an interval's bounds, a tuple's elements
(check-equal? (problems (string-append "define \"D\": Patient.gender\n"
                                       "define \"E\": Patient.id\n"
                                       "define \"F\": Patient.birthDate.value\n"
                                       "define \"G\": [Observation] O return O.value\n"
                                       "define \"H\": [Encounter] E return E.period.start\n"
                                       "define \"I\": Interval[1, 3].low\n"
                                       "define \"J\": Tuple { a: 1 }.a\n"))
              '())
