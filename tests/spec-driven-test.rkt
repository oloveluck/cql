#lang racket/base

;;; tests/spec-driven-test.rkt — the family's first rule (the fhir repository's CLAUDE.md, "The
;;; rule: everything is spec driven"), held for the modules here that implement what FHIR and the
;;; measure guides state: they name published urls and codes through the generated modules
;;; (guides/, `racket -l cql/target`) and type none as text. The check is the foundation's
;;; (fhir/kernel/spec-driven: it reads each module's source); each exception is named with its reason.

(module+ test
  (require rackunit racket/list
           fhir/kernel/spec-driven fhir/kernel/code-set
           (prefix-in cqfm: cql/guides/cqfm/codes))

  (define issue-makers '(operation-error))
  ;; the sets of type names are left out: a type's name is checked by the type registry
  (define sets (filter (lambda (s) (not (member (code-set-name s) '("all-types" "resource-types")))) cqfm:code-sets))
  (define (held file allowed)
    (test-case file
      (check-equal? (literal-problems (collection-file-path file "cql") #:code-sets sets
                                      #:issue-types cqfm:codes:issue-type #:allowed allowed #:issue-makers issue-makers)
                    '())))

  (held "measure.rkt"
        '(("subject-list" . "a value of $evaluate-measure's `reportType` (the operation definition's own words), which coincides with a report type's code")
          ("http://terminology.hl7.org/CodeSystem/v3-ActCode"
           . "the system of CAREGAP, which the R4 core package's copy of the code system does not hold (no terminology package is vendored)")))
  (held "scoring.rkt" '(("boolean" . "a population basis: a FHIR type's name (the guide's cqfm-populationBasis takes any type)")))
  (held "operations.rkt" '()))
