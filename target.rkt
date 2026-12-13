#lang racket/base

;;; target.rkt — the two guides this package implements operations and extensions of, as codegen
;;; targets (fhir/codegen/guide): what each guide's package states is GENERATED into guides/, and
;;; the hand-written code (operations.rkt, fhir-values.rkt, scoring.rkt, measure.rkt) names an
;;; OperationDefinition or an extension through those modules — no copy of a definition, no url
;;; typed by hand.
;;;
;;;   racket -l cql/target          regenerate guides/ from the packages (fhir-spec)
;;;   racket -l cql/target check    say which committed files differ from a fresh generation
;;;
;;;   guides/cql/    "Using CQL with FHIR" (hl7.fhir.uv.cql 2.0.0): Library/$evaluate and $cql; the
;;;                  extensions its profiles use (cqf-cqlType, cqf-isEmptyList, cqf-isEmptyTuple,
;;;                  data-absent-reason …), read from the R4 core package and the extensions
;;;                  package the guide declares (5.2.0)
;;;   guides/cqfm/   Quality Measures (hl7.fhir.us.cqfmeasures 5.0.0): the cqfm-* extensions a
;;;                  Measure states its scoring with. Its own extensions package (5.1.0) is not
;;;                  among the inputs: 5.2.0 is read for the others it uses, and says so in each
;;;                  entry's package.

(require racket/list
         fhir/codegen/guide
         (only-in fhir/spec-package spec-package-path))

(provide targets target-cql-guide target-quality-measures)

(define (in-spec file) (lambda () (spec-package-path file)))
(define bases
  (list (cons (in-spec "hl7.fhir.r4.core.tgz") "hl7.fhir.r4.core")
        (cons (in-spec "inputs/hl7.fhir.uv.extensions.r4-5.2.0.tgz") "hl7.fhir.uv.extensions.r4")))

(define check "racket -l cql/target check")

(define target-cql-guide
  (guide-target 'cql-guide (in-spec "inputs/hl7.fhir.uv.cql-2.0.0.tgz") "hl7.fhir.uv.cql" bases
                '("guides" "cql") "cql" #f
                ;; written on a Quantity whose decimal would lose digits as a JSON number (the
                ;; guide's mapping of CQL values is silent there: fhir-values.rkt)
                '("http://hl7.org/fhir/StructureDefinition/quantity-precision")
                check
                ;; the codes of an OperationOutcome the two operations answer with
                #:codes '("http://hl7.org/fhir/ValueSet/issue-type"
                          "http://hl7.org/fhir/ValueSet/issue-severity")))

(define target-quality-measures
  (guide-target 'quality-measures (in-spec "hl7.fhir.us.cqfmeasures-5.0.0.tgz") "hl7.fhir.us.cqfmeasures" bases
                '("guides" "cqfm") "cql" #f
                ;; a supplemental data Observation says its Measure with it (the guide's
                ;; "Measure Conformance", individual reports)
                ;; and the newer spelling of cqfm-criteriaReference, which the extensions package
                ;; defines (scoring.rkt reads either)
                '("http://hl7.org/fhir/StructureDefinition/cqf-measureInfo"
                  "http://hl7.org/fhir/StructureDefinition/cqf-criteriaReference")
                check
                ;; the codes a report, a requirements Library and a gaps document are written with
                #:codes '("http://hl7.org/fhir/ValueSet/measure-report-type"
                          "http://hl7.org/fhir/ValueSet/measure-report-status"
                          "http://hl7.org/fhir/ValueSet/measure-population"
                          "http://hl7.org/fhir/ValueSet/observation-status"
                          "http://hl7.org/fhir/ValueSet/list-status"
                          "http://hl7.org/fhir/ValueSet/list-mode"
                          "http://hl7.org/fhir/ValueSet/composition-status"
                          "http://hl7.org/fhir/ValueSet/publication-status"
                          "http://hl7.org/fhir/ValueSet/library-type"
                          "http://hl7.org/fhir/ValueSet/bundle-type"
                          "http://hl7.org/fhir/ValueSet/issue-type"
                          "http://hl7.org/fhir/ValueSet/issue-severity")))

(define targets (list target-cql-guide target-quality-measures))

(module+ main
  (define check? (member "check" (vector->list (current-command-line-arguments))))
  (cond
    [check?
     (define drift (append-map check-guide targets))
     (cond [(null? drift) (printf "check: cql/guides is up to date.\n")]
           [else (eprintf "check: ~a generated file(s) differ from a fresh generation — run `racket -l cql/target`:\n" (length drift))
                 (for ([f (in-list drift)]) (eprintf "  ~a\n" f))
                 (exit 1)])]
    [else (for-each generate-guide targets)]))
