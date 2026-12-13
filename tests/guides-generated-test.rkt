#lang racket/base

;;; guides-generated-test.rkt — guides/ is what the two guides' packages generate today, and the
;;; hand-written code names an extension or an OperationDefinition only through it.
;;;
;;; Two laws. (1) Each committed file of guides/ is byte for byte a fresh generation from the
;;; packages (fhir/codegen/guide `check-guide`); where a package is not installed the law is
;;; skipped with a note. (2) No hand-written module of the package's operations and value mapping
;;; holds the url of a StructureDefinition as text: a url is the catalogue's to state.

(require rackunit racket/list racket/string racket/file racket/runtime-path
         (only-in fhir/codegen/guide check-guide guide-target-package guide-target-bases)
         (only-in "../target.rkt" targets)
         (only-in "../guides/cql/operations.rkt" evaluate-definition cql-definition)
         (only-in "../guides/cql/extensions.rkt" ext:cqf-cqlType)
         (only-in "../guides/cqfm/extensions.rkt" ext:cqfm-scoring ext:cqf-measureInfo)
         (only-in fhir/kernel/extension-definition extension-definition-url extension-definition-types
                  extension-definition-parts extension-part-name))

(define-runtime-path here "..")

;; installed? : GuideTarget -> boolean   every package it reads is there
(define (installed? t)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (and (file-exists? ((guide-target-package t)))
         (for/and ([b (in-list (guide-target-bases t))]) (file-exists? ((car b)))))))

(test-case "guides/ is a fresh generation from the packages"
  (for ([t (in-list targets)])
    (cond [(installed? t) (check-equal? (check-guide t) '())]
          [else (printf "guides-generated-test: a package of this target is not installed; not checked\n")])))

(test-case "what the code reads is what the packages say"
  (check-equal? (hash-ref evaluate-definition 'code) "evaluate")
  (check-equal? (hash-ref cql-definition 'code) "cql")
  (check-equal? (extension-definition-url ext:cqf-cqlType) "http://hl7.org/fhir/StructureDefinition/cqf-cqlType")
  (check-equal? (extension-definition-types ext:cqfm-scoring) '("CodeableConcept"))
  (check-equal? (sort (map extension-part-name (extension-definition-parts ext:cqf-measureInfo)) string<?)
                '("groupId" "measure" "populationId")))

(test-case "no hand-written module states an extension's url"
  (for ([f (in-list '("fhir-values.rkt" "scoring.rkt" "measure.rkt" "operations.rkt"))])
    (define code (regexp-replace* #rx";[^\n]*" (file->string (build-path here f)) ""))   ; comments out
    (check-false (regexp-match? #rx"StructureDefinition/(cqfm?-|data-absent-reason|quantity-precision)" code) f)))
