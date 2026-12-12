#lang racket/base
;;; Two forms published libraries are written in, which this translator refused until the guides of
;;; fhir-examples' `ecosystem/` were translated whole (the fhir repository's
;;; docs/ecosystem-alignment-plan.md, phase C). Each is what the reference translator writes: read
;;; from the ELM the guides ship beside their CQL.
;;;
;;; 1. `context Immunization` (WHO's immunization measures): a context the model does not declare
;;;    but which is one of its classes. Its implicit definition is SingletonFrom([Immunization]).
;;; 2. A call into a library that declares NO model (CDC's OMTKLogic: System types only) with a
;;;    value of the caller's model: the caller's conversions apply to the argument.
(module+ test
  (require rackunit json racket/list
           fhir/result/result
           "../parser/parse.rkt" "../compile.rkt" "../elm/json.rkt" "../resolver.rkt" "../run.rkt")

  ;; statement : cql-text name [resolver] -> jsexpr   the ELM of one definition
  (define (statement text name [resolver bundled-library])
    (parameterize ([current-library-resolver resolver])
      (define r (compile-library (ok-value (parse-cql text))))
      (check-true (ok? r) (format "~a" (and (err? r) (err-error r))))
      (for/first ([d (in-list (hash-ref (hash-ref (hash-ref (elm->jsexpr (ok-value r)) 'library) 'statements) 'def))]
                  #:when (equal? (hash-ref d 'name) name))
        d)))

  (test-case "a context named after a class of the model"
    (define text (string-append "library I version '1'\nusing FHIR version '4.0.1'\n"
                                "include FHIRHelpers version '4.0.1'\ncontext Immunization\n"
                                "define Done: Immunization.status = 'completed'"))
    (define implicit (statement text "Immunization"))
    (check-equal? (hash-ref implicit 'context) "Immunization")
    (check-equal? (hash-ref (hash-ref implicit 'expression) 'type) "SingletonFrom")
    (check-equal? (hash-ref (hash-ref (hash-ref implicit 'expression) 'operand) 'dataType)
                  "{http://hl7.org/fhir}Immunization")
    (check-equal? (hash-ref (statement text "Done") 'context) "Immunization")
    ;; a name that is neither a context nor a class is still no definition
    (define bad (compile-library (ok-value (parse-cql "library J\nusing FHIR version '4.0.1'\ncontext Imunization\ndefine X: Imunization.status"))))
    (check-true (err? bad)))

  (test-case "it runs: the one record of that class is the context"
    (define text (string-append "library I version '1'\nusing FHIR version '4.0.1'\n"
                                "include FHIRHelpers version '4.0.1'\ncontext Immunization\n"
                                "define Done: Immunization.status = 'completed'"))
    (define values
      (evaluate-library (ok-value (parse-cql text))
                        (list (hasheq 'resourceType "Immunization" 'id "i1" 'status "completed"))))
    (check-equal? (hash-ref values "Done") #t))

  (test-case "an argument of the caller's model given to a library that declares none"
    (define tk (ok-value (parse-cql (string-append
                                     "library Tk version '1'\n"
                                     "define function Code(concept Concept): First(concept.codes)\n"
                                     "define function Size(ms List<Tuple { a Integer, b Decimal }>): Count(ms)"))))
    (define (resolver n v) (if (equal? (format "~a" n) "Tk") tk (bundled-library n v)))
    (define text (string-append "library M version '1'\nusing FHIR version '4.0.1'\n"
                                "include FHIRHelpers version '4.0.1'\ninclude Tk version '1'\ncontext Patient\n"
                                "define A: [MedicationRequest] R return Tk.Code(R.medication)\n"
                                "define B: Tk.Size({ { a: 1, b: 2.0 } })"))
    (define call (hash-ref (hash-ref (hash-ref (statement text "A" resolver) 'expression) 'return) 'expression))
    (check-equal? (hash-ref call 'name) "Code")
    ;; FHIRHelpers.ToConcept(R.medication as CodeableConcept), as CDC's own ELM has it
    (define argument (first (hash-ref call 'operand)))
    (check-equal? (hash-ref argument 'name) "ToConcept")
    (check-equal? (hash-ref argument 'libraryName) "FHIRHelpers")
    (check-equal? (hash-ref (first (hash-ref argument 'operand)) 'asType) "{http://hl7.org/fhir}CodeableConcept")
    (check-equal? (hash-ref (hash-ref (statement text "B" resolver) 'expression) 'name) "Size")))
