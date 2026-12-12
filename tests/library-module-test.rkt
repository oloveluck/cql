#lang racket/base
;;; The Library as a module (the fhir repository's docs/ecosystem-alignment-plan.md, phase C): what
;;; a translated library takes and answers (cql/compile `library-signature`), stated as a FHIR
;;; Library's `parameter` list (cql/requirements `library-parameters`), with its ELM beside its CQL,
;;; what it depends on and the data it retrieves (cql/library `computable-library`). The rule for
;;; `parameter` is the one the published libraries were written by; fhir-examples'
;;; `ecosystem/libraries.rkt` holds it to 363 of them, entry by entry.
(module+ test
  (require rackunit json racket/list net/base64
           fhir/result/result
           "../parser/parse.rkt" "../compile.rkt" "../elm/json.rkt" "../resolver.rkt" "../run.rkt"
           "../requirements.rkt" "../library.rkt")

  (define terms
    (ok-value (parse-cql (string-append
                          "library Terms version '2'\n"
                          "codesystem \"LOINC\": 'http://loinc.org'\n"
                          "valueset \"Labs\": 'http://example.org/ValueSet/labs' version '1.0'\n"
                          "code \"HbA1c\": '4548-4' from \"LOINC\" display 'Hemoglobin A1c'\n"))))
  (define (resolver n v) (if (equal? (format "~a" n) "Terms") terms (bundled-library n v)))
  (define text
    (string-append
     "library Diabetes version '1.2'\nusing FHIR version '4.0.1'\n"
     "include FHIRHelpers version '4.0.1'\ninclude Terms version '2' called T\n"
     "codesystem \"SCT\": 'http://snomed.info/sct'\n"
     "code \"Diabetes\": '73211009' from \"SCT\"\n"
     "parameter \"Measurement Period\" Interval<DateTime>\n"
     "parameter Threshold default 9.0\n"
     "private parameter Hidden Integer\n"
     "context Patient\n"
     "define \"A1cs\": [Observation: T.\"HbA1c\"]\n"
     "define \"Labs\": [Observation: T.\"Labs\"]\n"
     "define \"Diagnoses\": [Condition: \"Diabetes\"]\n"
     "define \"Latest\": Last(\"A1cs\" O sort by (effective as dateTime))\n"
     "define \"Value\": \"Latest\".value\n"
     "define \"Number\": (\"Latest\".value as Quantity).value\n"
     "define \"Above\": \"Number\" > Threshold\n"
     "define \"When\": \"Latest\".effective as dateTime\n"
     "define \"Sex\": Patient.gender\n"
     "define \"Window\": Interval[@2024-01-01, @2024-12-31]\n"
     "define \"Range\": Interval[1 'mg', 2 'mg']\n"
     "define \"Counts\": Interval[1, 3]\n"
     "define \"Pair\": Tuple { a: 1, b: 'x' }\n"
     "define \"Days\": expand \"Window\" per day\n"
     "define \"Code\": T.\"HbA1c\"\n"
     "define private \"Secret\": 1\n"
     "define function \"Twice\"(x Integer): x * 2\n"))
  (define elm (parameterize ([current-library-resolver resolver]) (ok-value (compile-library (ok-value (parse-cql text))))))
  (define signature (library-signature elm))

  (test-case "the signature: parameters in, definitions out, in the order written; functions are not in it"
    (check-equal? (map (lambda (e) (list (first e) (second e))) signature)
                  '((in "Measurement Period") (in "Threshold") (in "Hidden") (out "Patient")
                    (out "A1cs") (out "Labs") (out "Diagnoses") (out "Latest") (out "Value") (out "Number")
                    (out "Above") (out "When") (out "Sex") (out "Window") (out "Range") (out "Counts")
                    (out "Pair") (out "Days") (out "Code") (out "Secret")))
    (check-equal? (library-signature (ok-value (compile-library (ok-value (parse-cql "library X\ndefine A: 1")))))
                  '((out "A" "Integer" public))))

  (test-case "as a Library's parameter list: typed as FHIR, private left out, a list is max *"
    (define ps (library-parameters signature))
    (define (of name) (findf (lambda (p) (equal? (hash-ref p 'name) name)) ps))
    (define (said name) (let ([p (of name)]) (and p (list (hash-ref p 'use) (hash-ref p 'type) (hash-ref p 'max)))))
    (check-equal? (said "Measurement Period") '("in" "Period" "1"))
    (check-equal? (said "Threshold") '("in" "decimal" "1"))
    (check-false (of "Hidden"))
    (check-false (of "Secret"))
    (check-false (of "Twice"))
    (check-equal? (said "Patient") '("out" "Patient" "1"))
    (check-equal? (said "A1cs") '("out" "Observation" "*"))
    (check-equal? (said "Latest") '("out" "Observation" "1"))
    (check-equal? (said "Value") '("out" "Resource" "1"))          ; a choice has no FHIR type
    (check-equal? (said "Number") '("out" "decimal" "1"))
    (check-equal? (said "Above") '("out" "boolean" "1"))
    (check-equal? (said "When") '("out" "dateTime" "1"))
    (check-equal? (said "Sex") '("out" "AdministrativeGender" "1"))
    (check-equal? (said "Window") '("out" "Period" "1"))
    (check-equal? (said "Range") '("out" "Range" "1"))
    (check-equal? (said "Counts") '("out" "Resource" "1"))         ; an interval of numbers has none
    (check-equal? (said "Pair") '("out" "Resource" "1"))           ; nor a tuple
    ;; a class nested in another is a BackboneElement; a Long is a string in R4, which has no integer64
    (let-values ([(type many?) (parameter-type (vector 'list "FHIR.Patient.Contact"))])
      (check-equal? (list type many?) '("BackboneElement" #t)))
    (let-values ([(type _many?) (parameter-type "Long")]) (check-equal? type "string"))
    (check-equal? (said "Days") '("out" "date" "*"))               ; expand of ONE interval: its points
    (check-equal? (said "Code") '("out" "Coding" "1"))
    (check-true (andmap (lambda (p) (eqv? (hash-ref p 'min) 0)) ps)))

  (define (canonical name version)
    (and (member name '("Terms" "FHIRHelpers")) (format "http://example.org/Library/~a~a" name (if version (format "|~a" version) ""))))
  (define base (cql->library text #:library-base "http://example.org"))
  (define lib (computable-library base elm signature canonical
                                  #:included (lambda (name version) (and (equal? name "Terms") (library-terminology terms)))))

  (test-case "the computable Library: ELM beside the CQL, parameters, dependencies, data"
    (check-equal? (map (lambda (c) (hash-ref c 'contentType)) (hash-ref lib 'content)) '("text/cql" "application/elm+json"))
    (define written (bytes->jsexpr (base64-decode (string->bytes/utf-8 (hash-ref (second (hash-ref lib 'content)) 'data)))))
    (check-equal? written (elm->jsexpr elm))
    (check-equal? (length (hash-ref lib 'parameter)) (- (length signature) 2))
    (check-equal? (for/list ([a (in-list (hash-ref lib 'relatedArtifact))]) (hash-ref a 'resource))
                  '("http://example.org/Library/FHIRHelpers|4.0.1" "http://example.org/Library/Terms|2" "http://snomed.info/sct"))
    ;; a retrieve filtered by a code or a value set an INCLUDED library declares states its filter
    (define (requirement type k) (for/first ([r (in-list (hash-ref lib 'dataRequirement))]
                                             #:when (and (equal? (hash-ref r 'type) type) (hash-ref (first (hash-ref r 'codeFilter (list (hasheq)))) k #f)))
                                   (first (hash-ref r 'codeFilter))))
    (check-equal? (requirement "Observation" 'code)
                  (hasheq 'path "code" 'code (list (hasheq 'code "4548-4" 'system "http://loinc.org" 'display "Hemoglobin A1c"))))
    (check-equal? (requirement "Observation" 'valueSet) (hasheq 'path "code" 'valueSet "http://example.org/ValueSet/labs|1.0"))
    (check-equal? (requirement "Condition" 'code)
                  (hasheq 'path "code" 'code (list (hasheq 'code "73211009" 'system "http://snomed.info/sct")))))

  (test-case "made again it is the same; what the author wrote besides stays"
    (define cited (hash-set* lib 'relatedArtifact (cons (hasheq 'type "citation" 'display "A paper") (hash-ref lib 'relatedArtifact))
                             'title "Diabetes"))
    (define again (computable-library cited elm signature canonical
                                      #:included (lambda (name version) (and (equal? name "Terms") (library-terminology terms)))))
    (check-equal? (hash-ref again 'title) "Diabetes")
    (check-equal? (length (hash-ref again 'content)) 2)
    (check-equal? (hash-ref (first (hash-ref again 'relatedArtifact)) 'type) "citation")
    (check-equal? (length (hash-ref again 'relatedArtifact)) 4)
    ;; without the ELM, and without a signature
    (define plain (computable-library base elm #f canonical #:elm? #f))
    (check-equal? (map (lambda (c) (hash-ref c 'contentType)) (hash-ref plain 'content)) '("text/cql"))
    (check-false (hash-has-key? plain 'parameter)))

  (test-case "a library's terminology, read from its source with nothing translated"
    (define t (hash-ref (library-terminology terms) 'library))
    (check-equal? (hash-ref (hash-ref t 'codes) 'def)
                  (list (hasheq 'name "HbA1c" 'id "4548-4" 'display "Hemoglobin A1c" 'codeSystem (hasheq 'name "LOINC"))))
    (check-equal? (hash-ref (hash-ref t 'valueSets) 'def)
                  (list (hasheq 'name "Labs" 'id "http://example.org/ValueSet/labs" 'version "1.0")))))
