#lang racket/base

;;; elm-library-test.rkt — a Library that carries only its ELM (application/elm+json, read by
;;; cql/elm/read) runs: asked through FHIR's Expression datatype and by Library/$evaluate it answers
;;; what the same Library answers from its CQL. Its includes are the content's Libraries of those
;;; names, each by its CQL or by its ELM, else the libraries the engine ships. What a Library held
;;; by its ELM cannot do is said: no expression is read in it (there is no translation context to
;;; read one in), and its definitions carry no CQL types.

(module+ test
  (require rackunit racket/list net/base64 json
           fhir/r4/schemas fhir/expression fhir/context fhir/data-source fhir/operation
           fhir/result/result
           "../parser/parse.rkt" "../run.rkt" "../elm/json.rkt" "../operations.rkt")

  (define (encoded text) (bytes->string/utf-8 (base64-encode (string->bytes/utf-8 text) #"")))
  (define (library name url type text)
    (hasheq 'resourceType "Library" 'id name 'name name 'url url
            'content (list (hasheq 'contentType type 'data (encoded text)))))

  (define screening-cql
    (string-append
     "library Screening version '1.0'\nusing FHIR version '4.0.1'\ninclude FHIRHelpers version '4.0.1'\n"
     "include Common called C\n"
     "codesystem \"LOINC\": 'http://loinc.org'\ncode \"A1c\": '4548-4' from \"LOINC\"\n"
     "parameter \"Threshold\" Decimal default 9.0\n"
     "context Patient\n"
     "define \"A1cs\": [Observation: \"A1c\"] O where O.status = 'final'\n"
     "define \"Count\": Count(\"A1cs\")\n"
     "define \"Above\": exists (\"A1cs\" O where (O.value as Quantity).value > \"Threshold\")\n"
     "define \"Is Female\": C.\"Female\"\n"
     "define private \"Hidden\": 1\n"))
  (define common-cql
    (string-append "library Common\nusing FHIR version '4.0.1'\ninclude FHIRHelpers version '4.0.1'\n"
                   "context Patient\ndefine \"Female\": Patient.gender = 'female'\n"))

  ;; elm-text : CQL text [resolver] -> the ELM JSON this translator writes for it
  (define common-ast (ok-value (parse-cql common-cql)))
  (define (resolver name version) (if (equal? (format "~a" name) "Common") common-ast (bundled-library name version)))
  (define (elm-text cql) (elm->json-string (library-elm (ok-value (parse-cql cql)) #:resolver resolver)))

  (define people
    (list (hasheq 'resourceType "Patient" 'id "ann" 'gender "female")
          (hasheq 'resourceType "Patient" 'id "bob" 'gender "male")
          (hasheq 'resourceType "Observation" 'id "o1" 'status "final"
                  'code (hasheq 'coding (list (hasheq 'system "http://loinc.org" 'code "4548-4")))
                  'subject (hasheq 'reference "Patient/ann")
                  'valueQuantity (hasheq 'value 9.5 'unit "%" 'system "http://unitsofmeasure.org" 'code "%"))))

  (define screening-url "http://example.org/Library/Screening")
  (define common-url "http://example.org/Library/Common")
  ;; three worlds: both Libraries by their CQL; the main one by its ELM, its include by CQL; both by ELM
  (define (world main common) (resources->data-source (append (list main common) people)))
  (define by-cql (world (library "Screening" screening-url "text/cql" screening-cql)
                        (library "Common" common-url "text/cql" common-cql)))
  (define elm-over-cql (world (library "Screening" screening-url "application/elm+json" (elm-text screening-cql))
                              (library "Common" common-url "text/cql" common-cql)))
  (define by-elm (world (library "Screening" screening-url "application/elm+json" (elm-text screening-cql))
                        (library "Common" common-url "application/elm+json" (elm-text common-cql))))

  (define (evaluated data patient . more)
    (parameterize ([current-data-source data])
      (keyword-apply apply-operation (map car more) (map cdr more)
                     (list "Library/$evaluate") #:subject (string-append "Patient/" patient) #:url screening-url)))
  (define (values-of parameters)
    (for/list ([p (in-list (hash-ref parameters 'parameter))])
      (cons (hash-ref p 'name)
            (cond [(hash-ref p 'resource #f) => (lambda (r) (hash-ref r 'id))]
                  [else (for/first ([(k v) (in-hash p)] #:when (regexp-match? #rx"^value" (symbol->string k))) v)]))))

  (test-case "Library/$evaluate from the ELM is the answer from the CQL, for each patient"
    (for ([patient '("ann" "bob")])
      (define expected (values-of (evaluated by-cql patient)))
      (check-equal? (map car expected) '("Patient" "A1cs" "Count" "Above" "Is Female"))
      (check-equal? (values-of (evaluated elm-over-cql patient)) expected)
      (check-equal? (values-of (evaluated by-elm patient)) expected))
    (check-equal? (assoc "Above" (values-of (evaluated by-elm "ann"))) '("Above" . #t))
    (check-equal? (assoc "Is Female" (values-of (evaluated by-elm "bob"))) '("Is Female" . #f)))

  (test-case "parameters given, a definition named, private definitions"
    (define given (hasheq 'resourceType "Parameters" 'parameter (list (hasheq 'name "Threshold" 'valueDecimal 9.9))))
    (check-equal? (values-of (evaluated by-elm "ann" (cons '#:expression "Above") (cons '#:parameters given)))
                  '(("Above" . #f)))
    (check-equal? (map car (values-of (evaluated by-elm "ann" (cons '#:includePrivate #t))))
                  '("Patient" "A1cs" "Count" "Above" "Is Female" "Hidden")))

  (test-case "through the Expression datatype: a definition by name; an expression is not read in ELM"
    (define ctx (make-context #:data by-elm #:subject "Patient/ann"))
    (define sc (scope (list screening-url) #f))
    (define count (prepare-expression (hasheq 'language "text/cql-identifier" 'expression "Count") sc ctx))
    (check-equal? (run-expression count ctx) 1)
    (check-equal? (expression-json count ctx) '(1))
    (define refused
      (with-handlers ([exn:fail:expression? values])
        (prepare-expression (hasheq 'language "text/cql-expression" 'expression "\"Count\" + 1") sc ctx)))
    (check-equal? (exn:fail:expression-kind refused) 'not-compiled)
    (check-regexp-match #rx"held by its ELM alone" (exn-message refused))
    (define missing
      (with-handlers ([exn:fail:expression? values])
        (prepare-expression (hasheq 'language "text/cql-identifier" 'expression "Cuont") sc ctx)))
    (check-true (exn:fail:expression? missing)))

  (test-case "ELM that is not ELM is said when the Library is prepared"
    (define broken (world (library "Screening" screening-url "application/elm+json" "{\"library\": {\"statements\": {\"def\": [{\"name\": \"X\", \"expression\": {\"type\": \"NoSuchNode\"}}]}}}")
                          (library "Common" common-url "text/cql" common-cql)))
    (define ctx (make-context #:data broken #:subject "Patient/ann"))
    (define e (with-handlers ([exn:fail:expression? values])
                (prepare-expression (hasheq 'language "text/cql-identifier" 'expression "X") (scope (list screening-url) #f) ctx)))
    (check-equal? (exn:fail:expression-kind e) 'not-compiled)
    (check-regexp-match #rx"its ELM is not read" (exn-message e))))
