#lang racket/base
;;; Library/$evaluate and $cql (operations.rkt), and the mapping of CQL values to FHIR they answer by
;;; (fhir-values.rkt), held to the guide's own example: "Using CQL with FHIR" publishes a library
;;; with a definition of every CQL type and of FHIR values (TypeMappingExample) and the Parameters
;;; resource its evaluation answers (tests/vendor/cql-ig, SOURCE.txt there). The data the library
;;; was evaluated over is in that result (its Patient and its three Observations).
;;;
;;; 46 names: 40 are the published entries exactly (one of them but for which entries of a list
;;; carry the `cqf-cqlType` extension); six are the published result's own, each read against the
;;; library and the data and named below.
(module+ test
  (require rackunit json racket/list racket/file racket/runtime-path
           fhir/r4/schemas                       ; the definition's order for a backbone element's parts
           fhir/operation fhir/data-source
           "../operations.rkt" "../library.rkt")

  (define-runtime-path ig "vendor/cql-ig")
  (define (file name) (build-path ig name))
  (define expected (hash-ref (call-with-input-file (file "Parameters-cql-typemappingexampleresult.json") read-json) 'parameter))
  (define (named ps name) (filter (lambda (p) (equal? (hash-ref p 'name #f) name)) ps))
  (define patient (hash-ref (car (named expected "Patient")) 'resource))
  (define observations (map (lambda (p) (hash-ref p 'resource)) (named expected "FHIRObservationListExample")))
  (define (bundle . resources)
    (hasheq 'resourceType "Bundle" 'type "collection" 'entry (map (lambda (r) (hasheq 'resource r)) resources)))
  (define data (apply bundle patient observations))
  (define library (cql->library (file->string (file "TypeMappingExample.cql")) #:library-base "http://hl7.org/fhir/uv/cql"))
  ;; evaluate : the example library over its data, with more inputs by keyword
  (define evaluate
    (make-keyword-procedure
     (lambda (kws args)
       (define all (sort (append (map cons kws args)
                                 (list (cons '#:data data) (cons '#:library library) (cons '#:subject "Patient/example") (cons '#:useServerData #f)))
                         keyword<? #:key car))
       (hash-ref (keyword-apply apply-operation (map car all) (map cdr all) (list "Library/$evaluate")) 'parameter))))
  (define ours (hash-ref (apply-operation "Library/$evaluate" #:library library #:subject "Patient/example" #:data data #:useServerData #f)
                         'parameter))
  ;; without : parameter -> parameter   without the cqf-cqlType extension, at any depth
  (define (without p)
    (let ([p (hash-remove p 'extension)]) (if (hash-has-key? p 'part) (hash-set p 'part (map without (hash-ref p 'part))) p)))
  (define (typed? ps) (ormap (lambda (p) (pair? (hash-ref p 'extension '()))) ps))
  (define (absent? ps url)
    (and (= (length ps) 1)
         (equal? (map (lambda (e) (hash-ref e 'url)) (hash-ref (hash-ref (car ps) '_valueBoolean (hasheq)) 'extension '())) (list url))))

  ;; the six names on which the published result is not what its library and data give
  (define theirs-alone
    '("CQLPartialDateTimeMinutesExample"   ; defined by the library, absent from the published result
      "CQLPartialTimeExample"              ; the same
      "CQLVocabularyExample"               ; a null: published as a made-up canonical under `_valueCanonical`
      "FHIREmptyObservationListExample"    ; published under another name (next)
      "FHIRObservationEmptyListExample"    ; the name the result uses: the library defines no such thing
      "FHIRComplexExtensionExample"))      ; published as a us-core-ethnicity extension the Patient does not hold

  (test-case "the guide's type mapping example"
    (define names (remove-duplicates (map (lambda (p) (hash-ref p 'name)) (append ours expected))))
    (check-equal? (length names) 46)
    (define-values (same typed-otherwise other)
      (for/fold ([same '()] [typed '()] [other '()]) ([name (in-list names)])
        (define o (named ours name))
        (define e (named expected name))
        (cond [(equal? o e) (values (cons name same) typed other)]
              [(and (equal? (map without o) (map without e)) (typed? o) (typed? e)) (values same (cons name typed) other)]
              [else (values same typed (cons name other))])))
    (check-equal? (length same) 39)
    ;; the type is said on every entry of the list here, on the first there
    (check-equal? typed-otherwise '("CQLChoiceListExample"))
    (check-equal? (sort other string<?) (sort theirs-alone string<?)))

  (test-case "the six that are the published result's own"
    ;; a partial DateTime and a partial Time have their minutes and seconds, as the guide's table asks
    (check-equal? (named ours "CQLPartialDateTimeMinutesExample")
                  (list (hasheq 'name "CQLPartialDateTimeMinutesExample" 'valueDateTime "2024-01-01T10:30:00Z")))
    (check-equal? (named ours "CQLPartialTimeExample") (list (hasheq 'name "CQLPartialTimeExample" 'valueTime "10:30:00")))
    ;; a null is a null, whatever its type: the type is said
    (check-true (absent? (named ours "CQLVocabularyExample") "http://hl7.org/fhir/StructureDefinition/data-absent-reason"))
    (check-equal? (hash-ref (car (hash-ref (car (named ours "CQLVocabularyExample")) 'extension)) 'valueString) "System.Vocabulary")
    ;; the empty list, under the name the library gives it, is what the result has under the other
    (check-equal? (map (lambda (p) (hash-set p 'name "x")) (named ours "FHIREmptyObservationListExample"))
                  (map (lambda (p) (hash-set p 'name "x")) (named expected "FHIRObservationEmptyListExample")))
    ;; the Patient of the result holds no such extension: null
    (check-false (hash-has-key? patient 'extension))
    (check-true (absent? (named ours "FHIRComplexExtensionExample") "http://hl7.org/fhir/StructureDefinition/data-absent-reason")))

  (test-case "a complex extension, where the data holds one: url, then each extension as parts"
    (define published (car (named expected "FHIRComplexExtensionExample")))
    ;; the extension the published result describes, given to the Patient
    (define (part->extension p)
      (define parts (hash-ref p 'part))
      (define (of name) (filter (lambda (x) (equal? (hash-ref x 'name) name)) parts))
      (define value (and (pair? (of "value")) (car (of "value"))))
      (for/fold ([h (hasheq 'url (hash-ref (car (of "url")) 'valueUri))])
                ([kv (in-list (list (cons 'extension (map part->extension (of "extension")))))] #:when (pair? (cdr kv)))
        (hash-set (if value (for/fold ([h h]) ([(k v) (in-hash value)] #:unless (eq? k 'name)) (hash-set h k v)) h) (car kv) (cdr kv))))
    (define (leaf p) (let ([value (for/first ([(k v) (in-hash p)] #:when (regexp-match? #rx"^value" (symbol->string k))) (cons k v))])
                       value))
    (define extension
      (hasheq 'url (hash-ref (car (hash-ref published 'part)) 'valueUri)
              'extension (for/list ([p (in-list (cdr (hash-ref published 'part)))])
                           (define parts (hash-ref p 'part))
                           (define value (leaf (cadr parts)))
                           (hasheq 'url (hash-ref (car parts) 'valueUri) (car value) (cdr value)))))
    (define with-ethnicity (hash-set patient 'extension (list extension)))
    (define result
      (hash-ref (apply-operation "Library/$evaluate" #:library library #:subject "Patient/example"
                                 #:data (apply bundle with-ethnicity observations) #:useServerData #f
                                 #:expression "FHIRComplexExtensionExample")
                'parameter))
    (check-equal? result (list published)))

  (test-case "which definitions: named ones (private too), every public one, every one"
    (check-equal? (map (lambda (p) (hash-ref p 'name)) (evaluate #:expression (list "CQLIntegerExample" "FHIRBloodGlucoseObservation")))
                  '("CQLIntegerExample" "FHIRBloodGlucoseObservation"))
    (check-false (member "FHIRObservations" (map (lambda (p) (hash-ref p 'name)) ours)))
    (check-not-false (member "FHIRObservations" (map (lambda (p) (hash-ref p 'name)) (evaluate #:includePrivate #t))))
    ;; the context's own definition is one of them
    (check-equal? (hash-ref (hash-ref (car (named ours "Patient")) 'resource) 'id) "example"))

  (define measure-text
    (string-append "library Window version '1'\nusing FHIR version '4.0.1'\ninclude FHIRHelpers version '4.0.1'\n"
                   "parameter \"Measurement Period\" Interval<DateTime>\nparameter Threshold Decimal default 100.0\n"
                   "parameter Codes List<Code>\ncontext Patient\n"
                   "define \"In Period\": [Observation] O where (O.effective as dateTime) during \"Measurement Period\"\n"
                   "define \"Count\": Count(\"In Period\")\n"
                   "define \"Below\": exists ([Observation] O where (O.value as Quantity).value < Threshold)\n"
                   "define \"Given\": Codes C return C.code\n"
                   "define \"Fails\": Message(1, true, 'x', 'Error', 'no good')\n"))
  (define window (cql->library measure-text #:library-base "http://example.org"))
  (define (parameters . ps) (hasheq 'resourceType "Parameters" 'parameter ps))

  (test-case "parameters given as FHIR; a definition that fails does not fail the others"
    (define result
      (hash-ref (apply-operation "Library/$evaluate" #:library window #:subject "Patient/example" #:data data #:useServerData #f
                                 #:parameters (parameters
                                               (hasheq 'name "Measurement Period" 'valuePeriod (hasheq 'start "2005-01-01" 'end "2005-12-31"))
                                               (hasheq 'name "Threshold" 'valueDecimal 80.0)
                                               (hasheq 'name "Codes" 'valueCoding (hasheq 'system "http://loinc.org" 'code "2339-0"))
                                               (hasheq 'name "Codes" 'valueCoding (hasheq 'system "http://loinc.org" 'code "55284-4"))))
                'parameter))
    (check-equal? (named result "Count") (list (hasheq 'name "Count" 'valueInteger 1)))
    (check-equal? (map (lambda (p) (hash-ref (hash-ref p 'resource) 'id)) (named result "In Period")) '("blood-glucose"))
    (check-equal? (named result "Below") (list (hasheq 'name "Below" 'valueBoolean #t)))
    (check-equal? (map (lambda (p) (hash-ref p 'valueString)) (named result "Given")) '("2339-0" "55284-4"))
    (define failed (hash-ref (car (named result "Fails")) 'resource))
    (check-equal? (hash-ref failed 'resourceType) "OperationOutcome")
    (check-regexp-match #rx"no good" (hash-ref (car (hash-ref failed 'issue)) 'diagnostics)))

  (test-case "applied to the Library itself; by url in the data source; what is refused"
    (check-equal? (named (hash-ref (apply-operation "Library/$evaluate" window #:subject "Patient/example" #:data data #:useServerData #f
                                                    #:parameters (parameters (hasheq 'name "Codes" 'valueCoding (hasheq 'code "x")))
                                                    #:expression "Given")
                                   'parameter)
                         "Given")
                  (list (hasheq 'name "Given" 'valueString "x")))
    (parameterize ([current-data-source (resources->data-source (cons window (cons patient observations)))])
      (define by-url (hash-ref (apply-operation "Library/$evaluate" #:url "http://example.org/Library/Window" #:subject "Patient/example"
                                                #:expression "Threshold")
                               'parameter))
      (check-equal? by-url (list (hasheq 'name "Threshold" 'valueDecimal 100.0))))
    (define (refusal thunk) (with-handlers ([exn:fail:operation? (lambda (e) (hash-ref (car (hash-ref (exn:fail:operation-outcome e) 'issue)) 'code))]) (thunk) #f))
    (check-equal? (refusal (lambda () (apply-operation "Library/$evaluate" #:url "http://example.org/Library/Nowhere"))) "not-found")
    (check-equal? (refusal (lambda () (apply-operation "Library/$evaluate" window #:expression "Nothing" #:data data #:useServerData #f))) "not-found")
    (check-equal? (refusal (lambda () (apply-operation "Library/$evaluate"))) "invalid")
    (check-equal? (refusal (lambda () (apply-operation "Library/$evaluate" window #:dataEndpoint (hasheq 'resourceType "Endpoint")))) "not-supported"))

  (test-case "$cql: one expression, with parameters, libraries and a subject"
    (define (cql . more)
      (define sorted (sort more keyword<? #:key car))
      (hash-ref (keyword-apply apply-operation (map car sorted) (map cdr sorted) (list "$cql")) 'parameter))
    (check-equal? (cql (cons '#:expression "1 + 2")) (list (hasheq 'name "return" 'valueInteger 3)))
    (check-equal? (cql (cons '#:data data) (cons '#:expression "Patient.name.first().family") (cons '#:subject "Patient/example") (cons '#:useServerData #f))
                  (list (hasheq 'name "return" 'valueString "Chalmers")))
    (check-equal? (cql (cons '#:data data) (cons '#:expression "AgeInYearsAt(@2024-01-01) + Extra")
                       (cons '#:parameters (parameters (hasheq 'name "Extra" 'valueInteger 1)))
                       (cons '#:subject "Patient/example") (cons '#:useServerData #f))
                  (list (hasheq 'name "return" 'valueInteger 50)))
    ;; a list is the parameter repeated; an empty one says so, with its type
    (check-equal? (map (lambda (p) (hash-ref p 'valueInteger)) (cql (cons '#:expression "{ 1, 2, 3 }"))) '(1 2 3))
    (define none (car (cql (cons '#:expression "List<Integer> { }"))))
    (check-equal? (hash-ref (car (hash-ref none 'extension)) 'valueString) "List<System.Integer>")
    ;; a library of the data source, by url, under a name
    (parameterize ([current-data-source (resources->data-source (cons window (cons patient observations)))])
      (check-equal? (cql (cons '#:expression "W.Threshold * 2")
                         (cons '#:library (hasheq 'name "library" 'part (list (hasheq 'name "url" 'valueCanonical "http://example.org/Library/Window")
                                                                              (hasheq 'name "name" 'valueString "W")))))
                    (list (hasheq 'name "return" 'valueDecimal 200.0))))
    ;; an expression that does not translate is the caller's, said as the translator says it
    (define oo (apply-operation/outcome "$cql" #:expression "Patient.gendr" #:data data #:useServerData #f))
    (check-equal? (hash-ref oo 'resourceType) "OperationOutcome")
    (check-regexp-match #rx"Patient has no element 'gendr'" (hash-ref (car (hash-ref oo 'issue)) 'diagnostics))))
