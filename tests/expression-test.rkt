#lang racket/base

;;; expression-test.rkt — CQL asked through FHIR's Expression datatype (fhir/expression): a
;;; definition by name, an expression read in a Library, the older spellings, and what is said when
;;; something is wrong. The Library, its data and its value set are an in-memory data source.

(require rackunit racket/list net/base64
         fhir/r4/schemas fhir/expression fhir/context fhir/data-source
         (only-in "../run.rkt" cql-value))

(define (library name cql #:url [url #f] #:version [version #f])
  (for/fold ([l (hasheq 'resourceType "Library" 'id name 'name name
                        'content (list (hasheq 'contentType "text/cql"
                                               'data (bytes->string/utf-8 (base64-encode (string->bytes/utf-8 cql) #"")))))])
            ([kv (in-list (list (cons 'url url) (cons 'version version)))] #:when (cdr kv))
    (hash-set l (car kv) (cdr kv))))

(define screening
  (library "Screening" #:url "http://example.org/Library/Screening" #:version "1.0"
           (string-append
            "library Screening version '1.0'\nusing FHIR version '4.0.1'\ninclude FHIRHelpers version '4.0.1'\n"
            "include Common called C\n"
            "codesystem \"LOINC\": 'http://loinc.org'\ncode \"A1c\": '4548-4' from \"LOINC\"\n"
            "parameter \"Threshold\" Decimal default 9.0\n"
            "context Patient\n"
            "define \"A1cs\": [Observation: \"A1c\"] O where O.status = 'final'\n"
            "define \"Has A1c\": exists \"A1cs\"\n"
            "define \"Count\": Count(\"A1cs\")\n"
            "define \"Is Female\": C.\"Female\"\n"
            "define function \"Doubled\"(n Integer): n * 2\n")))
(define common
  (library "Common" #:url "http://example.org/Library/Common"
           (string-append "library Common\nusing FHIR version '4.0.1'\ninclude FHIRHelpers version '4.0.1'\n"
                          "context Patient\ndefine \"Female\": Patient.gender = 'female'\n")))
(define elm-only
  (hasheq 'resourceType "Library" 'id "ElmOnly" 'name "ElmOnly" 'url "http://example.org/Library/ElmOnly"
          'content (list (hasheq 'contentType "application/elm+json" 'data "e30="))))

(define (patient id gender) (hasheq 'resourceType "Patient" 'id id 'gender gender))
(define (a1c id pid value)
  (hasheq 'resourceType "Observation" 'id id 'status "final"
          'code (hasheq 'coding (list (hasheq 'system "http://loinc.org" 'code "4548-4")))
          'subject (hasheq 'reference (string-append "Patient/" pid))
          'valueQuantity (hasheq 'value value 'unit "%" 'system "http://unitsofmeasure.org" 'code "%")))

(define bare (hasheq 'resourceType "Library" 'id "Bare" 'name "Bare" 'url "http://example.org/Library/Bare"))
(define data (resources->data-source (list screening common elm-only bare (patient "ann" "female") (patient "bob" "male")
                                           (a1c "o1" "ann" 9.5) (a1c "o2" "ann" 7.0))))
(define evaluation (make-context #:data data))
(define sc (scope '("http://example.org/Library/Screening|1.0") #f))
(define (expr language text) (hasheq 'language language 'expression text))
(define (ask language text [s sc]) (prepare-expression (expr language text) s evaluation))
(define (for-patient id) (context-with evaluation #:subject (string-append "Patient/" id)))
(define (kind thunk) (with-handlers ([exn:fail:expression? exn:fail:expression-kind]) (thunk) 'none))

;; a definition by its name, for each subject: one preparation, an evaluation a patient
(define has (ask "text/cql-identifier" "Has A1c"))
(check-true (expression-true? has (for-patient "ann")))
(check-false (expression-true? has (for-patient "bob")))
(check-equal? (run-expression (ask "text/cql-identifier" "Count") (for-patient "ann")) 2)
;; a subject given as a bare id is that patient
(check-equal? (run-expression (ask "text/cql-identifier" "Count") (context-with evaluation #:subject "ann")) 2)
;; a list of something holds, an empty one does not
(define a1cs (ask "text/cql-identifier" "A1cs"))
(check-true (expression-true? a1cs (for-patient "ann")))
(check-false (expression-true? a1cs (for-patient "bob")))
;; through an include, found among the content's Libraries by its name
(check-true (expression-true? (ask "text/cql-identifier" "Is Female") (for-patient "ann")))
(check-false (expression-true? (ask "text/cql-identifier" "Is Female") (for-patient "bob")))

;; the older spellings: `text/cql.identifier` is the identifier; `text/cql` the definition of that
;; name when there is one, else an expression
(check-true (expression-true? (ask "text/cql.identifier" "Has A1c") (for-patient "ann")))
(check-true (expression-true? (ask "text/cql" "Has A1c") (for-patient "ann")))
(check-equal? (run-expression (ask "text/cql" "\"Count\" + 1") (for-patient "ann")) 3)

;; an expression is read IN the Library: its definitions, parameters, terms and includes in scope
(check-equal? (run-expression (ask "text/cql-expression" "\"Count\" * 10") (for-patient "ann")) 20)
(check-true (expression-true? (ask "text/cql-expression" "exists (\"A1cs\" O where (O.value as Quantity) > 9 '%')") (for-patient "ann")))
(check-false (expression-true? (ask "text/cql-expression" "C.\"Female\"") (for-patient "bob")))
(check-true (expression-true? (ask "text/cql-expression" "exists [Observation: \"A1c\"]") (for-patient "ann")))
;; a parameter's name reads as its value: the default, or the evaluation's
(define threshold (ask "text/cql-identifier" "Threshold"))
(check-equal? (run-expression (ask "text/cql-expression" "\"Threshold\" > 8.5") (for-patient "ann")) #t)
(check-equal? (run-expression (ask "text/cql-expression" "\"Threshold\" > 8.5")
                              (context-with evaluation #:subject "Patient/ann" #:parameters (hash "Threshold" (cql-value "7.0"))))
              #f)
(check-true (and (run-expression threshold (for-patient "ann")) #t))

;; the Expression's own `reference` names the Library, whatever the holder lists
(check-true (expression-true? (prepare-expression (hasheq 'language "text/cql-identifier" 'expression "Female"
                                                          'reference "http://example.org/Library/Common")
                                                  sc evaluation)
                              (for-patient "ann")))
;; Lib.Name: a definition of another Library the holder lists
(define two (scope '("http://example.org/Library/Screening" "http://example.org/Library/Common") #f))
(check-true (expression-true? (ask "text/cql-identifier" "Common.Female" two) (for-patient "ann")))
;; by the canonical's last step as a name (CQL held locally for a published definition)
(check-true (expression-true? (ask "text/cql-identifier" "Has A1c" (scope '("http://elsewhere.org/Library/Screening") #f))
                              (for-patient "ann")))

;; with no Library an expression that needs none still answers; one that needs one says so
(check-equal? (run-expression (ask "text/cql-expression" "'draft'" no-scope) evaluation) "draft")
(check-equal? (run-expression (ask "text/cql" "1 + 2" no-scope) evaluation) 3)
(check-equal? (kind (lambda () (ask "text/cql-expression" "\"Count\" + 1" no-scope))) 'not-compiled)
(check-equal? (kind (lambda () (ask "text/cql-identifier" "Count" no-scope))) 'no-library)

;; what is wrong, by kind, when the expression is prepared
(check-equal? (kind (lambda () (ask "text/cql-identifier" "Has A1c" (scope '("http://example.org/Library/Nope") #f)))) 'no-library)
;; (a Library whose only content is ELM is held by it: tests/elm-library-test.rkt; this one's is not ELM)
(check-equal? (kind (lambda () (ask "text/cql-identifier" "X" (scope '("http://example.org/Library/ElmOnly") #f)))) 'not-compiled)
(check-equal? (kind (lambda () (ask "text/cql-identifier" "X" (scope '("http://example.org/Library/Bare") #f)))) 'no-source)
(check-equal? (kind (lambda () (ask "text/cql-expression" "1 +"))) 'not-compiled)
(check-equal? (kind (lambda () (ask "text/cql-expression" "\"Cuont\" + 1"))) 'not-compiled)
(define missing (with-handlers ([exn:fail:expression? values]) (ask "text/cql-identifier" "Has A1")))
(check-equal? (exn:fail:expression-kind missing) 'no-definition)
(check-regexp-match #rx"no definition \"Has A1\" [(]did you mean `Has A1c`[?][)]" (exn-message missing))

;; a function's name is known when prepared; its value is the function, applied to CQL values (a
;; Measure's observation names one: cql/scoring applies it to each member of a population)
(define doubled (ask "text/cql-identifier" "Doubled"))
(check-equal? ((run-expression doubled (for-patient "ann")) 21) 42)
;; `text/cql` that is neither a definition nor an expression says both
(define neither (with-handlers ([exn:fail:expression? values]) (ask "text/cql" "Has A1")))
(check-equal? (exn:fail:expression-kind neither) 'no-definition)
(check-regexp-match #rx"did you mean `Has A1c`.*as an expression" (exn-message neither))

;; one evaluation links the Library once: the definitions it asks share what they compute
(define ctx (for-patient "ann"))
(define count (ask "text/cql-identifier" "Count"))
(check-equal? (list (run-expression count ctx) (expression-true? has ctx) (expression-true? a1cs ctx)) '(2 #t #t))

;; a value read as FHIR JSON (the CQL IG's mapping, cql/fhir-values): a list is its items
(check-equal? (expression-json count ctx) '(2))
(check-equal? (expression-json has ctx) '(#t))
(check-equal? (map (lambda (r) (hash-ref r 'resourceType)) (expression-json a1cs ctx)) '("Observation" "Observation"))

;; what the engine raises while a definition RUNS (its own error value, no `exn`) is an exception of
;; the seam's, so the operation that asked — a plan's applicability condition — can say it and go on
(define one-of-two (ask "text/cql-expression" "singleton from \"A1cs\""))
(define raised (with-handlers ([(lambda (e) #t) values]) (run-expression one-of-two ctx)))
(check-true (exn:fail:expression? raised))
(check-equal? (exn:fail:expression-kind raised) 'cannot-run)
(check-regexp-match #rx"more than one element" (exn-message raised))
