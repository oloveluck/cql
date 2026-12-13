#lang racket/base

;;; guide-test.rkt — guide.md (the language guide agents read: fhir-mcp serves it as learn://cql,
;;; the cql skill points to it) keeps its promises: every ```cql block translates with no error,
;;; including the libraries it includes (the bundled FHIRHelpers versions), and the worked example
;;; answers what the text says it answers.

(require rackunit racket/runtime-path racket/file racket/list racket/string
         (only-in cql/parser/parse parse-cql)
         (only-in cql/compile compile-library/errors compile-library/diagnostics current-library-resolver)
         (only-in fhir/diagnostic diagnostic-message diagnostic-severity diagnostic-loc loc-line)
         (only-in cql/error cql-error-string)
         (only-in cql/workspace guide)
         cql/run
         (only-in cql/value render)
         (only-in fhir/result/result ok? ok-value err? err-error))

(define-runtime-path guide-file "../guide.md")
(define text (file->string guide-file))

;; the bundled libraries, as a CLI run and a workspace resolve them
(define (bundled name version) (bundled-library name version))

(define blocks (map cadr (regexp-match* #px"```cql\n(.*?)```" text #:match-select values)))
(define (library-named name) (for/first ([b (in-list blocks)] #:when (regexp-match? (pregexp (string-append "^library " name " ")) b)) b))

(test-case "the guide the workspace serves is this file"
  (check-equal? guide text))

(test-case "every cql block translates"
  (check-true (>= (length blocks) 4))
  (for ([b (in-list blocks)])
    (define p (parse-cql b))
    (check-true (ok? p) (format "parse: ~a\n~a" (if (ok? p) "" (cql-error-string (err-error p))) b))
    (when (ok? p)
      (define-values (_elm errors) (parameterize ([current-library-resolver bundled]) (compile-library/errors (ok-value p))))
      (check-equal? (map cql-error-string errors) '() b))))

(test-case "the worked example answers as the text says"
  (define rl (load-runtime-library (ok-value (parse-cql (library-named "HbA1cGap"))) #:resolver bundled
                                   #:data (resources->data (list (hasheq 'resourceType "Patient" 'id "p" 'birthDate "1970-03-01")))))
  (check-equal? (rlib-value rl "Gap") #t))

(test-case "the latest-value recipe answers as the guide says"
  (define (obs id date value)
    (hasheq 'resourceType "Observation" 'id id 'status "final" 'subject (hasheq 'reference "Patient/p")
            'code (hasheq 'coding (list (hasheq 'system "http://loinc.org" 'code "4548-4")))
            'effectiveDateTime date 'valueQuantity (hasheq 'value value 'unit "%" 'system "http://unitsofmeasure.org" 'code "%")))
  (define rl (load-runtime-library (ok-value (parse-cql (library-named "LatestA1c"))) #:resolver bundled
                                   #:data (resources->data (list (hasheq 'resourceType "Patient" 'id "p"
                                                                         'name (list (hasheq 'given '("Ann" "Marie") 'family "Ng")))
                                                                 (obs "a" "2025-01-10" 9.6) (obs "b" "2025-06-02" 8.9)))))
  (check-regexp-match #rx"\"value\":8[.]9" (render (rlib-value rl "Latest Value")))
  (check-equal? (render (rlib-value rl "Latest Number")) "8.9")
  ;; the value with its unit, as a person reads it in a table
  (check-equal? (rlib-value rl "Latest Result") "8.9 %")
  (check-equal? (rlib-value rl "Name") "Ann Marie Ng")
  (check-equal? (rlib-value rl "Poorly Controlled") #f)
  (check-equal? (rlib-value rl "No HbA1c") #f)
  (check-equal? (rlib-value rl "Above 9") "no")
  ;; latest and ever, side by side (a reader took "nobody above 9" for a bug: January's 9.6 %)
  (check-equal? (rlib-value rl "Ever Above 9") "yes")
  ;; never tested says so (a null read as "unknown" in a table)
  (define none (load-runtime-library (ok-value (parse-cql (library-named "LatestA1c"))) #:resolver bundled
                                     #:data (resources->data (list (hasheq 'resourceType "Patient" 'id "p")))))
  (check-equal? (rlib-value none "Above 9") "never tested")
  (check-equal? (rlib-value none "Ever Above 9") "never tested")
  ;; a latest result that cannot be compared (a unit that converts to nothing the rule's does) is
  ;; `unknown`, never `no` (a rerun's eGFR table said "no" for every patient over a bad unit)
  (define other (load-runtime-library (ok-value (parse-cql (library-named "LatestA1c"))) #:resolver bundled
                                      #:data (resources->data (list (hasheq 'resourceType "Patient" 'id "p")
                                                                    (hash-set (obs "c" "2025-06-02" 75) 'valueQuantity
                                                                              (hasheq 'value 75 'unit "mg" 'system "http://unitsofmeasure.org" 'code "mg"))))))
  (check-equal? (rlib-value other "Above 9") "unknown"))

(test-case "a unit that is not UCUM is a translation error, with the unit to write"
  (define lib (string-replace (library-named "LatestA1c") "> 9 '%'" "< 60 'mL/min/1.73m2'"))
  (define-values (_elm errors) (parameterize ([current-library-resolver bundled]) (compile-library/errors (ok-value (parse-cql lib)))))
  (check-true (for/or ([e (in-list errors)])
                (regexp-match? (regexp-quote "'mL/min/1.73m2' is not a UCUM unit (did you mean `mL/min/{1.73_m2}`?)") (cql-error-string e)))
              (format "~s" (map cql-error-string errors)))
  ;; the guide quotes that message
  (check-regexp-match (regexp-quote "'mL/min/1.73m2' is not a UCUM unit (did you mean `mL/min/{1.73_m2}`?)")
                      (string-normalize-spaces text)))

(test-case "a bare unit is refused, as the guide says"
  (define r (parse-cql "library T\ndefine \"Dose\": 5 mg\n"))
  (check-true (err? r))
  (check-regexp-match (regexp-quote "a quantity's unit is written in quotes: 5 'mg'") (cql-error-string (err-error r)))
  (check-regexp-match (regexp-quote "a quantity's unit is written in quotes: 5 'mg'") (string-normalize-spaces text))
  (check-true (ok? (parse-cql "library T\ndefine \"Dose\": 5 'mg'\ndefine \"Wait\": 3 days\n"))))

(test-case "the recipe's variations answer as the guide says"
  (define (obs id date value)
    (hasheq 'resourceType "Observation" 'id id 'status "final" 'subject (hasheq 'reference "Patient/p")
            'code (hasheq 'coding (list (hasheq 'system "http://loinc.org" 'code "4548-4")))
            'effectiveDateTime date 'valueQuantity (hasheq 'value value 'unit "%" 'system "http://unitsofmeasure.org" 'code "%")))
  (define rl (load-runtime-library (ok-value (parse-cql (library-named "A1cVariations"))) #:resolver bundled
                                   #:data (resources->data (list (hasheq 'resourceType "Patient" 'id "p")
                                                                 (obs "jan" "2025-01-10" 9.6) (obs "jun" "2025-06-02" 8.9)
                                                                 (obs "sep" "2025-09-15" 9.2)))))
  (check-regexp-match #rx"\"id\":\"sep\"" (render (rlib-value rl "Latest In Period")))
  (check-equal? (map (lambda (o) (cadr (regexp-match #rx"\"id\":\"([a-z]+)\"" (render o)))) (rlib-value rl "Last Two")) '("sep" "jun"))
  (check-equal? (render (rlib-value rl "Mean Of Last Two")) "9.05")
  (check-equal? (rlib-value rl "Rising") #t)
  (check-equal? (rlib-value rl "Ever Above 9") #t)
  ;; without the parentheses the error says what happened (it was a `cadr` crash)
  (define bare (regexp-replace #rx"Take[(][(](.*desc)[)], 2[)]" (library-named "A1cVariations") "Take(\\1, 2)"))
  (check-false (equal? bare (library-named "A1cVariations")))
  (define rl2 (load-runtime-library (ok-value (parse-cql bare)) #:resolver bundled
                                    #:data (resources->data (list (hasheq 'resourceType "Patient" 'id "p") (obs "jan" "2025-01-10" 9.6)))))
  (check-exn (lambda (e) (regexp-match? #rx"put the query in parentheses" (if (exn? e) (exn-message e) (format "~a" e))))
             (lambda () (rlib-value rl2 "Last Two"))))

(test-case "the choice-timing problem reads as the guide says"
  ;; an Observation with effectiveDateTime inside the period: the bare choice reads only a Period
  ;; (null); the cast reads the dateTime (true)
  (define lib (string-append "library T version '1'\nusing FHIR version '4.0.1'\ninclude FHIRHelpers version '4.0.1' called FHIRHelpers\n"
                             "parameter \"Measurement Period\" Interval<DateTime> default Interval[@2024-01-01T00:00:00Z, @2025-01-01T00:00:00Z)\n"
                             "context Patient\n"
                             "define Bare: [Observation] O return O.effective during \"Measurement Period\"\n"
                             "define Cast: [Observation] O return (O.effective as dateTime) during \"Measurement Period\"\n"))
  (define rl (load-runtime-library (ok-value (parse-cql lib)) #:resolver bundled
                                   #:data (resources->data (list (hasheq 'resourceType "Patient" 'id "p")
                                                                 (hasheq 'resourceType "Observation" 'id "o" 'subject (hasheq 'reference "Patient/p")
                                                                         'effectiveDateTime "2024-05-01")))))
  (check-equal? (map render (rlib-value rl "Bare")) '("null"))
  (check-equal? (rlib-value rl "Cast") '(#t))
  ;; and the translation warns about the bare one, at its define, naming the member to cast to
  (define-values (elm errors warnings)
    (parameterize ([current-library-resolver bundled]) (compile-library/diagnostics (ok-value (parse-cql lib)))))
  (check-equal? errors '())
  (check-equal? (map diagnostic-severity warnings) '(warning))
  (check-equal? (loc-line (diagnostic-loc (car warnings))) 6)
  (check-regexp-match #rx"Bare.*dateTime" (diagnostic-message (car warnings))))

(test-case "`return` drops duplicates and two bare choices are read as Integers, as the guide says"
  (define lib (string-append "library R version '1'\nusing FHIR version '4.0.1'\ninclude FHIRHelpers version '4.0.1' called FHIRHelpers\n"
                             "context Patient\n"
                             "define Rows: [Observation] O sort by id.value\n"
                             "define Mean: Avg(Rows O return (O.value as Quantity).value)\n"
                             "define MeanAll: Avg(Rows O return all (O.value as Quantity).value)\n"
                             "define Bare: Last(Rows).value - First(Rows).value\n"
                             "define Cast: (Last(Rows).value as Quantity) - (First(Rows).value as Quantity)\n"))
  (define (reading id n)
    (hasheq 'resourceType "Observation" 'id id 'subject (hasheq 'reference "Patient/p")
            'valueQuantity (hasheq 'value n 'unit "%" 'system "http://unitsofmeasure.org" 'code "%")))
  (define rl (load-runtime-library (ok-value (parse-cql lib)) #:resolver bundled
                                   #:data (resources->data (list (hasheq 'resourceType "Patient" 'id "p")
                                                                 (reading "a" 8.0) (reading "b" 8.0) (reading "c" 9.5)))))
  ;; three readings, two of them 8.0: distinct values 8.0 and 9.5
  (check-equal? (render (rlib-value rl "Mean")) "8.75")
  (check-equal? (render (rlib-value rl "MeanAll")) "8.5")
  (check-equal? (render (rlib-value rl "Bare")) "null")
  (check-equal? (render (rlib-value rl "Cast")) "1.5 '%'")
  (define-values (elm errors warnings)
    (parameterize ([current-library-resolver bundled]) (compile-library/diagnostics (ok-value (parse-cql lib)))))
  (check-equal? errors '())
  (check-equal? (map (lambda (w) (loc-line (diagnostic-loc w))) warnings) '(8))
  (check-regexp-match #rx"`-` between two choices reads each as Integer" (diagnostic-message (car warnings))))
